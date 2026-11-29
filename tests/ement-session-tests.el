;;; ement-session-tests.el --- Tests for saving and reconnecting sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

(require 'ert)

(require 'ement)

(defun ement-session-tests--session (id)
  "Return a connected-looking session for user ID."
  (make-ement-session
   :user (make-ement-user :id id :username (substring id 1 (string-search ":" id)))
   :server (make-ement-server :name "example.org" :uri-prefix "https://example.org")
   :token (concat "token-" id) :transaction-id 1 :has-synced-p t
   :rooms (list (make-ement-room :id "!r:example.org"))
   :events (make-hash-table :test #'equal)))

(defmacro ement-session-tests--with-environment (&rest body)
  "Evaluate BODY with fresh session variables and a temporary sessions file."
  (declare (indent defun) (debug t))
  `(let* ((ement-sessions-file (make-temp-file "ement-sessions-test"))
          (ement-save-sessions t)
          (ement-sessions nil)
          (ement-syncs nil)
          (ement--saved-sessions nil)
          (ement--saved-sessions-loaded-p nil)
          (ement-users (make-hash-table :test #'equal))
          (ement-disconnect-hook nil)
          (inhibit-message t))
     (unwind-protect
         (progn (delete-file ement-sessions-file) ,@body)
       (when (file-exists-p ement-sessions-file)
         (delete-file ement-sessions-file)))))

(ert-deftest ement-disconnect-keeps-earlier-sessions ()
  "Disconnecting sessions one at a time saves all of them (#243)."
  (ement-session-tests--with-environment
    (let ((a (ement-session-tests--session "@a:example.org"))
          (b (ement-session-tests--session "@b:example.org")))
      (setf ement-sessions (list (cons "@a:example.org" a) (cons "@b:example.org" b)))
      (ement-disconnect (list a))
      (should (equal '("@b:example.org") (mapcar #'car ement-sessions)))
      (should (equal '("@a:example.org") (mapcar #'car (ement--reconnectable-sessions))))
      (ement-disconnect (list b))
      (should (null ement-sessions))
      (let ((saved (ement--read-sessions)))
        (should (equal '("@a:example.org" "@b:example.org")
                       (sort (mapcar #'car saved) #'string<)))
        (should (equal "token-@a:example.org"
                       (ement-session-token (alist-get "@a:example.org" saved nil nil #'equal))))))))

(ert-deftest ement-disconnect-empties-session ()
  "A disconnected session keeps only what is needed to reconnect."
  (ement-session-tests--with-environment
    (let ((a (ement-session-tests--session "@a:example.org")))
      (setf ement-sessions (list (cons "@a:example.org" a)))
      (ement-disconnect (list a))
      (let ((emptied (alist-get "@a:example.org" ement--saved-sessions nil nil #'equal)))
        (should emptied)
        (should-not (ement-session-rooms emptied))
        (should-not (ement-session-has-synced-p emptied))
        (should (equal "token-@a:example.org" (ement-session-token emptied)))
        (should (equal "https://example.org"
                       (ement-server-uri-prefix (ement-session-server emptied))))))))

(ert-deftest ement-sessions-to-save-keeps-unconnected-saved-sessions ()
  "Saving while connected keeps saved sessions that were never connected."
  (ement-session-tests--with-environment
    (ement--write-sessions (list (cons "@c:example.org"
                                       (ement-session-tests--session "@c:example.org"))))
    (let ((a (ement-session-tests--session "@a:example.org")))
      (setf ement-sessions (list (cons "@a:example.org" a)))
      (should (equal '("@a:example.org" "@c:example.org")
                     (sort (mapcar #'car (ement--sessions-to-save)) #'string<))))))

(provide 'ement-session-tests)

;;; ement-session-tests.el ends here
