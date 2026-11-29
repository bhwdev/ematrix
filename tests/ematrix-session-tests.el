;;; ematrix-session-tests.el --- Tests for saving and reconnecting sessions  -*- lexical-binding: t; -*-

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

(require 'ematrix)

(defun ematrix-session-tests--session (id)
  "Return a connected-looking session for user ID."
  (make-ematrix-session
   :user (make-ematrix-user :id id :username (substring id 1 (string-search ":" id)))
   :server (make-ematrix-server :name "example.org" :uri-prefix "https://example.org")
   :token (concat "token-" id) :transaction-id 1 :has-synced-p t
   :rooms (list (make-ematrix-room :id "!r:example.org"))
   :events (make-hash-table :test #'equal)))

(defmacro ematrix-session-tests--with-environment (&rest body)
  "Evaluate BODY with fresh session variables and a temporary sessions file."
  (declare (indent defun) (debug t))
  `(let* ((ematrix-sessions-file (make-temp-file "ematrix-sessions-test"))
          (ematrix-save-sessions t)
          (ematrix-sessions nil)
          (ematrix-syncs nil)
          (ematrix--saved-sessions nil)
          (ematrix--saved-sessions-loaded-p nil)
          (ematrix-users (make-hash-table :test #'equal))
          (ematrix-disconnect-hook nil)
          (inhibit-message t))
     (unwind-protect
         (progn (delete-file ematrix-sessions-file) ,@body)
       (when (file-exists-p ematrix-sessions-file)
         (delete-file ematrix-sessions-file)))))

(ert-deftest ematrix-disconnect-keeps-earlier-sessions ()
  "Disconnecting sessions one at a time saves all of them (#243)."
  (ematrix-session-tests--with-environment
    (let ((a (ematrix-session-tests--session "@a:example.org"))
          (b (ematrix-session-tests--session "@b:example.org")))
      (setf ematrix-sessions (list (cons "@a:example.org" a) (cons "@b:example.org" b)))
      (ematrix-disconnect (list a))
      (should (equal '("@b:example.org") (mapcar #'car ematrix-sessions)))
      (should (equal '("@a:example.org") (mapcar #'car (ematrix--reconnectable-sessions))))
      (ematrix-disconnect (list b))
      (should (null ematrix-sessions))
      (let ((saved (ematrix--read-sessions)))
        (should (equal '("@a:example.org" "@b:example.org")
                       (sort (mapcar #'car saved) #'string<)))
        (should (equal "token-@a:example.org"
                       (ematrix-session-token (alist-get "@a:example.org" saved nil nil #'equal))))))))

(ert-deftest ematrix-disconnect-empties-session ()
  "A disconnected session keeps only what is needed to reconnect."
  (ematrix-session-tests--with-environment
    (let ((a (ematrix-session-tests--session "@a:example.org")))
      (setf ematrix-sessions (list (cons "@a:example.org" a)))
      (ematrix-disconnect (list a))
      (let ((emptied (alist-get "@a:example.org" ematrix--saved-sessions nil nil #'equal)))
        (should emptied)
        (should-not (ematrix-session-rooms emptied))
        (should-not (ematrix-session-has-synced-p emptied))
        (should (equal "token-@a:example.org" (ematrix-session-token emptied)))
        (should (equal "https://example.org"
                       (ematrix-server-uri-prefix (ematrix-session-server emptied))))))))

(ert-deftest ematrix-sessions-to-save-keeps-unconnected-saved-sessions ()
  "Saving while connected keeps saved sessions that were never connected."
  (ematrix-session-tests--with-environment
    (ematrix--write-sessions (list (cons "@c:example.org"
                                       (ematrix-session-tests--session "@c:example.org"))))
    (let ((a (ematrix-session-tests--session "@a:example.org")))
      (setf ematrix-sessions (list (cons "@a:example.org" a)))
      (should (equal '("@a:example.org" "@c:example.org")
                     (sort (mapcar #'car (ematrix--sessions-to-save)) #'string<))))))

(provide 'ematrix-session-tests)

;;; ematrix-session-tests.el ends here
