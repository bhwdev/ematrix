;;; ement-fixes-tests.el --- Regression tests for merged upstream fixes  -*- lexical-binding: t; -*-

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

;;; Commentary:

;; One test per merged upstream fix that came without one.

;;; Code:

(require 'ert)
(require 'json)

(require 'ement)

(defvar ement-fixes-tests--evaluated nil
  "Set by forms which should not be evaluated.")

(ert-deftest ement-fix-355-debug-does-not-evaluate-arguments ()
  "`ement-debug' does not evaluate its arguments when not debugging (PR #355)."
  (let ((warning-minimum-log-level :warning))
    (setf ement-fixes-tests--evaluated nil)
    (eval (macroexpand-all '(ement-debug (setq ement-fixes-tests--evaluated t))) t)
    (should-not ement-fixes-tests--evaluated)))

(ert-deftest ement-fix-350-compose-whitespace-only ()
  "A whitespace-only compose buffer yields the empty string (PR #350)."
  (with-temp-buffer
    (insert " \n\t \n")
    (should (equal "" (ement-room-compose-buffer-string-trimmed))))
  (with-temp-buffer
    (insert "\n  hello \n")
    (should (equal "hello" (ement-room-compose-buffer-string-trimmed)))))

(ert-deftest ement-fix-344-attachments-without-info ()
  "Files, videos and audio without size or duration render (PR #344)."
  (dolist (content '(((msgtype . "m.file") (body . "f") (filename . "f") (url . "mxc://x/y"))
                     ((msgtype . "m.video") (body . "v") (url . "mxc://x/y"))
                     ((msgtype . "m.audio") (body . "a") (url . "mxc://x/y")
                      (info (duration . 0)))))
    (should (stringp (ement-room--format-message-body
                      (make-ement-event :id "$e" :type "m.room.message"
                                        :sender (make-ement-user :id "@bob:x")
                                        :origin-server-ts 1 :content content)
                      (make-ement-session :user (make-ement-user :id "@me:x")))))))

(ert-deftest ement-fix-335-typing-false-is-json-false ()
  "Not-typing notifications send JSON false, not null (PR #335)."
  (let (sent)
    (cl-letf (((symbol-function 'ement-api)
               (lambda (_session _endpoint &rest args)
                 (setf sent (plist-get args :data)))))
      (ement-room--send-typing
       (make-ement-session :user (make-ement-user :id "@me:example.org"))
       (make-ement-room :id "!r:example.org")
       :typing nil))
    (should (eq :false (alist-get 'typing (json-parse-string sent :object-type 'alist))))))

(provide 'ement-fixes-tests)

;;; ement-fixes-tests.el ends here
