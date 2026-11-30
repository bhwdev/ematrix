;;; ematrix-fixes-tests.el --- Regression tests for merged upstream fixes  -*- lexical-binding: t; -*-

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

(require 'ematrix)

(defvar ematrix-fixes-tests--evaluated nil
  "Set by forms which should not be evaluated.")

(ert-deftest ematrix-fix-355-debug-does-not-evaluate-arguments ()
  "`ematrix-debug' does not evaluate its arguments when not debugging (PR #355)."
  (let ((warning-minimum-log-level :warning))
    (setf ematrix-fixes-tests--evaluated nil)
    (eval (macroexpand-all '(ematrix-debug (setq ematrix-fixes-tests--evaluated t))) t)
    (should-not ematrix-fixes-tests--evaluated)))

(ert-deftest ematrix-fix-350-compose-whitespace-only ()
  "A whitespace-only compose buffer yields the empty string (PR #350)."
  (with-temp-buffer
    (insert " \n\t \n")
    (should (equal "" (ematrix-room-compose-buffer-string-trimmed))))
  (with-temp-buffer
    (insert "\n  hello \n")
    (should (equal "hello" (ematrix-room-compose-buffer-string-trimmed)))))

(ert-deftest ematrix-fix-344-attachments-without-info ()
  "Files, videos and audio without size or duration render (PR #344)."
  (dolist (content '(((msgtype . "m.file") (body . "f") (filename . "f") (url . "mxc://x/y"))
                     ((msgtype . "m.video") (body . "v") (url . "mxc://x/y"))
                     ((msgtype . "m.audio") (body . "a") (url . "mxc://x/y")
                      (info (duration . 0)))))
    (should (stringp (ematrix-room--format-message-body
                      (make-ematrix-event :id "$e" :type "m.room.message"
                                        :sender (make-ematrix-user :id "@bob:x")
                                        :origin-server-ts 1 :content content)
                      (make-ematrix-session :user (make-ematrix-user :id "@me:x")))))))

(ert-deftest ematrix-fix-335-typing-false-is-json-false ()
  "Not-typing notifications send JSON false, not null (PR #335)."
  (let (sent)
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session _endpoint &rest args)
                 (setf sent (plist-get args :data)))))
      (ematrix-room--send-typing
       (make-ematrix-session :user (make-ematrix-user :id "@me:example.org"))
       (make-ematrix-room :id "!r:example.org")
       :typing nil))
    (should (eq :false (alist-get 'typing (json-parse-string sent :object-type 'alist))))))

(ert-deftest ematrix-room-report-delete-ban-selected-acts ()
  ;; PR #297 left the calls commented out: the command only said it had acted.
  (let* ((session (make-ematrix-session))
         (room (make-ematrix-room :id "!r:example.org"))
         (sender (make-ematrix-user :id "@spam:example.org"))
         (events (list (make-ematrix-event :id "$1" :sender sender)
                       (make-ematrix-event :id "$2" :sender sender)))
         calls)
    (cl-letf (((symbol-function 'ematrix-room-report-content)
               (lambda (event room* session* reason score)
                 (should (and (eq room* room) (eq session* session)))
                 (push (list 'report (ematrix-event-id event) reason score) calls)))
              ((symbol-function 'ematrix-room-delete-message)
               (lambda (event room* session* reason)
                 (should (and (eq room* room) (eq session* session)))
                 (push (list 'delete (ematrix-event-id event) reason) calls)))
              ((symbol-function 'ematrix-room-ban-user)
               (lambda (user-id room-id session* reason)
                 (should (eq session* session))
                 (push (list 'ban user-id room-id reason) calls))))
      (ematrix-room-report-delete-ban-selected events room session "spam")
      (should (equal '((report "$1" "spam" -100) (delete "$1" "spam")
                       (report "$2" "spam" -100) (delete "$2" "spam")
                       (ban "@spam:example.org" "!r:example.org" "spam"))
                     (nreverse calls))))))

(provide 'ematrix-fixes-tests)

;;; ematrix-fixes-tests.el ends here
