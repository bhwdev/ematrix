;;; ematrix-schedule-tests.el --- Tests for messages sent later  -*- lexical-binding: t; -*-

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

;; `ematrix-schedule' with its files in a temporary directory, the proxy
;; and `ematrix-api' stubbed, and its timers recorded rather than run.

;;; Code:

(require 'ert)

(require 'ematrix)

(defmacro ematrix-schedule-tests--with-queue (&rest body)
  "Evaluate BODY with an empty queue and no session connected.
`ematrix-sessions-file' holds a saved session for \"@me:x\".
`calls' collects the (ENDPOINT . ARGS) of each `ematrix-api' call,
and `timers' the (DELAY FUNCTION ID) of each timer armed."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "ematrix-schedule" t))
          (ematrix-schedule-file (expand-file-name "queue.eld" directory))
          (ematrix-sessions-file (expand-file-name "sessions.el" directory))
          (ematrix-schedule--timers (make-hash-table :test #'equal))
          (ematrix-schedule-mode nil)
          (ematrix-sessions nil)
          (inhibit-message t)
          (calls nil)
          (timers nil))
     (with-temp-file ematrix-sessions-file
       (prin1 '(("@me:x" :user (:id "@me:x" :username "me")
                 :server (:name "x" :uri-prefix "https://x")
                 :token "saved-token" :transaction-id 7))
              (current-buffer)))
     (cl-letf (((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args) (push (cons endpoint args) calls)))
               ((symbol-function 'ematrix-e2ee-prepare-session) #'ignore)
               ((symbol-function 'run-at-time)
                (lambda (delay _repeat function &rest args)
                  (push (cons delay (cons function args)) timers)
                  (timer-create))))
       (unwind-protect
           (progn ,@body)
         (delete-directory directory t)))))

(defun ematrix-schedule-tests--entry (&rest plist)
  "Return a queue entry, with PLIST's values instead of the defaults."
  (let ((entry (list :id "1-abcd" :txn "ematrix-schedule-1-abcd" :time (+ (float-time) 3600)
                     :user-id "@me:x" :room-id "!r:x" :room-name "Room"
                     :content '(("msgtype" . "m.text") ("body" . "later")))))
    (while plist
      (setf entry (plist-put entry (pop plist) (pop plist))))
    entry))

(ert-deftest ematrix-schedule-queues-from-a-room ()
  "A message scheduled in a room is queued with its content, and armed."
  (ematrix-schedule-tests--with-queue
    (let ((ematrix-room (make-ematrix-room :id "!r:x" :display-name "Room"))
          (ematrix-session (make-ematrix-session :user (make-ematrix-user :id "@me:x"))))
      (ematrix-room-schedule-message (time-add nil 3600) "hello @room")
      (pcase-let ((`(,entry) (ematrix-schedule--read)))
        (should (equal "!r:x" (plist-get entry :room-id)))
        (should (equal "@me:x" (plist-get entry :user-id)))
        (should (equal "hello @room" (alist-get "body" (plist-get entry :content) nil nil #'equal)))
        ;; Its content is made as when sending now: here, with its mentions.
        (should (alist-get "m.mentions" (plist-get entry :content) nil nil #'equal))
        (should (= #o600 (file-modes ematrix-schedule-file)))
        (should (equal (list #'ematrix-schedule--fire (plist-get entry :id)) (cdar timers)))
        (should (< 3590 (caar timers) 3601)))
      (should ematrix-schedule-mode)
      (should-error (ematrix-room-schedule-message (time-add nil -60) "too late") :type 'user-error)
      (should-error (ematrix-room-schedule-message (time-add nil 60) " ") :type 'user-error))))

(ert-deftest ematrix-schedule-sends-with-the-saved-session ()
  "Due, a message is sent with the saved session's token, once, without connecting."
  (ematrix-schedule-tests--with-queue
    (ematrix-schedule--write (list (ematrix-schedule-tests--entry)))
    (ematrix-schedule--fire "1-abcd")
    (pcase-let ((`((,endpoint . ,args)) calls))
      (should (equal "rooms/%21r%3Ax/send/m.room.message/ematrix-schedule-1-abcd" endpoint))
      (should (eq 'put (plist-get args :method)))
      (should (equal "later" (alist-get 'body (json-parse-string (plist-get args :data)
                                                                  :object-type 'alist))))
      (should (ematrix-schedule--read))
      (funcall (plist-get args :then) '((event_id . "$sent")))
      (should-not (ematrix-schedule--read)))
    (should-not ematrix-sessions)))

(ert-deftest ematrix-schedule-retries-later-each-time ()
  "A failed send is tried again with the same transaction, later each time."
  (ematrix-schedule-tests--with-queue
    (ematrix-schedule--write (list (ematrix-schedule-tests--entry)))
    (ematrix-schedule--fire "1-abcd")
    (funcall (plist-get (cdar calls) :else) 'network-error)
    (should (= 60 (caar timers)))
    (should (= 1 (plist-get (car (ematrix-schedule--read)) :attempts)))
    (ematrix-schedule--fire "1-abcd")
    (funcall (plist-get (cdar calls) :else) 'network-error)
    (should (= 120 (caar timers)))
    (should (equal (caadr calls) (caar calls)))
    ;; Cancelled while being sent: a failure does not queue it again.
    (ematrix-schedule--fire "1-abcd")
    (ematrix-schedule--cancel "1-abcd")
    (funcall (plist-get (cdar calls) :else) 'network-error)
    (should-not (ematrix-schedule--read))))

(ert-deftest ematrix-schedule-no-session-is-a-failure-to-retry ()
  "With no session to send with, the message stays queued, to try again."
  (ematrix-schedule-tests--with-queue
    (ematrix-schedule--write (list (ematrix-schedule-tests--entry :user-id "@other:x")))
    (ematrix-schedule--fire "1-abcd")
    (should-not calls)
    (should (ematrix-schedule--read))
    (should (= 60 (caar timers)))))

(ert-deftest ematrix-schedule-mode-arms-the-queue ()
  "The mode arms what is queued; what is overdue is sent soon, not at once."
  (ematrix-schedule-tests--with-queue
    (ematrix-schedule--write (list (ematrix-schedule-tests--entry :time (- (float-time) 86400))
                                   (ematrix-schedule-tests--entry :id "2-ef01")))
    (ematrix-schedule-mode)
    (unwind-protect
        (progn
          (should (equal '(10 "1-abcd") (list (car (assoc 10 timers)) (nth 2 (assoc 10 timers)))))
          (should (= 2 (hash-table-count ematrix-schedule--timers))))
      (ematrix-schedule-mode -1))
    (should (= 0 (hash-table-count ematrix-schedule--timers)))))

(ert-deftest ematrix-schedule-from-a-compose-buffer ()
  "A compose buffer's message is scheduled as a reply, and the buffer closed."
  (ematrix-schedule-tests--with-queue
    (let* ((ematrix-room-drafts-file (expand-file-name "drafts.eld" directory))
           (ematrix-room-compose-buffer-display-action '(display-buffer-same-window))
           (session (make-ematrix-session :user (make-ematrix-user :id "@me:x")
                                          :events (make-hash-table :test #'equal)))
           (room (make-ematrix-room :id "!r:x" :display-name "Room"))
           (parent (make-ematrix-event :id "$parent" :type "m.room.message"
                                       :sender (make-ematrix-user :id "@bob:x")
                                       :content '((msgtype . "m.text") (body . "question")))))
      (let ((ematrix-room room) (ematrix-session session))
        (ematrix-room-compose-message room session))
      (setq-local ematrix-room-replying-to-event parent)
      (insert "the answer")
      (let ((compose (current-buffer)))
        (cl-letf (((symbol-function 'ematrix-view-room) #'ignore))
          (ematrix-room-schedule-message (time-add nil 3600) nil))
        (should-not (buffer-live-p compose)))
      (let ((content (plist-get (car (ematrix-schedule--read)) :content)))
        (should (equal "the answer" (alist-get "body" content nil nil #'equal)))
        (should (equal "$parent" (map-nested-elt (alist-get "m.relates_to" content nil nil #'equal)
                                                 '("m.in_reply_to" "event_id")))))
      (should-not (ematrix-room--draft room session nil)))))

(provide 'ematrix-schedule-tests)

;;; ematrix-schedule-tests.el ends here
