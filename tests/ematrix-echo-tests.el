;;; ematrix-echo-tests.el --- Tests for local echo  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(defmacro ematrix-echo-tests--with-room (&rest body)
  "Evaluate BODY in a room buffer, with `session', `room' and `api-calls' bound.
`ematrix-api' is stubbed: it records its calls (ENDPOINT . ARGS) in `api-calls'."
  (declare (indent 0) (debug t))
  `(let* ((ematrix-room-avatars nil)
          (ematrix-room-mark-rooms-read nil)
          (inhibit-message t)
          (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                         :transaction-id 1
                                         :events (make-hash-table :test #'equal)))
          (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
          (api-calls nil)
          (buffer nil))
     (cl-letf (((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args) (push (cons endpoint args) api-calls))))
       (unwind-protect
           (progn
             (setf buffer (ematrix-room--buffer session room "*ematrix echo test*"))
             (with-current-buffer buffer ,@body))
         (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun ematrix-echo-tests--last-text ()
  "Return the text of the last event in the current buffer."
  (let ((node (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
    (buffer-substring-no-properties (ewoc-location node)
                                    (or (and (ewoc-next ematrix-ewoc node)
                                             (ewoc-location (ewoc-next ematrix-ewoc node)))
                                        (point-max)))))

(ert-deftest ematrix-echo-appears-and-is-replaced ()
  (ematrix-echo-tests--with-room
    (ematrix-room-send-message room session :body "hello")
    (should (string-match-p "hello ⏱" (ematrix-echo-tests--last-text)))
    (let ((txn-id (alist-get 'txn-id (ematrix-event-local
                                       (ewoc-data (ematrix-room--ewoc-last-matching
                                                   ematrix-ewoc #'ematrix-event-p))))))
      ;; The server confirms it...
      (funcall (plist-get (cdar api-calls) :then) '((event_id . "$sent")))
      ;; ... and it comes back in a sync.
      (ematrix-room--process-events
       (list (make-ematrix-event :id "$sent" :type "m.room.message"
                                 :sender (ematrix-session-user session) :origin-server-ts 2
                                 :content '((msgtype . "m.text") (body . "hello"))
                                 :unsigned `((transaction_id . ,txn-id))))))
    (should-not (string-match-p "⏱" (buffer-string)))
    ;; Replaced, not added.
    (let (ids)
      (ewoc-map (lambda (data) (when (ematrix-event-p data) (push (ematrix-event-id data) ids)) nil)
                ematrix-ewoc)
      (should (equal '("$sent") ids)))))

(ert-deftest ematrix-echo-failure-retry-discard ()
  (ematrix-echo-tests--with-room
    (ematrix-room-send-message room session :body "oops")
    (funcall (plist-get (cdar api-calls) :else) (make-plz-error :message "no network"))
    (should (string-match-p "oops ✗ not sent" (ematrix-echo-tests--last-text)))
    ;; Retry: sent again, with a new transaction.
    (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
    (ematrix-room-retry-send)
    (should (= 2 (length api-calls)))
    (should (string-match-p "oops ⏱" (ematrix-echo-tests--last-text)))
    (funcall (plist-get (cdar api-calls) :else) (make-plz-error :message "no network"))
    ;; Discard.
    (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
    (ematrix-room-discard-unsent)
    (should-not (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p))))

(ert-deftest ematrix-read-style-cursor ()
  (ematrix-echo-tests--with-room
    (let ((marked nil))
      (cl-letf (((symbol-function 'ematrix-room-mark-read)
                 (lambda (_room _session &rest args)
                   (push (ematrix-event-id (plist-get args :read-event)) marked)
                   nil)))
        (ematrix-room--process-events
         (cl-loop for i from 1 to 60
                  collect (make-ematrix-event
                           :id (format "$e%d" i) :type "m.room.message"
                           :sender (make-ematrix-user :id "@them:example.org")
                           :origin-server-ts i
                           :content `((msgtype . "m.text") (body . ,(format "message %d" i))))))
        (set-window-buffer (selected-window) buffer)
        (cl-labels ((location (id)
                      (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc
                                       (lambda (data) (and (ematrix-event-p data)
                                                           (equal id (ematrix-event-id data))))))))
          (let ((ematrix-room-read-style 'cursor)
                (window-end (location "$e20")))
            (cl-letf (((symbol-function 'window-end) (lambda (&rest _) window-end)))
              ;; Point on the 10th message; the window shows up to the 20th.
              (goto-char (location "$e10"))
              (ematrix-room-update-read-receipt (selected-window))
              (should (equal marked '("$e10")))
              ;; Point further on.
              (goto-char (1+ (location "$e15")))
              (ematrix-room-update-read-receipt (selected-window))
              (should (equal (car marked) "$e15"))
              ;; The window at the end of the buffer: all is read.
              (setf window-end (point-max))
              (ematrix-room-update-read-receipt (selected-window))
              (should (equal (car marked) "$e60")))))))))

(ert-deftest ematrix-room-nodeless-batch-places-no-timestamp-headers ()
  "Typing and receipts alone do not walk the buffer to place timestamp headers."
  (ematrix-echo-tests--with-room
    (let ((walks 0)
          (them (make-ematrix-user :id "@them:example.org")))
      (cl-letf (((symbol-function 'ematrix-room--insert-ts-headers)
                 (lambda (&rest _) (cl-incf walks))))
        (ematrix-room--process-events
         (list (make-ematrix-event :type "m.typing" :content '((user_ids . ["@them:example.org"])))
               (make-ematrix-event :type "m.receipt" :content nil)))
        (should (= 0 walks))
        (ematrix-room--process-events
         (vector (make-ematrix-event :type "m.typing" :content '((user_ids . [])))
                 (make-ematrix-event :id "$m" :type "m.room.message" :sender them
                                     :origin-server-ts 1
                                     :content '((msgtype . "m.text") (body . "hi")))))
        (should (= 1 walks))))))

(provide 'ematrix-echo-tests)

;;; ematrix-echo-tests.el ends here
