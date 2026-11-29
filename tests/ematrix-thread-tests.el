;;; ematrix-thread-tests.el --- Tests for threads  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)
(require 'json)

(require 'ematrix)

(defun ematrix-thread-tests--session ()
  "Return a fresh session struct."
  (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                        :server (make-ematrix-server :name "example.org")
                        :transaction-id 1
                        :events (make-hash-table :test #'equal)))

(defvar ematrix-thread-tests--ts 0
  "Timestamp of the last test event made.")

(defun ematrix-thread-tests--event (id body &optional root)
  "Return a raw message event with ID and BODY, in the thread of ROOT if given.
Each event made is later than the one before."
  `((type . "m.room.message") (event_id . ,id) (sender . "@bob:example.org")
    (origin_server_ts . ,(cl-incf ematrix-thread-tests--ts))
    (content (msgtype . "m.text") (body . ,body)
             ,@(when root `((m.relates_to (rel_type . "m.thread") (event_id . ,root)
                                          (is_falling_back . t)
                                          (m.in_reply_to (event_id . ,root))))))))

(defun ematrix-thread-tests--ids (buffer)
  "Return the IDs of the events in BUFFER's ewoc, in order."
  (with-current-buffer buffer
    (let (ids)
      (ewoc-map (lambda (data) (when (ematrix-event-p data) (push (ematrix-event-id data) ids)) nil)
                ematrix-ewoc)
      (nreverse ids))))

(ert-deftest ematrix-thread-relations ()
  (should (equal '(("rel_type" . "m.thread") ("event_id" . "$root") ("is_falling_back" . t)
                   ("m.in_reply_to" ("event_id" . "$latest")))
                 (ematrix-thread-relation "$root" "$latest")))
  (should (equal :json-false (alist-get "is_falling_back"
                                        (ematrix-thread-relation "$root" "$latest" "$r")
                                        nil nil #'equal))))

(ert-deftest ematrix-thread-sending-into-a-thread ()
  (let (data)
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session _endpoint &rest args) (setf data (plist-get args :data)))))
      (ematrix-send-message (make-ematrix-room :id "!r:example.org") (ematrix-thread-tests--session)
                            :body "in the thread" :thread '("$root" . "$latest")))
    (let ((relation (alist-get 'm.relates_to (json-parse-string data :object-type 'alist))))
      (should (equal "m.thread" (alist-get 'rel_type relation)))
      (should (equal "$root" (alist-get 'event_id relation)))
      (should (equal "$latest" (map-nested-elt relation '(m.in_reply_to event_id)))))))

(ert-deftest ematrix-thread-buffer ()
  (let* ((session (ematrix-thread-tests--session))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (ematrix-room-avatars nil)
         buffer)
    (cl-letf* ((root (ematrix-thread-tests--event "$root" "the root"))
               (replies (vector (ematrix-thread-tests--event "$r1" "first" "$root")
                                (ematrix-thread-tests--event "$r2" "second" "$root")))
               ((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args)
                  (funcall (plist-get args :then)
                           (if (string-match-p "/event/" endpoint)
                               root
                             `((chunk . ,replies)))))))
      (unwind-protect
          (progn
            (setf buffer (ematrix-thread--buffer "$root" room session))
            (should (equal '("$root" "$r1" "$r2") (ematrix-thread-tests--ids buffer)))
            (with-current-buffer buffer
              (should (derived-mode-p 'ematrix-thread-mode))
              (should (equal '("$root" . "$r2") (ematrix-room--thread-target room))))
            ;; The same buffer again.
            (should (eq buffer (ematrix-thread--buffer "$root" room session)))
            ;; New messages of the thread go into it; others do not.
            (ematrix-thread-update-buffers
             room (list (ematrix--make-event (ematrix-thread-tests--event "$r3" "third" "$root"))
                        (ematrix--make-event (ematrix-thread-tests--event "$other" "elsewhere"))))
            (should (equal '("$root" "$r1" "$r2" "$r3") (ematrix-thread-tests--ids buffer))))
        (when buffer (kill-buffer buffer))))))

(ert-deftest ematrix-thread-marks-in-the-room ()
  (let* ((session (ematrix-thread-tests--session))
         (reply (ematrix--make-event (ematrix-thread-tests--event "$r1" "first" "$root")))
         (root (ematrix--make-event (ematrix-thread-tests--event "$root" "the root"))))
    (setf (ematrix-event-unsigned root) '((m.relations (m.thread (count . 2)))))
    (should (string-prefix-p "🧵 first"
                             (substring-no-properties
                              (ematrix-room--format-message-body reply session))))
    (should (string-suffix-p "🧵 2 replies"
                             (substring-no-properties
                              (ematrix-room--format-message-body root session))))))

(provide 'ematrix-thread-tests)

;;; ematrix-thread-tests.el ends here
