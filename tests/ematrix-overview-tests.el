;;; ematrix-overview-tests.el --- Tests for room pages and power levels  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-room-overview)

(defun ematrix-overview-tests--state (type content &optional sender state-key)
  "Return a state event of TYPE with CONTENT, from SENDER (an ID)."
  (make-ematrix-event :id (format "$%s" (random)) :type type :content content
                      :state-key (or state-key "")
                      :sender (make-ematrix-user :id (or sender "@admin:example.org"))))

(defun ematrix-overview-tests--room (&rest state)
  "Return a room with STATE events (newest first)."
  (make-ematrix-room :id "!r:example.org" :display-name "Room" :status 'join :state state))

(defvar ematrix-overview-tests--levels
  '((users (@admin:example.org . 100) (@mod:example.org . 50))
    (users_default . 0)
    (events (m.room.name . 50) (m.room.pinned_events . 0))
    (state_default . 50) (kick . 50) (ban . 100) (invite . 0)))

(defun ematrix-overview-tests--session (user-id)
  "Return a session for USER-ID."
  (make-ematrix-session :user (make-ematrix-user :id user-id)
                        :events (make-hash-table :test #'equal)))

(ert-deftest ematrix-power-levels ()
  (let ((room (ematrix-overview-tests--room
               (ematrix-overview-tests--state "m.room.power_levels" ematrix-overview-tests--levels)
               (ematrix-overview-tests--state "m.room.create" '((room_version . "10"))))))
    (should (= 100 (ematrix--user-power-level room "@admin:example.org")))
    (should (= 50 (ematrix--user-power-level room "@mod:example.org")))
    (should (= 0 (ematrix--user-power-level room "@nobody:example.org")))
    (should (= 50 (ematrix--required-power-level room 'state "m.room.topic")))
    (should (= 0 (ematrix--required-power-level room 'state "m.room.pinned_events")))
    (should (= 0 (ematrix--required-power-level room 'event "m.room.message")))
    (should (= 50 (ematrix--required-power-level room 'redact)))
    (let ((mod (ematrix-overview-tests--session "@mod:example.org"))
          (nobody (ematrix-overview-tests--session "@nobody:example.org")))
      (should (ematrix--can-p room mod 'kick))
      (should-not (ematrix--can-p room mod 'ban))
      (should (ematrix--can-p room nobody 'state "m.room.pinned_events"))
      (should-not (ematrix--can-p room nobody 'state "m.room.name"))
      (should (ematrix--can-p room nobody 'invite)))))

(ert-deftest ematrix-power-levels-without-event ()
  (let ((room (ematrix-overview-tests--room
               (ematrix-overview-tests--state "m.room.create" '((room_version . "10"))
                                              "@creator:example.org"))))
    (should (= 100 (ematrix--user-power-level room "@creator:example.org")))
    (should (= 0 (ematrix--user-power-level room "@other:example.org")))
    ;; Without power levels, anyone may send state.
    (should (ematrix--can-p room (ematrix-overview-tests--session "@other:example.org")
                            'state "m.room.name"))))

(ert-deftest ematrix-power-levels-creators-v12 ()
  (let ((room (ematrix-overview-tests--room
               (ematrix-overview-tests--state "m.room.power_levels" ematrix-overview-tests--levels)
               (ematrix-overview-tests--state
                "m.room.create" '((room_version . "12")
                                  (additional_creators . ["@co:example.org"]))
                "@creator:example.org"))))
    (should (= ematrix--infinite-power-level
               (ematrix--user-power-level room "@creator:example.org")))
    (should (= ematrix--infinite-power-level (ematrix--user-power-level room "@co:example.org")))
    (should (= 100 (ematrix--user-power-level room "@admin:example.org")))))

(ert-deftest ematrix-room-state-event-prefers-timeline ()
  (let ((room (ematrix-overview-tests--room
               (ematrix-overview-tests--state "m.room.topic" '((topic . "old"))))))
    (push (ematrix-overview-tests--state "m.room.topic" '((topic . "new")))
          (ematrix-room-timeline room))
    (should (equal "new" (alist-get 'topic (ematrix-event-content
                                           (ematrix--room-state-event room "m.room.topic")))))
    (should-not (ematrix--room-state-event room "m.room.topic" "other"))))

(ert-deftest ematrix-replaced-room-refuses-to-send ()
  (let ((room (ematrix-overview-tests--room
               (ematrix-overview-tests--state "m.room.tombstone"
                                              '((body . "moved") (replacement_room . "!new:example.org")))
               (ematrix-overview-tests--state "m.room.create"
                                              '((predecessor (room_id . "!old:example.org"))))))
        (session (ematrix-overview-tests--session "@me:example.org"))
        (sent nil))
    (should (equal "!new:example.org" (ematrix--room-replacement room)))
    (should (equal "!old:example.org" (ematrix--room-predecessor room)))
    (cl-letf (((symbol-function 'ematrix-api) (lambda (&rest _) (setf sent t))))
      (should-error (ematrix-send-message room session :body "hello") :type 'user-error)
      (should-not sent))))

(ert-deftest ematrix-room-overview-renders ()
  (let* ((room (ematrix-overview-tests--room
                (ematrix-overview-tests--state "m.room.pinned_events" '((pinned . ["$pinned"])))
                (ematrix-overview-tests--state "m.room.power_levels" ematrix-overview-tests--levels)
                (ematrix-overview-tests--state "m.room.encryption"
                                               '((algorithm . "m.megolm.v1.aes-sha2")))
                (ematrix-overview-tests--state "m.room.tombstone"
                                               '((replacement_room . "!new:example.org")))
                (ematrix-overview-tests--state "m.room.create"
                                               '((room_version . "10")
                                                 (predecessor (room_id . "!old:example.org"))))))
         (session (ematrix-overview-tests--session "@nobody:example.org"))
         (ematrix-users (make-hash-table :test #'equal))
         (pinned (make-ematrix-event :id "$pinned" :type "m.room.message"
                                     :sender (make-ematrix-user :id "@mod:example.org")
                                     :content '((msgtype . "m.text") (body . "Read the rules")))))
    (puthash "$pinned" pinned (ematrix-session-events session))
    (puthash "@mod:example.org" (cons "$pinned" 1700000000000) (ematrix-room-receipts room))
    (cl-letf (((symbol-function 'ematrix-room-notification-state) (lambda (&rest _) nil))
              ((symbol-function 'pop-to-buffer) #'set-buffer))
      (ematrix-room-overview room session)
      (unwind-protect
          (let ((text (buffer-string)))
            (should (string-match-p "Encryption: on (m.megolm.v1.aes-sha2)" text))
            (should (string-match-p "Replaces: !old:example.org" text))
            (should (string-match-p "Replaced by: !new:example.org" text))
            (should (string-match-p "Pinned messages (1)" text))
            (should (string-match-p "Read the rules \\[Go to\\] \\[Unpin\\]" text))
            (should (string-match-p "Read receipts (1)" text))
            (should (string-match-p "Your power level: 0" text))
            ;; Gating: renaming is not allowed (dimmed, not a button); inviting is.
            (goto-char (point-min))
            (search-forward "[Rename]")
            (should (eq 'shadow (get-text-property (1- (point)) 'face)))
            (should-not (button-at (1- (point))))
            (search-forward "[Invite]")
            (should (button-at (1- (point))))
            (search-forward "[Kick]")
            (should-not (button-at (1- (point)))))
        (kill-buffer)))))

(ert-deftest ematrix-room-create-event-links-predecessor ()
  (let* ((room (ematrix-overview-tests--room))
         (session (ematrix-overview-tests--session "@me:example.org"))
         (text (ematrix-room--format-create-event
                (ematrix-overview-tests--state "m.room.create"
                                               '((predecessor (room_id . "!old:example.org")))
                                               "@creator:example.org")
                room session)))
    (should (string-match-p "created the room\\.  It continues an older one: !old:example.org"
                            (substring-no-properties text)))))

(provide 'ematrix-overview-tests)

;;; ematrix-overview-tests.el ends here
