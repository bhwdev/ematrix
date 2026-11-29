;;; ematrix-sync-tests.el --- Characterization tests for sync processing  -*- lexical-binding: t; -*-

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

;; These tests feed recorded-shape /v3/sync responses (tests/fixtures/)
;; through `ematrix--sync-callback' and pin down the resulting session
;; and room state, so that refactoring the sync pipeline (e.g. to add
;; sliding sync) can be checked against the existing behaviour.

;;; Code:

(require 'ert)
(require 'map)

(require 'ematrix)

(defvar ematrix-sync-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this file.")

(defun ematrix-sync-tests--read (name)
  "Return parsed JSON fixture NAME, as `ematrix--sync' would parse it."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name (concat "fixtures/" name) ematrix-sync-tests--directory))
    (goto-char (point-min))
    (ematrix--json-parse-buffer)))

(defun ematrix-sync-tests--session ()
  "Return a fresh session struct for tests."
  (make-ematrix-session
   :user (make-ematrix-user :id "@me:example.org" :username "me")
   :server (make-ematrix-server :name "example.org" :uri-prefix "https://example.org")
   :events (make-hash-table :test #'equal)))

(defun ematrix-sync-tests--room (session id)
  "Return the room with ID in SESSION."
  (cl-find id (ematrix-session-rooms session) :key #'ematrix-room-id :test #'equal))

(defmacro ematrix-sync-tests--with-environment (&rest body)
  "Evaluate BODY with sync side effects isolated.
Binds `retro-calls' to a list of the argument lists of calls to
`ematrix-room-retro-to-token', and `initial-hook-calls' to the
sessions `ematrix-after-initial-sync-hook' was run with."
  (declare (indent defun) (debug t))
  `(let ((ematrix-users (make-hash-table :test #'equal))
         (ematrix-syncs nil)
         (ematrix-sync-callback-hook nil)
         (ematrix-event-hook '(ematrix--process-event ematrix--put-event))
         (ematrix-room-avatars nil)
         (ematrix-auto-sync t)
         (inhibit-message t)
         (retro-calls nil)
         (initial-hook-calls nil))
     (let ((ematrix-after-initial-sync-hook
            (list (lambda (session) (push session initial-hook-calls)))))
       (cl-letf (((symbol-function 'ematrix-room-retro-to-token)
                  (lambda (&rest args) (push args retro-calls))))
         ,@body))))

(ert-deftest ematrix-sync-v3-initial ()
  (ematrix-sync-tests--with-environment
    (let ((session (ematrix-sync-tests--session)))
      (ematrix--sync-callback session (ematrix-sync-tests--read "sync-v3-initial.json"))
      ;; Session.
      (should (equal "s1_initial" (ematrix-session-next-batch session)))
      (should (ematrix-session-has-synced-p session))
      (should (equal (list session) initial-hook-calls))
      (should (cl-find "m.direct" (ematrix-session-account-data session)
                       :key (lambda (event) (alist-get 'type event)) :test #'equal))
      (should (= 3 (length (ematrix-session-rooms session))))
      ;; Joined room.
      (let ((room (ematrix-sync-tests--room session "!room:example.org")))
        (should (eq 'join (ematrix-room-status room)))
        (should (equal "Test Room" (ematrix-room-display-name room)))
        (should (equal "A topic" (ematrix-room-topic room)))
        (should (gethash "@bob:example.org" (ematrix-room-members room)))
        (should (gethash "@me:example.org" (ematrix-room-members room)))
        ;; Timeline and state lists have the newest event at the head.
        (should (equal '("$msg2" "$msg1")
                       (mapcar #'ematrix-event-id (ematrix-room-timeline room))))
        (should (equal "$m-bob" (ematrix-event-id (car (ematrix-room-state room)))))
        (should (= 5 (length (ematrix-room-state room))))
        (should (= 3000 (ematrix-room-latest-ts room)))
        (should (equal "t_prev_room" (ematrix-room-prev-batch room)))
        (should (equal 1 (alist-get 'notification_count (ematrix-room-unread-notifications room))))
        (should (equal 0 (alist-get 'highlight_count (ematrix-room-unread-notifications room))))
        (should (equal '("@bob:example.org")
                       (append (alist-get 'm.heroes (ematrix-room-summary room)) nil)))
        (should (equal 2 (alist-get 'm.joined_member_count (ematrix-room-summary room))))
        (should (alist-get "m.fully_read" (ematrix-room-account-data room) nil nil #'equal))
        (should (alist-get "m.tag" (ematrix-room-account-data room) nil nil #'equal))
        ;; Queues consumed by `ematrix--update-room-buffers'.
        (should (equal '("$msg1" "$msg2")
                       (mapcar #'ematrix-event-id (alist-get 'new-events (ematrix-room-local room)))))
        (should (= 2 (length (alist-get 'new-account-data-events (ematrix-room-local room)))))
        (should (equal '("m.receipt") (mapcar #'ematrix-event-type (ematrix-room-ephemeral room))))
        ;; Receipt handler.
        (should (equal '("$msg2" . 3500)
                       (gethash "@bob:example.org" (ematrix-room-receipts room))))
        ;; Event table.
        (dolist (id '("$create" "$name" "$m-me" "$m-bob" "$msg1" "$msg2"))
          (should (gethash id (ematrix-session-events session)))))
      ;; Invited room.
      (let ((room (ematrix-sync-tests--room session "!invited:example.org")))
        (should (eq 'invite (ematrix-room-status room)))
        (should (= 2 (length (ematrix-room-invite-state room))))
        (should (null (ematrix-room-timeline room))))
      ;; Left room.
      (let ((room (ematrix-sync-tests--room session "!left:example.org")))
        (should (eq 'leave (ematrix-room-status room)))
        (should (equal '("$leave") (mapcar #'ematrix-event-id (ematrix-room-timeline room)))))
      ;; No gap filling on initial sync, even though the timeline was limited.
      (should (null retro-calls)))))

(ert-deftest ematrix-sync-v3-incremental ()
  (ematrix-sync-tests--with-environment
    (let ((session (ematrix-sync-tests--session)))
      (ematrix--sync-callback session (ematrix-sync-tests--read "sync-v3-initial.json"))
      (ematrix--sync-callback session (ematrix-sync-tests--read "sync-v3-incremental.json"))
      (should (equal "s2_incremental" (ematrix-session-next-batch session)))
      (should (= 1 (length initial-hook-calls)))
      (let ((room (ematrix-sync-tests--room session "!room:example.org")))
        (should (equal '("$msg3" "$msg2" "$msg1")
                       (mapcar #'ematrix-event-id (ematrix-room-timeline room))))
        (should (= 4000 (ematrix-room-latest-ts room)))
        ;; The prev-batch token is only taken from the initial sync.
        (should (equal "t_prev_room" (ematrix-room-prev-batch room)))
        (should (equal 2 (alist-get 'notification_count (ematrix-room-unread-notifications room))))
        (should (equal 1 (alist-get 'highlight_count (ematrix-room-unread-notifications room))))
        (should (equal "$msg3" (ematrix-event-id
                                (car (alist-get 'new-events (ematrix-room-local room)))))))
      (should (null retro-calls)))))

(ert-deftest ematrix-sync-v3-limited-fills-gap ()
  (ematrix-sync-tests--with-environment
    (let ((session (ematrix-sync-tests--session)))
      (ematrix--sync-callback session (ematrix-sync-tests--read "sync-v3-initial.json"))
      (ematrix--sync-callback session (ematrix-sync-tests--read "sync-v3-limited.json"))
      (let ((room (ematrix-sync-tests--room session "!room:example.org")))
        ;; The gap runs from the new chunk's prev_batch back to the token
        ;; the session had before this sync.
        (should (equal (list (list room session "t_gap_start" "s1_initial"))
                       retro-calls))))))

(ert-deftest ematrix-sync-push-dedup ()
  "With :dedup, events the session has already are not pushed again."
  (ematrix-sync-tests--with-environment
    (let* ((session (ematrix-sync-tests--session))
           (room (ematrix--room-for-id session "!r:example.org"))
           (events (vector '((type . "m.room.message") (event_id . "$a")
                             (sender . "@bob:example.org") (origin_server_ts . 1)
                             (content (msgtype . "m.text") (body . "a"))))))
      (ematrix--push-state-and-timeline room session nil events)
      (ematrix--push-state-and-timeline room session nil events :dedup t)
      (should (equal '("$a") (mapcar #'ematrix-event-id (ematrix-room-timeline room))))
      ;; Without it, they are.
      (ematrix--push-state-and-timeline room session nil events)
      (should (= 2 (length (ematrix-room-timeline room))))
      ;; The same room is found again.
      (should (eq room (ematrix--room-for-id session "!r:example.org"))))))

(provide 'ematrix-sync-tests)

;;; ematrix-sync-tests.el ends here
