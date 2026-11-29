;;; ement-sync-tests.el --- Characterization tests for sync processing  -*- lexical-binding: t; -*-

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
;; through `ement--sync-callback' and pin down the resulting session
;; and room state, so that refactoring the sync pipeline (e.g. to add
;; sliding sync) can be checked against the existing behaviour.

;;; Code:

(require 'ert)
(require 'map)

(require 'ement)

(defvar ement-sync-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this file.")

(defun ement-sync-tests--read (name)
  "Return parsed JSON fixture NAME, as `ement--sync' would parse it."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name (concat "fixtures/" name) ement-sync-tests--directory))
    (goto-char (point-min))
    (ement--json-parse-buffer)))

(defun ement-sync-tests--session ()
  "Return a fresh session struct for tests."
  (make-ement-session
   :user (make-ement-user :id "@me:example.org" :username "me")
   :server (make-ement-server :name "example.org" :uri-prefix "https://example.org")
   :events (make-hash-table :test #'equal)))

(defun ement-sync-tests--room (session id)
  "Return the room with ID in SESSION."
  (cl-find id (ement-session-rooms session) :key #'ement-room-id :test #'equal))

(defmacro ement-sync-tests--with-environment (&rest body)
  "Evaluate BODY with sync side effects isolated.
Binds `retro-calls' to a list of the argument lists of calls to
`ement-room-retro-to-token', and `initial-hook-calls' to the
sessions `ement-after-initial-sync-hook' was run with."
  (declare (indent defun) (debug t))
  `(let ((ement-users (make-hash-table :test #'equal))
         (ement-syncs nil)
         (ement-sync-callback-hook nil)
         (ement-event-hook '(ement--process-event ement--put-event))
         (ement-room-avatars nil)
         (ement-auto-sync t)
         (inhibit-message t)
         (retro-calls nil)
         (initial-hook-calls nil))
     (let ((ement-after-initial-sync-hook
            (list (lambda (session) (push session initial-hook-calls)))))
       (cl-letf (((symbol-function 'ement-room-retro-to-token)
                  (lambda (&rest args) (push args retro-calls))))
         ,@body))))

(ert-deftest ement-sync-v3-initial ()
  (ement-sync-tests--with-environment
    (let ((session (ement-sync-tests--session)))
      (ement--sync-callback session (ement-sync-tests--read "sync-v3-initial.json"))
      ;; Session.
      (should (equal "s1_initial" (ement-session-next-batch session)))
      (should (ement-session-has-synced-p session))
      (should (equal (list session) initial-hook-calls))
      (should (cl-find "m.direct" (ement-session-account-data session)
                       :key (lambda (event) (alist-get 'type event)) :test #'equal))
      (should (= 3 (length (ement-session-rooms session))))
      ;; Joined room.
      (let ((room (ement-sync-tests--room session "!room:example.org")))
        (should (eq 'join (ement-room-status room)))
        (should (equal "Test Room" (ement-room-display-name room)))
        (should (equal "A topic" (ement-room-topic room)))
        (should (gethash "@bob:example.org" (ement-room-members room)))
        (should (gethash "@me:example.org" (ement-room-members room)))
        ;; Timeline and state lists have the newest event at the head.
        (should (equal '("$msg2" "$msg1")
                       (mapcar #'ement-event-id (ement-room-timeline room))))
        (should (equal "$m-bob" (ement-event-id (car (ement-room-state room)))))
        (should (= 5 (length (ement-room-state room))))
        (should (= 3000 (ement-room-latest-ts room)))
        (should (equal "t_prev_room" (ement-room-prev-batch room)))
        (should (equal 1 (alist-get 'notification_count (ement-room-unread-notifications room))))
        (should (equal 0 (alist-get 'highlight_count (ement-room-unread-notifications room))))
        (should (equal '("@bob:example.org")
                       (append (alist-get 'm.heroes (ement-room-summary room)) nil)))
        (should (equal 2 (alist-get 'm.joined_member_count (ement-room-summary room))))
        (should (alist-get "m.fully_read" (ement-room-account-data room) nil nil #'equal))
        (should (alist-get "m.tag" (ement-room-account-data room) nil nil #'equal))
        ;; Queues consumed by `ement--update-room-buffers'.
        (should (equal '("$msg1" "$msg2")
                       (mapcar #'ement-event-id (alist-get 'new-events (ement-room-local room)))))
        (should (= 2 (length (alist-get 'new-account-data-events (ement-room-local room)))))
        (should (equal '("m.receipt") (mapcar #'ement-event-type (ement-room-ephemeral room))))
        ;; Receipt handler.
        (should (equal '("$msg2" . 3500)
                       (gethash "@bob:example.org" (ement-room-receipts room))))
        ;; Event table.
        (dolist (id '("$create" "$name" "$m-me" "$m-bob" "$msg1" "$msg2"))
          (should (gethash id (ement-session-events session)))))
      ;; Invited room.
      (let ((room (ement-sync-tests--room session "!invited:example.org")))
        (should (eq 'invite (ement-room-status room)))
        (should (= 2 (length (ement-room-invite-state room))))
        (should (null (ement-room-timeline room))))
      ;; Left room.
      (let ((room (ement-sync-tests--room session "!left:example.org")))
        (should (eq 'leave (ement-room-status room)))
        (should (equal '("$leave") (mapcar #'ement-event-id (ement-room-timeline room)))))
      ;; No gap filling on initial sync, even though the timeline was limited.
      (should (null retro-calls)))))

(ert-deftest ement-sync-v3-incremental ()
  (ement-sync-tests--with-environment
    (let ((session (ement-sync-tests--session)))
      (ement--sync-callback session (ement-sync-tests--read "sync-v3-initial.json"))
      (ement--sync-callback session (ement-sync-tests--read "sync-v3-incremental.json"))
      (should (equal "s2_incremental" (ement-session-next-batch session)))
      (should (= 1 (length initial-hook-calls)))
      (let ((room (ement-sync-tests--room session "!room:example.org")))
        (should (equal '("$msg3" "$msg2" "$msg1")
                       (mapcar #'ement-event-id (ement-room-timeline room))))
        (should (= 4000 (ement-room-latest-ts room)))
        ;; The prev-batch token is only taken from the initial sync.
        (should (equal "t_prev_room" (ement-room-prev-batch room)))
        (should (equal 2 (alist-get 'notification_count (ement-room-unread-notifications room))))
        (should (equal 1 (alist-get 'highlight_count (ement-room-unread-notifications room))))
        (should (equal "$msg3" (ement-event-id
                                (car (alist-get 'new-events (ement-room-local room)))))))
      (should (null retro-calls)))))

(ert-deftest ement-sync-v3-limited-fills-gap ()
  (ement-sync-tests--with-environment
    (let ((session (ement-sync-tests--session)))
      (ement--sync-callback session (ement-sync-tests--read "sync-v3-initial.json"))
      (ement--sync-callback session (ement-sync-tests--read "sync-v3-limited.json"))
      (let ((room (ement-sync-tests--room session "!room:example.org")))
        ;; The gap runs from the new chunk's prev_batch back to the token
        ;; the session had before this sync.
        (should (equal (list (list room session "t_gap_start" "s1_initial"))
                       retro-calls))))))

(provide 'ement-sync-tests)

;;; ement-sync-tests.el ends here
