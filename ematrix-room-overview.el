;;; ematrix-room-overview.el --- A room's page  -*- lexical-binding: t; -*-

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

;; `ematrix-room-overview' (r o in a room) shows a room's page: its
;; name, topic, avatar, encryption, members, the user's power level,
;; notification setting, the rooms it replaced or was replaced by, its
;; pinned messages (to go to or unpin), how far its members have read,
;; and buttons for what the user may do in it: only the actions the
;; room's power levels allow are offered.

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-lib)
(require 'ematrix-room)
(require 'ematrix-structs)

(defvar ematrix-users)
(declare-function ematrix--make-event "ematrix")

(defvar ematrix-room-overview-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'ematrix-room-overview-refresh)
    (define-key map (kbd "TAB") #'forward-button)
    (define-key map (kbd "<backtab>") #'backward-button)
    map)
  "Keymap for `ematrix-room-overview-mode'.")

(define-derived-mode ematrix-room-overview-mode special-mode "Ematrix-Room-Overview"
  "Major mode for a room's page, made by `ematrix-room-overview'.
Room commands used in it apply to its room.")

;;;###autoload
(defun ematrix-room-overview (room session)
  "Show ROOM's page on SESSION, with what can be done in it.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  (interactive (ematrix-with-room-and-session (list ematrix-room ematrix-session)))
  (let ((buffer (get-buffer-create
                 (format "*Ematrix room: %s*" (or (ematrix-room-display-name room)
                                                  (ematrix-room-id room))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ematrix-room-overview-mode)
        (ematrix-room-overview-mode))
      ;; So that room commands apply to this room.
      (setq-local ematrix-room room
                  ematrix-session session)
      (ematrix-room-overview-refresh))
    (pop-to-buffer buffer)))

(defun ematrix-room-overview-refresh ()
  "Show the current room's page again."
  (interactive)
  (let ((inhibit-read-only t)
        (point (point)))
    (erase-buffer)
    (ematrix-room-overview--insert ematrix-room ematrix-session)
    (goto-char (min point (point-max)))))

;;;; Rendering

(defun ematrix-room-overview--button (label action)
  "Return a button LABEL calling ACTION (a function of no arguments).
The page is shown again afterwards."
  (ematrix--button-buttonize
   (format "[%s]" label)
   (lambda (_)
     (let ((buffer (current-buffer)))
       (funcall action)
       (when (and (buffer-live-p buffer)
                  (with-current-buffer buffer (derived-mode-p 'ematrix-room-overview-mode)))
         (with-current-buffer buffer (ematrix-room-overview-refresh)))))))

(defmacro ematrix-room-overview--gated-button (label allowed &rest body)
  "Return a button LABEL doing BODY, or LABEL dimmed unless ALLOWED."
  (declare (indent 2) (debug (form form body)))
  `(if ,allowed
       (ematrix-room-overview--button ,label (lambda () ,@body))
     (propertize (format "[%s]" ,label) 'face 'shadow
                 'help-echo "Your power level in this room does not allow it")))

(defun ematrix-room-overview--heading (string)
  "Return STRING as a heading."
  (propertize string 'face 'bold))

(defun ematrix-room-overview--role (level)
  "Return the name of power LEVEL."
  (cond ((eql level ematrix--infinite-power-level) "creator")
        ((>= level 100) (format "administrator (%d)" level))
        ((>= level 50) (format "moderator (%d)" level))
        (t (format "%d" level))))

(defun ematrix-room-overview--insert (room session)
  "Insert the page of ROOM on SESSION."
  (pcase-let* (((cl-struct ematrix-room (id room-id) display-name topic canonical-alias
                           members status)
                room)
               (user-id (ematrix-user-id (ematrix-session-user session)))
               (encryption (ematrix--room-state-event room "m.room.encryption"))
               (join-rule (when-let* ((event (ematrix--room-state-event room "m.room.join_rules")))
                            (alist-get 'join_rule (ematrix-event-content event))))
               (visibility (when-let* ((event (ematrix--room-state-event
                                               room "m.room.history_visibility")))
                             (alist-get 'history_visibility (ematrix-event-content event))))
               (predecessor (ematrix--room-predecessor room))
               (replacement (ematrix--room-replacement room))
               (via-self (ensure-list (ematrix-room--server-of user-id))))
    (cl-flet ((can (action &optional type) (ematrix--can-p room session action type)))
      (insert (propertize (or display-name canonical-alias room-id) 'face '(:inherit bold :height 1.4))
              " " (ematrix-room-overview--gated-button "Rename" (can 'state "m.room.name")
                    (call-interactively #'ematrix-room-set-name))
              "\n\n")
      (insert (ematrix-room-overview--heading "Topic: ")
              (or topic (propertize "none" 'face 'shadow)) " "
              (ematrix-room-overview--gated-button "Set" (can 'state "m.room.topic")
                (call-interactively #'ematrix-room-set-topic))
              "\n")
      (insert (ematrix-room-overview--heading "Avatar: ")
              (or (ematrix-room-avatar room) "") " "
              (ematrix-room-overview--gated-button "Set" (can 'state "m.room.avatar")
                (call-interactively #'ematrix-room-set-avatar))
              "\n")
      (insert (ematrix-room-overview--heading "ID: ") room-id "\n")
      (when canonical-alias
        (insert (ematrix-room-overview--heading "Alias: ") canonical-alias "\n"))
      (insert (ematrix-room-overview--heading "Status: ")
              (pcase status ('join "joined") ('invite "invited") ('leave "left")
                     (_ (format "%s" status)))
              "\n")
      (insert (ematrix-room-overview--heading "Encryption: ")
              (if encryption
                  (propertize (format "on (%s)" (alist-get 'algorithm (ematrix-event-content encryption)))
                              'face 'success)
                "off")
              "\n")
      (when join-rule
        (insert (ematrix-room-overview--heading "Who may join: ") join-rule "\n"))
      (when visibility
        (insert (ematrix-room-overview--heading "History visible to: ") visibility "\n"))
      (insert (ematrix-room-overview--heading "Members: ")
              (format "%s joined" (or (map-elt (ematrix-room-summary room) 'm.joined_member_count)
                                      (hash-table-count members)))
              (if-let* ((invited (map-elt (ematrix-room-summary room) 'm.invited_member_count))
                        ((> invited 0)))
                  (format ", %s invited" invited)
                "")
              " "
              (ematrix-room-overview--button "List" (lambda () (ematrix-list-members room session t)))
              " "
              (ematrix-room-overview--gated-button "Invite" (can 'invite)
                (call-interactively #'ematrix-invite-user))
              "\n")
      (insert (ematrix-room-overview--heading "Your power level: ")
              (ematrix-room-overview--role (ematrix--user-power-level room user-id))
              "\n")
      (insert (ematrix-room-overview--heading "Notifications: ")
              (pcase (ematrix-room-notification-state room session)
                ('nil "default") ('all-loud "all messages, loudly") ('all "all messages")
                ('mentions-and-keywords "mentions and keywords") ('none "none")
                (other (format "%s" other)))
              " "
              (ematrix-room-overview--button
               "Change" (lambda () (call-interactively #'ematrix-room-set-notification-state)))
              "\n")
      (when (or predecessor replacement)
        (insert "\n" (ematrix-room-overview--heading "Versions") "\n")
        (when predecessor
          (insert "  Replaces: " (ematrix-room--room-link predecessor session via-self) "\n"))
        (when replacement
          (insert (propertize "  Replaced by: " 'face 'font-lock-warning-face)
                  (ematrix-room--room-link replacement session via-self) "\n")))
      (ematrix-room-overview--insert-pinned room session (can 'state "m.room.pinned_events"))
      (ematrix-room-overview--insert-receipts room session)
      (insert "\n" (ematrix-room-overview--heading "Moderation") "\n  "
              (ematrix-room-overview--gated-button "Kick" (can 'kick)
                (ematrix-room-overview--moderate "Kick" #'ematrix-room-kick-user room session))
              " "
              (ematrix-room-overview--gated-button "Ban" (can 'ban)
                (ematrix-room-overview--moderate "Ban" #'ematrix-room-ban-user room session))
              " "
              (ematrix-room-overview--gated-button "Unban" (can 'ban)
                (ematrix-room-overview--moderate "Unban" #'ematrix-room-unban-user room session))
              "\n")
      (insert "\n" (ematrix-room-overview--button
                    "View messages" (lambda () (ematrix-view-room room session)))
              " "
              (ematrix-room-overview--button
               "Leave" (lambda () (ematrix-leave-room room session)))
              " "
              (ematrix-room-overview--button
               "Forget" (lambda () (ematrix-forget-room room session)))
              " "
              (ematrix-room-overview--button
               "Diagnose" (lambda () (ematrix-room-diagnose room session)))
              "\n"))))

(defun ematrix-room-overview--moderate (verb function room session)
  "Ask for a user and a reason, and call FUNCTION to VERB them in ROOM on SESSION.
FUNCTION is called like `ematrix-room-kick-user'."
  (let ((user-id (ematrix-complete-user-id :prompt (format "%s user: " verb)))
        (reason (read-string "Reason (optional): " nil nil nil 'inherit-input-method)))
    (when (yes-or-no-p (format "%s %s in %s? " verb user-id (ematrix--format-room room)))
      (funcall function user-id (ematrix-room-id room) session
               (unless (string-empty-p reason) reason)))))

(defun ematrix-room-overview--excerpt (event room)
  "Return a one-line excerpt of EVENT in ROOM."
  (let ((body (or (map-elt (ematrix-event-content event) 'body)
                  (format "[%s]" (ematrix-event-type event)))))
    (concat (propertize (ematrix--user-displayname-in room (ematrix-event-sender event))
                        'face 'ematrix-room-user)
            ": "
            (truncate-string-to-width (replace-regexp-in-string "\n" " " body) 70 nil nil "…"))))

(defun ematrix-room-overview--goto-event (room session event-id)
  "Show EVENT-ID in ROOM's buffer on SESSION."
  (ematrix-view-room room session)
  (ematrix-room-find-event event-id))

(defun ematrix-room-overview--insert-pinned (room session can-pin)
  "Insert ROOM's pinned messages on SESSION; with CAN-PIN, unpin buttons."
  (let ((ids (ematrix-room--pinned-event-ids room))
        (buffer (current-buffer)))
    (insert "\n" (ematrix-room-overview--heading (format "Pinned messages (%d)" (length ids))) "\n")
    (dolist (id ids)
      (let ((event (gethash id (ematrix-session-events session))))
        (unless event
          ;; Fetch it, then show the page again.
          (ematrix-api session (format "rooms/%s/event/%s" (url-hexify-string (ematrix-room-id room))
                                       (url-hexify-string id))
            :version "v3"
            :then (lambda (data)
                    (let ((event (ematrix--make-event data)))
                      (puthash id event (ematrix-session-events session))
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer (ematrix-room-overview-refresh)))))
            :else #'ignore))
        (insert "  "
                (if event (ematrix-room-overview--excerpt event room) (propertize id 'face 'shadow))
                " "
                (ematrix-room-overview--button
                 "Go to" (lambda () (ematrix-room-overview--goto-event room session id)))
                " "
                (if can-pin
                    (ematrix-room-overview--button
                     "Unpin" (lambda ()
                               (ematrix-room-toggle-pin (or event (make-ematrix-event :id id))
                                                        room session)))
                  "")
                "\n")))))

(defun ematrix-room-overview--insert-receipts (room session)
  "Insert how far ROOM's members have read, as SESSION knows."
  (let ((receipts (cl-loop for user-id being the hash-keys of (ematrix-room-receipts room)
                           using (hash-values receipt)
                           collect (list user-id (car receipt) (cdr receipt)))))
    (insert "\n" (ematrix-room-overview--heading (format "Read receipts (%d)" (length receipts))) "\n")
    (pcase-dolist (`(,user-id ,event-id ,ts)
                   (cl-sort receipts #'> :key (lambda (receipt) (or (nth 2 receipt) 0))))
      (let ((event (gethash event-id (ematrix-session-events session)))
            (user (gethash user-id ematrix-users)))
        (insert "  "
                (propertize (if user (ematrix--user-displayname-in room user) user-id)
                            'help-echo user-id)
                (if ts (format-time-string "  %F %R" (/ ts 1000)) "")
                "  "
                (if event
                    (ematrix-room-overview--button
                     (truncate-string-to-width
                      (replace-regexp-in-string
                       "\n" " " (or (map-elt (ematrix-event-content event) 'body)
                                    (ematrix-event-type event)))
                      50 nil nil "…")
                     (lambda () (ematrix-room-overview--goto-event room session event-id)))
                  (propertize event-id 'face 'shadow))
                "\n")))))

;;;; Diagnosis

(declare-function ematrix-e2ee--admin-request "ematrix-e2ee")

;;;###autoload
(defun ematrix-room-diagnose (room session)
  "Show what this client and the E2EE proxy know of ROOM on SESSION.
For bug reports: IDs, counts, states and the latest events' types,
but no message's content.  Interactively, with prefix, prompt for
room and session, otherwise use current room."
  (interactive (ematrix-with-room-and-session (list ematrix-room ematrix-session)))
  (let ((buffer (get-buffer-create (format "*Ematrix diagnosis: %s*" (ematrix-room-id room)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (insert (ematrix-room--diagnosis room session))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun ematrix-room--diagnosis (room session)
  "Return the diagnosis of ROOM on SESSION, a string (see `ematrix-room-diagnose')."
  (pcase-let* (((cl-struct ematrix-room id status type prev-batch latest-ts summary
                           unread-notifications timeline state local)
                room)
               (create (ematrix--room-state-event room "m.room.create"))
               (encryption (ematrix--room-state-event room "m.room.encryption"))
               (protocol (ematrix-session-sync-protocol session))
               (user-id (ematrix-user-id (ematrix-session-user session))))
    (with-temp-buffer
      (cl-flet ((line (label value) (insert (format "%-22s %s\n" (concat label ":") value))))
        (insert (format "Ematrix diagnosis of %s, %s\n\n" id (format-time-string "%F %T %z")))
        (line "Session" (format "%s (device %s) on %s" user-id (ematrix-session-device-id session)
                                (ematrix-server-uri-prefix (ematrix-session-server session))))
        (line "Sync" (cond ((and protocol (symbolp protocol)) protocol)
                           (protocol "sliding sync")
                           (t "not chosen yet")))
        (line "Initial sync done" (if (ematrix-session-has-synced-p session) "yes" "no"))
        (line "Status" status)
        (line "Type" (or type "room"))
        (line "Room version" (or (and create (map-elt (ematrix-event-content create) 'room_version))
                                 "? (no m.room.create seen)"))
        (line "Encryption" (if encryption
                               (map-elt (ematrix-event-content encryption) 'algorithm)
                             "none (as this client knows)"))
        (line "Replaced by" (or (ematrix--room-replacement room) "-"))
        (line "Summary" (format "%S" summary))
        (line "Unread counts" (format "%S" unread-notifications))
        (line "Members known" (hash-table-count (ematrix-room-members room)))
        (line "Members fetched" (if (alist-get 'fetched-members-p local) "yes" "no"))
        (line "State events" (length state))
        (line "Timeline events" (length timeline))
        (line "Previous batch" (or prev-batch "-"))
        (line "Latest" (if latest-ts (format-time-string "%F %T" (/ latest-ts 1000)) "-"))
        (line "Buffer" (if (buffer-live-p (alist-get 'buffer local))
                           (buffer-name (alist-get 'buffer local))
                         "none"))
        (line "Your power level" (ematrix--user-power-level room user-id))
        (insert "\nLatest events (no content):\n")
        (cl-loop for event in timeline
                 repeat 25
                 for unsigned = (ematrix-event-unsigned event)
                 do (insert (format "  %s  %-28s %s  %s%s%s\n"
                                    (format-time-string "%F %T"
                                                        (/ (or (ematrix-event-origin-server-ts event) 0)
                                                           1000))
                                    (ematrix-event-type event)
                                    (ematrix-event-id event)
                                    (ematrix-user-id (ematrix-event-sender event))
                                    (if (eq t (map-nested-elt unsigned (list ematrix--e2ee-marker 'utd)))
                                        "  [undecryptable]" "")
                                    (if (or (alist-get 'redacted_because unsigned)
                                            (alist-get 'redacted-by (ematrix-event-local event)))
                                        "  [redacted]" ""))))
        (insert "\nThe E2EE proxy's view:\n")
        (insert (condition-case err
                    (let ((answer (ematrix-e2ee--admin-request
                                   'get (format "debug/room/%s?user_id=%s"
                                                (url-hexify-string id) (url-hexify-string user-id)))))
                      (with-temp-buffer
                        (insert (json-encode answer))
                        (ignore-errors (json-pretty-print-buffer))
                        (buffer-string)))
                  (error (format "  (not available: %s)" (error-message-string err))))
                "\n"))
      (buffer-string))))

(provide 'ematrix-room-overview)

;;; ematrix-room-overview.el ends here
