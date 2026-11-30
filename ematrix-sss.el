;;; ematrix-sss.el --- Sliding sync  -*- lexical-binding: t; -*-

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

;; Simplified sliding sync (MSC4186), in the unstable form Tuwunel and
;; Synapse serve, through the E2EE proxy, which handles its encryption
;; side (see e2ee/src/crypto/sss.rs).  A session uses it when the
;; homeserver and the proxy both say they support it (see
;; `ematrix-sync-protocol'); otherwise /v3/sync.
;;
;; One list, `all', covers every room, with each room's latest event and
;; the state ematrix needs (`ematrix-sss-required-state'); rooms with a
;; buffer are subscribed to, with more of their timeline, and typing
;; notifications and read receipts.  Responses go into the session's
;; room structs through the same functions as /v3/sync's (see
;; `ematrix--push-state-and-timeline').
;;
;; Nothing of a connection is saved: each `ematrix-connect' begins a new
;; one (which is cheap, unlike an initial /v3/sync), and the proxy keeps
;; the to-device position.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)

(require 'ematrix-api)
(require 'ematrix-macros)
(require 'ematrix-sss-codec)
(require 'ematrix-structs)

(defvar ematrix-sessions)
(defvar ematrix-syncs)
(defvar ematrix-users)
(defvar ematrix-auto-sync)
(defvar ematrix-event-hook)
(defvar ematrix-initial-sync-timeout)
(defvar ematrix-sync-callback-hook)
(defvar ematrix-after-initial-sync-hook)
(declare-function ematrix--sync-succeeded "ematrix")
(declare-function ematrix--run-sync-hook "ematrix")
(declare-function ematrix--sync-failed "ematrix")
(declare-function ematrix--sync "ematrix")
(declare-function ematrix--retry-sync "ematrix")
(declare-function ematrix--sync-messages-p "ematrix")
(declare-function ematrix--json-parse-buffer "ematrix-lib")
(declare-function ematrix-message "ematrix-lib")
(declare-function ematrix--room-for-id "ematrix")
(declare-function ematrix--push-invite-state "ematrix")
(declare-function ematrix--update-room-summary "ematrix")
(declare-function ematrix--push-room-account-data "ematrix")
(declare-function ematrix--push-state-and-timeline "ematrix")
(declare-function ematrix--push-ephemeral "ematrix")
(declare-function ematrix-e2ee--bootstrap-hint "ematrix-e2ee")
(declare-function ematrix-room-retro "ematrix-room")
(declare-function ematrix-room-retro-to-token "ematrix-room")

;;;; Customization

(defcustom ematrix-sync-protocol 'auto
  "How sessions sync.
`auto': simplified sliding sync (MSC4186) when the homeserver and
the E2EE proxy support it, else /v3/sync.  `sss': sliding sync
whenever the proxy supports it.  `v3': always /v3/sync."
  :type '(choice (const :tag "Sliding sync when supported" auto)
                 (const :tag "Sliding sync" sss)
                 (const :tag "/v3/sync" v3))
  :group 'ematrix)

(defcustom ematrix-sss-timeline-limit 20
  "How many of their latest events rooms with a buffer are synced with."
  :type 'natnum
  :group 'ematrix)

(defvar ematrix-sss-required-state
  '(("m.room.name" . "") ("m.room.avatar" . "") ("m.room.topic" . "")
    ("m.room.canonical_alias" . "") ("m.room.encryption" . "")
    ("m.room.create" . "") ("m.room.tombstone" . "") ("m.room.pinned_events" . "")
    ("m.room.power_levels" . "") ("m.room.history_visibility" . "")
    ("m.room.join_rules" . "")
    ("m.space.child" . "*") ("m.space.parent" . "*")
    ("m.bridge" . "*") ("uk.half-shot.bridge" . "*")
    ("m.room.member" . "$LAZY") ("m.room.member" . "$ME"))
  "The room state sliding sync asks for, as (TYPE . STATE-KEY) pairs.
\"$LAZY\" means the members who sent the events synced, and
\"$ME\" the user.")

;;;; Variables

(cl-defstruct ematrix-sss
  "A session's sliding sync connection."
  (codec 'unstable :documentation "The wire format (see `ematrix-sss-codec').")
  (pos nil :documentation "The connection's position; nil for a new connection.")
  (conn-id "ematrix")
  (range-end 999 :documentation "The last room index the `all' list covers.")
  (subscriptions nil :documentation "IDs of the rooms subscribed to (those with buffers).")
  (complete-p nil :documentation "Whether the list has covered every room once.")
  (restart-timer nil))

(defconst ematrix-sss--proxy-capability 'io.github.bhwdev.ematrix.e2ee.sss
  "The /versions unstable feature by which the E2EE proxy says it handles sliding sync.")

(defconst ematrix-sss--server-feature 'org.matrix.simplified_msc3575
  "The /versions unstable feature of homeservers serving simplified sliding sync.")

;;;; Functions

(defun ematrix-sss--state (session)
  "Return SESSION's `ematrix-sss' connection, or nil if it does not use sliding sync."
  (let ((protocol (ematrix-session-sync-protocol session)))
    (and (ematrix-sss-p protocol) protocol)))

(defun ematrix-sss-choose-protocol (session then)
  "Choose how SESSION syncs, per `ematrix-sync-protocol', then call THEN.
Asks the homeserver (through the proxy) what it supports."
  (if (eq ematrix-sync-protocol 'v3)
      (progn (setf (ematrix-session-sync-protocol session) 'v3)
             (funcall then))
    (ematrix-api session "versions" :version nil :timeout 20
      :json-read-fn #'ematrix--json-parse-buffer
      :then (lambda (data)
              (let* ((features (alist-get 'unstable_features data))
                     (proxy-p (eq t (alist-get ematrix-sss--proxy-capability features)))
                     (server-p (eq t (alist-get ematrix-sss--server-feature features))))
                (setf (ematrix-session-sync-protocol session)
                      (if (and proxy-p (or server-p (eq ematrix-sync-protocol 'sss)))
                          (make-ematrix-sss)
                        'v3))
                (funcall then)))
      :else (lambda (_plz-error)
              (setf (ematrix-session-sync-protocol session) 'v3)
              (funcall then)))))

(defun ematrix-sss--request (state timeout)
  "Return the request plist for STATE's next sync, long-polling for TIMEOUT ms."
  (list :pos (ematrix-sss-pos state) :timeout timeout
        :conn-id (ematrix-sss-conn-id state)
        :lists `((all :range (0 . ,(ematrix-sss-range-end state))
                      :timeline-limit 1
                      :required-state ,ematrix-sss-required-state))
        :subscriptions (cl-loop for room-id in (ematrix-sss-subscriptions state)
                                collect (cons room-id
                                              (list :timeline-limit ematrix-sss-timeline-limit
                                                    :required-state ematrix-sss-required-state)))
        :extensions '((account_data (enabled . t))
                      ;; Typing and receipts only for subscribed rooms.
                      (receipts (enabled . t) (lists . []) (rooms . ["*"]))
                      (typing (enabled . t) (lists . []) (rooms . ["*"])))))

(cl-defun ematrix-sss-sync (session &key timeout quiet)
  "Send SESSION's next sliding sync request.
TIMEOUT is in seconds (the request's long-poll lasts 30 seconds
when the connection has a position).  If QUIET, show no message."
  (let* ((state (ematrix-sss--state session))
         (codec (ematrix-sss-codec state))
         (pos (ematrix-sss-pos state))
         (timeout (or timeout (if pos 40 ematrix-initial-sync-timeout))))
    (pcase-let* ((`(,version . ,endpoint) (ematrix-sss-codec-endpoint codec))
                 (`(,params . ,body)
                  (ematrix-sss-codec-encode-request codec (ematrix-sss--request state 30000)))
                 (process (ematrix-api session endpoint :version version :method 'post
                            :params params :data body :timeout timeout
                            :json-read-fn #'ematrix--json-parse-buffer
                            :then (apply-partially #'ematrix-sss--callback session)
                            :else (apply-partially #'ematrix-sss--error session timeout))))
      (when process
        (setf (map-elt ematrix-syncs session) process)
        (when (and (not quiet) (ematrix--sync-messages-p session))
          (ematrix-message "Sliding sync request sent.  Waiting for response..."))))))

(defun ematrix-sss--error (session timeout plz-error)
  "Handle PLZ-ERROR of SESSION's sliding sync request with TIMEOUT."
  (setf (map-elt ematrix-syncs session) nil)
  (pcase-let* (((cl-struct plz-error curl-error response) plz-error)
               (status (and response (plz-response-status response)))
               (errcode (and response
                             (ignore-errors
                               (alist-get 'errcode (json-parse-string
                                                    (plz-response-body response)
                                                    :object-type 'alist)))))
               (state (ematrix-sss--state session))
               (reason (cond ((memq status '(429 502 503 504)) "failed")
                             ((eq (car curl-error) 28) "timed out")
                             ((memq (car curl-error) '(7 52 56))
                              "could not reach the E2EE proxy"))))
    (cond ((equal errcode "M_UNKNOWN_POS")
           ;; The server has forgotten the connection: begin a new one.  Rooms
           ;; come again, as new, and events already pushed are left out.
           (setf (ematrix-sss-pos state) nil)
           (ematrix--sync session :quiet t))
          ((or (eql status 404) (equal errcode "M_UNRECOGNIZED"))
           (message "Ematrix: Sliding sync is not available; using /v3/sync")
           (setf (ematrix-session-sync-protocol session) 'v3)
           (ematrix--sync session :quiet t))
          (reason
           (if ematrix-auto-sync
               (ematrix--retry-sync session timeout reason)
             (run-hook-with-args 'ematrix-interrupted-sync-hook session)))
          (t
           (ematrix--sync-failed session (format "%s" (or errcode status curl-error)))
           (signal 'ematrix-api-error
                   (list (format "Ematrix: Sliding sync failed: %s"
                                 (or errcode status curl-error))
                         plz-error))))))

(defvar ematrix-interrupted-sync-hook)

(defun ematrix-sss--callback (session data)
  "Process sliding sync response DATA for SESSION."
  (setf (map-elt ematrix-syncs session) nil)
  (ematrix--sync-succeeded session)
  (pcase-let* ((state (ematrix-sss--state session))
               (response (ematrix-sss-codec-decode-response (ematrix-sss-codec state) data))
               ((map :pos :list-counts :rooms :account-data :room-account-data
                     :receipts :typing)
                response)
               (num-events (cl-loop for room in rooms
                                    sum (* 2 (+ (length (plist-get room :required-state))
                                                (length (plist-get room :timeline)))))))
    (setf (ematrix-sss-pos state) pos)
    (cl-callf2 append (append account-data nil) (ematrix-session-account-data session))
    (ematrix-with-progress-reporter (:when (ematrix--sync-messages-p session)
                                     :reporter ("Ematrix: Reading events..." 0 num-events))
      (dolist (room rooms)
        (ematrix-with-room-errors-demoted (plist-get room :id)
          (ematrix-sss--push-room session room))))
    (cl-labels ((each-known-room (alist fn)
                  (pcase-dolist (`(,id . ,events) alist)
                    (when-let* ((room (cl-find id (ematrix-session-rooms session)
                                               :key #'ematrix-room-id :test #'equal)))
                      (ematrix-with-room-errors-demoted id
                        (funcall fn room events))))))
      (each-known-room room-account-data #'ematrix--push-room-account-data)
      (each-known-room receipts (lambda (room events)
                                  (ematrix--push-ephemeral room session events)))
      (each-known-room typing (lambda (room events)
                                (ematrix--push-ephemeral room session events))))
    ;; Widen the list until it covers every room.
    (when-let* ((count (alist-get 'all list-counts)))
      (if (>= (1+ (ematrix-sss-range-end state)) count)
          (setf (ematrix-sss-complete-p state) t)
        (setf (ematrix-sss-range-end state) (+ count 99))))
    (let ((initial-p (and (ematrix-sss-complete-p state)
                          (not (ematrix-session-has-synced-p session)))))
      ;; Run hooks which update buffers, etc., and sync again.
      (ematrix--run-sync-hook 'ematrix-sync-callback-hook session)
      (when initial-p
        (run-hook-with-args 'ematrix-after-initial-sync-hook session)
        (ematrix-e2ee--bootstrap-hint session)
        (setf (ematrix-session-has-synced-p session) t)
        (message "Ematrix: Sync done.  Use commands `ematrix-list-rooms' or `ematrix-view-room' to view a room.")))))

(defun ematrix-sss--push-room (session room)
  "Push sliding sync ROOM, a room plist, into SESSION."
  (pcase-let* (((map :id :membership :initial :name :heroes :joined-count :invited-count
                     :required-state :timeline :stripped-state :prev-batch :limited
                     :num-live :bump-stamp :counts :synthetic)
                room)
               (struct (ematrix--room-for-id session id)))
    (unless synthetic
      (pcase membership
        ('join (setf (ematrix-room-status struct) 'join))
        ('invite (setf (ematrix-room-status struct) 'invite))
        ((or 'leave 'ban) (setf (ematrix-room-status struct) 'leave))))
    (when counts
      (setf (ematrix-room-unread-notifications struct) counts))
    (when bump-stamp
      (setf (alist-get 'bump-stamp (ematrix-room-local struct)) bump-stamp))
    (when (> (length stripped-state) 0)
      (ematrix--push-invite-state struct session stripped-state))
    (ematrix-sss--update-summary struct heroes joined-count invited-count)
    (when name
      (setf (alist-get 'server-name (ematrix-room-local struct)) name))
    (when (and prev-batch (or initial (not (ematrix-room-prev-batch struct))))
      (setf (ematrix-room-prev-batch struct) prev-batch))
    ;; Of a room sent as new (after a connection restart, say, or a room the
    ;; list just reached), only the last NUM-LIVE events are new: the others
    ;; must not notify.
    (let* ((timeline (append timeline nil))
           (old (if (and initial (ematrix-session-has-synced-p session))
                    (max 0 (- (length timeline) (or num-live 0)))
                  0)))
      (let ((ematrix-event-hook (remq 'ematrix-notify ematrix-event-hook)))
        (ematrix--push-state-and-timeline struct session required-state
                                          (seq-take timeline old) :dedup t))
      (ematrix--push-state-and-timeline struct session nil (seq-drop timeline old) :dedup t))
    (unless (ematrix-room-display-name struct)
      (setf (ematrix-room-display-name struct) (ematrix--room-display-name struct)))
    (when (and limited (not initial) prev-batch (ematrix-session-has-synced-p session))
      (ematrix-sss--gap struct session prev-batch))))

(declare-function ematrix--room-display-name "ematrix-lib")
(declare-function ematrix--user-displayname-in "ematrix-lib")

(defun ematrix-sss--update-summary (room heroes joined-count invited-count)
  "Update ROOM's summary from sliding sync HEROES, JOINED-COUNT and INVITED-COUNT.
HEROES is a list of (USER-ID DISPLAYNAME AVATAR-URL)."
  (ematrix--update-room-summary
   room (append (when heroes
                  `((m.heroes . ,(vconcat (mapcar #'car heroes)))))
                (when joined-count `((m.joined_member_count . ,joined-count)))
                (when invited-count `((m.invited_member_count . ,invited-count)))))
  ;; Members may not be lazily loaded yet: learn the heroes' names here.
  (pcase-dolist (`(,user-id ,displayname ,avatar-url) heroes)
    (let ((user (or (gethash user-id ematrix-users)
                    (puthash user-id (make-ematrix-user :id user-id) ematrix-users))))
      (when (and displayname (not (ematrix-user-displayname user)))
        (setf (ematrix-user-displayname user) displayname))
      (when (and avatar-url (not (ematrix-user-avatar-url user)))
        (setf (ematrix-user-avatar-url user) avatar-url))
      (when displayname
        (unless (gethash user (ematrix-room-displaynames room))
          (puthash user displayname (ematrix-room-displaynames room)))))))

(defun ematrix-sss--gap (room session prev-batch)
  "Fill or remember the gap in ROOM on SESSION before PREV-BATCH.
A room with a buffer is filled at once; others when a buffer is
made for them (see `ematrix-sss--room-buffer-made')."
  (if (buffer-live-p (alist-get 'buffer (ematrix-room-local room)))
      (ematrix-room-retro-to-token room session prev-batch nil)
    (setf (alist-get 'sss-gap (ematrix-room-local room)) prev-batch)))

;;;;; Subscriptions

(defun ematrix-sss--room-buffer-made (room session)
  "Subscribe to ROOM on SESSION, whose buffer was just made, and fill it.
For `ematrix-room-buffer-functions'."
  (when-let* ((state (ematrix-sss--state session)))
    (cl-pushnew (ematrix-room-id room) (ematrix-sss-subscriptions state) :test #'equal)
    (ematrix-sss--restart-soon session)
    (let ((buffer (alist-get 'buffer (ematrix-room-local room)))
          (gap (alist-get 'sss-gap (ematrix-room-local room))))
      (cond (gap
             (setf (alist-get 'sss-gap (ematrix-room-local room) nil 'remove) nil)
             (ematrix-room-retro-to-token room session gap nil))
            ;; The list syncs rooms' latest event only: load some more.
            ((and (buffer-live-p buffer)
                  (< (length (ematrix-room-timeline room)) ematrix-sss-timeline-limit))
             (with-current-buffer buffer
               (ematrix-room-retro room session ematrix-sss-timeline-limit
                                   :buffer buffer)))))))

(defun ematrix-sss--room-buffer-killed (room session)
  "Unsubscribe from ROOM on SESSION, whose buffer is being killed.
For `ematrix-room-buffer-kill-functions'.  (Subscriptions are sent
with every request, so the next one leaves it out.)"
  (when-let* ((state (ematrix-sss--state session)))
    (setf (ematrix-sss-subscriptions state)
          (delete (ematrix-room-id room) (ematrix-sss-subscriptions state)))))

(defun ematrix-sss--restart-soon (session)
  "Soon, interrupt SESSION's pending request and send another.
So that a change of subscriptions takes effect; the server
accepts the same position again."
  (let ((state (ematrix-sss--state session)))
    (when (timerp (ematrix-sss-restart-timer state))
      (cancel-timer (ematrix-sss-restart-timer state)))
    (setf (ematrix-sss-restart-timer state)
          (run-at-time 0.2 nil #'ematrix-sss--restart session))))

(defun ematrix-sss--restart (session)
  "Interrupt SESSION's pending sliding sync request, and send another."
  (when (and (rassq session ematrix-sessions) (ematrix-sss--state session))
    (setf (ematrix-sss-restart-timer (ematrix-sss--state session)) nil)
    (when-let* ((process (map-elt ematrix-syncs session)))
      ;; Disable the request's ELSE handler, as `ematrix-disconnect' does.
      (setf (process-get process :plz-else) #'ignore)
      (delete-process process)
      (setf (map-elt ematrix-syncs session) nil)
      (ematrix--sync session :quiet t))))

(defvar ematrix-room-buffer-functions)
(defvar ematrix-room-buffer-kill-functions)
(add-hook 'ematrix-room-buffer-functions #'ematrix-sss--room-buffer-made)
(add-hook 'ematrix-room-buffer-kill-functions #'ematrix-sss--room-buffer-killed)

(provide 'ematrix-sss)

;;; ematrix-sss.el ends here
