;;; ematrix-notify.el --- Notifications for Ematrix events  -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2023  Free Software Foundation, Inc.
;; Copyright (C) 2026  Ben H. W.

;; Author: Adam Porter <adam@alphapapa.net>
;; Maintainer: Ben H. W. <foss@bhw.name>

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

;; This library implements notifications for Ematrix events.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'map)
(require 'notifications)

(require 'ematrix-lib)
(require 'ematrix-room)

(eval-when-compile
  (require 'ematrix-structs))

;;;; Variables

(defvar ematrix-notify-dbus-p
  (and (featurep 'dbusbind)
       (require 'dbus nil :no-error)
       (dbus-ignore-errors (dbus-get-unique-name :session))
       ;; By default, emacs waits up to 25 seconds for a PONG.  Realistically, if there's
       ;; no pong after 2000ms, there's pretty sure no notification service connected or
       ;; the system's setup has issues.
       (dbus-ping :session "org.freedesktop.Notifications" 2000))
  "Whether D-Bus notifications are usable.")

;;;; Customization

(defgroup ematrix-notify nil
  "Notification options."
  :group 'ematrix)

(defcustom ematrix-notify-ignore-predicates
  '(ematrix-notify--event-not-message-p ematrix-notify--event-from-session-user-p)
  "Display notification if none of these return non-nil for an event.
Each predicate is called with three arguments: the event, the
room, and the session (each the respective struct)."
  :type '(repeat (choice (function-item ematrix-notify--event-not-message-p)
                         (function-item ematrix-notify--event-from-session-user-p)
                         (function :tag "Custom predicate"))))

(defcustom ematrix-notify-log-predicates
  '(ematrix-notify--event-mentions-session-user-p
    ematrix-notify--event-mentions-room-p
    ematrix-notify--room-buffer-live-p
    ematrix-notify--room-unread-p)
  "Predicates to determine whether to log an event to the notifications buffer.
If one of these returns non-nil for an event, the event is logged."
  :type 'hook
  :options '(ematrix-notify--event-mentions-session-user-p
             ematrix-notify--event-mentions-room-p
             ematrix-notify--room-buffer-live-p
             ematrix-notify--room-unread-p))

(defcustom ematrix-notify-mark-frame-urgent-predicates
  '(ematrix-notify--event-mentions-session-user-p
    ematrix-notify--event-mentions-room-p)
  "Predicates to determine whether to mark a frame as urgent.
If one of these returns non-nil for an event, the frame that most
recently showed the event's room's buffer is marked
urgent.  (Only works on X, not other GUI platforms.)"
  :type 'hook
  :options '(ematrix-notify--event-mentions-session-user-p
             ematrix-notify--event-mentions-room-p))

(defcustom ematrix-notify-mention-predicates
  '(ematrix-notify--event-mentions-session-user-p
    ematrix-notify--event-mentions-room-p)
  "Predicates to determine whether to log an event to the mentions buffer.
If one of these returns non-nil for an event, the event is logged."
  :type 'hook
  :options '(ematrix-notify--event-mentions-session-user-p
             ematrix-notify--event-mentions-room-p))

(defcustom ematrix-notify-notification-predicates
  '(ematrix-notify--event-mentions-session-user-p
    ematrix-notify--event-mentions-room-p
    ematrix-notify--room-buffer-live-p
    ematrix-notify--room-unread-p)
  "Predicates to determine whether to send a desktop notification.
If one of these returns non-nil for an event, the notification is sent."
  :type 'hook
  :options '(ematrix-notify--event-mentions-session-user-p
             ematrix-notify--event-mentions-room-p
             ematrix-notify--room-buffer-live-p
             ematrix-notify--room-unread-p))

(defcustom ematrix-notify-skip-when-visible t
  "Whether to send no desktop notification for a room whose buffer is in view.
That is, displayed in a window of a frame that has focus."
  :type 'boolean)

(defcustom ematrix-notify-respect-mute t
  "Whether desktop notifications follow the rooms' notification settings.
When non-nil, a room set to notify for nothing sends none, and one
set to notify for mentions only sends them for messages mentioning
the user (by their \"m.mentions\", or the room)."
  :type 'boolean)

(defcustom ematrix-notify-backend 'notifications
  "How desktop notifications are sent.
`notifications': with `notifications-notify' (D-Bus).  `alert':
with the alert package, which must be installed."
  :type '(choice (const :tag "D-Bus (notifications.el)" notifications)
                 (const :tag "alert.el" alert)))

(defcustom ematrix-notify-sound nil
  "Sound to play for notifications."
  :type '(choice (file :tag "Sound file")
                 (string :tag "XDG sound name")
                 (const :tag "Default XDG message sound" "message-new-instant")
                 (const :tag "Don't play a sound" nil)))

(defcustom ematrix-notify-limit-room-name-width nil
  "Limit the width of room display names in mentions and notifications buffers.
This prevents the margin from being made excessively wide."
  :type '(choice (integer :tag "Maximum width")
                 (const :tag "Unlimited width" nil)))

(defcustom ematrix-notify-prism-background nil
  "Add distinct background color by room to messages in notification buffers.
The color is specific to each room, generated automatically, and
can help distinguish messages by room."
  :type 'boolean)

(defcustom ematrix-notify-room-avatars t
  "Show room avatars in the notifications buffers.
This shows room avatars at the left of the window margin in
notification buffers.  It's not customizable beyond that due to
limitations and complexities of displaying strings and images in
margins in Emacs.  But it's useful, anyway."
  :type 'boolean)

;;;; Commands

(declare-function ematrix-room-goto-event "ematrix-room")
(defun ematrix-notify-button-action (button)
  "Show BUTTON's event in its room buffer."
  ;; TODO: Is `interactive' necessary here?
  (interactive)
  (let* ((session (button-get button 'session))
         (room (button-get button 'room))
         (event (button-get button 'event)))
    (ematrix-view-room room session)
    (ematrix-room-goto-event event)))

(defun ematrix-notify-reply ()
  "Send a reply to event at point."
  (interactive)
  (save-window-excursion
    ;; Not sure why `call-interactively' doesn't work for `push-button' but oh well.
    (push-button)
    (call-interactively #'ematrix-room-write-reply)))

(defun ematrix-notify-switch-to-notifications-buffer ()
  "Switch to \"*Ematrix Notifications*\" buffer."
  (declare (function ematrix-notifications "ematrix-notifications"))
  (interactive)
  (call-interactively #'ematrix-notifications))

(defvar ematrix-notifications-mode-map)
(defun ematrix-notify-switch-to-mentions-buffer ()
  "Switch to \"*Ematrix Mentions*\" buffer."
  (declare (function ematrix-notifications--log-buffer "ematrix-notifications"))
  (interactive)
  (switch-to-buffer (ematrix-notifications--log-buffer :name "*Ematrix Mentions*"))
  ;; HACK: Undo remapping of scroll commands which don't apply in this buffer.
  (let ((map (copy-keymap ematrix-notifications-mode-map)))
    (define-key map [remap scroll-down-command] nil)
    (define-key map [remap mwheel-scroll] nil)
    (use-local-map map)))

;;;; Functions

(defun ematrix-notify (event room session)
  "Send notifications for EVENT in ROOM on SESSION.
Sends if all of `ematrix-notify-ignore-predicates' return nil.
Does not do anything if session hasn't finished initial sync."
  (with-demoted-errors "ematrix-notify: Error: %S"
    (when (and (ematrix-session-has-synced-p session)
               (cl-loop for pred in ematrix-notify-ignore-predicates
                        never (funcall pred event room session)))
      (when (and (or ematrix-notify-dbus-p (eq ematrix-notify-backend 'alert))
                 (not (and ematrix-notify-skip-when-visible
                           (ematrix-notify--room-visible-p room)))
                 (not (and ematrix-notify-respect-mute
                           (ematrix-notify--muted-p event room session)))
                 (run-hook-with-args-until-success 'ematrix-notify-notification-predicates event room session))
        (if (and (eq ematrix-notify-backend 'alert) (require 'alert nil t))
            (ematrix-notify--alert event room session)
          (ematrix-notify--notifications-notify event room session)))
      (when (run-hook-with-args-until-success 'ematrix-notify-log-predicates event room session)
        (ematrix-notify--log-to-buffer event room session))
      (when (run-hook-with-args-until-success 'ematrix-notify-mention-predicates event room session)
        (ematrix-notify--log-to-buffer event room session :buffer-name "*Ematrix Mentions*"))
      (when (run-hook-with-args-until-success 'ematrix-notify-mark-frame-urgent-predicates event room session)
        (ematrix-notify--mark-frame-urgent event room session)))))

(defun ematrix-notify--mark-frame-urgent (_event room _session)
  "Mark frame showing ROOM's buffer as urgent.
If ROOM has no existing buffer, do nothing."
  (declare
   ;; These silence lint warnings on our GitHub CI runs, which use a build of Emacs
   ;; without GUI support.
   (function dbus-get-unique-name "dbusbind.c")
   (function x-change-window-property "xfns.c")
   (function x-window-property "xfns.c"))
  (cl-labels ((mark-frame-urgent (frame)
                (let* ((prop "WM_HINTS")
                       (hints (cl-coerce
                               (x-window-property prop frame prop nil nil t)
                               'list)))
                  (setf (car hints) (logior (car hints) 256))
                  (x-change-window-property prop hints nil prop 32 t))))
    (when-let* ((buffer (alist-get 'buffer (ematrix-room-local room)))
                (frames (cl-loop for frame in (frame-list)
                                 when (eq 'x (framep frame))
                                 collect frame))
                (frame (pcase (length frames)
                         (1 (car frames))
                         (_
                          ;; Use the frame that most recently showed ROOM's buffer.
                          (car (sort frames
                                     (lambda (frame-a frame-b)
                                       (let ((a-pos (cl-position buffer (buffer-list frame-a)))
                                             (b-pos (cl-position buffer (buffer-list frame-b))))
                                         (cond ((and a-pos b-pos)
                                                (< a-pos b-pos))
                                               (a-pos)
                                               (b-pos))))))))))
      (mark-frame-urgent frame))))

(defun ematrix-notify--room-visible-p (room)
  "Return non-nil if ROOM's buffer is in a window of a frame with focus."
  (when-let* ((buffer (alist-get 'buffer (ematrix-room-local room)))
              ((buffer-live-p buffer)))
    (cl-some (lambda (window)
               (eq t (frame-focus-state (window-frame window))))
             (get-buffer-window-list buffer nil t))))

(defun ematrix-notify--muted-p (event room session)
  "Return non-nil if ROOM's notification setting on SESSION excludes EVENT."
  (pcase (ematrix-room-notification-state room session)
    ('none t)
    ('mentions-and-keywords
     (not (or (ematrix-notify--event-mentions-session-user-p event room session)
              (ematrix-notify--event-mentions-room-p event room session))))))

(declare-function alert "alert")

(defun ematrix-notify--alert (event room _session)
  "Send an alert (alert.el) for EVENT in ROOM."
  (pcase-let* (((cl-struct ematrix-event sender content) event)
               ((map body) content))
    (when (stringp body)
      (alert (truncate-string-to-width body 120)
             :title (format "%s in %s" (ematrix--user-displayname-in room sender)
                            (or (ematrix-room-display-name room) (ematrix--room-display-name room)))
             :category 'ematrix
             :id (intern (ematrix-room-id room))
             :data (list :room-id (ematrix-room-id room) :event-id (ematrix-event-id event))))))

(declare-function notifications-close-notification "notifications")

(defun ematrix-notify-close-room-notifications (room)
  "Close the desktop notifications of ROOM (it has been read)."
  (dolist (id (alist-get 'notification-ids (ematrix-room-local room)))
    (ignore-errors (notifications-close-notification id)))
  (setf (alist-get 'notification-ids (ematrix-room-local room) nil 'remove) nil))

(defun ematrix-notify--notifications-notify (event room _session)
  "Call `notifications-notify' for EVENT in ROOM on SESSION."
  (pcase-let* (((cl-struct ematrix-event sender content) event)
               ((cl-struct ematrix-room avatar (display-name room-displayname)) room)
               ((map body) content)
               (room-name (or room-displayname (ematrix--room-display-name room)))
               (sender-name (ematrix--user-displayname-in room sender))
               (title (format "%s in %s" sender-name room-name)))
    ;; TODO: Encode HTML entities.
    (when (stringp body)
      ;; If event has no body, it was probably redacted or something, so don't notify.
      (setf body (truncate-string-to-width body 60))
      (push (notifications-notify :title title :body body
                            :app-name "ematrix"
                            :app-icon (when avatar
                                        (ematrix-notify--temp-file
                                         (plist-get (cdr (get-text-property 0 'display avatar)) :data)))
                            :category "im.received"
                            :timeout 5000
                            ;; FIXME: Using :sound-file seems to do nothing, ever.  Maybe a bug in notifications-notify?
                            :sound-file (when (and ematrix-notify-sound
                                                   (file-name-absolute-p ematrix-notify-sound))
                                          ematrix-notify-sound)
                            :sound-name (when (and ematrix-notify-sound
                                                   (not (file-name-absolute-p ematrix-notify-sound)))
                                          ematrix-notify-sound)
                            ;; TODO: Show when action used.
                            ;; :actions '("default" "Show")
                            ;; :on-action #'ematrix-notify-show
                            )
            (alist-get 'notification-ids (ematrix-room-local room))))))

(cl-defun ematrix-notify--temp-file (content &key (timeout 5))
  "Return a filename holding CONTENT, and delete it after TIMEOUT seconds."
  (let ((filename (make-temp-file "ematrix-notify--temp-file-"))
        (coding-system-for-write 'no-conversion))
    (with-temp-file filename
      (insert content))
    (run-at-time timeout nil (lambda ()
                               (delete-file filename)))
    filename))

(cl-defun ematrix-notify--log-to-buffer (event room session &key (buffer-name "*Ematrix Notifications*"))
  "Log EVENT in ROOM on SESSION to \"*Ematrix Notifications*\" buffer."
  (declare (function ematrix-notifications-log-to-buffer "ematrix-notifications")
           (function ematrix-notifications--trim "ematrix-notifications")
           (function make-ematrix-notification "ematrix-notifications"))
  (pcase-let* (((cl-struct ematrix-room (id room-id)) room)
               (notification (make-ematrix-notification :room-id room-id :event event)))
    (ematrix-notifications-log-to-buffer session notification :buffer-name buffer-name)
    (ematrix-notifications--trim :buffer-name buffer-name)))

;;;;; Predicates

(defun ematrix-notify--event-mentions-session-user-p (event room session)
  "Return non-nil if EVENT in ROOM mentions SESSION's user.
If EVENT's sender is SESSION's user, returns nil."
  (pcase-let* (((cl-struct ematrix-session user) session)
               ((cl-struct ematrix-event sender) event))
    (unless (equal (ematrix-user-id user) (ematrix-user-id sender))
      (ematrix-room--event-mentions-user-p event user room))))

(defun ematrix-notify--room-buffer-live-p (_event room _session)
  "Return non-nil if ROOM has a live buffer."
  (buffer-live-p (alist-get 'buffer (ematrix-room-local room))))

(defun ematrix-notify--room-unread-p (_event room _session)
  "Return non-nil if ROOM has unread notifications.
According to the room's notification configuration on the server."
  (pcase-let* (((cl-struct ematrix-room unread-notifications) room)
               ((map notification_count highlight_count) unread-notifications))
    (not (and (zerop (or notification_count 0))
              (zerop (or highlight_count 0))))))

(defun ematrix-notify--event-message-p (event _room _session)
  "Return non-nil if EVENT is an \"m.room.message\" event."
  (equal "m.room.message" (ematrix-event-type event)))

(defun ematrix-notify--event-not-message-p (event _room _session)
  "Return non-nil if EVENT is not an \"m.room.message\" event."
  (not (equal "m.room.message" (ematrix-event-type event))))

(defun ematrix-notify--event-from-session-user-p (event _room session)
  "Return non-nil if EVENT is sent by SESSION's user."
  (equal (ematrix-user-id (ematrix-session-user session))
         (ematrix-user-id (ematrix-event-sender event))))

(defalias 'ematrix-notify--event-mentions-room-p #'ematrix--event-mentions-room-p)

;;;; Bookmark support

;; Especially useful with Burly: <https://github.com/alphapapa/burly.el>

(require 'bookmark)

(defun ematrix-notify-bookmark-make-record ()
  "Return a bookmark record for the current `ematrix-notify' buffer."
  (list (buffer-name)
        ;; It seems silly to have to record the buffer name twice, but the
        ;; `bookmark-make-record' function seems to override the bookmark name sometimes,
        ;; which makes the result useless unless we save the buffer name separately.
        (cons 'buffer-name (buffer-name))
        (cons 'handler #'ematrix-notify-bookmark-handler)))

(defun ematrix-notify-bookmark-handler (bookmark)
  "Show Ematrix notifications buffer for BOOKMARK."
  (pcase-let ((`(,_bookmark-name . ,(map buffer-name)) bookmark))
    (switch-to-buffer (ematrix-notifications--log-buffer :name buffer-name))))

;;;; Footer

(provide 'ematrix-notify)

;;; ematrix-notify.el ends here
