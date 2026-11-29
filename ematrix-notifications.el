;;; ematrix-notifications.el --- Notifications support  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Free Software Foundation, Inc.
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

;; This library implements support for Matrix notifications.  It differs from
;; `ematrix-notify', which implements a kind of bespoke notification system for events
;; received via sync requests rather than Matrix's own notifications endpoint.  These two
;; libraries currently integrate somewhat, as newly arriving events are handled and
;; notified about by `ematrix-notify', and old notifications are fetched and listed by
;; `ematrix-notifications' in the same "*Ematrix Notifications*" buffer.

;; In the future, these libraries will likely be consolidated and enhanced to more closely
;; follow the Matrix API's and Element client's examples.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'map)

(require 'ematrix-lib)
(require 'ematrix-room)
(require 'ematrix-notify)

;;;; Structs

(cl-defstruct ematrix-notification
  "Represents a Matrix notification."
  room-id event readp)

(defun ematrix-notifications--make (notification)
  "Return an `ematrix-notification' struct for NOTIFICATION.
NOTIFICATION is an alist representing a notification returned
from the \"/notifications\" endpoint.  The notification's event
is passed through `ematrix--make-event'."
  (declare (function ematrix--make-event "ematrix"))
  (pcase-let (((map room_id _actions _ts event read) notification))
    (make-ematrix-notification :room-id room_id :readp read
                             :event (ematrix--make-event event))))

;;;; Variables

(declare-function ematrix-room-list "ematrix-room-list")
(declare-function ematrix-search "ematrix-search")
(defvar ematrix-notifications-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<return>") #'ematrix-notifications-jump)
    (define-key map [mouse-1] #'ematrix-notifications-jump-mouse)
    (define-key map [mouse-2] #'ematrix-notifications-jump-mouse)
    (define-key map (kbd "S-<return>") #'ematrix-notify-reply)
    (define-key map (kbd "M-g M-l") #'ematrix-room-list)
    (define-key map (kbd "M-g M-m") #'ematrix-notify-switch-to-mentions-buffer)
    (define-key map (kbd "M-g M-n") #'ematrix-notify-switch-to-notifications-buffer)
    (define-key map (kbd "M-s s") #'ematrix-search)
    (define-key map [remap scroll-down-command] #'ematrix-notifications-scroll-down-command)
    (define-key map [remap mwheel-scroll] #'ematrix-notifications-mwheel-scroll)
    (make-composed-keymap (list map) 'view-mode-map))
  "Map for Ematrix notification buffers.")

(cl-defun ematrix-notifications-jump (&optional (pos (point)))
  "Jump to Matrix event at POS."
  (interactive)
  (let ((session (get-text-property pos 'session))
        (room (get-text-property pos 'room))
        (event (get-text-property pos 'event)))
    (ematrix-view-room room session)
    (ematrix-room-goto-event event)))

(defun ematrix-notifications-jump-mouse (event)
  "Jump to Matrix event at EVENT."
  (interactive "e")
  (let ((pos (posn-point (event-start event))))
    (if (button-at pos)
        (push-button pos)
      (ematrix-notifications-jump pos))))

(defvar ematrix-notifications-hook '(ematrix-notifications-log-to-buffer)
  "Functions called for `ematrix-notifications' notifications.
Each function is called with two arguments, the session and the
`ematrix-notification' struct.")

(defvar-local ematrix-notifications-retro-loading nil
  "Non-nil when earlier messages are being loaded.
Used to avoid overlapping requests.")

(defvar-local ematrix-notifications-metadata nil
  "Metadata for `ematrix-notifications' buffers.")

;; Variables from other files.
(defvar ematrix-ewoc)
(defvar ematrix-session)
(defvar ematrix-notify-prism-background)
(defvar ematrix-room-message-format-spec)
(defvar ematrix-room-sender-in-left-margin)

;;;; Commands

;;;###autoload
(cl-defun ematrix-notifications
    (session &key from limit only
             (then (apply-partially #'ematrix-notifications-callback session)) else)
  "Show the notifications buffer for SESSION.
FROM may be a \"next_token\" token from a previous request.
LIMIT may be a maximum number of events to return.  ONLY may be
the string \"highlight\" to only return notifications that have
the highlight tweak set.  THEN and ELSE may be callbacks passed
to `ematrix-api', which see."
  (interactive (list (ematrix-complete-session)
                     :only (when current-prefix-arg
                             "highlight")))
  (if-let* ((buffer (get-buffer "*Ematrix Notifications*")))
      (switch-to-buffer buffer)
    (let ((endpoint "notifications")
          (params (remq nil
                        (list (when from
                                (list "from" from))
                              (when limit
                                (list "limit" (number-to-string limit)))
                              (when only
                                (list "only" only))))))
      (ematrix-api session endpoint :params params :then then :else else)
      (ematrix-message "Fetching notifications for <%s>..." (ematrix-user-id (ematrix-session-user session))))))

(cl-defun ematrix-notifications-callback (session data &key (buffer (ematrix-notifications--log-buffer)))
  "Callback for `ematrix-notifications' on SESSION which receives DATA."
  (pcase-let (((map notifications next_token) data))
    (with-current-buffer buffer
      (setf (map-elt ematrix-notifications-metadata :next-token) next_token)
      (cl-loop for notification across notifications
               do (run-hook-with-args 'ematrix-notifications-hook
                                      session (ematrix-notifications--make notification)))
      ;; TODO: Pass start/end nodes to `ematrix-room--insert-ts-headers' if possible.
      (ematrix-room--insert-ts-headers)
      (switch-to-buffer (current-buffer)))))

(defun ematrix-notifications-scroll-down-command ()
  "Scroll down, and load NUMBER earlier messages when at top."
  (interactive)
  (condition-case _err
      (scroll-down nil)
    (beginning-of-buffer
     (call-interactively #'ematrix-notifications-retro))))

(defun ematrix-notifications-mwheel-scroll (event)
  "Scroll according to EVENT, loading earlier messages when at top."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (mwheel-scroll event)
    (when (= (point-min) (window-start))
      (call-interactively #'ematrix-notifications-retro))))

(cl-defun ematrix-notifications-retro (session number)
  ;; FIXME: Naming things is hard.
  "Retrieve NUMBER older notifications on SESSION."
  ;; FIXME: Support multiple sessions.
  (interactive (list (ematrix-complete-session)
                     (cl-typecase current-prefix-arg
                       (null 100)
                       (list (read-number "Number of messages: "))
                       (number current-prefix-arg))))
  (cl-assert (eq 'ematrix-notifications-mode major-mode))
  (cl-assert (map-elt ematrix-notifications-metadata :next-token) nil
             "No more notifications for %s" (ematrix-user-id (ematrix-session-user ematrix-session)))
  (let ((buffer (current-buffer)))
    (unless ematrix-notifications-retro-loading
      (ematrix-notifications
       session :limit number
       :from (map-elt ematrix-notifications-metadata :next-token)
       ;; TODO: Use a :finally for resetting `ematrix-notifications-retro-loading'?
       :then (lambda (data)
               (unwind-protect
                   (ematrix-notifications-callback session data :buffer buffer)
                 (setf (buffer-local-value 'ematrix-notifications-retro-loading buffer) nil)))
       :else (lambda (plz-error)
               (setf (buffer-local-value 'ematrix-notifications-retro-loading buffer) nil)
               (ematrix-api-error plz-error)))
      (ematrix-message "Loading %s earlier messages..." number)
      (setf ematrix-notifications-retro-loading t))))

;;;; Functions

(cl-defun ematrix-notifications-log-to-buffer (session notification &key (buffer-name "*Ematrix Notifications*"))
  "Log NOTIFICATION on SESSION to buffer named BUFFER-NAME."
  (pcase-let (((cl-struct ematrix-notification room-id event) notification))
    (ematrix-notifications-log-event-to-buffer session room-id event
                                             :buffer-name buffer-name)))

(cl-defun ematrix-notifications-log-event-to-buffer
    (session room-id event &key (buffer-name "*Ematrix Notifications*"))
  "Log EVENT in room ROOM-ID on SESSION to buffer named BUFFER-NAME.
The buffer is made in `ematrix-notifications-mode' if it does not exist.
EVENT is displayed with the name of its room, and with the session, room,
and event applied as text properties, so commands like
`ematrix-notifications-jump' work on it."
  (with-demoted-errors "ematrix-notifications-log-event-to-buffer: %S"
    (with-current-buffer (ematrix-notifications--log-buffer :name buffer-name)
      (save-window-excursion
        (when-let* ((buffer-window (get-buffer-window (current-buffer))))
          ;; Select the buffer's window to avoid EWOC bug.  (See #191.)
          (select-window buffer-window))
        ;; TODO: Use the :readp slot to mark unread events.
        (save-mark-and-excursion
          (pcase-let* ((ematrix-session session)
                       (ematrix-room (or (cl-find room-id (ematrix-session-rooms session)
                                                :key #'ematrix-room-id :test #'equal)
                                       (error "ematrix-notifications-log-event-to-buffer: Can't find room <%s>; discarding event" room-id)))
                       (ematrix-room-sender-in-left-margin nil)
                       (ematrix-room-message-format-spec "%o%O »%W %S> %B%R%t")
                       (new-node (ematrix-room--insert-event event))
                       (inhibit-read-only t)
                       (start) (end))
            (ewoc-goto-node ematrix-ewoc new-node)
            ;; Apply the button properties only to the room and sender names,
            ;; allowing buttons in the rest of the message to remain separate.
            (setf start (point)
                  end (save-excursion
                        (re-search-forward (rx "> "))))
            (add-text-properties start end '( button (t)
                                              category default-button
                                              action ematrix-notify-button-action))
            ;; Apply the session, room, and event properties to the whole event.
            (setf end (save-excursion
                        (if-let* ((next-node (ewoc-next ematrix-ewoc new-node)))
                            (ewoc-location next-node)
                          (point-max))))
            (add-text-properties start end
                                 (list 'session session
                                       'room ematrix-room
                                       'event event))
            ;; Remove button face property from the whole event.
            (alter-text-property start end 'face
                                 (lambda (face)
                                   (pcase face
                                     ('button nil)
                                     ((pred listp) (remq 'button face))
                                     (_ face))))
            (when ematrix-notify-prism-background
              (add-face-text-property start end (list :background (ematrix-notifications--room-background-color ematrix-room)
                                                      :extend t)))))))))

(defun ematrix-notifications--room-background-color (room)
  "Return a background color on which to display ROOM's messages."
  (or (alist-get 'notify-background-color (ematrix-room-local room))
      (setf (alist-get 'notify-background-color (ematrix-room-local room))
            (let ((color (color-desaturate-name
                          (ematrix--prism-color (ematrix-room-id room) :contrast-with (face-foreground 'default))
                          50)))
              (if (ematrix--color-dark-p (color-name-to-rgb (face-background 'default)))
                  (color-darken-name color 25)
                (color-lighten-name color 25))))))

(cl-defun ematrix-notifications--log-buffer (&key (name "*Ematrix Notifications*"))
  "Return an Ematrix notifications buffer named NAME."
  (or (get-buffer name)
      (with-current-buffer (get-buffer-create name)
        (ematrix-notifications-mode)
        (current-buffer))))

;;;; Mode

(define-derived-mode ematrix-notifications-mode ematrix-room-mode "Ematrix Notifications"
  (setf ematrix-room-sender-in-left-margin nil
        left-margin-width 0
        right-margin-width 8)
  (setq-local ematrix-room-message-format-spec "[%o%O] %S> %B%R%t"
              bookmark-make-record-function #'ematrix-notifications-bookmark-make-record))

;;;; Bookmark support

(require 'bookmark)

(defun ematrix-notifications-bookmark-make-record ()
  "Return a bookmark record for the current `ematrix-notifications' buffer."
  (list (buffer-name)
        ;; It seems silly to have to record the buffer name twice, but the
        ;; `bookmark-make-record' function seems to override the bookmark name sometimes,
        ;; which makes the result useless unless we save the buffer name separately.
        (cons 'buffer-name (buffer-name))
        (cons 'handler #'ematrix-notifications-bookmark-handler)))

(defun ematrix-notifications-bookmark-handler (_bookmark)
  "Show `ematrix-notifications' buffer for BOOKMARK."
  ;; FIXME: Handle multiple sessions.
  ;; FIXME: This doesn't work quite correctly when the buffer isn't already open, because
  ;; the command is asynchronous in that case, so the buffer can be displayed in the wrong
  ;; window.  Fixing this would be hacky and awkward, but a partial solution is probably
  ;; possible.
  (ematrix-notifications (ematrix-complete-session)))

;;; Footer

(provide 'ematrix-notifications)

;;; ematrix-notifications.el ends here
