;;; ematrix-room-list.el --- List Ematrix rooms  -*- lexical-binding: t; -*-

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

;; This library implements a room list view using `taxy' and `taxy-magit-section' for
;; dynamic, programmable grouping.

;;; Code:

(require 'button)
(require 'rx)

(require 'persist)
(require 'svg-lib)
(require 'taxy)
(require 'taxy-magit-section)
(require 'transient)

(require 'ematrix-lib)

;;;; Mouse commands

;; Since mouse-activated commands must handle mouse events, we define a simple macro to
;; wrap a command into a mouse-event-accepting one.

(defmacro ematrix-room-list-define-mouse-command (command)
  "Define a command that calls COMMAND interactively with point at mouse event.
COMMAND should be a form that evaluates to a function symbol; if
a symbol, it should be unquoted.."
  (let ((docstring (format "Call command `%s' interactively with point at EVENT." command))
        (name (intern (format "ematrix-room-list-mouse-%s" command))))
    `(defun ,name (event)
       ,docstring
       (interactive "e")
       (mouse-set-point event)
       (call-interactively #',command))))

;;;; Types

(defclass ematrix-room-list-section (magit-section)
  ;; We define this class so we can use it as the type of section we insert, so we can
  ;; define a method to return identifiers for our section type, so section visibility can
  ;; be cached concisely (i.e. without storing room event data in the values, which can
  ;; serialize to hundreds of megabytes after receiving many events).
  nil)

(cl-defmethod magit-section-ident-value ((section ematrix-room-list-section))
  "Return ident value for `ematrix-room-list-section' SECTION.
Used for caching section visibility."
  ;; FIXME: The name of each taxy could be ambiguous.  Best would be to use the
  ;; hierarchical path, but since the taxys aren't doubly linked, that isn't easily done.
  ;; Could probably be worked around by binding a special variable around the creation of
  ;; the taxy hierarchy that would allow the path to be saved into each taxy.
  (pcase-exhaustive (oref section value)
    ;; FIXME(emacs-28): Use `(cl-type taxy-magit-section)' and `(cl-type ematrix-room)', et
    ;; al. when requiring Emacs 28.  See
    ;; <https://github.com/alphapapa/ement.el/issues/272>.
    ((and (pred taxy-magit-section-p) it)
     (taxy-name it))
    (`[,(and (pred ematrix-room-p) room)
       ,(and (pred ematrix-session-p) session)]
     (vector (ematrix-user-id (ematrix-session-user session))
             (ematrix-room-id room)))
    ((pred null) nil)))

;;;; Variables

(declare-function ematrix-room-toggle-space "ematrix-room")

(defvar ematrix-room-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'ematrix-room-list-RET)
    (define-key map (kbd "SPC") #'ematrix-room-list-next-unread)
    (define-key map [tab] #'ematrix-room-list-section-toggle)
    (define-key map [mouse-1] #'ematrix-room-list-mouse-1)
    (define-key map [double-mouse-1] #'ematrix-room-list-double-mouse-1)
    (define-key map (kbd "/ a") #'ematrix-room-list-filter-account)
    (define-key map (kbd "/ d") #'ematrix-room-list-filter-direct)
    (define-key map (kbd "/ n") #'ematrix-room-list-filter-name)
    (define-key map (kbd "/ u") #'ematrix-room-list-filter-unread)
    (define-key map (kbd "/ /") #'ematrix-room-list-filter-clear)
    (define-key map (kbd "w") #'ematrix-room-list-rail-toggle)
    (define-key map (kbd "?") #'ematrix-room-list-transient)
    (define-key map [mouse-2] (ematrix-room-list-define-mouse-command ematrix-room-list-kill-buffer))
    (define-key map (kbd "k") #'ematrix-room-list-kill-buffer)
    (define-key map (kbd "r") #'ematrix-room-list-mark-read)
    (define-key map (kbd "@") #'ematrix-room-list-next-highlight)
    (define-key map (kbd "J") #'ematrix-room-list-join)
    (define-key map (kbd "K") #'ematrix-room-list-leave)
    (define-key map (kbd "N") #'ematrix-create-room)
    (define-key map (kbd "s") #'ematrix-room-toggle-space)
    map)
  "Keymap for `ematrix-room-list' buffers.
See also `ematrix-room-list-button-map'.")

(defvar ematrix-room-list-button-map
  ;; This map is needed because some columns are propertized as buttons, which override
  ;; the main keymap.
  ;; TODO: Is it possible to adjust the button properties to obviate this map?
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] (ematrix-room-list-define-mouse-command ematrix-room-list-RET))
    (define-key map [mouse-2] (ematrix-room-list-define-mouse-command ematrix-room-list-kill-buffer))
    map)
  "Keymap for buttonized text in `ematrix-room-list' buffers.")

(defvar ematrix-room-list-timestamp-colors nil
  "List of colors used for timestamps.
Set automatically when `ematrix-room-list-mode' is activated.")

(defvar ematrix-room-list--update-timer nil
  "Timer used to debounce automatic updates of the room list buffer.")

(defvar-local ematrix-room-list--stale-p nil
  "Whether the room list buffer is out-of-date.
Set when the room list buffer would have been automatically
updated but wasn't because it wasn't displayed in a window; then
the buffer is updated when it is displayed again.")

(defvar ematrix-room)
(defvar ematrix-session)
(defvar ematrix-sessions)
(defvar ematrix-room-prism-minimum-contrast)

;;;;; Persistent variables

(persist-defvar ematrix-room-list-visibility-cache nil
  "Applied to `magit-section-visibility-cache', which see.")

;;;; Customization

(defgroup ematrix-room-list-faces nil
  "Faces for room list buffers."
  :group 'ematrix-room-list
  :group 'ematrix-faces)

(defgroup ematrix-room-list nil
  "Options for room list buffers."
  :group 'ematrix)

(defcustom ematrix-room-list-auto-update t
  "Automatically update the taxy-based room list buffer."
  :type 'boolean)

(defcustom ematrix-room-list-auto-update-delay 1
  "Seconds to wait before automatically updating the room list buffer.
Updating the room list buffer requires rebuilding its taxy
grouping of rooms, which can be relatively expensive.  This delay
coalesces update triggers which arrive in quick succession
\(e.g. rapid syncs, or switching rooms during a sync) into a
single update."
  :type 'number)

(defcustom ematrix-room-list-avatars (display-images-p)
  "Show room avatars in the room list."
  :type 'boolean)

(defcustom ematrix-room-list-avatar-generation (image-type-available-p 'svg)
  "Generate SVG-based avatars for rooms that have none."
  :type 'boolean)

(defcustom ematrix-room-list-space-prefix "Space: "
  "Prefix applied to space names."
  :type 'string)

;;;;; Faces

;; TODO: Inherit from a single face to allow certain attributes to be disabled
;; (e.g. underline), in case a face inherited from has such attributes.

(defface ematrix-room-list-preview
  '((t (:inherit font-lock-comment-face)))
  "Latest messages in the room list."
  :group 'ematrix-room-list)

(defface ematrix-room-list-direct
  ;; We want to use `font-lock-constant-face' as the base face (because it seems to look
  ;; nice with most themes), but that face sometimes is defined as bold, which interferes
  ;; with our ability to use boldness to indicate unread rooms.  But if we override the
  ;; weight to be normal, even the "People" heading in the room list will not be bold,
  ;; which group headings should be.  So we make a copy of the face, unset its weight, and
  ;; inherit from that.
  (progn
    (copy-face 'font-lock-constant-face 'ematrix--font-lock-constant-face)
    (set-face-attribute 'ematrix--font-lock-constant-face nil :weight 'unspecified)
    '((t (:inherit (ematrix--font-lock-constant-face ematrix-room-list-name) :underline nil))))
  "Direct rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-favourite '((t (:inherit (font-lock-doc-face ematrix-room-list-name))))
  "Favourite rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-invited
  '((t (:inherit (italic ematrix-room-list-name))))
  "Invited rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-left
  '((t (:strike-through t :inherit ematrix-room-list-name)))
  "Left rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-low-priority '((t (:inherit (font-lock-comment-face ematrix-room-list-name))))
  "Low-priority rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-name
  '((t (:inherit (font-lock-function-name-face button) :underline nil)))
  "Non-direct rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-space '((t (:inherit (font-lock-regexp-grouping-backslash ematrix-room-list-name))))
  "Space rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-unread
  '((t (:inherit (bold ematrix-room-list-name))))
  "Unread rooms."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-recent '((t (:inherit font-lock-warning-face)))
  "Latest timestamp of recently updated rooms.
The foreground color is used to generate a gradient of colors
from recent to non-recent for rooms updated in the past 24
hours but at least one hour ago."
  :group 'ematrix-room-list-faces)

(defface ematrix-room-list-very-recent '((t (:inherit error)))
  "Latest timestamp of very recently updated rooms.
The foreground color is used to generate a gradient of colors
from recent to non-recent for rooms updated in the past hour."
  :group 'ematrix-room-list-faces)

;;;; Keys

;; Since some of these keys need access to the session, and room
;; structs don't include the session, we use a two-element vector in
;; which the session is the second element.

(eval-and-compile
  (taxy-define-key-definer ematrix-room-list-define-key
    ematrix-room-list-keys "ematrix-room-list-key" "FIXME: Docstring."))

(ematrix-room-list-define-key membership (&key name status)
  ;; FIXME: Docstring: status should be a symbol of either `invite', `join', `leave'.
  (cl-labels ((format-membership (membership)
                (pcase membership
                  ('join "Joined")
                  ('invite "Invited")
                  ('leave "[Left]"))))
    (pcase-let ((`[,(cl-struct ematrix-room (status membership)) ,_session] item))
      (if status
          (when (equal status membership)
            (or name (format-membership membership)))
        (format-membership membership)))))

(ematrix-room-list-define-key alias (&key name regexp)
  (pcase-let ((`[,(cl-struct ematrix-room canonical-alias) ,_session] item))
    (when canonical-alias
      (when (string-match-p regexp canonical-alias)
        name))))

(ematrix-room-list-define-key buffer ()
  (pcase-let ((`[,(cl-struct ematrix-room (local (map buffer))) ,_session] item))
    (when buffer
      #("Buffers" 0 7 (help-echo "Rooms with open buffers")))))

(ematrix-room-list-define-key direct ()
  (pcase-let ((`[,room ,session] item))
    (when (ematrix--room-direct-p room session)
      "Direct")))

(ematrix-room-list-define-key people ()
  (pcase-let ((`[,room ,session] item))
    (when (ematrix--room-direct-p room session)
      (ematrix-propertize "People" 'face 'ematrix-room-list-direct))))

(ematrix-room-list-define-key space (&key name id)
  (pcase-let* ((`[,room ,session] item)
               ((cl-struct ematrix-session rooms) session)
               ((cl-struct ematrix-room type (local (map parents))) room))
    (cl-labels ((format-space (id)
                  (let* ((parent-room (cl-find id rooms :key #'ematrix-room-id :test #'equal))
                         (space-name (if parent-room
                                         (ematrix-room-display-name parent-room)
                                       id)))
                    (concat ematrix-room-list-space-prefix space-name))))
      (when-let* ((key (if id
                          ;; ID specified.
                          (cond ((or (member id parents)
                                     (equal id (ematrix-room-id room)))
                                 ;; Room is in specified space.
                                 (or name (format-space id)))
                                ((and (equal type "m.space")
                                      (equal id (ematrix-room-id room)))
                                 ;; Room is a specified space.
                                 (or name (concat ematrix-room-list-space-prefix (ematrix-room-display-name room)))))
                        ;; ID not specified.
                        (pcase (length parents)
                          (0 nil)
                          (1
                           ;; TODO: Make the rooms list a hash table to avoid this lookup.
                           (format-space (car parents)))
                          (_
                           ;; TODO: How to handle this better?  (though it should be very rare)
                           (string-join (mapcar #'format-space parents) ", "))))))
        (ematrix-propertize key 'face 'ematrix-room-list-space)))))

(ematrix-room-list-define-key space-p ()
  "Groups rooms that are themselves spaces."
  (pcase-let* ((`[,room ,_session] item)
               ((cl-struct ematrix-room type) room))
    (when (equal "m.space" type)
      "Spaces")))

(ematrix-room-list-define-key name (&key name regexp)
  (pcase-let* ((`[,room ,_session] item)
               (display-name (ematrix--room-display-name room)))
    (when display-name
      (when (string-match-p regexp display-name)
        (or name regexp)))))

(ematrix-room-list-define-key latest (&key name newer-than older-than)
  (pcase-let* ((`[,room ,_session] item)
               ((cl-struct ematrix-room latest-ts) room)
               (age))
    (when latest-ts
      (setf age (- (time-convert nil 'integer) (/ latest-ts 1000)))
      (cond (newer-than
             (when (<= age newer-than)
               (or name (format "Newer than %s seconds" newer-than))))
            (older-than
             (when (>= age older-than)
               (or name (format "Older than %s seconds" newer-than))))
            (t
             ;; Default to rooms with traffic in the last day.
             (if (<= age 86400)
                 "Last 24 hours"
               "Older than 24 hours"))))))

(ematrix-room-list-define-key freshness
  (&key (intervals '((86400 . "Past 24h")
                     (604800 . "Past week")
                     (2419200 . "Past month")
                     (31536000 . "Past year"))))
  (pcase-let* ((`[,room ,_session] item)
               ((cl-struct ematrix-room latest-ts) room)
               (age))
    (when latest-ts
      (setf age (- (time-convert nil 'integer) (/ latest-ts 1000)))
      (or (alist-get age intervals nil nil #'>)
          "Older than a year"))))

(ematrix-room-list-define-key session (&optional user-id)
  (pcase-let ((`[,_room ,(cl-struct ematrix-session
                                    (user (cl-struct ematrix-user id)))]
               item))
    (pcase user-id
      (`nil id)
      (_ (when (equal user-id id)
           user-id)))))

(ematrix-room-list-define-key topic (&key name regexp)
  (pcase-let ((`[,(cl-struct ematrix-room topic) ,_session] item))
    (when (and topic (string-match-p regexp topic))
      name)))

(ematrix-room-list-define-key unread ()
  (pcase-let ((`[,room ,session] item))
    (when (ematrix--room-unread-p room session)
      "Unread")))

(ematrix-room-list-define-key favourite ()
  :then #'identity
  (pcase-let ((`[,room ,_session] item))
    (when (ematrix--room-favourite-p room)
      (ematrix-propertize "Favourite" 'face 'ematrix-room-list-favourite))))

(ematrix-room-list-define-key low-priority ()
  :then #'identity
  (pcase-let ((`[,room ,_session] item))
    (when (ematrix--room-low-priority-p room)
      "Low-priority")))

(defcustom ematrix-room-list-default-keys
  '(;; First, group all invitations (this group will appear first since the rooms are
    ;; already sorted first).
    ((membership :status 'invite))
    ;; Group all left rooms (this group will appear last, because the rooms are already
    ;; sorted last).
    ((membership :status 'leave))
    ;; Group all favorite rooms, which are already sorted first.
    (favourite)
    ;; Group other rooms which are opened in a buffer.
    (buffer)
    ;; Group other rooms which are unread.
    (unread)
    ;; Group all low-priority rooms, which are already sorted last, and within that group,
    ;; group them by their space, if any.
    (low-priority space)
    ;; Group other non-direct rooms which are in a space by freshness, then by space.
    ((and :name "Spaced"
          :keys ((not space-p)
                 (not people)
                 space))
     freshness space)
    ;; Group spaces themselves by their parent space (since space headers can't also be
    ;; items, we have to handle them separately; a bit of a hack, but not too bad).
    ((and :name "Spaces" :keys (space-p))
     space)
    ;; Group rooms which aren't in spaces by their freshness.
    ((and :name "Unspaced"
          :keys ((not space)
                 (not people)))
     freshness)
    ;; Group direct rooms by freshness and space.
    (people freshness space))
  "Default keys."
  :type 'sexp)

;;;; Columns

(eval-and-compile
  (taxy-magit-section-define-column-definer "ematrix-room-list")
  ;; HACK: The column macro made by taxy-magit-section 0.14 expands to `if-let',
  ;; which is obsolete as of Emacs 31.1; suppress that warning in its expansions.
  (let ((definer (symbol-function 'ematrix-room-list-define-column)))
    (defalias 'ematrix-room-list-define-column
      (cons 'macro (lambda (&rest args)
                     (list 'with-suppressed-warnings '((obsolete if-let))
                           (apply (cdr definer) args)))))))

(ematrix-room-list-define-column #("🐱" 0 1 (help-echo "Avatar")) (:align 'right)
  (pcase-let* ((`[,room ,_session] item)
               ((cl-struct ematrix-room avatar display-name
                           (local (map room-list-avatar)))
                room))
    (if ematrix-room-list-avatars
        (or room-list-avatar
            (let ((new-avatar
                   (if avatar
                       ;; NOTE: We resize every avatar to be suitable for this buffer, rather than using
                       ;; the one cached in the room's struct.  If the buffer's faces change height, this
                       ;; will need refreshing, but it should be worth it to avoid resizing the images on
                       ;; every update.
                       (propertize " " 'display
                                   (ematrix--resize-image (get-text-property 0 'display avatar)
                                                        nil (frame-char-height)))
                     ;; Room has no avatar.
                     (if ematrix-room-list-avatar-generation
                         (let* ((string (or display-name (ematrix--room-display-name room)))
                                (ematrix-room-prism-minimum-contrast 1)
                                (color (ematrix--prism-color string :contrast-with "white")))
                           (when (string-match (rx bos (or "#" "!" "@")) string)
                             (setf string (substring string 1)))
                           (propertize " " 'display (svg-lib-tag (substring string 0 1) nil
                                                                 :background color :foreground "white"
                                                                 :stroke 0)))
                       ;; Avatar generation disabled: use a two-space string.
                       " "))))
              (setf (alist-get 'room-list-avatar (ematrix-room-local room)) new-avatar)))
      ;; Avatars disabled: use a two-space string.
      " ")))

(ematrix-room-list-define-column "Name" (:max-width 25)
  (pcase-let* ((`[,room ,session] item)
               ((cl-struct ematrix-room type) room)
               (display-name (ematrix--room-display-name room))
               (face))
    (or (when display-name
          ;; TODO: Use code from ematrix-room-list and put in a dedicated function.
          (setf face (cl-copy-list '(:inherit (ematrix-room-list-name))))
          ;; In concert with the "Unread" column, this is roughly equivalent to the
          ;; "red/gray/bold/idle" states listed in <https://github.com/matrix-org/matrix-react-sdk/blob/b0af163002e8252d99b6d7075c83aadd91866735/docs/room-list-store.md#list-ordering-algorithm-importance>.
          (when (ematrix--room-unread-p room session)
            ;; For some reason, `push' doesn't work with `map-elt'...or does it?
            (push 'ematrix-room-list-unread (map-elt face :inherit)))
          (when (equal "m.space" type)
            (push 'ematrix-room-list-space (map-elt face :inherit)))
          (when (ematrix--room-direct-p room session)
            (push 'ematrix-room-list-direct (map-elt face :inherit)))
          (when (ematrix--room-favourite-p room)
            (push 'ematrix-room-list-favourite (map-elt face :inherit)))
          (when (ematrix--room-low-priority-p room)
            (push 'ematrix-room-list-low-priority (map-elt face :inherit)))
          (pcase (ematrix-room-status room)
            ('invite
             (push 'ematrix-room-list-invited (map-elt face :inherit)))
            ('leave
             (push 'ematrix-room-list-left (map-elt face :inherit))))
          (ematrix-propertize display-name
            'face face
            'mouse-face 'highlight
            'keymap ematrix-room-list-button-map))
        "")))

(ematrix-room-list-define-column #("Unread" 0 6 (help-echo "Unread events (Notifications:Highlights)")) (:align 'right)
  (pcase-let* ((`[,(cl-struct ematrix-room unread-notifications) ,_session] item)
               ((map notification_count highlight_count) unread-notifications)
               ;; Homeservers may omit either optional unread counter.
               (notification_count (or notification_count 0))
               (highlight_count (or highlight_count 0)))
    (if (or (not unread-notifications)
            (and (equal 0 notification_count)
                 (equal 0 highlight_count)))
        ""
      (concat (ematrix-propertize (number-to-string notification_count)
                'face (if (zerop highlight_count)
                          'default
                        'ematrix-room-mention))
              ":"
              (ematrix-propertize (number-to-string highlight_count)
                'face 'highlight)))))

(ematrix-room-list-define-column "Latest" ()
  (pcase-let ((`[,(cl-struct ematrix-room latest-ts) ,_session] item))
    (if latest-ts
        (let* ((difference-seconds (- (float-time) (/ latest-ts 1000)))
               (n (cl-typecase difference-seconds
                    ((number 0 3599) ;; <1 hour: 10-minute periods.
                     (truncate (/ difference-seconds 600)))
                    ((number 3600 86400) ;; 1 hour to 1 day: 24 1-hour periods.
                     (+ 6 (truncate (/ difference-seconds 3600))))
                    (otherwise ;; Difference in weeks.
                     (min (/ (length ematrix-room-list-timestamp-colors) 2)
                          (+ 24 (truncate (/ difference-seconds 86400 7)))))))
               (face (list :foreground (elt ematrix-room-list-timestamp-colors n)))
               (formatted-ts (ematrix--human-format-duration difference-seconds 'abbreviate)))
          (string-match (rx (1+ digit) (repeat 1 alpha)) formatted-ts)
          (ematrix-propertize (match-string 0 formatted-ts)
            'face face
            'help-echo formatted-ts))
      "")))

(defun ematrix-room-list--latest-message (room)
  "Return ROOM's latest message event, or nil."
  (cl-find-if (lambda (event)
                (member (ematrix-event-type event) '("m.room.message" "m.sticker")))
              (ematrix-room-timeline room)))

(ematrix-room-list-define-column #("Message" 0 7 (help-echo "Latest message")) (:max-width 40)
  (pcase-let* ((`[,room ,_session] item))
    (if-let* ((event (ematrix-room-list--latest-message room))
              (body (map-elt (ematrix-event-content event) 'body)))
        (propertize (format "%s: %s"
                            (ematrix--user-displayname-in room (ematrix-event-sender event))
                            (replace-regexp-in-string
                             "\n" " " (if ematrix-anon-mode
                                          (ematrix-anon-text (ematrix-event-id event) body)
                                        body)))
                    'face 'ematrix-room-list-preview)
      "")))

(ematrix-room-list-define-column "Topic" (:max-width 35)
  (pcase-let ((`[,(cl-struct ematrix-room topic status) ,_session] item))
    ;; FIXME: Can the status and type unified, or is this inherent to the spec?
    (when topic
      (setf topic (replace-regexp-in-string "\n" " " (if ematrix-anon-mode
                                                          (ematrix-anon-text "topic" topic)
                                                        topic)
                                            'fixedcase 'literal)))
    (pcase status
      ('invite (concat (ematrix-propertize "[invited]"
                         'face 'ematrix-room-list-invited)
                       " " topic))
      ('leave (concat (ematrix-propertize "[left]"
                        'face 'ematrix-room-list-left)
                      " " topic))
      (_ (or topic "")))))

(ematrix-room-list-define-column "Members" (:align 'right)
  (pcase-let ((`[,(cl-struct ematrix-room
                             (summary (map ('m.joined_member_count member-count))))
                 ,_session]
               item))
    (if member-count
        (number-to-string member-count)
      "")))

(ematrix-room-list-define-column #("Notifications" 0 5 (help-echo "Notification state")) ()
  (pcase-let* ((`[,room ,session] item))
    (pcase (ematrix-room-notification-state room session)
      ('nil "default")
      ('all-loud "all (loud)")
      ('all "all")
      ('mentions-and-keywords "mentions")
      ('none "none"))))

(ematrix-room-list-define-column #("B" 0 1 (help-echo "Buffer exists for room")) ()
  (pcase-let ((`[,(cl-struct ematrix-room (local (map buffer))) ,_session] item))
    (if buffer
        #("B" 0 1 (help-echo "Buffer exists for room"))
      " ")))

(ematrix-room-list-define-column "Session" ()
  (pcase-let ((`[,_room ,(cl-struct ematrix-session (user (cl-struct ematrix-user id)))] item))
    id))

(unless ematrix-room-list-columns
  ;; TODO: Automate this or document it
  (setq-default ematrix-room-list-columns
                (get 'ematrix-room-list-columns 'standard-value)))

;;;; Bookmark support

;; Especially useful with Burly: <https://github.com/alphapapa/burly.el>

(require 'bookmark)

(defun ematrix-room-list-bookmark-make-record ()
  "Return a bookmark record for the `ematrix-room-list' buffer."
  (list "*Ematrix Room List*"
        (cons 'handler #'ematrix-room-list-bookmark-handler)))

(defun ematrix-room-list-bookmark-handler (bookmark)
  "Show `ematrix-room-list' room list buffer for BOOKMARK."
  (pcase-let* ((`(,_bookmark-name . ,_) bookmark))
    (unless ematrix-sessions
      ;; MAYBE: Automatically connect.
      (user-error "No sessions connected: call `ematrix-connect' first"))
    (ematrix-room-list)))

;;;; Commands

(defun ematrix-room-list-section-toggle ()
  "Toggle the section at point."
  ;; HACK: For some reason, when a section's body is hidden, then the buffer is refreshed,
  ;; and then the section's body is shown again, the body is empty--but then, refreshing
  ;; the buffer shows its body.  So we work around that by refreshing the buffer when a
  ;; section is toggled.  In a way, it makes sense to do this anyway, so the user has the
  ;; most up-to-date information in the buffer.  This hack also works around a minor
  ;; visual bug that sometimes causes room avatars to be displayed in a section heading
  ;; when a section is hidden.
  (interactive)
  (ignore-errors
    ;; Ignore an error in case point is past the top-level section.
    (cl-typecase (aref (oref (magit-current-section) value) 0)
      (ematrix-room
       ;; HACK: Don't hide rooms themselves (they end up permanently hidden).
       nil)
      (otherwise
       (call-interactively #'magit-section-toggle)
       (revert-buffer)))))

;;;###autoload
(defun ematrix-room-list--after-initial-sync (&rest _ignore)
  "Call `ematrix-room-list', ignoring arguments.
To be called from `ematrix-after-initial-sync-hook'."
  (ematrix-room-list))

;;;###autoload
(defalias 'ematrix-list-rooms 'ematrix-room-list)

;;;###autoload
(cl-defun ematrix-room-list (&key (buffer-name "*Ematrix Room List*")
                                (keys ematrix-room-list-default-keys)
                                (display-buffer-action '((display-buffer-reuse-window display-buffer-same-window)))
                                ;; visibility-fn
                                )
  "Show a buffer listing Ematrix rooms, grouped with Taxy KEYS.
After showing it, its window is selected.  The buffer is named
BUFFER-NAME and is shown with DISPLAY-BUFFER-ACTION; or if
DISPLAY-BUFFER-ACTION is nil, the buffer is not displayed."
  (interactive)
  (let ((window-start 0) (window-point 0)
        format-table column-sizes)
    (cl-labels (;; (heading-face
                ;;  (depth) (list :inherit (list 'bufler-group (bufler-level-face depth))))
                (format-item (item) (gethash item format-table))
                ;; NOTE: Since these functions take an "item" (which is a [room session]
                ;; vector), they're prefixed "item-" rather than "room-".
                (item-latest-ts (item)
                  (or (ematrix-room-latest-ts (elt item 0))
                      ;; Room has no latest timestamp.  FIXME: This shouldn't
                      ;; happen, but it can, maybe due to oversights elsewhere.
                      0))
                (item-unread-p (item)
                  (pcase-let ((`[,room ,session] item))
                    (ematrix--room-unread-p room session)))
                (item-left-p (item)
                  (pcase-let ((`[,(cl-struct ematrix-room status) ,_session] item))
                    (equal 'leave status)))
                (item-buffer-p (item)
                  (pcase-let ((`[,(cl-struct ematrix-room (local (map buffer))) ,_session] item))
                    (buffer-live-p buffer)))
                (taxy-unread-p (taxy)
                  (or (cl-some #'item-unread-p (taxy-items taxy))
                      (cl-some #'taxy-unread-p (taxy-taxys taxy))))
                (item-space-p (item)
                  (pcase-let ((`[,(cl-struct ematrix-room type) ,_session] item))
                    (equal "m.space" type)))
                (item-favourite-p (item)
                  (pcase-let ((`[,room ,_session] item))
                    (ematrix--room-favourite-p room)))
                (item-low-priority-p (item)
                  (pcase-let ((`[,room ,_session] item))
                    (ematrix--room-low-priority-p room)))
                (visible-p (section)
                  ;; This is very confusing and doesn't currently work.
                  (let ((value (oref section value)))
                    (if (cl-typecase value
                          (taxy-magit-section (item-unread-p value))
                          (ematrix-room nil))
                        'show
                      'hide)))
                (item-invited-p (item)
                  (pcase-let ((`[,(cl-struct ematrix-room status) ,_session] item))
                    (equal 'invite status)))
                (taxy-latest-ts (taxy)
                  (apply #'max most-negative-fixnum
                         (delq nil
                               (list
                                (when (taxy-items taxy)
                                  (item-latest-ts (car (taxy-items taxy))))
                                (when (taxy-taxys taxy)
                                  (cl-loop for sub-taxy in (taxy-taxys taxy)
                                           maximizing (taxy-latest-ts sub-taxy)))))))
                (t<nil (a b) (and a (not b)))
                (t>nil (a b) (and (not a) b))
                (make-fn (&rest args)
                  (apply #'make-taxy-magit-section
                         :make #'make-fn
                         :format-fn #'format-item
                         :level-indent ematrix-room-list-level-indent
                         ;; :visibility-fn #'visible-p
                         ;; :heading-indent 2
                         :item-indent 2
                         ;; :heading-face-fn #'heading-face
                         args)))
      ;; (when (get-buffer buffer-name)
      ;;   (kill-buffer buffer-name))
      (unless ematrix-sessions
        (error "Ematrix: Not connected.  Use `ematrix-connect' to connect"))
      (if (not (cl-loop for (_id . session) in ematrix-sessions
                        thereis (ematrix-session-rooms session)))
          (ematrix-message "No rooms have been joined")
        (with-current-buffer (get-buffer-create buffer-name)
          (unless (eq 'ematrix-room-list-mode major-mode)
            (ematrix-room-list-mode))
          (let* ((room-session-vectors
                  (cl-loop for (_id . session) in ematrix-sessions
                           append (cl-loop for room in (ematrix-session-rooms session)
                                           when (ematrix-room-list--keep-p room session)
                                           collect (vector room session))))
                 (taxy (cl-macrolet ((first-item
                                       (pred) `(lambda (taxy)
                                                 (when (taxy-items taxy)
                                                   (,pred (car (taxy-items taxy))))))
                                     (name= (name) `(lambda (taxy)
                                                      (equal ,name (taxy-name taxy)))))
                         (thread-last
                           (make-fn
                            :name "Ematrix Rooms"
                            :take (taxy-make-take-function keys ematrix-room-list-keys))
                           (taxy-fill room-session-vectors)
                           (taxy-sort #'> #'item-latest-ts)
                           (taxy-sort #'t<nil #'item-invited-p)
                           (taxy-sort #'t<nil #'item-favourite-p)
                           (taxy-sort #'t>nil #'item-low-priority-p)
                           (taxy-sort #'t<nil #'item-unread-p)
                           (taxy-sort #'t<nil #'item-space-p)
                           ;; Within each taxy, left rooms should be sorted last so that one
                           ;; can never be the first room in the taxy (unless it's the taxy
                           ;; of left rooms), which would cause the taxy to be incorrectly
                           ;; sorted last.
                           (taxy-sort #'t>nil #'item-left-p)
                           (taxy-sort* #'string< #'taxy-name)
                           (taxy-sort* #'> #'taxy-latest-ts)
                           (taxy-sort* #'t<nil (name= "Buffers"))
                           (taxy-sort* #'t<nil (first-item item-unread-p))
                           (taxy-sort* #'t<nil (first-item item-favourite-p))
                           (taxy-sort* #'t<nil (first-item item-invited-p))
                           (taxy-sort* #'t>nil (first-item item-space-p))
                           (taxy-sort* #'t>nil (name= "Low-priority"))
                           (taxy-sort* #'t>nil (first-item item-left-p)))))
                 (taxy-magit-section-insert-indent-items nil)
                 (inhibit-read-only t)
                 (format-cons (taxy-magit-section-format-items
                               ematrix-room-list-columns ematrix-room-list-column-formatters taxy))
                 (pos (point))
                 (section-ident (when (magit-current-section)
                                  (magit-section-ident (magit-current-section)))))
            (setf format-table (car format-cons)
                  column-sizes (cdr format-cons)
                  header-line-format (taxy-magit-section-format-header
                                      column-sizes ematrix-room-list-column-formatters))
            (when-let* ((window (get-buffer-window (current-buffer) t)))
              (setf window-point (window-point window)
                    window-start (window-start window)))
            (when ematrix-room-list-visibility-cache
              (setf magit-section-visibility-cache ematrix-room-list-visibility-cache))
            (add-hook 'kill-buffer-hook #'ematrix-room-list--cache-visibility nil 'local)
            ;; Deal with markers which will be reset to to 1 when the buffer
            ;; content is erased.  See (info "(elisp) Overview of Markers")
            ;; regarding deleting the text around a marker’s position.
            (setq-local switch-to-buffer-preserve-window-point nil)
            ;; Capture the current positions of known internal markers.
            (let ((roomlist (current-buffer))
                  roomlist-markers)
              (cl-flet* ((store-marker (m)
                           (when (markerp m)
                             (push (cons m (marker-position m))
                                   roomlist-markers)))
                         (doit (win)
                           ;; See (info "(elisp) Quitting Windows") and function
                           ;; `display-buffer-record-window' about the `quit-restore'
                           ;; parameter.
                           (when-let* ((qr (window-parameter win 'quit-restore))
                                       ((eq (car qr) 'other))
                                       (obuffer (nth 1 qr))
                                       ((eq (nth 0 obuffer) roomlist)))
                             (store-marker (nth 2 obuffer)))
                           ;; Deal with `window-prev-buffers' used by
                           ;; `switch-to-prev-buffer' and `switch-to-next-buffer'.
                           ;; See Emacs bug#64911.
                           (dolist (bufdata (window-prev-buffers win))
                             (when (eq (car bufdata) roomlist)
                               (store-marker (cadr bufdata))
                               (store-marker (caddr bufdata))))))
                (walk-windows #'doit t t))
              ;; Before this point, no changes have been made to the buffer's contents.
              (delete-all-overlays)
              (erase-buffer)
              ;; Accounts whose device is not verified.
              (insert (ematrix-recovery-room-list-rows))
              (save-excursion
                (taxy-magit-section-insert taxy :items 'first
                  ;; :blank-between-depth bufler-taxy-blank-between-depth
                  :initial-depth 0 :section-class 'ematrix-room-list-section))
              ;; Restore the original positions of the known markers.
              (dolist (mpos roomlist-markers)
                (set-marker (car mpos) (cdr mpos))))
            ;; Restore point.
            (if-let* ((section-ident)
                      (section (magit-get-section section-ident)))
                (goto-char (oref section start))
              (goto-char pos))))
        (when display-buffer-action
          (when-let* ((window (display-buffer buffer-name display-buffer-action)))
            (select-window window)))
        (when-let* ((window (get-buffer-window buffer-name)))
          (when (> window-start 0)
            (set-window-start window window-start))
          (when (> window-point 0)
            (set-window-point window window-point)))

        ;; NOTE: In order for `bookmark--jump-via' to work properly, the restored buffer
        ;; must be set as the current buffer, so we have to do this explicitly here.
        (set-buffer buffer-name)))))

(cl-defun ematrix-room-list-side-window (&key (side 'left))
  "Show room list in side window on SIDE.
Interactively, with prefix, show on right side; otherwise, on
left."
  (interactive (when current-prefix-arg
                 (list :side 'right)))
  (let ((display-buffer-mark-dedicated t))
    ;; Not sure if binding `display-buffer-mark-dedicated' is still necessary.
    (ematrix-room-list
     :display-buffer-action `(display-buffer-in-side-window
                              (dedicated . t)
                              (side . ,side)
                              (window-parameters
			       (no-delete-other-windows . t))))))

;;;; Filters

(defvar-local ematrix-room-list-filters nil
  "The room list's filters: an alist of (KIND . VALUE).
KIND is `account' (VALUE a user ID), `direct', `name' (VALUE a
regexp matched against rooms' names), or `unread'.")

(defun ematrix-room-list--keep-p (room session)
  "Return non-nil if ROOM on SESSION passes the room list's filters."
  (cl-loop for (kind . value) in ematrix-room-list-filters
           always (pcase kind
                    ('account (equal value (ematrix-user-id (ematrix-session-user session))))
                    ('direct (ematrix--room-direct-p room session))
                    ('name (string-match-p value (or (ematrix-room-display-name room)
                                                     (ematrix--room-display-name room)
                                                     "")))
                    ('unread (ematrix--room-unread-p room session))
                    (_ t))))

(defun ematrix-room-list--filters-string ()
  "Return the room list's filters, for its mode line."
  (when ematrix-room-list-filters
    (concat " ["
            (mapconcat (pcase-lambda (`(,kind . ,value))
                         (pcase kind
                           ('account value) ('direct "direct") ('unread "unread")
                           ('name (format "/%s/" value))))
                       ematrix-room-list-filters " ")
            "]")))

(defun ematrix-room-list--set-filter (kind value)
  "Set the room list's filter of KIND to VALUE (or remove it, if nil); show it again."
  (unless (derived-mode-p 'ematrix-room-list-mode)
    (user-error "Not in the room list"))
  (setf (alist-get kind ematrix-room-list-filters nil 'remove) value)
  (setq mode-line-process (ematrix-room-list--filters-string))
  (ematrix-room-list-revert))

(defun ematrix-room-list-filter-account (user-id)
  "Show only the rooms of the account USER-ID (all, if empty)."
  (interactive (list (completing-read "Show rooms of account (empty: all): "
                                      (mapcar #'car ematrix-sessions) nil t)))
  (ematrix-room-list--set-filter 'account (unless (string-empty-p user-id) user-id)))

(defun ematrix-room-list-filter-direct ()
  "Toggle showing only direct chats."
  (interactive)
  (ematrix-room-list--set-filter 'direct (not (alist-get 'direct ematrix-room-list-filters))))

(defun ematrix-room-list-filter-unread ()
  "Toggle showing only rooms with unread messages."
  (interactive)
  (ematrix-room-list--set-filter 'unread (not (alist-get 'unread ematrix-room-list-filters))))

(defun ematrix-room-list-filter-name (regexp)
  "Show only rooms whose names match REGEXP (all, if empty)."
  (interactive (list (read-regexp "Show rooms whose names match (empty: all): ")))
  (ematrix-room-list--set-filter 'name (unless (string-empty-p regexp) regexp)))

(defun ematrix-room-list-filter-clear ()
  "Show all rooms again."
  (interactive)
  (setq ematrix-room-list-filters nil)
  (ematrix-room-list--set-filter 'name nil))

;;;; Clicking

(defcustom ematrix-room-list-click-action 'open
  "What clicking (mouse-1) on a room in the room list does.
`open' opens it (like RET); `double': a double click opens it, a
click moves point; `point': a click moves point (RET opens)."
  :type '(choice (const :tag "Click opens the room" open)
                 (const :tag "Double-click opens the room" double)
                 (const :tag "Click only moves point" point)))

(defun ematrix-room-list-mouse-1 (event)
  "Move point to EVENT; open its room, if `ematrix-room-list-click-action' says to."
  (interactive "e")
  (mouse-set-point event)
  (when (eq ematrix-room-list-click-action 'open)
    (call-interactively #'ematrix-room-list-RET)))

(defun ematrix-room-list-double-mouse-1 (event)
  "Open the room at EVENT, if `ematrix-room-list-click-action' says to."
  (interactive "e")
  (mouse-set-point event)
  (when (eq ematrix-room-list-click-action 'double)
    (call-interactively #'ematrix-room-list-RET)))

;;;; Options

(transient-define-prefix ematrix-room-list-transient ()
  "Options and commands of the room list."
  [["Filter"
    ("/ a" "Account" ematrix-room-list-filter-account)
    ("/ d" "Direct chats" ematrix-room-list-filter-direct)
    ("/ n" "Name" ematrix-room-list-filter-name)
    ("/ u" "Unread" ematrix-room-list-filter-unread)
    ("/ /" "All rooms" ematrix-room-list-filter-clear)]
   ["Move"
    ("SPC" "Next unread" ematrix-room-list-next-unread)
    ("@" "Next mention" ematrix-room-list-next-highlight)]
   ["Rooms"
    ("r" "Mark read" ematrix-room-list-mark-read)
    ("J" "Join" ematrix-room-list-join)
    ("K" "Leave" ematrix-room-list-leave)
    ("N" "New room" ematrix-create-room)
    ("k" "Kill buffer" ematrix-room-list-kill-buffer)]
   ["View"
    ("g" "Refresh" ematrix-room-list-revert)
    ("w" "Rail (narrow list)" ematrix-room-list-rail-toggle)
    ("h" "Connections" ematrix-health)]])

(declare-function ematrix-health "ematrix-account")
(declare-function ematrix-recovery-room-list-rows "ematrix-recovery")

;;;; Rail

(defcustom ematrix-room-list-rail-width 6
  "Width (columns) of the room rail (`ematrix-room-list-rail-toggle')."
  :type 'natnum)

(defconst ematrix-room-list--rail-buffer-name "*Ematrix Rail*")

(defvar ematrix-room-list-rail-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'ematrix-room-list-rail-open)
    (define-key map [mouse-1] #'ematrix-room-list-rail-mouse-open)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "w") #'ematrix-room-list-rail-toggle)
    (define-key map (kbd "g") #'ematrix-room-list-rail-refresh)
    map)
  "Keymap for `ematrix-room-list-rail-mode'.")

(define-derived-mode ematrix-room-list-rail-mode special-mode "Ematrix-Rail"
  "Major mode for the room rail: one narrow row per room.
Each shows the room's avatar (or initial) and unread count; RET
or a click opens the room.  See `ematrix-room-list-rail-toggle'."
  (setq-local truncate-lines t
              mode-line-format nil
              cursor-type 'bar))

(defun ematrix-room-list--rail-rooms ()
  "Return the joined rooms as (ROOM . SESSION), unread first, then latest first."
  (cl-sort (cl-loop for (_id . session) in ematrix-sessions
                    append (cl-loop for room in (ematrix-session-rooms session)
                                    when (memq (ematrix-room-status room) '(join invite))
                                    collect (cons room session)))
           (lambda (a b)
             (let ((unread-a (ematrix--room-unread-p (car a) (cdr a)))
                   (unread-b (ematrix--room-unread-p (car b) (cdr b))))
               (if (eq (not unread-a) (not unread-b))
                   (> (or (ematrix-room-latest-ts (car a)) 0) (or (ematrix-room-latest-ts (car b)) 0))
                 unread-a)))))

(defun ematrix-room-list-rail-refresh ()
  "Show the rooms in the rail again."
  (interactive)
  (when-let* ((buffer (get-buffer ematrix-room-list--rail-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (line (line-number-at-pos)))
        (erase-buffer)
        (pcase-dolist (`(,room . ,session) (ematrix-room-list--rail-rooms))
          (let* ((name (or (ematrix-room-display-name room) (ematrix--room-display-name room) "?"))
                 (unread (or (map-elt (ematrix-room-unread-notifications room) 'notification_count) 0))
                 (highlight (or (map-elt (ematrix-room-unread-notifications room) 'highlight_count) 0))
                 (start (point)))
            (insert (if (and ematrix-room-list-avatars (ematrix-room-avatar room))
                        (ematrix-room-avatar room)
                      (propertize (upcase (substring (string-trim-left name "[#!@ ]*") 0 1))
                                  'face 'bold))
                    " "
                    (cond ((> highlight 0) (propertize (format "%d" unread) 'face 'error))
                          ((> unread 0) (propertize (format "%d" unread) 'face 'warning))
                          ((eq 'invite (ematrix-room-status room)) (propertize "+" 'face 'success))
                          (t ""))
                    "\n")
            (add-text-properties start (point)
                                 (list 'ematrix-room-list-rail (cons room session)
                                       'help-echo (format "%s (%s)" name
                                                          (ematrix-user-id (ematrix-session-user session)))
                                       'mouse-face 'highlight))))
        (goto-char (point-min))
        (forward-line (1- line))))))

(defun ematrix-room-list-rail-open ()
  "Open the room of the rail's row at point."
  (interactive)
  (pcase-let ((`(,room . ,session) (or (get-text-property (point) 'ematrix-room-list-rail)
                                       (user-error "No room here"))))
    (select-window (or (get-mru-window nil nil t) (selected-window)))
    (ematrix-view-room room session)))

(defun ematrix-room-list-rail-mouse-open (event)
  "Open the room of the rail's row clicked (EVENT)."
  (interactive "e")
  (mouse-set-point event)
  (ematrix-room-list-rail-open))

(defun ematrix-room-list-rail-toggle ()
  "Show the room rail, a narrow list of rooms, in a side window; or hide it."
  (interactive)
  (if-let* ((window (get-buffer-window ematrix-room-list--rail-buffer-name)))
      (delete-window window)
    (with-current-buffer (get-buffer-create ematrix-room-list--rail-buffer-name)
      (unless (derived-mode-p 'ematrix-room-list-rail-mode)
        (ematrix-room-list-rail-mode)))
    (ematrix-room-list-rail-refresh)
    (display-buffer-in-side-window
     (get-buffer ematrix-room-list--rail-buffer-name)
     `((side . left) (slot . -1) (window-width . ,ematrix-room-list-rail-width)
       (dedicated . t) (window-parameters (no-delete-other-windows . t))))))

(defun ematrix-room-list--rail-update (&rest _)
  "Refresh the rail, if it is shown.  For `ematrix-sync-callback-hook'."
  (when (get-buffer-window ematrix-room-list--rail-buffer-name t)
    (ematrix-room-list-rail-refresh)))

(defvar ematrix-sync-callback-hook)

(add-hook 'ematrix-sync-callback-hook #'ematrix-room-list--rail-update)

(defun ematrix-room-list-revert (&optional _ignore-auto _noconfirm)
  "Revert current Ematrix-Room-List buffer."
  (interactive)
  (with-current-buffer "*Ematrix Room List*"
    ;; FIXME: This caching of the visibility only supports the main buffer with the
    ;; default name, not any special ones with different names.
    (setf ematrix-room-list-visibility-cache magit-section-visibility-cache))
  (ematrix-room-list :display-buffer-action nil))

(defun ematrix-room-list-kill-buffer (room)
  "Kill ROOM's buffer."
  (interactive
   (ematrix-with-room-and-session
     (ignore ematrix-session)
     (list ematrix-room)))
  (pcase-let (((cl-struct ematrix-room (local (map buffer))) room)
              (kill-buffer-query-functions))
    (when (buffer-live-p buffer)
      (kill-buffer buffer)
      (ematrix-room-list-revert))))

(declare-function ematrix-view-room "ematrix-room")
(defun ematrix-room-list-RET ()
  "View room at point, or cycle section at point."
  (declare (function ematrix-view-space "ematrix-room"))
  (interactive)
  (cl-etypecase (oref (magit-current-section) value)
    (vector (pcase-let ((`[,room ,session] (oref (magit-current-section) value)))
              (if (ematrix--space-p room)
                  (ematrix-view-space room session)
                (ematrix-view-room room session))))
    (taxy-magit-section (call-interactively #'ematrix-room-list-section-toggle))
    (null nil)))

(declare-function ematrix-room-goto-fully-read-marker "ematrix-room")
(declare-function ematrix-room-join "ematrix-room")
(declare-function ematrix-room-mark-read "ematrix-room")

(defun ematrix-room-list--room-at-point ()
  "Return [ROOM SESSION] of the room at point, or signal an error."
  (let ((value (oref (magit-current-section) value)))
    (unless (vectorp value)
      (user-error "No room at point"))
    value))

(defun ematrix-room-list-mark-read ()
  "Mark the room at point read, up to its latest event."
  (interactive)
  (pcase-let ((`[,room ,session] (ematrix-room-list--room-at-point)))
    (if-let* ((latest (car (ematrix-room-timeline room))))
        (progn (ematrix-room-mark-read room session :read-event latest :fully-read-event latest)
               ;; Until the server says so.
               (setf (ematrix-room-unread-notifications room)
                     '((notification_count . 0) (highlight_count . 0)))
               (message "Marked %s read" (ematrix-room-display-name room)))
      (user-error "No event to mark read"))))

(defun ematrix-room-list-next-highlight ()
  "Show the next room with highlights (mentions)."
  (interactive)
  (when (eobp)
    (goto-char (point-min)))
  (unless (cl-loop with starting-line = (line-number-at-pos)
                   for value = (oref (magit-current-section) value)
                   if (and (vectorp value)
                           (let ((count (map-elt (ematrix-room-unread-notifications (elt value 0))
                                                 'highlight_count)))
                             (and count (> count 0))))
                   do (progn
                        (ematrix-view-room (elt value 0) (elt value 1))
                        (cl-return t))
                   else do (forward-line 1)
                   while (and (not (eobp))
                              (> (line-number-at-pos) starting-line)))
    (message "No more rooms with highlights")))

(defun ematrix-room-list-join ()
  "Join the room at point (accepting an invitation)."
  (interactive)
  (pcase-let ((`[,room ,session] (ematrix-room-list--room-at-point)))
    (ematrix-room-join (ematrix-room-id room) session)))

(defun ematrix-room-list-leave ()
  "Leave the room at point (declining it if it is an invitation)."
  (interactive)
  (pcase-let ((`[,room ,session] (ematrix-room-list--room-at-point)))
    (ematrix-room-leave room session)))

(defun ematrix-room-list-next-unread ()
  "Show next unread room."
  (interactive)
  (when (eobp)
    (goto-char (point-min)))
  (unless (cl-loop with starting-line = (line-number-at-pos)
                   for value = (oref (magit-current-section) value)
                   if (and (vectorp value)
                           (ematrix--room-unread-p (elt value 0) (elt value 1)))
                   do (progn
                        (ematrix-view-room (elt value 0)  (elt value 1))
                        (ematrix-room-goto-fully-read-marker)
                        (cl-return t))
                   else do (forward-line 1)
                   while (and (not (eobp))
                              (> (line-number-at-pos) starting-line)))
    ;; No more unread rooms.
    (message "No more unread rooms")))

(define-derived-mode ematrix-room-list-mode magit-section-mode "Ematrix-Room-List"
  :global nil
  (setq-local bookmark-make-record-function #'ematrix-room-list-bookmark-make-record
              revert-buffer-function #'ematrix-room-list-revert
              ematrix-room-list-timestamp-colors (ematrix-room-list--timestamp-colors))
  ;; The colors are derived from the theme's faces.
  (add-hook 'enable-theme-functions #'ematrix-room-list--update-timestamp-colors)
  (add-hook 'disable-theme-functions #'ematrix-room-list--update-timestamp-colors)
  ;; When the buffer is displayed in a window again, update it if automatic updates were
  ;; deferred while it was undisplayed.
  (add-hook 'window-buffer-change-functions #'ematrix-room-list--refresh-if-stale nil 'local))

(defun ematrix-room-list--update-timestamp-colors (&rest _)
  "Recompute timestamp colors in room list buffers, and redisplay visible ones.
For `enable-theme-functions' and `disable-theme-functions'."
  (dolist (buffer (buffer-list))
    (when (eq 'ematrix-room-list-mode (buffer-local-value 'major-mode buffer))
      (with-current-buffer buffer
        (setq-local ematrix-room-list-timestamp-colors (ematrix-room-list--timestamp-colors))
        (when (and ematrix-sessions (get-buffer-window buffer 'visible))
          (with-demoted-errors "Ematrix: Error redisplaying room list: %S"
            (revert-buffer)))))))

;;;; Functions

(defun ematrix-room-list--cache-visibility ()
  "Save visibility cache.
Sets `ematrix-room-list-visibility-cache' to the value of
`magit-section-visibility-cache'.  To be called in
`kill-buffer-hook'."
  (ignore-errors
    (when magit-section-visibility-cache
      (setf ematrix-room-list-visibility-cache magit-section-visibility-cache))))

;;;###autoload
(defun ematrix-room-list-auto-update (_session)
  "Automatically update the Taxy room list buffer.
Does so when variable `ematrix-room-list-auto-update' is non-nil.
Updates are debounced according to option
`ematrix-room-list-auto-update-delay', and if the room list buffer
is not displayed in a window, updating is deferred until it is
displayed again (updating requires rebuilding the taxy grouping
of all rooms, which is too expensive to do for a buffer that
isn't even visible).  To be called in `ematrix-sync-callback-hook'."
  (when (and ematrix-room-list-auto-update
             (buffer-live-p (get-buffer "*Ematrix Room List*")))
    (if (get-buffer-window "*Ematrix Room List*" 'visible)
        (unless ematrix-room-list--update-timer
          (setf ematrix-room-list--update-timer
                (run-with-timer ematrix-room-list-auto-update-delay nil
                                #'ematrix-room-list--auto-update)))
      ;; Buffer not displayed: defer the update (see
      ;; `ematrix-room-list--refresh-if-stale').
      (with-current-buffer (get-buffer "*Ematrix Room List*")
        (setf ematrix-room-list--stale-p t)))))

(defun ematrix-room-list--auto-update ()
  "Update the room list buffer.
To be called from `ematrix-room-list--update-timer', which see."
  (setf ematrix-room-list--update-timer nil)
  (when-let* ((buffer (get-buffer "*Ematrix Room List*")))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless (region-active-p)
          ;; Don't refresh the list if the region is active (e.g. if the user is trying to
          ;; operate on multiple rooms).
          (revert-buffer))))))

(defun ematrix-room-list--refresh-if-stale (window)
  "Update WINDOW's room list buffer if it is stale.
That is, if automatic updates of the buffer were deferred because
it was not displayed in a window.  To be called from the room
list buffer's local value of `window-buffer-change-functions'."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when ematrix-room-list--stale-p
        (setf ematrix-room-list--stale-p nil)
        (unless (region-active-p)
          (revert-buffer))))))

(defun ematrix-room-list--timestamp-colors ()
  "Return a vector of generated latest-timestamp colors for rooms.
Used in `ematrix-tabulated-room-list' and `ematrix-room-list'."
  (if (or (equal "unspecified-fg" (face-foreground 'default nil 'default))
          (equal "unspecified-bg" (face-background 'default nil 'default)))
      ;; NOTE: On a TTY, the default face's foreground and background colors may be the
      ;; special values "unspecified-fg"/"unspecified-bg", in which case we can't generate
      ;; gradients, so we just return a vector of "unspecified-fg".  See
      ;; <https://debbugs.gnu.org/cgi/bugreport.cgi?bug=55623>.
      (make-vector 134 "unspecified-fg")
    (cl-coerce
     (append (mapcar
              ;; One face per 10-minute period, from "recent" to 1-hour.
              (lambda (rgb)
                (pcase-let ((`(,r ,g ,b) rgb))
                  (color-rgb-to-hex r g b 2)))
              (color-gradient (color-name-to-rgb (face-foreground 'ematrix-room-list-very-recent
                                                                  nil 'default))
                              (color-name-to-rgb (face-foreground 'ematrix-room-list-recent
                                                                  nil 'default))
                              6))
             (mapcar
              ;; One face per hour, from "recent" to default.
              (lambda (rgb)
                (pcase-let ((`(,r ,g ,b) rgb))
                  (color-rgb-to-hex r g b 2)))
              (color-gradient (color-name-to-rgb (face-foreground 'ematrix-room-list-recent
                                                                  nil 'default))
                              (color-name-to-rgb (face-foreground 'default nil 'default))
                              24))
             (mapcar
              ;; One face per week for the last year (actually we
              ;; generate colors for the past two years' worth so
              ;; that the face for one-year-ago is halfway to
              ;; invisible, and we don't use colors past that point).
              (lambda (rgb)
                (pcase-let ((`(,r ,g ,b) rgb))
                  (color-rgb-to-hex r g b 2)))
              (color-gradient (color-name-to-rgb (face-foreground 'default nil 'default))
                              (color-name-to-rgb (face-background 'default nil 'default))
                              104)))
     'vector)))

;;;; Footer

(provide 'ematrix-room-list)

;;; ematrix-room-list.el ends here
