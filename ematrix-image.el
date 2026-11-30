;;; ematrix-image.el --- Viewing images and avatars  -*- lexical-binding: t; -*-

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

;; `ematrix-image-view' shows a room's image in a buffer of its own,
;; fitted to the window: n and p go to the room's next and previous
;; images, + and - zoom, 0 fits it again, o opens it with another
;; program; the header line says which of the room's images it is
;; ("[3/12]"), whose, and when.  Encrypted rooms' images come decrypted
;; through the E2EE proxy, like every image.
;;
;; `ematrix-room-view-avatar' shows the avatar of the sender of the
;; message at point, or with a prefix, the room's.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'image)
(require 'ewoc)

(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-room)
(defvar ematrix-session)
(defvar ematrix-ewoc)
(declare-function ematrix-room--event-at "ematrix-room")
(declare-function ematrix-room--image-download "ematrix-room")
(declare-function ematrix-room--displayable-image "ematrix-room")
(declare-function ematrix-room-open-media "ematrix-room")

(defconst ematrix-image--buffer-name "*Ematrix image*")

(defvar-local ematrix-image--room nil "The room of the image shown.")
(defvar-local ematrix-image--session nil "The session of the image shown.")
(defvar-local ematrix-image--event nil "The event of the image shown, or nil (avatars).")
(defvar-local ematrix-image--data nil "The data of the image shown.")
(defvar-local ematrix-image--title nil "The header line of an avatar shown.")
(defvar-local ematrix-image--scale 1.0 "The zoom of the image shown, 1.0 fitting the window.")

(defvar ematrix-image-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "n") #'ematrix-image-next)
    (define-key map (kbd "p") #'ematrix-image-previous)
    (define-key map (kbd "SPC") #'ematrix-image-next)
    (define-key map (kbd "DEL") #'ematrix-image-previous)
    (define-key map (kbd "+") #'ematrix-image-zoom-in)
    (define-key map (kbd "=") #'ematrix-image-zoom-in)
    (define-key map (kbd "-") #'ematrix-image-zoom-out)
    (define-key map (kbd "0") #'ematrix-image-fit)
    (define-key map (kbd "o") #'ematrix-image-open)
    map)
  "Keymap for `ematrix-image-mode'.")

(define-derived-mode ematrix-image-mode special-mode "Ematrix-Image"
  "Major mode for viewing a room's images, made by `ematrix-image-view'.
\\{ematrix-image-mode-map}"
  (setq-local header-line-format '(:eval (ematrix-image--header-line))
              cursor-type nil)
  (add-hook 'window-size-change-functions #'ematrix-image--on-resize nil t))

;;;; The room's images

(defun ematrix-image--image-event-p (event)
  "Return non-nil if EVENT is an image message or a sticker."
  (and (ematrix-event-p event)
       (or (equal "m.sticker" (ematrix-event-type event))
           (and (equal "m.room.message" (ematrix-event-type event))
                (equal "m.image" (map-elt (ematrix-event-content event) 'msgtype))))
       (map-elt (ematrix-event-content event) 'url)))

(defun ematrix-image--room-images (room)
  "Return ROOM's image events, oldest first, as its buffer shows them (or its timeline)."
  (let ((buffer (alist-get 'buffer (ematrix-room-local room))))
    (if (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((events nil))
            (ewoc-map (lambda (data)
                        (when (ematrix-image--image-event-p data)
                          (push data events))
                        nil)
                      ematrix-ewoc)
            (nreverse events)))
      (cl-sort (cl-remove-if-not #'ematrix-image--image-event-p (ematrix-room-timeline room))
               #'< :key #'ematrix-event-origin-server-ts))))

(defun ematrix-image--position ()
  "Return (INDEX . TOTAL) of the image shown among its room's, or nil."
  (when ematrix-image--event
    (let ((images (ematrix-image--room-images ematrix-image--room)))
      (when-let* ((index (cl-position ematrix-image--event images)))
        (cons index (length images))))))

(defun ematrix-image--header-line ()
  "Return the header line of the image buffer."
  (or ematrix-image--title
      (when-let* ((event ematrix-image--event))
        (pcase-let* ((`(,index . ,total) (or (ematrix-image--position) '(nil . nil)))
                     (content (ematrix-event-content event)))
          (format "%s%s: %s  %s%s"
                  (if index (format "[%d/%d] " (1+ index) total) "")
                  (ematrix--user-displayname-in ematrix-image--room (ematrix-event-sender event))
                  (or (map-elt content 'body) "")
                  (format-time-string "%F %R" (/ (ematrix-event-origin-server-ts event) 1000))
                  (if (/= 1.0 ematrix-image--scale)
                      (format "  (%d%%)" (round (* 100 ematrix-image--scale)))
                    ""))))))

;;;; Showing

(defun ematrix-image--buffer ()
  "Return the image buffer, in `ematrix-image-mode'."
  (with-current-buffer (get-buffer-create ematrix-image--buffer-name)
    (unless (derived-mode-p 'ematrix-image-mode)
      (ematrix-image-mode))
    (current-buffer)))

(defun ematrix-image--render ()
  "Show the current image buffer's image, at its scale."
  (let ((inhibit-read-only t)
        (window (get-buffer-window (current-buffer))))
    (erase-buffer)
    (if (not ematrix-image--data)
        (insert (propertize "Fetching the image..." 'face 'shadow))
      (let* ((width (if window (window-body-width window t) 800))
             (height (if window (window-body-height window t) 600))
             (image (create-image (ematrix--image-data ematrix-image--data) nil t
                                  :max-width (round (* width ematrix-image--scale))
                                  :max-height (round (* height ematrix-image--scale)))))
        (if image
            (insert-image image)
          (insert (propertize "This image cannot be shown here: o opens it with another program."
                              'face 'warning)))))
    (goto-char (point-min))))

(defun ematrix-image--on-resize (_frame)
  "Fit the image to its window again, after a resize."
  (when-let* ((buffer (get-buffer ematrix-image--buffer-name))
              ((get-buffer-window buffer)))
    (with-current-buffer buffer
      (ematrix-image--render))))

(defun ematrix-image--show (data &optional event room session title)
  "Show image DATA in the image buffer: of EVENT in ROOM on SESSION, or titled TITLE."
  (with-current-buffer (ematrix-image--buffer)
    (setq ematrix-image--data data
          ematrix-image--event event
          ematrix-image--room (or room ematrix-image--room)
          ematrix-image--session (or session ematrix-image--session)
          ematrix-image--title title
          ematrix-image--scale 1.0)
    (ematrix-image--render)))

(defun ematrix-image--show-event (event room session)
  "Show image EVENT of ROOM on SESSION, fetching it if need be."
  (if-let* ((data (alist-get 'image (ematrix-event-local event))))
      (ematrix-image--show data event room session)
    (ematrix-image--show nil event room session)
    (ematrix-room--image-download event session
      :then (lambda (data)
              (let ((data (ematrix-room--displayable-image data)))
                (setf (alist-get 'image (ematrix-event-local event)) data)
                (when-let* ((buffer (get-buffer ematrix-image--buffer-name)))
                  (with-current-buffer buffer
                    ;; Unless another image is shown meanwhile.
                    (when (eq event ematrix-image--event)
                      (ematrix-image--show data event room session))))))
      :else (lambda (_)
              (message "Ematrix: Could not fetch the image")))))

;;;; Commands

;;;###autoload
(defun ematrix-image-view (event room session)
  "Show image EVENT of ROOM on SESSION in the image buffer.
Interactively, the image at point."
  (interactive (list (ematrix-room--event-at (point)) ematrix-room ematrix-session))
  (unless (ematrix-image--image-event-p event)
    (user-error "No image at point"))
  (ematrix-image--show-event event room session)
  (pop-to-buffer ematrix-image--buffer-name)
  ;; Now that it has a window to fit.
  (ematrix-image--render))

(defun ematrix-image--step (step)
  "Show the room's image STEP images after (or before) the one shown."
  (pcase (ematrix-image--position)
    ('nil (user-error "Not one of a room's images"))
    (`(,index . ,total)
     (let ((new (+ index step)))
       (unless (< -1 new total)
         (user-error (if (< new 0) "The room's first image (that is loaded)" "The room's last image")))
       (ematrix-image--show-event (nth new (ematrix-image--room-images ematrix-image--room))
                                  ematrix-image--room ematrix-image--session)))))

(defun ematrix-image-next ()
  "Show the room's next image."
  (interactive)
  (ematrix-image--step 1))

(defun ematrix-image-previous ()
  "Show the room's previous image."
  (interactive)
  (ematrix-image--step -1))

(defun ematrix-image-zoom-in (&optional factor)
  "Zoom in on the image, by FACTOR (default 1.25)."
  (interactive)
  (setq ematrix-image--scale (* ematrix-image--scale (or factor 1.25)))
  (ematrix-image--render))

(defun ematrix-image-zoom-out ()
  "Zoom out of the image."
  (interactive)
  (ematrix-image-zoom-in 0.8))

(defun ematrix-image-fit ()
  "Fit the image to the window again."
  (interactive)
  (setq ematrix-image--scale 1.0)
  (ematrix-image--render))

(defun ematrix-image-open ()
  "Open the image shown with another program (see `ematrix-room-open-media')."
  (interactive)
  (unless ematrix-image--event
    (user-error "Not a message's image"))
  (ematrix-room-open-media ematrix-image--event ematrix-image--session))

;;;; Avatars

;;;###autoload
(defun ematrix-room-view-avatar (&optional room-p)
  "Show the avatar of the sender of the message at point.
With ROOM-P (interactively, prefix), the room's avatar."
  (interactive "P")
  (let* ((room ematrix-room)
         (session ematrix-session)
         (user (unless room-p (ematrix-event-sender (ematrix-room--event-at (point)))))
         (mxc (if user
                  (ematrix-user-avatar-url user)
                (when-let* ((event (ematrix--room-state-event room "m.room.avatar")))
                  (map-elt (ematrix-event-content event) 'url))))
         (title (if user
                    (format "%s (%s)" (ematrix--user-displayname-in room user) (ematrix-user-id user))
                  (format "%s" (or (ematrix-room-display-name room) (ematrix-room-id room))))))
    (unless (and (stringp mxc) (string-prefix-p "mxc://" mxc))
      (user-error "%s has no avatar" title))
    (ematrix-image--show nil nil room session title)
    (pop-to-buffer ematrix-image--buffer-name)
    (ematrix--media-request mxc session
      :then (lambda (data)
              (when-let* ((buffer (get-buffer ematrix-image--buffer-name)))
                (with-current-buffer buffer
                  (when (equal title ematrix-image--title)
                    (ematrix-image--show (ematrix-room--displayable-image data)
                                         nil room session title))))))))

(provide 'ematrix-image)

;;; ematrix-image.el ends here
