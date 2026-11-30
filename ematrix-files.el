;;; ematrix-files.el --- Sending files from dired, buffers, image-dired  -*- lexical-binding: t; -*-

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

;; Sending files to a room from elsewhere: the marked files of a Dired
;; buffer (`ematrix-dired-send-files'), the file of the current buffer
;; (`ematrix-send-buffer-file'), the image at point in image-dired
;; (`ematrix-image-dired-send').  They go to the room whose buffer was
;; shown last, or with a prefix argument, to a room asked for.

;;; Code:

(require 'cl-lib)

(require 'ematrix-lib)
(require 'ematrix-room)

(defvar ematrix-sessions)
(declare-function dired-get-marked-files "dired")
(declare-function image-dired-original-file-name "image-dired")

(defun ematrix-files--target (&optional ask)
  "Return (ROOM SESSION) to send files to.
The room whose buffer was shown last, unless ASK or there is none:
then the one chosen."
  (or (unless ask
        (cl-loop for buffer in (buffer-list)
                 when (with-current-buffer buffer
                        (and (derived-mode-p 'ematrix-room-mode) ematrix-room ematrix-session
                             (rassq ematrix-session ematrix-sessions)))
                 return (with-current-buffer buffer (list ematrix-room ematrix-session))))
      (ematrix-complete-room :prompt "Send to room: ")))

;;;###autoload
(defun ematrix-dired-send-files (files room session)
  "Send FILES (the marked files, in Dired) to ROOM on SESSION.
ROOM is the room whose buffer was shown last, or with prefix, the
one asked for."
  (interactive (cons (dired-get-marked-files nil nil nil nil t)
                     (ematrix-files--target current-prefix-arg)))
  (ematrix-room-send-files files room session))

;;;###autoload
(defun ematrix-send-buffer-file (file room session)
  "Send FILE (the current buffer's) to ROOM on SESSION.
ROOM is the room whose buffer was shown last, or with prefix, the
one asked for."
  (interactive (cons (or buffer-file-name (user-error "This buffer visits no file"))
                     (ematrix-files--target current-prefix-arg)))
  (when (and (buffer-modified-p)
             (y-or-n-p (format "Save %s first? " (buffer-name))))
    (save-buffer))
  (ematrix-room-send-files (list file) room session))

;;;###autoload
(defun ematrix-image-dired-send (file room session)
  "Send FILE (the image at point, in `image-dired') to ROOM on SESSION.
ROOM is the room whose buffer was shown last, or with prefix, the
one asked for."
  (interactive (cons (or (image-dired-original-file-name) (user-error "No image at point"))
                     (ematrix-files--target current-prefix-arg)))
  (ematrix-room-send-files (list file) room session))

;;;; Picking attachments in dired

(defvar-local ematrix-dired-attach--target nil
  "The buffer whose message the files marked in this Dired buffer are attached to.")

(defvar ematrix-dired-attach-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'ematrix-dired-attach-marked)
    map)
  "Keymap for `ematrix-dired-attach-mode'.")

(define-minor-mode ematrix-dired-attach-mode
  "Attach the files marked in this Dired buffer to a message being written.
\\<ematrix-dired-attach-mode-map>\\[ematrix-dired-attach-marked]: attach them, and go back to the message."
  :lighter " Attach")

;;;###autoload
(defun ematrix-room-attach-dired (directory)
  "Pick files in DIRECTORY with Dired, to attach to the message being written.
Mark them, then press \\<ematrix-dired-attach-mode-map>\\[ematrix-dired-attach-marked] \
to insert their attachment tags."
  (interactive (list (read-directory-name "Pick files in: " nil nil t)))
  (let ((target (current-buffer)))
    (dired-other-window directory)
    (setq-local ematrix-dired-attach--target target)
    (ematrix-dired-attach-mode)
    (message (substitute-command-keys
              "Mark files, then \\<ematrix-dired-attach-mode-map>\\[ematrix-dired-attach-marked] \
to attach them"))))

(defun ematrix-dired-attach-marked (files)
  "Attach FILES (the marked ones) to the message this Dired buffer picks for."
  (interactive (list (dired-get-marked-files nil nil nil nil t)))
  (let ((target ematrix-dired-attach--target))
    (unless (buffer-live-p target)
      (user-error "The message these files were to be attached to is gone"))
    (dired-unmark-all-marks)
    (pop-to-buffer target)
    (goto-char (point-max))
    (dolist (file files)
      (ematrix-room--insert-attachment-tag file))))

(declare-function dired-other-window "dired")
(declare-function dired-unmark-all-marks "dired")

(provide 'ematrix-files)

;;; ematrix-files.el ends here
