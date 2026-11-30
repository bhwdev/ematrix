;;; ematrix-mode-line.el --- Unread counts in the mode line  -*- lexical-binding: t; -*-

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

;; `ematrix-mode-line-mode' shows, in the mode line, the unread messages
;; over the rooms with some (e.g. "MX[17/3]"), how many mention the user
;; ("!2"), and how many accounts cannot sync ("⚠1"), after elneo's
;; `elneo-mode-line-mode' (itself after telega's).  Nothing shows when
;; there is nothing to tell.  Clicking it shows the room list; with
;; accounts that cannot sync, `ematrix-health'.

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-structs)

(defvar ematrix-sessions)
(defvar ematrix-syncs)
(defvar ematrix--sync-health)
(defvar ematrix-sync-callback-hook)
(defvar ematrix-disconnect-hook)
(defvar ematrix-sync-failed-hook)
(declare-function ematrix-room-list "ematrix-room-list")
(declare-function ematrix-health "ematrix-account")

(defvar ematrix-mode-line-string nil
  "The `ematrix-mode-line-mode' segment, or nil to show nothing.")

;; The mode line only renders the text properties of risky variables.
(put 'ematrix-mode-line-string 'risky-local-variable t)

(defvar ematrix-mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'ematrix-mode-line-show)
    map)
  "Keymap of the `ematrix-mode-line-mode' segment.")

(defun ematrix-mode-line-show ()
  "Show what the mode line segment is about.
That is, `ematrix-health' when an account cannot sync, else the
room list."
  (interactive)
  (if (> (ematrix-mode-line--down) 0)
      (ematrix-health)
    (ematrix-room-list)))

(defun ematrix-mode-line--down ()
  "Return how many connected sessions cannot sync."
  (cl-count-if (lambda (session)
                 (and (> (or (plist-get (gethash session ematrix--sync-health) :failures) 0) 0)
                      ;; Failed since its last success, and not listening now.
                      (not (process-live-p (alist-get session ematrix-syncs)))))
               (mapcar #'cdr ematrix-sessions)))

(defun ematrix-mode-line--counts ()
  "Return (UNREAD ROOMS HIGHLIGHTS) over the connected sessions' joined rooms."
  (let ((unread 0) (rooms 0) (highlights 0))
    (pcase-dolist (`(,_ . ,session) ematrix-sessions)
      (dolist (room (ematrix-session-rooms session))
        (when (eq 'join (ematrix-room-status room))
          (pcase-let (((map notification_count highlight_count)
                       (ematrix-room-unread-notifications room)))
            (let ((count (or notification_count 0)))
              (when (> count 0)
                (cl-incf unread count)
                (cl-incf rooms))
              (cl-incf highlights (or highlight_count 0)))))))
    (list unread rooms highlights)))

(defun ematrix-mode-line--update (&rest _)
  "Compute `ematrix-mode-line-string' again."
  (pcase-let ((`(,unread ,rooms ,highlights) (ematrix-mode-line--counts))
              (down (ematrix-mode-line--down)))
    (setq ematrix-mode-line-string
          (when (or (> unread 0) (> highlights 0) (> down 0))
            (propertize
             (concat (format "MX[%d/%d]" unread rooms)
                     (if (> highlights 0)
                         (propertize (format " !%d" highlights) 'face 'error)
                       "")
                     (if (> down 0)
                         (propertize (format " ⚠%d" down) 'face 'error)
                       ""))
             'help-echo (concat (format "Matrix: %d unread messages in %d rooms, %d mentions"
                                        unread rooms highlights)
                                (if (> down 0)
                                    (format "; %d accounts cannot sync" down)
                                  "")
                                "\nmouse-1: show")
             'mouse-face 'mode-line-highlight
             'local-map ematrix-mode-line-map)))
    (force-mode-line-update t)))

;;;###autoload
(define-minor-mode ematrix-mode-line-mode
  "Show the unread messages, mentions and syncing trouble in the mode line.
E.g. \"MX[17/3] !2 ⚠1\": 17 unread messages in 3 rooms, 2 of them
mentioning the user, and 1 account that cannot sync.  Nothing
shows when there is nothing to tell."
  :global t
  :group 'ematrix
  (if ematrix-mode-line-mode
      (progn
        ;; The bare symbol: a list whose car is a symbol would be a
        ;; conditional.
        (add-to-list 'global-mode-string 'ematrix-mode-line-string 'append)
        (add-hook 'ematrix-sync-callback-hook #'ematrix-mode-line--update)
        (add-hook 'ematrix-disconnect-hook #'ematrix-mode-line--update)
        (add-hook 'ematrix-sync-failed-hook #'ematrix-mode-line--update)
        (ematrix-mode-line--update))
    (setq ematrix-mode-line-string nil)
    (remove-hook 'ematrix-sync-callback-hook #'ematrix-mode-line--update)
    (remove-hook 'ematrix-disconnect-hook #'ematrix-mode-line--update)
    (remove-hook 'ematrix-sync-failed-hook #'ematrix-mode-line--update)
    (setq global-mode-string (remove 'ematrix-mode-line-string global-mode-string))
    (force-mode-line-update t)))

(provide 'ematrix-mode-line)

;;; ematrix-mode-line.el ends here
