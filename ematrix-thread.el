;;; ematrix-thread.el --- Threads  -*- lexical-binding: t; -*-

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

;; Threads (m.thread relations).  In room buffers, messages in a thread
;; are marked 🧵, and a thread's root says how many replies it has;
;; `ematrix-room-view-thread' (t) shows a thread in a buffer of its own,
;; in `ematrix-thread-mode' (a room mode), which new messages of the
;; thread go into as they arrive, and where messages are sent into the
;; thread (replying to its latest message, for clients that do not
;; support threads).

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-api)
(require 'ematrix-room)
(require 'ematrix-structs)

(declare-function ematrix--make-event "ematrix")

(define-derived-mode ematrix-thread-mode ematrix-room-mode "Ematrix-Thread"
  "Major mode for a buffer showing a thread of a room.
Messages sent from it go into the thread."
  (setq-local header-line-format '(:eval (ematrix-thread--header-line))))

(defun ematrix-thread--header-line ()
  "Return the header line of a thread buffer."
  (format "Thread in %s" (ematrix-room-display-name ematrix-room)))

;;;; Functions

(defun ematrix-thread-event-root (event)
  "Return the ID of the root of the thread EVENT is in (or roots), or nil."
  (pcase-let (((map ('m.relates_to (map ('rel_type rel-type) ('event_id root))))
               (ematrix-event-content event)))
    (cond ((equal rel-type "m.thread") root)
          ((map-nested-elt (ematrix-event-unsigned event) '(m.relations m.thread))
           (ematrix-event-id event)))))

(defun ematrix-thread--buffers (room)
  "Return ROOM's live thread buffers, as an alist of root event IDs to buffers."
  (setf (alist-get 'thread-buffers (ematrix-room-local room))
        (cl-remove-if-not (lambda (entry) (buffer-live-p (cdr entry)))
                          (alist-get 'thread-buffers (ematrix-room-local room)))))

(defun ematrix-thread--latest-event-id (root-id)
  "Return the ID of the latest event of the thread with ROOT-ID in the current buffer."
  (or (cl-loop with node = (ewoc-nth ematrix-ewoc -1)
               while node
               for data = (ewoc-data node)
               when (and (ematrix-event-p data)
                         (or (equal root-id (ematrix-event-id data))
                             (equal root-id (ematrix-thread-event-root data))))
               return (ematrix-event-id data)
               do (setf node (ewoc-prev ematrix-ewoc node)))
      root-id))

(defun ematrix-thread-relation (root-id latest-id &optional replying-to-id)
  "Return the \"m.relates_to\" of a message in the thread ROOT-ID.
LATEST-ID is the thread's latest event, which the message replies
to for clients without threads, unless it replies to
REPLYING-TO-ID."
  (ematrix-alist "rel_type" "m.thread"
                 "event_id" root-id
                 "is_falling_back" (if replying-to-id :json-false t)
                 "m.in_reply_to" (ematrix-alist "event_id" (or replying-to-id latest-id))))

(defun ematrix-thread--insert-events (events)
  "Insert EVENTS (structs) into the current thread buffer, oldest first."
  (ematrix-room--process-events events))

;;;; Commands

(defun ematrix-room-view-thread (event room session)
  "Show the thread of EVENT in ROOM on SESSION in a buffer of its own.
Interactively, of the event at point."
  (interactive (ematrix-room-with-highlighted-event-at (point)
                 (list (ewoc-data (ewoc-locate ematrix-ewoc)) ematrix-room ematrix-session)))
  (let ((root-id (or (ematrix-thread-event-root event)
                     (user-error "This message is not in a thread"))))
    (pop-to-buffer (ematrix-thread--buffer root-id room session))))

(defun ematrix-thread--buffer (root-id room session)
  "Return the buffer of the thread with ROOT-ID in ROOM on SESSION, making it if need be."
  (or (alist-get root-id (ematrix-thread--buffers room) nil nil #'equal)
      (let ((buffer (generate-new-buffer
                     (format "*Ematrix thread: %s*" (ematrix-room-display-name room)))))
        (with-current-buffer buffer
          (ematrix-thread-mode)
          (setq-local ematrix-room room
                      ematrix-session session
                      ematrix-thread-root root-id))
        (push (cons root-id buffer) (alist-get 'thread-buffers (ematrix-room-local room)))
        (ematrix-thread--load buffer root-id room session)
        buffer)))

(defun ematrix-thread--load (buffer root-id room session &optional from)
  "Load the thread with ROOT-ID in ROOM on SESSION into BUFFER, from FROM on."
  (unless from
    ;; The root first.
    (if-let* ((root (gethash root-id (ematrix-session-events session))))
        (with-current-buffer buffer (ematrix-thread--insert-events (list root)))
      (ematrix-api session (format "rooms/%s/event/%s" (url-hexify-string (ematrix-room-id room))
                                   (url-hexify-string root-id))
        :version "v3"
        :then (lambda (data)
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (ematrix-thread--insert-events (list (ematrix--make-event data)))))))))
  (ematrix-api session (format "rooms/%s/relations/%s/m.thread"
                               (url-hexify-string (ematrix-room-id room))
                               (url-hexify-string root-id))
    :version "v1"
    :params (remq nil (list '("dir" "f") '("limit" "100") (when from (list "from" from))))
    :then (lambda (data)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (ematrix-thread--insert-events
                 (mapcar #'ematrix--make-event (append (alist-get 'chunk data) nil))))
              (when-let* ((next (alist-get 'next_batch data)))
                (ematrix-thread--load buffer root-id room session next))))))

(defun ematrix-thread-update-buffers (room new-events)
  "Insert the NEW-EVENTS (structs) of ROOM that are in threads into their buffers."
  (pcase-dolist (`(,root-id . ,buffer) (ematrix-thread--buffers room))
    (when-let* ((events (cl-remove-if-not
                         (lambda (event)
                           ;; In the thread, or relating to (editing, reacting
                           ;; to) a message in it.
                           (let ((related (map-nested-elt (ematrix-event-content event)
                                                          '(m.relates_to event_id))))
                             (and related
                                  (or (equal root-id related)
                                      (with-current-buffer buffer
                                        (ematrix-room--ewoc-last-matching ematrix-ewoc
                                          (lambda (data)
                                            (and (ematrix-event-p data)
                                                 (equal related (ematrix-event-id data))))))))))
                         new-events)))
      (with-current-buffer buffer
        (save-window-excursion
          (when-let* ((window (get-buffer-window buffer)))
            (select-window window))
          (ematrix-thread--insert-events events))))))

(provide 'ematrix-thread)

;;; ematrix-thread.el ends here
