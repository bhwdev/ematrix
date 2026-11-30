;;; ematrix-schedule.el --- Messages sent later  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; Author: Ben H. W. <foss@bhw.name>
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

;; `ematrix-room-schedule-message' queues a message to send at a later
;; time, and `ematrix-schedule-list' shows the queue and cancels from it.

;; The queue is kept in `ematrix-schedule-file', so that a message is sent
;; however long Emacs was not running meanwhile (then shortly after it
;; starts), and `ematrix-schedule-mode', turned on in an init file, sends
;; each when it is due.  It sends without connecting: no sync, just the
;; request, with the session's access token, from `ematrix-sessions' or
;; else `ematrix-sessions-file' (so it needs `ematrix-save-sessions').
;; Like every request, it goes through the E2EE proxy, which encrypts it
;; for an encrypted room, and which it starts if nothing else has.  This
;; library loads neither ematrix.el nor its room libraries to do so.

;; A message's content is made when it is queued, as it would be sent
;; then: replies, threads, mentions and formatting.  Its transaction ID
;; too, which every attempt to send it reuses: a request that reached
;; the homeserver though its answer was lost is not sent twice.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'json)
(require 'url-util)

(require 'ematrix-api)
(require 'ematrix-structs)

;;;; Variables

(defvar ematrix-sessions)
(defvar ematrix-sessions-file)
(defvar ematrix-e2ee-auto-install)
(defvar ematrix-room)
(defvar ematrix-session)
(defvar ematrix-thread-root)
(defvar ematrix-room-compose-buffer)
(defvar ematrix-room-editing-event)
(defvar ematrix-room-send-message-filter)

(declare-function ematrix-e2ee-prepare-session "ematrix-e2ee")
(declare-function ematrix-room-compose-send-prepare "ematrix-room")
(declare-function ematrix-room-compose-buffer-string-trimmed "ematrix-room")
(declare-function ematrix-room-read-string "ematrix-room")
(declare-function ematrix-room--thread-target "ematrix-room")
(declare-function ematrix--outgoing-message-content "ematrix-lib")
(declare-function ematrix--room-display-name "ematrix-lib")
(declare-function ematrix--check-not-replaced "ematrix-lib")
(declare-function org-read-date "org")

(defvar ematrix-schedule--timers (make-hash-table :test #'equal)
  "Timers armed for queued messages, by their IDs.")

;;;; Customization

(defgroup ematrix-schedule nil
  "Messages sent later."
  :group 'ematrix)

(defcustom ematrix-schedule-file (locate-user-emacs-file "ematrix-scheduled.eld")
  "File in which messages to send later are kept, until they are sent.
It holds their text, and only its owner may read it."
  :type 'file)

(defcustom ematrix-schedule-retry-delay 60
  "Seconds to wait before sending again a scheduled message that failed.
Twice as long after each further failure, up to
`ematrix-schedule-retry-max-delay'."
  :type 'natnum)

(defcustom ematrix-schedule-retry-max-delay 1800
  "Most seconds to wait before sending again a scheduled message that failed."
  :type 'natnum)

;;;; Mode

;;;###autoload
(define-minor-mode ematrix-schedule-mode
  "Send scheduled Matrix messages when they are due, connected or not.
Messages are scheduled with `ematrix-room-schedule-message', which
turns this mode on, and listed and cancelled with
`ematrix-schedule-list'.  Turn it on in your init file: a message
whose time comes while it is off is sent shortly after it is turned
on, and not before.  See the commentary of ematrix-schedule.el."
  :global t
  (if ematrix-schedule-mode
      (ematrix-schedule--arm-all)
    (maphash (lambda (_id timer) (cancel-timer timer)) ematrix-schedule--timers)
    (clrhash ematrix-schedule--timers)))

;;;; Commands

;;;###autoload
(defun ematrix-room-schedule-message (time body)
  "Send BODY to the current room at TIME, connected or not then.
In a compose buffer, BODY is what it holds, with its formatting, its
reply, its thread; the buffer is closed as when sending.  TIME is an
Emacs time; interactively, read with `org-read-date'.  The message is
sent as `ematrix-schedule-mode' says, which this turns on."
  (interactive
   (progn
     (unless (and (bound-and-true-p ematrix-room) (bound-and-true-p ematrix-session))
       (user-error "Not in an Ematrix room"))
     (when (bound-and-true-p ematrix-room-editing-event)
       (user-error "An edit cannot be scheduled"))
     (require 'org)
     (let ((time (org-read-date t t nil "Send at: ")))
       (list time
             (unless (bound-and-true-p ematrix-room-compose-buffer)
               (ematrix-room-read-string
                (format "Message to send at %s: " (format-time-string "%F %R" time))
                nil 'ematrix-room-message-history nil 'inherit-input-method))))))
  (unless (time-less-p nil time)
    (user-error "Ematrix: That time has passed"))
  (when (string-empty-p (if (bound-and-true-p ematrix-room-compose-buffer)
                            (ematrix-room-compose-buffer-string-trimmed)
                          (string-trim (or body ""))))
    (user-error "Ematrix: An empty message is not sent"))
  (ematrix--check-not-replaced ematrix-room)
  (let ((thread (ematrix-room--thread-target ematrix-room))
        (filter ematrix-room-send-message-filter)
        formatted-body replying-to-event room session)
    (if (bound-and-true-p ematrix-room-compose-buffer)
        (pcase-let ((`(,compose-body ,_input-method ,compose-filter ,replying-to
                                     ,_editing ,compose-room ,compose-session ,formatted)
                     (ematrix-room-compose-send-prepare)))
          (setf body compose-body filter compose-filter replying-to-event replying-to
                room compose-room session compose-session formatted-body formatted))
      (setf room ematrix-room session ematrix-session))
    (let ((id (format "%s-%04x" (format-time-string "%s") (random 65536))))
      (ematrix-schedule--add
       (list :id id
             :txn (concat "ematrix-schedule-" id)
             :time (float-time time)
             :user-id (ematrix-user-id (ematrix-session-user session))
             :room-id (ematrix-room-id room)
             :room-name (or (ematrix-room-display-name room) (ematrix--room-display-name room))
             :content (ematrix--outgoing-message-content
                       room session body formatted-body replying-to-event filter thread))))
    (message "Ematrix: The message will be sent at %s%s"
             (format-time-string "%F %R" time)
             (if ematrix-schedule-mode
                 ""
               (progn (ematrix-schedule-mode)
                      (substitute-command-keys
                       " (turn on `ematrix-schedule-mode' in your init file to send it if Emacs restarts first)"))))))

;;;###autoload
(defun ematrix-schedule-list ()
  "Show the messages scheduled to be sent, and offer to cancel one."
  (interactive)
  (let ((entries (sort (ematrix-schedule--read)
                       (lambda (a b) (< (plist-get a :time) (plist-get b :time))))))
    (unless entries
      (user-error "Ematrix: No messages are scheduled"))
    (let* ((candidates
            (mapcar (lambda (entry)
                      (cons (format "%s  %-24s  %s"
                                    (format-time-string "%F %R" (plist-get entry :time))
                                    (or (plist-get entry :room-name) (plist-get entry :room-id))
                                    (truncate-string-to-width
                                     (replace-regexp-in-string
                                      "[ \t\n]+" " "
                                      (or (alist-get "body" (plist-get entry :content)
                                                     nil nil #'equal)
                                          ""))
                                     70 nil nil t))
                            entry))
                    entries))
           (entry (alist-get (completing-read "Cancel scheduled message: " candidates nil t)
                             candidates nil nil #'equal)))
      (when (and entry
                 (yes-or-no-p (format "Cancel the message to %s scheduled for %s? "
                                      (plist-get entry :room-name)
                                      (format-time-string "%F %R" (plist-get entry :time)))))
        (ematrix-schedule--cancel (plist-get entry :id))
        (message "Ematrix: Scheduled message cancelled")))))

;;;; Functions

;;;;; The queue

(defun ematrix-schedule--read ()
  "Return the queue: a list of plists."
  (when (file-exists-p ematrix-schedule-file)
    (with-temp-buffer
      (insert-file-contents ematrix-schedule-file)
      (ignore-errors (read (current-buffer))))))

(defun ematrix-schedule--write (entries)
  "Make ENTRIES the queue."
  (let ((print-level nil)
        (print-length nil))
    (with-temp-file ematrix-schedule-file
      (prin1 entries (current-buffer))
      (insert "\n")))
  (set-file-modes ematrix-schedule-file #o600))

(defun ematrix-schedule--entry (id)
  "Return the entry of the queue whose `:id' is ID, or nil."
  (cl-find id (ematrix-schedule--read) :key (lambda (entry) (plist-get entry :id))
           :test #'equal))

(defun ematrix-schedule--add (entry)
  "Add ENTRY to the queue, and arm a timer for it."
  (ematrix-schedule--write (append (ematrix-schedule--read) (list entry)))
  (ematrix-schedule--arm entry))

(defun ematrix-schedule--update (entry)
  "Replace the entry of the queue with ENTRY's `:id' with ENTRY.
One that is no longer queued (it was cancelled) is not."
  (let ((id (plist-get entry :id)))
    (ematrix-schedule--write
     (mapcar (lambda (queued) (if (equal id (plist-get queued :id)) entry queued))
             (ematrix-schedule--read)))))

(defun ematrix-schedule--cancel (id)
  "Remove the entry whose `:id' is ID from the queue, and disarm its timer."
  (when-let* ((timer (gethash id ematrix-schedule--timers)))
    (cancel-timer timer)
    (remhash id ematrix-schedule--timers))
  (ematrix-schedule--write
   (cl-remove id (ematrix-schedule--read) :key (lambda (entry) (plist-get entry :id))
              :test #'equal)))

;;;;; Timers

(defun ematrix-schedule--arm (entry &optional delay)
  "Arm a timer to send ENTRY, in DELAY seconds or at its time.
Not sooner than in 10 seconds: one that is due already, as after a
restart, is not sent while Emacs starts."
  (let ((id (plist-get entry :id)))
    (when-let* ((old (gethash id ematrix-schedule--timers)))
      (cancel-timer old))
    (puthash id (run-at-time (or delay (max 10 (- (plist-get entry :time) (float-time))))
                             nil #'ematrix-schedule--fire id)
             ematrix-schedule--timers)))

(defun ematrix-schedule--arm-all ()
  "Arm a timer for each entry of the queue, and disarm others."
  (let ((entries (ematrix-schedule--read)))
    (maphash (lambda (id timer)
               (unless (cl-find id entries :key (lambda (entry) (plist-get entry :id))
                                :test #'equal)
                 (cancel-timer timer)
                 (remhash id ematrix-schedule--timers)))
             ematrix-schedule--timers)
    (mapc #'ematrix-schedule--arm entries)))

(defun ematrix-schedule--fire (id)
  "Send the entry whose `:id' is ID, if it is still queued."
  (remhash id ematrix-schedule--timers)
  (when-let* ((entry (ematrix-schedule--entry id)))
    (condition-case err
        (ematrix-schedule--send entry)
      (error (ematrix-schedule--retry entry err)))))

(defun ematrix-schedule--retry (entry reason)
  "Arm ENTRY again after failing to send it for REASON, later each time."
  (let* ((attempts (1+ (or (plist-get entry :attempts) 0)))
         (delay (min ematrix-schedule-retry-max-delay
                     (* ematrix-schedule-retry-delay (expt 2 (min 10 (1- attempts))))))
         (entry (plist-put (copy-sequence entry) :attempts attempts)))
    (when (ematrix-schedule--entry (plist-get entry :id))
      (ematrix-schedule--update entry)
      (message "Ematrix: Sending the message scheduled for %s to %s failed (%s); trying again in %s seconds"
               (format-time-string "%F %R" (plist-get entry :time))
               (or (plist-get entry :room-name) (plist-get entry :room-id))
               (truncate-string-to-width (format "%S" reason) 200 nil nil t)
               delay)
      (ematrix-schedule--arm entry delay))))

;;;;; Sending

(defun ematrix-schedule--saved-session (user-id)
  "Return a session for USER-ID made from `ematrix-sessions-file', or nil.
Without reading it with ematrix.el, which this library does not load."
  (let ((file (expand-file-name (if (boundp 'ematrix-sessions-file)
                                    ematrix-sessions-file
                                  "~/.cache/ematrix.el"))))
    (when (file-exists-p file)
      (let* ((sessions (with-temp-buffer
                         (insert-file-contents file)
                         (let ((read-circle t))
                           (read (current-buffer)))))
             (plist (cdr (assoc user-id sessions))))
        (when (plist-get plist :token)
          (make-ematrix-session
           :user (apply #'make-ematrix-user (plist-get plist :user))
           :server (apply #'make-ematrix-server (plist-get plist :server))
           :token (plist-get plist :token)
           :transaction-id (plist-get plist :transaction-id)))))))

(defun ematrix-schedule--session (user-id)
  "Return a session for USER-ID: a connected one, or else a saved one.
A saved one is not connected (which would start syncing it)."
  (or (cdr (assoc user-id (bound-and-true-p ematrix-sessions)))
      (ematrix-schedule--saved-session user-id)))

(defun ematrix-schedule--send (entry)
  "Send ENTRY now; take it off the queue once sent, or try again later.
The E2EE proxy is started if need be, but not installed."
  (let ((session (or (ematrix-schedule--session (plist-get entry :user-id))
                     (error "Ematrix: No session for %s (is `ematrix-save-sessions' on?)"
                            (plist-get entry :user-id))))
        (where (or (plist-get entry :room-name) (plist-get entry :room-id))))
    (require 'ematrix-e2ee)
    (let ((ematrix-e2ee-auto-install nil))
      (ematrix-e2ee-prepare-session session))
    (ematrix-api session (format "rooms/%s/send/m.room.message/%s"
                                 (url-hexify-string (plist-get entry :room-id))
                                 (url-hexify-string (plist-get entry :txn)))
      :version "v3" :method 'put :data (json-encode (plist-get entry :content))
      :then (lambda (_)
              (ematrix-schedule--cancel (plist-get entry :id))
              (message "Ematrix: Sent the message scheduled for %s to %s"
                       (format-time-string "%F %R" (plist-get entry :time)) where))
      :else (lambda (err)
              (ematrix-schedule--retry entry err)))))

;;; Footer

(provide 'ematrix-schedule)

;;; ematrix-schedule.el ends here
