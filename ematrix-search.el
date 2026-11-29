;;; ematrix-search.el --- Search rooms' messages       -*- lexical-binding: t; -*-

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

;; This library searches rooms' messages with Matrix's "/search" endpoint,
;; which searches server-side across the rooms a user has joined, over their
;; whole history.  It differs from `ematrix-room-occur', which filters the
;; events a single room buffer happens to have retrieved already, and from
;; `ematrix-directory-search', which searches a server's directory of rooms
;; rather than any messages in them.

;; Results are displayed in a buffer like the notifications one: each event
;; is labeled with the room it is in, and RET jumps to it there.  They are
;; displayed newest-first, because in a search the most recent match is
;; usually the interesting one.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'ewoc)
(require 'json)
(require 'map)
(require 'subr-x)

(require 'ematrix-lib)
(require 'ematrix-room)
(require 'ematrix-notifications)

;;;; Customization

(defgroup ematrix-search nil
  "Search rooms' messages."
  :group 'ematrix)

(defcustom ematrix-search-batch-size 100
  "Number of matching events to display at a time.
Display more with command `ematrix-search-more'.  Note that this is not
the number of events requested from the server, which decides that for
itself: it is how many of them are displayed per batch."
  :type 'integer)

;;;; Variables

(defvar ematrix-search-history nil
  "Minibuffer history for `ematrix-search'.")

(defvar-local ematrix-search-etc nil
  "Alist storing information in `ematrix-search' buffers.
Keys include `session', `term' and `rooms' (the arguments the buffer's
search was made with), `count' (the total number of matches the server
reports), `next-batch' (the server's paging token), `loading' (non-nil
while a request is in flight), `pending' (matches received but not yet
displayed, as (ROOM-ID . EVENT) cons cells), `shown' (how many have been
displayed), and `seen' (a hash table of displayed events' IDs).")

(defvar ematrix-search-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "+") #'ematrix-search-more)
    (define-key map (kbd "g") #'revert-buffer)
    map)
  "Map for Ematrix search buffers.")

;;;; Mode

(define-derived-mode ematrix-search-mode ematrix-notifications-mode "Ematrix-Search"
  "Major mode for `ematrix-search' results."
  (setq-local ematrix-room-newest-first t
              ;; The inherited function would record a bookmark under this
              ;; buffer's name that reopens the notifications buffer.
              bookmark-make-record-function #'bookmark-make-record-default))

;;;; Commands

;;;###autoload
(cl-defun ematrix-search (term &key (session (ematrix-complete-session)) rooms)
  "Search for messages matching TERM on SESSION.
The search is made by the server, across the rooms the user has joined,
over their whole history; compare `ematrix-room-occur', which searches the
events a room buffer has already retrieved.

ROOMS may be a list of room IDs to limit the search to; interactively,
with a prefix argument, the search is limited to the current buffer's
room.

Matches are displayed newest-first, under date headers and labeled with
their rooms, in an `ematrix-search-mode' buffer."
  (interactive
   (let* ((session (ematrix-complete-session :prompt "Search on session: "))
          (term (read-string "Search for messages matching: " nil
                             'ematrix-search-history))
          (rooms (when (and current-prefix-arg ematrix-room)
                   (list (ematrix-room-id ematrix-room)))))
     (list term :session session :rooms rooms)))
  (when (string-empty-p (string-trim term))
    (user-error "Ematrix: Empty search term"))
  (let ((buffer (ematrix-search--buffer (format "*Ematrix Search: %s*" term)
                                      session term rooms)))
    (ematrix-search--fetch buffer)
    (ematrix-message "Searching %s for %S..."
                   (if rooms "one room" "all rooms") term)
    (pop-to-buffer buffer)))

(defun ematrix-search-more ()
  "Display more matches in an `ematrix-search' buffer.
Displays matches already received, and requests more from the server
when they run out."
  (interactive)
  (unless (derived-mode-p 'ematrix-search-mode)
    (user-error "Not in an Ematrix search buffer"))
  (pcase-let (((map term pending next-batch loading) ematrix-search-etc))
    (cond (pending (ematrix-search--display))
          (loading (ematrix-message "Already loading more matches..."))
          (next-batch (ematrix-search--fetch (current-buffer))
                      (ematrix-message "Loading more matches for %S..." term))
          (t (ematrix-message "No more matches for %S" term)))))

;;;; Functions

(defun ematrix-search--buffer (name session term rooms)
  "Return buffer named NAME, prepared for a search of TERM.
SESSION and ROOMS are recorded for paging and reverting.  Any existing
buffer of that name is reset."
  (with-current-buffer (get-buffer-create name)
    ;; `ematrix-room-mode' erases the buffer and makes a new EWOC, so
    ;; re-invoking the mode is how a repeated search starts over.
    (ematrix-search-mode)
    (setq-local ematrix-session session)
    (setq-local revert-buffer-function
                (lambda (&rest _ignore)
                  (ematrix-search term :session session :rooms rooms)))
    (setf ematrix-search-etc
          (ematrix-alist 'session session 'term term 'rooms rooms
                       'count nil 'next-batch nil 'loading nil 'pending nil
                       'shown 0 'seen (make-hash-table :test #'equal)))
    (ematrix-search--update-header)
    (current-buffer)))

(defun ematrix-search--data (term rooms next-batch)
  "Return JSON-encoded search data for TERM.
ROOMS may be a list of room IDs to limit the search to.  NEXT-BATCH may
be a paging token from a previous response."
  ;; See <https://spec.matrix.org/latest/client-server-api/#post_matrixclientv3search>.
  (json-encode
   (ematrix-alist
    "search_categories"
    (ematrix-alist
     "room_events"
     (append (ematrix-alist "search_term" term
                          "order_by" "recent"
                          "event_context" (ematrix-alist "before_limit" 0
                                                       "after_limit" 0
                                                       "include_profile" t))
             (when rooms
               (ematrix-alist "filter" (ematrix-alist "rooms" rooms)))
             (when next-batch
               (ematrix-alist "next_batch" next-batch)))))))

(defun ematrix-search--fetch (buffer)
  "Request the next batch of results for the search in BUFFER."
  (pcase-let (((map session term rooms next-batch)
               (buffer-local-value 'ematrix-search-etc buffer)))
    (with-current-buffer buffer
      (setf (alist-get 'loading ematrix-search-etc) t)
      (ematrix-search--update-header))
    (ematrix-api session "search" :method 'post
      :data (ematrix-search--data term rooms next-batch)
      :then (lambda (data) (ematrix-search--callback buffer data))
      :else (lambda (plz-error)
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (setf (alist-get 'loading ematrix-search-etc) nil)
                  (ematrix-search--update-header)))
              ;; Not every server implements the endpoint: Conduit-derived
              ;; ones answer M_UNRECOGNIZED, and Synapse can be built
              ;; without a search index.
              (ematrix-api-error plz-error)))))

(defun ematrix-search--callback (buffer data)
  "Handle search response DATA for BUFFER."
  (declare (function ematrix--make-event "ematrix"))
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (pcase-let* (((map ('search_categories
                          (map ('room_events (map count results next_batch)))))
                    data)
                   (matches (cl-loop for result being the elements of results
                                     for event = (map-elt result 'result)
                                     when event
                                     collect (cons (map-elt event 'room_id)
                                                   (ematrix--make-event event)))))
        (setf (alist-get 'loading ematrix-search-etc) nil
              (alist-get 'count ematrix-search-etc) count
              ;; Some servers return a token that never changes once the
              ;; results are exhausted, so paging on it would never end.  A
              ;; batch that adds nothing, or that leaves the token where it
              ;; was, is the last one.  (This `setf' is sequential, so the
              ;; comparison still sees the previous token.)
              (alist-get 'next-batch ematrix-search-etc)
              (and matches
                   (not (equal next_batch (alist-get 'next-batch ematrix-search-etc)))
                   next_batch)
              (alist-get 'pending ematrix-search-etc)
              (append (alist-get 'pending ematrix-search-etc) matches))
        (ematrix-search--display)))))

(defun ematrix-search--display ()
  "Display the next batch of pending matches in the current buffer."
  (pcase-let* (((map session seen) ematrix-search-etc)
               (pending (alist-get 'pending ematrix-search-etc))
               (batch (cl-loop repeat ematrix-search-batch-size
                               for match in pending collect match))
               (rooms (ematrix-session-rooms session))
               (firstp (zerop (alist-get 'shown ematrix-search-etc)))
               (absent 0))
    (setf (alist-get 'pending ematrix-search-etc) (nthcdr (length batch) pending))
    (pcase-dolist (`(,room-id . ,event) batch)
      (cond
       ;; Batches from the server may overlap.
       ((gethash (ematrix-event-id event) seen))
       ((not (cl-find room-id rooms :key #'ematrix-room-id :test #'equal))
        ;; A room the session has left or never joined: it has no room
        ;; struct with which to display the event.
        (cl-incf absent))
       (t
        (puthash (ematrix-event-id event) t seen)
        (cl-incf (alist-get 'shown ematrix-search-etc))
        (ematrix-notifications-log-event-to-buffer
         session room-id event :buffer-name (buffer-name)))))
    (ematrix-search--insert-date-headers)
    (ematrix-search--update-header)
    (when firstp
      ;; Events are inserted at or above the window's point, which pushes it
      ;; down the buffer; the newest match is the one to be looking at.
      (goto-char (point-min))
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (set-window-start window (point-min))
        (set-window-point window (point-min))))
    (unless (zerop absent)
      (ematrix-message "Omitted %s match(es) in rooms not in this session"
                     absent))))

(defun ematrix-search--insert-date-headers ()
  "Insert a date header above each run of same-day events.
`ematrix-room--insert-ts-headers' inserts nothing into a newest-first
buffer, because it only inserts a header where the following event is
later than the preceding one.  Existing headers are removed first,
because a later batch may insert events between them."
  (let ((ewoc ematrix-ewoc)
        (inhibit-read-only t)
        (ematrix-room-timestamp-header-format
         ematrix-room-timestamp-header-with-date-format)
        (previous-day nil)
        (node nil))
    (ewoc-filter ewoc (lambda (data) (not (eq 'ts (car-safe data)))))
    (setf node (ewoc-nth ewoc 0))
    (while node
      (let ((data (ewoc-data node)))
        (when (ematrix-event-p data)
          ;; NOTE: Matrix timestamps are in milliseconds.
          (let* ((seconds (/ (ematrix-event-origin-server-ts data) 1000))
                 (day (time-to-days seconds)))
            (unless (eql day previous-day)
              (setf previous-day day)
              (with-silent-modifications
                (ewoc-enter-before ewoc node (list 'ts seconds)))))))
      (setf node (ewoc-next ewoc node)))))

(defun ematrix-search--update-header ()
  "Update the header line of the current search buffer."
  (pcase-let (((map term count shown pending next-batch loading) ematrix-search-etc))
    (setf header-line-format
          (concat (format "Ematrix search: %s" term)
                  (format "  %s shown" shown)
                  (when count
                    (format " of %s" count))
                  (cond (loading "  (loading...)")
                        ((or pending next-batch)
                         (substitute-command-keys
                          "  (\\[ematrix-search-more] for more)")))))))

;;; Footer

(provide 'ematrix-search)

;;; ematrix-search.el ends here
