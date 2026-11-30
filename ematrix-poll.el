;;; ematrix-poll.el --- Polls (MSC3381)  -*- lexical-binding: t; -*-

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

;; Polls: shown in room buffers with their answers, the user's votes
;; (☑) and, when the poll discloses them or has ended, the counts;
;; clicking an answer votes for it; the poll's creator can end it.
;; `ematrix-poll-create' (s p in a room) asks a question.
;;
;; Polls are read in the spec's form ("m.poll") and in those Element and
;; older clients send ("m.poll.start", "org.matrix.msc3381.poll.start"),
;; and sent in all three (as elneo does), so that every client shows
;; them.  Votes are counted as the spec says: a user's latest response
;; counts, responses after the poll's end do not, and a response with
;; no valid answer withdraws the vote.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'ewoc)

(require 'ematrix-api)
(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-ewoc)
(defvar ematrix-room)
(defvar ematrix-session)
(declare-function ematrix-room--ewoc-last-matching "ematrix-room")
(declare-function ematrix-room--insert-event "ematrix-room")

(defconst ematrix-poll-start-types '("m.poll.start" "org.matrix.msc3381.poll.start")
  "Event types of poll starts.")

(defconst ematrix-poll-response-types '("m.poll.response" "org.matrix.msc3381.poll.response")
  "Event types of poll responses.")

(defconst ematrix-poll-end-types '("m.poll.end" "org.matrix.msc3381.poll.end")
  "Event types of poll ends.")

(defface ematrix-poll-question '((t (:inherit bold)))
  "Face for poll questions."
  :group 'ematrix)

(defface ematrix-poll-own '((t (:inherit success)))
  "Face for the user's own votes."
  :group 'ematrix)

;;;; Reading polls

(defun ematrix-poll--text (value)
  "Return the text of VALUE: a string, or an extensible-events text block."
  (cond ((stringp value) value)
        ((or (vectorp value) (listp value))
         (let ((blocks (append value nil)))
           (or (cl-loop for block in blocks
                        when (member (map-elt block 'mimetype) '(nil "text/plain"))
                        return (map-elt block 'body))
               (map-elt (car blocks) 'body))))))

(defun ematrix-poll-parse (content)
  "Return the poll of start CONTENT, as a plist, or nil.
Keys: :question, :answers (an alist of IDs to texts),
:max-selections, :disclosed."
  (pcase-let ((`(,block ,question ,answers ,id-key ,text-key)
               (cond ((map-elt content 'm.poll)
                      (let ((block (map-elt content 'm.poll)))
                        (list block (map-nested-elt block '(question m.text))
                              (map-elt block 'answers) 'm.id 'm.text)))
                     ((map-elt content 'm.poll.start)
                      (let ((block (map-elt content 'm.poll.start)))
                        (list block (map-nested-elt block '(question m.text))
                              (map-elt block 'answers) 'id 'm.text)))
                     ((map-elt content 'org.matrix.msc3381.poll.start)
                      (let ((block (map-elt content 'org.matrix.msc3381.poll.start)))
                        (list block (map-nested-elt block '(question org.matrix.msc1767.text))
                              (map-elt block 'answers) 'id 'org.matrix.msc1767.text))))))
    (when block
      (list :question (or (ematrix-poll--text question) "")
            :answers (cl-loop for answer across (vconcat answers)
                              for id = (map-elt answer id-key)
                              when (stringp id)
                              collect (cons id (or (ematrix-poll--text (map-elt answer text-key)) "")))
            :max-selections (max 1 (or (map-elt block 'max_selections) 1))
            :disclosed (not (string-suffix-p "undisclosed" (or (map-elt block 'kind) "")))))))

(defun ematrix-poll--response-answers (content)
  "Return the answer IDs of poll response CONTENT."
  (append (or (map-elt content 'm.selections)
              (map-nested-elt content '(m.poll.response answers))
              (map-nested-elt content '(org.matrix.msc3381.poll.response answers)))
          nil))

;;;; Responses and ends

(defun ematrix-poll--table (room)
  "Return ROOM's table of polls' responses and ends, by poll ID."
  (or (alist-get 'polls (ematrix-room-local room))
      (setf (alist-get 'polls (ematrix-room-local room)) (make-hash-table :test #'equal))))

(defun ematrix-poll--target (event)
  "Return the ID of the poll that response or end EVENT is about."
  (map-nested-elt (ematrix-event-content event) '(m.relates_to event_id)))

(defun ematrix-poll-record (event room)
  "Record poll response or end EVENT in ROOM.  Return the poll's ID."
  (when-let* ((poll-id (ematrix-poll--target event)))
    (let* ((table (ematrix-poll--table room))
           (record (gethash poll-id table))
           (sender (ematrix-user-id (ematrix-event-sender event)))
           (ts (ematrix-event-origin-server-ts event)))
      (if (member (ematrix-event-type event) ematrix-poll-end-types)
          (unless (and (plist-get record :ended) (<= (plist-get record :ended) ts))
            (setf (plist-get record :ended) ts
                  (plist-get record :ended-by) sender))
        ;; Each sender's responses, since which counts depends on when the
        ;; poll ends, which may be learned later.
        (cl-pushnew (cons ts (ematrix-poll--response-answers (ematrix-event-content event)))
                    (alist-get sender (plist-get record :responses) nil nil #'equal)
                    :test #'equal))
      (puthash poll-id record table)
      poll-id)))

(defun ematrix-poll--ended (event room)
  "Return the time poll EVENT in ROOM ended, or nil.
Only an end sent by the poll's creator, or by someone who may
redact others' messages, counts."
  (let ((record (gethash (ematrix-event-id event) (ematrix-poll--table room))))
    (when-let* ((ended (plist-get record :ended))
                (by (plist-get record :ended-by)))
      (when (or (equal by (ematrix-user-id (ematrix-event-sender event)))
                (>= (ematrix--user-power-level room by)
                    (ematrix--required-power-level room 'redact)))
        ended))))

(defun ematrix-poll-tally (event room)
  "Return the votes on poll EVENT in ROOM: an alist of senders to answer IDs.
Each sender's latest response before the end counts; answers not
in the poll are dropped, and only as many as the poll allows are
kept; a response left with none is no vote."
  (pcase-let* (((map :answers :max-selections) (ematrix-poll-parse (ematrix-event-content event)))
               (ended (ematrix-poll--ended event room))
               (record (gethash (ematrix-event-id event) (ematrix-poll--table room))))
    (cl-loop for (sender . responses) in (plist-get record :responses)
             for latest = (car (cl-sort (cl-remove-if (lambda (response)
                                                        (and ended (> (car response) ended)))
                                                      responses)
                                        #'> :key #'car))
             for valid = (seq-take (delete-dups (cl-remove-if-not
                                                 (lambda (id) (assoc id answers)) (cdr latest)))
                                   max-selections)
             when valid
             collect (cons sender valid))))

;;;; Showing polls

(defun ematrix-poll-format (event room session)
  "Return poll EVENT in ROOM on SESSION formatted, with buttons to vote."
  (pcase-let* ((poll (ematrix-poll-parse (ematrix-event-content event)))
               ((map :question :answers :disclosed :max-selections) poll)
               (user-id (ematrix-user-id (ematrix-session-user session)))
               (creator-p (equal user-id (ematrix-user-id (ematrix-event-sender event))))
               (ended (ematrix-poll--ended event room))
               (votes (ematrix-poll-tally event room))
               (own (alist-get user-id votes nil nil #'equal))
               (show-counts (or disclosed ended))
               (counts (cl-loop for (id . _) in answers
                                collect (cons id (cl-count-if (lambda (vote) (member id (cdr vote)))
                                                              votes))))
               (top (and counts (apply #'max (mapcar #'cdr counts)))))
    (if (null poll)
        (format "%s sent a poll this client cannot read"
                (ematrix--user-displayname-in room (ematrix-event-sender event)))
      (concat
       (format "📊 %s asks: " (ematrix--user-displayname-in room (ematrix-event-sender event)))
       (propertize question 'face 'ematrix-poll-question)
       (propertize (format "  (%s%d vote%s%s)"
                           (if (> max-selections 1) (format "up to %d answers, " max-selections) "")
                           (length votes) (if (= 1 (length votes)) "" "s")
                           (cond (ended ", ended") ((not disclosed) ", results when it ends") (t "")))
                   'face 'shadow)
       (mapconcat
        (pcase-lambda (`(,id . ,text))
          ;; A function, so that each button has its own ID.
          (let* ((count (alist-get id counts nil nil #'equal))
                 (mine (member id own))
                 (label (concat (if mine "☑ " "☐ ") text
                                (if show-counts (format "  %d" count) "")
                                (if (and ended (> top 0) (= count top)) "  🏆" "")))
                 (face (if mine 'ematrix-poll-own 'default)))
            (concat "\n  "
                    (if ended
                        (propertize label 'face face)
                      (ematrix--button-buttonize
                       (propertize label 'face face
                                   'help-echo (if mine "Withdraw this answer" "Vote for this answer"))
                       (lambda (_)
                         (ematrix-poll-vote event room session
                                            (ematrix-poll--toggle own id max-selections))))))))
        answers "")
       (if (and creator-p (not ended))
           (concat "\n  " (ematrix--button-buttonize "[End poll]"
                                                     (lambda (_) (ematrix-poll-end event room session))))
         "")))))

(defun ematrix-poll--toggle (own id max-selections)
  "Return the answers OWN with ID toggled, for a poll of MAX-SELECTIONS."
  (cond ((member id own) (remove id own))
        ((= 1 max-selections) (list id))
        (t (seq-take (append own (list id)) max-selections))))

(defun ematrix-poll-refresh (poll-id)
  "Show the poll POLL-ID again in the current room buffer, if it is there."
  (when-let* ((node (ematrix-room--ewoc-last-matching ematrix-ewoc
                      (lambda (data)
                        (and (ematrix-event-p data) (equal poll-id (ematrix-event-id data)))))))
    (let ((inhibit-read-only t))
      (ewoc-invalidate ematrix-ewoc node))))

(defun ematrix-poll-handle-event (event)
  "Show or record poll EVENT in the current room buffer."
  (let ((type (ematrix-event-type event)))
    (cond ((member type ematrix-poll-start-types)
           (ematrix-room--insert-event event))
          ((when-let* ((poll-id (ematrix-poll-record event ematrix-room)))
             (ematrix-poll-refresh poll-id))))))

;;;; Commands

(defun ematrix-poll--send (room session type content)
  "Send an event of TYPE with CONTENT to ROOM on SESSION."
  (ematrix-api session (format "rooms/%s/send/%s/%s" (url-hexify-string (ematrix-room-id room))
                               type (ematrix--update-transaction-id session))
    :method 'put :version "v3" :data (json-encode content)))

(defun ematrix-poll--text-block (text)
  "Return TEXT as an extensible-events text block."
  (vector (ematrix-alist "mimetype" "text/plain" "body" text)))

;;;###autoload
(defun ematrix-poll-create (room session question answers &optional max-selections undisclosed)
  "Ask QUESTION in a poll with ANSWERS (strings) in ROOM on SESSION.
Voters may pick up to MAX-SELECTIONS answers (default 1).  With
UNDISCLOSED, results show only when the poll ends.  Interactively,
answers are asked for until one is left empty."
  (interactive
   (ematrix-with-room-and-session
     (let* ((question (read-string "Question: "))
            (answers (cl-loop for i from 1
                              for answer = (read-string (format "Answer %d (empty when done): " i))
                              until (string-empty-p answer)
                              collect answer)))
       (when (length< answers 2)
         (user-error "A poll needs two answers or more"))
       (list ematrix-room ematrix-session question answers
             (read-number "How many answers may each vote pick? " 1)
             (not (y-or-n-p "Show the results as people vote? "))))))
  (ematrix--check-not-replaced room)
  (let* ((max-selections (max 1 (min (or max-selections 1) (length answers))))
         (ids (cl-loop for i from 1 to (length answers) collect (format "o%d" i)))
         (fallback (concat question "\n" (cl-loop for answer in answers
                                                  for i from 1
                                                  concat (format "%d. %s\n" i answer))))
         (disclosed (if undisclosed "undisclosed" "disclosed")))
    (ematrix-poll--send
     room session "m.poll.start"
     (ematrix-alist
      "m.text" (ematrix-poll--text-block (string-trim-right fallback))
      "m.poll" (ematrix-alist
                "kind" (concat "m." disclosed)
                "max_selections" max-selections
                "question" (ematrix-alist "m.text" (ematrix-poll--text-block question))
                "answers" (vconcat (cl-mapcar (lambda (id answer)
                                                (ematrix-alist "m.id" id
                                                               "m.text" (ematrix-poll--text-block answer)))
                                              ids answers)))
      "m.poll.start" (ematrix-alist
                      "kind" (concat "m.poll." disclosed)
                      "max_selections" max-selections
                      "question" (ematrix-alist "m.text" question)
                      "answers" (vconcat (cl-mapcar (lambda (id answer)
                                                      (ematrix-alist "id" id "m.text" answer))
                                                    ids answers)))
      "org.matrix.msc3381.poll.start"
      (ematrix-alist
       "kind" (concat "org.matrix.msc3381.poll." disclosed)
       "max_selections" max-selections
       "question" (ematrix-alist "org.matrix.msc1767.text" question)
       "answers" (vconcat (cl-mapcar (lambda (id answer)
                                       (ematrix-alist "id" id "org.matrix.msc1767.text" answer))
                                     ids answers)))))))

(defun ematrix-poll-vote (event room session answers)
  "Vote for ANSWERS (IDs; none to withdraw) in poll EVENT in ROOM on SESSION."
  (let ((answers (vconcat answers)))
    (ematrix-poll--send
     room session "m.poll.response"
     (ematrix-alist "m.relates_to" (ematrix-alist "rel_type" "m.reference"
                                                  "event_id" (ematrix-event-id event))
                    "m.selections" answers
                    "m.poll.response" (ematrix-alist "answers" answers)
                    "org.matrix.msc3381.poll.response" (ematrix-alist "answers" answers)))))

(defun ematrix-poll-end (event room session)
  "End poll EVENT in ROOM on SESSION, after confirming."
  (when (yes-or-no-p "End this poll (no more votes will count)? ")
    (ematrix-poll--send
     room session "m.poll.end"
     (ematrix-alist "m.relates_to" (ematrix-alist "rel_type" "m.reference"
                                                  "event_id" (ematrix-event-id event))
                    "m.text" (ematrix-poll--text-block "Ended the poll")
                    ;; Empty objects.
                    "m.poll.end" (make-hash-table)
                    "org.matrix.msc3381.poll.end" (make-hash-table)))))

(provide 'ematrix-poll)

;;; ematrix-poll.el ends here
