;;; ematrix-anon.el --- Screenshot mode: fake names and text  -*- lexical-binding: t; -*-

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

;; `ematrix-anon-mode' shows plausible fakes in place of people's names,
;; rooms' names and topics, and messages' text, so that screenshots
;; disclose nobody's (after elneo's `elneo-anon-mode').  Only what is
;; shown changes: turning it off shows the real text again.  Fakes are
;; the same everywhere for the same person, room or message, but differ
;; from one Emacs session to the next (a random salt), so screenshots
;; taken in different sessions cannot be matched up.  Images still
;; show; buffer names, user IDs in tooltips and messages in the echo
;; area are not faked.

;;; Code:

(require 'cl-lib)

(defvar ematrix-anon--salt nil
  "This session's salt for fakes, made at first use.")

(defconst ematrix-anon--first-names
  ["Avery" "Bailey" "Casey" "Dana" "Ellis" "Finley" "Harper" "Ira" "Jamie" "Kelly"
   "Logan" "Morgan" "Noor" "Perry" "Quinn" "Reese" "Sasha" "Teo" "Uma" "Vic" "Willow" "Wren"]
  "First names of fake people.")

(defconst ematrix-anon--last-names
  ["Abbott" "Bramble" "Calloway" "Dunmore" "Eastwick" "Fairbairn" "Greenwood" "Hartley"
   "Irving" "Jessup" "Kestrel" "Larkspur" "Oakes" "Pemberton" "Quill" "Radcliffe"
   "Sinclair" "Thistlewood" "Underhill" "Vance" "Winthrop"]
  "Last names of fake people.")

(defconst ematrix-anon--room-words
  [["Quiet" "Sunny" "Hidden" "Northern" "Copper" "Velvet" "Little" "Golden" "Misty" "Open"]
   ["Garden" "Harbour" "Workshop" "Library" "Orchard" "Lounge" "Lighthouse" "Studio"
    "Kitchen" "Meadow"]]
  "Words of fake room names.")

(defconst ematrix-anon--words
  ["the" "a" "we" "it" "and" "of" "to" "in" "is" "that" "for" "on" "with" "this"
   "meeting" "draft" "plan" "notes" "tomorrow" "weather" "train" "coffee" "garden"
   "review" "update" "idea" "picture" "lunch" "project" "release" "question" "answer"
   "maybe" "probably" "later" "soon" "today" "again" "really" "quite" "good" "great"
   "small" "next" "last" "first" "new" "old" "think" "know" "send" "read" "look" "try"
   "works" "fixed" "agree" "thanks" "sure" "nice" "right" "done" "ready" "around"]
  "Words of fake messages.")

(defun ematrix-anon--digest (category key)
  "Return a digest (a hex string) of KEY in CATEGORY, salted for this session."
  (unless ematrix-anon--salt
    (setq ematrix-anon--salt (format "%x%x" (random) (random))))
  (secure-hash 'sha256 (concat ematrix-anon--salt "\0" category "\0" (or key ""))))

(defun ematrix-anon--pick (digest offset pool)
  "Return an element of vector POOL chosen by DIGEST from hex OFFSET."
  (aref pool (mod (string-to-number (substring digest offset (+ offset 6)) 16) (length pool))))

(defun ematrix-anon-person (user-id)
  "Return the fake name of the person with USER-ID."
  (let ((digest (ematrix-anon--digest "person" user-id)))
    (concat (ematrix-anon--pick digest 0 ematrix-anon--first-names) " "
            (ematrix-anon--pick digest 6 ematrix-anon--last-names))))

(defun ematrix-anon-room (room-id)
  "Return the fake name of the room with ROOM-ID."
  (let ((digest (ematrix-anon--digest "room" room-id)))
    (concat (ematrix-anon--pick digest 0 (aref ematrix-anon--room-words 0)) " "
            (ematrix-anon--pick digest 6 (aref ematrix-anon--room-words 1)))))

(defun ematrix-anon-text (key text)
  "Return fake text in place of TEXT, which KEY (an event ID, say) identifies.
About as many words, on as many lines, as TEXT."
  (let ((digest (ematrix-anon--digest "text" (concat key "\0" text)))
        (word 0))
    (mapconcat
     (lambda (line)
       (let ((count (length (split-string line "[ \t]+" t))))
         (if (zerop count)
             ""
           (let ((words (cl-loop repeat count
                                 do (cl-incf word)
                                 collect (ematrix-anon--pick
                                          (ematrix-anon--digest "word" (format "%s%d" digest word))
                                          0 ematrix-anon--words))))
             (concat (capitalize (car words))
                     (if (cdr words) (concat " " (string-join (cdr words) " ")) "")
                     ".")))))
     (split-string text "\n") "\n")))

(defvar ematrix-anon-mode)

(defvar ematrix-ewoc)
(declare-function ematrix-room-list-revert "ematrix-room-list")
(declare-function ewoc-refresh "ewoc")

;;;###autoload
(define-minor-mode ematrix-anon-mode
  "Show fake names and text, for screenshots.
People's names, rooms' names and topics, and messages' text are
shown as plausible fakes, the same everywhere in this Emacs session.
Turning it off shows the real ones again.  Images still show; buffer
names, user IDs in tooltips, and the echo area are not faked."
  :global t
  :group 'ematrix
  :lighter " Anon"
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond ((and (derived-mode-p 'ematrix-room-mode) (bound-and-true-p ematrix-ewoc))
             (let ((inhibit-read-only t))
               (ewoc-refresh ematrix-ewoc)))
            ((derived-mode-p 'ematrix-room-list-mode)
             (ignore-errors (ematrix-room-list-revert))))))
  (force-mode-line-update t))

(provide 'ematrix-anon)

;;; ematrix-anon.el ends here
