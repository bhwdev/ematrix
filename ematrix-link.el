;;; ematrix-link.el --- matrix: URIs, matrix.to links, Org links  -*- lexical-binding: t; -*-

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

;; Links to rooms, messages and users, as "matrix:" URIs (the spec's
;; URI scheme, MSC2312) or "https://matrix.to/#/" URLs: parsing them,
;; making them, and opening them (`ematrix-link-open'): a room is
;; shown (and joined first if need be, through the link's "via"
;; servers), a message gone to, and a user's direct chat shown (or one
;; started).
;;
;; An "account" query parameter (not in the spec) names the account
;; (user ID) to open the link with; otherwise it is the current
;; buffer's, or one that has joined the room, or the one chosen.
;;
;; Org: "matrix:" links follow these (`org-store-link' in a room buffer
;; stores one to the message at point), and export as matrix.to URLs.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'url-util)
(require 'ewoc)

(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-sessions)
(defvar ematrix-session)
(defvar ematrix-room)
(defvar ematrix-ewoc)
(defvar ematrix-users)
(declare-function ematrix-view-room "ematrix-room")
(declare-function ematrix-room-find-event "ematrix-room")
(declare-function ematrix-room-join "ematrix-room")
(declare-function ematrix-room--server-of "ematrix-room")
(declare-function ematrix--original-event-for "ematrix-lib")

(cl-defstruct ematrix-link
  "Where a link leads."
  (id nil :documentation "A room ID, room alias or user ID, with its sigil.")
  (event-id nil :documentation "A message's ID, with its sigil.")
  (via nil :documentation "Servers to join the room through.")
  (action nil :documentation "\"join\" or \"chat\", if the link says.")
  (account nil :documentation "The user ID of the account to use, if the link says."))

;;;; Parsing

(defun ematrix-link--query (query)
  "Return the alist of QUERY, a URL query string, with repeated keys kept."
  (cl-loop for pair in (split-string (or query "") "&" t)
           for (key value) = (split-string pair "=")
           when value
           collect (cons (url-unhex-string key) (url-unhex-string value))))

(defun ematrix-link--with-query (link query)
  "Set LINK's fields from the alist QUERY; return LINK."
  (setf (ematrix-link-via link) (cl-loop for (key . value) in query
                                         when (equal key "via") collect value)
        (ematrix-link-action link) (alist-get "action" query nil nil #'equal)
        (ematrix-link-account link) (alist-get "account" query nil nil #'equal))
  link)

(defun ematrix-link-parse (string)
  "Return the `ematrix-link' of STRING, a matrix: URI or matrix.to URL, or nil."
  (cond ((string-match (rx bos "matrix:" (group (+ (not (any "?"))))
                           (optional "?" (group (* anything))) eos)
                       string)
         (let* ((query (match-string 2 string))
                (path (split-string (match-string 1 string) "/")))
           (cl-flet ((sigil (kind)
                       (pcase kind
                         ((or "r" "room") "#") ((or "roomid") "!") ((or "u" "user") "@"))))
             (pcase path
               (`(,kind ,id . ,rest)
                (when-let* ((sigil (sigil kind)))
                  (ematrix-link--with-query
                   (make-ematrix-link
                    :id (concat sigil (url-unhex-string id))
                    :event-id (pcase rest
                                (`(,(or "e" "event") ,event-id) (concat "$" (url-unhex-string event-id)))))
                   (ematrix-link--query query))))))))
        ((string-match (rx bos "http" (optional "s") "://matrix.to/#/"
                           (group (or (any "!#@") (seq "%" (or "21" "23" "40")))
                                  (+ (not (any "/?"))))
                           (optional "/" (group (+ (not (any "/?")))))
                           (optional "?" (group (* anything))) eos)
                       string)
         (let ((id (match-string 1 string))
               (event-id (match-string 2 string))
               (query (match-string 3 string)))
           (ematrix-link--with-query
            (make-ematrix-link :id (url-unhex-string id)
                               :event-id (when event-id (url-unhex-string event-id)))
            (ematrix-link--query query))))))

;;;; Making

(defun ematrix-link--query-string (link &optional account-p)
  "Return the query string of LINK, with its account if ACCOUNT-P."
  (let ((pairs (append (mapcar (lambda (server) (cons "via" server)) (ematrix-link-via link))
                       (when (ematrix-link-action link)
                         (list (cons "action" (ematrix-link-action link))))
                       (when (and account-p (ematrix-link-account link))
                         (list (cons "account" (ematrix-link-account link)))))))
    (if pairs
        (concat "?" (mapconcat (pcase-lambda (`(,key . ,value))
                                 (concat key "=" (url-hexify-string value)))
                               pairs "&"))
      "")))

(defun ematrix-link-to-uri (link)
  "Return LINK as a matrix: URI."
  (let ((id (ematrix-link-id link)))
    (concat "matrix:"
            (pcase (aref id 0) (?# "r/") (?! "roomid/") (?@ "u/"))
            (url-hexify-string (substring id 1))
            (if-let* ((event-id (ematrix-link-event-id link)))
                (concat "/e/" (url-hexify-string (substring event-id 1)))
              "")
            (ematrix-link--query-string link t))))

(defun ematrix-link-to-matrix.to (link)
  "Return LINK as a matrix.to URL (which has no account)."
  (concat "https://matrix.to/#/" (url-hexify-string (ematrix-link-id link))
          (if-let* ((event-id (ematrix-link-event-id link)))
              (concat "/" (url-hexify-string event-id))
            "")
          (ematrix-link--query-string link)))

(defun ematrix-link-for (room session &optional event)
  "Return a link to ROOM on SESSION, or to its EVENT."
  (let ((id (ematrix-room-id room))
        (alias (ematrix-room-canonical-alias room)))
    (make-ematrix-link :id (if (and alias (not event)) alias id)
                       :event-id (and event (ematrix-event-id event))
                       ;; Room IDs need a server to join through: the user's.
                       :via (unless (and alias (not event))
                              (ensure-list (ematrix-room--server-of
                                            (ematrix-user-id (ematrix-session-user session)))))
                       :account (ematrix-user-id (ematrix-session-user session)))))

;;;; Opening

(defun ematrix-link--find-room (link session)
  "Return SESSION's room LINK leads to, or nil."
  (let ((id (ematrix-link-id link)))
    (cl-find-if (lambda (room)
                  (if (string-prefix-p "#" id)
                      (equal id (ematrix-room-canonical-alias room))
                    (equal id (ematrix-room-id room))))
                (ematrix-session-rooms session))))

(defun ematrix-link--session (link)
  "Return the session to open LINK with."
  (let ((sessions (mapcar #'cdr ematrix-sessions)))
    (unless sessions
      (user-error "Ematrix: Not connected"))
    (or (when-let* ((account (ematrix-link-account link)))
          (or (alist-get account ematrix-sessions nil nil #'equal)
              (user-error "Ematrix: The link is for account %s, which is not connected" account)))
        (and (bound-and-true-p ematrix-session) (memq ematrix-session sessions) ematrix-session)
        (unless (string-prefix-p "@" (ematrix-link-id link))
          (cl-find-if (lambda (session)
                        (when-let* ((room (ematrix-link--find-room link session)))
                          (eq 'join (ematrix-room-status room))))
                      sessions))
        (if (cdr sessions) (ematrix-complete-session) (car sessions)))))

(defun ematrix-link--show (room session event-id)
  "Show ROOM on SESSION, and go to EVENT-ID if non-nil."
  (ematrix-view-room room session)
  (when event-id
    (ematrix-room-find-event event-id)))

;;;###autoload
(defun ematrix-link-open (link &optional session)
  "Open LINK (an `ematrix-link', or a string to parse) on SESSION.
A room is shown, after joining it (if need be, and the user agrees);
an event is gone to; a user's direct chat is shown, or one started."
  (interactive (list (read-string "Matrix link (matrix: or matrix.to): ")))
  (let* ((link (if (stringp link)
                   (or (ematrix-link-parse link) (user-error "Ematrix: Not a Matrix link: %s" link))
                 link))
         (session (or session (ematrix-link--session link)))
         (id (ematrix-link-id link)))
    (if (string-prefix-p "@" id)
        (ematrix-link--open-user id session)
      (let ((room (ematrix-link--find-room link session))
            (event-id (ematrix-link-event-id link)))
        (if (and room (eq 'join (ematrix-room-status room)))
            (ematrix-link--show room session event-id)
          (when (or (equal "join" (ematrix-link-action link))
                    (yes-or-no-p (format "Join %s as %s? " id
                                         (ematrix-user-id (ematrix-session-user session)))))
            (ematrix-room-join id session
              :via (ematrix-link-via link)
              :then (lambda (room session)
                      (ematrix-link--show room session event-id)))))))))

(defun ematrix-link--open-user (user-id session)
  "Show the direct chat with USER-ID on SESSION, offering to start one."
  (let* ((user (or (gethash user-id ematrix-users) (make-ematrix-user :id user-id)))
         (room (ematrix--direct-room-for-user user session)))
    (if room
        (ematrix-view-room room session)
      (when (yes-or-no-p (format "No direct chat with %s: start one? " user-id))
        (ematrix-send-direct-message
         session user-id (read-string (format "Message to %s: " user-id)))))))

;;;; Commands

;;;###autoload
(defun ematrix-room-copy-link (&optional uri-p)
  "Copy a link to the message at point (or to the room) to the kill ring.
A matrix.to URL, or with URI-P (interactively, with prefix), a
matrix: URI (naming the account)."
  (interactive "P")
  (unless (and ematrix-room ematrix-session)
    (user-error "Not in a room buffer"))
  (let* ((data (ignore-errors (ewoc-data (ewoc-locate ematrix-ewoc))))
         (event (when (ematrix-event-p data)
                  (ematrix--original-event-for data ematrix-session)))
         (link (ematrix-link-for ematrix-room ematrix-session event))
         (string (if uri-p (ematrix-link-to-uri link) (ematrix-link-to-matrix.to link))))
    (kill-new string)
    (message "Copied: %s" string)))

;;;; Org

(declare-function org-link-set-parameters "ol")
(declare-function org-link-store-props "ol")

(defun ematrix-link-org-follow (path _prefix)
  "Open the Org link to matrix:PATH."
  (ematrix-link-open (concat "matrix:" path)))

(defun ematrix-link-org-store ()
  "Store an Org link to the room of the current buffer, or its message at point."
  (when (and (derived-mode-p 'ematrix-room-mode) ematrix-room ematrix-session)
    (let* ((data (ignore-errors (ewoc-data (ewoc-locate ematrix-ewoc))))
           (event (when (ematrix-event-p data)
                    (ematrix--original-event-for data ematrix-session)))
           (link (ematrix-link-for ematrix-room ematrix-session event))
           (room-name (or (ematrix-room-display-name ematrix-room) (ematrix-room-id ematrix-room)))
           (body (and event (map-elt (ematrix-event-content event) 'body))))
      (org-link-store-props
       :type "matrix"
       :link (ematrix-link-to-uri link)
       :description (if body
                        (format "%s: %s" room-name
                                (truncate-string-to-width
                                 (replace-regexp-in-string "\n" " " body) 60 nil nil "…"))
                      room-name)))))

(defun ematrix-link-org-export (path description backend _info)
  "Export the Org link to matrix:PATH with DESCRIPTION for BACKEND, as a matrix.to URL."
  (let* ((link (ematrix-link-parse (concat "matrix:" path)))
         (url (if link (ematrix-link-to-matrix.to link) (concat "matrix:" path)))
         (description (or description url)))
    (pcase backend
      ((or 'html '11ty) (format "<a href=\"%s\">%s</a>" url description))
      ('md (format "[%s](%s)" description url))
      ('latex (format "\\href{%s}{%s}" url description))
      ('texinfo (format "@uref{%s,%s}" url description))
      (_ (if (equal description url) url (format "%s (%s)" description url))))))

(with-eval-after-load 'ol
  (org-link-set-parameters "matrix"
                           :follow #'ematrix-link-org-follow
                           :store #'ematrix-link-org-store
                           :export #'ematrix-link-org-export))

(provide 'ematrix-link)

;;; ematrix-link.el ends here
