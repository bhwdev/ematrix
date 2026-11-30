;;; ematrix-lib.el --- Library of Ematrix functions      -*- lexical-binding: t; -*-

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

;; This library provides functions used in other Ematrix libraries.  It exists so they may
;; be required where needed, without causing circular dependencies.

;;; Code:

;;;; Requirements

;; Before the `eval-when-compile' block: libraries it loads also load parts of
;; cl-lib, whose functions must be known as autoloaded at runtime.
(require 'cl-lib)

(eval-when-compile
  (require 'eieio)
  (require 'ewoc)
  (require 'pcase)
  (require 'subr-x)
  
  (require 'taxy-magit-section)

  (require 'ematrix-macros))

(require 'button)
(require 'color)
(require 'ewoc)
(require 'map)
(require 'seq)
(require 'xml)

(require 'ematrix-anon)
(require 'ematrix-api)
(require 'ematrix-structs)

;;;; Variables

(defvar ematrix-sessions)
(defvar ematrix-users)
(defvar ematrix-ewoc)
(defvar ematrix-room)
(defvar ematrix-session)

(defvar ematrix-room-buffer-name-prefix)
(defvar ematrix-room-buffer-name-suffix)
(defvar ematrix-room-leave-kill-buffer)
(defvar ematrix-room-prism)
(defvar ematrix-room-prism-color-adjustment)
(defvar ematrix-room-prism-minimum-contrast)
(defvar ematrix-room-unread-only-counts-notifications)

;;;; Function declarations

;; Instead of using top-level `declare-function' forms (which can easily become obsolete
;; if not kept with the code that needs them), this allows the use of `(declare (function
;; ...))' forms in each function definition, so that if a function is moved or removed,
;; the `declare-function' goes with it.

;; TODO: Propose this upstream.

(eval-and-compile
  (defun ematrix--byte-run--declare-function (_name _args &rest values)
    "Return a `declare-function' form with VALUES.
Allows the use of a form like:

  (declare (function FN FILE ...))

inside of a function definition, effectively keeping its
`declare-function' form inside the function definition, ensuring
that stray such forms don't remain if the function is removed."
    `(declare-function ,@values))

  (cl-pushnew '(function ematrix--byte-run--declare-function) defun-declarations-alist :test #'equal)
  (cl-pushnew '(function ematrix--byte-run--declare-function) macro-declarations-alist :test #'equal))

;;;; Compatibility

;; These workarounds should be removed when they aren't needed.

(defalias 'ematrix--json-parse-buffer
  ;; For non-libjansson builds (those that do have libjansson will see a 4-5x improvement
  ;; in the time needed to parse JSON responses).

  ;; TODO: Suggest mentioning in manual and docstrings that `json-read', et al do not use
  ;; libjansson, while `json-parse-buffer', et al do.
  (if (fboundp 'json-parse-buffer)
      (lambda ()
        (condition-case err
            (json-parse-buffer :object-type 'alist :null-object nil :false-object :json-false)
          (json-parse-error
           (ematrix-message "`json-parse-buffer' signaled `json-parse-error'; falling back to `json-read'... (%S)"
                          (error-message-string err))
           (goto-char (point-min))
           (json-read))))
    'json-read))

;;;;; Emacs 28 color features.

;; Copied from Emacs 28.  See <https://github.com/alphapapa/ement.el/issues/99>.

;; TODO(future): Remove these workarounds when dropping support for Emacs <28.

(eval-and-compile
  (unless (boundp 'color-luminance-dark-limit)
    (defconst ematrix--color-luminance-dark-limit 0.325
      "The relative luminance below which a color is considered \"dark.\"
A \"dark\" color in this sense provides better contrast with
white than with black; see `color-dark-p'.  This value was
determined experimentally.")))

(defalias 'ematrix--color-dark-p
  (if (fboundp 'color-dark-p)
      'color-dark-p
    (with-suppressed-warnings ((free-vars ematrix--color-luminance-dark-limit))
      (lambda (rgb)
        "Whether RGB is more readable against white than black.
RGB is a 3-element list (R G B), each component in the range [0,1].
This predicate can be used both for determining a suitable (black or white)
contrast colour with RGB as background and as foreground."
        (unless (<= 0 (apply #'min rgb) (apply #'max rgb) 1)
          (error "RGB components %S not in [0,1]" rgb))
        ;; Compute the relative luminance after gamma-correcting (assuming sRGB),
        ;; and compare to a cut-off value determined experimentally.
        ;; See https://en.wikipedia.org/wiki/Relative_luminance for details.
        (let* ((sr (nth 0 rgb))
               (sg (nth 1 rgb))
               (sb (nth 2 rgb))
               ;; Gamma-correct the RGB components to linear values.
               ;; Use the power 2.2 as an approximation to sRGB gamma;
               ;; it should be good enough for the purpose of this function.
               (r (expt sr 2.2))
               (g (expt sg 2.2))
               (b (expt sb 2.2))
               (y (+ (* r 0.2126) (* g 0.7152) (* b 0.0722))))
          (< y ematrix--color-luminance-dark-limit))))))

;;;; Functions

;;;;; Commands

(defun ematrix--alias-prompt (prompt session)
  "Return PROMPT for a local alias part, with an example for SESSION's server."
  (format "%s (e.g. \"foo\" for \"#foo:%s\"): "
          prompt (ematrix-server-name (ematrix-session-server session))))

(cl-defun ematrix-create-room
    (session &key name alias topic invite direct-p creation-content encrypted
             (then (lambda (data)
                     (message "Created new room: %s" (alist-get 'room_id data))))
             (visibility 'private))
  "Create new room on SESSION.
Then call function THEN with response data.  Optional string
arguments are NAME, ALIAS, and TOPIC.  INVITE may be a list of
user IDs to invite.  If DIRECT-P, set the \"is_direct\" flag in
the request.  If ENCRYPTED, the room is end-to-end encrypted from
the start.  CREATION-CONTENT may be an alist of extra keys to
include with the request (see Matrix spec).  Interactively, a
private room is encrypted if the user agrees."
  ;; TODO: Document other arguments.
  ;; SPEC: 10.1.1.
  (declare (indent defun))
  (interactive (let ((session (ematrix-complete-session)))
                 (list session
                       :name (read-string "New room name: ")
                       :alias (read-string (ematrix--alias-prompt "New room alias" session))
                       :topic (read-string "New room topic: ")
                       :visibility (completing-read "New room visibility: " '(private public))
                       :encrypted 'ask)))
  (cl-labels ((given-p (var) (and var (not (string-empty-p var)))))
    (pcase-let* ((endpoint "createRoom")
		 (data (ematrix-aprog1
			   (ematrix-alist "visibility" visibility)
			 (when (given-p alias)
			   (push (cons "room_alias_name" alias) it))
			 (when (given-p name)
			   (push (cons "name" name) it))
			 (when (given-p topic)
			   (push (cons "topic" topic) it))
			 (when invite
			   (push (cons "invite" invite) it))
			 (when direct-p
			   (push (cons "is_direct" t) it))
                         (when creation-content
                           (push (cons "creation_content" creation-content) it))
                         (when (if (eq encrypted 'ask)
                                   (and (equal (format "%s" visibility) "private")
                                        (y-or-n-p "Encrypt the room end to end? "))
                                 encrypted)
                           (push (cons "initial_state"
                                       (vector (ematrix-alist "type" "m.room.encryption"
                                                              "state_key" ""
                                                              "content" (ematrix-alist
                                                                         "algorithm" "m.megolm.v1.aes-sha2"))))
                                 it)))))
      (ematrix-api session endpoint :method 'post :data (json-encode data)
        :then then))))

(cl-defun ematrix-create-space
    (session &key name alias topic
             (then (lambda (data)
                     (message "Created new space: %s" (alist-get 'room_id data))))
             (visibility 'private))
  "Create new space on SESSION.
Then call function THEN with response data.  Optional string
arguments are NAME, ALIAS, and TOPIC."
  (declare (indent defun))
  (interactive (let ((session (ematrix-complete-session)))
                 (list session
                       :name (read-string "New space name: ")
                       :alias (read-string (ematrix--alias-prompt "New space alias" session))
                       :topic (read-string "New space topic: ")
                       :visibility (completing-read "New space visibility: " '(private public)))))
  (ematrix-create-room session :name name :alias alias :topic topic :visibility visibility
    :creation-content (ematrix-alist "type" "m.space") :then then))

(defun ematrix-room-leave (room session &optional force-p)
  "Leave ROOM on SESSION.
If FORCE-P, leave without prompting.  ROOM may be an `ematrix-room'
struct, or a room ID or alias string."
  ;; TODO: Rename `room' argument to `room-or-id'.
  (interactive
   (ematrix-with-room-and-session
     :prompt-form (ematrix-complete-room :prompt "Leave room: ")
     (list ematrix-room ematrix-session)))
  (cl-etypecase room
    (ematrix-room)
    (string (setf room (ematrix-afirst (or (equal room (ematrix-room-canonical-alias it))
                                         (equal room (ematrix-room-id it)))
                         (ematrix-session-rooms session)))))
  (when (or force-p (yes-or-no-p (format "Leave room %s? " (ematrix--format-room room))))
    (pcase-let* (((cl-struct ematrix-room id) room)
                 (endpoint (format "rooms/%s/leave" (url-hexify-string id))))
      (ematrix-api session endpoint :method 'post :data ""
        :then (lambda (_data)
                (when ematrix-room-leave-kill-buffer
                  ;; NOTE: This generates a symbol and sets its function value to a lambda
                  ;; which removes the symbol from the hook, removing itself from the hook.
                  ;; TODO: When requiring Emacs 27, use `letrec'.
                  (let* ((leave-fn-symbol (gensym (format "ematrix-leave-%s" room)))
                         (leave-fn (lambda (_session)
                                     (remove-hook 'ematrix-sync-callback-hook leave-fn-symbol)
                                     ;; FIXME: Probably need to unintern the symbol.
                                     (when-let* ((buffer (map-elt (ematrix-room-local room) 'buffer)))
                                       (when (buffer-live-p buffer)
                                         (kill-buffer buffer))))))
                    (setf (symbol-function leave-fn-symbol) leave-fn)
                    (add-hook 'ematrix-sync-callback-hook leave-fn-symbol)))
                (ematrix-message "Left room: %s" (ematrix--format-room room)))
        :else (lambda (plz-error)
                (pcase-let* (((cl-struct plz-error response) plz-error)
                             ((cl-struct plz-response status body) response)
                             ((map error) (json-read-from-string body)))
                  (pcase status
                    (429 (error "Unable to leave room %s: %s" room error))
                    (_ (error "Unable to leave room %s: %s %S" room status plz-error)))))))))
(defalias 'ematrix-leave-room #'ematrix-room-leave)

(defun ematrix-forget-room (room session &optional force-p)
  "Forget ROOM on SESSION.
If FORCE-P (interactively, with prefix), prompt to leave the room
when necessary, and forget the room without prompting."
  (interactive
   (ematrix-with-room-and-session
     :prompt-form (ematrix-complete-room :prompt "Forget room: ")
     (list ematrix-room ematrix-session current-prefix-arg)))
  (pcase-let* (((cl-struct ematrix-room id display-name status) room)
               (endpoint (format "rooms/%s/forget" (url-hexify-string id))))
    (pcase status
      ('join (if (and force-p
                      (yes-or-no-p (format "Leave and forget room %s? (WARNING: You will not be able to rejoin the room to access its content.) "
                                           (ematrix--format-room room))))
                 (progn
                   ;; TODO: Use `letrec'.
                   (let* ((forget-fn-symbol (gensym (format "ematrix-forget-%s" room)))
                          (forget-fn (lambda (_session)
                                       (when (equal 'leave (ematrix-room-status room))
                                         (remove-hook 'ematrix-sync-callback-hook forget-fn-symbol)
                                         ;; FIXME: Probably need to unintern the symbol.
                                         (ematrix-forget-room room session 'force)))))
                     (setf (symbol-function forget-fn-symbol) forget-fn)
                     (add-hook 'ematrix-sync-callback-hook forget-fn-symbol))
                   (ematrix-leave-room room session 'force))
               (user-error "Room %s is joined (must be left before forgetting)"
                           (ematrix--format-room room))))
      ('leave (when (or force-p (yes-or-no-p (format "Forget room \"%s\" (%s)? " display-name id)))
                (ematrix-api session endpoint :method 'post :data ""
                  :then (lambda (_data)
                          ;; NOTE: The spec does not seem to indicate that the action of forgetting
                          ;; a room is synced to other clients, so it seems that we need to remove
                          ;; the room from the session here.
                          (setf (ematrix-session-rooms session)
                                (cl-remove room (ematrix-session-rooms session)))
                          ;; TODO: Indicate forgotten in footer in room buffer.
                          (ematrix-message "Forgot room: %s." (ematrix--format-room room)))))))))

(defun ematrix-ignore-user (user-id session &optional unignore-p)
  "Ignore USER-ID on SESSION.
If UNIGNORE-P (interactively, with prefix), un-ignore USER."
  (interactive (list (ematrix-complete-user-id)
                     (ematrix-complete-session)
                     current-prefix-arg))
  (pcase-let* (((cl-struct ematrix-session account-data) session)
               ;; TODO: Store session account-data events in an alist keyed on type.
               ((map ('content (map ('ignored_users ignored-users))))
                (cl-find "m.ignored_user_list" account-data
                         :key (lambda (event) (alist-get 'type event)) :test #'equal)))
    (if unignore-p
        ;; Being map keys, the user IDs have been interned by `json-read'.
        (setf ignored-users (map-delete ignored-users (intern user-id)))
      ;; Empty maps are used to list ignored users.
      (setf (map-elt ignored-users user-id) nil))
    (ematrix-put-account-data session "m.ignored_user_list" (ematrix-alist "ignored_users" ignored-users)
      :then (lambda (data)
              (ematrix-debug "PUT successful" data)
              (message "Ematrix: User %s %s." user-id (if unignore-p "unignored" "ignored"))))))

(defun ematrix-invite-user (user-id room session)
  "Invite USER-ID to ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  ;; SPEC: 10.4.2.1.
  (interactive
   (ematrix-with-room-and-session
     (list (ematrix-complete-user-id) ematrix-room ematrix-session)))
  (pcase-let* ((endpoint (format "rooms/%s/invite"
                                 (url-hexify-string (ematrix-room-id room))))
               (data (ematrix-alist "user_id" user-id) ))
    (ematrix-api session endpoint :method 'post :data (json-encode data)
      ;; TODO: Handle error codes.
      :then (lambda (_data)
              (message "User %s invited to room \"%s\" (%s)" user-id
                       (ematrix-room-display-name room)
                       (ematrix-room-id room))))))

(defun ematrix-list-members (room session bufferp)
  "Show members of ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  If BUFFERP (interactively, with
prefix), or if there are many members, show in a new buffer;
otherwise show in echo area."
  (interactive
   (ematrix-with-room-and-session
     (list ematrix-room ematrix-session current-prefix-arg)))
  (pcase-let* (((cl-struct ematrix-room members (local (map fetched-members-p))) room)
               (list-members
                (lambda (&optional _)
                  (cond ((or bufferp (> (hash-table-count members) 51))
                         ;; Show in buffer.
                         (let* ((buffer (get-buffer-create (format "*Ematrix members: %s*" (ematrix-room-display-name room))))
                                (members (cl-sort (cl-loop for user being the hash-values of members
                                                           for id = (ematrix-user-id user)
                                                           for displayname = (ematrix--user-displayname-in room user)
                                                           collect (cons displayname id))
                                                  (lambda (a b) (string-collate-lessp a b nil t)) :key #'car))
                                (displayname-width (cl-loop for member in members
                                                            maximizing (string-width (car member))))
                                (format-string (format "%%-%ss <%%s>" displayname-width)))
                           (with-current-buffer buffer
                             (erase-buffer)
                             (save-excursion
                               (dolist (member members)
                                 (insert (format format-string (car member) (cdr member)) "\n"))))
                           (pop-to-buffer buffer)))
                        (t
                         ;; Show in echo area.
                         (message "Members of %s (%s): %s" (ematrix--room-display-name room)
                                  (hash-table-count members)
                                  (string-join (map-apply (lambda (_id user)
                                                            (ematrix--user-displayname-in room user))
                                                          members)
                                               ", ")))))))
    (if fetched-members-p
        (funcall list-members)
      (ematrix--get-joined-members room session
        :then list-members))
    (message "Listing members of %s..." (ematrix--format-room room))))

(defun ematrix-send-direct-message (session user-id message)
  "Send a direct MESSAGE to USER-ID on SESSION.
Uses the latest existing direct room with the user, or creates a
new one automatically if necessary."
  ;; SPEC: 13.23.2.
  (interactive
   (let* ((session (ematrix-complete-session))
	  (user-id (ematrix-complete-user-id))
	  (message (read-string "Message: ")))
     (list session user-id message)))
  (if-let* ((seen-user (gethash user-id ematrix-users))
	    (existing-direct-room (ematrix--direct-room-for-user seen-user session)))
      (progn
        (ematrix-send-message existing-direct-room session :body message)
        (message "Message sent to %s <%s> in room %S <%s>."
                 (ematrix--user-displayname-in existing-direct-room seen-user)
                 user-id
                 (ematrix-room-display-name existing-direct-room) (ematrix-room-id existing-direct-room)))
    ;; No existing room for user: make new one.
    (message "Creating new room for user %s..." user-id)
    (ematrix-create-room session :direct-p t :invite (list user-id) :encrypted t
      :then (lambda (data)
              (let* ((room-id (alist-get 'room_id data))
	             (room (or (cl-find room-id (ematrix-session-rooms session)
                                        :key #'ematrix-room-id)
		               ;; New room hasn't synced yet: make a temporary struct.
		               (make-ematrix-room :id room-id)))
                     (direct-rooms-account-data-event-content
                      ;; FIXME: Make account-data a map.
                      (alist-get 'content (cl-find-if (lambda (event)
                                                        (equal "m.direct" (alist-get 'type event)))
                                                      (ematrix-session-account-data session)))))
                ;; Mark new room as direct: add the room to the account-data event, then
                ;; put the new account data to the server.  (See also:
                ;; <https://github.com/matrix-org/matrix-react-sdk/blob/919aab053e5b3bdb5a150fd90855ad406c19e4ab/src/Rooms.ts#L91>).
                (setf (map-elt direct-rooms-account-data-event-content user-id) (vector room-id))
                (ematrix-put-account-data session "m.direct" direct-rooms-account-data-event-content)
                ;; Send message to new room.
                (ematrix-send-message room session :body message)
                (message "Room \"%s\" created for user %s.  Sending message..."
	                 room-id user-id))))))

(defun ematrix-tag-room (tag room session)
  "Toggle TAG for ROOM on SESSION."
  (interactive
   (ematrix-with-room-and-session
     (let* ((prompt (format "Toggle tag (%s): " (ematrix--format-room ematrix-room)))
            (default-tags
             (ematrix-alist (propertize "Favourite"
                                      'face (when (ematrix--room-tagged-p "m.favourite" ematrix-room)
                                              'transient-value))
                          "m.favourite"
                          (propertize "Low-priority"
                                      'face (when (ematrix--room-tagged-p "m.lowpriority" ematrix-room)
                                              'transient-value))
                          "m.lowpriority"))
            (input (completing-read prompt default-tags))
            (tag (alist-get input default-tags (concat "u." input) nil #'string=)))
       (list tag ematrix-room ematrix-session))))
  (pcase-let* (((cl-struct ematrix-session user) session)
               ((cl-struct ematrix-user (id user-id)) user)
               ((cl-struct ematrix-room (id room-id)) room)
               (endpoint (format "user/%s/rooms/%s/tags/%s"
                                 (url-hexify-string user-id) (url-hexify-string room-id) (url-hexify-string tag)))
               (method (if (ematrix--room-tagged-p tag room) 'delete 'put)))
    ;; TODO: "order".
    ;; FIXME: Removing a tag on a left room doesn't seem to work (e.g. to unfavorite a room after leaving it, but not forgetting it).
    (ematrix-api session endpoint :version "v3" :method method :data (pcase method ('put "{}"))
      :then (lambda (_)
              (ematrix-message "%s tag %S on %s"
                             (pcase method
                               ('delete "Removed")
                               ('put "Added"))
                             tag (ematrix--format-room room)) ))))

(defun ematrix-set-display-name (display-name session)
  "Set DISPLAY-NAME for user on SESSION.
Sets global displayname."
  (interactive
   (let* ((session (ematrix-complete-session))
          (display-name (read-string "Set display-name to: " nil nil
                                     (ematrix-user-displayname (ematrix-session-user session)))))
     (list display-name session)))
  (pcase-let* (((cl-struct ematrix-session user) session)
               ((cl-struct ematrix-user (id user-id)) user)
               (endpoint (format "profile/%s/displayname" (url-hexify-string user-id))))
    (ematrix-api session endpoint :method 'put :version "v3"
      :data (json-encode (ematrix-alist "displayname" display-name))
      :then (lambda (_data)
              (message "Ematrix: Display name set to %S for <%s>" display-name
                       (ematrix-user-id (ematrix-session-user session)))))))

(defun ematrix-room-set-display-name (display-name room session)
  "Set DISPLAY-NAME for user in ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  Sets the name only in ROOM, not
globally."
  (interactive
   (ematrix-with-room-and-session
     (let* ((prompt (format "Set display-name in %S to: "
                            (ematrix--format-room ematrix-room)))
            (display-name (read-string prompt nil nil
                                       (ematrix-user-displayname (ematrix-session-user ematrix-session)))))
       (list display-name ematrix-room ematrix-session))))
  ;; NOTE: This does not seem to be documented in the spec, so we imitate the
  ;; "/myroomnick" command in SlashCommands.tsx from matrix-react-sdk.
  (pcase-let* (((cl-struct ematrix-room state) room)
               ((cl-struct ematrix-session user) session)
               ((cl-struct ematrix-user id) user)
               (member-event (cl-find-if (lambda (event)
                                           (and (equal id (ematrix-event-state-key event))
                                                (equal "m.room.member" (ematrix-event-type event))
                                                (equal "join" (alist-get 'membership (ematrix-event-content event)))))
                                         state)))
    (cl-assert member-event)
    (setf (alist-get 'displayname (ematrix-event-content member-event)) display-name)
    (ematrix-put-state room "m.room.member" id (ematrix-event-content member-event) session
      :then (lambda (_data)
              (message "Ematrix: Display name set to %S for <%s> in %S" display-name
                       (ematrix-user-id (ematrix-session-user session))
                       (ematrix--format-room room))))))

(declare-function mailcap-extension-to-mime "mailcap")
(defun ematrix-set-avatar (filename session)
  "Set FILENAME as the profile avatar on SESSION."
  (interactive
   (let ((session (ematrix-complete-session))
         (filename (read-file-name "Avatar file: " nil nil t)))
     (list filename session)))
  (ematrix-upload session
    :data `(file ,filename)
    ;; Not the whole path, which would tell the server about local files.
    :filename (file-name-nondirectory filename)
    :content-type (progn (require 'mailcap)
                         (or (mailcap-extension-to-mime (file-name-extension filename))
                             "application/octet-stream"))
    :then (lambda (data)
            (pcase-let* (((map ('content_uri uri)) data)
                         ((cl-struct ematrix-session user) session)
                         ((cl-struct ematrix-user (id user-id)) user))
              (ematrix-api session (format "profile/%s/avatar_url" (url-hexify-string user-id))
                :method 'put :version "v3" :data (json-encode (ematrix-alist "avatar_url" uri))
                :then (lambda (_)
                        (message "Ematrix: Avatar set to %s for <%s>" filename
                                 (ematrix-user-id (ematrix-session-user session)))))))))

;;;;;; Describe room

(defvar ematrix-describe-room-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `ematrix-describe-room-mode' buffers.")

(define-derived-mode ematrix-describe-room-mode read-only-mode
  "Ematrix-Describe-Room" "Major mode for `ematrix-describe-room' buffers.")

(defun ematrix-describe-room (room session)
  "Describe ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  (interactive (ematrix-with-room-and-session (list ematrix-room ematrix-session)))
  (cl-labels ((heading (string)
                (propertize (or string "") 'face 'font-lock-builtin-face))
              (id (string)
                (propertize (or string "") 'face 'font-lock-constant-face))
              (member<
                (a b) (string-collate-lessp (car a) (car b) nil t)))
    (pcase-let* (((cl-struct ematrix-room (id room-id) avatar display-name canonical-alias members timeline status topic
                             (local (map fetched-members-p)))
                  room)
                 ((cl-struct ematrix-session user) session)
                 ((cl-struct ematrix-user (id user-id)) user)
                 (inhibit-read-only t))
      (if (not fetched-members-p)
          ;; Members not fetched: fetch them and re-call this command.
          (ematrix--get-joined-members room session
            :then (lambda (_) (ematrix-room-describe room session)))
        (with-current-buffer (get-buffer-create (format "*Ematrix room description: %s*" (or display-name canonical-alias room-id)))
          (let ((inhibit-read-only t))
            (erase-buffer)
            ;; We avoid looping twice by doing a bit more work here and
            ;; returning a cons which we destructure.
            (pcase-let* ((`(,member-pairs . ,name-width)
                          (cl-loop for user being the hash-values of members
                                   for formatted = (ematrix--format-user user room session)
                                   for id = (format "<%s>" (id (ematrix-user-id user)))
                                   collect (cons formatted id)
                                   into pairs
                                   maximizing (string-width id) into width
                                   finally return (cons (cl-sort pairs #'member<) width)))
                         ;; We put the MXID first, because users may use Unicode characters
                         ;; in their displayname, which `string-width' does not always
                         ;; return perfect results for, and putting it last prevents
                         ;; alignment problems.
                         (spec (format "%%-%ss %%s" name-width)))
              (save-excursion
                (insert "\"" (propertize (or display-name canonical-alias room-id) 'face 'font-lock-doc-face) "\"" " is a "
                        (propertize (if (ematrix--space-p room)
                                        "space"
                                      "room")
                                    'face 'font-lock-type-face)
                        " "
                        (propertize (pcase status
                                      ('invite "invited")
                                      ('join "joined")
                                      ('leave "left")
                                      (_ (symbol-name status)))
                                    'face 'font-lock-comment-face)
                        " on session <" (id user-id) ">.\n\n"
                        (heading "Avatar: ") (or avatar "") "\n\n"
                        (heading "ID: ") "<" (id room-id) ">" "\n"
                        (heading "Alias: ") "<" (id canonical-alias) ">" "\n\n"
                        (heading "Topic: ") (propertize (or topic "[none]") 'face 'font-lock-comment-face) "\n\n"
                        (heading "Retrieved events: ") (number-to-string (length timeline)) "\n"
                        (heading "  spanning: ")
                        (format-time-string "%Y-%m-%d %H:%M:%S"
                                            (/ (ematrix-event-origin-server-ts
                                                (car (cl-sort (copy-sequence timeline) #'< :key #'ematrix-event-origin-server-ts)))
                                               1000))
                        (heading " to ")
                        (format-time-string "%Y-%m-%d %H:%M:%S\n\n"
                                            (/ (ematrix-event-origin-server-ts
                                                (car (cl-sort (copy-sequence timeline) #'> :key #'ematrix-event-origin-server-ts)))
                                               1000))
                        (heading "Members") " (" (number-to-string (hash-table-count members)) "):\n")
                (pcase-dolist (`(,formatted . ,id) member-pairs)
                  (insert "  " (format spec id formatted) "\n")))))
          (unless (eq major-mode 'ematrix-describe-room-mode)
            ;; Without this check, activating the mode again causes a "Cyclic keymap
            ;; inheritance" error.
            (ematrix-describe-room-mode))
          (pop-to-buffer (current-buffer)))))))

(defalias 'ematrix-room-describe #'ematrix-describe-room)

;;;;;; Push rules

;; NOTE: Although v1.4 of the spec is available and describes setting the push rules using
;; the "v3" API endpoint, the Element client continues to use the "r0" endpoint, which is
;; slightly different.  This implementation will follow Element's initially, because the
;; spec is not simple, and imitating Element's requests will make it easier.

(defun ematrix-room-notification-state (room session)
  "Return notification state for ROOM on SESSION.
Returns one of nil (meaning default rules are used), `all-loud',
`all', `mentions-and-keywords', or `none'."
  ;; Following the implementation of getRoomNotifsState() in RoomNotifs.ts in matrix-react-sdk.

  ;; TODO: Guest support (in which case the state should be `all').
  ;; TODO: Store account data as a hash table of event types.
  (let ((push-rules (cl-find-if (lambda (alist)
                                  (equal "m.push_rules" (alist-get 'type alist)))
                                (ematrix-session-account-data session))))
    (cl-labels ((override-mute-rule-for-room-p (room)
                  ;; Following findOverrideMuteRule() in RoomNotifs.ts.
                  (when-let* ((overrides (map-nested-elt push-rules '(content global override))))
                    (cl-loop for rule in overrides
                             when (and (alist-get 'enabled rule)
                                       (rule-for-room-p rule room))
                             return rule)))
                (rule-for-room-p (rule room)
                  ;; Following isRuleForRoom() in RoomNotifs.ts.
                  (and (/= 1 (length (alist-get 'conditions rule)))
                       (pcase-let* ((condition (elt (alist-get 'conditions rule) 0))
                                    ((map kind key pattern) condition))
                         (and (equal "event_match" kind)
                              (equal "room_id" key)
                              (equal (ematrix-room-id room) pattern)))))
                (mute-rule-p (rule)
                  (when-let* ((actions (alist-get 'actions rule)))
                    (seq-contains-p actions "dont_notify")))
                ;; NOTE: Although v1.7 of the spec says that "dont_notify" is
                ;; obsolete, the latest revision of matrix-react-sdk (released last week
                ;; as v3.77.1) still works as modeled here.
                (tweak-rule-p (type rule)
                  (when-let* ((actions (alist-get 'actions rule)))
                    (and (seq-contains-p actions "notify")
                         (seq-contains-p actions `(set_tweak . ,type) 'seq-contains-p)))))
      ;; If none of these match, nil is returned, meaning that the default rule is used
      ;; for the room.
      (if (override-mute-rule-for-room-p room)
          'none
        (when-let* ((room-rule (cl-find-if (lambda (rule)
                                            (equal (ematrix-room-id room) (alist-get 'rule_id rule)))
                                          (map-nested-elt push-rules '(content global room)))))
          (cond ((not (alist-get 'enabled room-rule))
                 ;; NOTE: According to comment in getRoomNotifsState(), this assumes that
                 ;; the default is to notify for all messages, which "will be 'wrong' for
                 ;; one to one rooms because they will notify loudly for all messages."
                 'all)
                ((mute-rule-p room-rule)
                 ;; According to comment, a room-level mute still allows mentions to
                 ;; notify.  NOTE: See note above.
                 'mentions-and-keywords)
                ((tweak-rule-p "sound" room-rule) 'all-loud)))))))

(defun ematrix-room-set-notification-state (state room session)
  "Set notification STATE for ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  STATE may be nil to set the rules to
default, `all', `mentions-and-keywords', or `none'."
  ;; This merely attempts to reproduce the behavior of Element's simple notification
  ;; options.  It does not attempt to offer all of the features defined in the spec.  And,
  ;; yes, it is rather awkward, having to sometimes* make multiple requests of different
  ;; "kinds" to set the rules for a single room, but that is how the API works.
  ;;
  ;; * It appears that Element only makes multiple requests of different kinds when
  ;; strictly necessary, but coding that logic now would seem likely to be a waste of
  ;; time, given that Element doesn't even use the latest version of the spec yet.  So
  ;; we'll just do the "dumb" thing and always send requests of both "override" and
  ;; "room" kinds, which appears to Just Work™.
  ;;
  ;; TODO: Match rules to these user-friendly notification states for presentation.  See
  ;; <https://github.com/matrix-org/matrix-react-sdk/blob/8c67984f50f985aa481df24778078030efa39001/src/RoomNotifs.ts>.

  ;; TODO: Support `all-loud' ("all_messages_loud").
  (interactive
   (ematrix-with-room-and-session
     (let* ((prompt (format "Set notification rules for %s: " (ematrix--format-room ematrix-room)))
            (available-states (ematrix-alist "Default" nil
                                           "All messages" 'all
                                           "Mentions and keywords" 'mentions-and-keywords
                                           "None" 'none))
            (selected-rule (completing-read prompt (mapcar #'car available-states) nil t))
            (state (alist-get selected-rule available-states nil nil #'equal)))
       (list state ematrix-room ematrix-session))))
  (cl-labels ((set-rule (kind rule queue message-fn)
                (pcase-let* (((cl-struct ematrix-room (id room-id)) room)
                             (rule-id (url-hexify-string room-id))
                             (endpoint (format "pushrules/global/%s/%s" kind rule-id))
                             (method (if rule 'put 'delete))
                             (then (if rule
                                       ;; Setting rules requires PUTting the rules, then making a second
                                       ;; request to enable them.
                                       (lambda (_data)
                                         (ematrix-api session (concat endpoint "/enabled") :queue queue :version "r0"
                                           :method 'put :data (json-encode (ematrix-alist 'enabled t))
                                           :then message-fn))
                                     message-fn)))
                  (ematrix-api session endpoint :queue queue :method method :version "r0"
                    :data (json-encode rule)
                    :then then
                    :else (lambda (plz-error)
                            (pcase-let* (((cl-struct plz-error response) plz-error)
                                         ((cl-struct plz-response status) response))
                              (pcase status
                                (404 (pcase rule
                                       (`nil
                                        ;; Room already had no rules, so none being found is not an
                                        ;; error.
                                        nil)
                                       (_ ;; Unexpected error: re-signal.
                                        (ematrix-api-error plz-error))))
                                (_ ;; Unexpected error: re-signal.
                                 (ematrix-api-error plz-error)))))))))
    (pcase-let* ((available-states
                  (ematrix-alist
                   nil (ematrix-alist
                        "override" nil
                        "room" nil)
                   'all (ematrix-alist
                         "override" nil
                         "room" (ematrix-alist
                                 'actions (vector "notify" (ematrix-alist
                                                            'set_tweak "sound"
                                                            'value "default"))))
                   'mentions-and-keywords (ematrix-alist
                                           "override" nil
                                           "room" (ematrix-alist
                                                   'actions (vector "dont_notify")))
                   'none (ematrix-alist
                          "override" (ematrix-alist
                                      'actions (vector "dont_notify")
                                      'conditions (vector (ematrix-alist
                                                           'kind "event_match"
                                                           'key "room_id"
                                                           'pattern (ematrix-room-id room))))
                          "room" nil)))
                 (kinds-and-rules (alist-get state available-states nil nil #'equal)))
      (cl-loop with queue = (make-plz-queue :limit 1)
               with total = (1- (length kinds-and-rules))
               for count from 0
               for message-fn = (if (equal count total)
                                    (lambda (_data)
                                      (message "Set notification rules for room: %s" (ematrix--format-room room)))
                                  #'ignore)
               for (kind . state) in kinds-and-rules
               do (set-rule kind state queue message-fn)))))

;;;;; Public functions

;; These functions could reasonably be called by code in other packages.

(cl-defun ematrix-put-state
    (room type key data session
          &key (then (lambda (response-data)
                       (ematrix-debug "State data put on room" response-data data room session))))
  "Put state event of TYPE with KEY and DATA on ROOM on SESSION.
DATA should be an alist, which will become the JSON request
body."
  (declare (indent defun))
  (pcase-let* ((endpoint (format "rooms/%s/state/%s/%s"
                                 (url-hexify-string (ematrix-room-id room))
                                 type key)))
    (ematrix-api session endpoint :method 'put :data (json-encode data)
      ;; TODO: Handle error codes.
      :then then)))

(defun ematrix-message (format-string &rest args)
  "Call `message' on FORMAT-STRING prefixed with \"Ematrix: \"."
  ;; TODO: Use this function everywhere we use `message'.
  (apply #'message (concat "Ematrix: " format-string) args))

(cl-defun ematrix-upload (session &key data filename then else
                                (content-type "application/octet-stream"))
  "Upload DATA with FILENAME to content repository on SESSION.
THEN and ELSE are passed to `ematrix-api', which see."
  (declare (indent defun))
  (ematrix-api session "upload" :method 'post :endpoint-category "media"
    ;; NOTE: Element currently uses "r0" not "v3", so so do we.
    :params (when filename
              (list (list "filename" filename)))
    :content-type content-type :data data :data-type 'binary
    :then then :else else))

(cl-defun ematrix-complete-session (&key (prompt "Session: ") (sessions ematrix-sessions))
  "Return an Ematrix session selected with completion.
SESSIONS is an alist of sessions keyed by user ID, by default
`ematrix-sessions'."
  (pcase (length sessions)
    (0 (user-error "No active sessions.  Call `ematrix-connect' to log in"))
    (1 (cdar sessions))
    (_ (let* ((ids (mapcar #'car sessions))
              (selected-id (completing-read prompt ids nil t)))
         (alist-get selected-id sessions nil nil #'equal)))))

(declare-function ewoc-locate "ewoc")
(cl-defun ematrix-complete-user-id (&key (prompt "User: "))
  "Return a user-id selected with completion.
Selects from seen users on all sessions.  If point is on an
event, suggests the event's sender as initial input.  Allows
unseen user IDs to be input as well."
  (cl-labels ((format-user (user)
                ;; FIXME: Per-room displaynames are now stored in room structs
                ;; rather than user structs, so to be complete, this needs to
                ;; iterate over all known rooms, looking for the user's
                ;; displayname in that room.
                (format "%s <%s>"
                        (ematrix-user-displayname user)
			(ematrix-user-id user))))
    (let* ((display-to-id
	    (cl-loop for key being the hash-keys of ematrix-users
		     using (hash-values value)
		     collect (cons (format-user value) key)))
           (user-at-point (when (equal major-mode 'ematrix-room-mode)
                            (when-let* ((node (ewoc-locate ematrix-ewoc)))
                              (when (ematrix-event-p (ewoc-data node))
                                (format-user (ematrix-event-sender (ewoc-data node)))))))
	   (selected-user (completing-read prompt (mapcar #'car display-to-id)
                                           nil nil user-at-point)))
      (or (alist-get selected-user display-to-id nil nil #'equal)
	  selected-user))))

(cl-defun ematrix-put-account-data
    (session type data &key room
             (then (lambda (received-data)
                     ;; Handle echoed-back account data event (the spec does not explain this,
                     ;; but see <https://github.com/matrix-org/matrix-react-sdk/blob/675b4271e9c6e33be354a93fcd7807253bd27fcd/src/settings/handlers/AccountSettingsHandler.ts#L150>).
                     ;; FIXME: Make session account-data a map instead of a list of events.
                     (if room
                         (push received-data (ematrix-room-account-data room))
                       (push received-data (ematrix-session-account-data session)))

                     ;; NOTE: Commenting out this ematrix-debug form because a bug in Emacs
                     ;; causes this long string to be interpreted as the function's
                     ;; docstring and cause a too-long-docstring warning.

                     ;; (ematrix-debug "Account data put and received back on session %s:  PUT(json-encoded):%S  RECEIVED:%S"
                     ;;              (ematrix-user-id (ematrix-session-user session)) (json-encode data) received-data)
                     )))
  "Put account data of TYPE with DATA on SESSION.
If ROOM, put it on that room's account data.  Also handle the
echoed-back event."
  (declare (indent defun))
  (pcase-let* (((cl-struct ematrix-session (user (cl-struct ematrix-user (id user-id)))) session)
               (room-part (if room (format "/rooms/%s" (ematrix-room-id room)) ""))
               (endpoint (format "user/%s%s/account_data/%s" (url-hexify-string user-id) room-part type)))
    (ematrix-api session endpoint :method 'put :data (json-encode data)
      :then then)))

(defun ematrix-redact (event room session &optional reason)
  "Redact EVENT in ROOM on SESSION, optionally for REASON."
  (pcase-let* (((cl-struct ematrix-event (id event-id)) event)
               ((cl-struct ematrix-room (id room-id)) room)
               (endpoint (format "rooms/%s/redact/%s/%s"
                                 room-id event-id (ematrix--update-transaction-id session)))
               (content (ematrix-alist "reason" reason)))
    (ematrix-api session endpoint :method 'put :data (json-encode content)
      :then (lambda (_data)
              (message "Event %s redacted." event-id)))))

;;;;; Inline functions

(defsubst ematrix--user-color (user)
  "Return USER's color, setting it if necessary.
USER is an `ematrix-user' struct."
  (or (ematrix-user-color user)
      (setf (ematrix-user-color user)
            (ematrix--prism-color (ematrix-user-id user)))))

;;;;; Private functions

;; These functions aren't expected to be called by code in other packages (but if that
;; were necessary, they could be renamed accordingly).

;; (defun ematrix--room-routing (room)
;;   "Return a list of servers to route to ROOM through."
;;   ;; See <https://spec.matrix.org/v1.2/appendices/#routing>.
;;   ;; FIXME: Ensure highest power level user is at least level 50.
;;   ;; FIXME: Ignore servers blocked due to server ACLs.
;;   ;; FIXME: Ignore servers which are IP addresses.
;;   (cl-labels ((most-powerful-user-in
;;                (room))
;;               (servers-by-population-in
;;                (room))
;;               (server-of (user)))
;;     (let (first-server-by-power-level)
;;       (delete-dups
;;        (remq nil
;;              (list
;;               ;; 1.
;;               (or (when-let ((user (most-powerful-user-in room)))
;;                     (setf first-server-by-power-level t)
;;                     (server-of user))
;;                   (car (servers-by-population-in room)))
;;               ;; 2.
;;               (if first-server-by-power-level
;;                   (car (servers-by-population-in room))
;;                 (cl-second (servers-by-population-in room)))
;;               ;; 3.
;;               (cl-third (servers-by-population-in room))))))))

;;;;; Room state and power levels

(defun ematrix--room-state-event (room type &optional state-key)
  "Return ROOM's latest state event of TYPE with STATE-KEY (default \"\")."
  (let ((state-key (or state-key "")))
    (cl-flet ((match (event)
                (and (equal type (ematrix-event-type event))
                     (equal state-key (ematrix-event-state-key event)))))
      ;; Both lists are newest first; state events in the timeline are newer
      ;; than those in the state.
      (or (cl-find-if #'match (ematrix-room-timeline room))
          (cl-find-if #'match (ematrix-room-state room))))))

(defun ematrix--room-replacement (room)
  "Return the ID of the room that replaced ROOM (by its tombstone), or nil."
  (when-let* ((event (ematrix--room-state-event room "m.room.tombstone")))
    (alist-get 'replacement_room (ematrix-event-content event))))

(defun ematrix--check-not-replaced (room)
  "Signal a `user-error' if ROOM has been replaced by another one."
  (when-let* ((replacement (ematrix--room-replacement room)))
    (user-error "This room has been replaced by %s: send there instead (its link is at the end of this room)"
                replacement)))

(defun ematrix--room-predecessor (room)
  "Return the ID of the room ROOM replaced (its creation says), or nil."
  (when-let* ((event (ematrix--room-state-event room "m.room.create")))
    (map-nested-elt (ematrix-event-content event) '(predecessor room_id))))

(defun ematrix--room-creators (room)
  "Return the IDs of ROOM's creators if they have unlimited power, else nil.
That is, in room versions 12 and later (MSC4289): the sender of its
creation event and its \"additional_creators\"."
  (when-let* ((event (ematrix--room-state-event room "m.room.create"))
              (content (ematrix-event-content event))
              (version (alist-get 'room_version content))
              ((>= (string-to-number version) 12)))
    (cons (ematrix-user-id (ematrix-event-sender event))
          (append (alist-get 'additional_creators content) nil))))

(defconst ematrix--infinite-power-level most-positive-fixnum
  "The power level of a room's creators, in room versions 12 and later.")

(defun ematrix--room-power-levels (room)
  "Return the content of ROOM's power levels, or nil if it has none."
  (when-let* ((event (ematrix--room-state-event room "m.room.power_levels")))
    (ematrix-event-content event)))

(defun ematrix--user-power-level (room user-id)
  "Return the power level of USER-ID in ROOM."
  (let ((levels (ematrix--room-power-levels room)))
    (cond ((member user-id (ematrix--room-creators room)) ematrix--infinite-power-level)
          (levels (or (alist-get (intern user-id) (alist-get 'users levels))
                      (alist-get 'users_default levels)
                      0))
          ;; No power levels: the creator has 100.
          ((when-let* ((create (ematrix--room-state-event room "m.room.create")))
             (equal user-id (ematrix-user-id (ematrix-event-sender create))))
           100)
          (t 0))))

(defun ematrix--required-power-level (room action &optional event-type)
  "Return the power level ROOM requires for ACTION.
ACTION is one of `kick', `ban', `redact', `invite', or `state' or
`event' (sending a state event or another event of EVENT-TYPE)."
  (let ((levels (ematrix--room-power-levels room)))
    (pcase action
      ((or 'kick 'ban 'redact)
       (or (alist-get action levels) 50))
      ('invite (or (alist-get 'invite levels) 0))
      ((or 'state 'event)
       (or (and event-type (alist-get (intern event-type) (alist-get 'events levels)))
           (if (eq action 'state)
               ;; Without power levels, any member may send state.
               (if levels (or (alist-get 'state_default levels) 50) 0)
             (or (alist-get 'events_default levels) 0)))))))

(defun ematrix--can-p (room session action &optional event-type)
  "Return non-nil if SESSION's user may do ACTION in ROOM.
ACTION and EVENT-TYPE are as for `ematrix--required-power-level'."
  (>= (ematrix--user-power-level room (ematrix-user-id (ematrix-session-user session)))
      (ematrix--required-power-level room action event-type)))

(defun ematrix--space-p (room)
  "Return non-nil if ROOM is a space."
  (equal "m.space" (ematrix-room-type room)))

(defun ematrix--room-in-space-p (room space)
  "Return non-nil if ROOM is in SPACE on SESSION."
  ;; We could use `ematrix---room-spaces', but since that returns rooms by looking them up
  ;; by ID in the session's rooms list, this is more efficient.
  (pcase-let* (((cl-struct ematrix-room (id parent-id) (local (map children))) space)
               ((cl-struct ematrix-room (id child-id) (local (map parents))) room))
    (or (member parent-id parents)
        (member child-id children))))

(defun ematrix--room-spaces (room session)
  "Return list of ROOM's parent spaces on SESSION."
  ;; NOTE: This only looks in the room's parents list; it doesn't look in every space's children
  ;; list.  This should be good enough, assuming we add to the lists correctly elsewhere.
  (pcase-let* (((cl-struct ematrix-session rooms) session)
               ((cl-struct ematrix-room (local (map parents))) room))
    (seq-filter (lambda (session-room)
                  (member (ematrix-room-id session-room) parents))
                rooms)))

(cl-defun ematrix--prism-color (string &key (contrast-with (face-background 'default nil 'default)))
  "Return a computed color for STRING.
The color is adjusted to have sufficient contrast with the color
CONTRAST-WITH (by default, the default face's background).  The
computed color is useful for user messages, generated room
avatars, etc."
  ;; TODO: Use this instead of `ematrix-room--user-color'.  (Same algorithm ,just takes a
  ;; string as argument.)
  ;; TODO: Try using HSV somehow so we could avoid having so many strings return a
  ;; nearly-black color.
  (cl-labels ((relative-luminance (rgb)
                ;; Copy of `modus-themes-wcag-formula', an elegant
                ;; implementation by Protesilaos Stavrou.  Also see
                ;; <https://en.wikipedia.org/wiki/Relative_luminance> and
                ;; <https://www.w3.org/TR/WCAG20/#relativeluminancedef>.
                (cl-loop for k in '(0.2126 0.7152 0.0722)
                         for x in rgb
                         sum (* k (if (<= x 0.03928)
                                      (/ x 12.92)
                                    (expt (/ (+ x 0.055) 1.055) 2.4)))))
              (contrast-ratio (a b)
                ;; Copy of `modus-themes-contrast'; see above.
                (let ((ct (/ (+ (relative-luminance a) 0.05)
                             (+ (relative-luminance b) 0.05))))
                  (max ct (/ ct))))
              (increase-contrast (color against target toward)
                (let ((gradient (cdr (color-gradient color toward 20)))
                      new-color)
                  (cl-loop do (setf new-color (pop gradient))
                           while new-color
                           until (>= (contrast-ratio new-color against) target)
                           ;; Avoid infinite loop in case of weirdness
                           ;; by returning color as a fallback.
                           finally return (or new-color color)))))
    (let* ((id string)
           (id-hash (float (+ (abs (sxhash id)) ematrix-room-prism-color-adjustment)))
           ;; TODO: Wrap-around the value to get the color I want.
           (ratio (/ id-hash (float most-positive-fixnum)))
           (color-num (round (* (* 255 255 255) ratio)))
           (color-rgb (list (/ (float (logand color-num 255)) 255)
                            (/ (float (ash (logand color-num 65280) -8)) 255)
                            (/ (float (ash (logand color-num 16711680) -16)) 255)))
           (contrast-with-rgb (color-name-to-rgb contrast-with)))
      (when (< (contrast-ratio color-rgb contrast-with-rgb) ematrix-room-prism-minimum-contrast)
        (setf color-rgb (increase-contrast color-rgb contrast-with-rgb ematrix-room-prism-minimum-contrast
                                           (color-name-to-rgb
                                            ;; Ideally we would use the foreground color,
                                            ;; but in some themes, like Solarized Dark,
                                            ;; the foreground color's contrast is too low
                                            ;; to be effective as the value to increase
                                            ;; contrast against, so we use white or black.
                                            (pcase contrast-with
                                              ((or `nil "unspecified-bg")
                                               ;; The `contrast-with' color (i.e. the
                                               ;; default background color) is nil.  This
                                               ;; probably means that we're displaying on
                                               ;; a TTY.
                                               (if (fboundp 'frame--current-backround-mode)
                                                   ;; This function can tell us whether
                                                   ;; the background color is dark or
                                                   ;; light, but it was added in Emacs
                                                   ;; 28.1.
                                                   (pcase (frame--current-backround-mode (selected-frame))
                                                     ('dark "white")
                                                     ('light "black"))
                                                 ;; Pre-28.1: Since faces' colors may be
                                                 ;; "unspecified" on TTY frames, in which
                                                 ;; case we have nothing to compare with, we
                                                 ;; assume that the background color of such
                                                 ;; a frame is black and increase contrast
                                                 ;; toward white.
                                                 "white"))
                                              (_
                                               ;; The `contrast-with` color is usable: test it.
                                               (if (ematrix--color-dark-p (color-name-to-rgb contrast-with))
                                                   "white" "black")))))))
      (apply #'color-rgb-to-hex (append color-rgb (list 2))))))

(cl-defun ematrix--format-user (user &optional (room ematrix-room) (session ematrix-session))
  "Format `ematrix-user' USER for ROOM on SESSION.
ROOM defaults to the value of `ematrix-room'."
  (let ((face (cond ((equal (ematrix-user-id (ematrix-session-user session))
                            (ematrix-user-id user))
                     'ematrix-room-self)
                    (ematrix-room-prism
                     `(:inherit ematrix-room-user :foreground ,(or (ematrix-user-color user)
                                                                 (setf (ematrix-user-color user)
                                                                       (ematrix--prism-color user)))))
                    (t 'ematrix-room-user))))
    ;; FIXME: If a membership state event has not yet been received, this
    ;; sets the display name in the room to the user ID, and that prevents
    ;; the display name from being used if the state event arrives later.
    (propertize (ematrix--user-displayname-in room user)
                'face face
                'help-echo (ematrix-user-id user))))

(cl-defun ematrix--format-user-id (user &key with-id-p (room ematrix-room))
  "Return string describing USER.
If ROOM, return the user's displayname in that room, when set;
otherwise, the user's global displayname.  If WITH-ID-P, quote
the displayname and include the user's MXID, like an email
address.  USER may also be a user-ID string, in which case it is
simply formatted as \"<USER>\"."
  (cl-typecase user
    (ematrix-user
     (let ((displayname (if room
                            ;; FIXME: If a membership state event has not yet been
                            ;; received, this sets the display name in the room to
                            ;; the user ID, and that prevents the display name from
                            ;; being used if the state event arrives later.
                            (ematrix--user-displayname-in room user)
                          (or (ematrix-user-displayname user)
                              (ematrix-user-username user)))))
       (if with-id-p
           (if (equal displayname (ematrix-user-id user))
               ;; User has no displayname: just return the ID.
               (format "<%s>" displayname)
             (format "%S <%s>" displayname (ematrix-user-id user)))
         displayname)))
    ;; TODO: Can we eliminate this case and always call with a user object?
    (string (format "<%s>" user))
    (otherwise (error "Invalid type of USER: %s" (type-of user)))))

(cl-defun ematrix--format-body-mentions
    (body room &key (template "<a href=\"https://matrix.to/#/%s\">%s</a>"))
  "Return string for BODY with mentions in ROOM linkified with TEMPLATE.
TEMPLATE is a format string in which the first \"%s\" is replaced
with the user's MXID and the second with the displayname.  A
mention is qualified by an \"@\"-prefixed displayname or
MXID (optionally suffixed with a colon), or a colon-suffixed
displayname, followed by a blank, question mark, comma, or
period, anywhere in the body."
  ;; Examples:
  ;; "@foo: hi"
  ;; "@foo:matrix.org: hi"
  ;; "foo: hi"
  ;; "@foo and @bar:matrix.org: hi"
  ;; "foo: how about you and @bar ..."
  (declare (indent defun))
  (cl-labels ((members-having-displayname (name members)
                ;; Iterating over the hash table values isn't as efficient as a hash
                ;; lookup, but in most rooms it shouldn't be a problem.
                (cl-loop for user being the hash-values of members
                         when (equal name (ematrix--user-displayname-in room user))
                         collect user)))
    (pcase-let* (((cl-struct ematrix-room members) room)
                 (regexp (rx (or bos bow blank "\n")
                             (or (seq (group
                                       ;; Group 1: full @-prefixed MXID.
                                       "@" (group
                                            ;; Group 2: displayname.  (NOTE: Does not work
                                            ;; with displaynames containing spaces.)
                                            (1+ (seq (optional ".") alnum)))
                                       (optional ":" (1+ (seq (optional ".") alnum))))
                                      (or ":" eow eos (syntax punctuation)))
                                 (seq (group
                                       ;; Group 3: MXID username or displayname.
                                       (1+ (not blank)))
                                      ":" (1+ blank)))))
                 (pos 0) (replace-group) (replacement))
      (while (setf pos (string-match regexp body pos))
        (if (setf replacement
                  (or (when-let* ((member (gethash (match-string 1 body) members)))
                        ;; Found user ID: use it as replacement.
                        (setf replace-group 1)
                        (format template (match-string 1 body)
                                (ematrix--xml-escape-string (ematrix--user-displayname-in room member))))
                      (when-let* ((name (or (when (match-string 2 body)
                                              (setf replace-group 1)
                                              (match-string 2 body))
                                            (prog1 (match-string 3 body)
                                              (setf replace-group 3))))
                                  (members (members-having-displayname name members))
                                  (member (when (= 1 (length members))
                                            ;; If multiple members are found with the same
                                            ;; displayname, do nothing.
                                            (car members))))
                        ;; Found displayname: use it and MXID as replacement.
                        (format template (ematrix-user-id member)
                                (ematrix--xml-escape-string name)))))
            (progn
              ;; Found member: replace and move to end of replacement.
              (setf body (replace-match replacement t t body replace-group))
              (let ((difference (- (length replacement) (length (match-string 0 body)))))
                (setf pos (if (/= 0 difference)
                              ;; Replacement of a different length: adjust POS accordingly.
                              (+ pos difference)
                            (match-end 0)))))
          ;; No replacement: move to end of match.
          (setf pos (match-end 0))))))
  body)

(defun ematrix--event-mentions-room-p (event &rest _ignore)
  "Return non-nil if EVENT mentions \"@room\"."
  (pcase-let (((cl-struct ematrix-event (content (map body))) event))
    (when body
      (string-match-p (rx (or space bos) "@room" eow) body))))

(cl-defun ematrix-complete-room (&key session (predicate #'identity)
                                    (prompt "Room: ") (suggest t))
  "Return a (room session) list selected from SESSION with completion.
If SESSION is nil, select from rooms in all of `ematrix-sessions'.
When SUGGEST, suggest current buffer's room (or a room at point
in a room list buffer) as initial input (i.e. it should be set to
nil when switching from one room buffer to another).  PROMPT may
override the default prompt.  PREDICATE may be a function to
select which rooms are offered; it is also applied to the
suggested room.

Rooms are offered by name, a bridged room's followed by its network
\(see `ematrix-bridge-tags'), and by ID too where names are the same;
the most recently active first, with how long ago that was and how
many unread notifications they have."
  (declare (indent defun))
  (pcase-let* ((sessions (if session
                             (list session)
                           (mapcar #'cdr ematrix-sessions)))
               (pairs (cl-loop for session in sessions
                               append (cl-loop for room in (ematrix-session-rooms session)
                                               when (funcall predicate room)
                                               collect (list room session))))
               (candidates (ematrix--room-candidates pairs))
               (selected-name (completing-read
                               prompt (ematrix--room-completion-table candidates) nil t
                               (when suggest
                                 (when-let* ((suggestion (ematrix--room-at-point)))
                                   (when (or (not predicate)
                                             (funcall predicate suggestion))
                                     (car (cl-find suggestion candidates :key #'cadr))))))))
    (alist-get selected-name candidates nil nil #'string=)))

(defcustom ematrix-bridge-tags
  '(("gvoice" . "GV") ("whatsapp" . "WA") ("slackgo" . "Slack") ("facebookgo" . "FB")
    ("discordgo" . "DC") ("gmessages-sms" . "SMS") ("signal" . "SG") ("telegram" . "TG")
    ("instagram" . "IG"))
  "Short names of bridges' protocols, by their IDs in \"m.bridge\" state.
A bridged room is offered by `ematrix-complete-room' with the name
of the network it is bridged to: the one its bridge gives (Slack's
workspace, say), or else the one here for its protocol, or else its
protocol's ID."
  :type '(alist :key-type (string :tag "Protocol ID") :value-type (string :tag "Name"))
  :group 'ematrix)

(defun ematrix--room-bridge (room)
  "Return the content of ROOM's newest \"m.bridge\" state event, or nil.
\(MSC2346.)  It may be in ROOM's timeline, state, or invite state."
  (cl-loop for events in (list (ematrix-room-timeline room) (ematrix-room-state room)
                               (ematrix-room-invite-state room))
           for event = (cl-find "m.bridge" events :key #'ematrix-event-type :test #'equal)
           when event return (ematrix-event-content event)))

(defun ematrix--room-network (room)
  "Return the name of the network ROOM is bridged to, or nil.
See `ematrix-bridge-tags'."
  (when-let* ((bridge (ematrix--room-bridge room))
              (protocol (map-nested-elt bridge '(protocol id))))
    (or (map-nested-elt bridge '(network displayname))
        (alist-get protocol ematrix-bridge-tags nil nil #'equal)
        protocol)))

(defun ematrix--room-label (room)
  "Return ROOM's name, followed by the network it is bridged to, if any.
A name that has the network in it already (some bridges put it there,
after each member of a group's name) has it once, at the end."
  (let ((name (or (ematrix-room-display-name room)
                  (setf (ematrix-room-display-name room)
                        (ematrix--room-display-name room))
                  "[unnamed]"))
        (network (ematrix--room-network room)))
    (if (or (null network) (equal name network))
        name
      (let ((base (string-trim
                   (replace-regexp-in-string
                    (concat "[ \t]*(" (regexp-quote network) ")") "" name))))
        (if (string-empty-p base) name (format "%s (%s)" base network))))))

(defun ematrix--room-candidates (pairs)
  "Return completion candidates for PAIRS, as (STRING ROOM SESSION) lists.
PAIRS are (ROOM SESSION) lists.  Each STRING is ROOM's label (see
`ematrix--room-label'), with ROOM's ID added where labels are the
same, and the session's user where rooms are."
  (let ((counts (make-hash-table :test #'equal))
        (labels (mapcar (lambda (pair) (ematrix--room-label (car pair))) pairs)))
    (dolist (label labels)
      (cl-incf (gethash label counts 0)))
    (let ((candidates
           (cl-mapcar (lambda (label pair)
                        (cons (if (> (gethash label counts) 1)
                                  (format "%s <%s>" label (ematrix-room-id (car pair)))
                                label)
                              pair))
                      labels pairs)))
      (clrhash counts)
      (dolist (candidate candidates)
        (cl-incf (gethash (car candidate) counts 0)))
      (mapcar (pcase-lambda (`(,string ,room ,session))
                (list (if (> (gethash string counts) 1)
                          (format "%s (%s)" string (ematrix-user-id (ematrix-session-user session)))
                        string)
                      room session))
              candidates))))

(defun ematrix--room-age (room)
  "Return how long ago ROOM's latest event was, briefly: \"5h\", \"3d\"."
  (if-let* ((ts (ematrix-room-latest-ts room)))
      (let ((days (/ (- (float-time) (/ ts 1000.0)) 86400)))
        (cond ((< days 1) (format "%dh" (max 1 (truncate (* days 24)))))
              ((< days 7) (format "%dd" (truncate days)))
              ((< days 365) (format "%dw" (truncate (/ days 7))))
              (t (format "%dy" (truncate (/ days 365))))))
    "-"))

(defun ematrix--room-completion-table (candidates)
  "Return a completion table of CANDIDATES, (STRING ROOM SESSION) lists.
Sorted by the rooms' latest activity, newest first, and annotated
with how long ago it was and the rooms' unread notifications."
  (let ((rooms (make-hash-table :test #'equal))
        (column (+ 2 (min 60 (or (cl-loop for (string) in candidates
                                          maximize (string-width string))
                                 0)))))
    (pcase-dolist (`(,string ,room) candidates)
      (puthash string room rooms))
    (cl-flet ((latest (string)
                (or (when-let* ((room (gethash string rooms)))
                      (ematrix-room-latest-ts room))
                    0)))
      (lambda (string predicate action)
        (if (eq action 'metadata)
            `(metadata
              (category . ematrix-room)
              (annotation-function
               . ,(lambda (string)
                    (if-let* ((room (gethash string rooms)))
                        (let ((unread (alist-get 'notification_count
                                                 (ematrix-room-unread-notifications room))))
                          (concat (propertize " " 'display `(space :align-to ,column))
                                  (propertize (format "%-5s" (ematrix--room-age room))
                                              'face 'font-lock-comment-face)
                                  (if (and (numberp unread) (> unread 0))
                                      (propertize (format "%d unread" unread)
                                                  'face 'font-lock-keyword-face)
                                    "")))
                      "")))
              (display-sort-function
               . ,(lambda (strings)
                    (sort strings (lambda (a b) (> (latest a) (latest b))))))
              (cycle-sort-function . identity))
          (complete-with-action action (mapcar #'car candidates) string predicate))))))

(defun ematrix--message-content (room body &optional formatted-body filter)
  "Return the content of a text message in ROOM with BODY and FORMATTED-BODY.
Mentions in either are linked; FILTER, if non-nil, is then called
with the content and ROOM, and returns it (see
`ematrix-room-send-message-filter').  Replies, threads and
`ematrix--finish-content' are left to the caller."
  (let* ((formatted-body (if formatted-body
                             (ematrix--format-body-mentions formatted-body room)
                           (ematrix--plain-body-mentions-html body room)))
         (content (ematrix-aprog1
                      (ematrix-alist "msgtype" "m.text"
                                     "body" body)
                    (when formatted-body
                      (push (cons "formatted_body" formatted-body) it)
                      (push (cons "format" "org.matrix.custom.html") it)))))
    (if filter
        (funcall filter content room)
      content)))

(defun ematrix--finish-content (content room)
  "Return message CONTENT for ROOM ready to send.
Its intentional mentions are added, and in rooms bridged to
networks in `ematrix-plain-bridges', its formatting removed."
  (setf content (ematrix--add-mentions content))
  (if (ematrix--room-plain-p room)
      (cl-remove-if (lambda (pair) (member (car pair) '("format" "formatted_body")))
                    content)
    content))

(defun ematrix--outgoing-message-content
    (room session body formatted-body replying-to-event filter thread)
  "Return the content of a message to ROOM on SESSION, ready to send.
See `ematrix-send-message' for BODY, FORMATTED-BODY,
REPLYING-TO-EVENT, FILTER and THREAD."
  (let ((content (ematrix--message-content room body formatted-body filter)))
    (when replying-to-event
      (setf replying-to-event (ematrix--original-event-for replying-to-event session)
            content (ematrix--add-reply content replying-to-event room session)))
    (when thread
      (setf (alist-get "m.relates_to" content nil nil #'equal)
            (ematrix-thread-relation (car thread) (cdr thread)
                                     (when replying-to-event
                                       (ematrix-event-id replying-to-event)))))
    (ematrix--finish-content content room)))

(cl-defun ematrix-send-message (room session
                                   &key body formatted-body replying-to-event filter then
                                   thread echo else)
  "Send message to ROOM on SESSION with BODY and FORMATTED-BODY.
THEN may be a function to call after the event is sent
successfully.  It is called with keyword arguments for ROOM,
SESSION, CONTENT, and DATA.

REPLYING-TO-EVENT may be an event the message is
in reply to; the message will reference it appropriately.

FILTER may be a function through which to pass the message's
content object before sending (see,
e.g. `ematrix-room-send-org-filter').

THREAD may be (ROOT-ID . LATEST-ID) of a thread to send the
message into (see `ematrix-thread-relation').

ECHO may be a function called, before the message is sent, with
its final content and transaction ID (for a local echo).  ELSE
may be a function called with the error if sending fails."
  (declare (indent defun))
  (cl-assert (not (string-empty-p body)))
  (cl-assert (or (not formatted-body) (not (string-empty-p formatted-body))))
  (ematrix--check-not-replaced room)
  (pcase-let* (((cl-struct ematrix-room (id room-id)) room)
               (txn-id (ematrix--update-transaction-id session))
               (endpoint (format "rooms/%s/send/m.room.message/%s" (url-hexify-string room-id)
                                 txn-id))
               (content (ematrix--outgoing-message-content
                         room session body formatted-body replying-to-event filter thread))
               (then (or then #'ignore)))
    (when echo
      (funcall echo content txn-id))
    (ematrix-api session endpoint :method 'put :data (json-encode content)
      :then (apply-partially then :room room :session session
                             ;; Data is added when calling back.
                             :content content :data)
      :else (or else #'ematrix-api-error))))

(defalias 'ematrix--button-buttonize
  ;; This isn't nice, but what can you do.
  (cond ((version<= "29.1" emacs-version) #'buttonize)
        ((version<= "28.1" emacs-version) (with-suppressed-warnings ((obsolete button-buttonize))
                                            #'button-buttonize))
        ((version< emacs-version "28.1")
         ;; FIXME: This doesn't set the mouse-face to highlight, and it doesn't use the
         ;; default-button category.  Neither does `button-buttonize', of course, but why?
         (lambda (string callback &optional data)
           "Make STRING into a button and return it.
When clicked, CALLBACK will be called with the DATA as the
function argument.  If DATA isn't present (or is nil), the button
itself will be used instead as the function argument."
           (propertize string
                       'face 'button
                       'button t
                       'follow-link t
                       'category t
                       'button-data data
                       'keymap button-map
                       'action callback)))))

(declare-function ematrix-thread-relation "ematrix-thread")

(defun ematrix--plain-body-mentions-html (body room)
  "Return plain-text BODY as HTML with mentions in ROOM linked.
Return nil if BODY mentions nobody (no HTML is needed then)."
  (let* ((escaped (ematrix--xml-escape-string body))
         (linked (ematrix--format-body-mentions escaped room)))
    (unless (equal linked escaped)
      (replace-regexp-in-string "\n" "<br />" linked))))

;;;;; Light markup

(defconst ematrix--light-markup-url-regexp
  (rx "http" (optional "s") "://" (* (not (any space "<>\"")))
      (not (any space "<>\".,;:!?*)")))
  "Regexp matching a bare link in HTML-escaped text.")

(defun ematrix--light-markup-inline (text)
  "Return HTML-escaped TEXT with its inline light markup made HTML.
Code spans are left alone inside."
  (let ((pos 0) (out nil))
    (cl-flet ((markup (string)
                (thread-last
                  string
                  (replace-regexp-in-string ematrix--light-markup-url-regexp
                                            "<a href=\"\\&\">\\&</a>")
                  (replace-regexp-in-string (rx "**" (group (+ (not (any "*\n")))) "**")
                                            "<strong>\\1</strong>")
                  (replace-regexp-in-string (rx "~~" (group (+ (not (any "~\n")))) "~~")
                                            "<del>\\1</del>")
                  ;; Between blanks (or edges) and blanks or punctuation, so
                  ;; that paths like a/b/c stay as they are.
                  (replace-regexp-in-string
                   (rx (group (or space bos)) "/" (group (+ (not (any "/\n")))) "/"
                       (group (or space punct eos)))
                   "\\1<em>\\2</em>\\3"))))
      (while (string-match (rx "`" (group (+ (not (any "`\n")))) "`") text pos)
        (let ((start (match-beginning 0)) (end (match-end 0)) (code (match-string 1 text)))
          (push (markup (substring text pos start)) out)
          (push (concat "<code>" code "</code>") out)
          (setf pos end)))
      (push (markup (substring text pos)) out)
      (apply #'concat (nreverse out)))))

(defun ematrix--light-markup-html (body)
  "Return BODY's light markup as HTML, or nil if it has none.
The markup: ``` fenced code blocks (with a language after the
opening fence), `code', **bold**, /italic/, ~~struck~~, and bare
links."
  (let* ((parts (split-string (ematrix--xml-escape-string body) "```"))
         (code-p nil) (marked-p nil) (out nil))
    (cl-loop for (part . rest) on parts
             do (if code-p
                    (let* ((language (when (string-match (rx bos (group (+ (any alnum "-+_"))) "\n") part)
                                       (prog1 (match-string 1 part)
                                         (setf part (substring part (match-end 0))))))
                           (part (string-trim part "\n+" "\n+")))
                      (setf marked-p t)
                      (push (format "<pre><code%s>%s</code></pre>"
                                    (if language (format " class=\"language-%s\"" language) "")
                                    part)
                            out))
                  ;; Newlines next to blocks are theirs.
                  (let* ((part (if out (string-remove-prefix "\n" part) part))
                         (part (if rest (string-remove-suffix "\n" part) part))
                         (inline (ematrix--light-markup-inline part)))
                    (unless (equal inline part)
                      (setf marked-p t))
                    (push (replace-regexp-in-string "\n" "<br />" inline) out)))
             do (setf code-p (not code-p)))
    (and marked-p (apply #'concat (nreverse out)))))

;;;;; Faces as HTML

(defun ematrix--face-attribute (face attribute)
  "Return the value of ATTRIBUTE in FACE (a `face' property value), or nil."
  (cond ((or (null face) (eq face 'default)) nil)
        ((keywordp (car-safe face)) (plist-get face attribute))
        ((symbolp face)
         (let ((value (and (facep face) (face-attribute face attribute nil t))))
           (unless (eq value 'unspecified) value)))
        ((listp face)
         (cl-loop for face in face
                  thereis (ematrix--face-attribute face attribute)))))

(defun ematrix--color-hex (color)
  "Return COLOR (a name or #rrggbb) as \"#rrggbb\", or nil."
  (cond ((not (stringp color)) nil)
        ((string-match-p (rx bos "#" (= 6 hex) eos) color) (downcase color))
        ((when-let* ((values (ignore-errors (color-values color))))
           (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (/ v 257)) values))))))

(defun ematrix--face-html (face text)
  "Return HTML-escaped TEXT in tags showing FACE (spec-allowed ones only)."
  (let* ((color (ematrix--color-hex (ematrix--face-attribute face :foreground)))
         (weight (ematrix--face-attribute face :weight))
         (slant (ematrix--face-attribute face :slant))
         (html (ematrix--xml-escape-string text)))
    (when color
      (setf html (format "<span data-mx-color=\"%s\">%s</span>" color html)))
    (when (memq weight '(bold semi-bold extra-bold ultra-bold))
      (setf html (format "<strong>%s</strong>" html)))
    (when (memq slant '(italic oblique))
      (setf html (format "<em>%s</em>" html)))
    html))

(defun ematrix--faces-html (text property)
  "Return TEXT as HTML showing the faces in its PROPERTY, or nil if it has none.
Lines with such faces (yanked code, say) are kept as they are, in
<pre><code> blocks; the other lines are text."
  (let ((lines (split-string text "\n")) (blocks nil))
    (cl-flet ((styled-p (line)
                (cl-loop for i below (length line)
                         thereis (get-text-property i property line))))
      (when (cl-some #'styled-p lines)
        ;; Group consecutive lines into (STYLED-P . LINES) blocks.
        (dolist (line lines)
          (let ((styled (styled-p line)))
            (if (and blocks (eq styled (caar blocks)))
                (push line (cdar blocks))
              (push (list styled line) blocks))))
        (mapconcat
         (pcase-lambda (`(,styled . ,lines))
           (let ((lines (reverse lines)))
             (if styled
                 (format "<pre><code>%s</code></pre>"
                         (mapconcat
                          (lambda (line)
                            (let ((pos 0) (out nil))
                              (while (< pos (length line))
                                (let ((next (next-single-property-change pos property line
                                                                         (length line))))
                                  (push (ematrix--face-html (get-text-property pos property line)
                                                            (substring-no-properties line pos next))
                                        out)
                                  (setf pos next)))
                              (apply #'concat (nreverse out))))
                          lines "\n"))
               (mapconcat (lambda (line) (ematrix--xml-escape-string (substring-no-properties line)))
                          lines "<br />"))))
         (nreverse blocks) "")))))

;;;;; Redaction history

(defcustom ematrix-redaction-history nil
  "Whether to keep what redacted messages said, to reveal them later.
When a message seen is redacted, its sender, time and body are
written to `ematrix-redaction-history-file', so that
`ematrix-room-reveal-redacted' can show it even after a restart,
and `ematrix-show-redaction-history' lists them.
Keeping what others deleted may be expected of moderators, or
unwelcome: it is off by default."
  :type 'boolean
  :group 'ematrix)

(defcustom ematrix-redaction-history-file
  (expand-file-name "ematrix/redactions.jsonl"
                    (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "File of redacted messages' content (see `ematrix-redaction-history').
One JSON object per line; only the user can read it."
  :type 'file
  :group 'ematrix)

(defun ematrix--log-redaction (redacted redaction room)
  "Write what REDACTED (an event) said to the redaction history.
REDACTION is the redaction event, in ROOM."
  (when-let* ((body (map-elt (ematrix-event-content redacted) 'body)))
    (let ((file ematrix-redaction-history-file)
          (record (ematrix-alist "room_id" (ematrix-room-id room)
                                 "event_id" (ematrix-event-id redacted)
                                 "sender" (ematrix-user-id (ematrix-event-sender redacted))
                                 "ts" (ematrix-event-origin-server-ts redacted)
                                 "body" body
                                 "redacted_by" (ematrix-user-id (ematrix-event-sender redaction))
                                 "reason" (map-elt (ematrix-event-content redaction) 'reason)
                                 "redacted_ts" (ematrix-event-origin-server-ts redaction))))
      (with-demoted-errors "Ematrix: Could not keep a redacted message: %S"
        (make-directory (file-name-directory file) t)
        (with-file-modes #o600
          (write-region (concat (json-encode record) "\n") nil file 'append 'silent))))))

(defun ematrix--redaction-history ()
  "Return the redaction history's records (alists), oldest first."
  (when (file-readable-p ematrix-redaction-history-file)
    (with-temp-buffer
      (insert-file-contents ematrix-redaction-history-file)
      (cl-loop for line in (split-string (buffer-string) "\n" t)
               for record = (ignore-errors (json-parse-string line :object-type 'alist
                                                              :null-object nil))
               when record collect record))))

(defun ematrix--logged-redaction (event-id)
  "Return the redaction history's record of EVENT-ID, or nil."
  (cl-find event-id (ematrix--redaction-history)
           :key (lambda (record) (alist-get 'event_id record)) :test #'equal :from-end t))

;;;###autoload
(defun ematrix-show-redaction-history ()
  "Show the redacted messages kept (see `ematrix-redaction-history'), newest first."
  (interactive)
  (let ((records (reverse (ematrix--redaction-history)))
        (buffer (get-buffer-create "*Ematrix redactions*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (if (null records)
            (insert (if ematrix-redaction-history
                        "No redacted message kept yet.\n"
                      "No redacted message kept: `ematrix-redaction-history' is off.\n"))
          (dolist (record records)
            (pcase-let (((map room_id sender ts body redacted_by reason) record))
              (insert (propertize (format-time-string "%F %R" (/ (or ts 0) 1000)) 'face 'shadow)
                      " " (propertize (or sender "?") 'face 'bold)
                      (propertize (format " in %s" (if-let* ((room (cl-loop for (_ . session) in ematrix-sessions
                                                                            thereis (cl-find room_id (ematrix-session-rooms session)
                                                                                             :key #'ematrix-room-id :test #'equal))))
                                                       (ematrix--room-display-name room)
                                                     room_id))
                                  'face 'shadow)
                      (propertize (format "  (redacted by %s%s)" redacted_by
                                          (if (and reason (not (string-empty-p reason)))
                                              (format ": %s" reason) ""))
                                  'face 'shadow)
                      "\n  " (replace-regexp-in-string "\n" "\n  " body) "\n\n"))))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

;;;;; Bridges

(defcustom ematrix-plain-bridges '("telegram")
  "Bridges whose rooms are sent plain text only.
Relays to some networks mangle formatting (Telegram drops HTML
styling): in a room bridged to one of these (by the protocol its
\"m.bridge\" state names, case aside), messages are sent without a
formatted body."
  :type '(repeat (string :tag "Bridge protocol"))
  :group 'ematrix)

(defun ematrix--room-bridge-protocols (room)
  "Return the protocols ROOM is bridged to (by its bridge state events)."
  (delete-dups
   (cl-loop for event in (append (ematrix-room-state room) (ematrix-room-timeline room))
            when (member (ematrix-event-type event) '("m.bridge" "uk.half-shot.bridge"))
            for protocol = (map-nested-elt (ematrix-event-content event) '(protocol id))
            when (stringp protocol)
            collect protocol)))

(defun ematrix--room-plain-p (room)
  "Return non-nil if ROOM is sent plain text only (see `ematrix-plain-bridges')."
  (cl-some (lambda (protocol)
             (cl-member protocol ematrix-plain-bridges :test #'string-equal-ignore-case))
           (ematrix--room-bridge-protocols room)))

(defun ematrix--content-mentions (content)
  "Return the intentional mentions (MSC3952) of message CONTENT.
That is, an alist for its \"m.mentions\": the users its
formatted body links to, and whether its body mentions @room."
  (let* ((formatted (alist-get "formatted_body" content nil nil #'equal))
         (body (alist-get "body" content nil nil #'equal))
         (user-ids (when formatted
                     (let ((start 0) ids)
                       (while (string-match (rx "https://matrix.to/#/"
                                                (group (or "@" "%40") (+ (not (any "\"'<> ?/")))))
                                            formatted start)
                         (push (url-unhex-string (match-string 1 formatted)) ids)
                         (setf start (match-end 0)))
                       (nreverse ids))))
         (room-p (and body (string-match-p (rx (or bos (not (any alnum "_")))
                                               "@room"
                                               (or eos (not (any alnum "_"))))
                                           body))))
    (append (ematrix-alist "user_ids" (vconcat (delete-dups user-ids)))
            (when room-p (ematrix-alist "room" t)))))

(defun ematrix--add-mentions (content)
  "Return message CONTENT with its intentional mentions (MSC3952).
The users and @room it mentions are added to its \"m.mentions\",
which is added even if empty: that tells receiving clients that
it mentions nobody, so they need not guess from its body."
  (let* ((found (ematrix--content-mentions content))
         (existing (alist-get "m.mentions" content nil nil #'equal))
         (user-ids (vconcat (delete-dups (append (map-elt existing "user_ids")
                                                 (map-elt found "user_ids")
                                                 nil)))))
    (setf (alist-get "m.mentions" content nil nil #'equal)
          (append (ematrix-alist "user_ids" user-ids)
                  (when (or (map-elt existing "room") (map-elt found "room"))
                    (ematrix-alist "room" t))))
    content))

(defcustom ematrix-send-reply-fallbacks nil
  "Whether replies repeat the message replied to, for older clients.
The spec has dropped these \"reply fallbacks\" (MSC2781): clients
show the message replied to themselves."
  :type 'boolean
  :group 'ematrix)

(cl-defun ematrix--add-reply (data replying-to-event room &optional session)
  "Return DATA adding reply data for REPLYING-TO-EVENT in ROOM on SESSION.
DATA is an unsent message event's data alist.  The reply mentions
the sender of REPLYING-TO-EVENT (unless that is SESSION's user),
and has a fallback only with `ematrix-send-reply-fallbacks'."
  (unless ematrix-send-reply-fallbacks
    (pcase-let* (((cl-struct ematrix-event (id replying-to-event-id)
                             (sender (cl-struct ematrix-user (id sender-id))))
                  replying-to-event))
      (setf data (append (ematrix-alist "m.relates_to"
                                        (ematrix-alist "m.in_reply_to"
                                                       (ematrix-alist "event_id" replying-to-event-id)))
                         data))
      (setf (alist-get "m.mentions" data nil nil #'equal)
            (ematrix-alist "user_ids"
                           (vconcat
                            (delete-dups
                             (append (map-elt (alist-get "m.mentions" data nil nil #'equal)
                                              "user_ids")
                                     (unless (and session
                                                  (equal sender-id (ematrix-user-id
                                                                    (ematrix-session-user session))))
                                       (list sender-id)))))))
      (cl-return-from ematrix--add-reply data)))
  ;; SPEC: <https://matrix.org/docs/spec/client_server/r0.6.1#id351> "13.2.2.6.1  Rich replies"
  ;; FIXME: Rename DATA.
  (pcase-let* (((cl-struct ematrix-event (id replying-to-event-id)
                           content (sender replying-to-sender))
                replying-to-event)
               ((cl-struct ematrix-user (id replying-to-sender-id)) replying-to-sender)
               ((map ('body replying-to-body) ('formatted_body replying-to-formatted-body)) content)
               (replying-to-sender-name (ematrix--user-displayname-in ematrix-room replying-to-sender))
               (quote-string (format "> <%s> %s\n\n" replying-to-sender-name replying-to-body))
               (reply-body (alist-get "body" data nil nil #'string=))
               (reply-formatted-body (alist-get "formatted_body" data nil nil #'string=))
               (reply-body-with-quote (concat quote-string reply-body))
               (reply-formatted-body-with-quote
                (format "<mx-reply>
  <blockquote>
    <a href=\"https://matrix.to/#/%s/%s\">In reply to</a>
    <a href=\"https://matrix.to/#/%s\">%s</a>
    <br />
    %s
  </blockquote>
</mx-reply>
%s"
                        (ematrix-room-id room) replying-to-event-id replying-to-sender-id replying-to-sender-name
                        ;; TODO: Encode HTML special characters.  Not as straightforward in Emacs as one
                        ;; might hope: there's `web-mode-html-entities' and `org-entities'.  See also
                        ;; <https://emacs.stackexchange.com/questions/8166/encode-non-html-characters-to-html-equivalent>.
                        (or replying-to-formatted-body replying-to-body)
                        (or reply-formatted-body reply-body))))
    ;; NOTE: map-elt doesn't work with string keys, so we use `alist-get'.
    (setf (alist-get "body" data nil nil #'string=) reply-body-with-quote
          (alist-get "formatted_body" data nil nil #'string=) reply-formatted-body-with-quote
          data (append (ematrix-alist "m.relates_to"
                                    (ematrix-alist "m.in_reply_to"
                                                 (ematrix-alist "event_id" replying-to-event-id))
                                    "format" "org.matrix.custom.html")
                       data))
    data))

(defun ematrix--direct-room-for-user (user session)
  "Return last-modified direct room with USER on SESSION, if one exists."
  ;; Loosely modeled on the Element function findDMForUser in createRoom.ts.
  (cl-labels ((membership-event-for-p (event user)
                (and (equal "m.room.member" (ematrix-event-type event))
                     (equal (ematrix-user-id user) (ematrix-event-state-key event))))
              (latest-membership-for (user room)
                (when-let* ((latest-membership-event
                            (car
                             (cl-sort
                              ;; I guess we need to check both state and timeline events.
                              (append (cl-remove-if-not (lambda (event)
                                                          (membership-event-for-p event user))
                                                        (ematrix-room-state room))
                                      (cl-remove-if-not (lambda (event)
                                                          (membership-event-for-p event user))
                                                        (ematrix-room-timeline room)))
                              (lambda (a b)
                                ;; Sort latest first so we can use the car.
                                (> (ematrix-event-origin-server-ts a)
                                   (ematrix-event-origin-server-ts b)))))))
                  (alist-get 'membership (ematrix-event-content latest-membership-event))))
              (latest-event-in (room)
                (car
                 (cl-sort
                  (append (ematrix-room-state room)
                          (ematrix-room-timeline room))
                  (lambda (a b)
                    ;; Sort latest first so we can use the car.
                    (> (ematrix-event-origin-server-ts a)
                       (ematrix-event-origin-server-ts b)))))))
    (let* ((direct-rooms (cl-remove-if-not
                          (lambda (room)
                            (ematrix--room-direct-p room session))
                          (ematrix-session-rooms session)))
           (direct-joined-rooms
            ;; Ensure that the local user is still in each room.
            (cl-remove-if-not
             (lambda (room)
               (equal "join" (latest-membership-for (ematrix-session-user session) room)))
             direct-rooms))
           ;; Since we don't currently keep a member list for each room, we look in the room's
           ;; join events to see if the user has joined or been invited.
           (direct-rooms-with-user
            (cl-remove-if-not
             (lambda (room)
               (member (latest-membership-for user room) '("invite" "join")))
             direct-joined-rooms)))
      (car (cl-sort direct-rooms-with-user
                    (lambda (a b)
                      (> (latest-event-in a) (latest-event-in b))))))))

(defun ematrix--event-replaces-p (a b)
  "Return non-nil if event A replaces event B.
That is, if event A replaces B in their
\"m.relates_to\"/\"m.relations\" and \"m.replace\" metadata, and
the replacement is valid (see `ematrix--valid-replacement-p')."
  (and (ematrix--relation-replaces-p a b)
       (ematrix--valid-replacement-p a b)))

;; Any member of a room can send an edit (`m.replace') naming any message.  The spec
;; lists what makes a replacement valid and says to ignore the others
;; <https://spec.matrix.org/latest/client-server-api/#validity-of-replacement-events>.
;; In encrypted rooms there is one more rule: an encrypted message is replaced by an
;; encrypted edit only (the spec says it should be), lest the homeserver rewrite what it
;; cannot read.  Whether an event came encrypted, the E2EE proxy's marker in its
;; `unsigned' data says (`ematrix--came-encrypted-p'); the proxy removes the marker from
;; events it did not decrypt or make.  An invalid edit is shown as a message of its own.

(defconst ematrix--e2ee-marker 'io.github.bhwdev.ematrix.e2ee
  "Key of the E2EE proxy's marker in the `unsigned' data of events.")

(defun ematrix--came-encrypted-p (event)
  "Return non-nil if EVENT reached the client encrypted.
That is, if the E2EE proxy decrypted it, stands in for it with a
placeholder, or made it from one when its key arrived."
  (let ((marker (alist-get ematrix--e2ee-marker (ematrix-event-unsigned event))))
    (or (eq t (alist-get 'decrypted marker))
        (eq t (alist-get 'utd marker))
        (stringp (alist-get 'repairs marker)))))

(defun ematrix--event-relation (event)
  "Return EVENT's `m.relates_to' as (REL-TYPE . EVENT-ID)."
  (let ((relation (alist-get 'm.relates_to (ematrix-event-content event))))
    (cons (alist-get 'rel_type relation) (alist-get 'event_id relation))))

(defun ematrix--valid-replacement-p (a b)
  "Return non-nil if event A may replace event B.
That is, if they have the same sender and type, neither is a
state event, A has `m.new_content', B is not an edit that A
edits in turn, and A came encrypted if B did.  A stand-in that
the client makes itself, without sender or type, passes."
  (or (null (ematrix-event-sender a)) (null (ematrix-event-sender b))
      (null (ematrix-event-type a)) (null (ematrix-event-type b))
      (and (equal (ematrix-user-id (ematrix-event-sender a))
                  (ematrix-user-id (ematrix-event-sender b)))
           (equal (ematrix-event-type a) (ematrix-event-type b))
           (null (ematrix-event-state-key a))
           (null (ematrix-event-state-key b))
           (alist-get 'm.new_content (ematrix-event-content a))
           (not (and (equal (car (ematrix--event-relation b)) "m.replace")
                     (equal (cdr (ematrix--event-relation a)) (ematrix-event-id b))))
           (or (ematrix--came-encrypted-p a)
               (not (ematrix--came-encrypted-p b))))))

(defun ematrix--relation-replaces-p (a b)
  "Return non-nil if event A replaces event B according to their relations.
That is, A's \"m.relates_to\" or B's \"m.relations\" say so."
  (pcase-let* (((cl-struct ematrix-event (id a-id) (origin-server-ts a-ts)
                           (content (map ('m.relates_to
                                          (map ('rel_type a-rel-type)
                                               ('event_id a-replaces-event-id))))))
                a)
               ((cl-struct ematrix-event (id b-id) (origin-server-ts b-ts)
                           (content (map ('m.relates_to
                                          (map ('rel_type b-rel-type)
                                               ('event_id b-replaces-event-id)))
                                         ('m.relations
                                          (map ('m.replace
                                                (map ('event_id b-replaced-by-event-id))))))))
                b))
    (or (equal a-id b-replaced-by-event-id)
        (and (equal "m.replace" a-rel-type)
             (or (equal a-replaces-event-id b-id)
                 (and (equal "m.replace" b-rel-type)
                      (equal a-replaces-event-id b-replaces-event-id)
                      (>= a-ts b-ts)))))))

(defun ematrix--events-equal-p (a b)
  "Return non-nil if events A and B are essentially equal.
That is, A and B are either the same event (having the same event
ID), or one event replaces the other (in their m.relates_to and
m.replace metadata)."
  (or (equal (ematrix-event-id a) (ematrix-event-id b))
      (ematrix--event-replaces-p a b)
      (ematrix--event-replaces-p b a)))

(defun ematrix--original-event-for (event session)
  "Return the original of EVENT in SESSION.
If EVENT has metadata indicating that it replaces another event,
return the replaced event; otherwise return EVENT.  If a replaced
event can't be found in SESSION's events table, return an ersatz
one that has the expected ID and same sender."
  (pcase-let (((cl-struct ematrix-event sender
                          (content (map ('m.relates_to
                                         (map ('event_id replaced-event-id)
                                              ('rel_type relation-type))))))
               event))
    (pcase relation-type
      ("m.replace" (or (gethash replaced-event-id (ematrix-session-events session))
                       (make-ematrix-event :id replaced-event-id :sender sender)))
      (_ event))))

(defun ematrix--format-room (room &optional topic)
  "Return ROOM formatted with name, alias, ID, and optionally TOPIC.
Suitable for use in completion, etc."
  (if topic
      (format "%s%s(<%s>)%s"
              (or (ematrix-room-display-name room)
                  (setf (ematrix-room-display-name room)
                        (ematrix--room-display-name room)))
              (if (ematrix-room-canonical-alias room)
                  (format " <%s> " (ematrix-room-canonical-alias room))
                " ")
              (ematrix-room-id room)
              (if (ematrix-room-topic room)
                  (format ": \"%s\"" (ematrix-room-topic room))
                ""))
    (format "%s%s(<%s>)"
            (or (ematrix-room-display-name room)
                (setf (ematrix-room-display-name room)
                      (ematrix--room-display-name room)))
            (if (ematrix-room-canonical-alias room)
                (format " <%s> " (ematrix-room-canonical-alias room))
              " ")
            (ematrix-room-id room))))

(defun ematrix--members-alist (room)
  "Return alist of member displaynames mapped to IDs seen in ROOM."
  ;; We map displaynames to IDs because `ematrix-room--format-body-mentions' needs to find
  ;; MXIDs from displaynames.
  (pcase-let* (((cl-struct ematrix-room timeline) room)
               (members-seen (mapcar #'ematrix-event-sender timeline))
               (members-alist))
    (dolist (member members-seen)
      ;; Testing with `benchmark-run-compiled', it appears that using `cl-pushnew' is
      ;; about 10x faster than using `delete-dups'.
      (cl-pushnew (cons (ematrix--user-displayname-in room member)
                        (ematrix-user-id member))
                  members-alist))
    members-alist))

(defun ematrix--mxc-to-url (uri session)
  "Return URL for MXC URI accessed through SESSION.
The URL is the E2EE proxy's (see `ematrix--base-url'), which
decrypts encrypted media."
  (pcase-let* ((server-name) (media-id))
    (string-match (rx "mxc://" (group (1+ (not (any "/"))))
                      "/" (group (1+ anything))) uri)
    (setf server-name (match-string 1 uri)
          media-id (match-string 2 uri))
    (format "%s/_matrix/media/r0/download/%s/%s"
            (ematrix--base-url session) server-name media-id)))

(defun ematrix--mxc-to-endpoint (uri)
  "Return API endpoint for MXC URI.
Returns string suitable for the ENDPOINT argument to `ematrix-api'."
  (string-match (rx "mxc://" (group (1+ (not (any "/"))))
                    "/" (group (1+ anything))) uri)
  (let ((server-name (match-string 1 uri))
        (media-id (match-string 2 uri)))
    (format "media/download/%s/%s" server-name media-id)))

(defun ematrix--remove-face-property (string value)
  "Remove VALUE from STRING's `face' properties.
Used to remove the `button' face from buttons, because that face
can cause undesirable underlining."
  (let ((pos 0))
    (cl-loop for next-face-change-pos = (next-single-property-change pos 'face string)
             for face-at = (get-text-property pos 'face string)
             when face-at
             do (put-text-property pos (or next-face-change-pos (length string))
                                   'face (cl-typecase face-at
                                           (atom (if (equal value face-at)
                                                     nil face-at))
                                           (list (remove value face-at)))
                                   string)
             while next-face-change-pos
             do (setf pos next-face-change-pos))))

(cl-defun ematrix--text-property-search-forward (property predicate string &key (start 0))
  "Return the position at which PROPERTY in STRING matches PREDICATE.
Return nil if not found.  Searches forward from START."
  (declare (indent defun))
  (cl-loop for pos = start then (next-single-property-change pos property string)
           while pos
           when (funcall predicate (get-text-property pos property string))
           return pos))

(cl-defun ematrix--text-property-search-backward (property predicate string &key (start 0))
  "Return the position at which PROPERTY in STRING matches PREDICATE.
Return nil if not found.  Searches backward from START."
  (declare (indent defun))
  (cl-loop for pos = start then (previous-single-property-change pos property string)
           while (and pos (> pos 1))
           when (funcall predicate (get-text-property (1- pos) property string))
           return pos))

(defun ematrix--resize-image (image max-width max-height)
  "Return a copy of IMAGE set to MAX-WIDTH and MAX-HEIGHT.
IMAGE should be one as created by, e.g. `create-image'."
  (declare
   ;; This silences a lint warning on our GitHub CI runs, which use a build of Emacs
   ;; without image support.
   (function image-property "image"))
  ;; It would be nice if the image library had some simple functions to do this sort of thing.
  (let ((new-image (cl-copy-list image)))
    (when (fboundp 'imagemagick-types)
      ;; Only do this when ImageMagick is supported.
      ;; FIXME: When requiring Emacs 27+, remove this (I guess?).
      (setf (image-property new-image :type) 'imagemagick))
    (setf (image-property new-image :max-width) max-width
          (image-property new-image :max-height) max-height)
    new-image))

(defun ematrix--room-alias (room)
  "Return latest m.room.canonical_alias event in ROOM."
  ;; FIXME: This function probably needs to compare timestamps to ensure that older events
  ;; that are inserted at the head of the events lists aren't used instead of newer ones.
  (or (cl-loop for event in (ematrix-room-timeline room)
               when (equal "m.room.canonical_alias" (ematrix-event-type event))
               return (alist-get 'alias (ematrix-event-content event)))
      (cl-loop for event in (ematrix-room-state room)
               when (equal "m.room.canonical_alias" (ematrix-event-type event))
               return (alist-get 'alias (ematrix-event-content event)))))

(declare-function magit-current-section "magit-section")
(declare-function eieio-oref "eieio-core")
(defun ematrix--room-at-point ()
  "Return room at point.
Works in major-modes `ematrix-room-mode',
`ematrix-tabulated-room-list-mode', and `ematrix-room-list-mode'."
  (pcase major-mode
    ('ematrix-room-mode ematrix-room)
    ('ematrix-tabulated-room-list-mode (tabulated-list-get-id))
    ('ematrix-room-list-mode
     (cl-typecase (oref (magit-current-section) value)
       (taxy-magit-section nil)
       (t (pcase (oref (magit-current-section) value)
            (`[,room ,_session] room)))))))

(defun ematrix--room-direct-p (room session)
  "Return non-nil if ROOM on SESSION is a direct chat."
  (cl-labels ((content-contains-room-id (content room-id)
                (cl-loop for (_user-id . room-ids) in content
                         ;; NOTE: room-ids is a vector.
                         thereis (seq-contains-p room-ids room-id))))
    (pcase-let* (((cl-struct ematrix-session account-data) session)
                 ((cl-struct ematrix-room id) room))
      (or (cl-loop for event in account-data
                   when (equal "m.direct" (alist-get 'type event))
                   thereis (content-contains-room-id (alist-get 'content event) id))
          (cl-loop
           ;; Invited rooms have no account-data yet, and their
           ;; directness flag is in invite-state events.
           for event in (ematrix-room-invite-state room)
           thereis (alist-get 'is_direct (ematrix-event-content event)))))))

(defun ematrix--room-display-name (room)
  "Return the displayname for ROOM (a fake, in `ematrix-anon-mode')."
  (if ematrix-anon-mode
      (ematrix-anon-room (ematrix-room-id room))
    (ematrix--room-display-name-1 room)))

(defun ematrix--room-display-name-1 (room)
  "Return the displayname for ROOM."
  ;; SPEC: <https://matrix.org/docs/spec/client_server/r0.6.1#calculating-the-display-name-for-a-room>.
  ;; NOTE: The spec seems incomplete, because the algorithm it recommends does not say how
  ;; or when to use "m.room.member" events for rooms without heroes (e.g. invited rooms).
  ;; TODO: Add SESSION argument and use it to remove local user from names.
  (cl-labels ((latest-event (type content-field)
                (or (cl-loop for event in (ematrix-room-timeline room)
                             when (and (equal type (ematrix-event-type event))
                                       (not (string-empty-p (alist-get content-field (ematrix-event-content event)))))
                             return (alist-get content-field (ematrix-event-content event)))
                    (cl-loop for event in (ematrix-room-state room)
                             when (and (equal type (ematrix-event-type event))
                                       (not (string-empty-p (alist-get content-field (ematrix-event-content event)))))
                             return (alist-get content-field (ematrix-event-content event)))))
              (member-events-name ()
                (when-let* ((member-events (cl-loop for accessor in '(ematrix-room-timeline ematrix-room-state ematrix-room-invite-state)
                                                   append (cl-remove-if-not (apply-partially #'equal "m.room.member")
                                                                            (funcall accessor room)
                                                                            :key #'ematrix-event-type))))
                  (string-join (delete-dups
                                (mapcar (lambda (event)
                                          (ematrix--user-displayname-in room (ematrix-event-sender event)))
                                        member-events))
                               ", ")))
              (heroes-name ()
                (pcase-let* (((cl-struct ematrix-room summary) room)
                             ((map ('m.heroes hero-ids) ('m.joined_member_count joined-count)
                                   ('m.invited_member_count invited-count))
                              summary))
                  ;; TODO: Disambiguate hero display names.
                  (when hero-ids
                    (cond ((<= (+ joined-count invited-count) 1)
                           ;; Empty room.
                           (empty-room hero-ids joined-count))
                          ((>= (length hero-ids) (1- (+ joined-count invited-count)))
                           ;; Members == heroes.
                           (hero-names hero-ids))
                          ((and (< (length hero-ids) (1- (+ joined-count invited-count)))
                                (> (+ joined-count invited-count) 1))
                           ;; More members than heroes.
                           (heroes-and-others hero-ids joined-count))))))
              (hero-names (heroes)
                (string-join (mapcar #'hero-name heroes) ", "))
              (hero-name (id)
                (if-let* ((user (gethash id ematrix-users)))
                    (ematrix--user-displayname-in room user)
                  id))
              (heroes-and-others (heroes joined)
                (format "%s, and %s others" (hero-names heroes)
                        (- joined (length heroes))))
              (name-override ()
                (when-let* ((event (alist-get "org.matrix.msc3015.m.room.name.override"
                                             (ematrix-room-account-data room)
                                             nil nil #'equal)))
                  (map-nested-elt event '(content name))))
              (empty-room (heroes joined)
                (pcase (length heroes)
                  (0 "Empty room")
                  ((pred (>= 5)) (format "Empty room (was %s)"
                                         (hero-names heroes)))
                  (_ (format "Empty room (was %s)"
                             (heroes-and-others heroes joined))))))
    (or (name-override)
        (latest-event "m.room.name" 'name)
        (latest-event "m.room.canonical_alias" 'alias)
        ;; Computed by the server, with heroes' display names (sliding sync).
        (alist-get 'server-name (ematrix-room-local room))
        (heroes-name)
        (member-events-name)
        (ematrix-room-id room))))
(defun ematrix--room-favourite-p (room)
  "Return non-nil if ROOM is tagged as favourite."
  (ematrix--room-tagged-p "m.favourite" room))

(defun ematrix--room-low-priority-p (room)
  "Return non-nil if ROOM is tagged as low-priority."
  (ematrix--room-tagged-p "m.lowpriority" room))

(defun ematrix--room-tagged-p (tag room)
  "Return non-nil if ROOM has TAG."
  ;; TODO: Use `make-ematrix-event' on account-data events.
  (pcase-let* (((cl-struct ematrix-room account-data) room)
               (tag-event (alist-get "m.tag" account-data nil nil #'equal)))
    (when tag-event
      (pcase-let (((map ('content (map tags))) tag-event))
        (cl-typecase tag
          ;; Tags are symbols internally, because `json-read' converts map keys to them.
          (string (setf tag (intern tag))))
        (assoc tag tags)))))

(defun ematrix--room-unread-p (room session)
  "Return non-nil if ROOM is considered unread for SESSION.
The room is unread if it has a modified, live buffer; if it has
non-zero unread notification counts; or if its fully-read marker
is not at the latest known message event."
  ;; Roughly equivalent to the "red/gray/bold/idle" states listed in
  ;; <https://github.com/matrix-org/matrix-react-sdk/blob/b0af163002e8252d99b6d7075c83aadd91866735/docs/room-list-store.md#list-ordering-algorithm-importance>.
  (pcase-let* (((cl-struct ematrix-room timeline account-data unread-notifications receipts
                           (local (map buffer)))
                room)
               ((cl-struct ematrix-session user) session)
               ((cl-struct ematrix-user (id our-id)) user)
               ((map notification_count highlight_count) unread-notifications)
               (fully-read-event-id (map-nested-elt (alist-get "m.fully_read" account-data nil nil #'equal)
                                                    '(content event_id))))
    ;; MAYBE: Ignore whether the buffer is modified.  Since we have a better handle on how
    ;; Matrix does notifications/unreads/highlights, maybe that's not needed, and it would
    ;; be more consistent to ignore it.
    (or (and buffer (buffer-modified-p buffer))
        ;; Servers may omit either count (e.g. Tuwunel omits zero counts).
        (and unread-notifications
             (or (not (zerop (or notification_count 0)))
                 (not (zerop (or highlight_count 0)))))
        ;; NOTE: This is *WAY* too complicated, but it seems roughly equivalent to doesRoomHaveUnreadMessages() from
        ;; <https://github.com/matrix-org/matrix-react-sdk/blob/7fa01ffb068f014506041bce5f02df4f17305f02/src/Unread.ts#L52>.
        (when (and (not ematrix-room-unread-only-counts-notifications)
                   timeline)
          ;; A room should rarely, if ever, have a nil timeline, but in case it does
          ;; (which apparently can happen, given user reports), it should not be
          ;; considered unread.
          (cl-labels ((event-counts-toward-unread-p (event)
                        ;; NOTE: We only consider message events, so membership, reaction,
                        ;; etc. events will not mark a room as unread.  Ideally, I think
                        ;; that join/leave events should, at least optionally, mark a room
                        ;; as unread (e.g. in a 1:1 room with a friend, if the other user
                        ;; left, one would probably want to know, and marking the room
                        ;; unread would help the user notice), but since membership events
                        ;; have to be processed to understand their meaning, it's not
                        ;; straightforward to know whether one should mark a room unread.

                        ;; FIXME: Use code from `ematrix-room--format-member-event' to
                        ;; distinguish ones that should count.
                        (equal "m.room.message" (ematrix-event-type event))))
            (let ((our-read-receipt-event-id (car (gethash our-id receipts)))
                  (first-counting-event (cl-find-if #'event-counts-toward-unread-p timeline)))
              (cond ((equal fully-read-event-id (ematrix-event-id (car timeline)))
                     ;; The fully-read marker is at the last known event: the room is read.
                     nil)
                    ((and (not our-read-receipt-event-id)
                          (when first-counting-event
                            (and (not (equal fully-read-event-id (ematrix-event-id first-counting-event)))
                                 (not (equal our-id (ematrix-user-id (ematrix-event-sender first-counting-event)))))))
                     ;; The room has no read receipt, and the latest message event is not
                     ;; the event at which our fully-read marker is at, and it is not sent
                     ;; by us: the room is unread.  (This is a kind of failsafe to ensure
                     ;; the user doesn't miss any messages, but it's unclear whether this
                     ;; is really correct or best.)
                     t)
                    ((equal our-id (ematrix-user-id (ematrix-event-sender (car timeline))))
                     ;; We sent the last event: the room is read.
                     nil)
                    ((and first-counting-event
                          (equal our-id (ematrix-user-id (ematrix-event-sender first-counting-event))))
                     ;; We sent the last message event: the room is read.
                     nil)
                    ((cl-loop for event in timeline
                              when (event-counts-toward-unread-p event)
                              return (and (not (equal our-read-receipt-event-id (ematrix-event-id event)))
                                          (not (equal fully-read-event-id (ematrix-event-id event)))))
                     ;; The latest message event is not the event at which our
                     ;; read-receipt or fully-read marker are at: the room is unread.
                     t))))))))

(defun ematrix--update-transaction-id (session)
  "Return SESSION's incremented transaction ID formatted for sending.
Increments ID and appends current timestamp to avoid reuse
problems."
  ;; TODO: Naming things is hard.
  ;; In the event that Emacs isn't killed cleanly and the session isn't saved to disk, the
  ;; transaction ID would get reused the next time the user connects.  To avoid that, we
  ;; append the current time to the ID.  (IDs are just strings, and Element does something
  ;; similar, so this seems reasonable.)
  (format "%s-%s"
          (cl-incf (ematrix-session-transaction-id session))
          (format-time-string "%s")))

(defun ematrix--user-displayname-in (room user &optional recalculatep)
  "Return the displayname for USER in ROOM.
If RECALCULATEP, force recalculation; otherwise return a cached
name if available."
  ;; SPEC: <https://matrix.org/docs/spec/client_server/r0.6.1#calculating-the-display-name-for-a-user>.
  ;; NOTE: Both state and timeline events must be searched.  (A helpful user
  ;; in #matrix-dev:matrix.org, Michael (t3chguy), clarified this for me).
  (or (when ematrix-anon-mode
        (ematrix-anon-person (ematrix-user-id user)))
      (unless recalculatep
        (gethash user (ematrix-room-displaynames room)))
      (cl-labels ((event-sets-displayname (event)
                    (and (eq user (ematrix-event-sender event))
                         (equal "m.room.member" (ematrix-event-type event))
                         (equal "join" (alist-get 'membership (ematrix-event-content event)))
                         (alist-get 'displayname (ematrix-event-content event)))))
        ;; Search timeline events before state events, because IIUC they should be more
        ;; recent.  Also, we assume that the timeline and state events are sorted
        ;; most-recent-first, so the first such event found is the one to use.
        (if-let* ((name (or (cl-loop for event in (ematrix-room-timeline room)
                                     when (event-sets-displayname event)
                                     return it)
                            (cl-loop for event in (ematrix-room-state room)
                                     when (event-sets-displayname event)
                                     return it))))
            (puthash user name (ematrix-room-displaynames room))
          ;; FIXME: Add step 3 of the spec.  For now we skip to step 4.
          ;; No membership state event: use pre-calculated displayname or ID.
          ;; Rather than the ID, the name in the event, once it is fetched.
          (let ((name (ematrix-user-displayname user)))
            (if (or name (not (ematrix--fetch-member room user)))
                (puthash user (or name (ematrix-user-id user)) (ematrix-room-displaynames room))
              (ematrix-user-id user)))))))

(defvar ematrix--member-fetches (make-hash-table :test #'eq :weakness 'key)
  "Users whose membership events have been fetched, by room.
Each value is an alist of user IDs to `pending' or `done'.")

(defvar ematrix--member-queue (make-plz-queue :limit 5)
  "`plz' queue of `ematrix--fetch-member''s requests.
A buffer of search results may name many members not loaded.")

(defun ematrix--fetch-member (room user)
  "Fetch USER's membership event in ROOM, unless it has been already.
Return non-nil if it is being fetched.  For a user with no name at
all, to be shown by ID meanwhile.  With lazy-loaded members, a
sync only brings those of the senders of the events it brings: not
of others' events, such as those of the notifications endpoint,
replies' parents, threads and search results.  Once it arrives, the
user's name in ROOM is that event's, and ROOM's events from USER are
shown again (see `ematrix--user-name-changed')."
  (let* ((user-id (ematrix-user-id user))
         (fetches (gethash room ematrix--member-fetches))
         (state (alist-get user-id fetches nil nil #'equal))
         (session (and (not state)
                       (cl-loop for (_ . session) in ematrix-sessions
                                when (memq room (ematrix-session-rooms session))
                                return session))))
    (cond ((eq state 'pending))
          ((or state (not session)) nil)
          (t
           (cl-flet ((done (name)
                       (setf (alist-get user-id (gethash room ematrix--member-fetches)
                                        nil nil #'equal)
                             'done)
                       (puthash user (or name (ematrix-user-displayname user) user-id)
                                (ematrix-room-displaynames room))
                       (when name
                         (ematrix--user-name-changed room session user))))
             (puthash room (cons (cons user-id 'pending) fetches) ematrix--member-fetches)
             (condition-case nil
                 (progn
                   (ematrix-api session (format "rooms/%s/state/m.room.member/%s"
                                                (url-hexify-string (ematrix-room-id room))
                                                (url-hexify-string user-id))
                     :version "v3" :queue ematrix--member-queue
                     :then (lambda (content)
                             (when (equal "join" (alist-get 'membership content))
                               (puthash user-id user (ematrix-room-members room)))
                             (done (alist-get 'displayname content)))
                     ;; Not a member, or not one whose events we may see.
                     :else (lambda (_) (done nil)))
                   t)
               ;; Called from display code: never signal (the proxy may
               ;; not be running, say).
               (error (done nil) nil)))))))

(defun ematrix--user-name-changed (room session user)
  "Show again ROOM's events from USER on SESSION, and replies to them.
In the buffers of ROOM and its threads; in notifications and search
buffers, events from USER are logged again."
  (declare (function ematrix-notifications-log-event-to-buffer "ematrix-notifications"))
  (cl-labels ((nodes (predicate)
                (cl-loop for node = (ewoc-nth ematrix-ewoc 0) then (ewoc-next ematrix-ewoc node)
                         while node
                         when (funcall predicate node) collect node))
              (from-user-p (event)
                (and (ematrix-event-p event) (eq user (ematrix-event-sender event))))
              (shown-p (event)
                (or (from-user-p event)
                    (when-let* ((parent-id (and (ematrix-event-p event)
                                                (map-nested-elt (ematrix-event-content event)
                                                                '(m.relates_to m.in_reply_to event_id)))))
                      (from-user-p (gethash parent-id (ematrix-session-events session)))))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'ematrix-room-mode) ematrix-ewoc)
          (if (derived-mode-p 'ematrix-notifications-mode)
              (let ((inhibit-read-only t))
                (dolist (node (nodes (lambda (node)
                                       (and (from-user-p (ewoc-data node))
                                            (eq room (get-text-property (ewoc-location node)
                                                                        'room))))))
                  (let ((event (ewoc-data node)))
                    (ewoc-delete ematrix-ewoc node)
                    (ematrix-notifications-log-event-to-buffer
                     session (ematrix-room-id room) event :buffer-name (buffer-name)))))
            (when (eq room ematrix-room)
              (dolist (node (nodes (lambda (node) (shown-p (ewoc-data node)))))
                (ewoc-invalidate ematrix-ewoc node)))))))))

(defvar ematrix--avif-conversions (make-hash-table :test #'eq :weakness 'key)
  "PNG data converted from AVIF data by `ematrix--image-data', by the AVIF data.")

(defun ematrix--image-data (data)
  "Return image DATA, a unibyte string, in a format Emacs can show.
That is, DATA itself, unless it is AVIF and Emacs decodes no AVIF:
then its first frame as PNG, converted by ffmpeg once per DATA (if
ffmpeg is installed).  Meta's CDN serves some profile pictures as
AVIF, which bridges upload as they come, as room and user avatars."
  (if (and (stringp data)
           (not (multibyte-string-p data))
           (string-match-p (rx bos (= 4 anychar) "ftypavi" (any "fs")) data)
           (not (image-type-available-p 'avif)))
      (with-memoization (gethash data ematrix--avif-conversions)
        (or (ematrix--avif-to-png data) data))
    data))

(defun ematrix--avif-to-png (data)
  "Return AVIF DATA's first frame as PNG data, or nil if ffmpeg cannot."
  (when-let* ((ffmpeg (executable-find "ffmpeg")))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert data)
      (let ((coding-system-for-read 'no-conversion)
            (coding-system-for-write 'no-conversion))
        (and (eql 0 (call-process-region (point-min) (point-max) ffmpeg t '(t nil) nil
                                         "-v" "error" "-i" "-" "-frames:v" "1"
                                         "-c:v" "png" "-f" "image2pipe" "-"))
             (> (buffer-size) 0)
             (buffer-string))))))

(defun ematrix--xml-escape-string (string)
  "Return STRING having been escaped with `xml-escape-string'.
Before Emacs 28, ignores `xml-invalid-character' errors (and any
invalid characters cause STRING to remain unescaped).  After
Emacs 28, uses the NOERROR argument to `xml-escape-string'."
  (with-suppressed-warnings ((callargs xml-escape-string))
    (condition-case _
        (xml-escape-string string 'noerror)
      (wrong-number-of-arguments
       (condition-case _
           (xml-escape-string string)
         (xml-invalid-character
          ;; We still don't want to error on this, so just return the string.
          string))))))

(defun ematrix--mark-room-direct (room session)
  "Mark ROOM on SESSION as a direct room.
This may be used to mark rooms as direct which, for whatever
reason (like a bug in your favorite client), were not marked as
such when they were created."
  (pcase-let* (((cl-struct ematrix-room timeline (id room-id)) room)
               ((cl-struct ematrix-session (user local-user)) session)
               ((cl-struct ematrix-user (id local-user-id)) local-user)
               (direct-rooms-account-data-event-content
                (alist-get 'content
                           (cl-find-if (lambda (event)
                                         (equal "m.direct" (alist-get 'type event)))
                                       (ematrix-session-account-data session))))
               (members (delete-dups (mapcar #'ematrix-event-sender timeline)))
               (other-users (cl-remove local-user-id members
                                       :key #'ematrix-user-id :test #'equal))
               ((cl-struct ematrix-user (id other-user-id)) (car other-users))
               ;; The alist keys are MXIDs as symbols.
               (other-user-id (intern other-user-id))
               (existing-direct-rooms-for-user (map-elt direct-rooms-account-data-event-content other-user-id)))
    (cl-assert (= 1 (length other-users)))
    (setf (map-elt direct-rooms-account-data-event-content other-user-id)
          (vconcat existing-direct-rooms-for-user (list room-id)))
    (ematrix-put-account-data session "m.direct" direct-rooms-account-data-event-content
      :then (lambda (_data)
              (message "Ematrix: Room <%s> marked as direct for <%s>." room-id other-user-id)))
    (message "Ematrix: Marking room as direct...")))

(cl-defun ematrix--get-joined-members (room session &key then else)
  "Get joined members in ROOM on SESSION and call THEN with response data.
Or call ELSE with error data if request fails.  Also puts members
on `ematrix-users', updating their displayname and avatar URL
slots, and puts them on ROOM's `members' table."
  (declare (indent defun))
  (pcase-let* (((cl-struct ematrix-room id members) room)
               (endpoint (format "rooms/%s/joined_members" (url-hexify-string id))))
    (ematrix-api session endpoint
      :else else
      :then (lambda (data)
              (clrhash members)
              (mapc (lambda (member)
                      (pcase-let* ((`(,id-symbol
                                      . ,(map ('avatar_url avatar-url)
                                              ('display_name display-name)))
                                    member)
                                   (member-id (symbol-name id-symbol))
                                   (user (or (gethash member-id ematrix-users)
                                             (puthash member-id (make-ematrix-user :id member-id)
                                                      ematrix-users))))
                        (setf (ematrix-user-displayname user) display-name
                              (ematrix-user-avatar-url user) avatar-url)
                        (puthash member-id user members)))
                    (alist-get 'joined data))
              (setf (alist-get 'fetched-members-p (ematrix-room-local room)) t)
              (when then
                ;; Finally, call the given callback.
                (funcall then data))))
    (message "Ematrix: Getting joined members in %s..." (ematrix--format-room room))))

(cl-defun ematrix--human-format-duration (seconds &optional abbreviate)
  "Return human-formatted string describing duration SECONDS.
If SECONDS is less than 1, returns \"0 seconds\".  If ABBREVIATE
is non-nil, return a shorter version, without spaces.  This is a
simple calculation that does not account for leap years, leap
seconds, etc."
  ;; Copied from `ts-human-format-duration' (same author).
  (if (< seconds 1)
      (if abbreviate "0s" "0 seconds")
    (cl-macrolet ((format> (place)
                    ;; When PLACE is greater than 0, return formatted string using its symbol name.
                    `(when (> ,place 0)
                       (format "%d%s%s" ,place
                               (if abbreviate "" " ")
                               (if abbreviate
                                   ,(substring (symbol-name place) 0 1)
                                 ,(symbol-name place)))))
                  (join-places (&rest places)
                    ;; Return string joining the names and values of PLACES.
                    `(string-join (delq nil
                                        (list ,@(cl-loop for place in places
                                                         collect `(format> ,place))))
                                  (if abbreviate "" ", "))))
      (pcase-let ((`(,years ,days ,hours ,minutes ,seconds) (ematrix--human-duration seconds)))
        (join-places years days hours minutes seconds)))))

(defun ematrix--human-duration (seconds)
  "Return list describing duration SECONDS.
List includes years, days, hours, minutes, and seconds.  This is
a simple calculation that does not account for leap years, leap
seconds, etc."
  ;; Copied from `ts-human-format-duration' (same author).
  (cl-macrolet ((dividef (place divisor)
                  ;; Divide PLACE by DIVISOR, set PLACE to the remainder, and return the quotient.
                  `(prog1 (/ ,place ,divisor)
                     (setf ,place (% ,place ,divisor)))))
    (let* ((seconds (floor seconds))
           (years (dividef seconds 31536000))
           (days (dividef seconds 86400))
           (hours (dividef seconds 3600))
           (minutes (dividef seconds 60)))
      (list years days hours minutes seconds))))

(defun ematrix--read-multiple-choice (prompt choices &optional help)
  "Wrapper for `read-multiple-choice'."
  ;; Bypasses the hard-coded multi-column formatting in the help buffer
  ;; (which often doesn't wrap nicely) in favour of one option per line.
  (let ((help-format (if help
                         (concat (replace-regexp-in-string "%" "%%" help)
                                 "\n\n%s")
                       "%s"))
        (help-choices (mapconcat (lambda (c)
                                   (format "%c: %s\n" (car c) (caddr c)))
                                 choices)))
    (read-multiple-choice prompt choices (format help-format help-choices))))

;;;;; Media cache

(defcustom ematrix-media-cache-directory
  (expand-file-name "ematrix/media" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Directory media are kept in once fetched, or nil to keep none.
They are kept as they are shown: decrypted, for encrypted rooms'
\(the directory, and the files, only the user can read)."
  :type '(choice (const :tag "Keep none" nil) directory)
  :group 'ematrix)

(defcustom ematrix-media-cache-max-size (* 500 1024 1024)
  "Most bytes of media kept; the least recently used go first."
  :type 'natnum
  :group 'ematrix)

(defvar ematrix--media-cache-pruned nil
  "When the media cache was last pruned.")

(defun ematrix--media-cache-file (mxc)
  "Return the file MXC is kept in, or nil if media are not kept."
  (when ematrix-media-cache-directory
    (expand-file-name (secure-hash 'sha256 mxc) ematrix-media-cache-directory)))

(defun ematrix--media-cache-read (mxc)
  "Return the kept data of MXC (a unibyte string), or nil."
  (when-let* ((file (ematrix--media-cache-file mxc))
              ((file-readable-p file)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'no-conversion))
        (insert-file-contents-literally file))
      ;; Recently used, for pruning.
      (ignore-errors (set-file-times file))
      (buffer-string))))

(defun ematrix--media-cache-write (mxc data)
  "Keep DATA, the content of MXC."
  (when-let* ((file (ematrix--media-cache-file mxc))
              ((stringp data)))
    (with-demoted-errors "Ematrix: Could not keep media: %S"
      (unless (file-directory-p ematrix-media-cache-directory)
        (with-file-modes #o700
          (make-directory ematrix-media-cache-directory t)))
      (with-file-modes #o600
        (let ((coding-system-for-write 'no-conversion))
          (write-region data nil file nil 'silent)))
      (ematrix--media-cache-maybe-prune))))

(defun ematrix--media-cache-maybe-prune ()
  "Delete the least recently used media while there are too many (once a minute)."
  (unless (and ematrix--media-cache-pruned
               (< (float-time (time-since ematrix--media-cache-pruned)) 60))
    (setf ematrix--media-cache-pruned (current-time))
    (let* ((files (cl-sort (cl-loop for file in (directory-files ematrix-media-cache-directory t
                                                                 (rx bos (not (any "."))))
                                    for attributes = (file-attributes file)
                                    collect (list file (file-attribute-size attributes)
                                                  (file-attribute-modification-time attributes)))
                           #'time-less-p :key #'caddr))
           (total (apply #'+ (mapcar #'cadr files))))
      (while (and files (> total ematrix-media-cache-max-size))
        (pcase-let ((`(,file ,size ,_) (pop files)))
          (ignore-errors (delete-file file))
          (cl-decf total size))))))

;;;###autoload
(defun ematrix-media-cache-dired ()
  "Show the media kept (`ematrix-media-cache-directory') in Dired."
  (interactive)
  (unless (and ematrix-media-cache-directory (file-directory-p ematrix-media-cache-directory))
    (user-error "No media kept"))
  (dired ematrix-media-cache-directory "-lt"))

;;;;; Media requests

(cl-defun ematrix--media-request
    (mxc session &key queue (then #'ignore) (else #'ematrix-api-error)
         (as 'binary) (authenticatedp t))
  "Request media from MXC URL on SESSION.
If AUTHENTICATEDP, send authenticated request.  Arguments THEN,
ELSE, and AS are passed to `ematrix-api' for authenticated media
requests, or to `plz' for unauthenticated ones, each which see.
If QUEUE, send request on it.  Media fetched as `binary' (the
default) are kept (see `ematrix-media-cache-directory'), and taken
from there next time."
  (declare (indent defun))
  (if-let* (((eq as 'binary))
            (data (ematrix--media-cache-read mxc)))
      ;; As if it had been fetched: later.
      (run-at-time 0 nil then data)
    (when (eq as 'binary)
      (let ((fetched then))
        (setf then (lambda (data)
                     (ematrix--media-cache-write mxc data)
                     (funcall fetched data)))))
    (ematrix--media-request-1 mxc session queue then else as authenticatedp)))

(defun ematrix--media-request-1 (mxc session queue then else as authenticatedp)
  "Request media from MXC URL on SESSION; see `ematrix--media-request'.
QUEUE, THEN, ELSE, AS and AUTHENTICATEDP are as there."
  (if authenticatedp
      (ematrix-api session (ematrix--mxc-to-endpoint mxc) :version "v1"
        :json-read-fn as :then then :else else :queue queue)
    ;; Send unauthenticated request.
    (if queue
        (plz-run
         (plz-queue queue
           'get (ematrix--mxc-to-url mxc session) :as as
           :then then :else else :noquery t))
      (plz 'get (ematrix--mxc-to-url mxc session) :as as
        :then then :else else :noquery t))))

;;; Footer

(provide 'ematrix-lib)

;;; ematrix-lib.el ends here
