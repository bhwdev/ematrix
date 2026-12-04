;;; ematrix.el --- Matrix client                       -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2023  Free Software Foundation, Inc.
;; Copyright (C) 2026  Ben H. W.

;; Author: Adam Porter <adam@alphapapa.net>
;; Maintainer: Ben H. W. <foss@bhw.name>
;; URL: https://github.com/bhwdev/ematrix
;; Version: 0.2.2
;; Package-Requires: ((emacs "29.1") (map "2.1") (persist "0.5") (plz "0.6") (taxy "0.10") (taxy-magit-section "0.13") (svg-lib "0.2.5") (transient "0.3.7"))
;; Keywords: comm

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

;; Ematrix is a Matrix client for Emacs.  It is a hard fork of
;; Ement.el by Adam Porter <https://github.com/alphapapa/ement.el>,
;; from its commit 790aee7 (v0.18-pre), with end-to-end encryption
;; through a bundled proxy, and sliding sync.

;; This file implements the core client library.  Functions that may be called in multiple
;; files belong in `ematrix-lib'.

;;; Code:

;;;; Debugging

;; NOTE: Uncomment this form and `emacs-lisp-byte-compile-and-load' the file to enable
;; `ematrix-debug' messages.  This is commented out by default because, even though the
;; messages are only displayed when `warning-minimum-log-level' is `:debug' at runtime, if
;; that is so at expansion time, the expanded macro calls format the message and check the
;; log level at runtime, which is not zero-cost.

;; (eval-and-compile
;;   (require 'warnings)
;;   (setq-local warning-minimum-log-level nil)
;;   (setq-local warning-minimum-log-level :debug))

;;;; Requirements

;; Built in.
(require 'cl-lib)
(require 'dns)
(require 'files)
(require 'map)

;; This package.
(require 'ematrix-lib)
(require 'ematrix-e2ee)
(require 'ematrix-sss)
(require 'ematrix-account)
(require 'ematrix-thread)
(require 'ematrix-room-overview)
(require 'ematrix-mode-line)
(require 'ematrix-files)
(require 'ematrix-image)
(require 'ematrix-recovery)
(require 'ematrix-link)
(require 'ematrix-verify)
(require 'ematrix-room)
(require 'ematrix-notifications)
(require 'ematrix-notify)
(require 'ematrix-search)
(require 'ematrix-schedule)

;; Named by the hooks' defaults: defined even when ematrix is loaded from
;; a source tree without generated autoloads.
(autoload 'ematrix-room-list-auto-update "ematrix-room-list")
(autoload 'ematrix-room-list--after-initial-sync "ematrix-room-list")
(autoload 'ematrix-tabulated-room-list-auto-update "ematrix-tabulated-room-list")

;;;; Variables

(defvar ematrix-sessions nil
  "Alist of active `ematrix-session' sessions, keyed by MXID.")

(defvar ematrix-syncs nil
  "Alist of outstanding sync processes for each session.")

(defvar ematrix--sync-retry-delays (make-hash-table :test #'eq :weakness 'key)
  "Seconds to wait before retrying a session's failed sync, by session.")

(defconst ematrix--sync-retry-max-delay 60
  "Most seconds to wait before retrying a failed sync.")

(defvar ematrix--sync-health (make-hash-table :test #'eq :weakness 'key)
  "How sessions' syncs have gone, by session.
A plist: :ok, the time of the last successful sync; :failed, of the
last failure, and its :reason; :failures, how many since the last
success.")

(defvar ematrix--saved-sessions nil
  "Alist of sessions that can be reconnected, keyed by MXID.
Holds sessions read from `ematrix-sessions-file' and sessions that
were disconnected (emptied with `ematrix--emptied'), none of which
are in `ematrix-sessions', which only holds connected sessions.")

(defvar ematrix--saved-sessions-loaded-p nil
  "Non-nil when `ematrix-sessions-file' has been read into `ematrix--saved-sessions'.")

(defvar ematrix-users (make-hash-table :test #'equal)
  ;; NOTE: When changing the ematrix-user struct, it's necessary to
  ;; reset this table to clear old-type structs.
  "Hash table storing user structs keyed on user ID.")

(defvar ematrix-progress-reporter nil
  "Used to report progress while processing sync events.")

(defvar ematrix-progress-value nil
  "Used to report progress while processing sync events.")

(defvar ematrix-sync-callback-hook
  '(ematrix--update-room-buffers ematrix--auto-sync ematrix-tabulated-room-list-auto-update
    ematrix-room-list-auto-update)
  "Hook run after `ematrix--sync-callback'.
Hooks are called with one argument, the session that was
synced.")

(defvar ematrix-event-hook
  '(ematrix-notify ematrix--process-event ematrix--put-event)
  "Hook called for events.
Each function is called with three arguments: the event, the
room, and the session.  This hook isn't intended to be modified
by users; ones who do so should know what they're doing.")

(defvar ematrix-default-sync-filter
  '((room (state (lazy_load_members . t))
     (timeline (lazy_load_members . t))))
  "Default filter for sync requests.")

(defvar ematrix-images-queue (make-plz-queue :limit 5)
  "`plz' HTTP request queue for image requests.")

(defvar ematrix-read-receipt-idle-timer nil
  "Idle timer used to update read receipts.")

(defvar ematrix-connect-user-id-history nil
  "History list of user IDs entered into `ematrix-connect'.")

;; From other files.
(defvar ematrix-room-avatar-max-width)
(defvar ematrix-room-avatar-max-height)

;;;; Customization

(defgroup ematrix-faces nil
  "Faces for Ematrix."
  :group 'ematrix)

(defgroup ematrix nil
  "Options for Ematrix, the Matrix client."
  :group 'comm)

(defcustom ematrix-save-sessions nil
  "Save session to disk.
Writes the session file when Emacs is killed."
  :type 'boolean
  :set (lambda (option value)
         (set-default option value)
         (if value
             (add-hook 'kill-emacs-hook #'ematrix--kill-emacs-hook)
           (remove-hook 'kill-emacs-hook #'ematrix--kill-emacs-hook))))

(defcustom ematrix-sessions-file "~/.cache/ematrix.el"
  ;; FIXME: Expand correct XDG cache directory (new in Emacs 27).
  "Save username and access token to this file."
  :type 'file)

(defcustom ematrix-auto-sync t
  "Automatically sync again after syncing."
  :type 'boolean)

(defcustom ematrix-after-initial-sync-hook
  '(ematrix-room-list--after-initial-sync ematrix-view-initial-rooms ematrix--link-children ematrix--run-idle-timer)
  "Hook run after initial sync.
Run with one argument, the session synced."
  :type 'hook)

(defcustom ematrix-initial-sync-timeout 40
  "Timeout in seconds for initial sync requests.
For accounts in many rooms, the Matrix server may take some time
to prepare the initial sync response, and increasing this timeout
might be necessary."
  :type 'integer)

(defcustom ematrix-auto-view-rooms nil
  "Rooms to view after initial sync.
Alist mapping user IDs to a list of room aliases/IDs to open buffers for."
  :type '(alist :key-type (string :tag "Local user ID")
          :value-type (repeat (string :tag "Room alias/ID"))))

(defcustom ematrix-disconnect-hook '(ematrix-kill-buffers ematrix--stop-idle-timer)
  ;; FIXME: Put private functions in a private hook.
  "Functions called when disconnecting.
That is, when calling command `ematrix-disconnect'.  Functions are
called with no arguments."
  :type 'hook)

(defcustom ematrix-view-room-display-buffer-action '(display-buffer-same-window)
  "Display buffer action to use when opening room buffers.
See function `display-buffer' and info node `(elisp) Buffer
Display Action Functions'."
  :type display-buffer--action-custom-type)

(defcustom ematrix-auto-view-room-display-buffer-action '(display-buffer-no-window)
  "Display buffer action to use when automatically opening room buffers.
That is, rooms listed in `ematrix-auto-view-rooms', which see.  See
function `display-buffer' and info node `(elisp) Buffer Display
Action Functions'."
  :type display-buffer--action-custom-type)

(defcustom ematrix-interrupted-sync-hook '(ematrix-interrupted-sync-warning)
  "Functions to call when syncing of a session is interrupted.
Only called when `ematrix-auto-sync' is non-nil.  Functions are
called with one argument, the session whose sync was interrupted.

This hook allows the user to customize how sync interruptions are
handled (e.g. how to be notified)."
  :type 'hook
  :options '(ematrix-interrupted-sync-message ematrix-interrupted-sync-warning))

(defcustom ematrix-sso-server-port 4567
  "TCP port used for local HTTP server for SSO logins.
It shouldn't usually be necessary to change this."
  :type 'integer)

;;;; Commands

;;;###autoload
(cl-defun ematrix-connect (&key user-id password uri-prefix session)
  "Connect to Matrix with USER-ID and PASSWORD, or using SESSION.
Interactively, with prefix, ignore a saved session and log in
again; otherwise, use a saved session if `ematrix-save-sessions' is
enabled and a saved session is available, or prompt to log in if
not enabled or available.

If USER-ID or PASSWORD are not specified, the user will be
prompted for them.

If URI-PREFIX is specified, it should be the prefix of the
server's API URI, including protocol, hostname, and optionally
the port, e.g.

  \"https://matrix-client.matrix.org\"
  \"http://localhost:8080\""
  (interactive (if current-prefix-arg
                   ;; Force new session.
                   (list :user-id (read-string "User ID: " nil 'ematrix-connect-user-id-history))
                 ;; Use a saved session that is not connected.
                 (let ((sessions (ematrix--reconnectable-sessions)))
                   (cl-case (length sessions)
                     (0 (list :user-id (read-string "User ID: " nil 'ematrix-connect-user-id-history)))
                     (1 (list :session (cdar sessions)))
                     (otherwise (list :session (ematrix-complete-session
                                                :prompt "Connect as user ID: "
                                                :sessions sessions)))))))
  (let (sso-server-process)
    (cl-labels ((new-session ()
                  (unless (string-match (rx bos "@" (group (1+ (not (any ":")))) ; Username
                                            ":" (group (optional (1+ (not (any blank)))))) ; Server name
                                        user-id)
                    (user-error "Invalid user ID format: use @USERNAME:SERVER"))
                  (let* ((username (match-string 1 user-id))
                         (server-name (match-string 2 user-id))
                         (uri-prefix (ematrix--https-uri
                                      (or uri-prefix (ematrix--hostname-uri server-name))))
                         (user (make-ematrix-user :id user-id :username username))
                         (server (make-ematrix-server :name server-name :uri-prefix uri-prefix))
                         (transaction-id (ematrix--initial-transaction-id))
                         (initial-device-display-name (format "ematrix: %s@%s"
                                                              ;; Just to be extra careful:
                                                              (or user-login-name "[unknown user-login-name]")
                                                              (or (system-name) "[unknown system-name]")))
                         (device-id (secure-hash 'sha256 initial-device-display-name)))
                    (make-ematrix-session :user user :server server :transaction-id transaction-id
                                          :device-id device-id :initial-device-display-name initial-device-display-name
                                          :events (make-hash-table :test #'equal))))
                (password-login ()
                  (pcase-let* (((cl-struct ematrix-session user device-id initial-device-display-name) session)
                               ((cl-struct ematrix-user id) user)
                               (data (ematrix-alist "type" "m.login.password"
                                                    "identifier"
                                                    (ematrix-alist "type" "m.id.user"
                                                                   "user" id)
                                                    "password" (or password
                                                                   (read-passwd (format "Password for %s: " id)))
                                                    "device_id" device-id
                                                    "initial_device_display_name" initial-device-display-name)))
                    ;; TODO: Clear password in callback (if we decide to hold on to it for retrying login timeouts).
                    (ematrix-api session "login" :method 'post :data (json-encode data)
                      :then (apply-partially #'ematrix--login-callback session))
                    (ematrix-message "Logging in with password...")))
                (sso-filter (process string)
                  ;; NOTE: This is technically wrong, because it's not guaranteed that the
                  ;; string will be a complete request--it could just be a chunk.  But in
                  ;; practice, if this works, it's much simpler than setting up process log
                  ;; functions and per-client buffers for this throwaway, pretend HTTP server.
                  (when (string-match (rx "GET /?loginToken=" (group (0+ nonl)) " " (0+ nonl)) string)
                    (unwind-protect
                        (pcase-let* ((token (match-string 1 string))
                                     ((cl-struct ematrix-session user device-id initial-device-display-name)
                                      session)
                                     ((cl-struct ematrix-user id) user)
                                     (data (ematrix-alist
                                            "type" "m.login.token"
                                            "identifier" (ematrix-alist "type" "m.id.user"
                                                                        "user" id)
                                            "token" token
                                            "device_id" device-id
                                            "initial_device_display_name" initial-device-display-name)))
                          (ematrix-api session "login" :method 'post
                            :data (json-encode data)
                            :then (apply-partially #'ematrix--login-callback session))
                          (process-send-string process "HTTP/1.0 202 Accepted
Content-Type: text/plain; charset=utf-8

Ematrix: SSO login accepted; session token received.  Connecting to Matrix server.  (You may close this page.)")
                          (process-send-eof process))
                      (delete-process sso-server-process)
                      (delete-process process))))
                (sso-login ()
                  (setf sso-server-process
                        (make-network-process
                         :name "ematrix-sso" :family 'ipv4 :host 'local :service ematrix-sso-server-port
                         :filter #'sso-filter :server t :noquery t))
                  ;; Kill server after 2 minutes in case of problems.
                  (run-at-time 120 nil (lambda ()
                                         (when (process-live-p sso-server-process)
                                           (delete-process sso-server-process))))
                  (let ((url (concat (ematrix-server-uri-prefix (ematrix-session-server session))
                                     "/_matrix/client/r0/login/sso/redirect?redirectUrl=http://localhost:"
                                     (number-to-string ematrix-sso-server-port))))
                    (funcall browse-url-secondary-browser-function url)
                    (message "Browsing to single sign-on page <%s>..." url)))
                (flows-callback (data)
                  (let ((flows (cl-loop for flow across (map-elt data 'flows)
                                        for type = (map-elt flow 'type)
                                        when (member type '("m.login.password" "m.login.sso"))
                                        collect type)))
                    (pcase (length flows)
                      (0 (error "Ematrix: No supported login flows:  Server:%S  Supported flows:%S"
                                (ematrix-server-uri-prefix (ematrix-session-server session))
                                (map-elt data 'flows)))
                      (1 (pcase (car flows)
                           ("m.login.password" (password-login))
                           ("m.login.sso" (sso-login))
                           (_ (error "Ematrix: Unsupported login flow: %s  Server:%S  Supported flows:%S"
                                     (car flows) (ematrix-server-uri-prefix (ematrix-session-server session))
                                     (map-elt data 'flows)))))
                      (_ (pcase (completing-read "Select authentication method: "
                                                 (cl-loop for flow in flows
                                                          collect (string-trim-left flow (rx "m.login."))))
                           ("password" (password-login))
                           ("sso" (sso-login))
                           (else (error "Ematrix: Unsupported login flow:%S  Server:%S  Supported flows:%S"
                                        else (ematrix-server-uri-prefix (ematrix-session-server session))
                                        (map-elt data 'flows)))))))))
      (if session
          ;; Start syncing given session.
          (let ((user-id (ematrix-user-id (ematrix-session-user session))))
            (unless (hash-table-p (ematrix-session-events session))
              ;; Emptied (disconnected) sessions have no events table.
              (setf (ematrix-session-events session) (make-hash-table :test #'equal)))
            (ematrix-e2ee-prepare-session session)
            (setf (alist-get user-id ematrix--saved-sessions nil 'remove #'equal) nil)
            ;; HACK: If session is already in ematrix-sessions, this replaces it.  I think that's okay...
            (setf (alist-get user-id ematrix-sessions nil nil #'equal) session)
            (ematrix--sync session :timeout ematrix-initial-sync-timeout))
        ;; Start password login flow.  Prompt for user ID and password
        ;; if not given (i.e. if not called interactively.)
        (unless user-id
          (setf user-id (read-string "User ID: " nil 'ematrix-connect-user-id-history)))
        (setf session (new-session))
        (ematrix-e2ee-prepare-session session)
        (when (ematrix-api session "login" :then #'flows-callback)
          (message "Ematrix: Checking server's login flows..."))))))

(defun ematrix-disconnect (sessions)
  "Disconnect from SESSIONS.
Interactively, with prefix, disconnect from all sessions.  If
`ematrix-auto-sync' is enabled, stop syncing, and clear the session
data.  When enabled, write the session to disk.  Any existing
room buffers are left alive and can be read, but other commands
in them won't work."
  (interactive (list (if current-prefix-arg
                         (mapcar #'cdr ematrix-sessions)
                       (list (ematrix-complete-session)))))
  (dolist (session sessions)
    (let ((user-id (ematrix-user-id (ematrix-session-user session))))
      (when-let* ((process (map-elt ematrix-syncs session)))
        ;; Disable the sync process's ELSE handler, preventing error messages, but still
        ;; allowing `plz--respond' to clean up the buffer, etc.
        (setf (process-get process :plz-else) #'ignore)
        (delete-process process))
      ;; NOTE: I'd like to use `map-elt' here, but not until
      ;; <https://debbugs.gnu.org/cgi/bugreport.cgi?bug=47368> is fixed, I guess.
      ;; Removed, not set to nil: an entry would keep the whole session,
      ;; rooms and events, from being garbage-collected.
      (setf (alist-get session ematrix-syncs nil 'remove #'eq) nil
            (alist-get user-id ematrix-sessions nil 'remove #'equal) nil
            ;; Keep only what is needed to reconnect, so the rest can be
            ;; garbage-collected, and so it is still saved below.
            (alist-get user-id ematrix--saved-sessions nil nil #'equal)
            (ematrix--emptied session))))
  (when ematrix-save-sessions
    (ematrix--write-sessions (ematrix--sessions-to-save)))
  (unless ematrix-sessions
    ;; HACK: If no sessions remain, clear the users table.  It might be best
    ;; to store a per-session users table, but this is probably good enough.
    (clrhash ematrix-users))
  (run-hooks 'ematrix-disconnect-hook)
  (ematrix-e2ee--on-disconnect)
  (message "Ematrix: Disconnected <%s>."
           (string-join (cl-loop for session in sessions
                                 collect (ematrix-user-id (ematrix-session-user session)))
                        ", ")))

(defun ematrix-reconnect (sessions)
  "Disconnect SESSIONS and connect them again, from scratch.
All Ematrix holds of them, rooms, events and (as
`ematrix-disconnect-hook' has it by default) buffers, is let go of,
and the sync brings it again.  That is the only way to free the
events a session has accumulated, which are never pruned.  With
sliding sync, reconnecting is quick.  Interactively, with prefix,
reconnect all sessions."
  (interactive (list (if current-prefix-arg
                         (mapcar #'cdr ematrix-sessions)
                       (list (ematrix-complete-session)))))
  (let ((user-ids (mapcar (lambda (session) (ematrix-user-id (ematrix-session-user session)))
                          sessions)))
    (ematrix-disconnect sessions)
    ;; Each with the emptied copy `ematrix-disconnect' keeps: the session
    ;; itself would keep all it holds.
    (dolist (user-id user-ids)
      (when-let* ((session (alist-get user-id ematrix--saved-sessions nil nil #'equal)))
        (ematrix-connect :session session)))))

(defun ematrix-kill-buffers ()
  "Kill all Ematrix buffers.
Useful in, e.g. `ematrix-disconnect-hook', which see."
  (interactive)
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "ematrix-" (symbol-name (buffer-local-value 'major-mode buffer)))
      (kill-buffer buffer))))

(defun ematrix--login-callback (session data)
  "Record DATA from logging in to SESSION and do initial sync."
  (pcase-let* (((cl-struct ematrix-session (user (cl-struct ematrix-user (id user-id)))) session)
               ((map ('access_token token) ('device_id device-id)) data))
    (setf (ematrix-session-token session) token
          (ematrix-session-device-id session) device-id
          (alist-get user-id ematrix-sessions nil nil #'equal) session)
    (ematrix--sync session :timeout ematrix-initial-sync-timeout)))

;;;; Functions

(defun ematrix-interrupted-sync-warning (session)
  "Display a warning that syncing of SESSION was interrupted."
  (display-warning
   'ematrix
   (format
    (substitute-command-keys
     "\\<ematrix-room-mode-map>Syncing of session <%s> was interrupted.  Use command `ematrix-room-sync' in a room buffer to retry.")
    (ematrix-user-id (ematrix-session-user session)))
   :error))

(defun ematrix-interrupted-sync-message (session)
  "Display a message that syncing of SESSION was interrupted."
  (message
   (substitute-command-keys
    "\\<ematrix-room-mode-map>Syncing of session <%s> was interrupted.  Use command `ematrix-room-sync' in a room buffer to retry.")
   (ematrix-user-id (ematrix-session-user session))))

(defun ematrix--run-idle-timer (&rest _ignore)
  "Run idle timer that updates read receipts.
To be called from `ematrix-after-initial-sync-hook'.  Timer is
stored in `ematrix-read-receipt-idle-timer'."
  (unless (timerp ematrix-read-receipt-idle-timer)
    (setf ematrix-read-receipt-idle-timer (run-with-idle-timer 3 t #'ematrix-room-read-receipt-idle-timer))))

(defun ematrix--stop-idle-timer (&rest _ignore)
  "Stop idle timer stored in `ematrix-read-receipt-idle-timer'.
To be called from `ematrix-disconnect-hook'."
  (unless ematrix-sessions
    (when (timerp ematrix-read-receipt-idle-timer)
      (cancel-timer ematrix-read-receipt-idle-timer)
      (setf ematrix-read-receipt-idle-timer nil))))

(defun ematrix-view-initial-rooms (session)
  "View rooms for SESSION configured in `ematrix-auto-view-rooms'."
  (when-let* ((rooms (alist-get (ematrix-user-id (ematrix-session-user session))
			        ematrix-auto-view-rooms nil nil #'equal)))
    (dolist (alias/id rooms)
      (when-let* ((room (cl-find-if (lambda (room)
				      (or (equal alias/id (ematrix-room-canonical-alias room))
					  (equal alias/id (ematrix-room-id room))))
				    (ematrix-session-rooms session))))
        (let ((ematrix-view-room-display-buffer-action ematrix-auto-view-room-display-buffer-action))
          (ematrix-view-room room session))))))

(defun ematrix--initial-transaction-id ()
  "Return an initial transaction ID for a new session."
  ;; We generate a somewhat-random initial transaction ID to avoid potential conflicts in
  ;; case, e.g. using Pantalaimon causes a transaction ID conflict.  See
  ;; <https://github.com/alphapapa/ement.el/issues/36>.
  (cl-parse-integer
   (secure-hash 'sha256 (prin1-to-string (list (current-time) (system-name))))
   :end 8 :radix 16))

(defsubst ematrix--sync-messages-p (session)
  "Return non-nil if sync-related messages should be shown for SESSION."
  ;; For now, this seems like the best way.
  (or (not (ematrix-session-has-synced-p session))
      (not ematrix-auto-sync)))

(defun ematrix--https-uri (uri)
  "Return URI with \"https://\" prepended if it has no scheme.
Server discovery may settle for a bare hostname."
  (if (string-match-p (rx bos "http" (? "s") "://") uri)
      uri
    (concat "https://" uri)))

(defun ematrix--hostname-uri (hostname)
  "Return the \".well-known\" URI for server HOSTNAME.
If no URI is found, prompt the user for the hostname."
  ;; FIXME: When fail-prompting, a URI should be returned, not just a hostname.
  ;; SPEC: <https://matrix.org/docs/spec/client_server/r0.6.1#id178> ("4.1   Well-known URI")
  (cl-labels ((fail-prompt ()
                (let ((input (read-string "Auto-discovery of server's well-known URI failed.  Input server hostname, or leave blank to use server name: ")))
                  (pcase input
                    ("" hostname)
                    (_ input))))
              (parse (string)
                (if-let* ((object (ignore-errors (json-read-from-string string)))
                          (url (map-nested-elt object '(m.homeserver base_url)))
                          ((string-match-p
                            (rx bos "http" (optional "s") "://" (1+ nonl))
                            url)))
                    url
                  ;; Parsing error: FAIL_PROMPT.
                  (fail-prompt))))
    (condition-case err
        (let ((response (plz 'get (concat "https://" hostname "/.well-known/matrix/client")
                          :as 'response :then 'sync)))
          (if (plz-response-p response)
              (pcase (plz-response-status response)
                (200 (parse (plz-response-body response)))
                (404 (fail-prompt))
                (_ (warn "Ematrix: `plz' request for .well-known URI returned unexpected code: %s"
                         (plz-response-status response))
                   (fail-prompt)))
            (warn "Ematrix: `plz' request for .well-known URI did not return a `plz' response")
            (fail-prompt)))
      (error (warn "Ematrix: `plz' request for .well-known URI signaled an error: %S" err)
             (fail-prompt)))))

(cl-defun ematrix--sync (session &key force quiet
                                 (timeout 40) ;; Give the server an extra 10 seconds.
                                 (filter ematrix-default-sync-filter))
  "Send sync request for SESSION.
If SESSION has a `next-batch' token, it's used.  If FORCE, first
delete any outstanding sync processes.  If QUIET, don't show a
message about syncing this time.  Cancel request after TIMEOUT
seconds.

FILTER may be an alist representing a raw event filter (i.e. not
a filter ID).  When unspecified, the value of
`ematrix-default-sync-filter' is used.  The filter is encoded with
`json-encode'.  To use no filter, specify FILTER as nil."
  ;; SPEC: <https://matrix.org/docs/spec/client_server/r0.6.1#id257>.
  ;; TODO: Filtering: <https://matrix.org/docs/spec/client_server/r0.6.1#filtering>.
  ;; TODO: Use a filter ID for default filter.
  ;; TODO: Optionally, automatically sync again when HTTP request fails.
  ;; TODO: Ensure that the process in (map-elt ematrix-syncs session) is live.
  (when-let* ((process (map-elt ematrix-syncs session)))
    (if force
        (progn
          ;; Its callbacks may run after the new sync has started (plz calls
          ;; them from a timer): its ELSE would take the new sync out of
          ;; `ematrix-syncs' and count the killing as a failure.
          (setf (process-get process :plz-then) #'ignore
                (process-get process :plz-else) #'ignore)
          (condition-case err
              (delete-process process)
            ;; Ensure the only error is the expected one from deleting the process.
            (ematrix-api-error (cl-assert (equal "curl process killed" (plz-error-message (cl-third err))))
                               (message "Ematrix: Forcing new sync"))))
      (user-error "Ematrix: Already syncing this session")))
  (pcase (ematrix-session-sync-protocol session)
    ('nil
     ;; Not known yet how this session syncs: find out first.
     (ematrix-sss-choose-protocol
      session (lambda ()
                (ematrix--sync session :quiet quiet :timeout timeout :filter filter))))
    ((pred ematrix-sss-p)
     (ematrix-sss-sync session :quiet quiet))
    (_ (ematrix--sync-v3 session :quiet quiet :timeout timeout :filter filter))))

(cl-defun ematrix--sync-v3 (session &key quiet
                                    (timeout 40) ;; Give the server an extra 10 seconds.
                                    (filter ematrix-default-sync-filter))
  "Send /v3/sync request for SESSION.
See `ematrix--sync' for QUIET, TIMEOUT and FILTER."
  (pcase-let* (((cl-struct ematrix-session next-batch) session)
               (params (remove
                        nil (list (list "full_state" (if next-batch "false" "true"))
                                  (when filter
                                    ;; TODO: Document filter arg.
                                    (list "filter" (json-encode filter)))
                                  (when next-batch
                                    (list "since" next-batch))
                                  (when next-batch
                                    (list "timeout" "30000")))))
               (sync-start-time (time-to-seconds))
               ;; FIXME: Auto-sync again in error handler.
               (process (ematrix-api session "sync" :params params
                          :timeout timeout
                          :then (apply-partially #'ematrix--sync-callback session)
                          :else (lambda (plz-error)
                                  (setf (map-elt ematrix-syncs session) nil)
                                  ;; TODO: plz probably needs nicer error handling.
                                  ;; Ideally we would use `condition-case', but since the
                                  ;; error is signaled in `plz--sentinel'...
                                  (pcase-let (((cl-struct plz-error curl-error response) plz-error)
                                              (reason))
                                    (cond ((when response
                                             (pcase (plz-response-status response)
                                               ((or 429 502 503 504) (setf reason "failed")))))
                                          ((pcase curl-error
                                             (`(28 . ,_) (setf reason "timed out"))
                                             ;; Couldn't connect, empty reply, connection
                                             ;; reset: e.g. the E2EE proxy is restarting.
                                             (`(,(or 7 52 56) . ,_)
                                              (setf reason "could not reach the E2EE proxy")))))
                                    (if reason
                                        (if (not ematrix-auto-sync)
                                            (run-hook-with-args 'ematrix-interrupted-sync-hook session)
                                          (ematrix--retry-sync session timeout reason))
                                      ;; Unrecognized errors:
                                      (ematrix--sync-failed
                                       session (format "%s" (or (and response (plz-response-status response))
                                                                curl-error)))
                                      (pcase curl-error
                                        (`(,code . ,message)
                                         (signal 'ematrix-api-error (list (format "Ematrix: Network error: %s: %s" code message)
                                                                          plz-error)))
                                        (_ (signal 'ematrix-api-error (list "Ematrix: Unrecognized network error" plz-error)))))))
                          :json-read-fn (lambda ()
                                          "Print a message, then call `ematrix--json-parse-buffer'."
                                          (when (ematrix--sync-messages-p session)
                                            (message "Ematrix: Response arrived after %.2f seconds.  Reading %s JSON response..."
                                                     (- (time-to-seconds) sync-start-time)
                                                     (file-size-human-readable (buffer-size))))
                                          (let ((start-time (time-to-seconds)))
                                            (prog1 (ematrix--json-parse-buffer)
                                              (when (ematrix--sync-messages-p session)
                                                (message "Ematrix: Reading JSON took %.2f seconds"
                                                         (- (time-to-seconds) start-time)))))))))
    (when process
      (setf (map-elt ematrix-syncs session) process)
      (when (and (not quiet) (ematrix--sync-messages-p session))
        (ematrix-message "Sync request sent.  Waiting for response...")))))

(defun ematrix--sync-succeeded (session)
  "Note that SESSION's sync succeeded."
  (remhash session ematrix--sync-retry-delays)
  (let ((health (gethash session ematrix--sync-health)))
    (setf (plist-get health :ok) (current-time)
          (plist-get health :failures) 0)
    (puthash session health ematrix--sync-health)))

(defvar ematrix-sync-failed-hook nil
  "Functions called with a session whose sync has failed.")

(defun ematrix--sync-failed (session reason)
  "Note that SESSION's sync failed for REASON, a string."
  (let ((health (gethash session ematrix--sync-health)))
    (setf (plist-get health :failed) (current-time)
          (plist-get health :reason) reason
          (plist-get health :failures) (1+ (or (plist-get health :failures) 0)))
    (puthash session health ematrix--sync-health))
  (run-hook-with-args 'ematrix-sync-failed-hook session))

(defun ematrix--retry-sync (session timeout reason)
  "Sync SESSION again, after its sync failed for REASON, with TIMEOUT.
The first retry is immediate; later ones wait twice as long each
time, up to `ematrix--sync-retry-max-delay' seconds, until a sync
succeeds."
  (ematrix--sync-failed session reason)
  (let ((delay (gethash session ematrix--sync-retry-delays 0)))
    (puthash session (min ematrix--sync-retry-max-delay (max 1 (* 2 delay)))
             ematrix--sync-retry-delays)
    (message "Ematrix: Sync %s (%s).  Syncing again%s..."
             reason (ematrix-user-id (ematrix-session-user session))
             (if (zerop delay) "" (format " in %s seconds" delay)))
    (if (zerop delay)
        ;; Set QUIET to allow the just-printed message to remain visible.
        (ematrix--sync session :timeout timeout :quiet t)
      (run-at-time delay nil
                   (lambda ()
                     ;; Unless disconnected or syncing again meanwhile.
                     (when (and (rassq session ematrix-sessions)
                                (not (map-elt ematrix-syncs session)))
                       (ematrix--sync session :timeout timeout :quiet t)))))))

(defun ematrix--run-sync-hook (hook session)
  "Run HOOK's functions with SESSION, each of them, whatever the others do.
An error in one is shown, not raised: it would stop the session's
syncing (`ematrix--auto-sync' is one of them)."
  (run-hook-wrapped hook (lambda (function session)
                           (with-demoted-errors "Ematrix: Error after syncing: %S"
                             (funcall function session))
                           nil)
                    session))

(defun ematrix--sync-callback (session data)
  "Process sync DATA for SESSION.
Runs `ematrix-sync-callback-hook' with SESSION."
  (ematrix-debug (ematrix-user-id (ematrix-session-user session)))
  ;; Remove the sync first.  We already have the data from it, and the
  ;; process has exited, so it's safe to run another one.
  (setf (map-elt ematrix-syncs session) nil)
  (ematrix--sync-succeeded session)
  (pcase-let* (((map rooms ('next_batch next-batch) ('account_data (map ('events account-data-events))))
                data)
               ((map ('join joined-rooms) ('invite invited-rooms) ('leave left-rooms)) rooms)
               (num-events (+
                            ;; HACK: In `ematrix--push-joined-room-events', we do something
                            ;; with each event 3 times, so we multiply this by 3.
                            ;; FIXME: That calculation doesn't seem to be quite right, because
                            ;; the progress reporter never seems to hit 100% before it's done.
                            (* 3 (cl-loop for (_id . room) in joined-rooms
                                          sum (length (map-nested-elt room '(state events)))
                                          sum (length (map-nested-elt room '(timeline events)))))
                            (cl-loop for (_id . room) in invited-rooms
                                     sum (length (map-nested-elt room '(invite_state events)))))))
    ;; Append account data events.
    ;; TODO: Since only one event of each type is allowed in account data (the spec
    ;; doesn't seem to make this clear, but see
    ;; <https://github.com/matrix-org/matrix-js-sdk/blob/d0b964837f2820940bd93e718a2450b5f528bffc/src/store/memory.ts#L292>),
    ;; we should store account-data events in a hash table or alist rather than just a
    ;; list of events.
    (cl-callf2 append (cl-coerce account-data-events 'list) (ematrix-session-account-data session))
    ;; Process invited and joined rooms.
    (ematrix-with-progress-reporter (:when (ematrix--sync-messages-p session)
                                     :reporter ("Ematrix: Reading events..." 0 num-events))
      (cl-flet ((push-each (push rooms)
                  (dolist (room rooms)
                    (ematrix-with-room-errors-demoted (car room)
                      (funcall push session room)))))
        ;; Left rooms.
        (push-each #'ematrix--push-left-room-events left-rooms)
        ;; Invited rooms.
        (push-each #'ematrix--push-invite-room-events invited-rooms)
        ;; Joined rooms.
        (push-each #'ematrix--push-joined-room-events joined-rooms)))
    ;; TODO: Process "left" rooms (remove room structs, etc).
    ;; NOTE: We update the next-batch token before updating any room buffers.  This means
    ;; that any errors in updating room buffers (like for unexpected event formats that
    ;; expose a bug) could cause events to not appear in the buffer, but the user could
    ;; still dismiss the error and start syncing again, and the client could remain
    ;; usable.  Updating the token after doing everything would be preferable in some
    ;; ways, but it would mean that an event that exposes a bug would be processed again
    ;; on every sync, causing the same error each time.  It would seem preferable to
    ;; maintain at least some usability rather than to keep repeating a broken behavior.
    (setf (ematrix-session-next-batch session) next-batch)
    ;; Run hooks which update buffers, etc.
    (ematrix--run-sync-hook 'ematrix-sync-callback-hook session)
    ;; Show sync message if appropriate, and run after-initial-sync-hook.
    (when (ematrix--sync-messages-p session)
      (message (concat "Ematrix: Sync done."
                       (unless (ematrix-session-has-synced-p session)
                         (run-hook-with-args 'ematrix-after-initial-sync-hook session)
                         (ematrix-e2ee--bootstrap-hint session)
                         ;; Show tip after initial sync.
                         (setf (ematrix-session-has-synced-p session) t)
                         "  Use commands `ematrix-list-rooms' or `ematrix-view-room' to view a room."))))))

(defun ematrix--push-invite-room-events (session invited-room)
  "Push events for INVITED-ROOM into that room in SESSION."
  ;; TODO: Make ematrix-session-rooms a hash-table.
  (ematrix--push-joined-room-events session invited-room 'invite))

(defun ematrix--auto-sync (session)
  "If `ematrix-auto-sync' is non-nil, sync SESSION again."
  (when ematrix-auto-sync
    (ematrix--sync session)))

(defun ematrix--update-room-buffers (session)
  "Insert new events into SESSION's rooms which have buffers.
Also clear the queues of new events for all of SESSION's rooms,
because they are only useful for rooms which have buffers.  To be
called in `ematrix-sync-callback-hook'."
  ;; TODO: Move this to ematrix-room.el, probably.
  (dolist (room (ematrix-session-rooms session))
    (let ((buffer (map-elt (ematrix-room-local room) 'buffer)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (save-window-excursion
            ;; NOTE: When the buffer has a window, it must be the selected one
            ;; while calling event-insertion functions.  I don't know if this is
            ;; due to a bug in EWOC or if I just misunderstand something, but
            ;; without doing this, events may be inserted at the wrong place.
            (when-let* ((buffer-window (get-buffer-window buffer)))
              (select-window buffer-window))
            (cl-assert ematrix-room)
            (when (ematrix-room-ephemeral ematrix-room)
              ;; Ephemeral events.
              (ematrix-room--process-events (ematrix-room-ephemeral ematrix-room)))
            (when-let* ((new-events (alist-get 'new-events (ematrix-room-local ematrix-room))))
              ;; HACK: Process these events in reverse order, so that later events (like reactions)
              ;; which refer to earlier events can find them.  (Not sure if still necessary.)
              (ematrix-room--process-events (reverse new-events)))
            (when-let* ((new-events (alist-get 'new-account-data-events (ematrix-room-local ematrix-room))))
              ;; Account data events.  Do this last so, e.g. read markers can refer to message events we've seen.
              (ematrix-room--process-events new-events)))))
      (when-let* ((new-events (alist-get 'new-events (ematrix-room-local room))))
        (ematrix-thread-update-buffers room (reverse new-events)))
      ;; Clear the queued events for all rooms, not only ones with buffers, because
      ;; these queues are only useful for updating room buffers (when a buffer is
      ;; made for a room, the queues are cleared, and the events in the buffer come
      ;; from the room's timeline and state slots; and the ephemeral events, like
      ;; typing notifications and read receipts, are already processed in
      ;; `ematrix--push-joined-room-events').  Were they not cleared, they would
      ;; accumulate in bufferless rooms for the life of the session.
      (setf (ematrix-room-ephemeral room) nil
            (alist-get 'new-events (ematrix-room-local room)) nil
            (alist-get 'new-account-data-events (ematrix-room-local room)) nil))))

;;;;;; Pushing events into rooms

;; These functions put the events of a sync response into session and room structs.  Both
;; /v3/sync (`ematrix--push-joined-room-events') and sliding sync (`ematrix-sss') use them.

;; NOTE: The idea is that, assuming that events in the sync response are in chronological
;; order, we push them to the lists in the room slots in that order, leaving the head of
;; each list as the most recent event of that type.  That means that, e.g. the room state
;; events may be searched in order to find, e.g. the most recent room name event.
;; However, chronological order is not guaranteed, e.g. after loading older messages (the
;; "retro" function).

(defun ematrix--room-for-id (session id)
  "Return SESSION's room with ID, a string, making it if need be."
  ;; TODO: Make ematrix-session-rooms a hash-table.
  (or (cl-find-if (lambda (room)
                    (equal id (ematrix-room-id room)))
                  (ematrix-session-rooms session))
      (car (push (make-ematrix-room :id id) (ematrix-session-rooms session)))))

(defun ematrix--push-invite-state (room session events)
  "Push stripped-state EVENTS, a sequence of raw events, into ROOM on SESSION.
These events have no timestamps.  The event hook runs for them,
because for invited rooms they include the room name, topic, etc."
  (seq-doseq (event events)
    (let ((event (ematrix--make-event event)))
      (push event (ematrix-room-invite-state room))
      (run-hook-with-args 'ematrix-event-hook event room session))))

(defun ematrix--update-room-summary (room summary)
  "Update ROOM's summary from SUMMARY, an alist of room summary fields.
Only fields present in SUMMARY are changed (they are only sent when
they change)."
  (dolist (parameter '(m.heroes m.joined_member_count m.invited_member_count))
    (when (alist-get parameter summary)
      (setf (alist-get parameter (ematrix-room-summary room)) (alist-get parameter summary)))))

(defun ematrix--push-room-account-data (room events)
  "Put the account data EVENTS, a sequence of raw events, into ROOM."
  ;; According to the spec, only one of each event type is supposed to be present in a
  ;; room's account data, so we store them as an alist keyed on their type.  (NOTE: We
  ;; don't currently make them into event structs, but maybe we should in the future.)
  (seq-doseq (event events)
    (setf (alist-get (alist-get 'type event) (ematrix-room-account-data room) nil nil #'equal)
          event))
  ;; But we also need to track just the new events so we can process those in a room
  ;; buffer (and for some reason, we do make them into structs here, but I don't
  ;; remember why).  FIXME: Unify this.
  (cl-callf2 append (mapcar #'ematrix--make-event events)
             (alist-get 'new-account-data-events (ematrix-room-local room))))

(cl-defun ematrix--push-state-and-timeline (room session state-events timeline-events
                                                 &key dedup)
  "Push STATE-EVENTS and TIMELINE-EVENTS into ROOM on SESSION.
Both are sequences of raw events.  Queue the timeline events for
the room's buffer, update the room's latest timestamp, and run
`ematrix-event-hook' for them all.  With DEDUP, leave out events
SESSION already has (e.g. when a sliding sync connection is
restarted and sends a room again)."
  (cl-labels ((structs (events)
                (cl-loop for event being the elements of events
                         unless (and dedup
                                     (gethash (alist-get 'event_id event)
                                              (ematrix-session-events session)))
                         collect (ematrix--make-event event)))
              (push-events (events accessor-setter)
                ;; Push EVENTS, returning the latest timestamp pushed.
                (let ((ts 0))
                  (dolist (event events)
                    (funcall accessor-setter event)
                    (when (ematrix--sync-messages-p session)
                      (ematrix-progress-update))
                    ;; One would think that one should use `maximizing' here, but it has
                    ;; been seen to return nil, so do the equivalent manually.
                    (when (> (ematrix-event-origin-server-ts event) ts)
                      (setf ts (ematrix-event-origin-server-ts event))))
                  ts))
              (run-hooks-for (events)
                (dolist (event events)
                  (run-hook-with-args 'ematrix-event-hook event room session)
                  (when (ematrix--sync-messages-p session)
                    (ematrix-progress-update)))))
    (let* ((state (structs state-events))
           (timeline (structs timeline-events))
           (latest-timestamp
            (max (push-events state (lambda (event) (push event (ematrix-room-state room))))
                 (push-events timeline (lambda (event) (push event (ematrix-room-timeline room)))))))
      ;; NOTE: We also append the new events to the new-events list in the room's local
      ;; slot, which is used by `ematrix--update-room-buffers' to insert only new events.
      (cl-callf2 append timeline (alist-get 'new-events (ematrix-room-local room)))
      (when (> latest-timestamp (or (ematrix-room-latest-ts room) 0))
        (setf (ematrix-room-latest-ts room) latest-timestamp))
      (run-hooks-for state)
      (run-hooks-for timeline))))

(defun ematrix--push-ephemeral (room session events)
  "Push ephemeral EVENTS, a sequence of raw events, into ROOM on SESSION.
Call this after the state and timeline events are pushed, so that
those events are in the hash tables."
  (seq-doseq (event events)
    (let ((event (ematrix--make-event event)))
      (push event (ematrix-room-ephemeral room))
      (ematrix--process-event event room session))))

(defun ematrix--maybe-fill-gap (room session limited prev-batch)
  "Fill the gap in ROOM on SESSION if its timeline was LIMITED.
PREV-BATCH is the token before the new events.  Gaps are not
filled on the initial sync, only in later ones (e.g. after the
system has slept)."
  ;; NOTE: When not limited, the read value is `:json-false', so we must explicitly
  ;; compare to t.
  (when (and (ematrix-session-has-synced-p session) (eq t limited))
    ;; Start filling the gap, retrieving up to the session's current next-batch token
    ;; (this function is not called when retrieving older messages, so the session's
    ;; next-batch token is only evaluated once, when this chain begins, and then that
    ;; token is passed to repeated calls to `ematrix-room-retro-to-token' until the gap
    ;; is filled).
    (ematrix-room-retro-to-token room session prev-batch
                                 (ematrix-session-next-batch session))))

(cl-defun ematrix--push-joined-room-events (session joined-room &optional (status 'join))
  "Push events for JOINED-ROOM, from a /v3/sync response, into that room in SESSION.
Also used for invited and left rooms, in which case STATUS should
be `invite' or `leave'."
  (pcase-let* ((`(,id . ,event-types) joined-room)
               ;; Really important that the ID is a STRING!
               (room (ematrix--room-for-id session (symbol-name id)))
               ((map summary state ephemeral timeline
                     ('invite_state (map ('events invite-state-events)))
                     ('account_data (map ('events account-data-events)))
                     ('unread_notifications unread-notifications))
                event-types))
    (setf (ematrix-room-status room) status
          (ematrix-room-unread-notifications room) unread-notifications)
    (ematrix--push-invite-state room session invite-state-events)
    (ematrix--update-room-summary room summary)
    (ematrix--push-room-account-data room account-data-events)
    (unless (ematrix-session-has-synced-p session)
      ;; Only set this token on initial sync, otherwise it would
      ;; overwrite earlier tokens from loading earlier messages.
      (setf (ematrix-room-prev-batch room) (alist-get 'prev_batch timeline)))
    (ematrix--push-state-and-timeline room session
                                      (alist-get 'events state) (alist-get 'events timeline))
    (ematrix--push-ephemeral room session (alist-get 'events ephemeral))
    (ematrix--maybe-fill-gap room session
                             (alist-get 'limited timeline) (alist-get 'prev_batch timeline))))

(defun ematrix--push-left-room-events (session left-room)
  "Push events for LEFT-ROOM into that room in SESSION."
  (ematrix--push-joined-room-events session left-room 'leave))

(defun ematrix--make-event (event)
  "Return `ematrix-event' struct for raw EVENT list.
Adds sender to `ematrix-users' when necessary."
  (pcase-let* (((map content type unsigned redacts
                     ('event_id id) ('origin_server_ts ts)
                     ('sender sender-id) ('state_key state-key))
                event)
               (sender (or (gethash sender-id ematrix-users)
                           (puthash sender-id (make-ematrix-user :id sender-id)
                                    ematrix-users))))
    ;; MAYBE: Handle other keys in the event, such as "room_id" in "invite" events.
    (make-ematrix-event :id id :sender sender :type type :content content :state-key state-key
                        :origin-server-ts ts :unsigned unsigned
                        ;; Since very few events will be redactions and have this key, we
                        ;; record it in the local slot alist rather than as another slot on
                        ;; the struct.
                        :local (when-let* ((redacts (or redacts
                                                        ;; Room versions 11 and later.
                                                        (and (equal type "m.room.redaction")
                                                             (map-elt content 'redacts)))))
                                 (ematrix-alist 'redacts redacts)))))

(defun ematrix--put-event (event _room session)
  "Put EVENT on SESSION's events table."
  (puthash (ematrix-event-id event) event (ematrix-session-events session)))

;; FIXME: These functions probably need to compare timestamps to
;; ensure that older events that are inserted at the head of the
;; events lists aren't used instead of newer ones.

;; TODO: These two functions should be folded into event handlers.

;;;;; Reading/writing sessions

;; TODO: Use `persist' and/or `multisession'.

(defun ematrix--read-sessions ()
  "Return saved sessions alist read from disk.
Returns nil if unable to read `ematrix-sessions-file'."
  (cl-labels ((plist-to-session (plist)
                (pcase-let* (((map (:user user-data) (:server server-data)
                                   (:token token) (:transaction-id transaction-id))
                              plist)
                             (user (apply #'make-ematrix-user user-data))
                             (server (apply #'make-ematrix-server server-data))
                             (session (make-ematrix-session :user user :server server
                                                            :token token :transaction-id transaction-id)))
                  (setf (ematrix-session-events session) (make-hash-table :test #'equal))
                  session)))
    (when (file-exists-p ematrix-sessions-file)
      (pcase-let* ((read-circle t)
                   (sessions (with-temp-buffer
                               (insert-file-contents ematrix-sessions-file)
                               (read (current-buffer)))))
        (prog1
            (cl-loop for (id . plist) in sessions
                     collect (cons id (plist-to-session plist)))
          (message "Ematrix: Read sessions."))))))

(defun ematrix--write-sessions (sessions-alist)
  "Write SESSIONS-ALIST to disk."
  ;; We only record the slots we need.  We record them as a plist
  ;; so that changes to the struct definition don't matter.
  ;; NOTE: If we ever persist more session data (like room data, so we
  ;; could avoid doing an initial sync next time), we should limit the
  ;; amount of session data saved (e.g. room history could grow
  ;; forever on-disk, which probably isn't what we want).

  ;; NOTE: This writes all current sessions, even if there are multiple active ones and only one
  ;; is being disconnected.  That's probably okay, but it might be something to keep in mind.
  (cl-labels ((session-plist (session)
                (pcase-let* (((cl-struct ematrix-session user server token transaction-id) session)
                             ((cl-struct ematrix-user (id user-id) username) user)
                             ((cl-struct ematrix-server (name server-name) uri-prefix) server))
                  (list :user (list :id user-id
                                    :username username)
                        :server (list :name server-name
                                      :uri-prefix uri-prefix)
                        :token token
                        :transaction-id transaction-id))))
    (message "Ematrix: Writing sessions...")
    (with-temp-file ematrix-sessions-file
      ;; Ensure that `epa-file-encrypt-to' carries the correct value by making it buffer-local.
      ;; This hack is inspired by this section of auth-sources.el:
      ;; https://github.com/emacs-mirror/emacs/blob/73582ed6d4f227216d4c56c3f5f98c56e48796ca/lisp/auth-source.el#L1501-L1506
      (unless (local-variable-p 'epa-file-encrypt-to (current-buffer))
        (make-local-variable 'epa-file-encrypt-to))
      (pcase-let* ((print-level nil)
                   (print-length nil)
                   ;; Very important to use `print-circle', although it doesn't
                   ;; solve everything.  Writing/reading Lisp data can be tricky...
                   (print-circle t)
                   (sessions-alist-plist (cl-loop for (id . session) in sessions-alist
                                                  collect (cons id (session-plist session)))))
        (prin1 sessions-alist-plist (current-buffer))))
    ;; Ensure permissions are safe.
    (chmod ematrix-sessions-file #o600)))

(defun ematrix--emptied (session)
  "Return a copy of SESSION with only the slots needed to reconnect.
The copy has the user, server, token, and transaction-id slots, so
it can be saved and reconnected while the rest of SESSION's data
is garbage-collected."
  (pcase-let* (((cl-struct ematrix-session user server token transaction-id) session)
               ((cl-struct ematrix-user (id user-id) username) user)
               ((cl-struct ematrix-server (name server-name) uri-prefix) server))
    (make-ematrix-session :user (make-ematrix-user :id user-id :username username)
                          :server (make-ematrix-server :name server-name :uri-prefix uri-prefix)
                          :token token
                          :transaction-id transaction-id)))

(defun ematrix--load-saved-sessions ()
  "Read `ematrix-sessions-file' into `ematrix--saved-sessions' once.
Sessions that are already connected or saved are not replaced."
  (unless ematrix--saved-sessions-loaded-p
    (setf ematrix--saved-sessions-loaded-p t)
    (condition-case err
        (pcase-dolist (`(,id . ,session) (ematrix--read-sessions))
          (unless (or (alist-get id ematrix-sessions nil nil #'equal)
                      (alist-get id ematrix--saved-sessions nil nil #'equal))
            (push (cons id session) ematrix--saved-sessions)))
      (error (display-warning 'ematrix (format "Unable to read session data from disk (%s)"
                                               (error-message-string err)))))))

(defun ematrix--reconnectable-sessions ()
  "Return alist of saved sessions that are not connected."
  (when ematrix-save-sessions
    (ematrix--load-saved-sessions))
  (cl-remove-if (lambda (id) (alist-get id ematrix-sessions nil nil #'equal))
                ematrix--saved-sessions :key #'car))

(defun ematrix--sessions-to-save ()
  "Return alist of sessions to write to `ematrix-sessions-file'.
Includes connected sessions and saved, disconnected ones, so that
disconnecting one session does not forget another (see
<https://github.com/alphapapa/ement.el/issues/243>)."
  (ematrix--load-saved-sessions)
  (append ematrix-sessions (ematrix--reconnectable-sessions)))

(defun ematrix--kill-emacs-hook ()
  "Function to be added to `kill-emacs-hook'.
Writes Ematrix session to disk when enabled."
  (ignore-errors
    ;; To avoid interfering with Emacs' exit, We must be careful that
    ;; this function handles errors, so just ignore any.
    (when ematrix-save-sessions
      (when-let* ((sessions (ematrix--sessions-to-save)))
        (ematrix--write-sessions sessions)))))

;;;;; Event handlers

(defvar ematrix-event-handlers nil
  "Alist mapping event types to functions which process an event of each type.
Each function is called with three arguments: the event, the
room, and the session.  These handlers are run regardless of
whether a room has a live buffer.")

(defun ematrix--process-event (event room session)
  "Process EVENT for ROOM in SESSION.
Uses handlers defined in `ematrix-event-handlers'.  If no handler
is defined for EVENT's type, does nothing and returns nil.  Any
errors signaled during processing are demoted in order to prevent
unexpected errors from arresting event processing and syncing."
  (when-let* ((handler (alist-get (ematrix-event-type event) ematrix-event-handlers nil nil #'equal)))
    ;; We demote any errors that happen while processing events, because it's possible for
    ;; events to be malformed in unexpected ways, and that could cause an error, which
    ;; would stop processing of other events and prevent further syncing.  See,
    ;; e.g. <https://github.com/alphapapa/ement.el/pull/61>.
    (with-demoted-errors "Ematrix (ematrix--process-event): Error processing event: %S"
      (funcall handler event room session))))

(defmacro ematrix-defevent (type &rest body)
  "Define an event handling function for events of TYPE, a string.
Around the BODY, the variable `event' is bound to the event being
processed, `room' to the room struct in which the event occurred,
and `session' to the session.  Adds function to
`ematrix-event-handlers', which see."
  (declare (indent defun))
  `(setf (alist-get ,type ematrix-event-handlers nil nil #'string=)
         (lambda (event room session)
           ,(concat "`ematrix-' handler function for " type " events.")
           ,@body)))

;; I love how Lisp macros make it so easy and concise to define these
;; event handlers!

(ematrix-defevent "m.room.avatar"
  (when ematrix-room-avatars
    ;; If room avatars are disabled, we don't download avatars at all.  This
    ;; means that, if a user has them disabled and then reenables them, they will
    ;; likely need to reconnect to cause them to be displayed in most rooms.
    (if-let* ((url (alist-get 'url (ematrix-event-content event))))
        (plz-run
         (plz-queue ematrix-images-queue
           'get (ematrix--mxc-to-url url session) :as 'binary :noquery t
           :then (lambda (data)
                   (when ematrix-room-avatars
                     ;; MAYBE: Store the raw image data instead of using create-image here.
                     (let ((image (create-image (ematrix--image-data data) nil 'data-p
                                                :ascent 'center
                                                :max-width ematrix-room-avatar-max-width
                                                :max-height ematrix-room-avatar-max-height)))
                       (if (not image)
                           (progn
                             (display-warning 'ematrix (format "Room avatar seems unreadable:  ROOM-ID:%S  AVATAR-URL:%S"
                                                               (ematrix-room-id room) (ematrix--mxc-to-url url session)))
                             (setf (ematrix-room-avatar room) nil
                                   (alist-get 'room-list-avatar (ematrix-room-local room)) nil))
                         (when (fboundp 'imagemagick-types)
                           ;; Only do this when ImageMagick is supported.
                           ;; FIXME: When requiring Emacs 27+, remove this (I guess?).
                           (setf (image-property image :type) 'imagemagick))
                         ;; We set the room-avatar slot to a propertized string that
                         ;; displays as the image.  This seems the most convenient thing to
                         ;; do.  We also unset the cached room-list-avatar so it can be
                         ;; remade.
                         (setf (ematrix-room-avatar room) (propertize " " 'display image)
                               (alist-get 'room-list-avatar (ematrix-room-local room)) nil)))))))
      ;; Unset avatar.
      (setf (ematrix-room-avatar room) nil
            (alist-get 'room-list-avatar (ematrix-room-local room)) nil))))

(ematrix-defevent "m.room.create"
  (ignore session)
  (pcase-let* (((cl-struct ematrix-event (content (map type))) event))
    (when type
      (setf (ematrix-room-type room) type))))

(ematrix-defevent "m.room.member"
  "Put/update member on `ematrix-users' and room's members table."
  (ignore session)
  (pcase-let* (((cl-struct ematrix-room members) room)
               ((cl-struct ematrix-event state-key
                           (content (map displayname membership
                                         ('avatar_url avatar-url))))
                event)
               (user (or (gethash state-key ematrix-users)
                         (puthash state-key
                                  (make-ematrix-user
                                   :id state-key :avatar-url avatar-url
                                   ;; NOTE: The spec doesn't seem to say whether the
                                   ;; displayname in the member event applies only to
                                   ;; the room or is for the user generally, so we'll
                                   ;; save it in the struct anyway.
                                   ;; FIXME: This is probably wrong: it probably means
                                   ;; overwriting the global displayname with any
                                   ;; room-specific one that was most recently processed.
                                   :displayname displayname)
                                  ematrix-users))))
    (pcase membership
      ("join"
       (puthash state-key user members)
       (if displayname
           ;; NOTE: This handler is only called for new events, not when retrieving old events.
           ;; Therefore it's safe to update the cached displayname from such an event.
           (puthash user displayname (ematrix-room-displaynames room))
         ;; No displayname set for this room: recalculate.
         (ematrix--user-displayname-in room user 'recalculate)))
      (_ (remhash state-key members)
         (remhash user (ematrix-room-displaynames room))))))

(ematrix-defevent "m.room.name"
  (ignore session)
  (pcase-let* (((cl-struct ematrix-event (content (map name))) event))
    (when name
      ;; Recalculate room name and cache in slot.
      (setf (ematrix-room-display-name room) (ematrix--room-display-name room)))))

(ematrix-defevent "m.room.topic"
  (ignore session)
  (pcase-let* (((cl-struct ematrix-event (content (map topic))) event))
    (when topic
      (setf (ematrix-room-topic room) topic))))

(ematrix-defevent "m.room.redaction"
  ;; Keep what the message said, if asked to (`ematrix-redaction-history').
  (when-let* ((ematrix-redaction-history)
              (redacted-id (alist-get 'redacts (ematrix-event-local event)))
              (redacted (gethash redacted-id (ematrix-session-events session))))
    (ematrix--log-redaction redacted event room)))

(ematrix-defevent "m.receipt"
  (pcase-let (((cl-struct ematrix-event content) event)
              ((cl-struct ematrix-room (receipts room-receipts)) room))
    ;; Read on one of the user's devices: its notifications are done with.
    (when (cl-loop with own = (intern (ematrix-user-id (ematrix-session-user session)))
                   for (_event-id . receipts) in content
                   thereis (or (assq own (alist-get 'm.read receipts))
                               (assq own (alist-get 'm.read.private receipts))))
      (ematrix-notify-close-room-notifications room))
    (cl-loop for (event-id . receipts) in content
             do (cl-loop for (user-id . receipt) in (alist-get 'm.read receipts)
                         ;; Users may not have been "seen" yet, so although we'd
                         ;; prefer to key on the user struct, we key on the user ID.
                         ;; Same for events, unfortunately.
                         ;; NOTE: The JSON map keys are converted to symbols by `json-read'.
                         ;; MAYBE: (Should we keep them that way?  It would use less memory, I guess.)
                         do (puthash (symbol-name user-id)
                                     (cons (symbol-name event-id) (alist-get 'ts receipt))
                                     room-receipts)))))

(ematrix-defevent "m.space.child"
  ;; SPEC: v1.2/11.35.
  (pcase-let* ((space-room room)
               ((cl-struct ematrix-session rooms) session)
               ((cl-struct ematrix-room (id parent-room-id)) space-room)
               ((cl-struct ematrix-event (state-key child-room-id) (content (map via))) event)
               (child-room (cl-find child-room-id rooms :key #'ematrix-room-id :test #'equal)))
    (if via
        ;; Child being declared: add it.
        (progn
          (cl-pushnew child-room-id (alist-get 'children (ematrix-room-local space-room)) :test #'equal)
          (when child-room
            ;; The user is also in the child room: link the parent space-room in it.
            ;; FIXME: On initial sync, if the child room hasn't been processed yet, this will fail.
            (cl-pushnew parent-room-id (alist-get 'parents (ematrix-room-local child-room)) :test #'equal)))
      ;; Child being disowned: remove it.
      (setf (alist-get 'children (ematrix-room-local space-room))
            (delete child-room-id (alist-get 'children (ematrix-room-local space-room))))
      (when child-room
        ;; The user is also in the child room: unlink the parent space-room in it.
        (setf (alist-get 'parents (ematrix-room-local child-room))
              (delete parent-room-id (alist-get 'parents (ematrix-room-local child-room))))))))

(ematrix-defevent "m.room.canonical_alias"
  (ignore session)
  (pcase-let (((cl-struct ematrix-event (content (map alias))) event))
    (setf (ematrix-room-canonical-alias room) alias)))

(defun ematrix--link-children (session)
  "Link child rooms in SESSION.
To be called after initial sync."
  ;; On initial sync, when processing m.space.child events, the child rooms may not have
  ;; been processed yet, so we link them again here.
  (pcase-let (((cl-struct ematrix-session rooms) session))
    (dolist (room rooms)
      (pcase-let (((cl-struct ematrix-room (id parent-id) (local (map children))) room))
        (when children
          (dolist (child-id children)
            (when-let* ((child-room (cl-find child-id rooms :key #'ematrix-room-id :test #'equal)))
              (cl-pushnew parent-id (alist-get 'parents (ematrix-room-local child-room)) :test #'equal))))))))

;;;;; Savehist compatibility

;; See <https://github.com/alphapapa/ement.el/issues/216>.

(defvar savehist-save-hook)

(with-eval-after-load 'savehist
  ;; TODO: Consider using a symbol property on our commands and checking that rather than
  ;; symbol names; would avoid consing.
  (defun ematrix--savehist-save-hook ()
    "Remove all `ematrix-' commands from `command-history'.
Because when `savehist' saves `command-history', it includes the
interactive arguments passed to the command, which in our case
includes large data structures that should never be persisted!"
    (setf command-history
          (cl-remove-if (pcase-lambda (`(,command . ,_))
                          (cl-typecase command
                            (symbol (string-match-p (rx bos "ematrix-") (symbol-name command)))))
                        command-history)))
  (cl-pushnew 'ematrix--savehist-save-hook savehist-save-hook))

;;;; Footer

(provide 'ematrix)

;;; ematrix.el ends here
