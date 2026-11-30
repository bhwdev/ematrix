;;; ematrix-account.el --- Account page, devices, logging out  -*- lexical-binding: t; -*-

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

;; `ematrix-account' shows an account's profile and devices, with
;; buttons to change them: display name, avatar, device names, deleting
;; devices (which asks for the password), logging out, and the
;; encryption commands (`ematrix-e2ee-bootstrap', `ematrix-e2ee-verify',
;; `ematrix-e2ee-check').  Which devices are verified, the E2EE proxy
;; says.
;;
;; `ematrix-forget-account' removes an account from this machine: its
;; device logged out, its keys deleted, its saved session forgotten.
;;
;; `ematrix-health' shows how the connections are doing: the E2EE
;; proxy, and each account's syncing (protocol, last success, last
;; failure and why, retries), with buttons to sync, connect, disconnect
;; or forget.

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-api)
(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-sessions)
(defvar ematrix-syncs)
(defvar ematrix--sync-health)
(defvar ematrix--sync-retry-delays)
(defvar ematrix-e2ee--process)
(defvar ematrix-e2ee--adopted)
(defvar ematrix-e2ee--url)
(declare-function ematrix-disconnect "ematrix")
(declare-function ematrix-connect "ematrix")
(declare-function ematrix--sync "ematrix")
(declare-function ematrix--load-saved-sessions "ematrix")
(declare-function ematrix--reconnectable-sessions "ematrix")
(declare-function ematrix-e2ee-prepare-session "ematrix-e2ee")
(declare-function ematrix-sss-p "ematrix-sss")
(declare-function ematrix--write-sessions "ematrix")
(declare-function ematrix--sessions-to-save "ematrix")
(declare-function ematrix-e2ee--admin-request "ematrix-e2ee")
(declare-function ematrix-e2ee-bootstrap "ematrix-e2ee")
(declare-function ematrix-verify "ematrix-verify")
(declare-function ematrix-e2ee-check "ematrix-e2ee")
(defvar ematrix--saved-sessions)
(defvar ematrix-save-sessions)

(defvar-local ematrix-account--session nil
  "The session an account buffer shows.")

(defvar ematrix-account-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'ematrix-account-refresh)
    (define-key map (kbd "TAB") #'forward-button)
    (define-key map (kbd "<backtab>") #'backward-button)
    map)
  "Keymap for `ematrix-account-mode'.")

(define-derived-mode ematrix-account-mode special-mode "Ematrix-Account"
  "Major mode for an account's page, made by `ematrix-account'.")

;;;###autoload
(defun ematrix-account (session)
  "Show SESSION's account: profile, devices, and what can be done with them."
  (interactive (list (ematrix-complete-session)))
  (let ((buffer (get-buffer-create
                 (format "*Ematrix account: %s*" (ematrix-user-id (ematrix-session-user session))))))
    (with-current-buffer buffer
      (ematrix-account-mode)
      (setq-local ematrix-account--session session))
    (pop-to-buffer buffer)
    (ematrix-account-refresh)))

(defun ematrix-account-refresh ()
  "Fetch and show the account of the current account buffer again."
  (interactive)
  (let ((session ematrix-account--session)
        (buffer (current-buffer)))
    (ematrix-api session "devices" :version "v3"
      :then (lambda (data)
              (let ((devices (append (alist-get 'devices data) nil))
                    (trust (ematrix-account--devices-trust session)))
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (ematrix-account--render session devices trust))))))))

(defun ematrix-account--devices-trust (session)
  "Return an alist of SESSION's user's device IDs to what the proxy knows of them."
  (condition-case nil
      (cl-loop for device across (alist-get 'devices
                                            (ematrix-e2ee--admin-request
                                             'get (format "debug/devices?user_id=%s"
                                                          (url-hexify-string
                                                           (ematrix-user-id (ematrix-session-user session))))))
               collect (cons (alist-get 'device_id device) device))
    (error nil)))

(defun ematrix-account--button (label action)
  "Return a button labeled LABEL calling ACTION (a function of no arguments)."
  (ematrix--button-buttonize (format "[%s]" label) (lambda (_) (funcall action))))

(defun ematrix-account--render (session devices trust)
  "Show SESSION's account in the current buffer, with DEVICES and their TRUST."
  (let* ((inhibit-read-only t)
         (user (ematrix-session-user session))
         (user-id (ematrix-user-id user))
         (this-device (ematrix-session-device-id session))
         (point (point)))
    (erase-buffer)
    (insert (propertize user-id 'face 'bold) "\n\n")
    (insert "Display name: " (or (ematrix-user-displayname user) "") " "
            (ematrix-account--button "Set" (lambda ()
                                             (call-interactively #'ematrix-set-display-name)
                                             (ematrix-account-refresh)))
            "\n")
    (insert "Avatar: "
            (ematrix-account--button "Set" (lambda () (call-interactively #'ematrix-set-avatar)))
            "\n\n")
    (insert (propertize "Devices" 'face 'bold) "\n")
    (dolist (device (cl-sort devices #'> :key (lambda (d) (or (alist-get 'last_seen_ts d) 0))))
      (pcase-let* (((map ('device_id id) ('display_name name) ('last_seen_ts seen)) device)
                   (known (alist-get id trust nil nil #'equal))
                   (this-p (equal id this-device)))
        (insert (cond ((null known) "  ? ")
                      ((eq t (alist-get 'verified known)) "  ✓ ")
                      (t "  ⚠ "))
                (propertize id 'face (if this-p 'bold 'default))
                "  " (or name "")
                (if seen (format-time-string "  (last seen %F)" (/ seen 1000)) "")
                (if this-p "  (this device)" "")
                " "
                (ematrix-account--button
                 "Rename" (lambda ()
                            (ematrix-rename-device session id (read-string "Device name: " name))))
                (if this-p
                    ""
                  (concat " " (ematrix-account--button
                               "Delete" (lambda () (ematrix-delete-device session id)))))
                "\n")))
    (insert "\n  ✓ verified, ⚠ not verified (as this device knows them), ? not known to it\n\n")
    (insert (ematrix-account--button "Join your encrypted identity"
                                     (lambda () (call-interactively #'ematrix-e2ee-bootstrap)))
            " "
            (ematrix-account--button "Verify this device"
                                     (lambda () (ematrix-verify session)))
            " "
            (ematrix-account--button "Check encryption"
                                     (lambda () (call-interactively #'ematrix-e2ee-check)))
            "\n\n"
            (ematrix-account--button "Log out" (lambda () (ematrix-logout session)))
            "\n")
    (goto-char (min point (point-max)))))

;;;; Commands

(defun ematrix-rename-device (session device-id name)
  "Name SESSION's device DEVICE-ID NAME."
  (ematrix-api session (format "devices/%s" (url-hexify-string device-id))
    :version "v3" :method 'put
    :data (json-encode (ematrix-alist "display_name" name))
    :then (lambda (_)
            (message "Ematrix: Device %s renamed %S" device-id name)
            (ematrix-account--refresh-buffers session))))

(defun ematrix-delete-device (session device-id)
  "Delete SESSION's user's device DEVICE-ID, after confirming.
Logs it out; the homeserver asks for the password to do so."
  (interactive (let ((session (ematrix-complete-session)))
                 (list session (read-string "Device ID: "))))
  (when (yes-or-no-p (format "Delete device %s (it will be logged out)? " device-id))
    (ematrix--with-user-interactive-auth session
      (lambda (auth then else)
        (ematrix-api session (format "devices/%s" (url-hexify-string device-id))
          :version "v3" :method 'delete
          :data (if auth (json-encode (ematrix-alist "auth" auth)) "{}")
          :then then :else else))
      (lambda ()
        (message "Ematrix: Device %s deleted" device-id)
        (ematrix-account--refresh-buffers session)))))

(defun ematrix--with-user-interactive-auth (session request then)
  "Make REQUEST on SESSION, authenticating with the password if asked; then call THEN.
REQUEST is called with AUTH (nil at first), and THEN and ELSE
functions for `ematrix-api'.  When the homeserver answers 401
with user-interactive authentication flows, the user's password
is asked for and the request made again with it."
  (funcall request nil
           (lambda (_) (funcall then))
           (lambda (plz-error)
             (let* ((response (plz-error-response plz-error))
                    (body (and response (eql 401 (plz-response-status response))
                               (ignore-errors (json-parse-string (plz-response-body response)
                                                                 :object-type 'alist)))))
               (if (alist-get 'flows body)
                   (let ((user-id (ematrix-user-id (ematrix-session-user session))))
                     (funcall request
                              (ematrix-alist "type" "m.login.password"
                                             "identifier" (ematrix-alist "type" "m.id.user"
                                                                         "user" user-id)
                                             "password" (read-passwd (format "Password for %s: " user-id))
                                             "session" (alist-get 'session body))
                              (lambda (_) (funcall then))
                              (lambda (plz-error)
                                (ematrix-api-error plz-error))))
                 (ematrix-api-error plz-error))))))

;;;###autoload
(defun ematrix-logout (session)
  "Log SESSION out on its homeserver, after confirming, and forget it.
Unlike `ematrix-disconnect', its access token is no longer valid
afterwards; connecting again means logging in again (as a new
device)."
  (interactive (list (ematrix-complete-session)))
  (let ((user-id (ematrix-user-id (ematrix-session-user session))))
    (when (yes-or-no-p (format "Log out %s on the homeserver? " user-id))
      (ematrix-api session "logout" :version "v3" :method 'post :data "{}"
        :then (lambda (_)
                (ematrix-disconnect (list session))
                ;; Not to be reconnected: its token is dead.
                (setf ematrix--saved-sessions
                      (cl-remove user-id ematrix--saved-sessions :key #'car :test #'equal))
                (when ematrix-save-sessions
                  (ematrix--write-sessions (ematrix--sessions-to-save)))
                (message "Ematrix: Logged out %s" user-id))))))

;;;; Forgetting an account

;;;###autoload
(defun ematrix-forget-account (user-id)
  "Remove USER-ID's account from this machine, after confirming.
Its device is logged out on the homeserver (whereupon the E2EE
proxy deletes its keys and other data), it is disconnected, and
its saved session forgotten.  The account itself is untouched:
logging in again makes a new device, which needs verifying, and
its keys restoring from backup, to read older encrypted messages."
  (interactive
   (progn
     (ematrix--load-saved-sessions)
     (list (completing-read "Forget account: "
                            (delete-dups (mapcar #'car (append ematrix-sessions
                                                               ematrix--saved-sessions)))
                            nil t))))
  (ematrix--load-saved-sessions)
  (let* ((connected (alist-get user-id ematrix-sessions nil nil #'equal))
         (session (or connected (alist-get user-id ematrix--saved-sessions nil nil #'equal))))
    (unless session
      (user-error "No account %s here" user-id))
    (when (yes-or-no-p (format "Forget %s here (log its device out, delete its keys)? " user-id))
      (cl-labels ((forget ()
                    (when connected
                      (ematrix-disconnect (list connected)))
                    ;; Whatever the logout's outcome, the device's store is of no
                    ;; more use to this machine.
                    (when-let* ((device-id (ematrix-session-device-id session)))
                      (with-demoted-errors "Ematrix: The proxy kept the device's data: %S"
                        (ematrix-e2ee--admin-request
                         'post "forget" `((user_id . ,user-id) (device_id . ,device-id)))))
                    (setf (alist-get user-id ematrix--saved-sessions nil 'remove #'equal) nil)
                    (when ematrix-save-sessions
                      (ematrix--write-sessions (ematrix--sessions-to-save)))
                    (ematrix-health--refresh-buffers)
                    (message "Ematrix: Forgot %s" user-id)))
        (unless connected
          (ematrix-e2ee-prepare-session session))
        (ematrix-api session "logout" :version "v3" :method 'post :data "{}"
          :then (lambda (_) (forget))
          :else (lambda (plz-error)
                  (let ((status (when-let* ((response (plz-error-response plz-error)))
                                  (plz-response-status response))))
                    (if (or (eql status 401)
                            (yes-or-no-p
                             (format "Logging %s out failed (%s): its device may stay on the \
homeserver.  Forget it here anyway? "
                                     user-id (or status (plz-error-message plz-error)))))
                        ;; 401: the token was dead already.
                        (forget)
                      (message "Ematrix: %s not forgotten" user-id)))))))))

;;;; Connection health

(defvar ematrix-health-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'ematrix-health-refresh)
    (define-key map (kbd "TAB") #'forward-button)
    (define-key map (kbd "<backtab>") #'backward-button)
    map)
  "Keymap for `ematrix-health-mode'.")

(define-derived-mode ematrix-health-mode special-mode "Ematrix-Health"
  "Major mode for the connections' health, shown by `ematrix-health'.")

(defvar-local ematrix-health--timer nil
  "Timer refreshing a health buffer.")

(defconst ematrix-health--buffer-name "*Ematrix health*")

;;;###autoload
(defun ematrix-health ()
  "Show how the connections are doing: the E2EE proxy, and each account's syncing.
The buffer is refreshed every few seconds while it is shown."
  (interactive)
  (let ((buffer (get-buffer-create ematrix-health--buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ematrix-health-mode)
        (ematrix-health-mode))
      (unless (timerp ematrix-health--timer)
        (setq-local ematrix-health--timer (run-at-time 5 5 #'ematrix-health--tick buffer))
        (add-hook 'kill-buffer-hook (lambda ()
                                      (when (timerp ematrix-health--timer)
                                        (cancel-timer ematrix-health--timer)))
                  nil t))
      (ematrix-health-refresh))
    (pop-to-buffer buffer)))

(defun ematrix-health--tick (buffer)
  "Refresh BUFFER if it is shown."
  (if (buffer-live-p buffer)
      (when (get-buffer-window buffer 'visible)
        (with-current-buffer buffer
          (with-demoted-errors "Ematrix-health: %S"
            (ematrix-health-refresh))))
    (cancel-function-timers #'ematrix-health--tick)))

(defun ematrix-health--refresh-buffers ()
  "Refresh the health buffer, if any."
  (when-let* ((buffer (get-buffer ematrix-health--buffer-name)))
    (with-current-buffer buffer
      (ematrix-health-refresh))))

(defun ematrix-health--ago (time)
  "Return how long ago TIME was, briefly."
  (let ((seconds (float-time (time-since time))))
    (cond ((< seconds 60) (format "%d s ago" seconds))
          ((< seconds 3600) (format "%d min ago" (/ seconds 60)))
          ((< seconds 86400) (format "%.1f h ago" (/ seconds 3600)))
          (t (format-time-string "%F %R" time)))))

(defun ematrix-health-refresh ()
  "Show the connections' health again."
  (interactive)
  (let ((inhibit-read-only t)
        (point (point)))
    (erase-buffer)
    (ematrix-health--insert-proxy)
    (if (null ematrix-sessions)
        (insert "\nNo account connected.\n")
      (pcase-dolist (`(,_ . ,session) ematrix-sessions)
        (ematrix-health--insert-session session)))
    (when-let* ((saved (ematrix--reconnectable-sessions)))
      (insert "\n" (propertize "Saved, not connected" 'face 'bold) "\n")
      (pcase-dolist (`(,user-id . ,session) saved)
        (insert "  " user-id " "
                (ematrix-account--button "Connect" (lambda () (ematrix-connect :session session)))
                " "
                (ematrix-account--button "Forget" (lambda () (ematrix-forget-account user-id)))
                "\n")))
    (goto-char (min point (point-max)))))

(defun ematrix-health--insert-proxy ()
  "Insert the state of the E2EE proxy."
  (insert (propertize "E2EE proxy" 'face 'bold) ": ")
  (let ((status (and ematrix-e2ee--url
                     (condition-case err
                         (ematrix-e2ee--admin-request 'get "status")
                       (error (list (cons 'error (error-message-string err))))))))
    (cond ((null ematrix-e2ee--url)
           (insert (propertize "not started" 'face 'shadow) " (connecting starts it)\n"))
          ((alist-get 'error status)
           (insert (propertize "not answering" 'face 'error)
                   " at " ematrix-e2ee--url ": " (alist-get 'error status) "\n"))
          (t
           (insert (propertize "running" 'face 'success)
                   (format " at %s, version %s, up %s%s\n"
                           ematrix-e2ee--url (alist-get 'version status)
                           (format-seconds "%Y, %D, %H, %M, %z%S" (or (alist-get 'uptime_secs status) 0))
                           (cond ((process-live-p ematrix-e2ee--process)
                                  (format ", started by this Emacs (pid %s)"
                                          (process-id ematrix-e2ee--process)))
                                 (ematrix-e2ee--adopted ", found running")
                                 (t ""))))
           (insert "  Homeservers: "
                   (mapconcat #'identity (append (alist-get 'homeservers status) nil) ", ")
                   "\n")
           (seq-doseq (refused (alist-get 'refused status))
             (insert (propertize (format "  Refused: %s (device %s): %s\n"
                                         (alist-get 'user_id refused)
                                         (alist-get 'device_id refused)
                                         (alist-get 'detail refused))
                                 'face 'warning)))))))

(defun ematrix-health--insert-session (session)
  "Insert the state of SESSION's connection."
  (pcase-let* ((user-id (ematrix-user-id (ematrix-session-user session)))
               (health (gethash session ematrix--sync-health))
               ((map :ok :failed :reason :failures) health)
               (process (alist-get session ematrix-syncs))
               (retry (gethash session ematrix--sync-retry-delays))
               (protocol (ematrix-session-sync-protocol session)))
    (insert "\n" (propertize user-id 'face 'bold)
            (format " on %s, device %s\n"
                    (ematrix-server-uri-prefix (ematrix-session-server session))
                    (ematrix-session-device-id session)))
    (insert "  Sync: "
            (cond ((ematrix-sss-p protocol) "sliding sync (MSC4186)")
                  ((eq protocol 'v3) "/v3/sync")
                  (t "not yet chosen"))
            ", "
            (cond ((process-live-p process) (propertize "listening" 'face 'success))
                  ((and failures (> failures 0) retry)
                   (propertize (format "retrying (failed %d times)" failures) 'face 'warning))
                  (t (propertize "stopped" 'face 'error)))
            (if (ematrix-session-has-synced-p session) "" ", initial sync not done")
            "\n")
    (insert "  Last successful sync: " (if ok (ematrix-health--ago ok) "none") "\n")
    (when failed
      (insert "  Last failure: " (ematrix-health--ago failed)
              (if reason (format " (%s)" reason) "") "\n"))
    (insert (format "  Rooms: %d\n  " (length (ematrix-session-rooms session)))
            (ematrix-account--button "Sync now"
                                     (lambda ()
                                       (unless (process-live-p (alist-get session ematrix-syncs))
                                         (ematrix--sync session))))
            " "
            (ematrix-account--button "Account" (lambda () (ematrix-account session)))
            " "
            (ematrix-account--button "Disconnect" (lambda () (ematrix-disconnect (list session))))
            " "
            (ematrix-account--button "Forget" (lambda () (ematrix-forget-account user-id)))
            "\n")))

(defun ematrix-account--refresh-buffers (session)
  "Refresh the account buffers of SESSION."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'ematrix-account-mode)
                 (eq ematrix-account--session session))
        (ematrix-account-refresh)))))

(provide 'ematrix-account)

;;; ematrix-account.el ends here
