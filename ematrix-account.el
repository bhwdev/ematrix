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

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-api)
(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-sessions)
(declare-function ematrix-disconnect "ematrix")
(declare-function ematrix--write-sessions "ematrix")
(declare-function ematrix--sessions-to-save "ematrix")
(declare-function ematrix-e2ee--admin-request "ematrix-e2ee")
(declare-function ematrix-e2ee-bootstrap "ematrix-e2ee")
(declare-function ematrix-e2ee-verify "ematrix-e2ee")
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
                                     (lambda () (call-interactively #'ematrix-e2ee-verify)))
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

(defun ematrix-account--refresh-buffers (session)
  "Refresh the account buffers of SESSION."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'ematrix-account-mode)
                 (eq ematrix-account--session session))
        (ematrix-account-refresh)))))

(provide 'ematrix-account)

;;; ematrix-account.el ends here
