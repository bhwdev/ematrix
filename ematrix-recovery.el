;;; ematrix-recovery.el --- Recovery: cross-signing, key backup, recovery key  -*- lexical-binding: t; -*-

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

;; Recovery is what lets a user's other and future devices read their
;; encrypted history: cross-signing (which says which devices are the
;; user's), a key backup of the room keys, and a recovery key opening
;; both (in secret storage).  The E2EE proxy does the cryptography.
;;
;; `ematrix-recovery-enable' sets it up (creating cross-signing if the
;; account has none, asking for the password if the homeserver asks), or
;; replaces the recovery key; it shows the new key, to be kept somewhere
;; safe.  `ematrix-recovery-restore' joins it with the recovery key, as a
;; new device does.  `ematrix-recovery-disable' turns the key backup off.
;; Replacing a recovery key or a backup, and turning recovery off, ask
;; for a word to be typed, as these cannot be undone.
;;
;; After the first sync, an account without cross-signing is offered to
;; set recovery up, once (`ematrix-recovery-offer'); the room list shows
;; a row for accounts whose device is not verified.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'plz)

(require 'ematrix-lib)
(require 'ematrix-structs)

(defvar ematrix-e2ee--url)
(defvar ematrix-e2ee--token-file)
(defvar ematrix-sessions)
(declare-function ematrix-e2ee--admin-token "ematrix-e2ee")
(declare-function ematrix-e2ee-bootstrap "ematrix-e2ee")
(declare-function ematrix-verify "ematrix-verify")

(defcustom ematrix-recovery-offer t
  "Whether to offer to set recovery up for accounts without cross-signing.
Once per account and Emacs session, after its first sync."
  :type 'boolean
  :group 'ematrix)

(defvar ematrix-recovery--untrusted nil
  "Accounts whose device is not verified: an alist of user IDs to their state.
The state is `no-identity' (the account has no cross-signing) or
`unverified' (it has, but this device does not hold its keys).")

(defvar ematrix-recovery--offered nil
  "User IDs that have been offered to set recovery up.")

;;;; Talking to the proxy

(defun ematrix-recovery--request (method path user-id &optional data)
  "Make a METHOD request to the proxy's admin PATH about USER-ID's account.
DATA is an alist sent as JSON (with the user ID).  Return (STATUS
. BODY), BODY parsed; errors with no answer are signaled."
  (let* ((token (or (ematrix-e2ee--admin-token)
                    (user-error "Ematrix: Cannot read the E2EE proxy's admin token (%s)"
                                ematrix-e2ee--token-file)))
         (url (concat ematrix-e2ee--url "/_ematrix/" path
                      (if (eq method 'get)
                          (concat "?user_id=" (url-hexify-string user-id))
                        ""))))
    (cl-flet ((parse (body)
                (ignore-errors (json-parse-string body :object-type 'alist
                                                  :false-object nil :null-object nil))))
      (condition-case err
          (let ((response (plz method url
                            :headers `(("Authorization" . ,(concat "Bearer " token))
                                       ("Content-Type" . "application/json"))
                            :body (unless (eq method 'get)
                                    (json-encode (cons (cons 'user_id user-id) data)))
                            :as 'response :connect-timeout 5 :timeout 60 :noquery t)))
            (cons (plz-response-status response) (parse (plz-response-body response))))
        (plz-error
         (if-let* ((response (plz-error-response (caddr err))))
             (cons (plz-response-status response) (parse (plz-response-body response)))
           (signal (car err) (cdr err))))))))

(defun ematrix-recovery-state (user-id)
  "Return what USER-ID's account and device have of recovery (an alist).
See the proxy's GET /_ematrix/recovery."
  (pcase (ematrix-recovery--request 'get "recovery" user-id)
    (`(200 . ,state) state)
    (`(,_ . ,body) (user-error "Ematrix: %s" (or (alist-get 'error body) "The proxy did not say")))))

(defun ematrix-recovery--confirm (word prompt)
  "Ask the user to type WORD after PROMPT; return non-nil if they did."
  (let ((answer (read-string (format "%s  Type %s to go on: " prompt word))))
    (or (equal answer word)
        (progn (message "Ematrix: Not done (%s was not typed)" word) nil))))

;;;; Commands

(defun ematrix-recovery--read-user-id ()
  "Return the user ID of a connected account, asking if there are several."
  (let ((ids (mapcar #'car ematrix-sessions)))
    (cond ((null ids) (user-error "Ematrix: Not connected"))
          ((null (cdr ids)) (car ids))
          (t (completing-read "Account: " ids nil t)))))

;;;###autoload
(defun ematrix-recovery-enable (user-id)
  "Set up recovery for USER-ID's account, or replace its recovery key.
Cross-signing is created if the account has none (the homeserver may
ask for the password), a key backup if there is none (or if the
account's cannot be read here, and the user agrees to replace it),
and a new recovery key, shown to be kept safe: with it, a new device
reads the history (see `ematrix-recovery-restore')."
  (interactive (list (ematrix-recovery--read-user-id)))
  (let ((state (ematrix-recovery-state user-id)))
    (when (and (alist-get 'identity state) (not (alist-get 'private_keys state)))
      (user-error "Ematrix: This device does not hold %s's cross-signing keys: verify it \
from another device (M-x ematrix-verify), or use the recovery key (M-x ematrix-recovery-restore)"
                  user-id))
    (when (or (not (alist-get 'secret_storage state))
              (ematrix-recovery--confirm
               "REPLACE" "The account has a recovery key: a new one replaces it (the old one will open nothing)."))
      (ematrix-recovery--enable user-id nil nil))))

(defun ematrix-recovery--enable (user-id auth reset-backup)
  "Ask the proxy to set recovery up for USER-ID, with AUTH and RESET-BACKUP.
Asks for the password, or to replace the backup, if need be."
  (pcase (ematrix-recovery--request 'post "recovery/enable" user-id
                                    `((auth . ,auth) (reset_backup . ,(if reset-backup t :json-false))))
    (`(200 . ,report)
     (setf (alist-get user-id ematrix-recovery--untrusted nil 'remove #'equal) nil)
     (ematrix-recovery--show-key user-id report))
    ((and `(401 . ,answer) (guard (alist-get 'flows answer)))
     (when auth
       (message "Ematrix: The homeserver did not take the password")
       (sit-for 1))
     (let ((password (read-passwd (format "Password for %s (to set up cross-signing): " user-id))))
       (unwind-protect
           (ematrix-recovery--enable
            user-id
            `((type . "m.login.password")
              (identifier (type . "m.id.user") (user . ,user-id))
              (password . ,password)
              (session . ,(alist-get 'session answer)))
            reset-backup)
         (clear-string password))))
    ((and `(409 . ,answer)
          (guard (string-match-p "reset the backup" (or (alist-get 'error answer) ""))))
     (when (ematrix-recovery--confirm
            "RESET"
            (concat (alist-get 'error answer) "\n\nMake a new key backup?"))
       (ematrix-recovery--enable user-id auth t)))
    (`(,_ . ,answer)
     (user-error "Ematrix: Recovery not set up: %s"
                 (or (alist-get 'error answer) "the proxy did not say why")))))

(defun ematrix-recovery--show-key (user-id report)
  "Show the recovery key of REPORT, for USER-ID, until the user says it is kept."
  (let ((key (alist-get 'recovery_key report))
        (buffer (get-buffer-create "*Ematrix recovery key*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (insert (propertize (format "Recovery key of %s\n\n" user-id) 'face 'bold)
                "  " (propertize key 'face '(:inherit fixed-pitch :weight bold)) "\n\n"
                "Keep it somewhere safe, away from this computer (a password manager, or on paper).\n"
                "With it, a new device reads your encrypted history: M-x ematrix-recovery-restore.\n"
                "Without it, a lost device's history is lost.\n\n"
                (if (eq t (alist-get 'created_cross_signing report))
                    "Cross-signing was set up.\n" "")
                (format "Key backup: version %s%s.\n" (alist-get 'backup_version report)
                        (if (eq t (alist-get 'created_backup report)) " (new)" "")))))
    (pop-to-buffer buffer)
    (unwind-protect
        (cl-loop with last = (car (last (split-string key)))
                 for answer = (read-string
                               (format "Type the recovery key's last group (%d characters) once you have kept it: "
                                       (length last)))
                 until (equal answer last)
                 do (message "That is not it") (sit-for 1))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)))
      (kill-buffer buffer))
    (message "Ematrix: Recovery is set up for %s" user-id)))

;;;###autoload
(defun ematrix-recovery-disable (user-id)
  "Turn recovery off for USER-ID's account, after a typed confirmation.
The key backup is deleted and room keys are backed up no more; the
recovery key opens nothing.  Cross-signing stays."
  (interactive (list (ematrix-recovery--read-user-id)))
  (when (ematrix-recovery--confirm
         "DISABLE"
         (format "Turning recovery off deletes %s's key backup: devices set up later will not read \
the history." user-id))
    (pcase (ematrix-recovery--request 'post "recovery/disable" user-id)
      (`(200 . ,answer)
       (message "Ematrix: Recovery turned off%s"
                (if-let* ((version (alist-get 'deleted_backup answer)))
                    (format " (key backup %s deleted)" version)
                  "")))
      (`(,_ . ,answer)
       (user-error "Ematrix: Recovery not turned off: %s"
                   (or (alist-get 'error answer) "the proxy did not say why"))))))

;;;###autoload
(defun ematrix-recovery-restore (user-id)
  "Join USER-ID's encrypted identity and history with the recovery key.
See `ematrix-e2ee-bootstrap'."
  (interactive (list (ematrix-recovery--read-user-id)))
  (setf (alist-get user-id ematrix-recovery--untrusted nil 'remove #'equal) nil)
  (ematrix-e2ee-bootstrap user-id))

;;;; Offering, and telling

(defun ematrix-recovery-check (session)
  "Note whether SESSION's device is verified; offer to set recovery up, once.
Called after its first sync (see `ematrix-e2ee--bootstrap-hint')."
  (let ((user-id (ematrix-user-id (ematrix-session-user session))))
    (with-demoted-errors "Ematrix: Could not check recovery: %S"
      (let* ((state (ematrix-recovery-state user-id))
             (untrusted (cond ((not (alist-get 'identity state)) 'no-identity)
                              ((not (alist-get 'private_keys state)) 'unverified))))
        (setf (alist-get user-id ematrix-recovery--untrusted nil 'remove #'equal) untrusted)
        (ematrix-recovery--refresh-room-list)
        (when (eq untrusted 'unverified)
          (message "Ematrix: %s's device is not verified: M-x ematrix-verify (with another \
device), or M-x ematrix-recovery-restore (with the recovery key)" user-id))
        (when (and (eq untrusted 'no-identity) ematrix-recovery-offer
                   (not (member user-id ematrix-recovery--offered)))
          (push user-id ematrix-recovery--offered)
          (when (y-or-n-p (format "%s has no encryption identity yet: set up recovery now \
(so that other devices can read its encrypted messages)? " user-id))
            (ematrix-recovery-enable user-id)))))))

(declare-function ematrix-room-list-revert "ematrix-room-list")

(defun ematrix-recovery--refresh-room-list ()
  "Show the room list again, if it is shown, for its verification rows."
  (when-let* ((buffer (get-buffer "*Ematrix Room List*"))
              ((get-buffer-window buffer t)))
    (ignore-errors (ematrix-room-list-revert))))

(defun ematrix-recovery-room-list-rows ()
  "Return the room list's rows for accounts whose device is not verified."
  (mapconcat
   (pcase-lambda (`(,user-id . ,state))
     (concat (propertize (format "⚠ Verify %s: " user-id) 'face 'warning)
             (pcase state
               ('no-identity
                (concat "no encryption identity yet "
                        (ematrix--button-buttonize
                         "[Set up recovery]" (lambda (_) (ematrix-recovery-enable user-id)))))
               (_
                (concat "this device is not verified "
                        (ematrix--button-buttonize
                         "[With another device]"
                         (lambda (_) (ematrix-verify (alist-get user-id ematrix-sessions nil nil #'equal))))
                        " "
                        (ematrix--button-buttonize
                         "[With the recovery key]" (lambda (_) (ematrix-recovery-restore user-id))))))
             "\n"))
   (cl-remove-if-not (lambda (entry) (alist-get (car entry) ematrix-sessions nil nil #'equal))
                     ematrix-recovery--untrusted)
   ""))

(provide 'ematrix-recovery)

;;; ematrix-recovery.el ends here
