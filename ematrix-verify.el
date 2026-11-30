;;; ematrix-verify.el --- Device verification  -*- lexical-binding: t; -*-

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

;; Emoji (SAS) verification of the user's devices, in a buffer:
;; `ematrix-verify' shows the verification requests of an account (from
;; its other devices, e.g. Element: Settings → Sessions → Verify), or
;; with a prefix starts one with a device; when both devices show their
;; emoji, it asks whether they match.  The E2EE proxy does the
;; cryptography (through its admin API); this buffer follows it.

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'ematrix-lib)
(require 'ematrix-structs)

(declare-function ematrix-e2ee--admin-request "ematrix-e2ee")

(defvar-local ematrix-verify--session nil
  "The session a verification buffer is about.")

(defvar-local ematrix-verify--timer nil
  "Timer refreshing a verification buffer.")

(defvar ematrix-verify-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'ematrix-verify-refresh)
    (define-key map (kbd "TAB") #'forward-button)
    (define-key map (kbd "<backtab>") #'backward-button)
    map)
  "Keymap for `ematrix-verify-mode'.")

(define-derived-mode ematrix-verify-mode special-mode "Ematrix-Verify"
  "Major mode for verifying devices, made by `ematrix-verify'.
The buffer follows the verifications as they go on.")

;;;###autoload
(defun ematrix-verify (session &optional device-id)
  "Show SESSION's device verifications, to accept or follow them.
With DEVICE-ID (interactively, with prefix), start verifying that
device of the user's."
  (interactive (let ((session (ematrix-complete-session)))
                 (list session (when current-prefix-arg (read-string "Device ID: ")))))
  (when device-id
    (ematrix-verify--request session 'post "verify/start" `((device_id . ,device-id))))
  (let ((buffer (get-buffer-create
                 (format "*Ematrix verify: %s*" (ematrix-user-id (ematrix-session-user session))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ematrix-verify-mode)
        (ematrix-verify-mode))
      (setq-local ematrix-verify--session session)
      (unless (timerp ematrix-verify--timer)
        (setq-local ematrix-verify--timer
                    (run-at-time 1 1 #'ematrix-verify--tick buffer)))
      (add-hook 'kill-buffer-hook #'ematrix-verify--cancel-timer nil t))
    (pop-to-buffer buffer)
    (ematrix-verify-refresh)))

(defun ematrix-verify--cancel-timer ()
  "Stop refreshing the current verification buffer."
  (when (timerp ematrix-verify--timer)
    (cancel-timer ematrix-verify--timer)))

(defun ematrix-verify--tick (buffer)
  "Refresh BUFFER, or stop if it is gone."
  (if (buffer-live-p buffer)
      (with-current-buffer buffer
        (with-demoted-errors "Ematrix-verify: %S"
          (ematrix-verify-refresh)))
    (cancel-function-timers #'ematrix-verify--tick)))

(defun ematrix-verify--request (session method path &optional data)
  "Make a METHOD request to the proxy's PATH about SESSION's verifications.
DATA is an alist of more parameters.  Return the parsed response."
  (let* ((user-id (ematrix-user-id (ematrix-session-user session)))
         (params `((user_id . ,user-id) ,@data)))
    (if (eq method 'get)
        (ematrix-e2ee--admin-request
         'get (concat path "?" (url-build-query-string
                                (mapcar (pcase-lambda (`(,key . ,value))
                                          (list (symbol-name key) value))
                                        params))))
      (ematrix-e2ee--admin-request method path params))))

(defun ematrix-verify-refresh ()
  "Show the current state of the verifications."
  (interactive)
  (let* ((session ematrix-verify--session)
         (answer (ematrix-verify--request session 'get "verify"))
         (requests (append (alist-get 'requests answer) nil))
         (inhibit-read-only t)
         (point (point)))
    (erase-buffer)
    (insert (propertize (format "Verification of %s's devices\n\n"
                                (ematrix-user-id (ematrix-session-user session)))
                        'face 'bold))
    (if (null requests)
        (insert "No verification going on.  Start one on another device (in Element:
Settings → Sessions → this session → Verify), or here with
C-u M-x ematrix-verify.\n")
      (dolist (request requests)
        (ematrix-verify--insert-flow session request)))
    (goto-char (min point (point-max)))))

(defun ematrix-verify--button (label session flow action &optional data)
  "Return a button LABEL doing ACTION on SESSION's FLOW, with more DATA."
  (ematrix--button-buttonize
   (format "[%s]" label)
   (lambda (_)
     (ematrix-verify--request session 'post (format "verify/%s/%s" (url-hexify-string flow) action)
                              data)
     (ematrix-verify-refresh))))

(defun ematrix-verify--insert-flow (session request)
  "Insert the verification REQUEST of SESSION, with what can be done with it."
  (pcase-let* (((map ('flow_id flow) ('other_device device) stage sas) request)
               ((map emoji) sas))
    (insert (format "Device %s: " (or device "?")))
    (pcase stage
      ((or "incoming" "ready" "sas_incoming")
       (insert "wants to verify this device.  "
               (ematrix-verify--button "Accept" session flow "advance" '((start_sas . t)))
               " " (ematrix-verify--button "Cancel" session flow "cancel")))
      ("outgoing"
       (insert "waiting for the other device to accept.  "
               (ematrix-verify--button "Cancel" session flow "cancel")))
      ("key_exchange"
       (insert "exchanging keys..."))
      ("compare"
       (insert "do these emoji appear on the other device, in this order?\n\n")
       (let ((symbols (append (alist-get 'symbols emoji) nil))
             (descriptions (append (alist-get 'descriptions emoji) nil)))
         (insert "  " (mapconcat (lambda (symbol) (propertize symbol 'face '(:height 2.0)))
                                 symbols "   ")
                 "\n  " (mapconcat #'identity descriptions "  ") "\n\n  "))
       (insert (ematrix-verify--button "They match" session flow "confirm")
               " " (ematrix-verify--button "They do not match" session flow "mismatch")))
      ("confirmed"
       (insert "confirmed here; waiting for the other device to confirm."))
      ("done"
       (insert (propertize "✓ verified" 'face 'success)))
      ("cancelled"
       (insert (propertize (format "cancelled (%s)"
                                   (or (map-nested-elt request '(cancel_info reason))
                                       (map-nested-elt sas '(cancel_info reason))
                                       "no reason given"))
                           'face 'warning)))
      (_ (insert stage)))
    (insert "\n\n")))

(provide 'ematrix-verify)

;;; ematrix-verify.el ends here
