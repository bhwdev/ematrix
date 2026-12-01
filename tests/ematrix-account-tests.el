;;; ematrix-account-tests.el --- Tests for the account page  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-account-deleting-a-device-asks-for-the-password ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (requests nil)
         (done nil))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'read-passwd) (lambda (_) "secret"))
              ((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest args)
                 (push (cons endpoint (json-parse-string (plist-get args :data) :object-type 'alist))
                       requests)
                 (if (= 1 (length requests))
                     ;; The homeserver asks for authentication first.
                     (funcall (plist-get args :else)
                              (make-plz-error
                               :response (make-plz-response
                                          :status 401
                                          :body "{\"flows\": [{\"stages\": [\"m.login.password\"]}], \"session\": \"uia1\"}")))
                   (funcall (plist-get args :then) nil))))
              ((symbol-function 'ematrix-account--refresh-buffers) (lambda (_) (setf done t))))
      (ematrix-delete-device session "OLDDEVICE"))
    (should done)
    (pcase-let ((`((,endpoint . ,second) (,_ . ,first)) requests))
      (should (equal "devices/OLDDEVICE" endpoint))
      (should (equal '() first))
      (should (equal "m.login.password" (map-nested-elt second '(auth type))))
      (should (equal "@me:example.org" (map-nested-elt second '(auth identifier user))))
      (should (equal "secret" (map-nested-elt second '(auth password))))
      (should (equal "uia1" (map-nested-elt second '(auth session)))))))

(defmacro ematrix-account-tests--with-accounts (&rest body)
  "Evaluate BODY with a connected `session' and a saved `saved', and these stubbed:
`ematrix-api' (calling `api-answer' with its args), the proxy's admin
API (recording requests in `admin'), disconnecting (in `disconnected')."
  (declare (indent 0) (debug t))
  `(let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                         :device-id "MYDEVICE"
                                         :server (make-ematrix-server :uri-prefix "https://hs")))
          (saved (make-ematrix-session :user (make-ematrix-user :id "@old:example.org")
                                       :device-id "OLDDEVICE"
                                       :server (make-ematrix-server :uri-prefix "https://hs")))
          (ematrix-sessions (list (cons "@me:example.org" session)))
          (ematrix--saved-sessions (list (cons "@old:example.org" saved)))
          (ematrix--saved-sessions-loaded-p t)
          (ematrix-save-sessions nil)
          (inhibit-message t)
          (admin nil)
          (disconnected nil)
          (api-answer (lambda (args) (funcall (plist-get args :then) nil))))
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
               ((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args)
                  (should (equal "logout" endpoint))
                  (funcall api-answer args)))
               ((symbol-function 'ematrix-e2ee--admin-request)
                (lambda (method path &optional data) (push (list method path data) admin)))
               ((symbol-function 'ematrix-e2ee-prepare-session) #'ignore)
               ((symbol-function 'ematrix-disconnect)
                (lambda (sessions)
                  (push sessions disconnected)
                  (dolist (session sessions)
                    (let ((id (ematrix-user-id (ematrix-session-user session))))
                      (setf (alist-get id ematrix-sessions nil 'remove #'equal) nil
                            (alist-get id ematrix--saved-sessions nil nil #'equal) session))))))
       ,@body)))

(ert-deftest ematrix-forget-connected-account ()
  (ematrix-account-tests--with-accounts
    (ematrix-forget-account "@me:example.org")
    (should (equal disconnected (list (list session))))
    (should-not (alist-get "@me:example.org" ematrix-sessions nil nil #'equal))
    (should-not (alist-get "@me:example.org" ematrix--saved-sessions nil nil #'equal))
    (should (equal admin '((post "forget" ((user_id . "@me:example.org")
                                           (device_id . "MYDEVICE"))))))
    ;; The other account stays.
    (should (alist-get "@old:example.org" ematrix--saved-sessions nil nil #'equal))))

(ert-deftest ematrix-forget-saved-account-whose-token-is-dead ()
  (ematrix-account-tests--with-accounts
    (setf api-answer (lambda (args)
                       (funcall (plist-get args :else)
                                (make-plz-error :response (make-plz-response :status 401 :body "{}")))))
    ;; No confirmation is asked for: a 401 means it is logged out already.
    (cl-letf (((symbol-function 'yes-or-no-p)
               (let ((asked 0))
                 (lambda (_) (cl-incf asked) (= asked 1)))))
      (ematrix-forget-account "@old:example.org"))
    (should-not disconnected)
    (should-not ematrix--saved-sessions)
    (should (equal "OLDDEVICE" (alist-get 'device_id (nth 2 (car admin)))))))

(ert-deftest ematrix-forget-account-kept-when-logout-fails ()
  (ematrix-account-tests--with-accounts
    (setf api-answer (lambda (args)
                       (funcall (plist-get args :else)
                                (make-plz-error :response (make-plz-response :status 500 :body "{}")))))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (let ((asked 0))
                 ;; Yes to forgetting, no to forgetting anyway.
                 (lambda (_) (cl-incf asked) (= asked 1)))))
      (ematrix-forget-account "@me:example.org"))
    (should-not disconnected)
    (should-not admin)
    (should (alist-get "@me:example.org" ematrix-sessions nil nil #'equal))))

(ert-deftest ematrix-sync-health-is-recorded ()
  (let ((session (make-ematrix-session)))
    (ematrix--sync-failed session "timed out")
    (ematrix--sync-failed session "failed")
    (let ((health (gethash session ematrix--sync-health)))
      (should (= 2 (plist-get health :failures)))
      (should (equal "failed" (plist-get health :reason)))
      (should-not (plist-get health :ok)))
    (ematrix--sync-succeeded session)
    (let ((health (gethash session ematrix--sync-health)))
      (should (= 0 (plist-get health :failures)))
      (should (plist-get health :ok))
      ;; The last failure is still told.
      (should (equal "failed" (plist-get health :reason))))))

(ert-deftest ematrix-health-view ()
  (ematrix-account-tests--with-accounts
    (setf (ematrix-session-sync-protocol session) 'v3)
    (ematrix--sync-succeeded session)
    (ematrix--sync-failed session "timed out")
    (puthash session 2 ematrix--sync-retry-delays)
    (cl-letf (((symbol-function 'ematrix-e2ee--admin-request)
               (lambda (&rest _)
                 '((version . "0.1.0") (homeservers . ["https://hs"]) (uptime_secs . 65)
                   (refused . [((user_id . "@x:hs") (device_id . "D") (detail . "keys differ"))]))))
              ((symbol-function 'pop-to-buffer) #'set-buffer)
              ((symbol-function 'run-at-time) #'ignore))
      (let ((ematrix-e2ee--url "http://127.0.0.1:1"))
        (ematrix-health)
        (unwind-protect
            (let ((text (buffer-string)))
              (should (string-match-p "E2EE proxy: running at http://127.0.0.1:1, version 0.1.0" text))
              (should (string-match-p "Refused: @x:hs (device D): keys differ" text))
              (should (string-match-p "@me:example.org on https://hs, device MYDEVICE" text))
              (should (string-match-p "Sync: /v3/sync, retrying (failed 1 times)" text))
              (should (string-match-p "Last successful sync: [0-9]+ s ago" text))
              (should (string-match-p "Last failure: [0-9]+ s ago (timed out)" text))
              (should (string-match-p "Saved, not connected\n  @old:example.org \\[Connect\\]" text)))
          (kill-buffer))))))

(defvar ematrix-test--hook nil
  "A hook for testing.")

(ert-deftest ematrix-sync-hook-errors-do-not-stop-syncing ()
  "A failing function after a sync does not keep the others (syncing again) from running."
  (let* ((ran nil)
         (inhibit-message t)
         ;; Not debugging: with it, `with-demoted-errors' calls the debugger,
         ;; which ERT before Emacs 30 sets, as it does `debug-on-error'.
         (debug-on-error nil)
         (ematrix-test--hook (list (lambda (_) (push 'first ran))
                                   (lambda (_) (error "Broken"))
                                   (lambda (_) (push 'sync-again ran)))))
    (ematrix--run-sync-hook 'ematrix-test--hook (make-ematrix-session))
    (should (equal '(sync-again first) ran))))

(ert-deftest ematrix-hook-defaults-are-defined ()
  "The functions the hooks name by default are defined, from a source tree too."
  (dolist (hook '(ematrix-sync-callback-hook ematrix-after-initial-sync-hook ematrix-room-view-hook))
    (dolist (function (default-value hook))
      (should (fboundp function)))))

(provide 'ematrix-account-tests)

;;; ematrix-account-tests.el ends here
