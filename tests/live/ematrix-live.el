;;; ematrix-live.el --- End-to-end test against a real homeserver  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Run by scripts/live-test, which starts the homeserver and gives this
;; the proxy binary and config, and the homeserver's URL, in the
;; environment.  Two accounts connect through the proxy; Alice makes an
;; encrypted room and invites Bob, who joins; each sends a message the
;; other must receive decrypted.  Exits non-zero on failure.

;;; Code:

(require 'ematrix)
(require 'ematrix-recovery)

(when (getenv "EMATRIX_LIVE_TRACE")
  ;; Each sliding sync response: its position, and per room, how many
  ;; timeline events and whether it is new to the connection.
  (advice-add 'ematrix-sss--callback :before
              (lambda (session data)
                (message "TRACE %s pos=%s lists=%S rooms=%S"
                         (ematrix-user-id (ematrix-session-user session))
                         (alist-get 'pos data)
                         (alist-get 'lists data)
                         (mapcar (pcase-lambda (`(,id . ,room))
                                   (list id (length (alist-get 'timeline room))
                                         (alist-get 'initial room)
                                         (alist-get 'membership room)))
                                 (alist-get 'rooms data))))))

(defun ematrix-live--wait (what seconds predicate)
  "Wait up to SECONDS for PREDICATE to return non-nil; return it, or fail with WHAT."
  (let ((deadline (+ (float-time) seconds))
        value)
    (while (not (setq value (funcall predicate)))
      (when (> (float-time) deadline)
        (error "Timed out waiting for %s" what))
      (accept-process-output nil 0.1))
    (message "LIVE: %s" what)
    value))

(defun ematrix-live--session (user-id)
  "Return the connected session of USER-ID."
  (alist-get user-id ematrix-sessions nil nil #'equal))

(defun ematrix-live--connect (user)
  "Connect USER (a localpart) and wait for the initial sync; return the session."
  (let ((user-id (format "@%s:localhost" user)))
    (ematrix-connect :user-id user-id :password (concat user "pw")
                     :uri-prefix (getenv "EMATRIX_LIVE_HOMESERVER"))
    (ematrix-live--wait (format "%s's initial sync" user) 120
                        (lambda ()
                          (when-let* ((session (ematrix-live--session user-id)))
                            (and (ematrix-session-has-synced-p session) session))))))

(defun ematrix-live--request (session endpoint method data)
  "Make a METHOD request to v3 ENDPOINT on SESSION with DATA; return the response."
  (let (response failed)
    (ematrix-api session endpoint :version "v3" :method method
      :data (json-encode data)
      :then (lambda (body) (setf response (or body t)))
      :else (lambda (error) (setf failed error)))
    (ematrix-live--wait (format "%s %s" method endpoint) 60
                        (lambda ()
                          (when failed (error "Request failed: %S" failed))
                          response))))

(defun ematrix-live--received (session room-id body)
  "Return the event in SESSION's ROOM-ID with BODY, if it came decrypted."
  (when-let* ((room (cl-find room-id (ematrix-session-rooms session)
                             :key #'ematrix-room-id :test #'equal)))
    (cl-find-if (lambda (event)
                  (and (equal body (alist-get 'body (ematrix-event-content event)))
                       (ematrix--came-encrypted-p event)))
                (ematrix-room-timeline room))))

(defun ematrix-live-run ()
  "Run the end-to-end test; exit 0 if it passes."
  (setq ematrix-e2ee-program (getenv "EMATRIX_E2EE_PROGRAM")
        ematrix-e2ee-config-file (getenv "EMATRIX_LIVE_PROXY_CONFIG")
        ematrix-e2ee-auto-install nil
        ematrix-save-sessions nil
        ematrix-after-initial-sync-hook nil
        ematrix-sync-callback-hook '(ematrix--update-room-buffers ematrix--auto-sync)
        ematrix-notify-dbus-p nil
        ematrix-room-avatars nil)
  (condition-case err
      (let* ((alice (ematrix-live--connect "alice"))
             (bob (ematrix-live--connect "bob"))
             (room-id nil))
        (message "LIVE: sync protocols: alice %s, bob %s"
                 (type-of (ematrix-session-sync-protocol alice))
                 (type-of (ematrix-session-sync-protocol bob)))
        (unless (ematrix-sss-p (ematrix-session-sync-protocol alice))
          (error "Alice does not use sliding sync"))
        (setf room-id
              (alist-get 'room_id
                         (ematrix-live--request
                          alice "createRoom" 'post
                          `((name . "Live test")
                            (invite . ["@bob:localhost"])
                            (initial_state
                             . [((type . "m.room.encryption") (state_key . "")
                                 (content (algorithm . "m.megolm.v1.aes-sha2")))])))))
        (ematrix-live--wait "Bob is invited" 60
                            (lambda ()
                              (cl-find-if (lambda (room)
                                            (and (equal room-id (ematrix-room-id room))
                                                 (eq 'invite (ematrix-room-status room))))
                                          (ematrix-session-rooms bob))))
        ;; As ematrix joins (an empty body), not a JSON null, which Tuwunel refuses.
        (let ((ematrix-room-join-view-buffer nil))
          (ematrix-room-join room-id bob))
        (ematrix-live--wait "Bob has joined, in his sync" 60
                            (lambda ()
                              (cl-find-if (lambda (room)
                                            (and (equal room-id (ematrix-room-id room))
                                                 (eq 'join (ematrix-room-status room))))
                                          (ematrix-session-rooms bob))))
        (ematrix-live--request alice (format "rooms/%s/send/m.room.message/live1"
                                             (url-hexify-string room-id))
                               'put '((msgtype . "m.text") (body . "hello, Bob")))
        (ematrix-live--wait "Bob received Alice's message, decrypted" 60
                            (lambda () (ematrix-live--received bob room-id "hello, Bob")))
        (ematrix-live--request bob (format "rooms/%s/send/m.room.message/live2"
                                           (url-hexify-string room-id))
                               'put '((msgtype . "m.text") (body . "hello, Alice")))
        (ematrix-live--wait "Alice received Bob's message, decrypted" 60
                            (lambda () (ematrix-live--received alice room-id "hello, Alice")))
        ;; Recovery on a real homeserver: cross-signing (Synapse asks for
        ;; the password, or not, for a first upload), a key backup, secret
        ;; storage.
        (let ((answer (ematrix-recovery--request 'post "recovery/enable" "@alice:localhost")))
          (when (eql 401 (car answer))
            (message "LIVE: the homeserver asks for the password")
            (setf answer (ematrix-recovery--request
                          'post "recovery/enable" "@alice:localhost"
                          `((auth (type . "m.login.password")
                                  (identifier (type . "m.id.user") (user . "@alice:localhost"))
                                  (password . "alicepw")
                                  (session . ,(alist-get 'session (cdr answer))))))))
          (unless (eql 200 (car answer))
            (error "Recovery not set up: %S" answer))
          (message "LIVE: recovery set up (backup %s)" (alist-get 'backup_version (cdr answer))))
        (let ((state (ematrix-recovery-state "@alice:localhost")))
          (unless (and (alist-get 'identity state) (alist-get 'private_keys state)
                       (alist-get 'secret_storage state) (alist-get 'backup_key state))
            (error "Recovery state: %S" state))
          (message "LIVE: recovery state is complete"))
        ;; Alice's room key goes to the backup.
        (ematrix-live--request alice (format "rooms/%s/send/m.room.message/live3"
                                             (url-hexify-string room-id))
                               'put '((msgtype . "m.text") (body . "backed up")))
        (ematrix-live--wait "Alice's room keys are backed up" 30
                            (lambda ()
                              (let ((count nil))
                                (ematrix-api alice "room_keys/version" :version "v3"
                                  :then (lambda (data) (setf count (alist-get 'count data))))
                                (sleep-for 0.5)
                                (and count (> count 0)))))
        (pcase (ematrix-recovery--request 'post "recovery/disable" "@alice:localhost")
          (`(200 . ,_) (message "LIVE: recovery turned off"))
          (answer (error "Recovery not turned off: %S" answer)))
        (ematrix-disconnect (list alice bob))
        (message "LIVE: PASSED")
        (kill-emacs 0))
    (error (message "LIVE: FAILED: %S" err)
           ;; What each account has of its rooms: whether an event came at all,
           ;; and whether decrypted.
           (pcase-dolist (`(,id . ,session) ematrix-sessions)
             (dolist (room (ematrix-session-rooms session))
               (message "LIVE: %s in %s (%s): %s" id (ematrix-room-id room) (ematrix-room-status room)
                        (mapconcat (lambda (event)
                                     (format "%s%s" (ematrix-event-type event)
                                             (if-let* ((body (alist-get 'body (ematrix-event-content event))))
                                                 (format "[%s]" (truncate-string-to-width body 30))
                                               "")))
                                   (seq-take (ematrix-room-timeline room) 8) ", "))))
           (with-current-buffer (get-buffer-create "*ematrix-e2ee*")
             (message "LIVE: proxy log tail:\n%s"
                      (buffer-substring (max (point-min) (- (point-max) 4000)) (point-max))))
           (kill-emacs 1))))

(provide 'ematrix-live)

;;; ematrix-live.el ends here
