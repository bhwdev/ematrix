;;; ematrix-notify-tests.el --- Tests for notifications  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-notify)

(defmacro ematrix-notify-tests--with-environment (&rest body)
  "Evaluate BODY with `session', `room', `event' bound, and `sent' and `closed'.
Desktop notifications are stubbed: `sent' records the backend used
for each (`notifications' or `alert'), `closed' the IDs closed."
  (declare (indent 0) (debug t))
  `(let* ((ematrix-notify-dbus-p t)
          (ematrix-notify-backend 'notifications)
          (ematrix-notify-skip-when-visible t)
          (ematrix-notify-respect-mute t)
          (ematrix-notify-log-predicates nil)
          (ematrix-notify-mention-predicates nil)
          (ematrix-notify-mark-frame-urgent-predicates nil)
          (ematrix-notify-notification-predicates (list (lambda (&rest _) t)))
          (me (make-ematrix-user :id "@me:example.org"))
          (them (make-ematrix-user :id "@them:example.org" :displayname "Them"))
          (session (make-ematrix-session :user me :has-synced-p t
                                         :events (make-hash-table :test #'equal)))
          (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
          (event (make-ematrix-event :id "$e" :type "m.room.message" :sender them
                                     :content '((msgtype . "m.text") (body . "hi"))))
          (sent nil)
          (closed nil)
          (next-id 0))
     (ignore event)
     (cl-letf (((symbol-function 'notifications-notify)
                (lambda (&rest _) (push 'notifications sent) (cl-incf next-id)))
               ((symbol-function 'notifications-close-notification)
                (lambda (id) (push id closed)))
               ((symbol-function 'ematrix-notify--room-visible-p) (lambda (_) nil)))
       ,@body)))

(ert-deftest ematrix-notify-sends-and-records-id ()
  (ematrix-notify-tests--with-environment
    (ematrix-notify event room session)
    (should (equal sent '(notifications)))
    (should (equal (alist-get 'notification-ids (ematrix-room-local room)) '(1)))))

(ert-deftest ematrix-notify-skips-visible-room ()
  (ematrix-notify-tests--with-environment
    (cl-letf (((symbol-function 'ematrix-notify--room-visible-p) (lambda (_) t)))
      (ematrix-notify event room session)
      (should-not sent)
      (let ((ematrix-notify-skip-when-visible nil))
        (ematrix-notify event room session)
        (should (equal sent '(notifications)))))))

(ert-deftest ematrix-notify-room-visible-p-needs-focus ()
  (let ((room (make-ematrix-room :id "!r:example.org")))
    (with-temp-buffer
      (should-not (ematrix-notify--room-visible-p room))
      (setf (alist-get 'buffer (ematrix-room-local room)) (current-buffer))
      (cl-letf (((symbol-function 'get-buffer-window-list) (lambda (&rest _) '(a-window)))
                ((symbol-function 'window-frame) (lambda (_) 'a-frame))
                ((symbol-function 'frame-focus-state) (lambda (_) t)))
        (should (ematrix-notify--room-visible-p room))
        (cl-letf (((symbol-function 'frame-focus-state) (lambda (_) nil)))
          (should-not (ematrix-notify--room-visible-p room)))))))

(ert-deftest ematrix-notify-alert-backend ()
  (ematrix-notify-tests--with-environment
    (let ((ematrix-notify-backend 'alert)
          (ematrix-notify-dbus-p nil)
          (alerts nil))
      (cl-letf (((symbol-function 'require)
                 (let ((require (symbol-function 'require)))
                   (lambda (feature &rest args)
                     (or (eq feature 'alert) (apply require feature args)))))
                ((symbol-function 'alert)
                 (lambda (message &rest args) (push (cons message args) alerts))))
        (ematrix-notify event room session))
      (should-not sent)
      (should (equal "hi" (caar alerts)))
      (should (equal "Them in Room" (plist-get (cdar alerts) :title))))))

(ert-deftest ematrix-notify-respects-mute ()
  (ematrix-notify-tests--with-environment
    (cl-letf (((symbol-function 'ematrix-room-notification-state) (lambda (&rest _) 'none)))
      (ematrix-notify event room session)
      (should-not sent))
    (cl-letf (((symbol-function 'ematrix-room-notification-state)
               (lambda (&rest _) 'mentions-and-keywords)))
      (ematrix-notify event room session)
      (should-not sent)
      ;; Mentioning the user (intentional mentions).
      (ematrix-notify (make-ematrix-event :id "$m" :type "m.room.message" :sender them
                                          :content '((msgtype . "m.text") (body . "hey me")
                                                     (m.mentions (user_ids . ["@me:example.org"]))))
                      room session)
      (should (equal sent '(notifications))))
    (let ((ematrix-notify-respect-mute nil))
      (cl-letf (((symbol-function 'ematrix-room-notification-state) (lambda (&rest _) 'none)))
        (ematrix-notify event room session)
        (should (= 2 (length sent)))))))

(ert-deftest ematrix-notify-own-receipt-closes-notifications ()
  (ematrix-notify-tests--with-environment
    (ematrix-notify event room session)
    (ematrix-notify event room session)
    ;; Someone else's receipt: nothing closed.
    (ematrix--process-event
     (make-ematrix-event :type "m.receipt"
                         :content '(($e (m.read (@them:example.org (ts . 1))))))
     room session)
    (should-not closed)
    ;; The user's own (private) receipt, e.g. from another device.
    (ematrix--process-event
     (make-ematrix-event :type "m.receipt"
                         :content '(($e (m.read.private (@me:example.org (ts . 2))))))
     room session)
    (should (equal (sort closed #'<) '(1 2)))
    (should-not (alist-get 'notification-ids (ematrix-room-local room)))))

(ert-deftest ematrix-mode-line-segment ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (ematrix-sessions (list (cons "@me:example.org" session)))
         (ematrix-syncs nil)
         (ematrix--sync-health (make-hash-table :test #'eq))
         (ematrix-mode-line-string nil))
    (setf (ematrix-session-rooms session)
          (list (make-ematrix-room :id "!a" :status 'join
                                   :unread-notifications '((notification_count . 3)
                                                           (highlight_count . 1)))
                (make-ematrix-room :id "!b" :status 'join
                                   :unread-notifications '((notification_count . 2)))
                (make-ematrix-room :id "!c" :status 'join :unread-notifications nil)
                ;; Left rooms do not count.
                (make-ematrix-room :id "!d" :status 'leave
                                   :unread-notifications '((notification_count . 9)))))
    (ematrix-mode-line--update)
    (should (equal "MX[5/2] !1" (substring-no-properties ematrix-mode-line-string)))
    ;; A sync failing, and none listening: the account is down.
    (ematrix--sync-failed session "timed out")
    (ematrix-mode-line--update)
    (should (equal "MX[5/2] !1 ⚠1" (substring-no-properties ematrix-mode-line-string)))
    (ematrix--sync-succeeded session)
    (dolist (room (ematrix-session-rooms session))
      (setf (ematrix-room-unread-notifications room) nil))
    (ematrix-mode-line--update)
    (should-not ematrix-mode-line-string)))

(provide 'ematrix-notify-tests)

;;; ematrix-notify-tests.el ends here
