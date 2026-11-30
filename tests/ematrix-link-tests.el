;;; ematrix-link-tests.el --- Tests for matrix: URIs and matrix.to links  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-link)

(ert-deftest ematrix-link-parse-matrix-uris ()
  (let ((link (ematrix-link-parse "matrix:roomid/abc:example.org/e/ev1?via=example.org&via=other.org")))
    (should (equal "!abc:example.org" (ematrix-link-id link)))
    (should (equal "$ev1" (ematrix-link-event-id link)))
    (should (equal '("example.org" "other.org") (ematrix-link-via link))))
  (let ((link (ematrix-link-parse "matrix:r/room:example.org?action=join")))
    (should (equal "#room:example.org" (ematrix-link-id link)))
    (should (equal "join" (ematrix-link-action link)))
    (should-not (ematrix-link-event-id link)))
  (let ((link (ematrix-link-parse "matrix:u/alice:example.org?action=chat&account=%40me%3Aexample.org")))
    (should (equal "@alice:example.org" (ematrix-link-id link)))
    (should (equal "@me:example.org" (ematrix-link-account link))))
  (should-not (ematrix-link-parse "matrix:x/what:example.org"))
  (should-not (ematrix-link-parse "https://example.org/")))

(ert-deftest ematrix-link-parse-matrix.to ()
  (let ((link (ematrix-link-parse "https://matrix.to/#/!abc:example.org/$ev1?via=example.org")))
    (should (equal "!abc:example.org" (ematrix-link-id link)))
    (should (equal "$ev1" (ematrix-link-event-id link)))
    (should (equal '("example.org") (ematrix-link-via link))))
  ;; Percent-encoded, as some clients send them.
  (let ((link (ematrix-link-parse "https://matrix.to/#/%23room%3Aexample.org")))
    (should (equal "#room:example.org" (ematrix-link-id link))))
  (should (equal "@alice:example.org"
                 (ematrix-link-id (ematrix-link-parse "https://matrix.to/#/@alice:example.org")))))

(ert-deftest ematrix-link-round-trips ()
  (dolist (uri '("matrix:roomid/abc%3Aexample.org/e/ev1?via=example.org&account=%40me%3Aexample.org"
                 "matrix:r/room%3Aexample.org"
                 "matrix:u/alice%3Aexample.org?action=chat"))
    (should (equal uri (ematrix-link-to-uri (ematrix-link-parse uri)))))
  (should (equal "https://matrix.to/#/%21abc%3Aexample.org/%24ev1?via=example.org"
                 (ematrix-link-to-matrix.to
                  (ematrix-link-parse "matrix:roomid/abc:example.org/e/ev1?via=example.org&account=x")))))

(defmacro ematrix-link-tests--with-sessions (&rest body)
  "Evaluate BODY with two sessions, `me' and `other', `room' joined on `me'.
`shown' records (ROOM SESSION EVENT-ID) shown, `joined' (ID SESSION VIA)."
  (declare (indent 0) (debug t))
  `(let* ((room (make-ematrix-room :id "!abc:example.org" :canonical-alias "#room:example.org"
                                   :status 'join :display-name "Room"))
          (me (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                    :rooms (list room)))
          (other (make-ematrix-session :user (make-ematrix-user :id "@other:example.org")))
          (ematrix-sessions (list (cons "@other:example.org" other) (cons "@me:example.org" me)))
          (ematrix-session nil)
          (ematrix-users (make-hash-table :test #'equal))
          (shown nil)
          (joined nil))
     (cl-letf (((symbol-function 'ematrix-view-room)
                (lambda (room session) (push (list room session) shown)))
               ((symbol-function 'ematrix-room-find-event)
                (lambda (event-id) (setf (car shown) (append (car shown) (list event-id)))))
               ((symbol-function 'ematrix-room-join)
                (lambda (id session &rest args)
                  (push (list id session (plist-get args :via)) joined)))
               ((symbol-function 'yes-or-no-p) (lambda (_) t)))
       ,@body)))

(ert-deftest ematrix-link-open-finds-the-session-with-the-room ()
  (ematrix-link-tests--with-sessions
    (ematrix-link-open "matrix:roomid/abc:example.org/e/ev1")
    (should (equal shown (list (list room me "$ev1"))))
    (should-not joined)
    ;; By alias too.
    (ematrix-link-open "https://matrix.to/#/#room:example.org")
    (should (equal (car shown) (list room me)))))

(ert-deftest ematrix-link-open-joins-through-via ()
  (ematrix-link-tests--with-sessions
    (ematrix-link-open "matrix:roomid/new:example.org?via=example.org&account=%40other%3Aexample.org")
    (should (equal joined (list (list "!new:example.org" other '("example.org")))))
    (should-not shown)
    (should-error (ematrix-link-open "matrix:roomid/new:example.org?account=%40gone%3Aexample.org")
                  :type 'user-error)))

(ert-deftest ematrix-link-open-user-shows-direct-chat ()
  (ematrix-link-tests--with-sessions
    (let ((ematrix-session me)
          (sent nil))
      (cl-letf (((symbol-function 'ematrix--direct-room-for-user)
                 (lambda (user _session) (when (equal "@alice:example.org" (ematrix-user-id user)) room)))
                ((symbol-function 'ematrix-send-direct-message)
                 (lambda (_session user-id message) (push (cons user-id message) sent)))
                ((symbol-function 'read-string) (lambda (&rest _) "hello")))
        (ematrix-link-open "https://matrix.to/#/@alice:example.org")
        (should (equal shown (list (list room me))))
        ;; No direct chat yet: one is started.
        (ematrix-link-open "matrix:u/bob:example.org")
        (should (equal sent '(("@bob:example.org" . "hello"))))))))

(ert-deftest ematrix-link-org-export ()
  (should (equal "<a href=\"https://matrix.to/#/%23room%3Aexample.org\">Room</a>"
                 (ematrix-link-org-export "r/room:example.org" "Room" 'html nil)))
  (should (equal "[Room](https://matrix.to/#/%23room%3Aexample.org)"
                 (ematrix-link-org-export "r/room:example.org" "Room" 'md nil))))

(ert-deftest ematrix-link-org-store-in-room-buffer ()
  (require 'ol)
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!abc:example.org" :display-name "Room"))
         (buffer (ematrix-room--buffer session room "*ematrix link test*"))
         (org-store-link-plist nil))
    (unwind-protect
        (with-current-buffer buffer
          (ematrix-room--process-events
           (list (make-ematrix-event :id "$ev1" :type "m.room.message"
                                     :sender (make-ematrix-user :id "@them:example.org")
                                     :origin-server-ts 1
                                     :content '((msgtype . "m.text") (body . "Look at this")))))
          (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
          (ematrix-link-org-store)
          (should (equal "matrix:roomid/abc%3Aexample.org/e/ev1?via=example.org&account=%40me%3Aexample.org"
                         (plist-get org-store-link-plist :link)))
          (should (equal "Room: Look at this" (plist-get org-store-link-plist :description))))
      (kill-buffer buffer))))

(ert-deftest ematrix-room-browse-url-opens-in-ematrix ()
  (ematrix-link-tests--with-sessions
    (let* ((current (make-ematrix-room :id "!current:example.org" :status 'join))
           (ematrix-room current)
           (ematrix-session me)
           (browsed nil))
      (push current (ematrix-session-rooms me))
      (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (push url browsed)))
                ((symbol-function 'ematrix--direct-room-for-user) (lambda (&rest _) room)))
        ;; Another joined room of the session: that room is shown, not the
        ;; current one (ement showed the current one).
        (ematrix-room-browse-url "https://matrix.to/#/!abc:example.org/$ev1")
        (should (equal (car shown) (list room me "$ev1")))
        ;; Users' links open their direct chat, not a web browser.
        (ematrix-room-browse-url "https://matrix.to/#/@alice:example.org")
        (should (equal (car shown) (list room me)))
        ;; Other URLs go to the browser.
        (ematrix-room-browse-url "https://example.org/")
        (should (equal browsed '("https://example.org/")))))))

(ert-deftest ematrix-send-files-confirms-once ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (asked 0)
         (sent nil))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (cl-incf asked) t))
              ((symbol-function 'ematrix-room-send-file)
               (lambda (file body _room _session &rest args)
                 ;; The real one asks unless told it is confirmed.
                 (unless ematrix-room--upload-confirmed (yes-or-no-p "?"))
                 (push (list file body (plist-get args :msgtype)) sent))))
      (ematrix-room-send-files '("/tmp/a.png" "/tmp/b.ogg" "/tmp/c.mp4" "/tmp/d.txt") room session))
    (should (= 1 asked))
    (should (equal (reverse sent) '(("/tmp/a.png" "a.png" "m.image") ("/tmp/b.ogg" "b.ogg" "m.audio")
                                    ("/tmp/c.mp4" "c.mp4" "m.video") ("/tmp/d.txt" "d.txt" "m.file"))))))

(ert-deftest ematrix-files-target-is-the-last-room-shown ()
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (ematrix-sessions (list (cons "@me:example.org" session)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (buffer (ematrix-room--buffer session room "*ematrix files test*")))
    (unwind-protect
        (progn
          (switch-to-buffer buffer)
          (with-temp-buffer
            (should (equal (ematrix-files--target) (list room session)))))
      (kill-buffer buffer))))

(ert-deftest ematrix-room-copy-link-to-message ()
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!abc:example.org" :display-name "Room"))
         (buffer (ematrix-room--buffer session room "*ematrix copy-link test*"))
         (kill-ring nil))
    (unwind-protect
        (with-current-buffer buffer
          (ematrix-room--process-events
           (list (make-ematrix-event :id "$ev1" :type "m.room.message"
                                     :sender (make-ematrix-user :id "@them:example.org")
                                     :origin-server-ts 1
                                     :content '((msgtype . "m.text") (body . "hi")))))
          (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
          (ematrix-room-copy-link)
          (should (equal "https://matrix.to/#/%21abc%3Aexample.org/%24ev1?via=example.org"
                         (car kill-ring)))
          (ematrix-room-copy-link t)
          (should (string-prefix-p "matrix:roomid/abc%3Aexample.org/e/ev1?via=example.org&account="
                                   (car kill-ring))))
      (kill-buffer buffer))))

(ert-deftest ematrix-room-join-accepts-v12-room-ids ()
  "Room IDs of room version 12 have no server part (MSC4291)."
  (let ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
        (joined nil))
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest _) (push endpoint joined))))
      (ematrix-room-join "!Cvgb1mRrU9NbCR7YfX3AL7b0VgVijXaVt6RPCdyw5ck" session)
      (ematrix-room-join "!old:example.org" session)
      (ematrix-room-join "#room:example.org" session)
      (should (= 3 (length joined)))
      (should-error (ematrix-room-join "#no-server" session) :type 'user-error)
      (should-error (ematrix-room-join "room" session) :type 'user-error))))

(provide 'ematrix-link-tests)

;;; ematrix-link-tests.el ends here
