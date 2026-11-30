;;; ematrix-anon-tests.el --- Tests for screenshot mode and diagnosis  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-anon-fakes ()
  (let ((ematrix-anon--salt "salt"))
    (should (equal (ematrix-anon-person "@a:b") (ematrix-anon-person "@a:b")))
    (should (string-match-p "\\`[A-Z][a-z]+ [A-Z][a-z]+\\'" (ematrix-anon-person "@a:b")))
    (should (string-match-p "\\`[A-Z][a-z]+ [A-Z][a-z]+\\'" (ematrix-anon-room "!r")))
    (let ((fake (ematrix-anon-text "$e" "one two three\n\nfour")))
      (should (equal fake (ematrix-anon-text "$e" "one two three\n\nfour")))
      (should (string-match-p "\\`[A-Z][a-z]*\\( [a-z]+\\)\\{2\\}\\.\n\n[A-Z][a-z]*\\.\\'" fake))))
  ;; Another session, other fakes (most likely).
  (should-not (equal (let ((ematrix-anon--salt "one")) (ematrix-anon-text "$e" "a b c d e f"))
                     (let ((ematrix-anon--salt "two")) (ematrix-anon-text "$e" "a b c d e f")))))

(ert-deftest ematrix-anon-mode-in-room-buffer ()
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (ematrix-anon--salt "salt")
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (alice (make-ematrix-user :id "@alice:example.org" :displayname "Alice Real"))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Secret Room"))
         (event (make-ematrix-event :id "$m" :type "m.room.message" :sender alice
                                    :origin-server-ts 1
                                    :content '((msgtype . "m.text") (body . "the confidential plan"))))
         (buffer (ematrix-room--buffer session room "*ematrix anon test*")))
    (puthash alice "Alice Real" (ematrix-room-displaynames room))
    (unwind-protect
        (with-current-buffer buffer
          (ematrix-room--process-events (list event))
          (should (string-match-p "confidential" (buffer-string)))
          (ematrix-anon-mode 1)
          (should-not (string-match-p "confidential\\|Alice Real" (buffer-string)))
          (should (string-match-p (regexp-quote (ematrix-anon-person "@alice:example.org"))
                                  (buffer-string)))
          (should (equal (ematrix-anon-room "!r:example.org") (ematrix--room-display-name room)))
          (ematrix-anon-mode -1)
          (should (string-match-p "the confidential plan" (buffer-string))))
      (ematrix-anon-mode -1)
      (kill-buffer buffer))))

(ert-deftest ematrix-room-diagnosis ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :device-id "DEV" :sync-protocol 'v3
                                        :server (make-ematrix-server :uri-prefix "https://hs")))
         (room (make-ematrix-room
                :id "!r:example.org" :status 'join
                :state (list (make-ematrix-event :type "m.room.create" :state-key ""
                                                 :sender (make-ematrix-user :id "@me:example.org")
                                                 :content '((room_version . "11"))))
                :timeline (list (make-ematrix-event :id "$m" :type "m.room.message" :origin-server-ts 1
                                                    :sender (make-ematrix-user :id "@a:b")
                                                    :content '((body . "private words")))))))
    (cl-letf (((symbol-function 'ematrix-e2ee--admin-request)
               (lambda (_method path)
                 (should (equal "debug/room/%21r%3Aexample.org?user_id=%40me%3Aexample.org" path))
                 '((encryption (encrypted . :json-false))))))
      (let ((text (ematrix-room--diagnosis room session)))
        (should (string-match-p "Room version: +11" text))
        (should (string-match-p "Sync: +v3" text))
        (should (string-match-p "m.room.message +\\$m  @a:b" text))
        (should (string-match-p "\"encrypted\": false" text))
        (should-not (string-match-p "private words" text))))))

(provide 'ematrix-anon-tests)

;;; ematrix-anon-tests.el ends here
