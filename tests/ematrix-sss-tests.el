;;; ematrix-sss-tests.el --- Tests for sliding sync  -*- lexical-binding: t; -*-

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

;; Sliding sync responses (tests/fixtures/sss-*.json, in the shape Tuwunel
;; sends) through `ematrix-sss--callback', the request codec, protocol
;; choice, errors and subscriptions.

;;; Code:

(require 'ert)
(require 'json)
(require 'map)

(require 'ematrix)

(defvar ematrix-sss-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this file.")

(defun ematrix-sss-tests--read (name)
  "Return parsed JSON fixture NAME, as a sync response is parsed."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name (concat "fixtures/" name) ematrix-sss-tests--directory))
    (goto-char (point-min))
    (ematrix--json-parse-buffer)))

(defun ematrix-sss-tests--session ()
  "Return a fresh session struct that uses sliding sync."
  (make-ematrix-session
   :user (make-ematrix-user :id "@me:example.org" :username "me")
   :server (make-ematrix-server :name "example.org" :uri-prefix "https://example.org")
   :events (make-hash-table :test #'equal)
   :sync-protocol (make-ematrix-sss)))

(defun ematrix-sss-tests--room (session id)
  "Return the room with ID in SESSION."
  (cl-find id (ematrix-session-rooms session) :key #'ematrix-room-id :test #'equal))

(defmacro ematrix-sss-tests--with-environment (&rest body)
  "Evaluate BODY with sync side effects isolated.
Binds `syncs' to the sessions `ematrix--sync' was called with,
`retro-calls' to the arguments of `ematrix-room-retro-to-token',
`notified' to events `ematrix-notify' was called with, and
`initial-hook-calls' to sessions of `ematrix-after-initial-sync-hook'."
  (declare (indent defun) (debug t))
  `(let ((ematrix-users (make-hash-table :test #'equal))
         (ematrix-syncs nil)
         (ematrix-sessions nil)
         (ematrix-sync-callback-hook nil)
         (ematrix-room-avatars nil)
         (ematrix-auto-sync t)
         (inhibit-message t)
         (syncs nil) (retro-calls nil) (notified nil) (initial-hook-calls nil))
     (let ((ematrix-after-initial-sync-hook
            (list (lambda (session) (push session initial-hook-calls))))
           (ematrix-event-hook '(ematrix-notify ematrix--process-event ematrix--put-event)))
       (cl-letf (((symbol-function 'ematrix-room-retro-to-token)
                  (lambda (&rest args) (push args retro-calls)))
                 ((symbol-function 'ematrix-notify)
                  (lambda (event &rest _) (push (ematrix-event-id event) notified)))
                 ((symbol-function 'ematrix--sync)
                  (lambda (session &rest _) (push session syncs)))
                 ((symbol-function 'ematrix-e2ee--bootstrap-hint) #'ignore))
         ,@body))))

;;;; Codec

(ert-deftest ematrix-sss-codec-encodes-requests ()
  (pcase-let* ((`(,params . ,body)
                (ematrix-sss-codec-encode-request
                 'unstable
                 (list :pos "5" :timeout 30000 :conn-id "ematrix"
                       :lists '((all :range (0 . 99) :timeline-limit 1
                                     :required-state (("m.room.name" . "")
                                                      ("m.room.member" . "$LAZY"))))
                       :subscriptions '(("!r:x" :timeline-limit 20
                                         :required-state (("m.room.name" . ""))))
                       :extensions '((typing (enabled . t) (lists . []) (rooms . ["*"]))))))
               (json (json-parse-string body :object-type 'alist :array-type 'list)))
    (should (equal params '(("pos" "5") ("timeout" "30000"))))
    (should (equal "ematrix" (alist-get 'conn_id json)))
    (should (equal '((0 99)) (map-nested-elt json '(lists all ranges))))
    (should (equal '(("m.room.name" "") ("m.room.member" "$LAZY"))
                   (map-nested-elt json '(lists all required_state))))
    (should (equal 20 (map-nested-elt json '(room_subscriptions !r:x timeline_limit))))
    (should (equal '() (map-nested-elt json '(extensions typing lists))))
    (should (equal '("*") (map-nested-elt json '(extensions typing rooms)))))
  ;; No position, no timeout; no subscriptions, an empty object.
  (pcase-let* ((`(,params . ,body)
                (ematrix-sss-codec-encode-request 'unstable (list :timeout 30000 :conn-id "c")))
               (json (json-parse-string body :object-type 'alist)))
    (should (null params))
    (should (equal '() (alist-get 'room_subscriptions json)))))

(ert-deftest ematrix-sss-codec-decodes-rooms ()
  (let* ((response (ematrix-sss-codec-decode-response
                    'unstable (ematrix-sss-tests--read "sss-initial.json")))
         (rooms (plist-get response :rooms))
         (room (cl-find "!room:example.org" rooms :key (lambda (r) (plist-get r :id))
                        :test #'equal))
         (dm (cl-find "!dm:example.org" rooms :key (lambda (r) (plist-get r :id))
                      :test #'equal))
         (invited (cl-find "!invited:example.org" rooms :key (lambda (r) (plist-get r :id))
                           :test #'equal)))
    (should (equal "10" (plist-get response :pos)))
    (should (equal 3 (alist-get 'all (plist-get response :list-counts))))
    (should (eq 'join (plist-get room :membership)))
    (should (plist-get room :initial))
    (should (plist-get room :limited))
    (should (equal '((notification_count . 1) (highlight_count . 0)) (plist-get room :counts)))
    (should (equal '(("@bob:example.org" "Bob" "mxc://example.org/bob")) (plist-get dm :heroes)))
    (should (eq 'invite (plist-get invited :membership)))
    (should (= 2 (length (plist-get invited :stripped-state))))
    (should (equal '("!room:example.org") (mapcar #'car (plist-get response :receipts))))))

;;;; Responses

(ert-deftest ematrix-sss-initial-response ()
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session))
           (state (ematrix-session-sync-protocol session)))
      (setf (ematrix-sss-range-end state) 2)
      (ematrix-sss--callback session (ematrix-sss-tests--read "sss-initial.json"))
      (should (equal "10" (ematrix-sss-pos state)))
      ;; The list covers every room: the initial sync is done.
      (should (ematrix-sss-complete-p state))
      (should (ematrix-session-has-synced-p session))
      (should (equal (list session) initial-hook-calls))
      (should (cl-find "m.direct" (ematrix-session-account-data session)
                       :key (lambda (event) (alist-get 'type event)) :test #'equal))
      (let ((room (ematrix-sss-tests--room session "!room:example.org")))
        (should (eq 'join (ematrix-room-status room)))
        (should (equal "Test Room" (ematrix-room-display-name room)))
        (should (equal "A topic" (ematrix-room-topic room)))
        (should (equal '("$msg1") (mapcar #'ematrix-event-id (ematrix-room-timeline room))))
        (should (= 3 (length (ematrix-room-state room))))
        (should (= 3000 (ematrix-room-latest-ts room)))
        (should (equal "p9" (ematrix-room-prev-batch room)))
        (should (equal 1 (alist-get 'notification_count (ematrix-room-unread-notifications room))))
        (should (alist-get "m.fully_read" (ematrix-room-account-data room) nil nil #'equal))
        (should (equal '("$msg1" . 3500) (gethash "@bob:example.org" (ematrix-room-receipts room))))
        (should (member "m.typing" (mapcar #'ematrix-event-type (ematrix-room-ephemeral room)))))
      ;; A DM is named for its hero, whose name is learned.
      (let ((dm (ematrix-sss-tests--room session "!dm:example.org")))
        (should (equal "Bob" (ematrix-room-display-name dm)))
        (should (equal "Bob" (ematrix-user-displayname (gethash "@bob:example.org" ematrix-users))))
        (should (equal ["@bob:example.org"] (alist-get 'm.heroes (ematrix-room-summary dm)))))
      (let ((invited (ematrix-sss-tests--room session "!invited:example.org")))
        (should (eq 'invite (ematrix-room-status invited)))
        (should (= 2 (length (ematrix-room-invite-state invited)))))
      ;; No gap filling on the initial sync, though a timeline was limited.
      (should (null retro-calls)))))

(ert-deftest ematrix-sss-widens-the-list ()
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session))
           (state (ematrix-session-sync-protocol session)))
      (setf (ematrix-sss-range-end state) 1)
      (ematrix-sss--callback session (ematrix-sss-tests--read "sss-initial.json"))
      ;; Three rooms, of which the list covered two: not done yet, and wider.
      (should-not (ematrix-sss-complete-p state))
      (should-not (ematrix-session-has-synced-p session))
      (should (>= (ematrix-sss-range-end state) 2)))))

(ert-deftest ematrix-sss-incremental-response ()
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session)))
      (ematrix-sss--callback session (ematrix-sss-tests--read "sss-initial.json"))
      (setf notified nil)
      (ematrix-sss--callback session (ematrix-sss-tests--read "sss-incremental.json"))
      (let ((room (ematrix-sss-tests--room session "!room:example.org")))
        ;; The event sent again is not pushed twice.
        (should (equal '("$msg2" "$msg1") (mapcar #'ematrix-event-id (ematrix-room-timeline room))))
        (should (equal 2 (alist-get 'notification_count (ematrix-room-unread-notifications room))))
        ;; The prev-batch token is not replaced by a later one.
        (should (equal "p9" (ematrix-room-prev-batch room)))
        ;; A limited timeline of a room without a buffer: the gap is kept for later.
        (should (equal "p10" (alist-get 'sss-gap (ematrix-room-local room))))
        (should (null retro-calls)))
      ;; Of a room sent as new, only the live events notify.
      (should (member "$live" notified))
      (should-not (member "$old" notified))
      (should (member "$msg2" notified)))))

(ert-deftest ematrix-sss-gap-of-a-room-with-a-buffer-is-filled ()
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session))
           (buffer (generate-new-buffer " *ematrix-sss-test*")))
      (unwind-protect
          (progn
            (ematrix-sss--callback session (ematrix-sss-tests--read "sss-initial.json"))
            (setf (alist-get 'buffer (ematrix-room-local
                                      (ematrix-sss-tests--room session "!room:example.org")))
                  buffer)
            (ematrix-sss--callback session (ematrix-sss-tests--read "sss-incremental.json"))
            (should (equal (list (list (ematrix-sss-tests--room session "!room:example.org")
                                       session "p10" nil))
                           retro-calls)))
        (kill-buffer buffer)))))

;;;; Protocol, errors, subscriptions

(ert-deftest ematrix-sss-chooses-the-protocol ()
  (cl-flet ((choose (features &optional (protocol 'auto))
              (let ((session (ematrix-sss-tests--session))
                    (ematrix-sync-protocol protocol)
                    called)
                (setf (ematrix-session-sync-protocol session) nil)
                (cl-letf (((symbol-function 'ematrix-api)
                           (lambda (_session _endpoint &rest args)
                             (funcall (plist-get args :then)
                                      `((versions . ["v1.11"]) (unstable_features ,@features))))))
                  (ematrix-sss-choose-protocol session (lambda () (setf called t))))
                (should called)
                (ematrix-session-sync-protocol session))))
    (should (ematrix-sss-p (choose '((org.matrix.simplified_msc3575 . t)
                                     (io.github.bhwdev.ematrix.e2ee.sss . t)))))
    ;; Without the proxy's, or the server's, /v3/sync.
    (should (eq 'v3 (choose '((org.matrix.simplified_msc3575 . t)))))
    (should (eq 'v3 (choose '((io.github.bhwdev.ematrix.e2ee.sss . t)))))
    ;; Unless forced, where the proxy can.
    (should (ematrix-sss-p (choose '((io.github.bhwdev.ematrix.e2ee.sss . t)) 'sss)))
    (should (eq 'v3 (choose '((org.matrix.simplified_msc3575 . t)
                              (io.github.bhwdev.ematrix.e2ee.sss . t))
                            'v3)))))

(ert-deftest ematrix-sss-errors ()
  (ematrix-sss-tests--with-environment
    (cl-flet ((fail (session status body)
                (ematrix-sss--error
                 session 40 (make-plz-error :response (make-plz-response :status status
                                                                         :body body)))))
      ;; The server forgot the connection: a new one.
      (let* ((session (ematrix-sss-tests--session))
             (state (ematrix-session-sync-protocol session)))
        (setf (ematrix-sss-pos state) "10")
        (fail session 400 "{\"errcode\": \"M_UNKNOWN_POS\"}")
        (should (null (ematrix-sss-pos state)))
        (should (equal (list session) syncs)))
      ;; No sliding sync after all: /v3/sync.
      (let ((session (ematrix-sss-tests--session)))
        (fail session 404 "{\"errcode\": \"M_UNRECOGNIZED\"}")
        (should (eq 'v3 (ematrix-session-sync-protocol session))))
      ;; A gateway error is retried.
      (let ((session (ematrix-sss-tests--session))
            retried)
        (cl-letf (((symbol-function 'ematrix--retry-sync)
                   (lambda (session _timeout reason) (setf retried (list session reason)))))
          (fail session 502 "")
          (should (equal (list session "failed") retried)))))))

(ert-deftest ematrix-sss-subscribes-rooms-with-buffers ()
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session))
           (state (ematrix-session-sync-protocol session))
           (room (make-ematrix-room :id "!r:example.org")))
      (cl-letf (((symbol-function 'run-at-time) #'ignore)
                ((symbol-function 'ematrix-room-retro) #'ignore))
        (ematrix-sss--room-buffer-made room session)
        (should (equal '("!r:example.org") (ematrix-sss-subscriptions state)))
        (should (equal '("!r:example.org")
                       (mapcar #'car (plist-get (ematrix-sss--request state 30000)
                                                :subscriptions))))
        (ematrix-sss--room-buffer-killed room session)
        (should (null (ematrix-sss-subscriptions state)))))))

(ert-deftest ematrix-sss-room-error-does-not-stop-syncing ()
  "A room whose events cannot be processed costs only that room's events."
  (ematrix-sss-tests--with-environment
    (let* ((session (ematrix-sss-tests--session))
           (state (ematrix-session-sync-protocol session))
           (hook-calls nil)
           (ematrix-sync-callback-hook (list (lambda (s) (push s hook-calls))))
           (push-room (symbol-function 'ematrix-sss--push-room))
           (debug-on-error nil))
      (setf (ematrix-sss-range-end state) 2)
      (cl-letf (((symbol-function 'ematrix-sss--push-room)
                 (lambda (session room)
                   (if (equal (plist-get room :id) "!room:example.org")
                       (error "Malformed")
                     (funcall push-room session room)))))
        (ematrix-sss--callback session (ematrix-sss-tests--read "sss-initial.json")))
      (should (equal "10" (ematrix-sss-pos state)))
      (should (ematrix-sss-tests--room session "!dm:example.org"))
      (should (equal (list session) hook-calls)))))

(provide 'ematrix-sss-tests)

;;; ematrix-sss-tests.el ends here
