;;; ematrix-notifications-tests.el --- Tests for the notifications buffer  -*- lexical-binding: t; -*-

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

;; `ematrix-notifications' with the homeserver's /notifications stubbed:
;; unread-only paging, fetching once per buffer, retro requests, and the
;; buffer's entries.

;;; Code:

(require 'ert)

(require 'ematrix)

(defconst ematrix-notifications-tests--buffer "*Ematrix Notifications*")

(defmacro ematrix-notifications-tests--with-session (&rest body)
  "Evaluate BODY with a session in rooms \"!a\", \"!b\" and \"!c\".
`session' is bound to it.  `pages' is a list of /notifications
responses to serve in turn, and `requests' collects the parameters of
each request made.  The notifications buffer is killed afterwards."
  (declare (indent 0) (debug t))
  `(let* ((ematrix-room-avatars nil)
          (ematrix-notify-prism-background nil)
          (inhibit-message t)
          (ematrix-users (make-hash-table :test #'equal))
          (session (make-ematrix-session
                    :user (make-ematrix-user :id "@me:x")
                    :events (make-hash-table :test #'equal)
                    :rooms (mapcar (lambda (id)
                                     (make-ematrix-room :id id :display-name id))
                                   '("!a" "!b" "!c"))))
          (pages nil)
          (requests nil))
     (ignore pages)
     (cl-letf (((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args)
                  (should (equal "notifications" endpoint))
                  (push (plist-get args :params) requests)
                  (funcall (plist-get args :then) (pop pages)))))
       (unwind-protect
           (progn ,@body)
         (when-let* ((buffer (get-buffer ematrix-notifications-tests--buffer)))
           (kill-buffer buffer))))))

(defun ematrix-notifications-tests--room (session id)
  "Return SESSION's room ID."
  (cl-find id (ematrix-session-rooms session) :key #'ematrix-room-id :test #'equal))

(defun ematrix-notifications-tests--notification (room-id id readp &optional type content)
  "Return a /notifications entry for event ID in ROOM-ID, read if READP.
The event is a text message unless TYPE and CONTENT say otherwise."
  `((room_id . ,room-id) (read . ,(if readp t :json-false)) (ts . 1) (actions . [])
    (event . ((event_id . ,id) (type . ,(or type "m.room.message"))
              (sender . "@bob:x") (origin_server_ts . ,(* 1000 (length id)))
              ,@(when (equal type "m.room.member") '((state_key . "@bob:x")))
              (content . ,(or content '((msgtype . "m.text") (body . "hi"))))))))

(defun ematrix-notifications-tests--ids ()
  "Return the IDs of the events in the notifications buffer."
  (with-current-buffer ematrix-notifications-tests--buffer
    (mapcar #'ematrix-event-id (ewoc-collect ematrix-ewoc #'ematrix-event-p))))

(ert-deftest ematrix-notifications-unread-only-pages-until-accounted-for ()
  "Read notifications are left out; pages are fetched until the unread are found."
  (ematrix-notifications-tests--with-session
    (setf (ematrix-room-unread-notifications (ematrix-notifications-tests--room session "!a"))
          '((notification_count . 2) (highlight_count . 0))
          (ematrix-room-unread-notifications (ematrix-notifications-tests--room session "!c"))
          '((notification_count . 1) (highlight_count . 0))
          pages (list `((notifications . ,(vector
                                           (ematrix-notifications-tests--notification "!a" "$a3" nil)
                                           (ematrix-notifications-tests--notification "!b" "$b22" t)))
                        (next_token . "t2"))
                      ;; "!a" and "!c" are accounted for by this page.
                      `((notifications . ,(vector
                                           (ematrix-notifications-tests--notification "!a" "$a2" nil)
                                           (ematrix-notifications-tests--notification "!c" "$c1" nil)))
                        (next_token . "t3"))
                      `((notifications . []))))
    (let ((ematrix-notifications-unread-only t))
      (ematrix-notifications session))
    (should (= 2 (length requests)))
    (should (equal '("from" "t2") (assoc "from" (car requests))))
    (should (equal '("$a2" "$a3" "$c1") (sort (ematrix-notifications-tests--ids) #'string<)))
    ;; Fetched once: showing the buffer again asks for nothing.
    (ematrix-notifications session)
    (should (= 2 (length requests)))))

(ert-deftest ematrix-notifications-a-read-one-settles-its-room ()
  "A room's first read notification ends the search in it."
  (ematrix-notifications-tests--with-session
    (setf (ematrix-room-unread-notifications (ematrix-notifications-tests--room session "!a"))
          '((notification_count . 5))
          pages (list `((notifications . ,(vector
                                           (ematrix-notifications-tests--notification "!a" "$a4" nil)
                                           (ematrix-notifications-tests--notification "!a" "$a3" t)))
                        (next_token . "t2"))))
    (let ((ematrix-notifications-unread-only t))
      (ematrix-notifications session))
    (should (= 1 (length requests)))
    (should (equal '("$a4") (ematrix-notifications-tests--ids)))))

(ert-deftest ematrix-notifications-all-when-not-unread-only ()
  "With `ematrix-notifications-unread-only' off, one page, read ones too."
  (ematrix-notifications-tests--with-session
    (setf (ematrix-room-unread-notifications (ematrix-notifications-tests--room session "!a"))
          '((notification_count . 5))
          pages (list `((notifications . ,(vector
                                           (ematrix-notifications-tests--notification "!a" "$a4" nil)
                                           (ematrix-notifications-tests--notification "!b" "$b3" t)))
                        (next_token . "t2"))))
    (let ((ematrix-notifications-unread-only nil))
      (ematrix-notifications session))
    (should (= 1 (length requests)))
    (should (equal '("$a4" "$b3") (sort (ematrix-notifications-tests--ids) #'string<)))))

(ert-deftest ematrix-notifications-fetched-into-a-buffer-made-by-notify ()
  "A buffer `ematrix-notify' made, logging an event live, is still fetched into.
The event already in it is not logged twice."
  (ematrix-notifications-tests--with-session
    (let ((room (ematrix-notifications-tests--room session "!a")))
      (setf (ematrix-room-unread-notifications room) '((notification_count . 1))
            pages (list `((notifications . ,(vector
                                             (ematrix-notifications-tests--notification "!a" "$a1" nil)
                                             (ematrix-notifications-tests--notification "!a" "$a22" nil))))))
      (ematrix-notify--log-to-buffer
       (ematrix--make-event (alist-get 'event (ematrix-notifications-tests--notification "!a" "$a1" nil)))
       room session)
      (should (equal '("$a1") (ematrix-notifications-tests--ids)))
      (ematrix-notifications session)
      (should (= 1 (length requests)))
      (should (equal '("$a1" "$a22") (sort (ematrix-notifications-tests--ids) #'string<))))))

(ert-deftest ematrix-notifications-retro-request ()
  "Given a callback, `ematrix-notifications' makes the request, buffer or not."
  (ematrix-notifications-tests--with-session
    (let (got)
      (setf pages (list '((notifications . []) (next_token . "t9"))))
      (with-current-buffer (ematrix-notifications--log-buffer)
        (setf ematrix-notifications--fetched t))
      (ematrix-notifications session :from "t1" :limit 5 :then (lambda (data) (setf got data)))
      (should (equal '(("from" "t1") ("limit" "5")) (car requests)))
      (should (equal "t9" (alist-get 'next_token got))))))

(ert-deftest ematrix-notifications-entries-without-sender-prefix ()
  "Events shown without a \"SENDER> \" prefix get their entry's properties."
  (ematrix-notifications-tests--with-session
    (let* ((debug-on-error nil)
           (raw (ematrix-notifications-tests--notification
                 "!a" "$m1" nil "m.room.name" '((name . "New name"))))
           (event (ematrix--make-event (alist-get 'event raw))))
      (ematrix-notifications-log-event-to-buffer session "!a" event)
      (with-current-buffer ematrix-notifications-tests--buffer
        (let ((node (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
          (should node)
          (should (eq event (get-text-property (ewoc-location node) 'event)))
          (should (equal "!a" (ematrix-room-id (get-text-property (ewoc-location node) 'room)))))))))

(ert-deftest ematrix-notifications-max-entries ()
  "Live logging keeps a buffer to `ematrix-notifications-max-entries', newest kept."
  (ematrix-notifications-tests--with-session
    (let ((room (ematrix-notifications-tests--room session "!a"))
          (ematrix-notifications-max-entries 2))
      (dolist (id '("$1" "$22" "$333" "$4444"))
        (ematrix-notify--log-to-buffer
         (ematrix--make-event (alist-get 'event (ematrix-notifications-tests--notification "!a" id nil)))
         room session))
      (with-current-buffer ematrix-notifications-tests--buffer
        (should (= 2 (length (ewoc-collect ematrix-ewoc #'always)))))
      (should (member "$4444" (ematrix-notifications-tests--ids))))))

;;;; Members' names

(defmacro ematrix-notifications-tests--with-member-fetch (&rest body)
  "Evaluate BODY with `session' connected and in room \"!a\" with `bob'.
Bob's membership event is not loaded.  `ematrix-api' is stubbed: it
records each call's (ENDPOINT . ARGS) in `calls'."
  (declare (indent 0) (debug t))
  `(let* ((ematrix-room-avatars nil)
          (ematrix-notify-prism-background nil)
          (inhibit-message t)
          (ematrix-users (make-hash-table :test #'equal))
          (ematrix--member-fetches (make-hash-table :test #'eq :weakness 'key))
          (bob (make-ematrix-user :id "@bob:x"))
          (room (make-ematrix-room :id "!a" :display-name "Room A"))
          (session (make-ematrix-session :user (make-ematrix-user :id "@me:x")
                                         :events (make-hash-table :test #'equal)
                                         :rooms (list room)))
          (ematrix-sessions (list (cons "@me:x" session)))
          (event (make-ematrix-event :id "$e1" :type "m.room.message" :sender bob
                                     :origin-server-ts 1000
                                     :content '((msgtype . "m.text") (body . "hello"))))
          (calls nil)
          (buffers nil))
     (puthash "@bob:x" bob ematrix-users)
     (cl-letf (((symbol-function 'ematrix-api)
                (lambda (_session endpoint &rest args) (push (cons endpoint args) calls))))
       (unwind-protect
           (progn ,@body)
         (mapc #'kill-buffer (cl-remove-if-not #'buffer-live-p buffers))
         (when-let* ((buffer (get-buffer ematrix-notifications-tests--buffer)))
           (kill-buffer buffer))))))

(ert-deftest ematrix-member-name-fetched-when-unknown ()
  "A sender whose membership event is not loaded is named once it is fetched."
  (ematrix-notifications-tests--with-member-fetch
    (should (equal "@bob:x" (ematrix--user-displayname-in room bob)))
    (should (equal "@bob:x" (ematrix--user-displayname-in room bob)))
    ;; Asked for once, and the ID not kept as the name meanwhile.
    (should (equal '("rooms/%21a/state/m.room.member/%40bob%3Ax") (mapcar #'car calls)))
    (should-not (gethash bob (ematrix-room-displaynames room)))
    ;; Shown in a room buffer and a notifications buffer meanwhile.
    (let ((room-buffer (ematrix-room--buffer session room "*ematrix member test*")))
      (push room-buffer buffers)
      (with-current-buffer room-buffer
        (ematrix-room--process-events (list event)))
      (ematrix-notifications-log-event-to-buffer session "!a" event)
      (should (string-search "@bob:x" (with-current-buffer room-buffer (buffer-string))))
      (funcall (plist-get (alist-get "rooms/%21a/state/m.room.member/%40bob%3Ax"
                                     calls nil nil #'equal)
                          :then)
               '((membership . "join") (displayname . "Bob B")))
      (should (= 1 (cl-count "rooms/%21a/state/m.room.member/%40bob%3Ax" calls
                             :key #'car :test #'equal)))
      (should (equal "Bob B" (ematrix--user-displayname-in room bob)))
      (should (eq bob (gethash "@bob:x" (ematrix-room-members room))))
      (dolist (buffer (list room-buffer ematrix-notifications-tests--buffer))
        (with-current-buffer buffer
          (should (string-search "Bob B" (buffer-string)))
          (should-not (string-search "@bob:x" (buffer-string)))))
      ;; The notification entry was logged again, once, with its properties.
      (with-current-buffer ematrix-notifications-tests--buffer
        (should (= 1 (length (ewoc-collect ematrix-ewoc #'ematrix-event-p))))
        (should (eq event (get-text-property
                           (ewoc-location (ematrix-room--ewoc-last-matching
                                              ematrix-ewoc #'ematrix-event-p))
                           'event)))))))

(ert-deftest ematrix-member-name-fetched-once-even-when-it-fails ()
  "A membership event that cannot be fetched is not asked for again."
  (ematrix-notifications-tests--with-member-fetch
    (ematrix--user-displayname-in room bob)
    (funcall (plist-get (cdar calls) :else) 'error)
    (should (equal "@bob:x" (ematrix--user-displayname-in room bob)))
    (should (equal "@bob:x" (ematrix--user-displayname-in room bob 'recalculate)))
    (should (= 1 (length calls)))))

(ert-deftest ematrix-member-name-not-fetched-when-loaded ()
  "A sender whose membership event is loaded is named from it, as before."
  (ematrix-notifications-tests--with-member-fetch
    (push (make-ematrix-event :id "$m" :type "m.room.member" :sender bob :state-key "@bob:x"
                              :content '((membership . "join") (displayname . "Bobby")))
          (ematrix-room-state room))
    (should (equal "Bobby" (ematrix--user-displayname-in room bob)))
    (should-not calls)))

(ert-deftest ematrix-member-name-lookup-never-signals ()
  "A fetch that cannot even be made leaves the ID as the name, quietly."
  (ematrix-notifications-tests--with-member-fetch
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (&rest _) (push 'call calls) (signal 'ematrix-proxy-not-running nil))))
      (should (equal "@bob:x" (ematrix--user-displayname-in room bob)))
      (should (equal "@bob:x" (ematrix--user-displayname-in room bob 'recalculate)))
      (should (= 1 (length calls))))))

(provide 'ematrix-notifications-tests)

;;; ematrix-notifications-tests.el ends here
