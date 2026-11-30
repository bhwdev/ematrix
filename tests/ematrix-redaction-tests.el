;;; ematrix-redaction-tests.el --- Tests for redactions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-redaction-v11-redacts-in-content ()
  (should (equal "$x" (alist-get 'redacts (ematrix-event-local
                                           (ematrix--make-event
                                            '((type . "m.room.redaction") (event_id . "$r")
                                              (sender . "@a:b") (content (redacts . "$x"))))))))
  (should (equal "$y" (alist-get 'redacts (ematrix-event-local
                                           (ematrix--make-event
                                            '((type . "m.room.redaction") (event_id . "$r")
                                              (sender . "@a:b") (redacts . "$y") (content))))))))

(defmacro ematrix-redaction-tests--with-room (&rest body)
  "Evaluate BODY in a room buffer with a message $m, and a redaction history file.
`session', `room', `message' and `redaction' are bound."
  (declare (indent 0) (debug t))
  `(let* ((ematrix-room-avatars nil)
          (inhibit-message t)
          (ematrix-redaction-history t)
          (ematrix-redaction-history-file (make-temp-file "ematrix-redactions-" nil ".jsonl"))
          (ematrix-room-hide-redacted-message-content t)
          (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                         :events (make-hash-table :test #'equal)))
          (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
          (message (make-ematrix-event :id "$m" :type "m.room.message"
                                       :sender (make-ematrix-user :id "@them:example.org")
                                       :origin-server-ts 1
                                       :content '((msgtype . "m.text") (body . "regrettable"))))
          (redaction (ematrix--make-event
                      '((type . "m.room.redaction") (event_id . "$r") (sender . "@them:example.org")
                        (origin_server_ts . 2) (content (redacts . "$m") (reason . "oops")))))
          (buffer nil))
     (unwind-protect
         (progn
           (puthash "$m" message (ematrix-session-events session))
           (setf buffer (ematrix-room--buffer session room "*ematrix redaction test*"))
           (push message (ematrix-room-timeline room))
           (with-current-buffer buffer ,@body))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (delete-file ematrix-redaction-history-file))))

(ert-deftest ematrix-redaction-kept-and-revealed ()
  (ematrix-redaction-tests--with-room
    (ematrix-room--process-events (list message))
    (should (string-match-p "regrettable" (buffer-string)))
    ;; The redaction: kept in the history (session level), hidden here.
    (ematrix--process-event redaction room session)
    (push redaction (ematrix-room-timeline room))
    (ematrix-room--process-events (list redaction))
    (should-not (string-match-p "regrettable" (buffer-string)))
    (should (string-match-p "\\[redacted\\]" (buffer-string)))
    (let ((record (ematrix--logged-redaction "$m")))
      (should (equal "regrettable" (alist-get 'body record)))
      (should (equal "oops" (alist-get 'reason record)))
      (should (equal "!r:example.org" (alist-get 'room_id record))))
    (should (= #o600 (file-modes ematrix-redaction-history-file)))
    ;; Revealed, and hidden again.
    (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc
                                (lambda (data) (and (ematrix-event-p data)
                                                    (equal "$m" (ematrix-event-id data)))))))
    (ematrix-room-reveal-redacted (ematrix-room--event-at (point)))
    (should (string-match-p "regrettable" (buffer-string)))
    (ematrix-room-reveal-redacted (ematrix-room--event-at (point)))
    (should-not (string-match-p "regrettable" (buffer-string)))))

(ert-deftest ematrix-redaction-revealed-from-history ()
  (ematrix-redaction-tests--with-room
    (ematrix--log-redaction message redaction room)
    ;; Seen only redacted (e.g. after a restart): no content.
    (let ((redacted (make-ematrix-event :id "$m" :type "m.room.message"
                                        :sender (make-ematrix-user :id "@them:example.org")
                                        :origin-server-ts 1 :content nil
                                        :unsigned '((redacted_because (event_id . "$r"))
                                                    (redacted_by . "$r")))))
      (ematrix-room--process-events (list redacted))
      (should (string-match-p "\\[redacted\\]" (buffer-string)))
      (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc #'ematrix-event-p)))
      (ematrix-room-reveal-redacted redacted)
      (should (string-match-p "regrettable" (buffer-string)))
      ;; Without a history, nothing to show.
      (let ((ematrix-redaction-history-file "/nonexistent/file"))
        (ematrix-room-reveal-redacted redacted)
        (should-error (ematrix-room-reveal-redacted redacted) :type 'user-error)))))

(ert-deftest ematrix-html-images ()
  (let* ((ematrix-room--html-images (make-hash-table :test #'equal))
         (ematrix-room-images t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (fetched nil))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'ematrix--media-request)
               (lambda (mxc _session &rest args) (push (cons mxc (plist-get args :then)) fetched))))
      (let ((html (concat "A <img src=\"mxc://hs/cat\" alt=\"cat\"> and "
                          "<img data-mx-emoticon src=\"mxc://hs/party\" alt=\":party:\"> then "
                          "<img src=\"https://tracker.example/pixel.png\" alt=\"pixel\">")))
        (let ((text (ematrix-room--render-html-1 html session)))
          (should (string-match-p "A \\[image: cat\\] and :party: then \\[image: pixel\\]"
                                  (substring-no-properties text))))
        ;; mxc images are fetched, once; others never.
        (should (equal '("mxc://hs/cat" "mxc://hs/party") (sort (mapcar #'car fetched) #'string<)))
        (ematrix-room--render-html-1 html session)
        (should (= 2 (length fetched)))
        ;; Once fetched, shown.
        (puthash "mxc://hs/cat" '(image :type xbm :data "x") ematrix-room--html-images)
        (let ((text (ematrix-room--render-html-1 html session)))
          (should (eq 'image (car-safe (get-text-property (string-search "cat" (substring-no-properties text))
                                                          'display text))))
          ;; Images off: the description.
          (let ((ematrix-room-html-images nil))
            (should (string-match-p "\\[image: cat\\]"
                                    (substring-no-properties (ematrix-room--render-html-1 html session))))))))))

(ert-deftest ematrix-image-reactions ()
  (let* ((ematrix-room--html-images (make-hash-table :test #'equal))
         (ematrix-room-images t)
         (ematrix-room-avatars nil)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (message (make-ematrix-event :id "$m" :type "m.room.message"
                                      :sender (make-ematrix-user :id "@them:example.org")
                                      :origin-server-ts 1
                                      :content '((msgtype . "m.text") (body . "hi"))))
         (reaction (make-ematrix-event :id "$re" :type "m.reaction"
                                       :sender (make-ematrix-user :id "@me:example.org")
                                       :origin-server-ts 2
                                       :content '((m.relates_to (rel_type . "m.annotation")
                                                                (event_id . "$m")
                                                                (key . "mxc://hs/blobcat"))
                                                  (shortcode . ":blobcat:"))))
         (fetched nil)
         (buffer (ematrix-room--buffer session room "*ematrix reaction test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'ematrix--media-request)
                   (lambda (mxc _session &rest args) (push (cons mxc (plist-get args :then)) fetched))))
          (with-current-buffer buffer
            (push message (ematrix-room-timeline room))
            (push reaction (ematrix-room-timeline room))
            (ematrix-room--process-events (list message reaction))
            (goto-char (point-min))
            (search-forward "mxc://hs/blobcat")
            (let ((pos (1- (point))))
              ;; The shortcode until the image is fetched, and the user's own face.
              (should (equal ":blobcat:" (get-text-property pos 'display)))
              (should (memq 'ematrix-room-reactions-own (ensure-list (get-text-property pos 'face)))))
            (should (equal '("mxc://hs/blobcat") (mapcar #'car fetched)))
            ;; Fetched: the message is shown again, with the image.
            (cl-letf (((symbol-function 'create-image) (lambda (&rest _) '(image :type xbm :data "x"))))
              (funcall (cdar fetched) "data"))
            (goto-char (point-min))
            (search-forward "mxc://hs/blobcat")
            (should (eq 'image (car-safe (get-text-property (1- (point)) 'display))))))
      (kill-buffer buffer))))

(ert-deftest ematrix-read-marks ()
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (ematrix-room-read-marks 'both)
         (me (make-ematrix-user :id "@me:example.org"))
         (them (make-ematrix-user :id "@them:example.org" :displayname "Them"))
         (ematrix-users (make-hash-table :test #'equal))
         (session (make-ematrix-session :user me :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (events (cl-loop for i from 1 to 3
                          collect (make-ematrix-event :id (format "$%d" i) :type "m.room.message"
                                                      :sender me :origin-server-ts i
                                                      :content `((msgtype . "m.text")
                                                                 (body . ,(format "mine %d" i))))))
         (buffer (ematrix-room--buffer session room "*ematrix read marks test*")))
    (puthash "@them:example.org" them ematrix-users)
    (unwind-protect
        (with-current-buffer buffer
          (dolist (event events)
            (puthash (ematrix-event-id event) event (ematrix-session-events session)))
          (ematrix-room--process-events events)
          (should-not (string-match-p "✓✓" (buffer-string)))
          (cl-flet ((receipt (event-id)
                      (let ((receipt (make-ematrix-event
                                      :type "m.receipt"
                                      :content `((,(intern event-id)
                                                  (m.read (@them:example.org (ts . 10))))))))
                        (ematrix--process-event receipt room session)
                        (ematrix-room--process-events (list receipt))))
                    (line (n)
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward (format "mine %d" n))
                        (list (string-trim-right (buffer-substring-no-properties (point) (line-end-position)))
                              (memq 'ematrix-room-read-by-others
                                    (ensure-list (get-text-property (1- (point)) 'face)))))))
            (receipt "$2")
            (should (equal (car (line 2)) " ✓✓"))
            (should (equal (car (line 1)) ""))
            (should (cadr (line 1)))
            (should-not (cadr (line 3)))
            (should (equal "Read by Them"
                           (save-excursion (goto-char (point-min)) (search-forward "✓✓")
                                           (get-text-property (1- (point)) 'help-echo))))
            ;; Further read: the mark moves.
            (receipt "$3")
            (should (equal (car (line 2)) ""))
            (should (equal (car (line 3)) " ✓✓"))
            (should (cadr (line 3)))))
      (kill-buffer buffer))))

(ert-deftest ematrix-room-toggles ()
  (let* ((ematrix-room-avatars nil)
         (ematrix-room-html t)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (event (make-ematrix-event :id "$m" :type "m.room.message"
                                    :sender (make-ematrix-user :id "@them:example.org")
                                    :origin-server-ts 1
                                    :content '((msgtype . "m.text") (body . "**plain**")
                                               (format . "org.matrix.custom.html")
                                               (formatted_body . "<b>rich</b>"))))
         (one (ematrix-room--buffer session (make-ematrix-room :id "!1" :display-name "One") "*one*"))
         (two (ematrix-room--buffer session (make-ematrix-room :id "!2" :display-name "Two") "*two*")))
    (unwind-protect
        (progn
          (dolist (buffer (list one two))
            (with-current-buffer buffer (ematrix-room--process-events (list event))))
          (with-current-buffer one
            (ematrix-room-toggle-html)
            (should (string-match-p "\\*\\*plain\\*\\*" (buffer-string))))
          (with-current-buffer two
            (should (string-match-p "rich" (buffer-string))))
          ;; Globally: every room, the local settings dropped.
          (with-current-buffer two
            (ematrix-room-toggle-html t))
          (dolist (buffer (list one two))
            (with-current-buffer buffer
              (should-not (local-variable-p 'ematrix-room-html))
              (should (string-match-p "\\*\\*plain\\*\\*" (buffer-string))))))
      (kill-buffer one)
      (kill-buffer two))))

(provide 'ematrix-redaction-tests)

;;; ematrix-redaction-tests.el ends here
