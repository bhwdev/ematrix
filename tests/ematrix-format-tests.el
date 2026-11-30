;;; ematrix-format-tests.el --- Characterization tests for message formatting  -*- lexical-binding: t; -*-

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

;; Pins down how message bodies are rendered to text, so that later
;; changes to rendering are deliberate.

;;; Code:

(require 'ert)

(require 'ematrix)

(defun ematrix-format-tests--session ()
  "Return a fresh session struct for tests."
  (make-ematrix-session
   :user (make-ematrix-user :id "@me:example.org")
   :server (make-ematrix-server :name "example.org" :uri-prefix "https://example.org")
   :transaction-id 1
   :events (make-hash-table :test #'equal)))

(defun ematrix-format-tests--body (content)
  "Return the formatted body of a message with CONTENT, without properties."
  (substring-no-properties
   (ematrix-room--format-message-body
    (make-ematrix-event :id "$event" :type "m.room.message"
                      :sender (make-ematrix-user :id "@bob:example.org")
                      :origin-server-ts 1000 :content content)
    (ematrix-format-tests--session))))

(ert-deftest ematrix-format-plain-text ()
  (should (equal "hello"
                 (ematrix-format-tests--body '((msgtype . "m.text") (body . "hello"))))))

(ert-deftest ematrix-format-html ()
  (should (equal "bold text"
                 (ematrix-format-tests--body
                  '((msgtype . "m.text") (body . "**bold** text")
                    (format . "org.matrix.custom.html")
                    (formatted_body . "<b>bold</b> text"))))))

(ert-deftest ematrix-format-edit-uses-new-content ()
  (should (equal "new [edited]"
                 (ematrix-format-tests--body
                  '((msgtype . "m.text") (body . "* new")
                    (m.new_content (msgtype . "m.text") (body . "new"))
                    (m.relates_to (rel_type . "m.replace") (event_id . "$original")))))))

(ert-deftest ematrix-format-file ()
  ;; No caption: the name is shown once (ement showed it twice; see MSC2530).
  (should (equal "[file: f.pdf (application/pdf) (2k)] "
                 (ematrix-format-tests--body
                  '((msgtype . "m.file") (body . "f.pdf") (filename . "f.pdf")
                    (info (size . 2048) (mimetype . "application/pdf"))
                    (url . "mxc://example.org/abc"))))))

(ert-deftest ematrix-format-body-face-variable-pitch-first ()
  "The variable-pitch face takes precedence, and prism colors still apply (PR #307)."
  (let* ((ematrix-room-use-variable-pitch t)
         (ematrix-room-prism 'both)
         (session (ematrix-format-tests--session))
         (sender (make-ematrix-user :id "@bob:example.org" :message-color "#123456"))
         (event (make-ematrix-event :id "$event" :type "m.room.message" :sender sender
                                  :origin-server-ts 1000
                                  :content '((msgtype . "m.text") (body . "hello"))))
         (face (ematrix-room--event-body-face event (make-ematrix-room :id "!r:example.org") session)))
    (should (eq ematrix-room-variable-pitch-face (car (plist-get face :inherit))))
    (should (memq 'ematrix-room-message-text (plist-get face :inherit)))
    (should (equal "#123456" (plist-get face :foreground)))))

;;;; Replies

(ert-deftest ematrix-format-reply-fallbacks-are-stripped ()
  (should (equal '("my reply" . "<b>my</b> reply")
                 (ematrix-room--strip-reply-fallback
                  "> <@bob:x> hi\n> there\n\nmy reply"
                  "<mx-reply><blockquote>hi there</blockquote></mx-reply><b>my</b> reply")))
  ;; A message that only starts with a quote is not a fallback without both.
  (should (equal '("plain" . nil) (ematrix-room--strip-reply-fallback "plain" nil))))

(ert-deftest ematrix-format-reply-quotes-the-message-replied-to ()
  (let* ((session (ematrix-format-tests--session))
         (bob (make-ematrix-user :id "@bob:example.org" :displayname "Bob"))
         (room (make-ematrix-room :id "!r:example.org"))
         (parent (make-ematrix-event :id "$parent" :type "m.room.message" :sender bob
                                     :origin-server-ts 1
                                     :content '((msgtype . "m.text") (body . "the question"))))
         (reply (make-ematrix-event
                 :id "$reply" :type "m.room.message" :sender bob :origin-server-ts 2
                 :content '((msgtype . "m.text") (body . "> <@bob:example.org> the question\n\nthe answer")
                            (m.relates_to (m.in_reply_to (event_id . "$parent")))))))
    (puthash "$parent" parent (ematrix-session-events session))
    (let ((ematrix-room room))
      (should (equal "↪ Bob: the question\nthe answer"
                     (substring-no-properties (ematrix-room--format-message-body reply session)))))
    ;; Not seen yet: fetched (through the proxy, decrypted), once.
    (remhash "$parent" (ematrix-session-events session))
    (let ((ematrix-room room)
          (ematrix-room--fetching-events nil)
          (fetched 0))
      (cl-letf (((symbol-function 'ematrix-api)
                 (lambda (_session endpoint &rest _)
                   (should (equal endpoint "rooms/%21r%3Aexample.org/event/%24parent"))
                   (cl-incf fetched))))
        (should (string-prefix-p "↪ [In reply to"
                                 (ematrix-room--format-message-body reply session)))
        (ematrix-room--format-message-body reply session)
        (should (= 1 fetched))))))

(ert-deftest ematrix-format-replies-send-no-fallback ()
  (let* ((session (ematrix-format-tests--session))
         (bob (make-ematrix-user :id "@bob:example.org" :displayname "Bob"))
         (room (make-ematrix-room :id "!r:example.org"))
         (parent (make-ematrix-event :id "$parent" :type "m.room.message" :sender bob
                                     :content '((msgtype . "m.text") (body . "q"))))
         (data (ematrix--add-reply (ematrix-alist "msgtype" "m.text" "body" "a")
                                   parent room session)))
    (should (equal "a" (alist-get "body" data nil nil #'equal)))
    (should (equal "$parent" (map-nested-elt (alist-get "m.relates_to" data nil nil #'equal)
                                             '("m.in_reply_to" "event_id"))))
    (should (equal ["@bob:example.org"]
                   (map-elt (alist-get "m.mentions" data nil nil #'equal) "user_ids")))
    ;; A reply to oneself mentions nobody.
    (let ((own (ematrix--add-reply (ematrix-alist "msgtype" "m.text" "body" "a")
                                   (make-ematrix-event :id "$own" :type "m.room.message"
                                                       :sender (ematrix-session-user session)
                                                       :content '((body . "q")))
                                   room session)))
      (should (equal [] (map-elt (alist-get "m.mentions" own nil nil #'equal) "user_ids"))))))

;;;; Intentional mentions

(defun ematrix-format-tests--room-with-foo ()
  "Return a room whose members include @foo:matrix.org."
  (make-ematrix-room
   :id "!r:example.org"
   :members (map-into `(("@foo:matrix.org" . ,(make-ematrix-user :id "@foo:matrix.org"
                                                               :displayname "foo")))
                      '(hash-table :test equal))))

(defun ematrix-format-tests--sent (fn)
  "Call FN with `ematrix-api' stubbed; return the JSON it would send, parsed."
  (let (data)
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session _endpoint &rest args) (setf data (plist-get args :data)))))
      (funcall fn))
    (json-parse-string data :object-type 'alist :array-type 'list)))

(ert-deftest ematrix-format-messages-carry-their-mentions ()
  (let ((session (ematrix-format-tests--session))
        (room (ematrix-format-tests--room-with-foo)))
    (let ((sent (ematrix-format-tests--sent
                 (lambda () (ematrix-send-message room session :body "@foo: <hi> & bye")))))
      (should (equal '("@foo:matrix.org") (map-nested-elt sent '(m.mentions user_ids))))
      (should (equal "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: &lt;hi&gt; &amp; bye"
                     (alist-get 'formatted_body sent))))
    ;; No mention: no HTML, and an empty "m.mentions".
    (let ((sent (ematrix-format-tests--sent
                 (lambda () (ematrix-send-message room session :body "hello")))))
      (should (equal '((user_ids)) (alist-get 'm.mentions sent)))
      (should-not (alist-get 'formatted_body sent)))
    (let ((sent (ematrix-format-tests--sent
                 (lambda () (ematrix-send-message room session :body "@room, news")))))
      (should (eq t (map-nested-elt sent '(m.mentions room)))))))

(ert-deftest ematrix-format-edits-mention-only-new-users ()
  (let* ((session (ematrix-format-tests--session))
         (room (ematrix-format-tests--room-with-foo))
         (original (make-ematrix-event
                    :id "$o" :type "m.room.message" :sender (ematrix-session-user session)
                    :content '((body . "hi") (m.mentions (user_ids . ["@foo:matrix.org"])))))
         (sent (ematrix-format-tests--sent
                (lambda ()
                  (cl-letf (((symbol-function 'ematrix--original-event-for)
                             (lambda (event _session) event)))
                    (ematrix-room-edit-message original room session "@foo: hi again"))))))
    (should (equal "* @foo: hi again" (alist-get 'body sent)))
    (should (equal "@foo: hi again" (map-nested-elt sent '(m.new_content body))))
    (should (equal '("@foo:matrix.org") (map-nested-elt sent '(m.new_content m.mentions user_ids))))
    ;; @foo was mentioned already: the edit notifies nobody.
    (should (equal '((user_ids)) (alist-get 'm.mentions sent)))))

;;;; Other kinds of messages

(ert-deftest ematrix-format-location ()
  (let ((formatted (ematrix-format-tests--body
                    '((msgtype . "m.location") (body . "Here")
                      (geo_uri . "geo:51.5008,-0.1247;u=35")))))
    (should (equal "Here [location: 51.5008, -0.1247]" formatted))))

(ert-deftest ematrix-format-sticker ()
  (let* ((ematrix-room-images nil)
         (ematrix-room (make-ematrix-room :id "!r:example.org"))
         (sticker (make-ematrix-event
                   :id "$s" :type "m.sticker" :sender (make-ematrix-user :id "@bob:example.org")
                   :origin-server-ts 1
                   :content '((body . "A cat") (url . "mxc://example.org/cat")
                              (info (mimetype . "image/png"))))))
    (should (string-match-p "A cat .*image"
                            (substring-no-properties
                             (ematrix-room--format-message-body
                              sticker (ematrix-format-tests--session)))))))

;;;; Encryption

(ert-deftest ematrix-format-trust-marks ()
  (cl-flet ((mark (state)
              (when-let* ((mark (ematrix-room--trust-mark
                                 (make-ematrix-event
                                  :unsigned `((io.github.bhwdev.ematrix.e2ee
                                               (decrypted . t)
                                               (encryption_info (verification_state . ,state))))))))
                (substring-no-properties mark))))
    (should (equal "✓" (mark "Verified")))
    (should (equal "⚠" (mark '((Unverified . "UnverifiedIdentity")))))
    (should (equal "⚠" (mark '((Unverified . ((None . "MissingDevice")))))))
    (should (equal "✗" (mark '((Unverified . "VerificationViolation"))))))
  ;; Unencrypted: no mark.
  (should-not (ematrix-room--trust-mark (make-ematrix-event))))

(ert-deftest ematrix-format-trust-marks-shown-when-on ()
  (let* ((session (ematrix-format-tests--session))
         (event (make-ematrix-event
                 :id "$e" :type "m.room.message" :sender (make-ematrix-user :id "@bob:example.org")
                 :origin-server-ts 1 :content '((msgtype . "m.text") (body . "hi"))
                 :unsigned '((io.github.bhwdev.ematrix.e2ee (decrypted . t)
                                                            (encryption_info (verification_state . "Verified")))))))
    (let ((ematrix-room-trust-marks nil))
      (should (equal "hi" (substring-no-properties (ematrix-room--format-message-body event session)))))
    (let ((ematrix-room-trust-marks t))
      (should (equal "hi ✓" (substring-no-properties (ematrix-room--format-message-body event session)))))))

;;;; Media

(ert-deftest ematrix-format-voice-messages ()
  (should (equal "▁▄█" (ematrix-room--waveform [0 512 1024] 3)))
  (should (equal "" (ematrix-room--waveform [] 3)))
  (let ((formatted (ematrix-format-tests--body
                    '((msgtype . "m.audio") (body . "Voice message") (url . "mxc://x/v")
                      (info (duration . 75000) (mimetype . "audio/ogg"))
                      (org.matrix.msc1767.audio (duration . 75000) (waveform . [0 1024]))
                      (org.matrix.msc3245.voice)))))
    (should (string-match-p "\\[▶ voice message 1:15\\] ▁█" formatted))))

(ert-deftest ematrix-format-video-thumbnail ()
  (let* ((ematrix-room-images t)
         (ematrix-room (make-ematrix-room :id "!r:example.org"))
         (session (ematrix-format-tests--session))
         (video (make-ematrix-event
                 :id "$v" :type "m.room.message" :sender (make-ematrix-user :id "@bob:example.org")
                 :origin-server-ts 1
                 :content '((msgtype . "m.video") (body . "clip.mp4") (url . "mxc://x/v")
                            (info (mimetype . "video/mp4") (thumbnail_url . "mxc://x/t")))))
         (requested nil))
    (cl-letf (((symbol-function 'ematrix--media-request)
               (lambda (mxc &rest _) (push mxc requested))))
      (should (string-match-p "▶ video: clip.mp4"
                              (substring-no-properties (ematrix-room--format-message-body video session))))
      (ematrix-room--format-message-body video session))
    ;; Fetched once.
    (should (equal '("mxc://x/t") requested))))

(ert-deftest ematrix-format-images-emacs-can-show-are-kept ()
  (let ((png (base64-decode-string
              "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")))
    (should (eq png (ematrix-room--displayable-image png)))))

(ert-deftest ematrix-format-ement-reply-fallbacks-are-stripped-whole ()
  "Ement.el's fallback quoted a multi-line parent without \"> \" on later lines."
  (let ((body "> <@me:x> line one\nline two\n\nmy reply")
        (parent (make-ematrix-event :id "$p" :content '((body . "line one\nline two")))))
    ;; With the parent loaded: exactly.
    (should (equal '("my reply" . nil)
                   (ematrix-room--strip-reply-fallback body nil parent)))
    ;; Without it, from the HTML: what follows its <mx-reply>.
    (should (equal '("my reply" . "my reply")
                   (ematrix-room--strip-reply-fallback
                    body "<mx-reply><blockquote>line one<br>line two</blockquote></mx-reply>\nmy reply")))
    ;; An Org export of the fallback's lines cannot be stripped: plain body.
    (should (equal '("my reply" . nil)
                   (ematrix-room--strip-reply-fallback
                    "> <@me:x> line one\n\nmy reply"
                    "<blockquote>\n<p>&lt;@me:x&gt; line one</p>\n</blockquote>\n<p>my reply</p>")))))

(defun ematrix-format-tests--edited-reply (session)
  "Put a reply and its parent in SESSION; return an edit of the reply.
The reply has Ement.el's fallback; the edit, sent before it was
stripped when editing, carries it in its new content."
  (let ((me (make-ematrix-user :id "@me:example.org" :displayname "Me"))
        (bob (make-ematrix-user :id "@bob:example.org" :displayname "Bob")))
    (puthash "$parent" (make-ematrix-event
                        :id "$parent" :type "m.room.message" :sender bob :origin-server-ts 1
                        :content '((msgtype . "m.text") (body . "the question\nin two lines")))
             (ematrix-session-events session))
    (puthash "$reply" (make-ematrix-event
                       :id "$reply" :type "m.room.message" :sender me :origin-server-ts 2
                       :content '((msgtype . "m.text")
                                  (body . "> <@bob:example.org> the question\nin two lines\n\nthe answr")
                                  (m.relates_to (m.in_reply_to (event_id . "$parent")))))
             (ematrix-session-events session))
    (make-ematrix-event
     :id "$edit" :type "m.room.message" :sender me :origin-server-ts 3
     :content '((msgtype . "m.text")
                (body . "* > <@bob:example.org> the question\nin two lines\n\nthe answer")
                (m.new_content (msgtype . "m.text")
                               (body . "> <@bob:example.org> the question\nin two lines\n\nthe answer"))
                (m.relates_to (rel_type . "m.replace") (event_id . "$reply"))))))

(ert-deftest ematrix-format-edited-reply-keeps-its-quote ()
  "An edit of a reply is shown as a reply: the quote, then the new text."
  (let* ((session (ematrix-format-tests--session))
         (edit (ematrix-format-tests--edited-reply session))
         (ematrix-room (make-ematrix-room :id "!r:example.org")))
    (should (equal "↪ Bob: the question in two lines\nthe answer [edited]"
                   (substring-no-properties (ematrix-room--format-message-body edit session))))))

(ert-deftest ematrix-format-editing-a-reply-offers-its-own-text ()
  "Editing a reply, or an edit of one, offers the reply's text alone."
  (let* ((session (ematrix-format-tests--session))
         (edit (ematrix-format-tests--edited-reply session))
         (reply (gethash "$reply" (ematrix-session-events session)))
         (ematrix-session session))
    (dolist (event (list reply edit))
      (with-temp-buffer
        (let ((ematrix-ewoc (ewoc-create #'ignore)))
          (ewoc-enter-last ematrix-ewoc event)
          (goto-char (point-min))
          (should (equal (list event (if (eq event reply) "the answr" "the answer"))
                         (ematrix-room-edit-message-prepare))))))))

(provide 'ematrix-format-tests)

;;; ematrix-format-tests.el ends here
