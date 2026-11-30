;;; ematrix-compose-tests.el --- Tests for composing messages  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'shr)

(ert-deftest ematrix-light-markup ()
  (should-not (ematrix--light-markup-html "plain text, a/b/c paths and 2*3*4"))
  (should (equal "<strong>bold</strong> and <em>it</em> and <code>co*de* /x/</code>"
                 (ematrix--light-markup-html "**bold** and /it/ and `co*de* /x/`")))
  (should (equal "see <a href=\"https://x.org/a/b\">https://x.org/a/b</a>."
                 (ematrix--light-markup-html "see https://x.org/a/b.")))
  (should (equal "<del>gone</del> &lt;tag&gt; &amp; x"
                 (ematrix--light-markup-html "~~gone~~ <tag> & x")))
  (should (equal "before<pre><code class=\"language-elisp\">(+ 1 2)\n(* 3 4)</code></pre>after<br />end"
                 (ematrix--light-markup-html "before\n```elisp\n(+ 1 2)\n(* 3 4)\n```\nafter\nend"))))

(defun ematrix-compose-tests--room (&rest state)
  "Return a room with Alice as member, and STATE events."
  (let ((room (make-ematrix-room :id "!r:example.org" :display-name "Room" :state state))
        (alice (make-ematrix-user :id "@alice:example.org" :displayname "Alice")))
    (puthash "@alice:example.org" alice (ematrix-room-members room))
    (puthash alice "Alice" (ematrix-room-displaynames room))
    (setf (alist-get 'fetched-members-p (ematrix-room-local room)) t)
    room))

(ert-deftest ematrix-light-markup-filter-keeps-mentions ()
  (let* ((room (ematrix-compose-tests--room))
         (content (ematrix--message-content room "**hi** @alice:example.org" nil
                                            #'ematrix-room-send-light-markup-filter)))
    (should (equal "org.matrix.custom.html" (alist-get "format" content nil nil #'equal)))
    (should (string-match-p "<strong>hi</strong> <a href=\"https://matrix.to/#/@alice:example.org\">"
                            (alist-get "formatted_body" content nil nil #'equal)))
    ;; No markup: as without the filter.
    (should (equal (ematrix--message-content room "just text" nil)
                   (ematrix--message-content room "just text" nil
                                             #'ematrix-room-send-light-markup-filter)))))

(ert-deftest ematrix-bridged-rooms-get-plain-text ()
  (let* ((bridge (make-ematrix-event :type "m.bridge" :state-key "telegram-bridge"
                                     :content '((protocol (id . "telegram")))))
         (room (ematrix-compose-tests--room bridge))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :transaction-id 1))
         (sent nil))
    (should (equal '("telegram") (ematrix--room-bridge-protocols room)))
    (should (ematrix--room-plain-p room))
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session _endpoint &rest args)
                 (setf sent (json-parse-string (plist-get args :data) :object-type 'alist)))))
      (ematrix-send-message room session :body "**hi** @alice:example.org"
        :filter #'ematrix-room-send-light-markup-filter))
    (should-not (alist-get 'formatted_body sent))
    (should-not (alist-get 'format sent))
    (should (equal "**hi** @alice:example.org" (alist-get 'body sent)))
    ;; Mentions are still intentional.
    (let ((ematrix-plain-bridges nil))
      (should-not (ematrix--room-plain-p room)))))

(ert-deftest ematrix-mention-completion ()
  (let ((room (ematrix-compose-tests--room)))
    (with-temp-buffer
      (setq-local ematrix-room room
                  ematrix-session (make-ematrix-session))
      (insert "hello @Al")
      (pcase-let ((`(,beg ,end ,table . ,props) (ematrix-room--complete-mention-at-point)))
        (should (= beg 7))
        (should (= end (point)))
        (should (member "@Alice" table))
        (should (member "@alice:example.org" table))
        (should (member "@room" table))
        (should (equal "  @alice:example.org" (funcall (plist-get props :annotation-function) "@Alice")))
        ;; Completing the name inserts the ID.
        (delete-region beg end)
        (insert "@Alice")
        (funcall (plist-get props :exit-function) "@Alice" 'finished)
        (should (equal "hello @alice:example.org" (buffer-string)))))
    ;; Not in the middle of a word (an email address).
    (with-temp-buffer
      (setq-local ematrix-room room)
      (insert "me@exa")
      (should-not (ematrix-room--complete-mention-at-point)))))

(ert-deftest ematrix-mention-auto-complete-on-fresh-at ()
  (let ((completed 0))
    (cl-letf (((symbol-function 'completion-at-point) (lambda () (cl-incf completed))))
      (with-temp-buffer
        (insert "@")
        (ematrix-room--maybe-complete-mention)
        (insert " x@")
        (ematrix-room--maybe-complete-mention)
        (insert " @")
        (ematrix-room--maybe-complete-mention)
        (let ((ematrix-room-mention-auto-complete nil))
          (insert " @")
          (ematrix-room--maybe-complete-mention))))
    (should (= 2 completed))))

(ert-deftest ematrix-compose-preview ()
  (let ((room (ematrix-compose-tests--room)))
    (with-temp-buffer
      (setq-local ematrix-room room
                  ematrix-room-send-message-filter #'ematrix-room-send-light-markup-filter)
      (insert "**Hello** @alice:example.org")
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (let ((shr-width 80) (shr-use-fonts nil))
          (ematrix-room-compose-preview)))
      (with-current-buffer "*Ematrix preview*"
        (let ((text (buffer-string)))
          (should (string-match-p "^Hello Alice$" text))
          (should (string-match-p "Plain body\n\n\\*\\*Hello\\*\\* @alice:example.org" text))
          (should (string-match-p "Mentions: @alice:example.org" text)))
        (goto-char (point-min))
        (search-forward "Hello")
        (should (memq 'bold (ensure-list (get-text-property (1- (point)) 'face)))))
      (kill-buffer "*Ematrix preview*"))))

(provide 'ematrix-compose-tests)

;;; ematrix-compose-tests.el ends here
