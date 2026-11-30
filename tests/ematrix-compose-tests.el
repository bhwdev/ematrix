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

(ert-deftest ematrix-attachment-tags-split ()
  (should (equal '("Look:" ("image" . "/tmp/a.png") ("file" . "~/b.pdf") "and that's all")
                 (ematrix-room--split-attachments
                  "Look: [image: /tmp/a.png]\n[file: ~/b.pdf ]  and that's all  ")))
  (should (equal '(("image" . "/tmp/a.png"))
                 (ematrix-room--split-attachments " [image: /tmp/a.png] "))))

(ert-deftest ematrix-attachments-sent-in-order ()
  (let* ((dir (make-temp-file "ematrix-attach-" t))
         (image (expand-file-name "a.png" dir))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (sent nil))
    (unwind-protect
        (progn
          (write-region "" nil image)
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'run-at-time) (lambda (_ _ fn &rest args) (apply fn args)))
                    ((symbol-function 'ematrix-room--send-message)
                     (lambda (_room _session body _formatted replying-to)
                       (push (list 'text body replying-to) sent)))
                    ((symbol-function 'ematrix-room-send-file)
                     (lambda (file _body _room _session &rest args)
                       (should ematrix-room--upload-confirmed)
                       (push (list 'file file (plist-get args :msgtype)) sent)
                       (funcall (plist-get args :then)))))
            (ematrix-room-send-message room session
                                       :body (format "Before [image: %s] after" image)
                                       :replying-to-event 'parent))
          (should (equal (reverse sent)
                         `((text "Before" parent) (file ,image "m.image") (text "after" nil))))
          ;; A file that cannot be read stops it all.
          (should-error (ematrix-room-send-message room session :body "x [file: /no/such/file]")
                        :type 'user-error))
      (delete-directory dir t))))

(ert-deftest ematrix-shrink-image ()
  (let ((ran nil))
    (cl-letf (((symbol-function 'ematrix-room--image-dimensions) (lambda (_) '(4000 . 3000)))
              ((symbol-function 'executable-find) (lambda (name) (when (equal name "magick") "/bin/magick")))
              ((symbol-function 'call-process)
               (lambda (program _in _out _display &rest args)
                 (push (cons program args) ran)
                 (write-region "" nil (car (last args)))
                 0)))
      (pcase-let ((`(,file . ,cleanup) (ematrix-room--shrink-image "/tmp/photo.jpg" 1920)))
        (should (equal "photo.jpg" (file-name-nondirectory file)))
        (should-not (equal "/tmp/photo.jpg" file))
        (should (member "1920x1920>" (car ran)))
        (should (file-exists-p file))
        (funcall cleanup)
        (should-not (file-exists-p file)))
      ;; Small enough already, or not shrinkable.
      (should (equal '("/tmp/photo.jpg") (ematrix-room--shrink-image "/tmp/photo.jpg" 5000)))
      (should (equal '("/tmp/anim.gif") (ematrix-room--shrink-image "/tmp/anim.gif" 100)))
      (should (= 1 (length ran))))
    ;; No ImageMagick.
    (cl-letf (((symbol-function 'ematrix-room--image-dimensions) (lambda (_) nil))
              ((symbol-function 'executable-find) #'ignore)
              (inhibit-message t))
      (should (equal '("/tmp/photo.jpg") (ematrix-room--shrink-image "/tmp/photo.jpg" 100))))))

(ert-deftest ematrix-dired-attach-picks-files ()
  (require 'dired)
  (let* ((dir (file-name-as-directory (make-temp-file "ematrix-pick-" t)))
         (target (generate-new-buffer "*ematrix compose test*")))
    (unwind-protect
        (progn
          (dolist (name '("a.png" "b.txt" "c.txt"))
            (write-region "" nil (expand-file-name name dir)))
          (set-buffer
           (with-current-buffer target
             (insert "Here:")
             (cl-letf (((symbol-function 'dired-other-window) #'dired)
                       (inhibit-message t))
               (ematrix-room-attach-dired dir))
             ;; The dired buffer.
             (current-buffer)))
          (should ematrix-dired-attach-mode)
          (dired-goto-file (expand-file-name "a.png" dir))
          (dired-mark 1)
          (dired-goto-file (expand-file-name "c.txt" dir))
          (dired-mark 1)
          (call-interactively #'ematrix-dired-attach-marked)
          (should (eq (current-buffer) target))
          (should (equal (format "Here: [image: %sa.png] [file: %sc.txt]"
                                 (abbreviate-file-name dir) (abbreviate-file-name dir))
                         (with-current-buffer target (buffer-string)))))
      (kill-buffer target)
      (dolist (buffer (buffer-list))
        (when (equal (buffer-local-value 'default-directory buffer) dir)
          (kill-buffer buffer)))
      (delete-directory dir t))))

(ert-deftest ematrix-faces-html ()
  (let ((code (concat (propertize "(defun" 'ematrix-face '(:foreground "#AA0000" :weight bold))
                      " f () "
                      (propertize "\"<x>\"" 'ematrix-face '(:foreground "#00aa00" :slant italic))
                      ")\n  nil")))
    (should-not (ematrix--faces-html "plain\ntext" 'ematrix-face))
    (should (equal (concat "Look:<pre><code>"
                           "<strong><span data-mx-color=\"#aa0000\">(defun</span></strong> f () "
                           "<em><span data-mx-color=\"#00aa00\">&quot;&lt;x&gt;&quot;</span></em>)"
                           "</code></pre>  nil<br />end")
                   ;; The second line has no faces: it is text.
                   (ematrix--faces-html (concat "Look:\n" code "\nend") 'ematrix-face)))))

(ert-deftest ematrix-yank-keeps-faces ()
  (let* ((yanked (concat (propertize "red" 'face '(:foreground "#ff0000")) " "
                         (propertize "background only" 'face '(:background "#ffff00"))))
         (kept (ematrix-room--yank-keep-faces yanked)))
    (should (equal '(:foreground "#ff0000") (get-text-property 0 'ematrix-face kept)))
    (should (equal '(:foreground "#ff0000") (get-text-property 0 'font-lock-face kept)))
    ;; Faces that show nothing sendable are not kept.
    (should-not (get-text-property 5 'ematrix-face kept))
    (let ((ematrix-room-yank-faces nil))
      (should-not (get-text-property 0 'ematrix-face (ematrix-room--yank-keep-faces yanked))))
    ;; Yanked into a compose buffer: what is sent.
    (with-temp-buffer
      (insert "\n  ")
      (let ((yank-transform-functions '(ematrix-room--yank-keep-faces)))
        (insert-for-yank (concat "x " (propertize "red" 'face '(:foreground "#ff0000")))))
      (insert "\n")
      (should (equal "<pre><code>x <span data-mx-color=\"#ff0000\">red</span></code></pre>"
                     (ematrix-room--compose-faces-html))))))

(provide 'ematrix-compose-tests)

;;; ematrix-compose-tests.el ends here
