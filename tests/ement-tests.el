;;; ement-tests.el --- Tests for Ement.el                  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Free Software Foundation, Inc.

;; Author: Adam Porter <adam@alphapapa.net>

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

;; 

;;; Code:

(require 'ert)
(require 'map)

(require 'ement-lib)
(require 'ement-room)
(require 'ement-room-list)

;;;; Tests

(ert-deftest ement--format-body-mentions ()
  (let ((room (make-ement-room
               :members (map-into
                         `(("@foo:matrix.org" . ,(make-ement-user :id "@foo:matrix.org"
                                                                  :displayname "foo"))
                           ("@bar:matrix.org" . ,(make-ement-user :id "@bar:matrix.org"
                                                                  :displayname "bar")))
                         '(hash-table :test equal)))))
    (should (equal (ement--format-body-mentions "@foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ement--format-body-mentions "@foo:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ement--format-body-mentions "foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ement--format-body-mentions "@foo and @bar:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a> and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a>: hi"))
    (should (equal (ement--format-body-mentions "foo: how about you and @bar ..." room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: how about you and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a> ..."))
    (should (equal (ement--format-body-mentions "Hello, @foo:matrix.org." room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>."))
    (should (equal (ement--format-body-mentions "Hello, @foo:matrix.org, how are you?" room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>, how are you?"))))

(ert-deftest ement-unread-column-accepts-omitted-counters ()
  (dolist (case '((nil . "")
                  (((notification_count . 6)) . "6:0")
                  (((highlight_count . 2)) . "0:2")
                  (((notification_count . 3) (highlight_count . 1)) . "3:1")
                  (((notification_count . 0) (highlight_count . 0)) . "")))
    (should
     (equal (substring-no-properties
             (ement-room-list-column-format-unread
              (vector (make-ement-room :unread-notifications (car case)) nil)
              nil))
            (cdr case)))))

(ert-deftest ement-user-mentions-respect-structured-mentions ()
  (let ((user (make-ement-user :id "@i:example.org" :username "i")))
    (dolist (case '((((body . "Hello")
                     (m.mentions (user_ids . ["@i:example.org"]))) . t)
                   (((body . "@i:example.org") (m.mentions)) . nil)
                   (((body . "@i:example.org")
                     (m.mentions (user_ids . ["@other:example.org"]))) . nil)
                   (((m.mentions (user_ids . ["@i:example.org"]))) . t)))
      (should (eq (not (null (ement-room--event-mentions-user-p
                             (make-ement-event :content (car case)) user nil)))
                  (cdr case))))))

(ert-deftest ement-user-mentions-do-not-match-inside-words ()
  (let ((user (make-ement-user :id "@i:example.org" :username "i")))
    (cl-letf (((symbol-function 'ement--user-displayname-in)
               (lambda (_room _user) "Alice")))
      (dolist (case '(("This is fine" . nil)
                     ("malice" . nil)
                     ("Hello, Alice!" . t)
                     ("i: hello" . t)
                     ("Hello @i:example.org!" . t)))
        (should (eq (not (null (ement-room--event-mentions-user-p
                               (make-ement-event :content `((body . ,(car case))))
                               user nil)))
                    (cdr case)))))))

(ert-deftest ement-user-mentions-ignore-empty-names-and-html-markup ()
  (let ((user (make-ement-user :id "@i:example.org" :username "")))
    (cl-letf (((symbol-function 'ement--user-displayname-in)
               (lambda (_room _user) "")))
      (should-not (ement-room--event-mentions-user-p
                   (make-ement-event :content '((body . "Hello"))) user nil))))
  (let ((user (make-ement-user :id "@i:example.org" :username "i")))
    (cl-letf (((symbol-function 'ement--user-displayname-in)
               (lambda (_room _user) "@i:example.org")))
      (should-not (ement-room--event-mentions-user-p
                   (make-ement-event :content '((body . "Hello")
                                               (formatted_body . "<i>Hello</i>")))
                   user nil)))))

(ert-deftest ement--room-unread-p-accepts-omitted-counters ()
  (let ((session (make-ement-session :user (make-ement-user :id "@me:example.org")))
        (ement-room-unread-only-counts-notifications t))
    (dolist (case '((nil . nil)
                    (((notification_count . 6)) . t)
                    (((highlight_count . 2)) . t)
                    (((notification_count . 0)) . nil)
                    (((notification_count . 0) (highlight_count . 0)) . nil)))
      (should (eq (cdr case)
                  (and (ement--room-unread-p
                        (make-ement-room :unread-notifications (car case)) session)
                       t))))))

(ert-deftest ement--alias-prompt-uses-server-name ()
  (should (equal "New room alias (e.g. \"foo\" for \"#foo:example.org\"): "
                 (ement--alias-prompt
                  "New room alias"
                  (make-ement-session
                   :server (make-ement-server :name "example.org"
                                              :uri-prefix "https://matrix.example.org"))))))

(ert-deftest ement-room-list-keeps-prev-buffer-point ()
  "Refreshing the room list keeps window point markers (#175, bug#64911)."
  (let* ((ement-sessions nil)
         (inhibit-message t)
         (list-buffer-name "*Ement Room List test*")
         (session (make-ement-session
                   :user (make-ement-user :id "@me:example.org")
                   :server (make-ement-server :name "example.org"
                                              :uri-prefix "https://example.org")
                   :events (make-hash-table :test #'equal))))
    (setf (ement-session-rooms session)
          (cl-loop for i from 1 to 30
                   collect (make-ement-room :id (format "!r%d:example.org" i)
                                            :display-name (format "Room %d" i)
                                            :status 'join :latest-ts (* i 1000)))
          ement-sessions (list (cons "@me:example.org" session)))
    (save-window-excursion
      (unwind-protect
          (progn
            (ement-room-list :buffer-name list-buffer-name
                             :display-buffer-action '(display-buffer-same-window))
            (goto-char (point-max))
            (forward-line -3)
            (let ((pos (point)))
              (switch-to-buffer (get-buffer-create " *ement-test-other*"))
              (ement-room-list :buffer-name list-buffer-name :display-buffer-action nil)
              (should (= pos (marker-position
                              (caddr (assq (get-buffer list-buffer-name)
                                           (window-prev-buffers))))))))
        (kill-buffer list-buffer-name)
        (kill-buffer " *ement-test-other*")))))

(ert-deftest ement-room-list-timestamp-colors-follow-theme ()
  "Enabling a theme recomputes room list timestamp colors (PR #346)."
  (let ((buffer (generate-new-buffer " *ement-room-list-theme-test*"))
        (ement-sessions nil))
    (unwind-protect
        (with-current-buffer buffer
          (ement-room-list-mode)
          (setq-local ement-room-list-timestamp-colors 'stale)
          (custom-declare-theme 'ement-test-theme nil)
          (put 'ement-test-theme 'theme-settings nil)
          (unwind-protect
              (enable-theme 'ement-test-theme)
            (disable-theme 'ement-test-theme))
          (should (vectorp ement-room-list-timestamp-colors)))
      (kill-buffer buffer))))

;;; Spoilers

(ert-deftest ement-room--org-spoiler-fallback ()
  (should
   (equal "~[[spoiler:][literal]]~ [Spoiler]"
          (ement-room--org-spoiler-fallback
           "~[[spoiler:][literal]]~ [[spoiler:][hidden]]"))))

(ert-deftest ement-room-send-org-filter-spoiler ()
  (let* ((room (make-ement-room))
         (content (ement-alist
                   "msgtype" "m.text"
                   "body" (concat "before [[spoiler:][plain]] and "
                                  "[[spoiler:a \\] & \" reason][*secret*]] after")))
         (filtered (ement-room-send-org-filter content room))
         (formatted-body (alist-get "formatted_body" filtered nil nil #'equal)))
    (should (equal "before [Spoiler] and [Spoiler: a ] & \" reason] after"
                   (alist-get "body" filtered nil nil #'equal)))
    (should (string-match-p
             (regexp-quote "<span data-mx-spoiler=\"\">plain</span>")
             formatted-body))
    (should
     (string-match-p
      (regexp-quote
       "<span data-mx-spoiler=\"a ] &amp; &quot; reason\"><b>secret</b></span>")
      formatted-body))))

(ert-deftest ement-room--normalize-spoiler-attributes ()
  (with-temp-buffer
    (insert
     (concat "<span title=\"foo data-mx-spoiler bar\">visible</span>"
             "<span title='data-mx-spoiler' "
             "data-mx-spoiler>hidden</span>"
             "<span data-mx-spoiler = \"reason\">reasoned</span>"))
    (ement-room--normalize-spoiler-attributes)
    (should
     (equal
      (concat "<span title=\"foo data-mx-spoiler bar\">visible</span>"
              "<span title='data-mx-spoiler' "
              "data-mx-spoiler=\"\">hidden</span>"
              "<span data-mx-spoiler = \"reason\">reasoned</span>")
      (buffer-string)))))

(ert-deftest ement-room--render-spoiler ()
  ;; Spoiler normalization must not disturb ordinary HTML rendering.
  (should (equal "visible" (ement-room--render-html "<p>visible</p>")))
  ;; Rich contents keep their original buttons after revelation.
  (let ((rendered
         (ement-room--render-html
          (concat "<span data-mx-spoiler><strong>"
                  "<a href=\"https://example.org\">secret</a>"
                  "</strong></span>"))))
    (with-temp-buffer
      (insert rendered)
      (goto-char (point-min))
      (search-forward "secret")
      (let* ((pos (- (point) (length "secret")))
             (button (button-at pos))
             (mask (get-text-property pos 'display)))
        (should button)
        (should (stringp mask))
        (should (string-blank-p (substring-no-properties mask)))
        (should (equal "https://example.org" (get-text-property pos 'shr-url)))
        (ement-room--reveal-spoiler button)
        (should-not (get-text-property pos 'display))
        (should (equal "https://example.org" (get-text-property pos 'shr-url)))
        (should (button-at pos)))))
  ;; Plain revealed contents remain a button so the spoiler can be hidden again.
  (let ((rendered
         (ement-room--render-html
          "<span data-mx-spoiler=\"reason\">plain secret</span>")))
    (with-temp-buffer
      (insert rendered)
      (goto-char (point-min))
      (let* ((button (button-at (point)))
             (mask (get-text-property (point) 'display))
             (reason-pos (string-match-p (regexp-quote "reason") mask)))
        (should button)
        (should reason-pos)
        (should-not (equal (get-text-property 0 'face mask)
                           (get-text-property reason-pos 'face mask)))
        ;; Exercise normal button activation so button callback arguments are tested.
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)
        (button-activate button)
        (should-not (buffer-modified-p))
        (should-not (get-text-property (point) 'display))
        (let ((rehide-button (button-at (point))))
          (should rehide-button)
          (button-activate rehide-button)
          (should-not (buffer-modified-p))
          (should (stringp (get-text-property (point) 'display))))))))

(ert-deftest ement-room--render-nested-spoiler ()
  (let ((rendered
         (ement-room--render-html
          (concat "<span data-mx-spoiler=\"outer\">outer "
                  "<span data-mx-spoiler=\"inner\">inner</span></span>"))))
    (with-temp-buffer
      (insert rendered)
      (goto-char (point-min))
      (search-forward "inner")
      (let* ((inner-pos (- (point) (length "inner")))
             (outer-button (button-at (point-min))))
        (should (string-match-p
                 (rx "outer")
                 (substring-no-properties (get-text-property inner-pos 'display))))
        (ement-room--reveal-spoiler outer-button)
        (let ((inner-mask (get-text-property inner-pos 'display)))
          (should (stringp inner-mask))
          (should (string-match-p (rx "inner") (substring-no-properties inner-mask)))
          (let ((inner-button (button-at inner-pos)))
            (should inner-button)
            (ement-room--reveal-spoiler inner-button)
            (should-not (get-text-property inner-pos 'display))))))))

(provide 'ement-tests)

;;; ement-tests.el ends here
