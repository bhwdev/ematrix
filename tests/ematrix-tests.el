;;; ematrix-tests.el --- Tests for Ematrix.el                  -*- lexical-binding: t; -*-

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

(require 'ematrix-lib)
(require 'ematrix-room)
(require 'ematrix-room-list)
(require 'ematrix-search)

;;;; Tests

(ert-deftest ematrix--format-body-mentions ()
  (let ((room (make-ematrix-room
               :members (map-into
                         `(("@foo:matrix.org" . ,(make-ematrix-user :id "@foo:matrix.org"
                                                                  :displayname "foo"))
                           ("@bar:matrix.org" . ,(make-ematrix-user :id "@bar:matrix.org"
                                                                  :displayname "bar")))
                         '(hash-table :test equal)))))
    (should (equal (ematrix--format-body-mentions "@foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ematrix--format-body-mentions "@foo:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ematrix--format-body-mentions "foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (ematrix--format-body-mentions "@foo and @bar:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a> and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a>: hi"))
    (should (equal (ematrix--format-body-mentions "foo: how about you and @bar ..." room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: how about you and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a> ..."))
    (should (equal (ematrix--format-body-mentions "Hello, @foo:matrix.org." room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>."))
    (should (equal (ematrix--format-body-mentions "Hello, @foo:matrix.org, how are you?" room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>, how are you?"))))

(ert-deftest ematrix-unread-column-accepts-omitted-counters ()
  (dolist (case '((nil . "")
                  (((notification_count . 6)) . "6:0")
                  (((highlight_count . 2)) . "0:2")
                  (((notification_count . 3) (highlight_count . 1)) . "3:1")
                  (((notification_count . 0) (highlight_count . 0)) . "")))
    (should
     (equal (substring-no-properties
             (ematrix-room-list-column-format-unread
              (vector (make-ematrix-room :unread-notifications (car case)) nil)
              nil))
            (cdr case)))))

(ert-deftest ematrix-user-mentions-respect-structured-mentions ()
  (let ((user (make-ematrix-user :id "@i:example.org" :username "i")))
    (dolist (case '((((body . "Hello")
                     (m.mentions (user_ids . ["@i:example.org"]))) . t)
                   (((body . "@i:example.org") (m.mentions)) . nil)
                   (((body . "@i:example.org")
                     (m.mentions (user_ids . ["@other:example.org"]))) . nil)
                   (((m.mentions (user_ids . ["@i:example.org"]))) . t)))
      (should (eq (not (null (ematrix-room--event-mentions-user-p
                             (make-ematrix-event :content (car case)) user nil)))
                  (cdr case))))))

(ert-deftest ematrix-user-mentions-do-not-match-inside-words ()
  (let ((user (make-ematrix-user :id "@i:example.org" :username "i")))
    (cl-letf (((symbol-function 'ematrix--user-displayname-in)
               (lambda (_room _user) "Alice")))
      (dolist (case '(("This is fine" . nil)
                     ("malice" . nil)
                     ("Hello, Alice!" . t)
                     ("i: hello" . t)
                     ("Hello @i:example.org!" . t)))
        (should (eq (not (null (ematrix-room--event-mentions-user-p
                               (make-ematrix-event :content `((body . ,(car case))))
                               user nil)))
                    (cdr case)))))))

(ert-deftest ematrix-user-mentions-ignore-empty-names-and-html-markup ()
  (let ((user (make-ematrix-user :id "@i:example.org" :username "")))
    (cl-letf (((symbol-function 'ematrix--user-displayname-in)
               (lambda (_room _user) "")))
      (should-not (ematrix-room--event-mentions-user-p
                   (make-ematrix-event :content '((body . "Hello"))) user nil))))
  (let ((user (make-ematrix-user :id "@i:example.org" :username "i")))
    (cl-letf (((symbol-function 'ematrix--user-displayname-in)
               (lambda (_room _user) "@i:example.org")))
      (should-not (ematrix-room--event-mentions-user-p
                   (make-ematrix-event :content '((body . "Hello")
                                               (formatted_body . "<i>Hello</i>")))
                   user nil)))))

(ert-deftest ematrix--room-unread-p-accepts-omitted-counters ()
  (let ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
        (ematrix-room-unread-only-counts-notifications t))
    (dolist (case '((nil . nil)
                    (((notification_count . 6)) . t)
                    (((highlight_count . 2)) . t)
                    (((notification_count . 0)) . nil)
                    (((notification_count . 0) (highlight_count . 0)) . nil)))
      (should (eq (cdr case)
                  (and (ematrix--room-unread-p
                        (make-ematrix-room :unread-notifications (car case)) session)
                       t))))))

(ert-deftest ematrix--alias-prompt-uses-server-name ()
  (should (equal "New room alias (e.g. \"foo\" for \"#foo:example.org\"): "
                 (ematrix--alias-prompt
                  "New room alias"
                  (make-ematrix-session
                   :server (make-ematrix-server :name "example.org"
                                              :uri-prefix "https://matrix.example.org"))))))

(ert-deftest ematrix-room-list-keeps-prev-buffer-point ()
  "Refreshing the room list keeps window point markers (#175, bug#64911)."
  (let* ((ematrix-sessions nil)
         (inhibit-message t)
         (list-buffer-name "*Ematrix Room List test*")
         (session (make-ematrix-session
                   :user (make-ematrix-user :id "@me:example.org")
                   :server (make-ematrix-server :name "example.org"
                                              :uri-prefix "https://example.org")
                   :events (make-hash-table :test #'equal))))
    (setf (ematrix-session-rooms session)
          (cl-loop for i from 1 to 30
                   collect (make-ematrix-room :id (format "!r%d:example.org" i)
                                            :display-name (format "Room %d" i)
                                            :status 'join :latest-ts (* i 1000)))
          ematrix-sessions (list (cons "@me:example.org" session)))
    (save-window-excursion
      (unwind-protect
          (progn
            (ematrix-room-list :buffer-name list-buffer-name
                             :display-buffer-action '(display-buffer-same-window))
            (goto-char (point-max))
            (forward-line -3)
            (let ((pos (point)))
              (switch-to-buffer (get-buffer-create " *ematrix-test-other*"))
              (ematrix-room-list :buffer-name list-buffer-name :display-buffer-action nil)
              (should (= pos (marker-position
                              (caddr (assq (get-buffer list-buffer-name)
                                           (window-prev-buffers))))))))
        (kill-buffer list-buffer-name)
        (kill-buffer " *ematrix-test-other*")))))

(ert-deftest ematrix-room-list-timestamp-colors-follow-theme ()
  "Enabling a theme recomputes room list timestamp colors (PR #346)."
  (let ((buffer (generate-new-buffer " *ematrix-room-list-theme-test*"))
        (ematrix-sessions nil))
    (unwind-protect
        (with-current-buffer buffer
          (ematrix-room-list-mode)
          (setq-local ematrix-room-list-timestamp-colors 'stale)
          (custom-declare-theme 'ematrix-test-theme nil)
          (put 'ematrix-test-theme 'theme-settings nil)
          (unwind-protect
              (enable-theme 'ematrix-test-theme)
            (disable-theme 'ematrix-test-theme))
          (should (vectorp ematrix-room-list-timestamp-colors)))
      (kill-buffer buffer))))

;;; Spoilers

(ert-deftest ematrix-room--org-spoiler-fallback ()
  (should
   (equal "~[[ematrix-spoiler:][literal]]~ [Spoiler]"
          (ematrix-room--org-spoiler-fallback
           "~[[ematrix-spoiler:][literal]]~ [[ematrix-spoiler:][hidden]]"))))

(ert-deftest ematrix-room-send-org-filter-spoiler ()
  (let* ((room (make-ematrix-room))
         (content (ematrix-alist
                   "msgtype" "m.text"
                   "body" (concat "before [[ematrix-spoiler:][plain]] and "
                                  "[[ematrix-spoiler:a \\] & \" reason][*secret*]] after")))
         (filtered (ematrix-room-send-org-filter content room))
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

(ert-deftest ematrix-room--normalize-spoiler-attributes ()
  (with-temp-buffer
    (insert
     (concat "<span title=\"foo data-mx-spoiler bar\">visible</span>"
             "<span title='data-mx-spoiler' "
             "data-mx-spoiler>hidden</span>"
             "<span data-mx-spoiler = \"reason\">reasoned</span>"))
    (ematrix-room--normalize-spoiler-attributes)
    (should
     (equal
      (concat "<span title=\"foo data-mx-spoiler bar\">visible</span>"
              "<span title='data-mx-spoiler' "
              "data-mx-spoiler=\"\">hidden</span>"
              "<span data-mx-spoiler = \"reason\">reasoned</span>")
      (buffer-string)))))

(ert-deftest ematrix-room--render-spoiler ()
  ;; Spoiler normalization must not disturb ordinary HTML rendering.
  (should (equal "visible" (ematrix-room--render-html "<p>visible</p>")))
  ;; Rich contents keep their original buttons after revelation.
  (let ((rendered
         (ematrix-room--render-html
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
        (ematrix-room--reveal-spoiler button)
        (should-not (get-text-property pos 'display))
        (should (equal "https://example.org" (get-text-property pos 'shr-url)))
        (should (button-at pos)))))
  ;; Plain revealed contents remain a button so the spoiler can be hidden again.
  (let ((rendered
         (ematrix-room--render-html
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

(ert-deftest ematrix-room--render-nested-spoiler ()
  (let ((rendered
         (ematrix-room--render-html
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
        (ematrix-room--reveal-spoiler outer-button)
        (let ((inner-mask (get-text-property inner-pos 'display)))
          (should (stringp inner-mask))
          (should (string-match-p (rx "inner") (substring-no-properties inner-mask)))
          (let ((inner-button (button-at inner-pos)))
            (should inner-button)
            (ematrix-room--reveal-spoiler inner-button)
            (should-not (get-text-property inner-pos 'display))))))))

(ert-deftest ematrix-search--data ()
  (let ((plain (map-nested-elt (json-parse-string (ematrix-search--data "hello" nil nil)
                                                  :object-type 'alist)
                               '(search_categories room_events)))
        (limited (map-nested-elt (json-parse-string
                                  (ematrix-search--data "hi" '("!a:example.org") "28")
                                  :object-type 'alist)
                                 '(search_categories room_events))))
    (should (equal "hello" (map-elt plain 'search_term)))
    (should (equal "recent" (map-elt plain 'order_by)))
    (should-not (map-elt plain 'filter))
    (should-not (map-elt plain 'next_batch))
    (should (equal ["!a:example.org"] (map-nested-elt limited '(filter rooms))))
    (should (equal "28" (map-elt limited 'next_batch)))))

;;;; Room management

(defun ematrix-tests--api-calls (fn)
  "Call FN with `ematrix-api' stubbed; return its calls as (ENDPOINT . ARGS)."
  (let (calls)
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest args) (push (cons endpoint args) calls))))
      (funcall fn))
    (nreverse calls)))

(ert-deftest ematrix-join-through-servers ()
  (should (equal '("a.org" "b.org")
                 (ematrix-room--url-via "https://matrix.to/#/!r:x.org?via=a.org&via=b.org")))
  (should-not (ematrix-room--url-via "https://matrix.to/#/#room:x.org"))
  (pcase-let ((`((,endpoint . ,args))
               (ematrix-tests--api-calls
                (lambda () (ematrix-room-join "!r:x.org" (make-ematrix-session) :via '("a.org"))))))
    (should (equal "join/%21r%3Ax.org" endpoint))
    (should (equal '(("via" "a.org") ("server_name" "a.org")) (plist-get args :params)))))

(ert-deftest ematrix-create-room-encrypted ()
  (pcase-let* ((`((,_ . ,args))
                (ematrix-tests--api-calls
                 (lambda () (ematrix-create-room (make-ematrix-session) :name "n" :encrypted t))))
               (data (json-parse-string (plist-get args :data) :object-type 'alist)))
    (should (equal "m.room.encryption" (alist-get 'type (aref (alist-get 'initial_state data) 0)))))
  (pcase-let* ((`((,_ . ,args))
                (ematrix-tests--api-calls
                 (lambda () (ematrix-create-room (make-ematrix-session) :name "n"))))
               (data (json-parse-string (plist-get args :data) :object-type 'alist)))
    (should-not (alist-get 'initial_state data))))

(ert-deftest ematrix-room-pin-toggles ()
  (let* ((pins (make-ematrix-event :id "$pins" :type "m.room.pinned_events" :state-key ""
                                   :content '((pinned . ["$a"]))))
         (room (make-ematrix-room :id "!r:x.org" :state (list pins))))
    (should (equal '("$a") (ematrix-room--pinned-event-ids room)))
    (cl-flet ((pinned-after (id)
                (pcase-let ((`((,_ . ,args))
                             (ematrix-tests--api-calls
                              (lambda () (ematrix-room-toggle-pin (make-ematrix-event :id id)
                                                                  room (make-ematrix-session))))))
                  (append (alist-get 'pinned (json-parse-string (plist-get args :data)
                                                                :object-type 'alist))
                          nil))))
      (should (equal '("$a" "$b") (pinned-after "$b")))
      (should (equal '() (pinned-after "$a"))))))

(ert-deftest ematrix-room-private-read-receipts ()
  (let ((room (make-ematrix-room :id "!r:x.org"))
        (event (make-ematrix-event :id "$e")))
    (let ((ematrix-room-read-receipts 'private))
      (pcase-let ((`((,endpoint . ,_))
                   (ematrix-tests--api-calls
                    (lambda () (ematrix-room-mark-read room (make-ematrix-session) :read-event event)))))
        (should (equal "rooms/%21r%3Ax.org/receipt/m.read.private/%24e" endpoint)))
      (pcase-let ((`((,_ . ,args))
                   (ematrix-tests--api-calls
                    (lambda () (ematrix-room-mark-read room (make-ematrix-session)
                                                       :read-event event :fully-read-event event)))))
        (should (equal "$e" (alist-get 'm.read.private
                                       (json-parse-string (plist-get args :data) :object-type 'alist))))))
    (let ((ematrix-room-read-receipts 'public))
      (pcase-let ((`((,endpoint . ,_))
                   (ematrix-tests--api-calls
                    (lambda () (ematrix-room-mark-read room (make-ematrix-session) :read-event event)))))
        (should (equal "rooms/%21r%3Ax.org/receipt/m.read/%24e" endpoint))))))

(ert-deftest ematrix-room-drafts ()
  (let* ((ematrix-room-drafts-file (make-temp-file "ematrix-drafts"))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (ematrix-room-compose-buffer-display-action '(display-buffer-same-window)))
    (unwind-protect
        (progn
          (delete-file ematrix-room-drafts-file)
          ;; An unsent message is kept when its buffer is killed ...
          (let ((ematrix-room room) (ematrix-session session))
            (ematrix-room-compose-message room session))
          (insert "half-written")
          (kill-buffer)
          (should (equal "half-written" (ematrix-room--draft room session nil)))
          (should (= #o600 (file-modes ematrix-room-drafts-file)))
          ;; ... and comes back when composing in the room again.
          (let ((ematrix-room room) (ematrix-session session))
            (ematrix-room-compose-message room session))
          (should (equal "half-written" (buffer-string)))
          ;; Sending forgets it.
          (cl-letf (((symbol-function 'ematrix-view-room) #'ignore))
            (ematrix-room-compose-send-prepare))
          (should-not (ematrix-room--draft room session nil))
          ;; Drafts are per thread too.
          (ematrix-room--set-draft room session "$root" "in thread")
          (should-not (ematrix-room--draft room session nil))
          (should (equal "in thread" (ematrix-room--draft room session "$root"))))
      (when (file-exists-p ematrix-room-drafts-file)
        (delete-file ematrix-room-drafts-file)))))

(ert-deftest ematrix-room-list-preview-and-mark-read ()
  (let* ((ematrix-sessions nil)
         (inhibit-message t)
         (bob (make-ematrix-user :id "@bob:example.org" :displayname "Bob"))
         (message (make-ematrix-event :id "$m" :type "m.room.message" :sender bob
                                      :origin-server-ts 1000
                                      :content '((msgtype . "m.text") (body . "see you\nsoon"))))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room" :status 'join
                                  :latest-ts 1000 :timeline (list message)
                                  :unread-notifications '((notification_count . 3)
                                                          (highlight_count . 1))))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :rooms (list room)
                                        :events (make-hash-table :test #'equal)))
         (buffer-name "*Ematrix Room List preview test*")
         marked)
    (setf ematrix-sessions (list (cons "@me:example.org" session)))
    (save-window-excursion
      (unwind-protect
          (progn
            (ematrix-room-list :buffer-name buffer-name
                               :display-buffer-action '(display-buffer-same-window))
            (should (string-match-p "Bob: see you soon" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Bob: see you")
            (cl-letf (((symbol-function 'ematrix-room-mark-read)
                       (lambda (_room _session &rest args) (setf marked args))))
              (ematrix-room-list-mark-read))
            (should (eq message (plist-get marked :read-event)))
            (should (equal 0 (alist-get 'highlight_count (ematrix-room-unread-notifications room)))))
        (kill-buffer buffer-name)))))

(ert-deftest ematrix-room-forward-and-code ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :transaction-id 1 :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!to:example.org" :display-name "To"))
         (edited (make-ematrix-event
                  :id "$e" :type "m.room.message" :sender (make-ematrix-user :id "@bob:example.org")
                  :content '((msgtype . "m.text") (body . "* new")
                             (m.new_content (msgtype . "m.text") (body . "new"))
                             (m.relates_to (rel_type . "m.replace") (event_id . "$o"))))))
    (pcase-let ((`((,endpoint . ,args))
                 (ematrix-tests--api-calls
                  (lambda () (let ((ematrix-session session))
                               (ematrix-room-forward-message edited room session))))))
      (should (string-prefix-p "rooms/%21to%3Aexample.org/send/m.room.message/" endpoint))
      (let ((sent (json-parse-string (plist-get args :data) :object-type 'alist)))
        (should (equal "new" (alist-get 'body sent)))
        (should-not (alist-get 'm.relates_to sent))))
    (pcase-let ((`((,_ . ,args))
                 (ematrix-tests--api-calls
                  (lambda ()
                    (with-temp-buffer
                      (emacs-lisp-mode)
                      (insert "(< a b)")
                      (ematrix-send-region-as-code (point-min) (point-max) room session))))))
      (let ((sent (json-parse-string (plist-get args :data) :object-type 'alist)))
        (should (equal "```emacs-lisp\n(< a b)\n```" (alist-get 'body sent)))
        (should (equal "<pre><code class=\"language-emacs-lisp\">(&lt; a b)</code></pre>"
                       (alist-get 'formatted_body sent)))))
    ;; Not an image: no dimensions.
    (should-not (ematrix-room--image-dimensions "/nonexistent.png"))))

(ert-deftest ematrix-room-transient-names-the-room-keys ()
  "The command menu offers each command the room keymap binds to a key of
printable characters, under that key: under Evil and the like, which hide
the keymap's own single keys, it is the way to them."
  (let ((elsewhere '("n" "p" "N"      ; Movement: TAB and <backtab> there.
                     "?"))            ; The menu itself.
        missing)
    (cl-labels ((walk (map prefix)
                  (map-keymap
                   (lambda (event binding)
                     (when (and (integerp event) (<= ?\s event ?~))
                       (let* ((keys (vconcat prefix (vector event)))
                              (key (key-description keys)))
                         (cond ((keymapp binding) (walk binding keys))
                               ((and (commandp binding) (not (member key elsewhere)))
                                (let* ((suffix (ignore-errors ; Signals when not found.
                                                 (transient-get-suffix 'ematrix-room-transient key)))
                                       ;; (CLASS . PLIST) since transient 0.9; (LEVEL CLASS
                                       ;; PLIST) before, as built into Emacs 29 and 30.
                                       (props (if (integerp (car suffix)) (nth 2 suffix) (cdr suffix))))
                                  (unless (eq binding (plist-get props :command))
                                    (push key missing))))))))
                   map)))
      (walk ematrix-room-mode-map []))
    (should-not missing)))

(provide 'ematrix-tests)

;;; ematrix-tests.el ends here
