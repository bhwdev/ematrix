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

(provide 'ement-tests)

;;; ement-tests.el ends here
