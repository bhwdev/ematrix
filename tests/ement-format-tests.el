;;; ement-format-tests.el --- Characterization tests for message formatting  -*- lexical-binding: t; -*-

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

(require 'ement)

(defun ement-format-tests--session ()
  "Return a fresh session struct for tests."
  (make-ement-session
   :user (make-ement-user :id "@me:example.org")
   :server (make-ement-server :name "example.org" :uri-prefix "https://example.org")
   :events (make-hash-table :test #'equal)))

(defun ement-format-tests--body (content)
  "Return the formatted body of a message with CONTENT, without properties."
  (substring-no-properties
   (ement-room--format-message-body
    (make-ement-event :id "$event" :type "m.room.message"
                      :sender (make-ement-user :id "@bob:example.org")
                      :origin-server-ts 1000 :content content)
    (ement-format-tests--session))))

(ert-deftest ement-format-plain-text ()
  (should (equal "hello"
                 (ement-format-tests--body '((msgtype . "m.text") (body . "hello"))))))

(ert-deftest ement-format-html ()
  (should (equal "bold text"
                 (ement-format-tests--body
                  '((msgtype . "m.text") (body . "**bold** text")
                    (format . "org.matrix.custom.html")
                    (formatted_body . "<b>bold</b> text"))))))

(ert-deftest ement-format-edit-uses-new-content ()
  (should (equal "new [edited]"
                 (ement-format-tests--body
                  '((msgtype . "m.text") (body . "* new")
                    (m.new_content (msgtype . "m.text") (body . "new"))
                    (m.relates_to (rel_type . "m.replace") (event_id . "$original")))))))

(ert-deftest ement-format-file ()
  (should (equal "f.pdf [file: f.pdf (application/pdf) (2k)] "
                 (ement-format-tests--body
                  '((msgtype . "m.file") (body . "f.pdf") (filename . "f.pdf")
                    (info (size . 2048) (mimetype . "application/pdf"))
                    (url . "mxc://example.org/abc"))))))

(ert-deftest ement-format-body-face-variable-pitch-first ()
  "The variable-pitch face takes precedence, and prism colors still apply (PR #307)."
  (let* ((ement-room-use-variable-pitch t)
         (ement-room-prism 'both)
         (session (ement-format-tests--session))
         (sender (make-ement-user :id "@bob:example.org" :message-color "#123456"))
         (event (make-ement-event :id "$event" :type "m.room.message" :sender sender
                                  :origin-server-ts 1000
                                  :content '((msgtype . "m.text") (body . "hello"))))
         (face (ement-room--event-body-face event (make-ement-room :id "!r:example.org") session)))
    (should (eq ement-room-variable-pitch-face (car (plist-get face :inherit))))
    (should (memq 'ement-room-message-text (plist-get face :inherit)))
    (should (equal "#123456" (plist-get face :foreground)))))

(provide 'ement-format-tests)

;;; ement-format-tests.el ends here
