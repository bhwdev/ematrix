;;; ematrix-media-tests.el --- Tests for media  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-media-cache ()
  (let* ((ematrix-media-cache-directory (expand-file-name "media" (make-temp-file "ematrix-cache-" t)))
         (ematrix--media-cache-pruned nil)
         (session (make-ematrix-session))
         (requests 0)
         (got nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ematrix-api)
                   (lambda (_session _endpoint &rest args)
                     (cl-incf requests)
                     (funcall (plist-get args :then) (unibyte-string 0 255 1))))
                  ((symbol-function 'run-at-time) (lambda (_ _ fn &rest args) (apply fn args))))
          (ematrix--media-request "mxc://hs/a" session :then (lambda (data) (push data got)))
          (ematrix--media-request "mxc://hs/a" session :then (lambda (data) (push data got)))
          (should (= 1 requests))
          (should (equal got (list (unibyte-string 0 255 1) (unibyte-string 0 255 1))))
          (should (= #o700 (file-modes ematrix-media-cache-directory)))
          (should (= #o600 (file-modes (ematrix--media-cache-file "mxc://hs/a"))))
          ;; Other kinds of requests (to files, say) are not kept.
          (ematrix--media-request "mxc://hs/b" session :as '(file "/dev/null") :then #'ignore)
          (should-not (file-exists-p (ematrix--media-cache-file "mxc://hs/b")))
          ;; Pruned, the least recently used first.
          (let ((ematrix-media-cache-max-size 4))
            (ematrix--media-request "mxc://hs/c" session :then #'ignore)
            (set-file-times (ematrix--media-cache-file "mxc://hs/a") (time-subtract nil 100))
            (setf ematrix--media-cache-pruned nil)
            (ematrix--media-cache-maybe-prune)
            (should-not (file-exists-p (ematrix--media-cache-file "mxc://hs/a")))
            (should (file-exists-p (ematrix--media-cache-file "mxc://hs/c"))))
          ;; Nothing kept when asked not to.
          (let ((ematrix-media-cache-directory nil))
            (ematrix--media-request "mxc://hs/c" session :then #'ignore)
            (should (= 4 requests))))
      (delete-directory (file-name-directory ematrix-media-cache-directory) t))))

(ert-deftest ematrix-media-captions ()
  (let ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org"))))
    (cl-flet ((shown (content)
                (substring-no-properties
                 (ematrix-room--format-message-body
                  (make-ematrix-event :id "$f" :type "m.room.message"
                                      :sender (make-ematrix-user :id "@them:example.org")
                                      :content (append '((msgtype . "m.file") (url . "mxc://hs/f")
                                                         (info (mimetype . "application/pdf")))
                                                       content))
                  session))))
      ;; No caption: the name once.
      (should (equal "[file: a.pdf (application/pdf)] "
                     (shown '((body . "a.pdf") (filename . "a.pdf")))))
      ;; Older clients: the name in the body only.
      (should (equal "[file: a.pdf (application/pdf)] " (shown '((body . "a.pdf")))))
      ;; A caption.
      (should (equal "Minutes of Monday [file: a.pdf (application/pdf)] "
                     (shown '((body . "Minutes of Monday") (filename . "a.pdf"))))))))

(ert-deftest ematrix-media-caption-prompt ()
  (let ((ematrix-room (make-ematrix-room :display-name "Room")))
    (cl-letf (((symbol-function 'ematrix-room-read-string) (lambda (&rest _) "  ")))
      (should (equal "a.pdf" (ematrix-room--read-caption "/tmp/a.pdf"))))
    (cl-letf (((symbol-function 'ematrix-room-read-string) (lambda (&rest _) "Notes")))
      (should (equal "Notes" (ematrix-room--read-caption "/tmp/a.pdf"))))))

(provide 'ematrix-media-tests)

;;; ematrix-media-tests.el ends here
