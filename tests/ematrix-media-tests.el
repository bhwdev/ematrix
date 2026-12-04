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

(defconst ematrix-media-tests--pbm "P1\n2 2\n1 0\n0 1\n"
  "A tiny image, of a type Emacs always knows.")

(ert-deftest ematrix-image-viewer ()
  ;; Not in Emacs built without image support (as on CI).
  (skip-unless (image-type-available-p 'pbm))
  (let* ((ematrix-room-avatars nil)
         (ematrix-room-images nil)
         (inhibit-message t)
         (them (make-ematrix-user :id "@them:example.org" :displayname "Them"
                                  :avatar-url "mxc://hs/face"))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (images (cl-loop for i from 1 to 3
                          collect (make-ematrix-event
                                   :id (format "$i%d" i) :type "m.room.message" :sender them
                                   :origin-server-ts i
                                   :content `((msgtype . "m.image") (body . ,(format "pic%d.png" i))
                                              (url . ,(format "mxc://hs/%d" i)))
                                   :local `((image . ,ematrix-media-tests--pbm)))))
         (text (make-ematrix-event :id "$t" :type "m.room.message" :sender them :origin-server-ts 2
                                   :content '((msgtype . "m.text") (body . "not an image"))))
         (buffer (ematrix-room--buffer session room "*ematrix viewer test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
          (with-current-buffer buffer
            (ematrix-room--process-events (append images (list text))))
          (ematrix-image-view (nth 1 images) room session)
          (with-current-buffer "*Ematrix image*"
            (should (string-prefix-p "[2/3] Them: pic2.png" (ematrix-image--header-line)))
            (should (eq 'image (car-safe (get-text-property (point-min) 'display))))
            (ematrix-image-next)
            (should (string-prefix-p "[3/3] Them: pic3.png" (ematrix-image--header-line)))
            (should-error (ematrix-image-next) :type 'user-error)
            (ematrix-image-previous)
            (ematrix-image-previous)
            (should (string-prefix-p "[1/3]" (ematrix-image--header-line)))
            (ematrix-image-zoom-in)
            (should (string-suffix-p "(125%)" (ematrix-image--header-line)))
            (ematrix-image-fit)
            (should-not (string-match-p "%" (ematrix-image--header-line))))
          ;; Not an image.
          (should-error (ematrix-image-view text room session) :type 'user-error)
          ;; An avatar.
          (cl-letf (((symbol-function 'ematrix--media-request)
                     (lambda (mxc _session &rest args)
                       (should (equal "mxc://hs/face" mxc))
                       (funcall (plist-get args :then) ematrix-media-tests--pbm))))
            (with-current-buffer buffer
              (goto-char (ewoc-location (ematrix-room--ewoc-last-matching ematrix-ewoc
                                          (lambda (data) (eq data text)))))
              (ematrix-room-view-avatar))
            (with-current-buffer "*Ematrix image*"
              (should (equal "Them (@them:example.org)" (ematrix-image--header-line)))
              (should (eq 'image (car-safe (get-text-property (point-min) 'display)))))))
      (kill-buffer buffer)
      (when (get-buffer "*Ematrix image*") (kill-buffer "*Ematrix image*")))))

(ert-deftest ematrix-media-image-shown-where-printed ()
  "A downloaded image is shown in the buffer that printed its event.
That is a thread's here, while its room has a buffer of its own, which
shows another copy of the event."
  (skip-unless (image-type-available-p 'pbm))
  (let* ((ematrix-room-avatars nil)
         (ematrix-room-images t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (them (make-ematrix-user :id "@them:example.org" :displayname "Them"))
         (make (lambda ()
                 (make-ematrix-event :id "$i" :type "m.room.message" :sender them
                                     :origin-server-ts 1
                                     :content '((msgtype . "m.image") (body . "pic.png")
                                                (url . "mxc://hs/i")))))
         (in-room (funcall make))
         (in-thread (funcall make))
         (room-buffer (ematrix-room--buffer session room "*ematrix image room test*"))
         (thread-buffer (generate-new-buffer "*ematrix image thread test*"))
         downloads warnings)
    (cl-flet ((image-shown-p (buffer)
                (with-current-buffer buffer
                  (cl-loop for pos from (point-min) below (point-max)
                           thereis (eq 'image (car-safe (get-text-property pos 'display)))))))
      (unwind-protect
          (cl-letf (((symbol-function 'ematrix--media-request)
                     (lambda (_mxc _session &rest args) (push (plist-get args :then) downloads)))
                    ((symbol-function 'display-warning)
                     (lambda (&rest args) (push args warnings))))
            (with-current-buffer room-buffer
              (ematrix-room--process-events (list in-room)))
            (with-current-buffer thread-buffer
              (ematrix-thread-mode)
              (setq-local ematrix-room room
                          ematrix-session session)
              (ematrix-room--process-events (list in-thread)))
            (should downloads)
            (should-not (image-shown-p thread-buffer))
            ;; The downloads finish.
            (mapc (lambda (then) (funcall then ematrix-media-tests--pbm)) (reverse downloads))
            (should-not warnings)
            (should (image-shown-p room-buffer))
            (should (image-shown-p thread-buffer)))
        (kill-buffer room-buffer)
        (kill-buffer thread-buffer)))))

(ert-deftest ematrix-media-avif-is-converted-once ()
  "AVIF data is shown as PNG where Emacs decodes no AVIF; other data as is."
  (let ((ematrix--avif-conversions (make-hash-table :test #'eq :weakness 'key))
        (avif (concat "\0\0\0\34ftypavif" (make-string 20 ?x)))
        (png "\211PNG\r\n\32\n")
        (conversions 0))
    (cl-letf (((symbol-function 'image-type-available-p)
               (lambda (type) (not (eq type 'avif))))
              ((symbol-function 'ematrix--avif-to-png)
               (lambda (_) (cl-incf conversions) "PNG")))
      (should (equal "PNG" (ematrix--image-data avif)))
      (should (equal "PNG" (ematrix--image-data avif)))
      (should (= 1 conversions))
      (should (eq png (ematrix--image-data png))))
    ;; An Emacs that decodes AVIF shows it as it is.
    (cl-letf (((symbol-function 'image-type-available-p) #'always))
      (should (eq avif (ematrix--image-data avif))))))

(ert-deftest ematrix-media-avif-to-png-with-ffmpeg ()
  "ffmpeg turns real AVIF data into PNG data."
  (skip-unless (and (executable-find "ffmpeg")
                    (string-match-p "libaom-av1\\|libsvtav1\\|librav1e"
                                    (shell-command-to-string "ffmpeg -hide_banner -encoders 2>/dev/null"))))
  (let ((file (make-temp-file "ematrix-test" nil ".avif")))
    (unwind-protect
        (progn
          (should (eql 0 (call-process "ffmpeg" nil nil nil "-v" "error" "-y"
                                       "-f" "lavfi" "-i" "color=c=red:s=16x16:d=1"
                                       "-frames:v" "1" file)))
          (let ((ematrix--avif-conversions (make-hash-table :test #'eq :weakness 'key))
                (avif (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally file)
                        (buffer-string))))
            (cl-letf (((symbol-function 'image-type-available-p)
                       (lambda (type) (not (eq type 'avif)))))
              (should (string-prefix-p "\211PNG" (ematrix--image-data avif))))))
      (delete-file file))))

(provide 'ematrix-media-tests)

;;; ematrix-media-tests.el ends here
