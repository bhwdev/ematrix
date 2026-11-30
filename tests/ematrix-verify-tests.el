;;; ematrix-verify-tests.el --- Tests for device verification  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-verify-compares-emoji-and-confirms ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (stage "compare")
         (requests nil))
    (cl-letf (((symbol-function 'ematrix-e2ee--admin-request)
               (lambda (method path &optional data)
                 (push (list method path data) requests)
                 (if (eq method 'get)
                     `((requests . [((flow_id . "f1") (other_device . "PHONE") (stage . ,stage)
                                     (sas (emoji (symbols . ["🐶" "🔑"])
                                                 (descriptions . ["Dog" "Key"]))))]))
                   nil)))
              ((symbol-function 'run-at-time) #'ignore))
      (ematrix-verify session)
      (unwind-protect
          (progn
            (should (string-match-p "🐶.*🔑" (buffer-string)))
            (should (string-match-p "Dog  Key" (buffer-string)))
            (goto-char (point-min))
            (search-forward "[They match]")
            (backward-char 2)
            (setf stage "done")
            (push-button)
            (should (equal '(post "verify/f1/confirm" ((user_id . "@me:example.org")))
                           (cl-find 'post requests :key #'car)))
            (should (string-match-p "✓ verified" (buffer-string))))
        (kill-buffer)))))

(provide 'ematrix-verify-tests)

;;; ematrix-verify-tests.el ends here
