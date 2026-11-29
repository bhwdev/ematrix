;;; ematrix-account-tests.el --- Tests for the account page  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)

(ert-deftest ematrix-account-deleting-a-device-asks-for-the-password ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")))
         (requests nil)
         (done nil))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'read-passwd) (lambda (_) "secret"))
              ((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest args)
                 (push (cons endpoint (json-parse-string (plist-get args :data) :object-type 'alist))
                       requests)
                 (if (= 1 (length requests))
                     ;; The homeserver asks for authentication first.
                     (funcall (plist-get args :else)
                              (make-plz-error
                               :response (make-plz-response
                                          :status 401
                                          :body "{\"flows\": [{\"stages\": [\"m.login.password\"]}], \"session\": \"uia1\"}")))
                   (funcall (plist-get args :then) nil))))
              ((symbol-function 'ematrix-account--refresh-buffers) (lambda (_) (setf done t))))
      (ematrix-delete-device session "OLDDEVICE"))
    (should done)
    (pcase-let ((`((,endpoint . ,second) (,_ . ,first)) requests))
      (should (equal "devices/OLDDEVICE" endpoint))
      (should (equal '() first))
      (should (equal "m.login.password" (map-nested-elt second '(auth type))))
      (should (equal "@me:example.org" (map-nested-elt second '(auth identifier user))))
      (should (equal "secret" (map-nested-elt second '(auth password))))
      (should (equal "uia1" (map-nested-elt second '(auth session)))))))

(provide 'ematrix-account-tests)

;;; ematrix-account-tests.el ends here
