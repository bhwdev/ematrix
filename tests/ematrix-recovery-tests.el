;;; ematrix-recovery-tests.el --- Tests for recovery  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-recovery)

(defmacro ematrix-recovery-tests--with-proxy (answers &rest body)
  "Evaluate BODY with the proxy answering ANSWERS, a list of (STATUS . BODY), in turn.
`requests' records (METHOD PATH DATA), latest first; `typed' is a list of
what the user types (to `read-string'), in turn."
  (declare (indent 1) (debug t))
  `(let ((answers ,answers)
         (requests nil)
         (typed nil)
         (ematrix-recovery--untrusted nil)
         (ematrix-recovery--offered nil)
         (ematrix-sessions (list (cons "@me:a" (make-ematrix-session :user (make-ematrix-user :id "@me:a")))))
         (inhibit-message t))
     (cl-letf (((symbol-function 'ematrix-recovery--request)
                (lambda (method path _user-id &optional data)
                  ;; A copy: the password is wiped after the request.
                  (push (list method path (car (read-from-string (prin1-to-string data))))
                        requests)
                  (pop answers)))
               ((symbol-function 'read-string) (lambda (&rest _) (pop typed)))
               ((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "secret")))
               ((symbol-function 'pop-to-buffer) #'ignore)
               ((symbol-function 'sit-for) #'ignore))
       ,@body)))

(ert-deftest ematrix-recovery-set-up-with-password ()
  (ematrix-recovery-tests--with-proxy
      (list '(200 (identity) (secret_storage))
            '(401 (flows . [((stages . ["m.login.password"]))]) (session . "s1"))
            '(200 (recovery_key . "EsTc abcd EFGH") (created_cross_signing . t)
                  (backup_version . "1") (created_backup . t)))
    (setf typed '("EFGH")
          ematrix-recovery--untrusted '(("@me:a" . no-identity)))
    (ematrix-recovery-enable "@me:a")
    (pcase-let ((`(,_ ,path ,data) (car requests)))
      (should (equal "recovery/enable" path))
      (should (equal "secret" (map-nested-elt data '(auth password))))
      (should (equal "s1" (map-nested-elt data '(auth session)))))
    (should-not ematrix-recovery--untrusted)
    (should-not (get-buffer "*Ematrix recovery key*"))))

(ert-deftest ematrix-recovery-replacing-asks-for-a-word ()
  (ematrix-recovery-tests--with-proxy
      (list '(200 (identity . t) (private_keys . t) (secret_storage . t)))
    (setf typed '("replace"))
    (ematrix-recovery-enable "@me:a")
    ;; Not typed right: only the state was asked for.
    (should (= 1 (length requests))))
  (ematrix-recovery-tests--with-proxy
      (list '(200 (identity . t) (private_keys . t) (secret_storage . t))
            '(409 (error . "... or reset the backup (...)"))
            '(200 (recovery_key . "AAAA BBBB") (backup_version . "2") (created_backup . t)))
    (setf typed '("REPLACE" "RESET" "BBBB"))
    (ematrix-recovery-enable "@me:a")
    (should (eq t (alist-get 'reset_backup (nth 2 (car requests)))))))

(ert-deftest ematrix-recovery-unheld-identity-is-refused ()
  (ematrix-recovery-tests--with-proxy
      (list '(200 (identity . t) (private_keys) (secret_storage . t)))
    (should-error (ematrix-recovery-enable "@me:a") :type 'user-error)
    (should (= 1 (length requests)))))

(ert-deftest ematrix-recovery-disable-asks-for-a-word ()
  (ematrix-recovery-tests--with-proxy (list '(200 (deleted_backup . "3")))
    (setf typed '("no"))
    (ematrix-recovery-disable "@me:a")
    (should-not requests)
    (setf typed '("DISABLE"))
    (ematrix-recovery-disable "@me:a")
    (should (equal "recovery/disable" (nth 1 (car requests))))))

(ert-deftest ematrix-recovery-check-offers-once-and-lists ()
  (let ((session (make-ematrix-session :user (make-ematrix-user :id "@me:a")))
        (enabled 0))
    (ematrix-recovery-tests--with-proxy
        (list '(200 (identity)) '(200 (identity)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                ((symbol-function 'ematrix-recovery-enable) (lambda (_) (cl-incf enabled))))
        (ematrix-recovery-check session)
        (ematrix-recovery-check session))
      (should (= 1 enabled))
      (should (string-match-p "⚠ Verify @me:a: no encryption identity yet \\[Set up recovery\\]"
                              (ematrix-recovery-room-list-rows))))
    (ematrix-recovery-tests--with-proxy
        (list '(200 (identity . t) (private_keys)))
      (ematrix-recovery-check session)
      (should (string-match-p "not verified \\[With another device\\] \\[With the recovery key\\]"
                              (ematrix-recovery-room-list-rows))))
    ;; Accounts not connected are not listed.
    (let ((ematrix-sessions nil)
          (ematrix-recovery--untrusted '(("@me:a" . unverified))))
      (should (equal "" (ematrix-recovery-room-list-rows))))))

(provide 'ematrix-recovery-tests)

;;; ematrix-recovery-tests.el ends here
