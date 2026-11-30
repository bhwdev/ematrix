;;; ematrix-e2ee-test.el --- Tests for ematrix-e2ee.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run in batch mode, with the parent directory, ematrix, plz and ematrix's
;; other dependencies on `load-path': load this file, then call
;; `ert-run-tests-batch-and-exit'.  The README has the command line.
;;
;; The tests that run a real proxy need EMATRIX_E2EE_TEST_PROGRAM, e.g.
;; target/debug/ematrix-e2ee after `cargo build'; without it they are
;; skipped.  None of them needs a network or a Matrix account.

;;; Code:

(require 'ert)
(require 'ematrix)
(require 'ematrix-e2ee)
(require 'ematrix-recovery)

(defconst ematrix-e2ee-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defvar ematrix-e2ee-test--program
  (when-let* ((program (getenv "EMATRIX_E2EE_TEST_PROGRAM")))
    (expand-file-name program))
  "The real ematrix-e2ee binary to run, if any.")

;;;; Helpers

(defmacro ematrix-e2ee-test--with-temp-dir (var &rest body)
  "Bind VAR to a new temporary directory while running BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "ematrix-e2ee-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro ematrix-e2ee-test--with-state (&rest body)
  "Run BODY with this package's state fresh, and clean up after it."
  (declare (indent 0))
  `(let ((ematrix-e2ee--process nil)
         (ematrix-e2ee--adopted nil)
         (ematrix-e2ee--url nil)
         (ematrix-e2ee--token-file nil)
         (ematrix-e2ee--stopping nil)
         (ematrix-e2ee--backoff 0)
         (ematrix-e2ee--quick-deaths 0)
         (ematrix-e2ee--restart-timer nil)
         (ematrix-e2ee--ready-timer nil)
         (ematrix-e2ee--watchdog-timer nil)
         (ematrix-e2ee--hinted nil)
         (ematrix-e2ee--backoff-unit 0.05)
         (ematrix-sessions nil)
         (ematrix-syncs nil))
     (unwind-protect (progn ,@body)
       ;; `delete-process' runs the sentinel at once: no restart, please.
       (setq ematrix-e2ee--stopping t)
       (dolist (process (process-list))
         (when (string-prefix-p "ematrix-e2ee" (process-name process))
           (delete-process process)))
       (ematrix-e2ee--cancel-timers)
       (when-let* ((buffer (get-buffer ematrix-e2ee--log-buffer-name)))
         (kill-buffer buffer)))))

(defun ematrix-e2ee-test--fake-binary (file version)
  "Write to FILE a script claiming to be ematrix-e2ee VERSION; return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert (format "#!/bin/sh\necho 'ematrix-e2ee %s'\n" version)))
  (set-file-modes file #o755)
  file)

(defun ematrix-e2ee-test--free-port ()
  "Return a local port nothing listens on (released just now)."
  (let* ((server (make-network-process :name "ematrix-e2ee-test-port" :server t
                                       :host "127.0.0.1" :service t :family 'ipv4
                                       :noquery t))
         (port (process-contact server :service)))
    (delete-process server)
    port))

(defun ematrix-e2ee-test--write-config (directory port &optional extra)
  "Write a proxy config into DIRECTORY for PORT, with EXTRA lines; return it.
Its homeserver is a port where nothing answers."
  (let ((config (expand-file-name "config.toml" directory)))
    (with-temp-file config
      (insert (format "listen = \"127.0.0.1:%d\"\nhomeserver = \"http://127.0.0.1:%d\"\n\
store_dir = \"%s\"\n%s\n"
                      port (ematrix-e2ee-test--free-port)
                      (expand-file-name "store" directory)
                      (or extra ""))))
    config))

(defun ematrix-e2ee-test--wait-for (predicate seconds)
  "Wait until PREDICATE yields non-nil, for SECONDS at most; return that."
  (let ((deadline (+ (float-time) seconds))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun ematrix-e2ee-test--log ()
  "Return the contents of the log buffer."
  (with-current-buffer ematrix-e2ee--log-buffer-name
    (buffer-string)))

(defun ematrix-e2ee-test--session (user-id uri-prefix)
  "Return an ematrix session for USER-ID whose server is at URI-PREFIX."
  (make-ematrix-session
   :user (make-ematrix-user :id user-id :username "me")
   :server (make-ematrix-server :name "example.org" :uri-prefix uri-prefix)
   :token "token" :transaction-id 1 :events (make-hash-table :test #'equal)))

;;;; Versions and targets

(ert-deftest ematrix-e2ee-test-version-parsing ()
  (should (equal (ematrix-e2ee--parse-version "ematrix-e2ee 0.18.0\n") "0.18.0"))
  (should (equal (ematrix-e2ee--parse-version "ematrix-e2ee 0.19.0-rc.1\n") "0.19.0-rc.1"))
  (should (equal (ematrix-e2ee--parse-version "ematrix-e2ee 0.19.0+build.7\n") "0.19.0+build.7"))
  (dolist (output '("" "ematrix-e2ee\n" "something 0.18.0\n" "ematrix-e2ee banana\n"
                    "ematrix-e2ee 0.18.0 extra\n" "ematrix-e2ee v0.18.0\n"))
    (should-not (ematrix-e2ee--parse-version output))))

(ert-deftest ematrix-e2ee-test-version-comparison ()
  (let ((ematrix-e2ee-binary-version "0.18.0"))
    (dolist (version '("0.18.0" "0.18.1" "0.19.0" "1.0.0" "0.18.10"))
      (should (ematrix-e2ee--new-enough-p version)))
    ;; A pre-release comes before its release.
    (dolist (version '("0.17.9" "0.1.0" "0.18.0-rc.1" "garbage" "" nil))
      (should-not (ematrix-e2ee--new-enough-p version)))
    (should (ematrix-e2ee--new-enough-p "0.18.1-rc.1"))
    (should (ematrix-e2ee--new-enough-p "0.18.0+build.7")))
  (should (ematrix-e2ee--version< "0.9.0" "0.18.0"))
  (should-not (ematrix-e2ee--version< "0.18.0" "0.18.0"))
  (should-not (ematrix-e2ee--version< "garbage" "0.18.0")))

(ert-deftest ematrix-e2ee-test-target ()
  (cl-flet ((target (configuration type)
              (let ((system-configuration configuration)
                    (system-type type))
                (ematrix-e2ee--target))))
    (should (equal (target "x86_64-pc-linux-gnu" 'gnu/linux) "x86_64-unknown-linux-musl"))
    (should (equal (target "aarch64-unknown-linux-gnu" 'gnu/linux) "aarch64-unknown-linux-musl"))
    (should (equal (target "aarch64-apple-darwin23.1.0" 'darwin) "aarch64-apple-darwin"))
    (should (equal (target "arm64-apple-darwin22.6.0" 'darwin) "aarch64-apple-darwin"))
    ;; No prebuilt binary: Intel macOS, other systems, other CPUs.
    (should-not (target "x86_64-apple-darwin21.6.0" 'darwin))
    (should-not (target "x86_64-w64-mingw32" 'windows-nt))
    (should-not (target "amd64-unknown-freebsd14.0" 'berkeley-unix))
    (should-not (target "riscv64-unknown-linux-gnu" 'gnu/linux))))

;;;; Resolution

(ert-deftest ematrix-e2ee-test-resolution-order ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let* ((on-path (expand-file-name "path/ematrix-e2ee" dir))
           (exec-path (list (file-name-directory on-path)))
           (ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (ematrix-e2ee-binary-version "0.18.0")
           (managed (ematrix-e2ee--managed-binary))
           (ematrix-e2ee-program nil))
      (should (equal managed (expand-file-name "managed/0.18.0/bin/ematrix-e2ee" dir)))
      (should-not (ematrix-e2ee--locate-binary))
      (should-error (ematrix-e2ee--program) :type 'user-error)
      (ematrix-e2ee-test--fake-binary managed "0.18.0")
      (should (equal (ematrix-e2ee--locate-binary) managed))
      ;; A stale binary on PATH (an old `cargo install') is passed over ...
      (ematrix-e2ee-test--fake-binary on-path "0.1.0")
      (should (equal (ematrix-e2ee--locate-binary) managed))
      (ematrix-e2ee-test--fake-binary on-path "nonsense")
      (should (equal (ematrix-e2ee--locate-binary) managed))
      ;; ... a new enough one wins.
      (ematrix-e2ee-test--fake-binary on-path "0.18.1")
      (should (equal (ematrix-e2ee--locate-binary) on-path))
      ;; The user's choice comes first, but has to be new enough too.
      (let ((ematrix-e2ee-program
             (ematrix-e2ee-test--fake-binary (expand-file-name "mine/ematrix-e2ee" dir) "0.19.0")))
        (should (equal (ematrix-e2ee--locate-binary) ematrix-e2ee-program)))
      (let ((ematrix-e2ee-program
             (ematrix-e2ee-test--fake-binary (expand-file-name "old/ematrix-e2ee" dir) "0.17.0")))
        (should-error (ematrix-e2ee--locate-binary) :type 'user-error))
      (let ((ematrix-e2ee-program (expand-file-name "missing/ematrix-e2ee" dir)))
        (should-error (ematrix-e2ee--locate-binary) :type 'user-error)))))

(ert-deftest ematrix-e2ee-test-old-binaries ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let* ((ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (ematrix-e2ee-binary-version "0.18.0")
           (exec-path nil)
           (managed (lambda (version) (ematrix-e2ee--managed-binary version))))
      (should-not (ematrix-e2ee--old-binary-directories))
      (should-not (ematrix-e2ee--older-version))
      ;; Downloaded; built by cargo; a download that failed half-way.
      (ematrix-e2ee-test--fake-binary (funcall managed "0.17.0") "0.17.0")
      (ematrix-e2ee-test--fake-binary (funcall managed "0.17.1") "0.17.1")
      (dolist (record '(".crates.toml" ".crates2.json"))
        (write-region "" nil (expand-file-name (concat "0.17.1/" record)
                                               ematrix-e2ee-binary-directory)))
      (make-directory (expand-file-name "0.16.0/bin" ematrix-e2ee-binary-directory) t)
      (write-region "" nil (concat (funcall managed "0.16.0") ".part"))
      ;; Not old, or not this package's.
      (ematrix-e2ee-test--fake-binary (funcall managed "0.18.0") "0.18.0")
      (ematrix-e2ee-test--fake-binary (funcall managed "0.19.0") "0.19.0")
      (make-directory (expand-file-name "0.17.5" ematrix-e2ee-binary-directory) t)
      (write-region "" nil (expand-file-name "0.17.5/notes.txt" ematrix-e2ee-binary-directory))
      (should (equal (mapcar #'file-name-nondirectory (ematrix-e2ee--old-binary-directories))
                     '("0.16.0" "0.17.0" "0.17.1")))
      (should (equal (ematrix-e2ee--older-version) "0.17.1"))
      ;; An older one on PATH counts too, a new enough one does not.
      (let ((exec-path (list (expand-file-name "path/" dir))))
        (ematrix-e2ee-test--fake-binary (expand-file-name "path/ematrix-e2ee" dir) "0.17.9")
        (should (equal (ematrix-e2ee--older-version) "0.17.9"))
        (ematrix-e2ee-test--fake-binary (expand-file-name "path/ematrix-e2ee" dir) "0.18.1")
        (should (equal (ematrix-e2ee--older-version) "0.17.1")))
      (ematrix-e2ee--delete-superseded-binaries)
      (should (equal (directory-files ematrix-e2ee-binary-directory nil (rx bos digit))
                     '("0.17.5" "0.18.0" "0.19.0")))
      (should (file-exists-p (expand-file-name "0.17.5/notes.txt" ematrix-e2ee-binary-directory))))))

(ert-deftest ematrix-e2ee-test-obtain-question ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let ((ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
          (ematrix-e2ee-binary-version "0.18.0")
          (exec-path nil))
      (should (equal (ematrix-e2ee--obtain-question)
                     "ematrix-e2ee 0.18.0 is not installed.  Get it?"))
      ;; After an upgrade of this package.
      (ematrix-e2ee-test--fake-binary (ematrix-e2ee--managed-binary "0.17.0") "0.17.0")
      (should (equal (ematrix-e2ee--obtain-question)
                     "ematrix-e2ee.el now needs ematrix-e2ee 0.18.0 (installed: 0.17.0).  Get it?"))
      ;; C-u M-x ematrix-e2ee-install.
      (ematrix-e2ee-test--fake-binary (ematrix-e2ee--managed-binary) "0.18.0")
      (should (equal (ematrix-e2ee--obtain-question) "Get ematrix-e2ee 0.18.0 again?")))))

(ert-deftest ematrix-e2ee-test-install-gets-the-binary-only ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let ((ematrix-e2ee-program
           (ematrix-e2ee-test--fake-binary (expand-file-name "ematrix-e2ee" dir) "0.18.0"))
          (ematrix-e2ee-binary-version "0.18.0"))
      (cl-letf (((symbol-function 'ematrix-e2ee--obtain-binary)
                 (lambda (&rest _) (error "Obtained a binary when there is one")))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked"))))
        (ematrix-e2ee-install)))))

;;;; Download

(defconst ematrix-e2ee-test--target "x86_64-unknown-linux-musl"
  "The target the download tests use.")

(defun ematrix-e2ee-test--release (dir version &optional sums)
  "Make a release of VERSION in DIR and return its URL format.
It has a fake binary for `ematrix-e2ee-test--target' and SHA256SUMS,
whose text is SUMS if given."
  (let* ((release (expand-file-name (format "releases/v%s/" version) dir))
         (asset (concat "ematrix-e2ee-" ematrix-e2ee-test--target))
         (binary (ematrix-e2ee-test--fake-binary (expand-file-name asset release) version)))
    (with-temp-file (expand-file-name "SHA256SUMS" release)
      (insert (or sums
                  (format "%s  ematrix-e2ee-aarch64-apple-darwin\n%s  %s\n"
                          (make-string 64 ?0)
                          (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally binary)
                            (secure-hash 'sha256 (current-buffer)))
                          asset))))
    (concat "file://" (expand-file-name "releases/v%s/" dir))))

(ert-deftest ematrix-e2ee-test-download ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let* ((ematrix-e2ee-release-url (ematrix-e2ee-test--release dir "0.18.0"))
           (ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (ematrix-e2ee--download ematrix-e2ee-test--target "0.18.0")))
      (should (equal binary (ematrix-e2ee--managed-binary "0.18.0")))
      (should (file-executable-p binary))
      (should (equal (ematrix-e2ee--binary-version binary) "0.18.0"))
      (should-not (file-exists-p (concat binary ".part")))
      ;; Again (C-u M-x ematrix-e2ee-install): replaced in place.
      (should (equal (ematrix-e2ee--download ematrix-e2ee-test--target "0.18.0") binary)))))

(ert-deftest ematrix-e2ee-test-download-with-a-bad-checksum-leaves-nothing ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let* ((ematrix-e2ee-release-url
            (ematrix-e2ee-test--release
             dir "0.18.0"
             (format "%s *ematrix-e2ee-%s\n" (make-string 64 ?a) ematrix-e2ee-test--target)))
           (ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (ematrix-e2ee--managed-binary "0.18.0")))
      (should (string-match-p "Checksum mismatch"
                              (cadr (should-error (ematrix-e2ee--download
                                                   ematrix-e2ee-test--target "0.18.0")))))
      (should-not (file-exists-p binary))
      (should-not (file-exists-p (concat binary ".part"))))))

(ert-deftest ematrix-e2ee-test-download-of-a-missing-file-leaves-nothing ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let* ((ematrix-e2ee-release-url (ematrix-e2ee-test--release dir "0.18.0"))
           (ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (ematrix-e2ee--managed-binary "0.18.0")))
      ;; Listed, but not there (a 404, over HTTP).
      (delete-file (expand-file-name (concat "releases/v0.18.0/ematrix-e2ee-" ematrix-e2ee-test--target)
                                     dir))
      (should (string-match-p "Could not fetch"
                              (cadr (should-error (ematrix-e2ee--download
                                                   ematrix-e2ee-test--target "0.18.0")))))
      (should-not (file-exists-p binary))
      (should-not (file-exists-p (concat binary ".part")))
      ;; Not even listed; no release at all.
      (should (string-match-p "lists no ematrix-e2ee-riscv64"
                              (cadr (should-error (ematrix-e2ee--download
                                                   "riscv64-unknown-linux-musl" "0.18.0")))))
      (should-error (ematrix-e2ee--download ematrix-e2ee-test--target "9.9.9")))))

(ert-deftest ematrix-e2ee-test-download-of-the-wrong-version-is-rejected ()
  (ematrix-e2ee-test--with-temp-dir dir
    ;; A release whose binary says it is another version.
    (let* ((ematrix-e2ee-release-url (ematrix-e2ee-test--release dir "0.18.0"))
           (ematrix-e2ee-binary-directory (expand-file-name "managed/" dir)))
      (rename-file (expand-file-name "releases/v0.18.0" dir)
                   (expand-file-name "releases/v0.18.1" dir))
      (should-error (ematrix-e2ee--download ematrix-e2ee-test--target "0.18.1"))
      (should-not (file-exists-p (ematrix-e2ee--managed-binary "0.18.1"))))))

(ert-deftest ematrix-e2ee-test-download-of-an-unpublished-release-says-so ()
  (ematrix-e2ee-test--with-temp-dir dir
    (let ((ematrix-e2ee-binary-directory (expand-file-name "managed/" dir))
          (curl-error "curl: (22) The requested URL returned error: 404"))
      ;; What GitHub answers for a release that is not there (yet).
      (cl-letf (((symbol-function 'ematrix-e2ee--fetch)
                 (lambda (url &rest _) (error "Could not fetch %s: %s" url curl-error))))
        (let ((error (should-error (ematrix-e2ee--download ematrix-e2ee-test--target "0.18.1")
                                   :type 'user-error)))
          (should (string-match-p "ematrix-e2ee 0.18.1 has no release at .* yet" (cadr error))))
        ;; Any other failure is passed on as it is.
        (setq curl-error "curl: (6) Could not resolve host: github.com")
        (let ((error (should-error (ematrix-e2ee--download ematrix-e2ee-test--target "0.18.1"))))
          (should (string-match-p "Could not resolve host" (cadr error)))))
      ;; Not even an empty directory for that version.
      (should-not (file-exists-p (expand-file-name "0.18.1" ematrix-e2ee-binary-directory))))))

;;;; Build

(ert-deftest ematrix-e2ee-test-build-command ()
  (let ((ematrix-e2ee-binary-directory "/managed/")
        (ematrix-e2ee-binary-version "0.18.0"))
    (cl-letf (((symbol-function 'ematrix-e2ee--checkout) (lambda () "/src/my ematrix-e2ee/")))
      (should (equal (split-string-shell-command (ematrix-e2ee--build-command "/bin/cargo"))
                     '("/bin/cargo" "install" "--locked" "--root" "/managed/0.18.0"
                       "--path" "/src/my ematrix-e2ee/"))))
    (cl-letf (((symbol-function 'ematrix-e2ee--checkout) #'ignore))
      (should (equal (split-string-shell-command (ematrix-e2ee--build-command "/bin/cargo"))
                     '("/bin/cargo" "install" "--locked" "--root" "/managed/0.18.0"
                       "--git" "https://github.com/bhwdev/ematrix" "--tag" "v0.18.0"
                       "ematrix-e2ee"))))))

(ert-deftest ematrix-e2ee-test-checkout-must-match-the-version ()
  ;; This repository is a checkout; whether it counts depends on its
  ;; e2ee/Cargo.toml, which carries the same version as the package.
  (let ((manifest (expand-file-name "../e2ee/Cargo.toml" ematrix-e2ee-test--directory)))
    (skip-unless (file-exists-p manifest))
    (should (equal (ematrix-e2ee--manifest-version manifest) ematrix-e2ee-binary-version))
    (should (ematrix-e2ee--checkout))
    (let ((ematrix-e2ee-binary-version "0.0.1"))
      (should-not (ematrix-e2ee--checkout)))))

;;;; Log buffer

(ert-deftest ematrix-e2ee-test-log-is-bounded ()
  (ematrix-e2ee-test--with-state
    (let ((ematrix-e2ee-log-max-lines 10))
      (ematrix-e2ee--log-buffer)
      (dotimes (i 50)
        (ematrix-e2ee--log-insert (format "line %d\n" i)))
      (with-current-buffer ematrix-e2ee--log-buffer-name
        (should (<= (count-lines (point-min) (point-max)) 11))
        (should (string-suffix-p "line 49\n" (buffer-string))))
      (should (equal (ematrix-e2ee--log-tail 2) "line 48\nline 49")))))

;;;; Probing

(ert-deftest ematrix-e2ee-test-probe-tells-what-listens ()
  (let ((port (ematrix-e2ee-test--free-port)))
    (should (eq (ematrix-e2ee--probe (format "http://127.0.0.1:%d" port)) 'nothing)))
  ;; Something that accepts and never answers (and, for curl, a loopback
  ;; port that WSL2's mirrored networking leaves hanging): a timeout.
  (let* ((server (make-network-process
                  :name "ematrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                  :family 'ipv4 :noquery t :filter #'ignore))
         (url (format "http://127.0.0.1:%d" (process-contact server :service)))
         (start (float-time)))
    (unwind-protect
        (should (eq (ematrix-e2ee--probe url 1) 'nothing))
      (delete-process server))
    (should (< (- (float-time) start) 3)))
  ;; Some other web server.
  (let* ((server (make-network-process
                  :name "ematrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                  :family 'ipv4 :noquery t
                  :filter (lambda (connection _)
                            (process-send-string
                             connection
                             "HTTP/1.1 404 Not Found\r\nContent-Length: 2\r\nConnection: close\r\n\r\nno")
                            (process-send-eof connection))))
         (url (format "http://127.0.0.1:%d" (process-contact server :service))))
    (unwind-protect
        (pcase (ematrix-e2ee--probe url)
          (`(other . ,what) (should (string-match-p "HTTP 404" what)))
          (result (ert-fail (list "not classified as something else" result))))
      (delete-process server))))

(ert-deftest ematrix-e2ee-test-hmac-sha256 ()
  ;; RFC 4231, test cases 1, 2 and 6 (a key longer than a block).
  (should (equal (ematrix-e2ee--hmac-sha256 (make-string 20 #x0b) "Hi There")
                 "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"))
  (should (equal (ematrix-e2ee--hmac-sha256 "Jefe" "what do ya want for nothing?")
                 "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"))
  (should (equal (ematrix-e2ee--hmac-sha256
                  (apply #'unibyte-string (make-list 131 #xaa))
                  "Test Using Larger Than Block-Size Key - Hash Key First")
                 "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54")))

(ert-deftest ematrix-e2ee-test-proof-matches-the-proxys ()
  (ematrix-e2ee-test--with-temp-dir dir
    (ematrix-e2ee-test--with-state
      (let ((nonce "00112233445566778899aabbccddeeff")
            ;; What src/secret.rs computes for these.
            (proof "b1501505a722585c2efeba66db2835541903309ce8402292a6e276d62d466197"))
        (setq ematrix-e2ee--token-file (expand-file-name ".admin-token" dir))
        ;; No token file: nothing can prove anything.
        (should-not (ematrix-e2ee--proof-valid-p "http://127.0.0.1:8009" nonce proof))
        (with-temp-file ematrix-e2ee--token-file
          (insert "s3cret\n"))
        (should (ematrix-e2ee--proof-valid-p "http://127.0.0.1:8009" nonce proof))
        ;; Another address (a proxy relayed from elsewhere), another nonce.
        (should-not (ematrix-e2ee--proof-valid-p "http://127.0.0.1:8010" nonce proof))
        (should-not (ematrix-e2ee--proof-valid-p
                     "http://127.0.0.1:8009" "00112233445566778899aabbccddeef0" proof))
        (should-not (ematrix-e2ee--proof-valid-p "http://127.0.0.1:8009" nonce nil))))))

(ert-deftest ematrix-e2ee-test-nonces-differ ()
  (let ((nonces (cl-loop repeat 20 collect (ematrix-e2ee--nonce))))
    (should (cl-every (lambda (nonce) (string-match-p (rx bos (= 32 hex) eos) nonce)) nonces))
    (should (= (length (delete-dups (copy-sequence nonces))) 20))))

(ert-deftest ematrix-e2ee-test-probe-unmasks-an-impostor ()
  ;; Something that says it is ematrix-e2ee, and cannot prove it.
  (ematrix-e2ee-test--with-temp-dir dir
    (ematrix-e2ee-test--with-state
      (setq ematrix-e2ee--token-file (expand-file-name ".admin-token" dir))
      (with-temp-file ematrix-e2ee--token-file
        (insert "s3cret\n"))
      (let* ((answer "{\"name\":\"ematrix-e2ee\",\"version\":\"99.0.0\",\"pid\":1,\"proof\":\"00\"}")
             (server (make-network-process
                      :name "ematrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                      :family 'ipv4 :noquery t
                      :filter (lambda (connection _)
                                (process-send-string
                                 connection
                                 (format "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\
Content-Length: %d\r\nConnection: close\r\n\r\n%s"
                                         (length answer) answer))
                                (process-send-eof connection))))
             (url (format "http://127.0.0.1:%d" (process-contact server :service))))
        (unwind-protect
            (pcase (ematrix-e2ee--probe url)
              (`(other . ,what) (should (string-match-p "cannot show it is yours" what))
               (should (string-match-p "pid 1" what)))
              (result (ert-fail (list "an impostor was taken for the proxy" result))))
          (delete-process server))))))

;;;; ematrix integration

(ert-deftest ematrix-e2ee-test-connect-prepares-a-new-login ()
  (ematrix-e2ee-test--with-state
    (let (prepared allowed login-session)
      (cl-letf (((symbol-function 'ematrix-e2ee--prepare)
                 (lambda () (setq prepared t
                                  ematrix-e2ee--url "http://127.0.0.1:9999")))
                ((symbol-function 'ematrix-e2ee--allow-homeserver)
                 (lambda (homeserver) (setq allowed homeserver)))
                ((symbol-function 'ematrix-api)
                 (lambda (session &rest _) (setq login-session session) nil)))
        (ematrix-connect :user-id "@me:example.org" :password "secret"
                         :uri-prefix "https://matrix.example.org"))
      (should prepared)
      (should (equal allowed "https://matrix.example.org"))
      ;; The session keeps its homeserver; requests go through the proxy.
      (should (equal (ematrix-server-uri-prefix (ematrix-session-server login-session))
                     "https://matrix.example.org")))))

(ert-deftest ematrix-e2ee-test-connect-prepares-a-saved-session ()
  (ematrix-e2ee-test--with-state
    (let ((session (ematrix-e2ee-test--session "@me:example.org" "https://matrix.example.org"))
          allowed synced)
      (cl-letf (((symbol-function 'ematrix-e2ee--prepare) #'ignore)
                ((symbol-function 'ematrix-e2ee--allow-homeserver)
                 (lambda (homeserver) (setq allowed homeserver)))
                ((symbol-function 'ematrix--sync) (lambda (session &rest _) (setq synced session))))
        (ematrix-connect :session session))
      (should (eq synced session))
      (should (equal allowed "https://matrix.example.org")))))

(ert-deftest ematrix-e2ee-test-connect-without-the-proxy-fails ()
  ;; End-to-end encryption is not optional: no proxy, no connection.
  (ematrix-e2ee-test--with-state
    (let ((session (ematrix-e2ee-test--session "@me:example.org" "https://matrix.example.org")))
      (cl-letf (((symbol-function 'ematrix-e2ee--locate-binary) #'ignore)
                ((symbol-function 'ematrix--sync)
                 (lambda (&rest _) (error "Synced without the proxy"))))
        (let ((ematrix-e2ee-auto-install nil))
          (should-error (ematrix-connect :session session) :type 'user-error))
        (should-not ematrix-sessions)))))

(ert-deftest ematrix-e2ee-test-discovered-bare-hostname-gets-https ()
  (ematrix-e2ee-test--with-state
    (let (allowed)
      (cl-letf (((symbol-function 'ematrix-e2ee--prepare) #'ignore)
                ((symbol-function 'ematrix-e2ee--allow-homeserver)
                 (lambda (homeserver) (setq allowed homeserver)))
                ((symbol-function 'ematrix--hostname-uri) (lambda (name) name))
                ((symbol-function 'ematrix-api) #'ignore))
        (ematrix-connect :user-id "@me:example.org" :password "secret"))
      (should (equal allowed "https://example.org")))))

(ert-deftest ematrix-e2ee-test-requests-go-through-the-proxy ()
  (ematrix-e2ee-test--with-state
    (let ((ematrix-e2ee--url "http://127.0.0.1:9999")
          (session (ematrix-e2ee-test--session "@me:example.org" "https://matrix.example.org"))
          url)
      (setf (ematrix-session-token session) "tok")
      (cl-letf (((symbol-function 'plz) (lambda (_method u &rest _) (setq url u))))
        (ematrix-api session "sync" :params '(("since" "s1"))))
      (should (equal url (concat "http://127.0.0.1:9999/_ematrix/hs/"
                                 (base64url-encode-string "https://matrix.example.org" t)
                                 "/_matrix/client/r0/sync?since=s1")))
      ;; Media too, which the proxy decrypts.
      (should (equal (ematrix--mxc-to-url "mxc://example.org/abc" session)
                     (concat "http://127.0.0.1:9999/_ematrix/hs/"
                             (base64url-encode-string "https://matrix.example.org" t)
                             "/_matrix/media/r0/download/example.org/abc"))))))

(ert-deftest ematrix-e2ee-test-no-request-without-the-proxy ()
  (ematrix-e2ee-test--with-state
    (let ((ematrix-e2ee--url nil)
          (session (ematrix-e2ee-test--session "@me:example.org" "https://matrix.example.org")))
      (cl-letf (((symbol-function 'plz) (lambda (&rest _) (error "Requested without the proxy"))))
        (should-error (ematrix-api session "sync") :type 'ematrix-proxy-not-running)))))

(ert-deftest ematrix-e2ee-test-allow-homeserver-uses-the-admin-api ()
  (ematrix-e2ee-test--with-temp-dir dir
    (ematrix-e2ee-test--with-state
      (let ((ematrix-e2ee--url "http://127.0.0.1:9999")
            (ematrix-e2ee--token-file (expand-file-name "token" dir))
            request)
        (with-temp-file ematrix-e2ee--token-file (insert "s3cret\n"))
        (cl-letf (((symbol-function 'plz)
                   (lambda (method url &rest args)
                     (setq request (list method url (plist-get args :headers)
                                         (plist-get args :body)))
                     "{\"homeservers\": [\"https://matrix.example.org/\"]}")))
          (ematrix-e2ee--allow-homeserver "https://matrix.example.org"))
        (pcase-let ((`(,method ,url ,headers ,body) request))
          (should (eq method 'post))
          (should (equal url "http://127.0.0.1:9999/_ematrix/homeservers"))
          (should (equal (alist-get "Authorization" headers nil nil #'equal) "Bearer s3cret"))
          (should (equal (json-parse-string body :object-type 'alist)
                         '((homeserver . "https://matrix.example.org")))))))))

;;;; Edits

(require 'ematrix-room)

(defun ematrix-e2ee-test--message (id sender &optional marker)
  "Return an m.room.message event ID from SENDER.
MARKER is the proxy's marker in `unsigned' (`ematrix--e2ee-marker'), as parsed."
  (make-ematrix-event :id id :sender (make-ematrix-user :id sender)
                    :type "m.room.message" :origin-server-ts 1
                    :content '((msgtype . "m.text") (body . "original"))
                    :unsigned (and marker (list (cons ematrix--e2ee-marker marker)))))

(cl-defun ematrix-e2ee-test--edit (id sender target
                                    &key marker (type "m.room.message") (ts 2)
                                    (new-content t))
  "Return event ID from SENDER, of TYPE, an edit of event TARGET.
MARKER as in `ematrix-e2ee-test--message'; TS is its timestamp;
without NEW-CONTENT, it has no `m.new_content'."
  (make-ematrix-event
   :id id :sender (make-ematrix-user :id sender) :type type :origin-server-ts ts
   :content `((msgtype . "m.text") (body . "* edited")
              ,@(and new-content '((m.new_content (msgtype . "m.text") (body . "edited"))))
              (m.relates_to (rel_type . "m.replace") (event_id . ,target)))
   :unsigned (and marker (list (cons ematrix--e2ee-marker marker)))))

(defmacro ematrix-e2ee-test--with-mode (&rest body)
  "Run BODY.  (Edit validity used to need a mode; it is built in now.)"
  (declare (indent 0))
  `(progn ,@body))

(ert-deftest ematrix-e2ee-test-edits-follow-the-spec ()
  (ematrix-e2ee-test--with-mode
    (let ((original (ematrix-e2ee-test--message "$orig" "@alice:x")))
      ;; The sender's own edit replaces the message ...
      (should (ematrix--events-equal-p
               original (ematrix-e2ee-test--edit "$e1" "@alice:x" "$orig")))
      ;; ... nobody else's does,
      (should-not (ematrix--events-equal-p
                   original (ematrix-e2ee-test--edit "$e2" "@mallory:x" "$orig")))
      ;; nor one that changes the type,
      (should-not (ematrix--events-equal-p
                   original (ematrix-e2ee-test--edit "$e3" "@alice:x" "$orig"
                                                   :type "m.sticker")))
      ;; or has no `m.new_content'.
      (should-not (ematrix--events-equal-p
                   original (ematrix-e2ee-test--edit "$e4" "@alice:x" "$orig"
                                                   :new-content nil)))
      ;; State events are not edited.
      (let ((state (ematrix-e2ee-test--message "$state" "@alice:x")))
        (setf (ematrix-event-state-key state) "")
        (should-not (ematrix--events-equal-p
                     state (ematrix-e2ee-test--edit "$e5" "@alice:x" "$state")))))))

(ert-deftest ematrix-e2ee-test-edits-of-edits ()
  (ematrix-e2ee-test--with-mode
    (let ((first (ematrix-e2ee-test--edit "$e1" "@alice:x" "$orig" :ts 2)))
      ;; A later edit of the same message replaces the earlier one ...
      (should (ematrix--events-equal-p
               first (ematrix-e2ee-test--edit "$e2" "@alice:x" "$orig" :ts 3)))
      ;; ... but an edit of the edit is no edit.
      (should-not (ematrix--event-replaces-p
                   (ematrix-e2ee-test--edit "$e3" "@alice:x" "$e1" :ts 4)
                   first)))))

(ert-deftest ematrix-e2ee-test-encrypted-messages-take-encrypted-edits-only ()
  (ematrix-e2ee-test--with-mode
    (let ((decrypted (ematrix-e2ee-test--message "$orig" "@alice:x" '((decrypted . t))))
          (placeholder (ematrix-e2ee-test--message "$utd" "@alice:x"
                                                 '((utd . t) (session_id . "s")))))
      ;; A plaintext edit, which the homeserver could have made up, does
      ;; not replace an encrypted message, nor a placeholder for one ...
      (should-not (ematrix--events-equal-p
                   decrypted (ematrix-e2ee-test--edit "$p1" "@alice:x" "$orig")))
      (should-not (ematrix--events-equal-p
                   placeholder (ematrix-e2ee-test--edit "$p2" "@alice:x" "$utd")))
      ;; ... an encrypted one does, and so does the proxy's repair.
      (should (ematrix--events-equal-p
               decrypted (ematrix-e2ee-test--edit "$c1" "@alice:x" "$orig"
                                                :marker '((decrypted . t)))))
      (should (ematrix--events-equal-p
               placeholder (ematrix-e2ee-test--edit "$utd~decrypted" "@alice:x" "$utd"
                                                  :marker '((decrypted . t)
                                                            (repairs . "$utd")))))
      ;; A later plaintext edit does not replace an encrypted edit either.
      (should-not (ematrix--events-equal-p
                   (ematrix-e2ee-test--edit "$c1" "@alice:x" "$orig" :ts 2
                                          :marker '((decrypted . t)))
                   (ematrix-e2ee-test--edit "$p3" "@alice:x" "$orig" :ts 3)))
      ;; A message sent before the room was encrypted may be edited after.
      (should (ematrix--events-equal-p
               (ematrix-e2ee-test--message "$plain" "@alice:x")
               (ematrix-e2ee-test--edit "$c2" "@alice:x" "$plain"
                                      :marker '((decrypted . t))))))))

(ert-deftest ematrix-e2ee-test-edits-stand-ins-still-match ()
  ;; ematrix looks up a reaction's target with a stand-in that has an ID
  ;; only: an edit of that ID still matches it.
  (ematrix-e2ee-test--with-mode
    (should (ematrix--events-equal-p
             (make-ematrix-event :id "$orig")
             (ematrix-e2ee-test--edit "$e1" "@alice:x" "$orig")))))

(ert-deftest ematrix-e2ee-test-forged-edit-is-shown-on-its-own ()
  ;; Through ematrix's own replacing: a forged edit leaves the message be
  ;; (and the room handler then inserts the edit as a message of its own).
  (ematrix-e2ee-test--with-mode
    (with-temp-buffer
      (let* ((original (ematrix-e2ee-test--message "$orig" "@alice:x" '((decrypted . t))))
             (ematrix-ewoc (ewoc-create #'ignore)))
        (ewoc-enter-last ematrix-ewoc original)
        (should-not (ematrix-room--replace-event
                     (ematrix-e2ee-test--edit "$forged" "@mallory:x" "$orig"
                                            :marker '((decrypted . t)))))
        (should-not (ematrix-room--replace-event
                     (ematrix-e2ee-test--edit "$plain" "@alice:x" "$orig")))
        (should (eq (ewoc-data (ewoc-nth ematrix-ewoc 0)) original))
        (let ((edit (ematrix-e2ee-test--edit "$real" "@alice:x" "$orig"
                                           :marker '((decrypted . t)))))
          (should (ematrix-room--replace-event edit))
          (should (eq (ewoc-data (ewoc-nth ematrix-ewoc 0)) edit)))))))

;;;; A real proxy

(defmacro ematrix-e2ee-test--with-proxy (config-var port-var extra &rest body)
  "Run BODY with a config for a real proxy, in fresh state.
CONFIG-VAR is bound to its file, PORT-VAR to its port; EXTRA is
more config."
  (declare (indent 3))
  (let ((dir (make-symbol "dir")))
    `(progn
       (skip-unless ematrix-e2ee-test--program)
       (ematrix-e2ee-test--with-temp-dir ,dir
         (ematrix-e2ee-test--with-state
           (let* ((,port-var (ematrix-e2ee-test--free-port))
                  (,config-var (ematrix-e2ee-test--write-config ,dir ,port-var ,extra))
                  (ematrix-e2ee-program ematrix-e2ee-test--program)
                  (ematrix-e2ee-config-file ,config-var)
                  ;; A started proxy deletes older binaries here.
                  (ematrix-e2ee-binary-directory (expand-file-name "managed/" ,dir))
                  (ematrix-e2ee-binary-version (ematrix-e2ee--binary-version
                                              ematrix-e2ee-test--program)))
             ,@body))))))

(ert-deftest ematrix-e2ee-test-recovery-request ()
  "The recovery requests reach a real proxy, and its refusals are answers."
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (ematrix-e2ee--ensure)
    (unwind-protect
        (pcase-let ((`(,status . ,body) (ematrix-recovery--request 'get "recovery" "@nobody:example.org")))
          ;; No such session: refused, with why.
          (should (memq status '(404 409)))
          (should (stringp (alist-get 'error body))))
      (ematrix-e2ee-stop))))

(ert-deftest ematrix-e2ee-test-proxy-lifecycle ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config)
    (let* ((url (ematrix-e2ee--ensure))
           (process ematrix-e2ee--process))
      ;; Started, and answering.
      (should (equal url (format "http://127.0.0.1:%d" port)))
      (should (process-live-p process))
      (should (process-get process 'ready))
      (should (string-match-p "--exit-on-stdin-close"
                              (mapconcat #'identity (process-command process) " ")))
      ;; Asked again, it is the same.
      (should (equal (ematrix-e2ee--ensure) url))
      (should (eq ematrix-e2ee--process process))
      ;; Another Emacs finds it running and uses it.
      (let ((ematrix-e2ee--process nil))
        (should (equal (ematrix-e2ee--ensure) url))
        (should-not ematrix-e2ee--process)
        (should (eql (alist-get 'pid ematrix-e2ee--adopted) (process-id process)))
        (should (timerp ematrix-e2ee--watchdog-timer))
        (ematrix-e2ee--cancel-watchdog)
        (setq ematrix-e2ee--adopted nil))
      ;; The last session gone, it stops: SIGTERM, a clean exit.
      (ematrix-e2ee--on-disconnect)
      (should (ematrix-e2ee-test--wait-for (lambda () (not (process-live-p process))) 10))
      (ematrix-e2ee--drain process)
      (should (eq (process-exit-status process) 0))
      (should (string-match-p "terminated; shutting down" (ematrix-e2ee-test--log)))
      (should-not ematrix-e2ee--process)
      (should-not (timerp ematrix-e2ee--restart-timer))
      (should (eq (ematrix-e2ee--probe url) 'nothing)))))

(ert-deftest ematrix-e2ee-test-proxy-serves-the-homeservers-it-is-told ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (ematrix-e2ee--ensure)
    (let ((answer (ematrix-e2ee--allow-homeserver "https://matrix.example.org")))
      (should (member "https://matrix.example.org/"
                      (append (alist-get 'homeservers answer) nil))))
    ;; Telling it again is harmless.
    (ematrix-e2ee--allow-homeserver "https://matrix.example.org")
    ;; One in the clear is refused, with the proxy's reason.
    (should (string-match-p "https"
                            (cadr (should-error
                                   (ematrix-e2ee--allow-homeserver "http://matrix.example.org")
                                   :type 'user-error))))))

(ert-deftest ematrix-e2ee-test-proxy-of-another-store-is-not-ours ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((url (ematrix-e2ee--ensure)))
      (should (eq (car (ematrix-e2ee--probe url)) 'proxy))
      ;; As if this config's store were another: that proxy is not ours.
      (let ((ematrix-e2ee--token-file (make-temp-file "ematrix-e2ee-test-token" nil nil "x\n")))
        (unwind-protect
            (should (eq (car (ematrix-e2ee--probe url)) 'other))
          (delete-file ematrix-e2ee--token-file))))))

(ert-deftest ematrix-e2ee-test-proxy-older-than-needed-is-replaced ()
  ;; This package was upgraded, and reloaded, while its proxy ran.
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let* ((url (ematrix-e2ee--ensure))
           (old ematrix-e2ee--process))
      (process-put old 'version "0.0.1")
      (should (equal (ematrix-e2ee--ensure) url))
      (should-not (process-live-p old))
      (should (process-live-p ematrix-e2ee--process))
      (should-not (eq ematrix-e2ee--process old))
      (should (process-get ematrix-e2ee--process 'ready))
      (should (eq (car (ematrix-e2ee--probe url)) 'proxy)))))

(ert-deftest ematrix-e2ee-test-proxy-start-deletes-older-binaries ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((old (ematrix-e2ee-test--fake-binary (ematrix-e2ee--managed-binary "0.0.1") "0.0.1"))
          (newer (ematrix-e2ee-test--fake-binary (ematrix-e2ee--managed-binary "99.0.0") "99.0.0")))
      (ematrix-e2ee--ensure)
      (should-not (file-exists-p (file-name-directory (directory-file-name
                                                       (file-name-directory old)))))
      (should (file-exists-p newer))
      (should (string-match-p "deleted the binaries of ematrix-e2ee 0.0.1"
                              (ematrix-e2ee-test--log))))))

(ert-deftest ematrix-e2ee-test-proxy-is-restarted-after-kill ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let* ((url (ematrix-e2ee--ensure))
           (first ematrix-e2ee--process))
      (signal-process first 'SIGKILL)
      (should (ematrix-e2ee-test--wait-for
               (lambda () (and ematrix-e2ee--process
                               (not (eq ematrix-e2ee--process first))
                               (process-get ematrix-e2ee--process 'ready)))
               20))
      (should (string-match-p "restarting in" (ematrix-e2ee-test--log)))
      (should (eq (car (ematrix-e2ee--probe url)) 'proxy))
      ;; A restarted proxy is supervised as well.
      (should (process-get ematrix-e2ee--process 'supervised)))))

(ert-deftest ematrix-e2ee-test-proxy-connecting-during-a-pending-restart ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (ematrix-e2ee--ensure)
    (let ((ematrix-e2ee--backoff-unit 0.5))
      (signal-process ematrix-e2ee--process 'SIGKILL)
      (should (ematrix-e2ee-test--wait-for (lambda () (timerp ematrix-e2ee--restart-timer)) 5))
      ;; ematrix-connect now: it starts the proxy itself, and only it does.
      (ematrix-e2ee--ensure)
      (should-not (timerp ematrix-e2ee--restart-timer))
      (ematrix-e2ee-test--wait-for #'ignore 1)
      (should (process-live-p ematrix-e2ee--process))
      (let ((log (ematrix-e2ee-test--log)))
        (should-not (string-match-p "in use by" log))
        (should (= (cl-count-if (lambda (line) (string-match-p "\\] started " line))
                                (split-string log "\n"))
                   2))))))

(ert-deftest ematrix-e2ee-test-proxy-started-by-a-timer-during-the-probe ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((probe (symbol-function 'ematrix-e2ee--probe))
          (fired nil))
      ;; A supervised restart fires while ensure waits for its probe.
      (cl-letf (((symbol-function 'ematrix-e2ee--probe)
                 (lambda (url &optional timeout)
                   (prog1 (funcall probe url timeout)
                     (unless fired
                       (setq fired t)
                       (ematrix-e2ee--restart-supervised))))))
        (ematrix-e2ee--ensure))
      (should fired)
      (should (process-live-p ematrix-e2ee--process))
      (should (process-get ematrix-e2ee--process 'ready))
      (let ((log (ematrix-e2ee-test--log)))
        (should-not (string-match-p "in use by" log))
        (should (= (cl-count-if (lambda (line) (string-match-p "\\] started " line))
                                (split-string log "\n"))
                   1))))))

(ert-deftest ematrix-e2ee-test-proxy-outlives-its-log-buffer ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((url (ematrix-e2ee--ensure))
          (process ematrix-e2ee--process))
      ;; What `ematrix-disconnect' does to every ematrix buffer, whatever
      ;; sessions remain: the proxy keeps running.
      (ematrix-kill-buffers)
      (should (get-buffer ematrix-e2ee--log-buffer-name))
      (kill-buffer ematrix-e2ee--log-buffer-name)
      (ematrix-e2ee-test--wait-for #'ignore 1)
      (should (process-live-p process))
      (should (eq ematrix-e2ee--process process))
      (should (eq (car (ematrix-e2ee--probe url)) 'proxy))
      ;; The log starts again where it left off.
      (ematrix-e2ee-stop)
      (should (ematrix-e2ee-test--wait-for (lambda () (not (process-live-p process))) 10))
      (ematrix-e2ee--drain process)
      (should (string-match-p "terminated; shutting down" (ematrix-e2ee-test--log))))))

(ert-deftest ematrix-e2ee-test-proxy-supervision-gives-up ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore port)
    (ematrix-e2ee--ensure)
    (let (warning)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (setq warning message))))
        ;; The config breaks, then the proxy dies: every restart fails.
        (with-temp-buffer
          (insert-file-contents config)
          (goto-char (point-max))
          (insert "store_passphrase_command = \"exit 3\"\n")
          (write-region nil nil config))
        (signal-process ematrix-e2ee--process 'SIGKILL)
        (should (ematrix-e2ee-test--wait-for (lambda () warning) 30)))
      (should (string-match-p "failed to start 4 times" warning))
      (should (string-match-p "store_passphrase_command failed" warning))
      (should-not ematrix-e2ee--process)
      (should-not (timerp ematrix-e2ee--restart-timer)))))

(ert-deftest ematrix-e2ee-test-proxy-start-up-failure-is-reported ()
  (ematrix-e2ee-test--with-proxy config port "store_passphrase_command = \"exit 3\""
    (ignore config port)
    (let ((error (should-error (ematrix-e2ee--ensure) :type 'user-error)))
      (should (string-match-p "exited at start-up" (cadr error)))
      (should (string-match-p "store_passphrase_command failed" (cadr error))))
    ;; Not supervised before it ever answered: nothing restarts it.
    (should-not ematrix-e2ee--process)
    (should-not (timerp ematrix-e2ee--restart-timer))))

(ert-deftest ematrix-e2ee-test-proxy-downgrade-is-named ()
  (ematrix-e2ee-test--with-proxy config port nil
    (ignore port)
    (let ((store (expand-file-name "store" (file-name-directory config))))
      (make-directory store t)
      (with-temp-file (expand-file-name ".version" store)
        (insert "99.0.0\n")))
    (let ((error (should-error (ematrix-e2ee--ensure) :type 'user-error)))
      (should (string-match-p "newer than this" (cadr error)))
      (should (string-match-p "install ≥ 99.0.0" (cadr error))))))

(ert-deftest ematrix-e2ee-test-proxy-port-taken-by-something-else ()
  (ematrix-e2ee-test--with-temp-dir dir
    (ematrix-e2ee-test--with-state
      (skip-unless ematrix-e2ee-test--program)
      (let* ((server (make-network-process
                      :name "ematrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                      :family 'ipv4 :noquery t
                      :filter (lambda (connection _)
                                (process-send-string
                                 connection
                                 "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nhi")
                                (process-send-eof connection))))
             (port (process-contact server :service))
             (ematrix-e2ee-program ematrix-e2ee-test--program)
             (ematrix-e2ee-config-file (ematrix-e2ee-test--write-config dir port))
             (ematrix-e2ee-binary-version (ematrix-e2ee--binary-version ematrix-e2ee-test--program)))
        (unwind-protect
            (should (string-match-p "in use by something else"
                                    (cadr (should-error (ematrix-e2ee--ensure)
                                                        :type 'user-error))))
          (delete-process server))
        (should-not ematrix-e2ee--process)))))

(provide 'ematrix-e2ee-test)

;;; ematrix-e2ee-test.el ends here
