;;; ematrix-api.el --- Matrix API library              -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2023  Free Software Foundation, Inc.
;; Copyright (C) 2026  Ben H. W.

;; Author: Adam Porter <adam@alphapapa.net>
;; Maintainer: Ben H. W. <foss@bhw.name>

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

;;;; Debugging

;; NOTE: Uncomment this form and `emacs-lisp-byte-compile-and-load' the file to enable
;; `ematrix-debug' messages.  This is commented out by default because, even though the
;; messages are only displayed when `warning-minimum-log-level' is `:debug' at runtime, if
;; that is so at expansion time, the expanded macro calls format the message and check the
;; log level at runtime, which is not zero-cost.

;; (eval-and-compile
;;   (setq-local warning-minimum-log-level nil)
;;   (setq-local warning-minimum-log-level :debug))

;;;; Requirements

(require 'json)
(require 'url-parse)
(require 'url-util)

(require 'plz)

(require 'ematrix-macros)
(require 'ematrix-structs)

;;;; Variables


;;;; Customization


;;;; Commands


;;;; Functions

(defvar ematrix-e2ee--url nil
  "Base URL of the running E2EE proxy, or nil when it is not running.
Every request to a homeserver goes through the proxy (see
`ematrix-e2ee'), which sets this.")

(define-error 'ematrix-proxy-not-running "Ematrix: The E2EE proxy is not running")

(defun ematrix--base-url (session)
  "Return the base URL of requests to SESSION's homeserver.
Requests go through the E2EE proxy, at `ematrix-e2ee--url', which
learns the homeserver from the path: \"/_ematrix/hs/\" and the
homeserver's base URL, base64url-encoded."
  (unless ematrix-e2ee--url
    (signal 'ematrix-proxy-not-running nil))
  (concat ematrix-e2ee--url "/_ematrix/hs/"
          (base64url-encode-string
           (ematrix-server-uri-prefix (ematrix-session-server session)) t)))

(cl-defun ematrix-api (session endpoint
                             &key then data params queue
                             (content-type "application/json")
                             (data-type 'text)
                             (else #'ematrix-api-error) (method 'get)
                             ;; FIXME: What's the right term for the URL part after "/_matrix/"?
                             (endpoint-category "client")
                             (json-read-fn #'json-read)
                             ;; NOTE: Hard to say what the default timeouts
                             ;; should be.  Sometimes the matrix.org homeserver
                             ;; can get slow and respond a minute or two later.
                             (connect-timeout 10) (timeout 60)
                             (version "r0"))
  "Make API request on SESSION to ENDPOINT.
The request automatically uses SESSION's server, URI prefix, and
access token, and goes through the E2EE proxy (see
`ematrix--base-url').

These keyword arguments are passed to `plz', which see: THEN,
DATA (passed as BODY), QUEUE (passed to `plz-queue', which see),
DATA-TYPE (passed as BODY-TYPE), ELSE, METHOD,
JSON-READ-FN (passed as AS), CONNECT-TIMEOUT, TIMEOUT.

Other arguments include PARAMS (used as the URL's query
parameters), ENDPOINT-CATEGORY (added to the endpoint URL), and
VERSION (added to the endpoint URL, unless nil).

Note that most Matrix requests expect JSON-encoded data, so
usually the DATA argument should be passed through
`json-encode'."
  (declare (indent defun))
  (pcase-let* (((cl-struct ematrix-session token) session)
               (path (if version
                         (format "/_matrix/%s/%s/%s" endpoint-category version endpoint)
                       (format "/_matrix/%s/%s" endpoint-category endpoint)))
               (query (url-build-query-string params))
               (url (concat (ematrix--base-url session) path "?" query))
               (headers (ematrix-alist "Content-Type" content-type))
               (plz-args))
    (when token
      ;; Almost every request will require a token (only a few, like checking login flows, don't),
      ;; so we simplify the API by using the token automatically when the session has one.
      (push (cons "Authorization" (concat "Bearer " token)) headers))
    (setf plz-args (list method url :headers headers :body data :body-type data-type
                         :as json-read-fn :then then :else else
                         :connect-timeout connect-timeout :timeout timeout :noquery t))
    ;; Omit `then' from debugging because if it's a partially applied
    ;; function on the session object, which may be very large, it
    ;; will take a very long time to print into the warnings buffer.
    ;;  (ematrix-debug (current-time) method url headers)
    (if queue
        (plz-run
         (apply #'plz-queue queue plz-args))
      (apply #'plz plz-args))))

(define-error 'ematrix-api-error "Ematrix API error" 'error)

(defun ematrix-api-error (plz-error)
  "Signal an Ematrix API error for PLZ-ERROR."
  ;; This feels a little messy, but it seems to be reasonable.
  (pcase-let* (((cl-struct plz-error response
                           (message plz-message) (curl-error `(,curl-exit-code . ,curl-message)))
                plz-error)
               (status (when (plz-response-p response)
                         (plz-response-status response)))
               (body (when (plz-response-p response)
                       (plz-response-body response)))
               (json-object (when body
                              (ignore-errors
                                (json-read-from-string body))))
               (error-message (format "%S: %s"
                                      (or curl-exit-code status)
                                      (or (when json-object
                                            (alist-get 'error json-object))
                                          curl-message
                                          plz-message))))

    (signal 'ematrix-api-error (list error-message))))

;;;; Footer

(provide 'ematrix-api)

;;; ematrix-api.el ends here
