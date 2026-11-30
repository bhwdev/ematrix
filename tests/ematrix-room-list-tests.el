;;; ematrix-room-list-tests.el --- Tests for the room list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-room-list)
(require 'ematrix-directory)

(defmacro ematrix-room-list-tests--with-rooms (&rest body)
  "Evaluate BODY with sessions `me' (rooms `general', `dm') and `alt' (room `work')."
  (declare (indent 0) (debug t))
  `(let* ((general (make-ematrix-room :id "!g" :display-name "General" :status 'join :latest-ts 3))
          (dm (make-ematrix-room :id "!d" :display-name "Alice" :status 'join :latest-ts 1
                                 :unread-notifications '((notification_count . 2)
                                                         (highlight_count . 1))))
          (work (make-ematrix-room :id "!w" :display-name "Work" :status 'join :latest-ts 2
                                   :unread-notifications '((notification_count . 5))))
          (me (make-ematrix-session :user (make-ematrix-user :id "@me:a") :rooms (list general dm)))
          (alt (make-ematrix-session :user (make-ematrix-user :id "@alt:b") :rooms (list work)))
          (ematrix-sessions (list (cons "@me:a" me) (cons "@alt:b" alt)))
          (ematrix-room-list-avatars nil))
     (cl-letf (((symbol-function 'ematrix--room-direct-p) (lambda (room _) (eq room dm)))
               ((symbol-function 'ematrix--room-unread-p)
                (lambda (room _) (> (or (map-elt (ematrix-room-unread-notifications room)
                                                 'notification_count)
                                        0)
                                    0))))
       ,@body)))

(ert-deftest ematrix-room-list-filters ()
  (ematrix-room-list-tests--with-rooms
    (with-temp-buffer
      (cl-flet ((kept ()
                  (cl-loop for (_ . session) in ematrix-sessions
                           append (cl-loop for room in (ematrix-session-rooms session)
                                           when (ematrix-room-list--keep-p room session)
                                           collect (ematrix-room-id room)))))
        (should (equal '("!g" "!d" "!w") (kept)))
        (setq ematrix-room-list-filters '((account . "@me:a")))
        (should (equal '("!g" "!d") (kept)))
        (setq ematrix-room-list-filters '((direct . t)))
        (should (equal '("!d") (kept)))
        (setq ematrix-room-list-filters '((unread . t)))
        (should (equal '("!d" "!w") (kept)))
        (setq ematrix-room-list-filters '((name . "^w") (unread . t)))
        (should (equal '("!w") (kept)))
        (should (equal " [/^w/ unread]" (ematrix-room-list--filters-string)))))))

(ert-deftest ematrix-room-list-rail ()
  (ematrix-room-list-tests--with-rooms
    (let ((opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'display-buffer-in-side-window) #'ignore)
                    ((symbol-function 'ematrix-view-room)
                     (lambda (room session) (push (cons room session) opened))))
            (ematrix-room-list-rail-toggle)
            (with-current-buffer "*Ematrix Rail*"
              ;; Unread first (newest first), then the others.
              (should (equal "W 5\nA 2\nG \n" (buffer-substring-no-properties (point-min) (point-max))))
              ;; Mentions are in the error face, other unread in the warning one.
              (should (eq 'warning (get-text-property 3 'face)))
              (should (eq 'error (get-text-property 7 'face)))
              (goto-char (point-min))
              (forward-line 1)
              (ematrix-room-list-rail-open)
              (should (equal opened (list (cons dm me))))))
        (when (get-buffer "*Ematrix Rail*") (kill-buffer "*Ematrix Rail*"))))))

(ert-deftest ematrix-room-list-click-action ()
  (let ((opened 0))
    (cl-letf (((symbol-function 'mouse-set-point) #'ignore)
              ((symbol-function 'ematrix-room-list-RET) (lambda () (interactive) (cl-incf opened))))
      (let ((ematrix-room-list-click-action 'open))
        (ematrix-room-list-mouse-1 nil)
        (ematrix-room-list-double-mouse-1 nil))
      (should (= 1 opened))
      (let ((ematrix-room-list-click-action 'double))
        (ematrix-room-list-mouse-1 nil)
        (ematrix-room-list-double-mouse-1 nil))
      (should (= 2 opened))
      (let ((ematrix-room-list-click-action 'point))
        (ematrix-room-list-mouse-1 nil)
        (ematrix-room-list-double-mouse-1 nil))
      (should (= 2 opened)))))

(ert-deftest ematrix-room-list-filtered-buffer ()
  (ematrix-room-list-tests--with-rooms
    (let ((ematrix-room-list-visibility-cache nil))
      (unwind-protect
          (progn
            (ematrix-room-list :display-buffer-action nil)
            (with-current-buffer "*Ematrix Room List*"
              (should (string-match-p "!w" (buffer-string)))
              (ematrix-room-list-filter-account "@me:a")
              (should-not (string-match-p "!w" (buffer-string)))
              (should (string-match-p "!g" (buffer-string)))
              (should (equal " [@me:a]" mode-line-process))
              (ematrix-room-list-filter-clear)
              (should (string-match-p "!w" (buffer-string)))
              (should-not mode-line-process)))
        (when (get-buffer "*Ematrix Room List*") (kill-buffer "*Ematrix Room List*"))))))

(ert-deftest ematrix-space-page-pages-and-via ()
  (let* ((session (make-ematrix-session :user (make-ematrix-user :id "@me:a")))
         (space (make-ematrix-room :id "!space:a" :display-name "Space" :type "m.space"))
         (calls nil)
         (pages `(((rooms . [((room_id . "!space:a") (name . "Space") (num_joined_members . 3)
                              (children_state . [((state_key . "!one:b") (content (via . ["b"])))
                                                 ((state_key . "!two:c") (content (via . ["c" "a"])))]))
                             ((room_id . "!one:b") (name . "One") (num_joined_members . 1)
                              (children_state . []))])
                   (next_batch . "page2"))
                  ((rooms . [((room_id . "!two:c") (name . "Two") (num_joined_members . 2)
                              (children_state . []))])))))
    (should (equal '(("!one:b" "b") ("!two:c" "c" "a"))
                   (ematrix-directory--children-via (alist-get 'rooms (car pages)))))
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest args)
                 (push (cons endpoint (plist-get args :params)) calls)
                 (funcall (plist-get args :then) (pop pages))))
              ((symbol-function 'display-buffer) #'ignore)
              (inhibit-message t))
      (ematrix-view-space space session)
      (let ((buffer (cl-find-if (lambda (buffer) (string-prefix-p "*Ematrix Directory: space"
                                                                  (buffer-name buffer)))
                                (buffer-list))))
        (unwind-protect
            (with-current-buffer buffer
              (should (equal "page2" (alist-get 'next-batch ematrix-directory-etc)))
              (ematrix-directory-next)
              (should (equal '("rooms/!space:a/hierarchy" ("from" "page2")) (car calls)))
              (should (string-match-p "Two" (buffer-string)))
              (should (string-match-p "One" (buffer-string)))
              ;; Both pages' via kept.
              (should (equal '("c" "a") (alist-get "!two:c" (alist-get 'via ematrix-directory-etc)
                                                   nil nil #'equal)))
              (should-not (alist-get 'next-batch ematrix-directory-etc))
              (should-error (ematrix-directory-next) :type 'user-error))
          (kill-buffer buffer))))))

;;;; Room completion

(defun ematrix-room-list-tests--bridged (id name &optional protocol network ts)
  "Return a room ID named NAME, bridged to PROTOCOL (NETWORK), active at TS."
  (make-ematrix-room
   :id id :display-name name :latest-ts ts
   :state (when protocol
            (list (make-ematrix-event
                   :type "m.bridge" :state-key "bridge"
                   :content `((protocol (id . ,protocol))
                              ,@(when network `((network (displayname . ,network))))))))))

(ert-deftest ematrix-complete-room-labels-sorts-and-annotates ()
  (let* ((now (* 1000 (float-time)))
         (rooms (list (ematrix-room-list-tests--bridged "!1" "Jane" "gvoice" nil (- now (* 3 86400000)))
                      (ematrix-room-list-tests--bridged "!2" "Jane" "whatsapp" nil (- now 3600000))
                      (ematrix-room-list-tests--bridged "!3" "Sam" "whatsapp" nil now)
                      (ematrix-room-list-tests--bridged "!4" "Sam" "whatsapp" nil 1)
                      (ematrix-room-list-tests--bridged "!5" "Ann (Acme), Bo (Acme)" "slackgo" "Acme" 2)
                      (ematrix-room-list-tests--bridged "!6" "Plain")))
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:x") :rooms rooms))
         (ematrix-sessions (list (cons "@me:x" session)))
         seen)
    (setf (ematrix-room-unread-notifications (nth 1 rooms)) '((notification_count . 2)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let* ((metadata (funcall table "" nil 'metadata))
                        (sort (alist-get 'display-sort-function (cdr metadata)))
                        (annotate (alist-get 'annotation-function (cdr metadata))))
                   (setf seen (list (funcall sort (all-completions "" table))
                                    (substring-no-properties (funcall annotate "Jane (WA)")))))
                 "Jane (WA)")))
      (should (equal (list (nth 1 rooms) session)
                     (ematrix-complete-room :suggest nil))))
    (should (equal '("Sam (WA) <!3>" "Jane (WA)" "Jane (GV)" "Ann, Bo (Acme)"
                     "Sam (WA) <!4>" "Plain")
                   (car seen)))
    (should (string-match-p (rx " 1h" (+ space) "2 unread") (cadr seen)))))

(provide 'ematrix-room-list-tests)

;;; ematrix-room-list-tests.el ends here
