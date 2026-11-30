;;; ematrix-poll-tests.el --- Tests for polls  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'ert)

(require 'ematrix)
(require 'ematrix-poll)

(defconst ematrix-poll-tests--stable
  '((m.text . [((mimetype . "text/plain") (body . "Lunch?\n1. Soup\n2. Salad"))])
    (m.poll (kind . "m.disclosed") (max_selections . 1)
            (question (m.text . [((mimetype . "text/plain") (body . "Lunch?"))]))
            (answers . [((m.id . "a") (m.text . [((body . "Soup"))]))
                        ((m.id . "b") (m.text . [((body . "Salad"))]))]))))

(ert-deftest ematrix-poll-parse-dialects ()
  (should (equal '(:question "Lunch?" :answers (("a" . "Soup") ("b" . "Salad"))
                             :max-selections 1 :disclosed t)
                 (ematrix-poll-parse ematrix-poll-tests--stable)))
  ;; Element's.
  (should (equal '(:question "Q" :answers (("1" . "A")) :max-selections 2 :disclosed nil)
                 (ematrix-poll-parse '((m.poll.start (kind . "m.poll.undisclosed") (max_selections . 2)
                                                     (question (m.text . "Q"))
                                                     (answers . [((id . "1") (m.text . "A"))]))))))
  ;; The unstable one.
  (should (equal '(:question "Q" :answers (("1" . "A")) :max-selections 1 :disclosed t)
                 (ematrix-poll-parse '((org.matrix.msc3381.poll.start
                                        (kind . "org.matrix.msc3381.poll.disclosed")
                                        (question (org.matrix.msc1767.text . "Q"))
                                        (answers . [((id . "1") (org.matrix.msc1767.text . "A"))]))))))
  (should-not (ematrix-poll-parse '((body . "not a poll")))))

(defun ematrix-poll-tests--event (type sender ts content &optional id)
  "Return an event of TYPE from SENDER at TS with CONTENT."
  (make-ematrix-event :id (or id (format "$%s-%s" sender ts)) :type type
                      :sender (make-ematrix-user :id sender) :origin-server-ts ts :content content))

(defun ematrix-poll-tests--vote (sender ts answers &optional type)
  "Return a vote of SENDER at TS for ANSWERS on poll $poll."
  (ematrix-poll-tests--event (or type "m.poll.response") sender ts
                             `((m.relates_to (rel_type . "m.reference") (event_id . "$poll"))
                               (m.selections . ,(vconcat answers)))))

(ert-deftest ematrix-poll-tally-follows-the-spec ()
  (let ((room (make-ematrix-room :id "!r"))
        (poll (ematrix-poll-tests--event "m.poll.start" "@creator" 1 ematrix-poll-tests--stable "$poll")))
    (dolist (event (list (ematrix-poll-tests--vote "@a" 3 '("b"))
                         ;; An older response of @a's arriving later: the latest counts.
                         (ematrix-poll-tests--vote "@a" 2 '("a"))
                         ;; More answers than allowed: the first counts.
                         (ematrix-poll-tests--vote "@b" 4 '("a" "b"))
                         ;; No valid answer: no vote.
                         (ematrix-poll-tests--vote "@c" 5 '("zzz"))
                         ;; Element's unstable response.
                         (ematrix-poll-tests--event "org.matrix.msc3381.poll.response" "@d" 6
                                                    '((m.relates_to (rel_type . "m.reference")
                                                                    (event_id . "$poll"))
                                                      (org.matrix.msc3381.poll.response
                                                       (answers . ["b"]))))))
      (ematrix-poll-record event room))
    (should (equal '(("@d" "b") ("@b" "a") ("@a" "b"))
                   (ematrix-poll-tally poll room)))
    ;; An end by someone who may not end it is ignored.
    (ematrix-poll-record (ematrix-poll-tests--event "m.poll.end" "@nobody" 5
                                                    '((m.relates_to (event_id . "$poll"))))
                         room)
    (should-not (ematrix-poll--ended poll room))
    (should (= 3 (length (ematrix-poll-tally poll room))))))

(ert-deftest ematrix-poll-votes-after-the-end-do-not-count ()
  (let ((room (make-ematrix-room :id "!r"))
        (poll (ematrix-poll-tests--event "m.poll.start" "@creator" 1 ematrix-poll-tests--stable "$poll")))
    (ematrix-poll-record (ematrix-poll-tests--vote "@a" 2 '("a")) room)
    (ematrix-poll-record (ematrix-poll-tests--event "m.poll.end" "@creator" 3
                                                    '((m.relates_to (event_id . "$poll"))))
                         room)
    (ematrix-poll-record (ematrix-poll-tests--vote "@b" 4 '("b")) room)
    ;; A later vote of @a's, after the end: the one before counts.
    (ematrix-poll-record (ematrix-poll-tests--vote "@a" 5 '("b")) room)
    (should (= 3 (ematrix-poll--ended poll room)))
    (should (equal '(("@a" "a")) (ematrix-poll-tally poll room)))))

(ert-deftest ematrix-poll-create-sends-every-dialect ()
  (let ((room (make-ematrix-room :id "!r:example.org"))
        (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org") :transaction-id 1))
        (sent nil)
        (raw nil))
    (cl-letf (((symbol-function 'ematrix-api)
               (lambda (_session endpoint &rest args)
                 (push (cons endpoint (json-parse-string (plist-get args :data) :object-type 'alist))
                       sent)
                 (push (plist-get args :data) raw))))
      (ematrix-poll-create room session "Lunch?" '("Soup" "Salad") 1 nil)
      (pcase-let ((`(,endpoint . ,content) (car sent)))
        (should (string-match-p "\\`rooms/%21r%3Aexample.org/send/m.poll.start/" endpoint))
        (should (equal (ematrix-poll-parse content)
                       '(:question "Lunch?" :answers (("o1" . "Soup") ("o2" . "Salad"))
                                   :max-selections 1 :disclosed t)))
        (should (equal "m.poll.disclosed" (map-nested-elt content '(m.poll.start kind))))
        (should (equal "Salad" (map-elt (aref (map-nested-elt content '(org.matrix.msc3381.poll.start answers)) 1)
                                        'org.matrix.msc1767.text))))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (ematrix-poll-end (make-ematrix-event :id "$poll") room session))
      (should (string-match-p "/send/m.poll.end/" (caar sent)))
      ;; Empty objects, not nulls.
      (should (string-match-p "\"m.poll.end\":{}" (car raw))))))

(ert-deftest ematrix-poll-in-room-buffer ()
  (let* ((ematrix-room-avatars nil)
         (inhibit-message t)
         (session (make-ematrix-session :user (make-ematrix-user :id "@me:example.org")
                                        :events (make-hash-table :test #'equal)))
         (room (make-ematrix-room :id "!r:example.org" :display-name "Room"))
         (buffer (ematrix-room--buffer session room "*ematrix poll test*"))
         (votes nil))
    (unwind-protect
        (with-current-buffer buffer
          (ematrix-room--process-events
           (list (ematrix-poll-tests--event "m.poll.start" "@me:example.org" 1
                                            ematrix-poll-tests--stable "$poll")))
          (should (string-match-p "asks: Lunch\\?  (0 votes)\n +☐ Soup  0\n +☐ Salad  0\n +\\[End poll\\]"
                                  (buffer-string)))
          (ematrix-room--process-events (list (ematrix-poll-tests--vote "@me:example.org" 2 '("b"))))
          (should (string-match-p "(1 vote)\n +☐ Soup  0\n +☑ Salad  1" (buffer-string)))
          ;; Clicking an answer votes for it.
          (cl-letf (((symbol-function 'ematrix-poll-vote)
                     (lambda (_event _room _session answers) (push answers votes))))
            (goto-char (point-min))
            (search-forward "☐ Soup")
            (push-button (1- (point))))
          (should (equal votes '(("a")))))
      (kill-buffer buffer))))

(provide 'ematrix-poll-tests)

;;; ematrix-poll-tests.el ends here
