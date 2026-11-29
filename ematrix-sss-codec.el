;;; ematrix-sss-codec.el --- Sliding sync wire formats  -*- lexical-binding: t; -*-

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

;; The only part of ematrix that knows how sliding sync (MSC4186) looks on
;; the wire.  `ematrix-sss' works with what these functions return.
;;
;; One codec is implemented, `unstable': POST
;; /_matrix/client/unstable/org.matrix.simplified_msc3575/sync, as Tuwunel
;; (and Synapse) serve it, with `pos' and `timeout' in the query string,
;; `ranges' in lists and `required_state' as [TYPE, STATE-KEY] pairs.
;; MSC4186's stable form, /v4/sync, differs in those (and has no
;; notification counts); it would be another codec.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)

;;;; Requests

(cl-defgeneric ematrix-sss-codec-endpoint (codec)
  "Return the (VERSION . ENDPOINT) of CODEC's sync endpoint, for `ematrix-api'.")

(cl-defmethod ematrix-sss-codec-endpoint ((_codec (eql unstable)))
  (cons "unstable" "org.matrix.simplified_msc3575/sync"))

(cl-defgeneric ematrix-sss-codec-encode-request (codec request)
  "Return (PARAMS . BODY) of a sync request in CODEC's format.
REQUEST is a plist: :pos, :timeout (milliseconds), :conn-id,
:lists (alist of NAME to a plist of :range (START . END),
:timeline-limit, :required-state, a list of (TYPE . STATE-KEY)),
:subscriptions (alist of room ID to a plist of :timeline-limit and
:required-state), and :extensions (an alist encoded as is).
PARAMS is for `ematrix-api''s PARAMS, BODY a JSON string.")

(cl-defmethod ematrix-sss-codec-encode-request ((_codec (eql unstable)) request)
  (cl-labels ((required-state (pairs)
                (vconcat (mapcar (pcase-lambda (`(,type . ,state-key))
                                   (vector type state-key))
                                 pairs)))
              (object (alist)
                ;; An empty alist would be encoded as null.
                (or alist (make-hash-table))))
    (pcase-let* (((map :pos :timeout :conn-id :lists :subscriptions :extensions) request)
                 (params (remq nil (list (when pos (list "pos" pos))
                                         (when (and pos timeout)
                                           (list "timeout" (number-to-string timeout))))))
                 (body
                  `((conn_id . ,conn-id)
                    (lists
                     . ,(object
                         (cl-loop for (name . list) in lists
                                  collect (pcase-let (((map :range :timeline-limit (:required-state state))
                                                       list))
                                            (cons name
                                                  `((ranges . [[,(car range) ,(cdr range)]])
                                                    (timeline_limit . ,timeline-limit)
                                                    (required_state . ,(required-state state))))))))
                    (room_subscriptions
                     . ,(object
                         (cl-loop for (room-id . subscription) in subscriptions
                                  collect (pcase-let (((map :timeline-limit (:required-state state))
                                                       subscription))
                                            (cons room-id
                                                  `((timeline_limit . ,timeline-limit)
                                                    (required_state . ,(required-state state))))))))
                    (extensions . ,(object extensions)))))
      (cons params (json-encode body)))))

;;;; Responses

(cl-defgeneric ematrix-sss-codec-decode-response (codec response)
  "Return RESPONSE, parsed JSON in CODEC's format, as a plist.
:pos, :list-counts (alist of list name symbols to counts),
:rooms (a list of room plists, see `ematrix-sss-codec-decode-room'),
:account-data (list of global account data events),
:room-account-data, :receipts and :typing (alists of room ID
strings to vectors of events).")

(cl-defmethod ematrix-sss-codec-decode-response ((codec (eql unstable)) response)
  (pcase-let* (((map pos lists rooms extensions) response)
               ((map account_data receipts typing) extensions))
    (list :pos pos
          :list-counts (cl-loop for (name . list) in lists
                                collect (cons name (alist-get 'count list)))
          :rooms (cl-loop for (id . room) in rooms
                          collect (ematrix-sss-codec-decode-room codec (symbol-name id) room))
          :account-data (alist-get 'global account_data)
          :room-account-data (cl-loop for (id . events) in (alist-get 'rooms account_data)
                                      collect (cons (symbol-name id) events))
          :receipts (cl-loop for (id . event) in (alist-get 'rooms receipts)
                             collect (cons (symbol-name id) (vector event)))
          :typing (cl-loop for (id . event) in (alist-get 'rooms typing)
                           collect (cons (symbol-name id) (vector event))))))

(cl-defgeneric ematrix-sss-codec-decode-room (codec id room)
  "Return ROOM with ID, a room of a response in CODEC's format, as a plist.
:id, :membership (`join', `invite', `leave', `knock' or nil),
:initial, :name, :avatar, :heroes (list of (USER-ID DISPLAYNAME
AVATAR-URL)), :joined-count, :invited-count, :required-state,
:timeline, :stripped-state (vectors of events), :prev-batch,
:limited, :num-live, :bump-stamp, :counts (an alist of
`notification_count' and `highlight_count', or nil when not
given), and :synthetic (made up by the E2EE proxy).  Fields the
response omits are nil, meaning unchanged.")

(cl-defmethod ematrix-sss-codec-decode-room ((_codec (eql unstable)) id room)
  (pcase-let* (((map membership initial name avatar heroes joined_count invited_count
                     required_state timeline invite_state stripped_state prev_batch
                     limited num_live bump_stamp unread_notifications
                     notification_count highlight_count)
                room)
               (stripped (or stripped_state invite_state)))
    (list :id id
          :membership (cond (membership (intern membership))
                            (stripped 'invite)
                            ((or timeline required_state) 'join))
          :initial (eq t initial)
          :name name :avatar avatar
          :heroes (cl-loop for hero across (or heroes [])
                           collect (list (alist-get 'user_id hero)
                                         (alist-get 'displayname hero)
                                         (alist-get 'avatar_url hero)))
          :joined-count joined_count :invited-count invited_count
          :required-state required_state :timeline timeline :stripped-state stripped
          :prev-batch prev_batch :limited (eq t limited) :num-live num_live
          :bump-stamp bump_stamp
          ;; Counts nested (as in /v3/sync) or flat (as in later Ruma).
          :counts (or unread_notifications
                      (when (or notification_count highlight_count)
                        `((notification_count . ,(or notification_count 0))
                          (highlight_count . ,(or highlight_count 0)))))
          :synthetic (eq t (alist-get 'io.github.bhwdev.ematrix.e2ee.synthetic room)))))

(provide 'ematrix-sss-codec)

;;; ematrix-sss-codec.el ends here
