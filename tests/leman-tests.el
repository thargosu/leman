;;; leman-tests.el --- Tests for leman                  -*- lexical-binding: t; -*-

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

(require 'ert)
(require 'map)

(require 'leman-lib)
(require 'leman-room)
(require 'leman-room-list)
(require 'leman-tabulated-room-list)

(declare-function leman-e2ee-tests--fake-agent "leman-e2ee-tests")

;;;; Helpers

(defun leman-tests--member-event (id state-key old new &optional kicked-p avatar-differs-p)
  "Return a membership event for testing.
OLD and NEW are the previous and new membership strings.  KICKED-P
means the sender differs from the state-key (i.e. another user
did the action).  AVATAR-DIFFERS-P makes the event's new avatar
URL differ from the previous one."
  (make-leman-event
   :id (format "%s-%s" id state-key)
   :state-key state-key
   :sender (make-leman-user :id (if kicked-p "@admin:example.com" state-key))
   :origin-server-ts id
   :type "m.room.member"
   :content `((membership . ,new)
              (avatar_url . ,(if avatar-differs-p "avatar-new" "avatar-same"))
              (displayname . nil))
   :unsigned `((prev_content . ((membership . ,old)
                                (avatar_url . "avatar-same")
                                (displayname . nil))))))

;;;; Tests

(ert-deftest leman-api--query-string-from-json-params ()
  ;; Params decoded from JSON objects are dotted pairs, which
  ;; `url-build-query-string' (Emacs >=29) rejects; `leman-api' must
  ;; rewrite them as one-element lists (and keep proper lists as-is).
  (let* ((urls nil)
         (session (make-leman-session
                   :server (make-leman-server :uri-prefix "https://example.org"))))
    (cl-letf (((symbol-function #'plz)
               (lambda (_method url &rest _args) (push url urls) nil)))
      (leman-api session "room_keys/keys"
        :version "v3"
        :params '((version . "12132284")))
      (leman-api session "messages"
        :version "v3"
        :params '(("dir" "f") ("limit" "200"))))
    (should (equal (nreverse urls)
                   (list "https://example.org/_matrix/client/v3/room_keys/keys?version=12132284"
                         "https://example.org/_matrix/client/v3/messages?dir=f&limit=200")))))

(ert-deftest leman-room-retro-to-token-stops-after-disconnect ()
  ;; A limited timeline can have a /messages response in flight at
  ;; disconnect.  Its callback must neither add events nor request a
  ;; further page.
  (let* ((session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (room (make-leman-room :id "!room:x.org"))
         (callback nil) (processed 0))
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session _endpoint &rest args)
                 (setf callback (plist-get args :then))))
              ((symbol-function #'leman-room-retro-callback)
               (lambda (&rest _) (cl-incf processed)))
              ((symbol-function #'message) #'ignore)
              (leman-sessions (list (cons 'session session))))
      (leman-room-retro-to-token room session "from" "to")
      (setf leman-sessions nil)
      (funcall callback '((end . "earlier") (chunk . []))))
    (should (= processed 0))))

(ert-deftest leman--format-body-mentions ()
  (let ((room (make-leman-room
               :members (map-into
                         `(("@foo:matrix.org" . ,(make-leman-user :id "@foo:matrix.org"
                                                                  :displayname "foo"))
                           ("@bar:matrix.org" . ,(make-leman-user :id "@bar:matrix.org"
                                                                  :displayname "bar")))
                         '(hash-table :test equal)))))
    (should (equal (leman--format-body-mentions "@foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (leman--format-body-mentions "@foo:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (leman--format-body-mentions "foo: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: hi"))
    (should (equal (leman--format-body-mentions "@foo and @bar:matrix.org: hi" room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a> and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a>: hi"))
    (should (equal (leman--format-body-mentions "foo: how about you and @bar ..." room)
                   "<a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>: how about you and <a href=\"https://matrix.to/#/@bar:matrix.org\">bar</a> ..."))
    (should (equal (leman--format-body-mentions "Hello, @foo:matrix.org." room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>."))
    (should (equal (leman--format-body-mentions "Hello, @foo:matrix.org, how are you?" room)
                   "Hello, <a href=\"https://matrix.to/#/@foo:matrix.org\">foo</a>, how are you?"))))

(ert-deftest leman-room--pair-events ()
  "Test pairing of membership events by state-key."
  (let* ((join-alice (leman-tests--member-event 1 "@alice:example.com" nil "join"))
         (join-bob (leman-tests--member-event 2 "@bob:example.com" nil "join"))
         (leave-alice (leman-tests--member-event 3 "@alice:example.com" "join" "leave"))
         (leave-bob (leman-tests--member-event 4 "@bob:example.com" "join" "leave"))
         (leave-erin (leman-tests--member-event 5 "@erin:example.com" "join" "leave")))
    ;; Paired events are returned in the events' order.
    (should (equal (leman-room--pair-events (list join-alice join-bob)
                                            (list leave-alice leave-bob))
                   (list (list leave-alice leave-bob) nil nil)))
    ;; Unpaired events remain in their respective lists.
    (should (equal (leman-room--pair-events (list join-alice)
                                            (list leave-bob leave-erin))
                   (list nil (list join-alice) (list leave-bob leave-erin))))
    ;; An OTHERS event's state-key is consumed once, so later EVENTS
    ;; events having that state-key are dropped.
    (let ((join-alice-again (leman-tests--member-event 6 "@alice:example.com" "invite" "join")))
      (should (equal (leman-room--pair-events (list join-alice join-alice-again)
                                              (list leave-alice))
                     (list (list leave-alice) nil nil))))))

(ert-deftest leman-room--format-membership-events ()
  "Test membership events summary formatting."
  ;; Bind a fresh user table so the test does not depend on (or
  ;; leak into) leman's global `leman-users'.
  (let* ((leman-users (make-hash-table :test #'equal))
         (room (make-leman-room :id "!room:example.com"))
         (leman-room room)
        (format-summary (lambda (&rest events)
                          (substring-no-properties
                           (leman-room--format-membership-events
                            (make-leman-room-membership-events :events events)
                            room)))))
    ;; A single event is formatted by `leman-room--format-member-event'.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" nil "join"))
                   "@alice:example.com joined"))
    ;; Users are listed in events order within a category.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" nil "join")
                            (leman-tests--member-event 2 "@bob:example.com" nil "join")
                            (leman-tests--member-event 3 "@carol:example.com" nil "join"))
                   "Membership: 3 joined (@alice:example.com, @bob:example.com, @carol:example.com)."))
    ;; Summaries longer than `leman-room-membership-summary-max-names'
    ;; are truncated, with the full list in the help-echo.
    (let* ((summary (funcall format-summary
                             (leman-tests--member-event 1 "@alice:example.com" nil "join")
                             (leman-tests--member-event 2 "@bob:example.com" nil "join")
                             (leman-tests--member-event 3 "@carol:example.com" nil "join")
                             (leman-tests--member-event 4 "@dave:example.com" nil "join")
                             (leman-tests--member-event 5 "@eve:example.com" nil "join")))
           ;; The help-echo is a text property; keep it with a raw copy.
           (raw (leman-room--format-membership-events
                 (make-leman-room-membership-events
                  :events (list (leman-tests--member-event 1 "@alice:example.com" nil "join")
                                (leman-tests--member-event 2 "@bob:example.com" nil "join")
                                (leman-tests--member-event 3 "@carol:example.com" nil "join")
                                (leman-tests--member-event 4 "@dave:example.com" nil "join")
                                (leman-tests--member-event 5 "@eve:example.com" nil "join")))
                 room)))
      (should (string-match-p
               "Membership: 5 joined (@alice:example.com, @bob:example.com, @carol:example.com, and 2 more)\\."
               summary))
      (should (string-match-p "@eve:example.com"
                              (get-text-property (string-match-p "and 2 more" raw)
                                                 'help-echo raw))))
    ;; Categories are listed in a fixed order.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@carol:example.com" nil "join")
                            (leman-tests--member-event 2 "@bob:example.com" "join" "leave")
                            (leman-tests--member-event 3 "@alice:example.com" nil "join")
                            (leman-tests--member-event 4 "@dave:example.com" "join" "leave"))
                   "Membership: 2 joined (@carol:example.com, @alice:example.com); 2 left (@bob:example.com, @dave:example.com)."))
    ;; A join followed by a leave is counted as "joined and left".
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" nil "join")
                            (leman-tests--member-event 2 "@alice:example.com" "join" "leave"))
                   "Membership: 1 joined and left (@alice:example.com)."))
    ;; Events that are both joined and rejoined are counted as rejoined.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" nil "join")
                            (leman-tests--member-event 2 "@alice:example.com" "leave" "join"))
                   "Membership: 1 rejoined (@alice:example.com)."))
    ;; A kick followed by a rejoin is not also counted as leaving.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "join" "leave" 'kicked-p)
                            (leman-tests--member-event 2 "@alice:example.com" "leave" "join"))
                   "Membership: 1 was kicked and rejoined (@alice:example.com)."))
    ;; A single kick event is formatted by `leman-room--format-member-event'.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "join" "leave" 'kicked-p))
                   "@admin:example.com kicked @alice:example.com"))
    ;; A rejoin followed by a leave.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "leave" "join")
                            (leman-tests--member-event 2 "@alice:example.com" "join" "leave"))
                   "Membership: 1 rejoined and left (@alice:example.com)."))
    ;; Invitations.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "leave" "invite")
                            (leman-tests--member-event 2 "@bob:example.com" "leave" "invite"))
                   "Membership: 2 invited (@alice:example.com, @bob:example.com)."))
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "invite" "leave")
                            (leman-tests--member-event 2 "@bob:example.com" "invite" "leave"))
                   "Membership: 2 rejected invitation (@alice:example.com, @bob:example.com)."))
    ;; Bans and unbans.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "leave" "ban")
                            (leman-tests--member-event 2 "@bob:example.com" "invite" "ban"))
                   "Membership: 2 banned (@alice:example.com, @bob:example.com)."))
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "ban" "leave")
                            (leman-tests--member-event 2 "@bob:example.com" "ban" "leave"))
                   "Membership: 2 unbanned (@alice:example.com, @bob:example.com)."))
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "join" "ban" 'kicked-p)
                            (leman-tests--member-event 2 "@bob:example.com" "join" "ban" 'kicked-p))
                   "Membership: 2 kicked and banned (@alice:example.com, @bob:example.com)."))
    ;; Ban transitions which the summary does not classify are omitted.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" nil "ban")
                            (leman-tests--member-event 2 "@bob:example.com" "join" "leave"))
                   "Membership: 1 left (@bob:example.com)."))
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "ban" "ban")
                            (leman-tests--member-event 2 "@bob:example.com" "join" "leave"))
                   "Membership: 1 left (@bob:example.com)."))
    ;; Name and avatar changes.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "join" "join")
                            (leman-tests--member-event 2 "@bob:example.com" "join" "join"))
                   "Membership: 2 changed name (@alice:example.com, @bob:example.com)."))
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "join" "join" nil 'avatar-differs-p)
                            (leman-tests--member-event 2 "@bob:example.com" "join" "join" nil 'avatar-differs-p))
                   "Membership: 2 changed avatar (@alice:example.com, @bob:example.com)."))
    ;; Unclassifiable events are omitted.
    (should (equal (funcall format-summary
                            (leman-tests--member-event 1 "@alice:example.com" "leave" "knock")
                            (leman-tests--member-event 2 "@bob:example.com" nil "join"))
                   "Membership: 1 joined (@bob:example.com)."))
    ;; The summary type is propertized with the bold face.
    (let* ((raw (leman-room--format-membership-events
                 (make-leman-room-membership-events
                  :events (list (leman-tests--member-event 1 "@alice:example.com" nil "join")
                                (leman-tests--member-event 2 "@bob:example.com" nil "join")))
                 room))
           (pos (string-search "joined" raw)))
      (should (eq 'bold (get-text-property pos 'face raw))))))

(ert-deftest leman-room--format-single-unrecognized-membership ()
  ;; A single membership event with an unrecognized membership (e.g.
  ;; "knock", rooms v8+) must render instead of crashing: the
  ;; per-event formatter used `pcase-exhaustive', which signaled.
  (let ((leman-users (make-hash-table :test #'equal))
        (room (make-leman-room :id "!room:example.com"))
        (leman-room (make-leman-room :id "!room:example.com")))
    ;; "knock" (rooms v8+).
    (should (equal (substring-no-properties
                    (leman-room--format-member-event
                     (leman-tests--member-event 1 "@alice:example.com" nil "knock") room))
                   "@alice:example.com sent unrecognized membership event for @alice:example.com"))
    ;; A garbage (nil) membership too.
    (should (equal (substring-no-properties
                    (leman-room--format-member-event
                     (leman-tests--member-event 1 "@alice:example.com" nil nil) room))
                   "@alice:example.com sent unrecognized membership event for @alice:example.com"))))

(ert-deftest leman-room--initial-footer ()
  "Test initial room buffer footer."
  (let ((plain (make-leman-room :id "!room:example.com"))
        (invited (make-leman-room :id "!room:example.com" :status 'invite))
        (space (make-leman-room :id "!room:example.com" :type "m.space"))
        (invited-space (make-leman-room :id "!room:example.com" :status 'invite :type "m.space")))
    ;; A plain room has an empty footer.
    (should (string-empty-p (leman-room--initial-footer plain)))
    ;; An invited room's footer offers to join.
    (let ((footer (leman-room--initial-footer invited))
          (pos (string-search "[Join this room]" (leman-room--initial-footer invited))))
      (should (string-search "invited to this room" (substring-no-properties footer)))
      (should pos)
      (should (get-text-property pos 'button footer))
      (should (functionp (get-text-property pos 'action footer))))
    ;; A space's footer offers to view its rooms.
    (let ((footer (leman-room--initial-footer space))
          (pos (string-search "[View rooms in this space]" (leman-room--initial-footer space))))
      (should (string-search "grouping of other rooms" (substring-no-properties footer)))
      (should pos)
      (should (get-text-property pos 'button footer))
      (should (functionp (get-text-property pos 'action footer))))
    ;; For an invited space, the invitation takes precedence.
    (should (string-search "invited to this room"
                           (substring-no-properties (leman-room--initial-footer invited-space))))))

(ert-deftest leman-room--invite-details ()
  "Test the invitation details shown in an invited room's footer."
  (let* ((bob (make-leman-user :id "@bob:example.com"))
         (room (make-leman-room
                :id "!room:example.com" :status 'invite
                :invite-state
                (list (make-leman-event :type "m.room.member" :sender bob
                                        :state-key "@me:example.com"
                                        :content '((membership . "invite") (is_direct . t)))
                      (make-leman-event :type "m.room.member" :sender bob
                                        :state-key "@bob:example.com"
                                        :content '((membership . "join") (displayname . "Bob")))
                      (make-leman-event :type "m.room.name" :sender bob :state-key ""
                                        :content '((name . "Ops")))
                      (make-leman-event :type "m.room.topic" :sender bob :state-key ""
                                        :content '((topic . "On-call")))))))
    (let ((details (substring-no-properties (leman-room--invite-details room))))
      (should (string-search "Invited by Bob (@bob:example.com)" details))
      (should (string-search "Room: Ops" details))
      (should (string-search "Topic: On-call" details))
      (should (string-search "direct chat" details))
      (should (string-search "Members: 1" details))
      (should (string-search "Invited by Bob"
                             (substring-no-properties (leman-room--initial-footer room)))))
    ;; Without invite state, there is nothing to tell.
    (should (string-empty-p (leman-room--invite-details
                             (make-leman-room :id "!room:example.com" :status 'invite))))))

(ert-deftest leman-room--invite-servers ()
  "Test the servers an invited room is joined through."
  (let* ((bob (make-leman-user :id "@bob:remote.example"))
         (carol (make-leman-user :id "@carol:other.example"))
         (room (make-leman-room
                :id "!room" :status 'invite
                :invite-state
                (list (make-leman-event :type "m.room.name" :sender carol :state-key ""
                                        :content '((name . "Ops")))
                      (make-leman-event :type "m.room.member" :sender bob
                                        :state-key "@me:example.com"
                                        :content '((membership . "invite")))
                      (make-leman-event :type "m.room.member" :sender bob
                                        :state-key "@bob:remote.example"
                                        :content '((membership . "join")))))))
    ;; The inviter's server comes first, without duplicates.
    (should (equal (leman-room--invite-servers room)
                   '("remote.example" "other.example")))
    (should-not (leman-room--invite-servers (make-leman-room :id "!room" :status 'invite)))))

(ert-deftest leman-clean-up--reason ()
  "Test which rooms are offered for clean-up."
  (let* ((me (make-leman-user :id "@me:example.com"))
         (bob (make-leman-user :id "@bob:example.com"))
         (session (make-leman-session :user me))
         (members (make-hash-table :test #'equal)))
    (should (equal (leman-clean-up--reason
                    (make-leman-room
                     :id "!a" :status 'invite
                     :invite-state (list (make-leman-event
                                          :type "m.room.member" :sender bob
                                          :state-key "@me:example.com"
                                          :content '((membership . "invite")))))
                    session)
                   "Invitation from @bob:example.com"))
    (should (equal (leman-clean-up--reason (make-leman-room :id "!b" :status 'leave) session)
                   "Left, not forgotten"))
    ;; A joined room with only us in it.
    (should (leman-clean-up--reason
             (make-leman-room :id "!c" :status 'join
                              :summary '((m.joined_member_count . 1)))
             session))
    ;; A joined room with others is kept, as is one whose count is unknown.
    (should-not (leman-clean-up--reason
                 (make-leman-room :id "!d" :status 'join
                                  :summary '((m.joined_member_count . 2)))
                 session))
    (should-not (leman-clean-up--reason (make-leman-room :id "!e" :status 'join) session))
    ;; A stale count of 1 where the known member is someone else.
    (puthash "@bob:example.com" bob members)
    (should-not (leman-clean-up--reason
                 (make-leman-room :id "!f" :status 'join :members members
                                  :summary '((m.joined_member_count . 1)))
                 session))))

(ert-deftest leman--format-room-candidate ()
  "Test that room completion candidates are prefixed with their spaces."
  (let* ((space (make-leman-room :id "!space:example.com" :type "m.space"
                                 :display-name "Infra"))
         (room (make-leman-room :id "!room:example.com" :display-name "general"
                                :local (list (cons 'parents (list "!space:example.com")))))
         (orphan (make-leman-room :id "!orphan:example.com" :display-name "general"))
         (session (make-leman-session :rooms (list space room orphan))))
    (should (equal (substring-no-properties (leman--format-room-candidate room session))
                   "Infra / general (<!room:example.com>)"))
    (should (equal (substring-no-properties (leman--format-room-candidate orphan session))
                   "general (<!orphan:example.com>)"))
    ;; Marginalia annotations still find the room from the candidate.
    (let ((leman-sessions (list (cons "@me:example.com" session))))
      (should (eq room (leman--room-from-candidate
                        (leman--format-room-candidate room session)))))))

(defun leman-tests--taxy-items (taxy)
  "Return all of TAXY's items, including those in its sub-taxys."
  (append (taxy-items taxy)
          (cl-loop for sub-taxy in (taxy-taxys taxy)
                   append (leman-tests--taxy-items sub-taxy))))

(defun leman-tests--taxy-named (name taxy)
  "Return TAXY's descendant (or itself) named NAME, or nil."
  (if (equal name (substring-no-properties (taxy-name taxy)))
      taxy
    (cl-loop for sub-taxy in (taxy-taxys taxy)
             when (leman-tests--taxy-named name sub-taxy)
             return it)))

(ert-deftest leman-push-joined-room-events-account-data-keys-match-readers ()
  ;; Room account data is stored by the sync push and read back by
  ;; the room buffer's read-marker restoration and the room
  ;; display-name code with STRING keys (e.g. "m.fully_read"): the
  ;; stored keys must be strings, or read markers can never be
  ;; restored.
  (let* ((session (make-leman-session))
         (fully-read (list (cons 'type "m.fully_read")
                           (cons 'content (list (cons 'event_id "$read-up-to")))))
         (name-override (list (cons 'type "org.matrix.msc3015.m.room.name.override")
                              (cons 'content (list (cons 'name "Override")))))
         (room (progn
                 (setf (leman-session-events session) (make-hash-table :test #'equal))
                 (leman--push-joined-room-events
                  session
                  (cons (intern "!room:x.org")
                        (list (cons 'account_data
                                    (list (cons 'events
                                                (vector fully-read name-override)))))))
                 (car (leman-session-rooms session))))
         ;; The exact lookups the room buffer and display-name code
         ;; use.
         (fully-read-lookup (alist-get "m.fully_read"
                                       (leman-room-account-data room)
                                       nil nil #'equal))
         (override-lookup (alist-get "org.matrix.msc3015.m.room.name.override"
                                     (leman-room-account-data room)
                                     nil nil #'equal)))
    (should (equal (map-nested-elt fully-read-lookup '(content event_id))
                   "$read-up-to"))
    (should (equal (map-nested-elt override-lookup '(content name))
                   "Override"))))

(ert-deftest leman-room-list--build-taxy ()
  "Test building the room list taxy."
  (let* ((room-old (make-leman-room :id "!old:example.com" :latest-ts 100))
         (room-new (make-leman-room :id "!new:example.com" :latest-ts 200))
         (room-invited (make-leman-room :id "!invited:example.com"
                                        :latest-ts 300 :status 'invite))
         (room-left (make-leman-room :id "!left:example.com"
                                     :latest-ts 50 :status 'leave))
         (room-buffered (make-leman-room :id "!buffered:example.com" :latest-ts 400
                                         :local (list (cons 'buffer
                                                            (get-buffer-create
                                                             " *leman-test-room*")))))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")))
         (taxy (leman-room-list--build-taxy
                (list (vector room-old session) (vector room-new session)
                      (vector room-invited session) (vector room-left session)
                      (vector room-buffered session))
                leman-room-list-default-keys
                #'identity))
         (items (mapcar (lambda (item) (elt item 0))
                        (leman-tests--taxy-items taxy))))
    (should (equal "Leman Rooms" (taxy-name taxy)))
    (dolist (room (list room-old room-new room-invited room-left room-buffered))
      (should (member room items)))
    ;; Rooms are sorted latest-first.
    (should (< (cl-position room-new items :test #'equal)
               (cl-position room-old items :test #'equal)))
    ;; Grouping: invitations, left rooms, and rooms with open
    ;; buffers land in their own groups (and only there).
    (dolist (group (list (list "Invited" room-invited room-old)
                         (list "[Left]" room-left room-old)
                         (list "Buffers" room-buffered room-old)))
      (pcase-let* ((`(,name ,in ,out) group)
                   (sub-taxy (leman-tests--taxy-named name taxy))
                   (sub-items (when sub-taxy
                                (mapcar (lambda (item) (elt item 0))
                                        (leman-tests--taxy-items sub-taxy)))))
        (should sub-taxy)
        (should (member in sub-items))
        (should-not (member out sub-items))))))

(ert-deftest leman-tabulated-room-list--entry ()
  "Test building a tabulated room list entry."
  (let* ((session (make-leman-session :user (make-leman-user :id "@me:example.com")))
         (room (make-leman-room :id "!room:example.com"))
         (entry (leman-tabulated-room-list--entry session room))
         (name (elt (elt entry 1) 5)))
    ;; The entry identifies the room and has one column per format.
    (should (eq room (car entry)))
    (should (= (length (elt entry 1)) 10))
    ;; A plain room's name has only the base face.
    (should (equal '(:inherit (leman-tabulated-room-list-name))
                   (get-text-property 0 'face (car name))))))

(ert-deftest leman-tabulated-room-list--entry-membership-faces ()
  "Test that invited and left rooms are face-modified.
This checks the 'leave branch, which formerly passed its
arguments to `cons' in reverse, and the `leman-room-status'
slot, which was read from the wrong slot, so these branches
never applied."
  (let* ((session (make-leman-session :user (make-leman-user :id "@me:example.com")))
         (invited-room (make-leman-room :id "!invited:example.com" :status 'invite))
         (left-room (make-leman-room :id "!left:example.com" :status 'leave))
         (invited-entry (leman-tabulated-room-list--entry session invited-room))
         (left-entry (leman-tabulated-room-list--entry session left-room))
         (invited-name (car (elt (elt invited-entry 1) 5)))
         (left-name (car (elt (elt left-entry 1) 5))))
    ;; Topics are prefixed, and the name's face inherits the membership face.
    (should (string-search "[invited]"
                           (substring-no-properties (elt (elt invited-entry 1) 6))))
    (should (member 'leman-tabulated-room-list-invited
                    (map-elt (get-text-property 0 'face invited-name) :inherit)))
    (should (string-search "[left]"
                           (substring-no-properties (elt (elt left-entry 1) 6))))
    (should (member 'leman-tabulated-room-list-left
                    (map-elt (get-text-property 0 'face left-name) :inherit)))))

(ert-deftest leman-room--render-html-spoilers ()
  "Test that Matrix spoilers are rendered and hidden.
Both the valueless attribute form (as sent by, e.g. Element's
/spoiler command) and the reasoned form are covered."
  (let ((string (let ((leman-room-use-variable-pitch nil))
                  (leman-room--render-html
                   "Before <span data-mx-spoiler>the secret</span> mid <span data-mx-spoiler=\"plot twist\">snape did it</span>"
                   nil))))
    ;; Labels and content are rendered in order.
    (should (string-match "\\[spoiler\\] the secret" string))
    (should (string-match "\\[spoiler: plot twist\\] snape did it" string))
    ;; Content is hidden and toggleable.
    (let ((cbeg (next-single-property-change 0 'leman-spoiler-content string)))
      (should cbeg)
      (should (eq (get-text-property cbeg 'invisible string) 'leman-spoiler))
      (should (get-text-property cbeg 'keymap string))
      (should (equal (substring-no-properties string cbeg
                                               (next-single-property-change cbeg 'leman-spoiler-content string))
                     "the secret"))
      ;; Labels are clickable too.
      (let ((label-beg (string-match "\\[spoiler\\]" string)))
        (should (get-text-property label-beg 'keymap string))
        (should (get-text-property label-beg 'face string))))))

(ert-deftest leman-room--render-html-table ()
  "Test that tables are rendered as org-style tables.
The borders are real characters, so they show with any theme."
  (let ((string (let ((leman-room-use-variable-pitch nil))
                  (leman-room--render-html
                   "<table><tr><th>a</th><th>b</th></tr><tr><td>c</td><td>d</td></tr></table>"
                   nil))))
    (should (string-match-p "| a | b |" string))
    (should (string-match-p "|---\\+---|" string))
    (should (string-match-p "| c | d |" string))))

(ert-deftest leman-room--render-html-table-thead-tbody ()
  "Test that thead/tbody tables render as a single flat table.
Shr's own rendering of such tables (as sent by, e.g. Element)
results in a nested table."
  (let ((string (let ((leman-room-use-variable-pitch nil))
                  (leman-room--render-html
                   "<table><thead><tr><th>a</th><th>b</th></tr></thead><tbody><tr><td>c</td><td>d</td></tr></tbody></table>"
                   nil))))
    (should (string-match-p "| a | b |" string))
    (should (string-match-p "| c | d |" string))
    ;; Only one separator line: there is no wrapping table.
    (should (= 1 (seq-count (lambda (line) (string-prefix-p "|---" line))
                            (split-string string "\n"))))))

(ert-deftest leman-room--render-html-table-monospace ()
  "Test that table content is rendered in monospace."
  (let ((string (let ((leman-room-use-variable-pitch t))
                  (leman-room--render-html
                   "<table><tr><th>a</th><th>b</th></tr><tr><td>c</td><td>d</td></tr></table>"
                   nil))))
    ;; Cell text keeps shr's face and gains `fixed-pitch'.
    (should (equal (get-text-property (string-match-p "c" string) 'face string)
                   '(shr-text fixed-pitch)))
    ;; Table borders have no face of their own.
    (should (eq (get-text-property (string-match-p "\\|" string) 'face string)
                'fixed-pitch))))

(ert-deftest leman-room--toggle-spoiler-at-point ()
  "Test that toggling reveals and hides spoiler content.
Toggling works both from within the content and from its label."
  (let ((string (let ((leman-room-use-variable-pitch nil))
                  (leman-room--render-html
                   "<span data-mx-spoiler>hidden words</span>" nil))))
    (with-temp-buffer
      (insert string)
      ;; From within the content.
      (goto-char (next-single-property-change (point-min) 'leman-spoiler-content))
      (should (get-text-property (point) 'invisible))
      (leman-room--toggle-spoiler-at-point)
      (should-not (get-text-property (point) 'invisible))
      (leman-room--toggle-spoiler-at-point)
      (should (eq (get-text-property (point) 'invisible) 'leman-spoiler))
      ;; From the label.
      (goto-char (point-min))
      (search-forward "[spoiler]")
      (leman-room--toggle-spoiler-at-point)
      (should-not (get-text-property (point) 'invisible)))))

(ert-deftest leman-room--spoiler-keymap-and-RET ()
  "Test that the spoiler keymap works with both mouse and keyboard.
RET must invoke the command without the \"e\" interactive spec's
\"must be bound to an event with parameters\" error, and mouse-1
must not be bound, because the `follow-link' property translates
quick mouse-1 clicks to mouse-2 clicks before key lookup."
  (should (eq (lookup-key leman-room-spoiler-keymap (kbd "RET"))
              #'leman-room-toggle-spoiler))
  (should (eq (lookup-key leman-room-spoiler-keymap [mouse-2])
              #'leman-room-toggle-spoiler))
  (should-not (lookup-key leman-room-spoiler-keymap [mouse-1]))
  (let ((string (let ((leman-room-use-variable-pitch nil))
                  (leman-room--render-html
                   "<span data-mx-spoiler>hidden words</span>" nil))))
    (with-temp-buffer
      (insert string)
      ;; Pressing RET on the label toggles the spoiler.
      (goto-char (point-min))
      (search-forward "[spoiler]")
      (backward-char 3)
      (let ((last-command-event ?\r))
        (call-interactively #'leman-room-toggle-spoiler))
      (let ((cbeg (next-single-property-change (point-min) 'leman-spoiler-content)))
        (should-not (get-text-property cbeg 'invisible))))))

(ert-deftest leman--unread-room-names-escape-percent ()
  "Test that unread room names are escaped for the mode line.
The indicator string is interpreted as a mode-line format string,
so an unescaped \"%\" in a room name would be treated as a
%-construct (invalid ones are displayed as \"*invalid*\")."
  (let* ((room (make-leman-room :id "!room:example.com"
                                :status 'join
                                :display-name "100% done"
                                :unread-notifications '((notification_count . 3)
                                                        (highlight_count . 0))))
         (session (make-leman-session :rooms (list room))))
    (let ((leman-sessions (list (cons "!session:example.com" session))))
      (should (equal (leman--unread-room-names 1)
                     '("100%% done 3"))))))

(defun leman-tests--reacted-event (reaction-key &optional sender-id)
  "Return an event with a reaction of REACTION-KEY by SENDER-ID.
The reaction is stored in the event's local reactions list, as
`leman-room--format-reactions' expects."
  (let ((event (make-leman-event :id "$event"))
        (sender (make-leman-user :id (or sender-id "@other:example.com"))))
    (setf (map-elt (leman-event-local event) 'reactions)
          (list (make-leman-event
                 :sender sender
                 :content `((m.relates_to . ((rel_type . "m.annotation")
                                             (event_id . "$event")
                                             (key . ,reaction-key)))))))
    event))

(defun leman-tests--thread-reply-event (id root-id &optional ts)
  "Return a thread reply event with ID relating to ROOT-ID."
  (make-leman-event :id id
                    :origin-server-ts (or ts 1000)
                    :sender (make-leman-user :id "@other:example.com")
                    :content `((msgtype . "m.text")
                               (body . ,(format "reply %s" id))
                               (m.relates_to . ((rel_type . "m.thread")
                                                (event_id . ,root-id))))))

(defun leman-tests--format-reactions ()
  "Return formatted reactions of a reacted event with test data."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (event (leman-tests--reacted-event "👍")))
    (leman-room--format-reactions event room)))

(ert-deftest leman-room--format-reactions-store-key-property ()
  "Test that reactions store their raw key in a text property.
The property is used to recover the key when the button is
pushed (necessary for custom-emoji reactions, whose keys do not
appear in the buffer text)."
  (let ((leman-session (make-leman-session
                        :user (make-leman-user :id "@me:example.com"))))
    (let ((string (leman-tests--format-reactions)))
      (should (equal (get-text-property (string-match "👍" string) 'leman-reaction-key string)
                     "👍")))))

(ert-deftest leman-room--format-reactions-show-count-not-names ()
  "Reactions show the number of senders, not their names.
Names are available in the reaction's tooltip instead."
  (let ((leman-session (make-leman-session
                        :user (make-leman-user :id "@me:example.com"))))
    (let ((string (leman-tests--format-reactions)))
      (should (string-match-p "👍 1" string))
      (should-not (string-match-p "Alice\\|Bob\\|@other" string))
      ;; The names are delivered through the reaction's tooltip.
      (should (functionp (get-text-property (string-match "👍" string)
                                            'help-echo string))))))

(ert-deftest leman-room--format-reactions-tooltip-shows-shortcode ()
  "Reaction tooltips show Unicode and custom-emoji shortcodes."
  (let ((leman-session (make-leman-session
                        :user (make-leman-user :id "@me:example.com")))
        (leman-room-images nil))
    (dolist (data `(("👍" . ":thumbs_up_sign:")
                    ("mxc://example.com/party" . ":party_parrot:")))
      (let* ((key (car data))
             (shortcode (cdr data))
             (room (make-leman-room
                    :id "!room:example.com"
                    :state (when (string-prefix-p "mxc://" key)
                             (list (make-leman-event
                                    :type "im.ponies.room_emotes"
                                    :content '((images . ((party_parrot . ((url . "mxc://example.com/party")))))))))))
             (string (leman-room--format-reactions (leman-tests--reacted-event key) room))
             (pos (or (string-match (regexp-quote key) string)
                      (next-single-property-change 0 'leman-reaction-key string)))
             (tooltip (get-text-property pos 'help-echo string)))
        (with-temp-buffer
          (setq-local leman-room room)
          (should (equal (funcall tooltip nil (current-buffer) pos)
                         (concat shortcode ": @other:example.com"))))))))

(ert-deftest leman-room--format-reactions-custom-emoji ()
  "Test that custom-emoji reaction keys (mxc URIs) are handled.
When the emoji's image is available (from the URL cache), it is
rendered in place of the key; otherwise, a shortcode-like
fallback (the emoji pack's shortcode, or a shortened media ID) is
shown as the key.  In either case, the raw key is stored in a
text property for toggling."
  (let ((leman-session (make-leman-session
                        :user (make-leman-user :id "@me:example.com")
                        :server (make-leman-server :uri-prefix "https://matrix.example.com"))))
    ;; Without the image, the key is shown as the mxc URI.  Bind
    ;; `leman-room-images' explicitly: when it defaults to t (on an
    ;; ImageMagick-capable build), the formatter would try to fetch
    ;; the mxc URI for real.
    (let* ((leman-room-images nil)
           (event (leman-tests--reacted-event "mxc://example.com/emoji"))
           (room (make-leman-room :id "!room:example.com"))
           (string (leman-room--format-reactions event room)))
      ;; Without the image (and no emoji pack entry), a shortened
      ;; media ID fallback is shown, not the raw mxc URI.
      (should (string-match-p ":emoji:" string))
      (should (equal (get-text-property (string-match ":emoji:" string)
                                        'leman-reaction-key string)
                     "mxc://example.com/emoji")))
    ;; With the image available, the key is an image, not the mxc
    ;; URI.  Test both shapes of `shr-get-image-data' return value:
    ;; a (DATA CONTENT-TYPE) list in Emacs 30+, and a DATA string
    ;; in older versions.
    (dolist (shr-data '("mock-image-data" ("mock-image-data" image/gif)))
      (let* ((event (leman-tests--reacted-event "mxc://example.com/emoji"))
             (room (make-leman-room :id "!room:example.com"))
             (leman-room-images t)
             (string (cl-letf (((symbol-function 'leman-room--shr-image-data)
                                (lambda (_url) shr-data))
                               ((symbol-function 'leman-room--fetch-html-image) #'ignore)
                               ((symbol-function 'create-image)
                                (lambda (&rest _) 'mock-image)))
                       (leman-room--format-reactions event room))))
        ;; With the image available, the key is an image, not the mxc URI.
        (should-not (string-match-p "mxc://example.com/emoji" string))
        (should (eq (get-text-property (next-single-property-change 0 'display string)
                                       'display string)
                    'mock-image))
        (should (equal (get-text-property (next-single-property-change 0 'leman-reaction-key string)
                                          'leman-reaction-key string)
                       "mxc://example.com/emoji"))))))

(ert-deftest leman-room--render-html-custom-emoji ()
  "Custom emoji in messages are sized as such and show their shortcode."
  (let* ((session (make-leman-session :user (make-leman-user :id "@me:example.com")))
         (leman-room-message-emoji-size 26)
         (flags nil)
         (render
          (lambda (html)
            (cl-letf (((symbol-function 'leman-room--shr-image-data)
                       (lambda (_url) "mock-image-data"))
                      ((symbol-function 'leman--mxc-to-authenticated-url)
                       (lambda (mxc _session) mxc))
                      ;; Without a graphic display, no image is valid.
                      ((symbol-function 'imagep)
                       (lambda (object) (eq 'image (car-safe object))))
                      (shr-put-image-function
                       (lambda (_spec alt &optional image-flags)
                         (push image-flags flags)
                         (let ((image (create-image (make-bool-vector 1 t) 'xbm t
                                                    :width 1 :height 1)))
                           (insert (propertize alt 'display image))
                           image))))
              (leman-room--render-html html session)))))
    ;; As sent by the kChat bridge: no data-mx-emoticon, but an alt
    ;; shortcode, and a height smaller than wanted.
    (let* ((string (funcall render "hi <img src=\"mxc://example.com/hammer\" alt=\":hammer:\" title=\":hammer:\" height=\"20\">"))
           (position (next-single-property-change 0 'display string))
           (image (get-text-property position 'display string)))
      (should (equal ":hammer:" (get-text-property position 'help-echo string)))
      (should (equal '(:height 26) (pop flags)))
      (should (eq 'center (image-property image :ascent)))
      (should (= 26 (image-property image :max-height))))
    ;; Per MSC2545, valueless data-mx-emoticon; no title.
    (let* ((string (funcall render "<img data-mx-emoticon src=\"mxc://example.com/yeux\" alt=\"yeux\" height=\"32\"/>"))
           (position (text-property-not-all 0 (length string) 'display nil string)))
      (should (equal '(:height 26) (pop flags)))
      (should (equal "yeux" (get-text-property position 'help-echo string))))
    ;; Other images keep their own size.
    (funcall render "<img src=\"mxc://example.com/photo\" alt=\"photo\" height=\"200\">")
    (should (equal '(:width nil :height 200) (pop flags)))))

(ert-deftest leman-room--render-thread ()
  "Thread buffers show their events as room buffers do.
They were drawn by hand, so room features (e.g. editing, deleting,
the sender header layout) had to be ported to them, or were
missing."
  (let* ((sender (make-leman-user :id "@other:example.com"))
         (room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (root (make-leman-event :id "$root" :origin-server-ts 1000
                                 :type "m.room.message" :sender sender
                                 :content '((msgtype . "m.text") (body . "the root"))))
         (reply (make-leman-event :id "$reply" :origin-server-ts 2000
                                  :type "m.room.message" :sender sender
                                  :content '((msgtype . "m.text") (body . "the reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (later (make-leman-event :id "$later" :origin-server-ts 3000
                                  :type "m.room.message" :sender sender
                                  :content '((msgtype . "m.text") (body . "later reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (leman-room-sender-in-headers t)
         (leman-room-message-format-spec "%B%r%T"))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (with-temp-buffer
      (leman-thread-mode)
      (setf leman-thread-root-id "$root"
            leman-room room
            leman-session session)
      (leman-room--render-thread (current-buffer) root)
      ;; Events are EWOC nodes, in order, under a sender header.
      (should (equal (list root reply)
                     (cl-remove-if-not #'leman-event-p (ewoc-collect leman-ewoc #'always))))
      (should (cl-some #'leman-room-sender-header-p (ewoc-collect leman-ewoc #'always)))
      ;; The root's chip leads to this buffer: not shown.
      (should-not (string-search "1 reply" (buffer-string)))
      ;; Updates only insert, delete or redisplay what changed (it was
      ;; all redrawn), and point stays on its event.
      (goto-char (leman-room--event-position "$reply"))
      (let ((node (ewoc-locate leman-ewoc (point)))
            (invalidated nil))
        (cl-letf* ((ewoc-invalidate (symbol-function 'ewoc-invalidate))
                   ((symbol-function 'ewoc-invalidate)
                    (lambda (ewoc &rest nodes)
                      (setf invalidated (append invalidated (mapcar #'ewoc-data nodes)))
                      (apply ewoc-invalidate ewoc nodes))))
          (leman-room--add-thread-event later room)
          (leman-room--render-thread (current-buffer) root)
          (should (eq node (ewoc-locate leman-ewoc (point))))
          (should (eq reply (leman-room--event-at (point))))
          (should (string-search "later reply" (buffer-string)))
          (should-not invalidated)
          ;; Changed in place (e.g. a reaction): redisplayed.
          (leman-room--render-thread (current-buffer) root '("$reply"))
          (should (equal (list reply) invalidated))
          ;; Edited (a new struct): shown in place.
          (leman-room--replace-thread-event
           (make-leman-event :content '((m.new_content . ((body . "edited reply")))
                                        (m.relates_to . ((rel_type . "m.replace")
                                                         (event_id . "$reply")))))
           room)
          (leman-room--render-thread (current-buffer) root)
          (should (string-search "edited reply" (buffer-string)))
          (should-not (string-search "the reply" (buffer-string)))
          (should (equal "$reply" (leman-event-id (leman-room--event-at (point)))))))
      ;; Another thread: the events of this one are deleted.
      (leman-room--render-thread (current-buffer) (make-leman-event :id "$other"))
      (should-not (cl-remove-if-not #'leman-event-p (ewoc-collect leman-ewoc #'always))))))

(ert-deftest leman-e2ee--update-decrypted-event-in-thread ()
  "A thread reply decrypted late is shown decrypted in its thread view.
Only the room's buffer was refreshed, where thread replies aren't."
  (let* ((sender (make-leman-user :id "@other:example.com"))
         (room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (root (make-leman-event :id "$root" :origin-server-ts 1000
                                 :type "m.room.message" :sender sender
                                 :content '((msgtype . "m.text") (body . "the root"))))
         (reply (make-leman-event :id "$reply" :origin-server-ts 2000
                                  :type "m.room.encrypted" :sender sender
                                  :content '((algorithm . "m.megolm.v1.aes-sha2")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (buffer (get-buffer-create "*Leman Thread: decryption test*")))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (leman-thread-mode)
            (setf leman-thread-root-id "$root"
                  leman-room room
                  leman-session session)
            (leman-room--render-thread buffer root)
            (should (string-search "unable to decrypt" (buffer-string))))
          (leman-e2ee--update-decrypted-event
           reply `((event_id . "$reply") (type . "m.room.message") (origin_server_ts . 2000)
                   (sender . "@other:example.com")
                   (content . ((msgtype . "m.text") (body . "the secret reply")
                               (m.relates_to . ((rel_type . "m.thread")
                                                (event_id . "$root"))))))
           session room)
          (with-current-buffer buffer
            (should (string-search "the secret reply" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest leman-room--format-reactions-custom-emoji-pack-shortcode ()
  "Custom-emoji reactions without an image show the pack's shortcode."
  (let ((leman-session (make-leman-session
                        :user (make-leman-user :id "@me:example.com")))
        (leman-room-images nil)
        (room (make-leman-room
               :id "!room:example.com"
               :state (list (make-leman-event
                             :type "im.ponies.room_emotes"
                             :content '((images . ((party_parrot
                                                    . ((url . "mxc://example.com/party")))))))))))
    (let ((string (leman-room--format-reactions
                   (leman-tests--reacted-event "mxc://example.com/party") room)))
      (should (string-match-p ":party_parrot:" string))
      (should (equal (get-text-property (string-match ":party_parrot:" string)
                                        'leman-reaction-key string)
                     "mxc://example.com/party")))))

(ert-deftest leman-room--shield-in-headers ()
  "With `leman-room-shield-in-headers', verified and plaintext
messages carry no per-line shield, and the sender header shows
the shield instead; warning shields still lead the message."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")))
         (event (make-leman-event :id "$event" :type "m.room.message"
                                  :sender (make-leman-user :id "@other:example.com")
                                  :origin-server-ts 1694000000000
                                  :content '((msgtype . "m.text") (body . "hi"))))
         (leman-room room)
         (leman-session session)
         (leman-room-sender-headers t)
         (leman-room-shield-in-headers t)
         (leman-room-user-avatars nil))
    ;; Verified message: no shield on the line, but one on the header.
    (setf (alist-get 'shield (leman-event-local event)) '(none))
    (should-not (string-match-p "🛡" (leman-room--format-event event room session)))
    (should (string-match-p "🛡" (leman-room--format-sender-header event session)))
    ;; Red and grey warnings still lead the message itself.
    (setf (alist-get 'shield (leman-event-local event)) '(red 1 "unverified device"))
    (should (string-match-p "⚠" (leman-room--format-event event room session)))
    ;; Disabling the option restores the shield on every line.
    (setf (alist-get 'shield (leman-event-local event)) '(none))
    (let ((leman-room-shield-in-headers nil))
      (should (string-match-p "🛡" (leman-room--format-event event room session))))))

(ert-deftest leman-room--format-message-body-reply-quote ()
  "Replies show a quote box with the original's sender and snippet,
and their plain-text fallback quote is stripped."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (sender (make-leman-user :id "@other:x.org"))
         (target (make-leman-event :id "$target" :type "m.room.message"
                                   :sender sender
                                   :content '((msgtype . "m.text")
                                              (body . "the original message"))))
         (member-event (make-leman-event :id "$member" :type "m.room.member"
                                         :sender sender
                                         :content '((membership . "join")
                                                    (displayname . "Other"))))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :sender (make-leman-user :id "@vv:x.org")
                                  :content '((msgtype . "m.text")
                                             (body . "> <@other:x.org> the original message\na reply")
                                             (m.relates_to . ((m.in_reply_to
                                                               . ((event_id . "$target"))))))))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (setf (leman-room-timeline room) (list member-event target))
    (let ((body (leman-room--format-message-body reply leman-session)))
      ;; The quote box leads the body, with the fallback stripped.
      (should (string-prefix-p "┃ Other\n┃ the original message\n" body))
      (should-not (string-match-p "> <" body))
      (should (string-suffix-p "a reply" body))
      ;; The full original is in the snippet's tooltip.
      (should (equal (get-text-property (string-match "┃ the original" body)
                                        'help-echo body)
                     "the original message")))))

(ert-deftest leman-room--format-message-body-reply-fallback ()
  "Replies whose original is not in the room show a muted fallback,
reusing the anchor text of their own <mx-reply> fallback, which is
stripped from the rendered body."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :sender (make-leman-user :id "@vv:x.org")
                                  :content '((msgtype . "m.text")
                                             (body . "a reply")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body
                                              . "<mx-reply><blockquote><a href=\"https://matrix.to/#/!other/$x\">Message in cloud-platforms</a><br /></blockquote></mx-reply>a reply")
                                             (m.relates_to . ((m.in_reply_to
                                                               . ((event_id . "$missing"))))))))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (let ((body (leman-room--format-message-body reply leman-session)))
      (should (string-match-p "\\`┃ ↩ Message in cloud-platforms" body))
      (should (string-suffix-p "a reply" body))
      ;; The fallback markup is gone from the rendered body.
      (should-not (string-match-p "mx-reply\\|blockquote" body))))
  ;; A spec-style "In reply to" anchor is not informative: use the
  ;; generic fallback.
  (let* ((room (make-leman-room :id "!room:example.com"))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :sender (make-leman-user :id "@vv:x.org")
                                  :content '((msgtype . "m.text")
                                             (body . "a reply")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body
                                              . "<mx-reply><blockquote><a href=\"https://matrix.to/#/!r/$x\">In reply to</a><a href=\"https://matrix.to/#/@u:x.org\">@u:x.org</a><br /></blockquote></mx-reply>a reply")
                                             (m.relates_to . ((m.in_reply_to
                                                               . ((event_id . "$missing"))))))))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (should (string-match-p "┃ ↩ reply to an earlier message"
                            (leman-room--format-message-body reply leman-session)))))

(ert-deftest leman-room--format-message-body-thread-reply ()
  "Thread replies (MSC3440) render flat: the m.in_reply_to they
carry is a fallback to the thread root or latest event, not a
deliberate reply, so no quote box is shown (as in other clients'
thread views).  Fallback quotes in the bodies are still stripped."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (thread-relates-to '((rel_type . "m.thread")
                              (event_id . "$root")
                              (m.in_reply_to . ((event_id . "$root")))
                              (is_falling_back . t)))
         (plain (make-leman-event
                 :id "$t" :type "m.room.message"
                 :sender (make-leman-user :id "@vv:x.org")
                 :content `((msgtype . "m.text")
                            (body . "> <@other:x.org> the root\na thread reply")
                            (m.relates_to . ,thread-relates-to))))
         (html (make-leman-event
                :id "$h" :type "m.room.message"
                :sender (make-leman-user :id "@vv:x.org")
                :content `((msgtype . "m.text")
                           (body . "x")
                           (format . "org.matrix.custom.html")
                           (formatted_body
                            . "<mx-reply><blockquote><a href=\"https://matrix.to/#/!r/$root\">In reply to</a><br /></blockquote></mx-reply>a thread reply")
                           (m.relates_to . ,thread-relates-to)))))
    ;; The plain-text fallback quote is stripped, and no quote box is
    ;; prepended: the body is exactly the reply's own text.
    (should (equal (leman-room--format-message-body plain leman-session)
                   "a thread reply"))
    ;; Same for the HTML fallback (<mx-reply>), and no quote box.
    (should (equal (leman-room--format-message-body html leman-session)
                   "a thread reply"))
    ;; For comparison, a non-thread reply still gets the quote box.
    (let ((reply (make-leman-event
                  :id "$r" :type "m.room.message"
                  :sender (make-leman-user :id "@vv:x.org")
                  :content '((msgtype . "m.text")
                             (body . "> <@other:x.org> the original\na reply")
                             (m.relates_to . ((m.in_reply_to
                                               . ((event_id . "$target")))))))))
      (should (string-prefix-p "┃" (leman-room--format-message-body reply leman-session))))
    ;; So does a reply within a thread, which isn't a fallback.
    (let ((reply (make-leman-event
                  :id "$r2" :type "m.room.message"
                  :sender (make-leman-user :id "@vv:x.org")
                  :content '((msgtype . "m.text")
                             (body . "> <@other:x.org> a reply\nanswer")
                             (m.relates_to . ((rel_type . "m.thread")
                                              (event_id . "$root")
                                              (m.in_reply_to . ((event_id . "$target")))))))))
      (should (string-prefix-p "┃" (leman-room--format-message-body reply leman-session))))))

(ert-deftest leman-room--format-message-body-code-block ()
  "HTML code blocks get the `leman-room-code-block' background."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (event (make-leman-event :id "$e" :type "m.room.message"
                                  :content '((msgtype . "m.text")
                                             (body . "status:\nStatus of pacemakerd")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body
                                              . "<p>status:</p><pre><code>Status of pacemakerd: running\n * Stack: corosync</code></pre>")))))
    (let ((body (leman-room--format-message-body event leman-session)))
      (should (string-match-p "Status of pacemakerd" body))
      ;; The code block region carries the background face.
      (let ((face (get-text-property (string-match "Status of pacemakerd" body)
                                     'face body)))
        (should (or (eq face 'leman-room-code-block)
                    (and (listp face) (memq 'leman-room-code-block face)))))
      ;; Regular text before the block does not.
      (let ((face (get-text-property 0 'face body)))
        (should-not (or (eq face 'leman-room-code-block)
                        (and (listp face) (memq 'leman-room-code-block face))))))))

(ert-deftest leman-room--format-message-body-mentions ()
  "User mentions and literal @room get the mention face."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (event (make-leman-event :id "$e" :type "m.room.message"
                                  :content '((msgtype . "m.text")
                                             (body . "ping @room, hey @vv")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body
                                              . "<p>ping @room, hey <a href=\"https://matrix.to/#/@vv:x.org\">@vv</a></p>")))))
    (let ((body (leman-room--format-message-body event leman-session)))
      ;; The matrix.to user link carries the mention face...
      (let ((face (get-text-property (string-match "@vv" body) 'face body)))
        (should (or (eq face 'leman-room-mention)
                    (and (listp face) (memq 'leman-room-mention face)))))
      ;; ...so does the literal @room...
      (let ((face (get-text-property (string-match "@room" body) 'face body)))
        (should (or (eq face 'leman-room-mention)
                    (and (listp face) (memq 'leman-room-mention face)))))
      ;; ...and a matrix.to room-ID link does not (plain link).
      (let* ((event2 (make-leman-event :id "$e2" :type "m.room.message"
                                       :content '((msgtype . "m.text")
                                                  (body . "see !room")
                                                  (format . "org.matrix.custom.html")
                                                  (formatted_body
                                                   . "<a href=\"https://matrix.to/#/!other:x.org\">see !room</a>"))))
             (body2 (leman-room--format-message-body event2 leman-session))
             (face (get-text-property 0 'face body2)))
        (should-not (or (eq face 'leman-room-mention)
                        (and (listp face) (memq 'leman-room-mention face))))))))

(ert-deftest leman-room--highlight-mentions ()
  "Literal mentions of people and groups get the mention face."
  (cl-flet ((mentions (string)
              ;; The runs of STRING highlighted as mentions.
              (let ((body (copy-sequence string)))
                (leman-room--highlight-mentions body)
                (split-string
                 (apply #'string
                        (cl-loop for i below (length body)
                                 collect (if (memq 'leman-room-mention
                                                   (ensure-list
                                                    (get-text-property i 'face body)))
                                             (aref body i)
                                           ?\s)))))))
    (should (equal (mentions "hi @team-engineering-cloud-platforms, see @vv.")
                   '("@team-engineering-cloud-platforms" "@vv")))
    (should (equal (mentions "@room: ping @a and @me:x.org")
                   '("@room" "@a" "@me:x.org")))
    ;; E-mail addresses, URL paths and a lone @ are not mentions.
    (should-not (mentions "mail me@x.org, see https://x.org/@vv, or @ alone"))
    ;; Nor is code, or link text.
    (should-not (mentions (propertize "@vv" 'face 'leman-room-code-block)))
    (should-not (mentions (propertize "@vv" 'shr-url "https://x.org")))))

(ert-deftest leman-room--event-ping-p ()
  "Events ping the user via m.mentions only.
The user's own messages never ping."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (other (make-leman-user :id "@other:x.org"))
         (mk (lambda (content)
               (make-leman-event :id "$e" :type "m.room.message"
                                 :sender other :content content))))
    ;; m.mentions naming the user.
    (should (leman-room--event-ping-p
             (funcall mk '((msgtype . "m.text") (body . "hey")
                           (m.mentions . ((user_ids . ["@me:x.org"])))))
             room session))
    ;; m.mentions of the room.
    (should (leman-room--event-ping-p
             (funcall mk '((msgtype . "m.text") (body . "hey all")
                           (m.mentions . ((room . t)))))
             room session))
    ;; Without m.mentions, the user's ID in the body doesn't ping.
    (should-not (leman-room--event-ping-p
                 (funcall mk '((msgtype . "m.text") (body . "ping @me:x.org please")))
                 room session))
    ;; The user's own messages never ping, even self-mentioning.
    (should-not (leman-room--event-ping-p
                 (make-leman-event :id "$own" :type "m.room.message"
                                   :sender (make-leman-user :id "@me:x.org")
                                   :content '((msgtype . "m.text")
                                              (body . "note to self")
                                              (m.mentions . ((user_ids . ["@me:x.org"])))))
                 room session))))

(ert-deftest leman-room--format-message-body-mention-tinted ()
  "User mentions are tinted with the mentioned user's prism color."
  (let* ((leman-users (make-hash-table :test #'equal))
         (user (make-leman-user :id "@vv:x.org"))
         (room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (event (make-leman-event :id "$e" :type "m.room.message"
                                  :content '((msgtype . "m.text")
                                             (body . "hey @vv")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body
                                              . "<p>hey <a href=\"https://matrix.to/#/@vv:x.org\">@vv</a></p>")))))
    (puthash "@vv:x.org" user leman-users)
    (let* ((body (leman-room--format-message-body event leman-session))
           (faces (format "%S" (get-text-property (string-match "@vv" body)
                                                  'face body)))
           (color (leman-user-color user)))
      (should (string-prefix-p "#" color))
      (should (string-match-p (regexp-quote color) faces))
      (should (string-match-p "leman-room-mention" faces)))))

(ert-deftest leman-room--format-message-body-inline-code ()
  "Inline <code> gets the code background, outside of <pre>."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (event (make-leman-event :id "$e" :type "m.room.message"
                                  :content '((msgtype . "m.text")
                                             (body . "run make foo")
                                             (format . "org.matrix.custom.html")
                                             (formatted_body . "<p>run <code>make foo</code></p>")))))
    (let ((body (leman-room--format-message-body event leman-session)))
      (let ((face (get-text-property (string-match "make foo" body) 'face body)))
        (should (or (eq face 'leman-room-code-block)
                    (and (listp face) (memq 'leman-room-code-block face))))))))

(ert-deftest leman-room--format-reply-quote-button ()
  "The reply quote is a button carrying the original's event ID."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (target (make-leman-event :id "$target" :type "m.room.message"
                                   :sender (make-leman-user :id "@other:x.org")
                                   :content '((msgtype . "m.text") (body . "the original message"))))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (setf (leman-room-timeline room) (list target))
    (let ((quote (leman-room--format-reply-quote "$target" room)))
      (should (string-prefix-p "┃ " quote))
      (should (equal (get-text-property 0 'button quote) '(t)))
      (should (equal (get-text-property 0 'leman-room-reply-event-id quote)
                     "$target"))
      (should (eq (get-text-property 0 'action quote)
                  #'leman-room--reply-quote-action)))))

(ert-deftest leman-room--format-message-body-unsupported ()
  "Events with no or unknown msgtype and no body collapse to a
single marker, with the msgtype in the tooltip."
  (let ((room (make-leman-room :id "!room:example.com"))
        (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (let ((event (make-leman-event :id "$e" :type "m.room.message" :content nil))
          (leman-room room))
      (let ((body (leman-room--format-message-body event leman-session)))
        (should (equal body "[unsupported message]"))
        (should (equal (get-text-property 0 'help-echo body) "msgtype: nil"))))
    ;; An unknown msgtype with a body keeps the body and the appendix.
    (let ((event (make-leman-event :id "$e2" :type "m.room.message"
                                   :content '((msgtype . "m.beacon") (body . "here"))))
          (leman-room room))
      (let ((body (leman-room--format-message-body event leman-session)))
        (should (string-match-p "here" body))
        (should (string-match-p "\\[unsupported msgtype: m.beacon\\]" body))))))

(ert-deftest leman-room--thread-data ()
  "Test storing, deduplicating, and replacing thread events."
  (let ((room (make-leman-room :id "!room:example.com"))
        (root-id "$root"))
    ;; Replies are stored and deduplicated.
    (leman-room--add-thread-event (leman-tests--thread-reply-event "$reply1" root-id) room)
    (leman-room--add-thread-event (leman-tests--thread-reply-event "$reply1" root-id) room)
    (leman-room--add-thread-event (leman-tests--thread-reply-event "$reply2" root-id 2000) room)
    (should (= 2 (length (leman-room--thread-events room root-id))))
    (should-not (leman-room--thread-events room "$other-root"))
    ;; Lookup by event ID works.
    (should (equal "$reply2"
                   (leman-event-id (leman-room--thread-event-for-id "$reply2" room))))
    ;; Edits replace the stored event.
    (let ((edit (make-leman-event :id "$edit"
                                  :content `((m.new_content . ((body . "edited")))
                                             (m.relates_to . ((rel_type . "m.replace")
                                                              (event_id . "$reply1")))))))
      (should (leman-room--replace-thread-event edit room))
      ;; The replaced event keeps its original ID; its body is the
      ;; edit's "m.new_content".
      (should (equal "edited"
                     (map-elt (leman-event-content (leman-room--thread-event-for-id "$reply1" room))
                              'body)))
      ;; An edit of a non-thread event does nothing.
      (should-not (leman-room--replace-thread-event
                   (make-leman-event :id "$edit2"
                                     :content '((m.relates_to . ((rel_type . "m.replace")
                                                                 (event_id . "$not-in-thread")))))
                   room)))))

(ert-deftest leman-room--replace-event-carries-reactions ()
  ;; Reactions are attached to the original event's local data: the
  ;; edit event that replaces it in the buffer must carry them over,
  ;; else reactions to a message are lost the moment it is edited
  ;; (and new ones never render).
  (let* ((room (make-leman-room :id "!room:example.com"))
         (printer (lambda (data)
                    (if (leman-event-p data)
                        (format "%s " (leman-event-id data))
                      " ")))
         (message (make-leman-event :id "$msg" :type "m.room.message"
                                    :content '((body . "hi"))))
         (reaction (make-leman-event :id "$react" :type "m.reaction"
                                     :content '((m.relates_to (event_id . "$msg")))))
         (edit (make-leman-event :id "$edit" :type "m.room.message"
                                 :content '((body . "hi*")
                                            (m.new_content (body . "hi!"))
                                            (m.relates_to (rel_type . "m.replace")
                                                          (event_id . "$msg"))))))
    (setf (map-elt (leman-event-local message) 'reactions) (list reaction))
    (with-temp-buffer
      (setf (map-elt (leman-room-local room) 'buffer) (current-buffer)
            leman-ewoc (ewoc-create printer))
      (ewoc-enter-last leman-ewoc message)
      ;; Replacing with the edit event carries the reactions over.
      (should (leman-room--replace-event edit))
      (let ((node (ewoc-nth leman-ewoc 0)))
        (should (eq (ewoc-data node) edit))
        (should (equal (map-elt (leman-event-local edit) 'reactions)
                       (list reaction)))))))

(ert-deftest leman-room--invalidate-event-node-by-id ()
  "Event nodes are found by event ID, not struct identity.
The event struct whose image was downloaded (captured when the
event was formatted) may be a different object from the one the
node holds, e.g. when a thread event was edited (the thread data
stores a copy) or when the room buffer was re-created."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (calls nil)
         (printer (lambda (data)
                    (push data calls)
                    (format "%s " (leman-event-id data))))
         (event (make-leman-event :id "$img"))
         (other (make-leman-event :id "$img"))
         (missing (make-leman-event :id "$missing")))
    (with-temp-buffer
      (setf (map-elt (leman-room-local room) 'buffer) (current-buffer)
            leman-ewoc (ewoc-create printer))
      (ewoc-enter-last leman-ewoc event)
      (should (= (length calls) 1))
      ;; Invalidating another struct with the same event ID
      ;; invalidates the node.
      (leman-room--invalidate-event-node other room)
      (should (= (length calls) 2))
      ;; An event with no node in the buffer is ignored without error.
      (leman-room--invalidate-event-node missing room)
      (should (= (length calls) 2)))))

(ert-deftest leman-room--fetch-html-image-dedups-in-flight ()
  ;; Re-renders while an image fetch is in flight (e.g. caused by
  ;; receipts or typing notifications) must not queue a duplicate
  ;; fetch for the same URL: the event is registered as waiting, and
  ;; all waiting events are re-rendered when the image arrives.
  (let* ((leman-room--fetching-html-images nil)
         (rerenders 0)
         (fetches 0)
         ;; Queued requests as (THEN . ELSE), most recent first.
         (closers nil)
         (event1 (make-leman-event :id "$e1"))
         (event2 (make-leman-event :id "$e2"))
         (room (make-leman-room :id "!room:x.org")))
    (cl-letf (((symbol-function #'url-is-cached) #'ignore)
              ((symbol-function #'plz-queue)
               (lambda (_queue &rest args)
                 (cl-incf fetches)
                 (push (cons (plist-get args :then) (plist-get args :else)) closers)
                 nil))
              ((symbol-function #'plz-run) #'ignore)
              ((symbol-function #'leman-room--store-image-in-url-cache) #'ignore)
              ((symbol-function #'leman-room--invalidate-event-node)
               (lambda (_event _room) (cl-incf rerenders))))
      ;; Two events with the same image URL: one request, both waiting.
      (leman-room--fetch-html-image "https://x.org/img.png" event1 room)
      (leman-room--fetch-html-image "https://x.org/img.png" event2 room)
      ;; A different URL still fetches.
      (leman-room--fetch-html-image "https://x.org/other.png" event2 room)
      (should (= fetches 2))
      (let ((waiting (cdr (assoc "https://x.org/img.png"
                                 leman-room--fetching-html-images))))
        (should (member event1 (mapcar #'car waiting)))
        (should (member event2 (mapcar #'car waiting))))
      ;; When the img.png fetch completes, every waiting event is
      ;; re-rendered and the URL is no longer tracked.
      (funcall (car (cadr closers)) "binary-data")
      (should (= rerenders 2))
      (should-not (assoc "https://x.org/img.png"
                         leman-room--fetching-html-images))
      ;; After completion, the same URL may be fetched again (e.g. the
      ;; cache entry expired).
      (leman-room--fetch-html-image "https://x.org/img.png" event1 room)
      (should (= fetches 3))
      ;; A failed fetch (other.png) stops being tracked without
      ;; re-rendering anything.
      (funcall (cdr (cadr closers)) nil)
      (should (= rerenders 2))
      (should-not (assoc "https://x.org/other.png"
                         leman-room--fetching-html-images)))))

(ert-deftest leman-room--m.image-callback-shows-thread-reply-image ()
  "A downloaded image for a thread reply is shown in the thread view.
Thread replies are not inserted into the room buffer's main
timeline, so the callback re-renders the open thread view
instead; it formerly warned that the event was \"not found in
room\" (an \"as-yet unexplained bug\") and the image was never
displayed."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (root (make-leman-event :id "$root" :origin-server-ts 1000
                                 :type "m.room.message"
                                 :sender (make-leman-user :id "@me:example.com")
                                 :content '((msgtype . "m.text") (body . "root"))))
         (reply (make-leman-event :id "$reply" :origin-server-ts 2000
                                  :type "m.room.message"
                                  :sender (make-leman-user :id "@other:example.com")
                                  :content '((msgtype . "m.image")
                                             (body . "photo.jpg")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (thread-buffer (get-buffer-create "*Leman Thread: room*")))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (with-current-buffer thread-buffer
      (leman-thread-mode)
      (setf leman-thread-root-id "$root"
            leman-room room
            leman-session session)
      (let ((leman-room-images nil))
        (leman-room--render-thread thread-buffer root))
      (should (string-search "root" (buffer-string))))
    ;; The image arrives (via a struct captured when the reply was
    ;; first formatted); the callback must re-render the thread view,
    ;; which then uses the image data.  (The fake image data makes the
    ;; formatter insert its error string, proving the re-render used
    ;; the image data.)
    (let ((leman-room-images t))
      (leman-room--m.image-callback reply room "not-really-an-image"))
    (with-current-buffer thread-buffer
      (should (string-search "[error inserting image" (buffer-string))))
    (kill-buffer thread-buffer)))

(defun leman-tests--reaction (id related-id key)
  "Return reaction event ID of KEY to RELATED-ID."
  (make-leman-event :id id :type "m.reaction" :origin-server-ts 3000
                    :sender (make-leman-user :id "@other:example.com")
                    :content `((m.relates_to . ((rel_type . "m.annotation")
                                                (event_id . ,related-id)
                                                (key . ,key))))))

(defun leman-tests--reaction-ids (event)
  "Return the IDs of EVENT's reactions."
  (mapcar #'leman-event-id (map-elt (leman-event-local event) 'reactions)))

(ert-deftest leman-room--thread-event-timeline ()
  "A timeline's thread events are recorded, in order, as they arrive.
That is, replies, their edits (once), and reactions to the root
and replies, except redacted ones, including a reaction to the
root from before it had replies.  They were also recorded by room
buffers, and when opening a thread, which is not necessary."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :events (make-hash-table :test #'equal)))
         (root (make-leman-event :id "$root" :type "m.room.message"
                                 :content '((msgtype . "m.text") (body . "root"))))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :content '((msgtype . "m.text") (body . "old")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (edit (make-leman-event :id "$edit" :type "m.room.message"
                                 :content '((msgtype . "m.text") (body . "* new")
                                            (m.new_content . ((msgtype . "m.text")
                                                              (body . "new")))
                                            (m.relates_to . ((rel_type . "m.replace")
                                                             (event_id . "$reply"))))))
         (redaction (make-leman-event :id "$redaction" :type "m.room.redaction"
                                      :local '((redacts . "$gone")))))
    ;; Oldest first, as `leman-event-hook' runs, which also puts them
    ;; in the session's events table first.
    (dolist (event (list root
                         (leman-tests--reaction "$on-root" "$root" "🎉")
                         reply edit edit
                         (leman-tests--reaction "$on-reply" "$reply" "👍")
                         (leman-tests--reaction "$gone" "$reply" "👎")
                         (leman-tests--reaction "$elsewhere" "$other" "👍")
                         redaction))
      (puthash (leman-event-id event) event (leman-session-events session))
      (leman-room--thread-event event room session))
    (let ((replies (leman-room--thread-events room "$root")))
      (should (equal '("$reply") (mapcar #'leman-event-id replies)))
      (should (equal "new" (alist-get 'body (leman-event-content (car replies)))))
      ;; The edit's body prepended once to the original's.
      (should (= 2 (cl-count 'body (leman-event-content (car replies)) :key #'car-safe)))
      (should (equal '("$on-reply") (leman-tests--reaction-ids (car replies)))))
    (should (equal '("$on-root") (leman-tests--reaction-ids root)))))

(ert-deftest leman-room-retro-callback-records-thread-events ()
  "Thread replies in earlier messages are recorded in their thread.
Only room buffers recorded them, and opening the thread."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (data `((end . "token")
                 (chunk . [((event_id . "$reply") (type . "m.room.message")
                            (room_id . "!room:example.com")
                            (sender . "@other:example.com") (origin_server_ts . 2000)
                            (content . ((msgtype . "m.text") (body . "the reply")
                                        (m.relates_to . ((rel_type . "m.thread")
                                                         (event_id . "$root"))))))
                           ((event_id . "$root") (type . "m.room.message")
                            (room_id . "!room:example.com")
                            (sender . "@other:example.com") (origin_server_ts . 1000)
                            (content . ((msgtype . "m.text") (body . "the root"))))]))))
    (leman-room-retro-callback room session data)
    (should (equal '("$reply") (mapcar #'leman-event-id
                                       (leman-room--thread-events room "$root"))))))

(ert-deftest leman-room--thread-event-reactions ()
  "Reactions to thread events, and their redactions, update the thread view.
Room buffers attach reactions to their events, but thread replies
are not in them, and they may not be open."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :content '((msgtype . "m.text") (body . "reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (root (make-leman-event :id "$root" :type "m.room.message"
                                 :content '((msgtype . "m.text") (body . "root"))))
         (refreshed nil))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (cl-letf (((symbol-function 'leman-room--refresh-thread-buffer)
               (lambda (root-id &rest _) (push root-id refreshed))))
      (dolist (reaction (list (leman-tests--reaction "$r1" "$reply" "👍")
                              (leman-tests--reaction "$r2" "$root" "🎉")
                              ;; Not about known events: ignored.
                              (leman-tests--reaction "$r3" "$other" "👍")))
        (puthash (leman-event-id reaction) reaction (leman-session-events session))
        (leman-room--thread-event reaction room session))
      (should (equal '("$r1") (leman-tests--reaction-ids
                               (car (leman-room--thread-events room "$root")))))
      (should (equal '("$r2") (leman-tests--reaction-ids root)))
      (should (equal '("$root" "$root") refreshed))
      ;; Room version 11 redactions have the key in their content.
      (leman-room--thread-event (make-leman-event :id "$x" :type "m.room.redaction"
                                                  :content '((redacts . "$r1")))
                                room session)
      (should-not (leman-tests--reaction-ids
                   (car (leman-room--thread-events room "$root"))))
      (should (= 3 (length refreshed))))))

(ert-deftest leman-room--thread-event-edits-and-redactions ()
  "Edits and redactions of thread replies update the thread view.
They were only applied by the room's buffer, when it was open, and
the thread view wasn't updated."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :content '((msgtype . "m.text") (body . "reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (edit (make-leman-event :id "$edit" :type "m.room.message"
                                 :content '((msgtype . "m.text") (body . "* edited")
                                            (m.new_content . ((msgtype . "m.text")
                                                              (body . "edited")))
                                            (m.relates_to . ((rel_type . "m.replace")
                                                             (event_id . "$reply"))))))
         (refreshed nil))
    (leman-room--add-thread-event reply room)
    (cl-letf (((symbol-function 'leman-room--refresh-thread-buffer)
               (lambda (root-id _room _session &optional changed-ids)
                 (push (cons root-id changed-ids) refreshed))))
      (leman-room--thread-event edit room session)
      (should (equal '(("$root" "$reply")) refreshed))
      (should (equal "edited" (alist-get 'body (leman-event-content
                                                (leman-room--thread-event-for-id "$reply" room)))))
      ;; Applied once, even if processed again (e.g. by the room's buffer).
      (let ((edited (leman-room--thread-event-for-id "$reply" room)))
        (leman-room--replace-thread-event edit room)
        (should (eq edited (leman-room--thread-event-for-id "$reply" room))))
      ;; Not an edit of a thread reply: ignored.
      (leman-room--thread-event (make-leman-event :type "m.room.message"
                                                  :content '((body . "hi")))
                                room session)
      (should (= 1 (length refreshed)))
      (leman-room--thread-event (make-leman-event :id "$x" :type "m.room.redaction"
                                                  :content '((redacts . "$reply")))
                                room session)
      (should (equal '("$root" "$reply") (car refreshed)))
      (should (map-elt (leman-event-local (leman-room--thread-event-for-id "$reply" room))
                       'redacted-by)))))

(ert-deftest leman-thread-mode-browse-url-handler ()
  "matrix.to links in a thread buffer are opened in Leman."
  (with-temp-buffer
    (leman-thread-mode)
    (should (eq #'leman-room-browse-url
                (browse-url-select-handler
                 "https://matrix.to/#/%21R6vtFKRojStYSYV7jaFJQnDJgzlam217sKVNVJ8lN5s/$rNonIZ0ovSrra3qYaM-H3oOFNivHJFHSqQLVaJRN5QQ")))))

(ert-deftest leman-room-send-message-in-thread-buffer ()
  "Messages sent from a thread buffer are sent in its thread.
Thread replies used their own minibuffer command, so the room's
sending features (compose buffer, Org, replies...) were missing."
  (let* ((me (make-leman-user :id "@me:example.com"))
         (other (make-leman-user :id "@other:example.com"))
         (room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user me
                                      :events (make-hash-table :test #'equal)
                                      :transaction-id 0))
         (root (make-leman-event :id "$root" :origin-server-ts 1000
                                 :type "m.room.message" :sender other
                                 :content '((msgtype . "m.text") (body . "root"))))
         (reply (make-leman-event :id "$reply" :origin-server-ts 2000
                                  :type "m.room.message" :sender other
                                  :content '((msgtype . "m.text") (body . "the reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (leman-encrypt-send-content-function nil)
         (sent nil))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session _endpoint &rest args)
                 (push (json-read-from-string (plist-get args :data)) sent))))
      (with-temp-buffer
        (leman-thread-mode)
        (setf leman-thread-root-id "$root"
              leman-room room
              leman-session session)
        ;; A new message falls back to replying to the latest event,
        ;; for clients without threads.
        (leman-room-send-message room session :body "hi")
        (should (equal '((rel_type . "m.thread") (event_id . "$root")
                         (m.in_reply_to . ((event_id . "$reply")))
                         (is_falling_back . t))
                       (alist-get 'm.relates_to (pop sent))))
        ;; A reply is a real one, within the thread.
        (leman-room-send-message room session :body "yes" :replying-to-event root)
        (let ((relates-to (alist-get 'm.relates_to (pop sent))))
          (should (equal "m.thread" (alist-get 'rel_type relates-to)))
          (should (equal "$root" (map-nested-elt relates-to '(m.in_reply_to event_id))))
          (should-not (alist-get 'is_falling_back relates-to))))
      ;; Not from a thread buffer: not in a thread.
      (with-temp-buffer
        (leman-room-send-message room session :body "hi")
        (should-not (alist-get 'm.relates_to (pop sent)))))))

(defun leman-tests--thread-only-room ()
  "Return a room bridged to a network whose replies are all in threads."
  (make-leman-room :id "!room:example.com"
                   :state (list (make-leman-event
                                 :type "m.bridge"
                                 :content '((protocol . ((id . "mautrix-kchat"))))))))

(ert-deftest leman-room--reply-thread-root-id ()
  "Replies are in the thread of what they reply to, on thread-only networks.
On kChat, replies are all in threads: a thread started on a reply
in Leman was another thread than on kChat."
  (let* ((session (make-leman-session :events (make-hash-table :test #'equal)))
         (root (make-leman-event :id "$root" :type "m.room.message"
                                 :content '((body . "root"))))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :content '((body . "reply")
                                             (m.relates_to . ((m.in_reply_to . ((event_id . "$root"))))))))
         (reply-to-reply (make-leman-event
                          :id "$reply2" :type "m.room.message"
                          :content '((body . "reply 2")
                                     (m.relates_to . ((m.in_reply_to . ((event_id . "$reply"))))))))
         (in-thread (make-leman-event :id "$in-thread" :type "m.room.message"
                                      :content '((body . "in thread")
                                                 (m.relates_to . ((rel_type . "m.thread")
                                                                  (event_id . "$other"))))))
         (plain-room (make-leman-room :id "!plain:example.com"))
         (thread-only-room (leman-tests--thread-only-room)))
    (dolist (event (list root reply reply-to-reply in-thread))
      (puthash (leman-event-id event) event (leman-session-events session)))
    (should-not (leman-room--thread-only-p plain-room))
    (should (leman-room--thread-only-p thread-only-room))
    ;; Matrix: a reply roots its own thread.
    (should (equal "$reply" (leman-room--reply-thread-root-id reply plain-room session)))
    (should (equal "$other" (leman-room--reply-thread-root-id in-thread plain-room session)))
    ;; kChat: it's in the thread of what it replies to, along the chain.
    (should (equal "$root" (leman-room--reply-thread-root-id root thread-only-room session)))
    (should (equal "$root" (leman-room--reply-thread-root-id reply thread-only-room session)))
    (should (equal "$root" (leman-room--reply-thread-root-id reply-to-reply thread-only-room session)))
    (should (equal "$other" (leman-room--reply-thread-root-id in-thread thread-only-room session)))))

(ert-deftest leman-room-send-reply-in-thread-only-room ()
  "Replies are sent in threads, on networks whose replies all are."
  (let* ((room (leman-tests--thread-only-room))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)
                                      :transaction-id 0))
         (root (make-leman-event :id "$root" :origin-server-ts 1000 :type "m.room.message"
                                 :sender (make-leman-user :id "@other:example.com")
                                 :content '((msgtype . "m.text") (body . "root"))))
         (leman-encrypt-send-content-function nil)
         (sent nil))
    (puthash "$root" root (leman-session-events session))
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session _endpoint &rest args)
                 (push (json-read-from-string (plist-get args :data)) sent))))
      (with-temp-buffer
        (setq-local leman-room room
                    leman-session session)
        (leman-room-send-message room session :body "yes" :replying-to-event root)
        (let ((relates-to (alist-get 'm.relates_to (pop sent))))
          (should (equal "m.thread" (alist-get 'rel_type relates-to)))
          (should (equal "$root" (alist-get 'event_id relates-to)))
          (should (equal "$root" (map-nested-elt relates-to '(m.in_reply_to event_id)))))
        ;; Other messages aren't.
        (leman-room-send-message room session :body "hi")
        (should-not (alist-get 'm.relates_to (pop sent)))))))

(ert-deftest leman-room--quote-text ()
  "Messages are quoted as their room's network does.
That is, on networks whose replies are threads, like kChat, as a
link that it shows with a preview; otherwise as text, in the
composition format's syntax."
  (let ((plain-room (make-leman-room :id "!plain:example.com"))
        (message (make-leman-event :id "$message" :content '((body . "hello\nworld"))))
        (edit (make-leman-event :id "$edit"
                                :content '((body . "* old")
                                           (m.new_content . ((body . "new")))
                                           (m.relates_to . ((rel_type . "m.replace")
                                                            (event_id . "$message"))))))
        (reply (make-leman-event
                :content '((body . "> <vv> first\n> second\n\nmy answer")
                           (m.relates_to . ((m.in_reply_to . ((event_id . "$x")))))))))
    (let ((leman-room-send-message-filter nil))
      (should (equal "> hello\n> world\n\n" (leman-room--quote-text message plain-room)))
      (should (equal "> new\n\n" (leman-room--quote-text edit plain-room)))
      ;; Without the fallback quote of the replied-to message.
      (should (equal "> my answer\n\n" (leman-room--quote-text reply plain-room))))
    (let ((leman-room-send-message-filter #'leman-room-send-org-filter))
      (should (equal "#+begin_quote\nhello\nworld\n#+end_quote\n\n"
                     (leman-room--quote-text message plain-room))))
    ;; kChat: a link to the message (the edited one, for an edit).
    (should (equal "https://matrix.to/#/%21room%3Aexample.com/$message\n"
                   (leman-room--quote-text edit (leman-tests--thread-only-room))))))

(ert-deftest leman-room-copy-message-link-and-id ()
  "A message's link and ID are copied, the edited message's for an edit."
  (let ((leman-room (make-leman-room :id "!room:example.com"))
        (message (make-leman-event :id "$message" :content '((body . "hi"))))
        (edit (make-leman-event :id "$edit"
                                :content '((body . "* new")
                                           (m.relates_to . ((rel_type . "m.replace")
                                                            (event_id . "$message"))))))
        (kill-ring nil))
    (leman-room-copy-message-link message)
    (should (equal "https://matrix.to/#/%21room%3Aexample.com/$message" (current-kill 0)))
    (leman-room-copy-event-id edit)
    (should (equal "$message" (current-kill 0)))))

(ert-deftest leman-room-send-reaction-in-thread-buffer ()
  "Reactions can be sent to a thread's events from its buffer."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)
                                      :transaction-id 0))
         (root (make-leman-event :id "$root" :origin-server-ts 1000
                                 :type "m.room.message"
                                 :sender (make-leman-user :id "@me:example.com")
                                 :content '((msgtype . "m.text") (body . "root"))))
         (reply (make-leman-event :id "$reply" :origin-server-ts 2000
                                  :type "m.room.message"
                                  :sender (make-leman-user :id "@other:example.com")
                                  :content '((msgtype . "m.text") (body . "the reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (buffer (get-buffer-create "*Leman Thread: reactions test*"))
         (sent nil))
    (puthash "$root" root (leman-session-events session))
    (leman-room--add-thread-event reply room)
    (unwind-protect
        (with-current-buffer buffer
          (leman-thread-mode)
          (setf leman-thread-root-id "$root"
                leman-room room
                leman-session session)
          (leman-room--render-thread buffer root)
          (goto-char (point-min))
          (search-forward "the reply")
          (should (eq reply (leman-room--event-at (point))))
          (leman-room-with-highlighted-event-at (point)
            (let ((highlighted (buffer-substring (overlay-start leman-room-replying-to-overlay)
                                                 (overlay-end leman-room-replying-to-overlay))))
              (should (string-search "the reply" highlighted))
              (should-not (string-search "root" highlighted))))
          (cl-letf (((symbol-function #'leman-api)
                     (lambda (_session endpoint &rest args)
                       (push (cons endpoint (json-read-from-string (plist-get args :data)))
                             sent))))
            (leman-room-send-reaction "👍" (point)))
          (should (= 1 (length sent)))
          (should (string-search "/send/m.reaction/" (caar sent)))
          (should (equal "$reply" (map-nested-elt (cdar sent) '(m.relates_to event_id)))))
      (kill-buffer buffer))))

(defun leman-tests--emote-pack (state-key images)
  "Return an image pack state event with STATE-KEY and IMAGES.
IMAGES is an alist of shortcode symbols and image alists."
  (make-leman-event :type "im.ponies.room_emotes" :state-key state-key
                    :content `((pack . ((display_name . "pack")))
                               (images . ,images))))

(ert-deftest leman-room--custom-emojis ()
  "Custom emoji come from room, user and globally enabled packs.
Only a room pack's latest version counts, and stickers are left out."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (other (make-leman-room :id "!other:example.com"))
         (unrelated (make-leman-room :id "!unrelated:example.com"))
         (session (make-leman-session
                   :rooms (list room other unrelated)
                   :account-data
                   `(((type . "im.ponies.user_emotes")
                      (content . ((images . ((mine . ((url . "mxc://x/mine"))))))))
                     ((type . "im.ponies.emote_rooms")
                      (content . ((rooms . ((!other:example.com . ((global . nil))))))))))))
    (setf (leman-room-state room)
          (list (leman-tests--emote-pack
                 "" '((parrot . ((url . "mxc://x/parrot")))
                      (sticker . ((url . "mxc://x/sticker") (usage . ["sticker"])))
                      (emote . ((url . "mxc://x/emote") (usage . ["emote"])))))
                (leman-tests--emote-pack "chunk-1" '((ok . ((url . "mxc://x/ok")))))
                ;; An earlier version of the first pack.
                (leman-tests--emote-pack "" '((removed . ((url . "mxc://x/removed"))))))
          (leman-room-state other)
          (list (leman-tests--emote-pack "global" '((shared . ((url . "mxc://x/shared")))))
                (leman-tests--emote-pack "not-enabled" '((hidden . ((url . "mxc://x/hidden"))))))
          (leman-room-state unrelated)
          (list (leman-tests--emote-pack "" '((far . ((url . "mxc://x/far")))))))
    (should (equal '(("emote" . "mxc://x/emote")
                     ("mine" . "mxc://x/mine")
                     ("ok" . "mxc://x/ok")
                     ("parrot" . "mxc://x/parrot")
                     ("shared" . "mxc://x/shared"))
                   (sort (leman-room--custom-emojis room session)
                         (lambda (a b) (string< (car a) (car b))))))))

(ert-deftest leman-room--custom-emojis-from-timeline ()
  "Image packs set or changed since the initial sync are used.
They arrive in the timeline, and the latest version of a pack
wins, whichever list it is in."
  (let* ((room (make-leman-room :id "!dm:example.com"))
         (session (make-leman-session :rooms (list room))))
    (cl-flet ((pack (state-key ts images)
                (let ((event (leman-tests--emote-pack state-key images)))
                  (setf (leman-event-origin-server-ts event) ts)
                  event)))
      (setf (leman-room-state room)
            (list (pack "" 100 '((old . ((url . "mxc://x/old")))))
                  (pack "chunk-1" 300 '((kept . ((url . "mxc://x/kept"))))))
            (leman-room-timeline room)
            (list (make-leman-event :type "m.room.message" :origin-server-ts 250)
                  (pack "" 200 '((new . ((url . "mxc://x/new")))))
                  ;; Older version of a pack, from loading earlier messages.
                  (pack "chunk-1" 50 '((stale . ((url . "mxc://x/stale"))))))))
    (should (equal '(("kept" . "mxc://x/kept")
                     ("new" . "mxc://x/new"))
                   (sort (leman-room--custom-emojis room session)
                         (lambda (a b) (string< (car a) (car b))))))
    (should (equal ":new:" (leman-room--reaction-shortcode "mxc://x/new" room)))))

(ert-deftest leman-room-emoji-search-inserts-custom-emoji-uri ()
  "Choosing a custom emoji inserts its mxc URI, the reaction key."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :events (make-hash-table :test #'equal))))
    (setf (leman-room-state room)
          (list (leman-tests--emote-pack "" '((parrot . ((url . "mxc://x/parrot")))))))
    (with-temp-buffer
      (setq-local leman-room room
                  leman-session session)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (should (member ":parrot:" (all-completions "" collection)))
                   ":parrot:")))
        (leman-room-emoji-search))
      (should (equal "mxc://x/parrot" (buffer-string))))))

(ert-deftest leman-room-send-reaction-custom-emoji-shortcode ()
  "Custom emoji reactions carry their shortcode."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@me:example.com")
                                      :events (make-hash-table :test #'equal)
                                      :transaction-id 0))
         (event (make-leman-event :id "$event"))
         (sent nil))
    (setf (leman-room-state room)
          (list (leman-tests--emote-pack "" '((parrot . ((url . "mxc://x/parrot")))))))
    (with-temp-buffer
      (setq-local leman-room room
                  leman-session session)
      (cl-letf (((symbol-function 'leman-room-highlight-event-at) #'ignore)
                ((symbol-function #'leman-api)
                 (lambda (_session _endpoint &rest args)
                   (push (json-read-from-string (plist-get args :data)) sent))))
        (leman-room-send-reaction "mxc://x/parrot" (point) event)
        (leman-room-send-reaction "👍" (point) event)))
    (pcase-let ((`(,unicode ,custom) sent))
      (should (equal ":parrot:" (alist-get 'shortcode custom)))
      (should (equal ":parrot:" (alist-get 'com.beeper.reaction.shortcode custom)))
      (should (equal "mxc://x/parrot" (map-nested-elt custom '(m.relates_to key))))
      (should-not (alist-get 'shortcode unicode)))))

(ert-deftest leman-room--fetch-thread-paginates ()
  "Thread replies are fetched page by page, without \"dir=f\".
Conduit returns no events for \"dir=f\" without a \"from\" token."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :events (make-hash-table :test #'equal)))
         (requests nil)
         (done nil))
    (cl-flet ((raw (id)
                `((event_id . ,id) (type . "m.room.message") (origin_server_ts . 1)
                  (sender . "@other:example.com")
                  (content . ((msgtype . "m.text") (body . ,id)
                              (m.relates_to . ((rel_type . "m.thread")
                                               (event_id . "$root"))))))))
      (cl-letf (((symbol-function #'leman-api)
                 (lambda (_session endpoint &rest args)
                   (let ((params (plist-get args :params)))
                     (push (cons endpoint params) requests)
                     (funcall (plist-get args :then)
                              (if (assoc "from" params)
                                  `((chunk . ,(vector (raw "$b"))))
                                `((chunk . ,(vector (raw "$a")))
                                  (next_batch . "page2"))))))))
        (leman-room--fetch-thread room session "$root"
          (lambda () (setf done t)))))
    (should done)
    (should (= 2 (length requests)))
    (should-not (cl-some (lambda (request) (assoc "dir" (cdr request))) requests))
    (should (equal '("$a" "$b")
                   (sort (mapcar #'leman-event-id
                                 (leman-room--thread-events room "$root"))
                         #'string<)))))

(ert-deftest leman-room--rerender-thread-other-thread ()
  "A thread's late response doesn't render over another thread.
Thread buffers are per room."
  (let ((buffer (get-buffer-create "*Leman Thread: test*"))
        (rendered nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (leman-thread-mode)
            (setf leman-thread-root-id "$second"))
          (cl-letf (((symbol-function 'leman-room--render-thread)
                     (lambda (_buffer event &rest _) (push (leman-event-id event) rendered))))
            (should-not (leman-room--rerender-thread
                         buffer "$first" (make-leman-event :id "$first")))
            (should (leman-room--rerender-thread
                     buffer "$second" (make-leman-event :id "$second"))))
          (should (equal '("$second") rendered)))
      (kill-buffer buffer))))

(ert-deftest leman-room--format-m.image-no-duplicate-downloads ()
  "Re-rendering an event does not start a second image download.
The event may be re-rendered while its image is being downloaded
(e.g. when other events arrive or the room buffer is
re-created); each re-render must not start another download."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (event (make-leman-event :id "$img"
                                  :content '((msgtype . "m.image")
                                             (body . "photo.jpg")
                                             (url . "mxc://example.com/photo"))))
         (downloads 0))
    (cl-letf (((symbol-function 'leman-room--image-download)
               (lambda (&rest _args) (cl-incf downloads))))
      (let ((leman-room-images t)
            ;; The formatter reads the room from the dynamic
            ;; `leman-room' variable.
            (leman-room room))
        (leman-room--format-m.image event nil)
        (leman-room--format-m.image event nil)
        (should (= downloads 1))
        ;; Once the image is available, re-rendering shows it
        ;; without downloading.
        (setf (map-elt (leman-event-local event) 'image) "image-data")
        (should (string-match-p "error inserting image"
                                (leman-room--format-m.image event nil)))
        (should (= downloads 1))
        ;; After the download completes or fails, re-rendering may
        ;; download again.
        (setf (map-elt (leman-event-local event) 'image) nil
              (map-elt (leman-event-local event) 'image-downloading) nil)
        (leman-room--format-m.image event nil)
        (should (= downloads 2))))))

(ert-deftest leman-room--sender-header-time-gap ()
  "A same-sender header is shown again after a long silence."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (sender (make-leman-user :id "@vv:x.org"))
         (minute (* 60 1000))
         (early (make-leman-event :id "$early" :type "m.room.message" :sender sender
                                  :origin-server-ts 1000))
         (soon (make-leman-event :id "$soon" :type "m.room.message" :sender sender
                                 :origin-server-ts (+ 1000 (* 5 minute))))
         (late (make-leman-event :id "$late" :type "m.room.message" :sender sender
                                 :origin-server-ts (+ 1000 (* 90 minute))))
         (leman-room room)
         (printer (lambda (data)
                    (cond ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (dolist (event (list early soon late))
        (ewoc-enter-last leman-ewoc event))
      (leman-room--insert-sender-headers leman-ewoc)
      ;; A header before $early, and another before $late (after the
      ;; 90-minute gap), but none between $early and $soon.
      (should (equal (buffer-string) "HEADER\n$early\n$soon\nHEADER\n$late\n"))))
  ;; When disabled, the same sender never gets a second header.
  (let* ((room (make-leman-room :id "!room:example.com"))
         (sender (make-leman-user :id "@vv:x.org"))
         (minute (* 60 1000))
         (early (make-leman-event :id "$early" :type "m.room.message" :sender sender
                                  :origin-server-ts 1000))
         (late (make-leman-event :id "$late" :type "m.room.message" :sender sender
                                 :origin-server-ts (+ 1000 (* 90 minute))))
         (leman-room room)
         (leman-room-sender-header-time-gap nil)
         (printer (lambda (data)
                    (cond ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (dolist (event (list early late))
        (ewoc-enter-last leman-ewoc event))
      (leman-room--insert-sender-headers leman-ewoc)
      (should (equal (buffer-string) "HEADER\n$early\n$late\n")))))

(ert-deftest leman-room--insert-event-before-other-sender ()
  "A message inserted before another sender's gets that message a header.
Thread buffers insert replies newest first, so replies are often
inserted between messages already shown."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (alice (make-leman-user :id "@alice:x.org"))
         (bob (make-leman-user :id "@bob:x.org"))
         (root (make-leman-event :id "$root" :type "m.room.message" :sender alice
                                 :origin-server-ts 1000))
         (bob-reply (make-leman-event :id "$bob" :type "m.room.message" :sender bob
                                      :origin-server-ts 2000))
         (alice-reply (make-leman-event :id "$alice" :type "m.room.message" :sender alice
                                        :origin-server-ts 3000))
         (leman-room room)
         (leman-room-sender-in-headers t)
         (leman-room--defer-day-separators t)
         (printer (lambda (data)
                    (cond ((leman-room-sender-header-p data)
                           (insert "HEADER "
                                   (leman-user-id (leman-event-sender
                                                   (leman-room-sender-header-event data)))
                                   "\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (dolist (event (list root alice-reply bob-reply))
        (leman-room--insert-event event))
      (should (equal (buffer-string)
                     (concat "HEADER @alice:x.org\n$root\n"
                             "HEADER @bob:x.org\n$bob\n"
                             "HEADER @alice:x.org\n$alice\n"))))))

(ert-deftest leman-room--day-separators ()
  "A divider separates events from different days, exactly once."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (sender (make-leman-user :id "@vv:x.org"))
         (day (* 24 60 60 1000))
         (monday (make-leman-event :id "$monday" :type "m.room.message" :sender sender
                                   :origin-server-ts (* 3 day)))
         (tuesday (make-leman-event :id "$tuesday" :type "m.room.message" :sender sender
                                    :origin-server-ts (* 4 day)))
         (leman-room room)
         (printer (lambda (data)
                    (cond ((leman-room-day-separator-p data) (insert "DAY\n"))
                          ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (dolist (event (list monday tuesday))
        (ewoc-enter-last leman-ewoc event))
      (leman-room--insert-day-separators leman-ewoc)
      (should (equal (buffer-string) "$monday\nDAY\n$tuesday\n"))
      ;; The pass is idempotent.
      (leman-room--insert-day-separators leman-ewoc)
      (should (equal (buffer-string) "$monday\nDAY\n$tuesday\n"))
      ;; Same-day events do not get a divider.
      (let ((tuesday-2 (make-leman-event :id "$tuesday-2" :type "m.room.message"
                                         :sender sender :origin-server-ts
                                         (+ (* 4 day) 60000))))
        (ewoc-enter-last leman-ewoc tuesday-2)
        (leman-room--insert-day-separators leman-ewoc)
        (should (equal (buffer-string) "$monday\nDAY\n$tuesday\n$tuesday-2\n"))))
    ;; With sender headers, the divider goes above the header, not
    ;; between the header and its message.
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (dolist (event (list monday tuesday))
        (ewoc-enter-last leman-ewoc event))
      (leman-room--insert-sender-headers leman-ewoc)
      (leman-room--insert-day-separators leman-ewoc)
      (should (equal (buffer-string)
                     "HEADER\n$monday\nDAY\nHEADER\n$tuesday\n")))))

(ert-deftest leman-room--day-separators-kept-in-place ()
  "A rescan leaves dividers in place untouched, unless their label is stale."
  (let* ((sender (make-leman-user :id "@vv:x.org"))
         (day (* 24 60 60 1000))
         (leman-room-day-separators t)
         (label nil)
         (printer (lambda (data)
                    (cond ((leman-room-day-separator-p data)
                           (insert "DAY " (or label (leman-room--day-separator-label
                                                     (leman-room-day-separator-ts data)))
                                   "\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t ""))))
         (event (lambda (id ts)
                  (make-leman-event :id id :type "m.room.message"
                                    :sender sender :origin-server-ts ts))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (ewoc-enter-last leman-ewoc (funcall event "$monday" (* 3 day)))
      (ewoc-enter-last leman-ewoc (funcall event "$tuesday" (* 4 day)))
      (leman-room--insert-day-separators leman-ewoc)
      (let ((tuesday-label (leman-room--day-separator-label (* 4 day)))
            ;; Inside the divider's text: deleting and re-inserting the
            ;; text would move it to the text's start.
            (marker (copy-marker (+ 2 (let ((case-fold-search nil))
                                        (string-match "DAY" (buffer-string)))))))
        ;; An earlier event on another day: a divider is added above,
        ;; and the existing one is not re-inserted.
        (ewoc-enter-first leman-ewoc (funcall event "$early" day))
        (leman-room--insert-day-separators leman-ewoc)
        (should (equal (buffer-string)
                       (format "$early\nDAY %s\n$monday\nDAY %s\n$tuesday\n"
                               (leman-room--day-separator-label (* 3 day))
                               tuesday-label)))
        (should (equal "AY" (buffer-substring marker (+ marker 2))))
        ;; A divider whose label went stale (e.g. "Today" at midnight)
        ;; is re-printed.
        (setf label "Stale")
        (ewoc-refresh leman-ewoc)
        (setf label nil)
        (leman-room--insert-day-separators leman-ewoc)
        (should (string-match-p (concat "DAY " (regexp-quote tuesday-label))
                                (buffer-string)))
        (should-not (string-match-p "Stale" (buffer-string)))))))

(ert-deftest leman-room--keeping-window-positions ()
  "Text inserted above a window's start doesn't move what it shows."
  (with-temp-buffer
    (setf leman-ewoc (ewoc-create (lambda (data) (insert data "\n")) "HEADER" nil 'nosep))
    (dotimes (i 50)
      (ewoc-enter-last leman-ewoc (format "message %d" i)))
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer (current-buffer))
      ;; Scrolled to the top, as when loading earlier messages.
      (set-window-start nil (point-min))
      (goto-char (point-min))
      (leman-room--keeping-window-positions
        (dotimes (i 20)
          (ewoc-enter-first leman-ewoc (format "earlier %d" i))))
      ;; The window still shows the header's height of earlier text,
      ;; then the message it showed first.
      (should (equal "message 0"
                     (save-excursion
                       (goto-char (window-start))
                       (forward-line 1)
                       (buffer-substring (point) (line-end-position)))))
      (should (equal "message 0" (buffer-substring (point) (line-end-position)))))))

(ert-deftest leman-room--prefetch ()
  "Earlier messages load when less than a window of text is above."
  (let ((room (make-leman-room :id "!room:example.com"))
        (loaded 0))
    (cl-letf (((symbol-function 'leman-room-retro)
               (lambda (&rest _) (cl-incf loaded))))
      (with-temp-buffer
        (setq-local leman-room room)
        (dotimes (i 200)
          (insert (format "line %d\n" i)))
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer (current-buffer))
          (let ((window (selected-window)))
            ;; Far from the top: nothing to load.
            (set-window-start window (save-excursion
                                       (goto-char (point-min))
                                       (forward-line 150)
                                       (point)))
            (leman-room--prefetch (current-buffer) window)
            (should (= 0 loaded))
            ;; Less than a window's height above: load.
            (set-window-start window (save-excursion
                                       (goto-char (point-min))
                                       (forward-line 2)
                                       (point)))
            (leman-room--prefetch (current-buffer) window)
            (should (= 1 loaded))
            ;; Not while loading.
            (let ((leman-room-retro-loading t))
              (leman-room--prefetch (current-buffer) window))
            (should (= 1 loaded))
            ;; Nor once the room's history is complete.
            (setf (map-elt (leman-room-local room) 'history-complete) t)
            (leman-room--prefetch (current-buffer) window)
            (should (= 1 loaded))))))))

(ert-deftest leman-room--insert-retro-events-history-complete ()
  "A batch without an \"end\" token marks the room's history complete."
  (let ((room (make-leman-room :id "!room:example.com" :prev-batch "t1")))
    (cl-letf (((symbol-function 'leman-room--process-events) #'ignore)
              ((symbol-function 'leman-room--insert-day-separators) #'ignore))
      (with-temp-buffer
        (setf leman-ewoc (ewoc-create #'ignore nil nil 'nosep))
        (leman-room--insert-retro-events room (current-buffer) nil t "t2")
        (should (equal "t2" (leman-room-prev-batch room)))
        (should-not (map-elt (leman-room-local room) 'history-complete))
        (leman-room--insert-retro-events room (current-buffer) nil t nil)
        (should (equal "t2" (leman-room-prev-batch room)))
        (should (map-elt (leman-room-local room) 'history-complete))
        ;; Then loading earlier messages does nothing.
        (cl-letf (((symbol-function 'leman-api)
                   (lambda (&rest _) (error "Should not be called"))))
          (leman-room-retro room nil 30 :buffer (current-buffer)))))))

(ert-deftest leman-room--day-separators-self-heal ()
  "Stale dividers are removed by the rescan on the next event.
A divider inserted before a member event becomes stale when the
event is coalesced into a membership node (its node is deleted);
membership nodes also carry the day, so the divider moves above
the coalesced cluster."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (leman-room-coalesce-events t)
         (day (* 24 60 60 1000))
         (mk (lambda (id ts type extra)
               (make-leman-event :id id :type type
                                 :origin-server-ts ts
                                 :sender (make-leman-user :id (concat "@" id ":x.org"))
                                 :content extra)))
         (e1 (funcall mk "old" (* 4 day) "m.room.message"
                      '((msgtype . "m.text") (body . "yesterday"))))
         (e2 (funcall mk "invite" (+ (* 5 day) 1000) "m.room.member"
                      '((membership . "invite"))))
         (e3 (funcall mk "join" (+ (* 5 day) 2000) "m.room.member"
                      '((membership . "join"))))
         (e4 (funcall mk "later" (+ (* 5 day) 60000) "m.room.message"
                      '((msgtype . "m.text") (body . "today"))))
         (printer (lambda (data)
                    (cond ((leman-room-day-separator-p data) (insert "DAY\n"))
                          ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-room-membership-events-p data) (insert "MEMBER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      ;; Yesterday's message.
      (leman-room--insert-event e1)
      (should (equal (buffer-string) "HEADER\nold\n"))
      ;; A member event today: divider between the days.
      (leman-room--insert-event e2)
      (should (equal (buffer-string) "HEADER\nold\nDAY\ninvite\n"))
      ;; Another member event, coalesced into the first: the divider
      ;; is now stale ($invite's node was deleted), but no rescan has
      ;; run yet.
      (leman-room--insert-event e3)
      (should (equal (buffer-string) "HEADER\nold\nDAY\nMEMBER\n"))
      ;; The next event's rescan heals it: exactly one divider,
      ;; above the membership cluster.
      (leman-room--insert-event e4)
      (should (equal (buffer-string)
                     "HEADER\nold\nDAY\nMEMBER\nHEADER\nlater\n")))))

(ert-deftest leman-room-thread-of-edited-message ()
  "An edited message's thread is rooted at the original event.
Edits replace the edited event in the room buffer, but threads
relate to the original: threads started from an edited message
were rooted at the edit, and its thread chip was missing."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :events (make-hash-table :test #'equal)))
         (original (make-leman-event
                    :id "$original"
                    :unsigned '((m.relations . ((m.thread . ((count . 3))))))))
         (edit (make-leman-event
                :id "$edit"
                :content '((body . "* new")
                           (m.new_content . ((body . "new")))
                           (m.relates_to . ((rel_type . "m.replace")
                                            (event_id . "$original"))))))
         (viewed nil))
    (puthash "$original" original (leman-session-events session))
    (should (equal "$original" (leman-room--original-event-id edit)))
    (should (equal "$original" (leman-room--original-event-id original)))
    (with-temp-buffer
      (setq-local leman-room room
                  leman-session session
                  leman-ewoc (ewoc-create #'ignore))
      (ewoc-enter-last leman-ewoc edit)
      ;; The chip uses the original's server-side summary.
      (should (string-match-p "3 replies" (leman-room--format-thread-chip edit room)))
      (cl-letf (((symbol-function 'leman-room--view-thread)
                 (lambda (root-id &rest _) (push root-id viewed))))
        (leman-room-view-thread (point-min)))
      (should (equal '("$original") viewed)))))

(ert-deftest leman-room-message-after-its-edit ()
  "A message received after its edit is shown once, edited.
When a message and its edit are in different batches (e.g. the
message is in a batch of earlier messages), the edit, received
first, has nothing to replace and is inserted; the message was
then inserted too (servers need not bundle the edit in its
metadata), showing it twice, once edited."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (leman-room-coalesce-events nil)
         (sender (make-leman-user :id "@other:x.org"))
         (original (make-leman-event :id "$original" :type "m.room.message"
                                     :origin-server-ts 1000 :sender sender
                                     :content '((msgtype . "m.text") (body . "old"))))
         (edit (make-leman-event :id "$edit" :type "m.room.message"
                                 :origin-server-ts 5000 :sender sender
                                 :content '((msgtype . "m.text") (body . "* new")
                                            (m.new_content . ((msgtype . "m.text")
                                                              (body . "new")))
                                            (m.relates_to . ((rel_type . "m.replace")
                                                             (event_id . "$original"))))))
         (other (make-leman-event :id "$other" :type "m.room.message"
                                  :origin-server-ts 3000
                                  :sender (make-leman-user :id "@third:x.org")
                                  :content '((msgtype . "m.text") (body . "between"))))
         (printer (lambda (data)
                    (cond ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (setf (map-elt (leman-event-local original) 'reactions) '(reaction))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      ;; Latest batch: the edit, alone.
      (leman-room--process-events (list edit))
      ;; Earlier batch: the original, and a message sent before the edit.
      (leman-room--process-events (list original other))
      ;; The edit shows once, in the original's place, and its sender's
      ;; header under it is gone.
      (should (equal (buffer-string) "HEADER\n$edit\nHEADER\n$other\n"))
      ;; The original's reactions are carried over.
      (should (equal '(reaction) (map-elt (leman-event-local edit) 'reactions))))))

(ert-deftest leman-room-find-edited-event ()
  "A link to an edited message goes to its edit, which shows it."
  (let* ((sender (make-leman-user :id "@other:x.org"))
         (original (make-leman-event :id "$original" :type "m.room.message"
                                     :origin-server-ts 1000 :sender sender
                                     :content '((msgtype . "m.text") (body . "old"))))
         (edit (make-leman-event :id "$edit" :type "m.room.message"
                                 :origin-server-ts 5000 :sender sender
                                 :content '((msgtype . "m.text") (body . "* new")
                                            (m.new_content . ((msgtype . "m.text")
                                                              (body . "new")))
                                            (m.relates_to . ((rel_type . "m.replace")
                                                             (event_id . "$original"))))))
         (other (make-leman-event :id "$other" :type "m.room.message"
                                  :origin-server-ts 9000 :sender sender
                                  :content '((msgtype . "m.text") (body . "later"))))
         (room (make-leman-room :id "!room:example.com"
                                :timeline (list other edit original)))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (leman-room-coalesce-events nil)
         (printer (lambda (data)
                    (cond ((leman-room-sender-header-p data) (insert "HEADER\n"))
                          ((leman-event-p data) (insert (leman-event-id data) "\n"))
                          (t "")))))
    (with-temp-buffer
      (setf leman-ewoc (ewoc-create printer nil nil 'nosep))
      (leman-room--process-events (list original edit other))
      (goto-char (point-max))
      (leman-room-find-event "$original")
      (should (looking-at "\\$edit\n"))
      ;; A link to the edit itself goes there too.
      (goto-char (point-max))
      (leman-room-find-event "$edit")
      (should (looking-at "\\$edit\n")))))

(ert-deftest leman-room-find-thread-reply ()
  "A link to a thread reply opens its thread, at the reply."
  (let* ((me (make-leman-user :id "@me:x.org"))
         (sender (make-leman-user :id "@other:x.org"))
         (root (make-leman-event :id "$root" :type "m.room.message"
                                 :origin-server-ts 1000 :sender sender
                                 :content '((msgtype . "m.text") (body . "root"))))
         (reply (make-leman-event :id "$reply" :type "m.room.message"
                                  :origin-server-ts 2000 :sender sender
                                  :content '((msgtype . "m.text") (body . "the reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (later (make-leman-event :id "$later" :type "m.room.message"
                                  :origin-server-ts 3000 :sender sender
                                  :content '((msgtype . "m.text") (body . "later reply")
                                             (m.relates_to . ((rel_type . "m.thread")
                                                              (event_id . "$root"))))))
         (room (make-leman-room :id "!room:example.com" :display-name "find-thread-reply"
                                :timeline (list later reply root)))
         (session (make-leman-session :user me :events (make-hash-table :test #'equal)))
         (leman-room room)
         (leman-session session)
         (fetched nil))
    (puthash "$root" root (leman-session-events session))
    ;; Recorded as they arrived (see `leman-event-hook').
    (dolist (event (list reply later))
      (leman-room--thread-event event room session))
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                  ((symbol-function 'leman-threads-mark-read) #'ignore)
                  ((symbol-function 'leman-api)
                   (lambda (_session _endpoint &rest args)
                     (setf fetched (plist-get args :then)))))
          (with-temp-buffer
            (leman-room-find-event "$reply"))
          (with-current-buffer "*Leman Thread: find-thread-reply*"
            (should (looking-at "\n?.*\n?the reply"))
            ;; Point stays on the reply when the fetched thread is rendered.
            (funcall fetched '((chunk . [])))
            (should (looking-at "\n?.*\n?the reply"))
            (should-not leman-thread--goto-event-id)))
      (when-let ((buffer (get-buffer "*Leman Thread: find-thread-reply*")))
        (kill-buffer buffer)))))

(ert-deftest leman-room--format-thread-chip ()
  "Test that thread roots show a summary chip linking to the view."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (root (make-leman-event :id "$root"))
         (chip (progn
                 (leman-room--add-thread-event (leman-tests--thread-reply-event "$reply1" "$root") room)
                 (leman-room--add-thread-event (leman-tests--thread-reply-event "$reply2" "$root") room)
                 (leman-room--format-thread-chip root room))))
    (should (string-match-p "2 replies" chip))
    ;; No replies: no chip.
    (should (string-empty-p (leman-room--format-thread-chip
                             (make-leman-event :id "$non-root") room))))
  ;; Server-side summary is used when local events are unknown.
  (let* ((room (make-leman-room :id "!room:example.com"))
         (root (make-leman-event :id "$root2"
                                 :unsigned '((m.relations . ((m.thread . ((count . 5))))))))
         (chip (leman-room--format-thread-chip root room)))
    (should (string-match-p "5 replies" chip)))
  ;; A summary's "latest_event" is a raw event alist, not an event
  ;; struct; the chip must show its body without signaling an error.
  (let* ((room (make-leman-room :id "!room:example.com"))
         (latest-event '((type . "m.room.message")
                         (content . ((body . "Latest reply")))))
         (root (make-leman-event :id "$root3"
                                 :unsigned `((m.relations . ((m.thread . ((count . 1)
                                                                          (latest_event . ,latest-event))))))))
         (chip (leman-room--format-thread-chip root room)))
    (should (string-match-p "1 reply" chip))
    ;; The snippet is rendered as a display property; this proves the
    ;; raw "latest_event" was converted to an event struct (and its
    ;; body extracted) without signaling an error.
    (should (text-property-not-all 0 (length chip) 'display nil chip))))

(ert-deftest leman-room--format-thread-chip-snippet ()
  "The chip's snippet of the latest reply is on one line, without its quote.
Replies within a thread quote the replied-to message, with line
breaks, which broke the room buffer's layout."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (root (make-leman-event :id "$root"))
         (reply (make-leman-event
                 :id "$reply" :type "m.room.message" :origin-server-ts 2000
                 :content '((msgtype . "m.text")
                            (body . "> <vv> thread message\n> here\n\nmy\nanswer")
                            (m.relates_to . ((rel_type . "m.thread")
                                             (event_id . "$root")
                                             (m.in_reply_to . ((event_id . "$x"))))))))
         (chip (progn (leman-room--add-thread-event reply room)
                      (leman-room--format-thread-chip root room)))
         (snippet (cl-loop for i below (length chip)
                           for display = (get-text-property i 'display chip)
                           when (stringp display) return display)))
    (should (equal "my answer" (substring-no-properties snippet)))))

(ert-deftest leman-room--strip-reply-fallback ()
  "A reply's whole fallback quote is stripped, and nothing else."
  (should (equal "answer" (leman-room--strip-reply-fallback "> <vv> one\n> two\n\nanswer")))
  (should (equal "answer" (leman-room--strip-reply-fallback "> <vv> one\nanswer")))
  ;; Not a fallback (no sender): the user's own quote.
  (should (equal "> quoted\n\nanswer" (leman-room--strip-reply-fallback "> quoted\n\nanswer"))))

(ert-deftest leman-room--linkify-urls-message-links ()
  "Links to messages show as \"Message in ROOM\", as other clients send them.
Leman sends plain-text bodies, so they showed as long matrix.to URLs."
  (with-temp-buffer
    ;; Buffer-local, as in room buffers.
    (setq-local leman-session (make-leman-session
                               :rooms (list (make-leman-room :id "!room:example.com"
                                                             :display-name "the room"))))
    (let* ((url "https://matrix.to/#/%21room%3Aexample.com/$event")
           (linkified (leman-room--linkify-urls (format "see %s now" url))))
      (should (equal "see Message in the room now" (substring-no-properties linkified)))
      (should (equal url (get-text-property 4 'leman-url linkified)))
      ;; Unknown room: its ID.
      (should (equal "Message in !other:example.com"
                     (substring-no-properties
                      (leman-room--linkify-urls "https://matrix.to/#/!other:example.com/$e"))))
      ;; Other links are unchanged.
      (dolist (url '("https://example.com/page" "https://matrix.to/#/!room:example.com"
                     "https://matrix.to/#/@user:example.com"))
        (should (equal url (substring-no-properties (leman-room--linkify-urls url))))
        (should (equal url (get-text-property 0 'leman-url (leman-room--linkify-urls url))))))))

(ert-deftest leman-room--format-thread-chip-svg ()
  "Test that SVG thread chips remain strings which can be buttonized."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (root (make-leman-event :id "$root"))
         (image '(image :type svg :data "mock-svg")))
    (leman-room--add-thread-event
     (leman-tests--thread-reply-event "$reply" "$root") room)
    (cl-letf (((symbol-function 'leman-room--svg-rendering-p) (lambda (_) t))
              ((symbol-function 'svg-lib-tag) (lambda (&rest _) image)))
      (let ((chip (leman-room--format-thread-chip root room)))
        (should (stringp chip))
        ;; The chip is on its own line, after a newline and
        ;; indentation, so its display property is not at position 0.
        (should (text-property-any 0 (length chip) 'display image chip))))))

(ert-deftest leman-room--typing-footer-svg ()
  "Test that SVG typing tags are inserted through a display property."
  (let ((image '(image :type svg :data "mock-svg")))
    (cl-letf (((symbol-function 'leman-room--svg-rendering-p) (lambda (_) t))
              ((symbol-function 'svg-lib-tag) (lambda (&rest _) image)))
      (let ((footer (leman-room--typing-footer '("Ada") nil)))
        (should (stringp footer))
        (should (equal (get-text-property 0 'display footer) image))))))

(ert-deftest leman-room--format-event-undecryptable ()
  "Undecryptable encrypted events show a placeholder, not raw content."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (event (make-leman-event :id "$enc"
                                  :sender (make-leman-user :id "@other:example.com")
                                  :type "m.room.encrypted"
                                  :content '((algorithm . "m.megolm.v1.aes-sha2")
                                             (ciphertext . "secret")))))
    (let ((formatted (leman-room--format-event event room nil)))
      (should (string-match-p "unable to decrypt" formatted))
      (should-not (string-match-p "secret" formatted)))))

(ert-deftest leman-room--format-shield ()
  "Authenticity markers distinguish verified, unverified, and plaintext.
On non-graphical displays (as in these batch tests), emojis are
used, and plaintext messages get no marker."
  (let ((room (make-leman-room :id "!room:example.com")))
    (pcase-dolist (`(,shield ,expected ,face)
                   '(((none) "🛡" nil)
                     ((red "UnverifiedIdentity" "reason") "⚠️" error)
                     ((grey "UnverifiedIdentity" "reason") "⚠️" shadow)
                     (nil "" nil)))
      (let* ((event (make-leman-event :id "$msg"
                                      :type "m.room.message"
                                      :local (when shield
                                               (list (cons 'shield shield)))
                                      :content '((msgtype . "m.text")
                                                 (body . "hello"))))
             (marker (leman-room--format-shield event room)))
        (should (string-match-p (regexp-quote expected) marker))
        (when face
          (should (memq face (ensure-list (get-text-property 0 'face marker))))))))
  ;; Encrypted messages carry a marker whatever their decrypted type.
  (should (leman-room--shield-p
           (make-leman-event :id "$enc" :type "m.room.encrypted"
                             :local '((shield . (red "Code" "why"))))))
  ;; Plaintext messages of a message-like type get one; others don't.
  (should (leman-room--shield-p
           (make-leman-event :id "$msg" :type "m.room.message")))
  (should-not (leman-room--shield-p
               (make-leman-event :id "$img" :type "m.image"
                                 :content '((body . "photo"))))))

(ert-deftest leman-room--format-event-shield-leads ()
  "Warning authenticity markers are rendered at the start of the line.
With `leman-room-shield-in-headers' (the default), verified and
plaintext markers move to the sender header instead; disabling
the option restores a shield on every line."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (session (make-leman-session :user (make-leman-user :id "@other:x.org")))
         (event (make-leman-event :id "$msg"
                                  :sender (make-leman-user :id "@vv:x.org"
                                                           :displayname "Vincent")
                                  :type "m.room.message"
                                  :origin-server-ts 1694000000000
                                  :local '((shield . (none)))
                                  :content '((msgtype . "m.text")
                                             (body . "hello world"))))
         ;; A margin-less format: the shield stays as plain text, so
         ;; its position can be asserted.
         (formatted (let ((leman-room-message-format-spec "[%t] %S> %B%r%T"))
                      (leman-room--format-event event room session))))
    ;; A verified marker does not lead the line by default...
    (should-not (string-match-p "🛡" formatted))
    ;; ...but it does when `leman-room-shield-in-headers' is nil.
    (let ((leman-room-shield-in-headers nil))
      (should (< (string-match-p "🛡" (leman-room--format-event event room session))
                 (string-match-p "hello world"
                                 (leman-room--format-event event room session)))))
    ;; Warning markers still lead the line.
    (setf (alist-get 'shield (leman-event-local event)) '(red 1 "why"))
    (let ((formatted (leman-room--format-event event room session)))
      (should (< (string-match-p "⚠" formatted)
                 (string-match-p "hello world" formatted))))))

(ert-deftest leman-room--seen-indicator ()
  "The seen marker shows on the latest own message, counting the
read receipts that cover it."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (me (make-leman-user :id "@me:x.org" :displayname "Me"))
         (alice (make-leman-user :id "@alice:x.org" :displayname "Alice"))
         (bob (make-leman-user :id "@bob:x.org" :displayname "Bob"))
         (leman-session (make-leman-session :user me))
         (leman-users (make-hash-table :test #'equal))
         (mine (make-leman-event :id "$mine" :type "m.room.message" :sender me
                                 :origin-server-ts 1000))
         (other (make-leman-event :id "$other" :type "m.room.message" :sender alice
                                  :origin-server-ts 900)))
    (puthash "@me:x.org" me leman-users)
    (puthash "@alice:x.org" alice leman-users)
    (puthash "@bob:x.org" bob leman-users)
    (setf (leman-room-timeline room) (list mine other))
    ;; Alice's receipt covers my message: the marker shows.
    (puthash "@alice:x.org" (cons "$mine" 1100) (leman-room-receipts room))
    (let ((seen (leman-room--format-seen mine room leman-session)))
      (should (equal seen " ✓"))
      (should (equal (get-text-property 0 'help-echo seen) "Seen by Alice"))
      ;; And it appears in the sender header.
      (should (string-match-p "✓" (leman-room--format-sender-header mine leman-session))))
    ;; A receipt on an event not in the timeline (or older than mine)
    ;; does not count.
    (puthash "@alice:x.org" (cons "$unknown" 100) (leman-room-receipts room))
    (should-not (leman-room--format-seen mine room leman-session))
    ;; Two readers: the count is shown.
    (puthash "@alice:x.org" (cons "$mine" 1100) (leman-room-receipts room))
    (puthash "@bob:x.org" (cons "$mine" 1200) (leman-room-receipts room))
    (let ((seen (leman-room--format-seen mine room leman-session)))
      (should (equal seen " ✓2"))
      ;; The readers' order follows the receipts hash, so accept both.
      (should (member (get-text-property 0 'help-echo seen)
                      '("Seen by Alice, Bob" "Seen by Bob, Alice"))))
    ;; Only my latest message shows the marker.
    (let ((newer (make-leman-event :id "$mine-2" :type "m.room.message"
                                   :sender me :origin-server-ts 2000)))
      (push newer (leman-room-timeline room))
      ;; The receipts still point at the older message: no marker
      ;; anywhere yet.
      (should-not (leman-room--format-seen mine room leman-session))
      (should-not (leman-room--format-seen newer room leman-session))
      ;; Once Alice reads the new message, its marker shows.
      (puthash "@alice:x.org" (cons "$mine-2" 3000) (leman-room-receipts room))
      (should (string-match-p "✓" (leman-room--format-seen newer room leman-session))))
    ;; Other users' messages get no marker.
    (should-not (leman-room--format-seen other room leman-session))))

(ert-deftest leman-room--sender-header-shows-message-timestamp ()
  "A sender header shows its first message's time at the right edge."
  (let* ((sender (make-leman-user :id "@vv:x.org" :displayname "Vincent"))
         (event (make-leman-event :sender sender :origin-server-ts 1694000000000))
         (leman-room-user-avatars nil)
         (leman-room-timestamp-format "%H:%M:%S")
         (leman-room-timestamp-show-day nil)
         (leman-room (make-leman-room :id "!room:example.com"))
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (with-temp-buffer
      (leman-room--pp-thing (leman-room--make-sender-header event))
      (let ((header (buffer-string)))
        (let ((timestamp (format-time-string leman-room-timestamp-format 1694000000)))
          ;; The header starts with a newline: the breathing room
          ;; above it.  The timestamp is pushed to the right edge by
          ;; an :align-to display space.
          (should (equal (substring-no-properties header) (format "\nVincent %s" timestamp)))
          (should (equal (get-text-property 8 'display header)
                         '(space :align-to (- right 8))))
          (should (eq (get-text-property (string-match-p timestamp header) 'face header)
                      'leman-room-timestamp))))
      ;; With alignment disabled, the timestamp follows the name.
      (let ((leman-room-timestamp-align-right nil))
        (erase-buffer)
        (leman-room--pp-thing (leman-room--make-sender-header event))
        (should (equal (substring-no-properties (buffer-string))
                       (format "\nVincent  %s"
                               (format-time-string leman-room-timestamp-format
                                                   1694000000))))))))

(ert-deftest leman-room--timestamp-shows-day-when-not-today ()
  "Older events' timestamps are qualified with their day."
  (let* ((sender (make-leman-user :id "@vv:x.org" :displayname "Vincent"))
         (event (make-leman-event :sender sender :origin-server-ts 1694000000000))
         (leman-room-user-avatars nil)
         (leman-room (make-leman-room :id "!room:example.com"))
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (with-temp-buffer
      (leman-room--pp-thing (leman-room--make-sender-header event))
      (let* ((header (buffer-string))
             ;; The fixture's timestamp is neither today nor yesterday.
             (expected (concat (format-time-string "%a %d %b" 1694000000)
                               " "
                               (format-time-string leman-room-timestamp-format 1694000000))))
        (should (string-match-p (regexp-quote expected) header))
        ;; The full date is still available in the tooltip.
        (should (string-match-p (format-time-string "%Y-%m-%d %H:%M:%S" 1694000000)
                                (get-text-property (string-match-p expected header)
                                                   'help-echo header)))))))

(ert-deftest leman-room--shield-image-cache-uses-visual-parameters ()
  "Shield images are not reused across font sizes or theme colors."
  (let ((leman-room--shield-images (make-hash-table :test #'equal))
        (height 10)
        (color "green"))
    (cl-letf (((symbol-function 'window-font-height) (lambda (&rest _) height))
              ((symbol-function 'leman-room--shield-color) (lambda (&rest _) color))
              ((symbol-function 'svg-image) (lambda (&rest args) args)))
      (let ((small (leman-room--shield-image "verified")))
        (setq height 20)
        (let ((large (leman-room--shield-image "verified")))
          (should-not (eq small large))
          (should (= (plist-get (cdr small) :max-height) 9))
          (should (= (plist-get (cdr large) :max-height) 18))
          (should (eq large (leman-room--shield-image "verified")))
          (setq color "blue")
          (should-not (eq large (leman-room--shield-image "verified"))))))))

(ert-deftest leman-room--shield-color-is-hex ()
  "Shield colors are normalized to `#rrggbb'.
librsvg does not know the X11 color names theme faces return
\(e.g. \"Green1\"): such a name silently renders no stroke on the
outlined shield."
  (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "Green1")))
    (should (equal (leman-room--shield-color 'success "green") "#00ff00")))
  (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "grey70")))
    (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'"
                            (leman-room--shield-color 'shadow "gray"))))
  ;; Hex colors stay within the `#rrggbb' shape (exact value depends
  ;; on the frame's color resolution; in these batch tests it goes
  ;; through the TTY color table).
  (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "#a08979")))
    (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'"
                            (leman-room--shield-color 'success "green"))))
  ;; An unresolvable color (no frame to query) is left as is.
  (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "not-a-color"))
            ((symbol-function 'color-name-to-rgb) (lambda (&rest _) nil)))
    (should (equal (leman-room--shield-color 'shadow "gray") "not-a-color"))))

(ert-deftest leman-room--sender-margin-width ()
  "The left margin fits senders' complete display names, capped."
  (let ((leman-room-sender-in-left-margin t)
        (leman-room-left-margin-width 12)
        (leman-room-left-margin-max-width 24)
        (room (make-leman-room :id "!room:example.com")))
    ;; No members: fall back to the configured width.
    (should (= (leman-room--sender-margin-width room) 12))
    ;; A short name: the configured width is the floor.
    (puthash "@short:x.org" (make-leman-user :id "@short:x.org"
                                             :displayname "Al")
             (leman-room-members room))
    (should (= (leman-room--sender-margin-width room) 12))
    ;; A long name: widen to fit it (shield marker plus one space),
    ;; capped by `leman-room-left-margin-max-width'.
    (puthash "@long:x.org" (make-leman-user :id "@long:x.org"
                                            :displayname
                                            "Christopher Alexander III")
             (leman-room-members room))
    (should (= (leman-room--sender-margin-width room) 24))))

(ert-deftest leman-room--typing-footer ()
  "The typing footer lists the typing users, or is empty."
  (let ((room (make-leman-room :id "!room:example.com")))
    (should (string-empty-p (leman-room--typing-footer nil room)))
    (should (string-match-p "Alice" (leman-room--typing-footer '("Alice") room)))
  (should (string-match-p "Alice, Bob" (leman-room--typing-footer
                                        '("Alice" "Bob") room)))))

(ert-deftest leman-room--svg-rendering-p ()
  "SVG rendering follows the room buffer's display, not the selected frame."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (buffer (generate-new-buffer " *leman-svg-test*")))
    (unwind-protect
        (progn
          (setf (map-elt (leman-room-local room) 'buffer) buffer)
          (with-current-buffer buffer
            (setq-local leman-room--svg-enabled-p t))
          (should (leman-room--svg-rendering-p room))
          (with-current-buffer buffer
            (setq-local leman-room--svg-enabled-p nil))
          (should-not (leman-room--svg-rendering-p room)))
      (kill-buffer buffer))))

(ert-deftest leman-room--elemental-spec-clears-margins ()
  "The Elemental format shows no left or right margin."
  (let ((leman-room-left-margin-width 12)
        (leman-room-right-margin-width 8)
        (leman-room-sender-in-left-margin t)
        (leman-room-sender-headers nil)
        (leman-room-sender-in-headers nil))
    (leman-room-message-format-spec-setter 'leman-room-message-format-spec
                                           "%B%r%T" 'local)
    (should (equal leman-room-message-format-spec "%B%r%T"))
    (should (equal leman-room-left-margin-width 0))
    (should (equal leman-room-right-margin-width 0))
    (should leman-room-sender-headers)
    (should leman-room-sender-in-headers)
    (should-not leman-room-sender-in-left-margin)))

(ert-deftest leman--sessions-round-trip-device-id ()
  "The device ID round-trips through the saved sessions file.
Restoring it lets E2EE skip its whoami call."
  (let* ((leman-sessions-file (make-temp-file "leman-sessions-test-"))
         (session (make-leman-session
                   :user (make-leman-user :id "@vv:x.org" :username "vv")
                   :server (make-leman-server :name "x.org" :uri-prefix "https://x.org")
                   :token "tok"
                   :transaction-id 42
                   :device-id "ABC"))
         (leman-sessions (list (cons "@vv:x.org" session))))
    (leman--write-sessions leman-sessions)
    (let ((restored (cdr (car (leman--read-sessions)))))
      (should (equal (leman-session-device-id restored) "ABC"))
      (should (equal (leman-session-token restored) "tok"))
      (should (equal (leman-user-id (leman-session-user restored)) "@vv:x.org")))))

(ert-deftest leman--write-sessions-uses-session-directory-for-temp-file ()
  "The temporary file must share the destination filesystem for rename."
  (let* ((directory (make-temp-file "leman-sessions-dir-" 'dir))
         (leman-sessions-file (expand-file-name "sessions" directory))
         (session (make-leman-session
                   :user (make-leman-user :id "@vv:x.org" :username "vv")
                   :server (make-leman-server :name "x.org" :uri-prefix "https://x.org")
                   :token "tok"))
         (arguments nil)
         (real-make-temp-file (symbol-function #'make-temp-file)))
    (unwind-protect
        (cl-letf (((symbol-function #'make-temp-file)
                   (lambda (&rest args)
                     (setf arguments args)
                     (apply real-make-temp-file args))))
          (leman--write-sessions (list (cons "@vv:x.org" session))))
      (delete-directory directory 'recursive))
    (should (equal (file-name-directory (car arguments))
                   (file-name-as-directory directory)))
    (should (equal (nth 1 arguments) nil))
    (should (equal (nth 2 arguments) ".tmp"))
    (should-not (nth 3 arguments))))

(ert-deftest leman-room-send-file-omits-unknown-mimetype ()
  ;; A nil mimetype (unknown file extension) must be omitted from the
  ;; message content: keeping the key would encode a JSON array of the
  ;; key (AGENTS.md, the nil-overload class).
  (let* ((file (make-temp-file "leman-send-file-test." nil ".unknownext"))
         (requests nil))
    (cl-letf (((symbol-function #'yes-or-no-p) #'always)
              ((symbol-function #'leman-message) #'ignore)
              ((symbol-function #'leman-upload)
               (lambda (_session &rest args)
                 (funcall (plist-get args :then) '((content_uri . "mxc://x.org/abc")))))
              ((symbol-function #'leman-api)
               (lambda (_session _endpoint &rest args)
                 (push (plist-get args :data) requests))))
      (leman-room-send-file file "my file" (make-leman-room :id "!room:x.org")
                            (make-leman-session :transaction-id 1)))
    (let ((data (car requests)))
      (should data)
      (should (string-match-p "mxc://x.org/abc" data))
      (should-not (string-match-p "mimetype" data))
      (should (string-match-p "\"size\"" data)))))

(ert-deftest leman-room-send-file-encrypts-in-encrypted-rooms ()
  ;; In an encrypted room, the file is encrypted before upload (the
  ;; homeserver must never see the plaintext), and the event carries
  ;; the ciphertext's URL with the key/IV/hash ("file" replacing
  ;; "url", spec: "Sending encrypted attachments"), Megolm-encrypted
  ;; like any other message content.
  (let* ((original (make-temp-file "leman-plain-"))
         (uploads nil)
         (requests nil)
         (captured-content nil)
         (fake (leman-e2ee-tests--fake-agent
                (list (cons 'encrypt_file
                            (list (cons 'key "k-url-safe")
                                  (cons 'iv "iv-b64")
                                  (cons 'sha256 "hash-b64"))))))
         (session (make-leman-session :transaction-id (leman--initial-transaction-id)))
         (room (make-leman-room :id "!room:x.org"
                                :members (make-hash-table :test #'equal))))
    (setf (leman-session-e2ee session) (car fake))
    (setf (leman-room-state room)
          (list (make-leman-event :id "$enc-state" :type "m.room.encryption"
                                  :content '((algorithm . "m.megolm.v1.aes-sha2")))))
    (cl-letf (((symbol-function #'yes-or-no-p) #'always)
              ((symbol-function #'leman-message) #'ignore)
              ((symbol-function #'leman-upload)
               (lambda (_session &rest args)
                 (push (list (nth 1 (plist-get args :data))
                             (plist-get args :content-type)
                             (plist-get args :filename))
                       uploads)
                 (funcall (plist-get args :then) '((content_uri . "mxc://x.org/cipher")))))
              ((symbol-function #'leman-api)
               (lambda (_session endpoint &rest args)
                 (push (cons endpoint (plist-get args :data)) requests))))
      (let ((leman-encrypt-send-content-function
             (lambda (_session _room content)
               (push content captured-content)
               (cons (list (cons 'ciphertext "opaque")) "m.room.encrypted"))))
        (leman-room-send-file original "my file" room session)))
    ;; The ciphertext was uploaded, not the plaintext, as
    ;; application/octet-stream (a mimetype would leak the type).
    (let ((upload (car uploads)))
      (should-not (equal (car upload) original))
      (should (string-prefix-p (file-name-as-directory temporary-file-directory)
                               (car upload)))
      (should (equal (nth 1 upload) "application/octet-stream"))
      ;; The original filename must stay inside the encrypted event,
      ;; not in the media-upload query parameter.
      (should-not (nth 2 upload))
      ;; The ciphertext temp file is removed after the upload callback.
      (should-not (file-exists-p (car upload))))
    ;; The message is sent Megolm-encrypted...
    (let ((request (car requests)))
      (should (string-match-p "/send/m.room.encrypted/" (car request)))
      (should (string-match-p "opaque" (cdr request)))
      ;; ...so the file key is not visible to the homeserver.
      (should-not (string-match-p "A256CTR" (cdr request))))
    ;; The content handed to encryption has the "file" object.
    (let ((content (car captured-content)))
      (should-not (assoc "url" content))
      (let ((file (cdr (assoc "file" content))))
        (should (equal (alist-get "url" file nil nil #'string=)
                       "mxc://x.org/cipher"))
        (should (equal (alist-get "v" file nil nil #'string=) "v2"))
        (should (equal (alist-get "iv" file nil nil #'string=) "iv-b64"))
        (should (equal (alist-get "sha256"
                                  (cdr (assoc "hashes" file)) nil nil #'string=)
                       "hash-b64"))
        (let ((key (cdr (assoc "key" file))))
          (should (equal (alist-get "k" key nil nil #'string=) "k-url-safe"))
          (should (equal (alist-get "alg" key nil nil #'string=) "A256CTR"))
          (should (eq (alist-get "ext" key nil nil #'string=) t))
          (should (equal (alist-get "key_ops" key nil nil #'string=)
                         '("encrypt" "decrypt"))))))))

(ert-deftest leman-room-send-file-fails-closed-without-agent ()
  ;; An encrypted room never receives a plaintext upload: with no
  ;; agent, sending a file must signal before anything is uploaded.
  (let* ((original (make-temp-file "leman-plain-"))
         (upload-called nil)
         (room (make-leman-room :id "!room:x.org"
                                :members (make-hash-table :test #'equal))))
    (setf (leman-room-state room)
          (list (make-leman-event :id "$enc" :type "m.room.encryption"
                                  :content '((algorithm . "m.megolm.v1.aes-sha2")))))
    (cl-letf (((symbol-function #'yes-or-no-p) #'always)
              ((symbol-function #'leman-upload)
               (lambda (&rest _) (setf upload-called t))))
      (let ((leman-encrypt-send-content-function #'leman-e2ee--encrypt-content))
        (should-error (leman-room-send-file original "my file" room
                                            (make-leman-session :transaction-id 1))
                      :type 'leman-e2ee-error)))
    (should-not upload-called)))

(ert-deftest leman-room-download-file-decrypts-encrypted-attachments ()
  ;; An encrypted attachment's blob is ciphertext: it is downloaded,
  ;; hash-verified, and decrypted with the agent before being written
  ;; to the destination.
  (let* ((leman-session (make-leman-session
                         :server (make-leman-server :name "x.org" :uri-prefix "https://x.org")))
         (dir (make-temp-file "leman-download-test-" t))
         (destination (expand-file-name "file.bin" dir))
         (downloaded nil)
         (decrypt-calls nil)
         (fake (leman-e2ee-tests--fake-agent
                (list (cons 'decrypt_file nil)))))
    (setf (leman-session-e2ee leman-session) (car fake))
    (let ((event (make-leman-event :id "$f" :type "m.room.message"
                                   :content (list 'msgtype "m.file"
                                                  'body "file.bin"
                                                  'file (list '(url . "mxc://x.org/enc")
                                                              '(v . "v2")
                                                              '(key . ((k . "k") (alg . "A256CTR")
                                                                       (kty . "oct") (ext . t)
                                                                       (key_ops . ("encrypt" "decrypt"))))
                                                              '(iv . "iv")
                                                              '(hashes . ((sha256 . "hash"))))))))
      (cl-letf (((symbol-function #'leman--media-request)
                 (lambda (_url _session &rest args)
                   (setf downloaded (nth 1 (plist-get args :as)))
                   ;; The "download" writes the ciphertext blob.
                   (write-region "" nil (nth 1 (plist-get args :as)))
                   (funcall (plist-get args :then))))
                ((symbol-function #'leman-e2ee-decrypt-file)
                 (lambda (_agent input output key iv sha256)
                   (push (list input output key iv sha256) decrypt-calls)
                   (setf downloaded nil)
                   ;; The "decryption" writes the plaintext.
                   (write-region "" nil output))))
        (leman-room-download-file event destination)))
    ;; The ciphertext went to a temp file, which was decrypted to the
    ;; destination and removed.
    (let ((call (car decrypt-calls)))
      (should (string-prefix-p (file-name-as-directory temporary-file-directory)
                               (nth 0 call)))
      (should (equal (nth 1 call) destination))
      (should (equal (nth 2 call) "k"))
      (should (equal (nth 3 call) "iv"))
      (should (equal (nth 4 call) "hash"))
      (should-not (file-exists-p (nth 0 call))))
    (should-not downloaded)))

(ert-deftest leman-room-download-file-sanitizes-remote-filename ()
  ;; Remote senders control the attachment filename: a crafted name
  ;; must not escape the download directory.
  (let* ((leman-session (make-leman-session
                         :server (make-leman-server :name "x.org" :uri-prefix "https://x.org")))
         (dir (make-temp-file "leman-download-test-" t))
         (downloaded nil))
    (cl-letf (((symbol-function #'leman--media-request)
               (lambda (_url _session &rest args)
                 (setf downloaded (nth 1 (plist-get args :as))))))
      (dolist (name '("../../.bashrc" "sub/../../evil.txt" ".." "."))
        (let ((event (make-leman-event :id "$f" :type "m.room.message"
                                       :content (list 'msgtype "m.file"
                                                      'url "mxc://x.org/abc"
                                                      'filename name
                                                      'body "whatever"))))
          (setf downloaded nil)
          (leman-room-download-file event dir)
          (should downloaded)
          (should (equal (file-name-directory
                          (directory-file-name downloaded))
                         (file-name-as-directory
                          (directory-file-name dir)))))))))

(ert-deftest leman-ignore-user-sends-empty-object-values ()
  ;; The spec requires each ignored user's value to be an empty
  ;; object; elisp's nil would encode as null (AGENTS.md), so the
  ;; body is built by hand and sent verbatim.
  ;; NOTE: Session account-data holds raw decoded events (sync
  ;; responses), not event structs; empty map values decode to nil
  ;; cdrs (e.g. IGNORED = ((@bad:x.org))).
  (let* ((ignored-alist (list (cons '@bad:x.org nil)))
         (content-alist (list (cons 'ignored_users ignored-alist)))
         (session (make-leman-session
                   :user (make-leman-user :id "@me:x.org")
                   :server (make-leman-server :name "x.org" :uri-prefix "https://x.org")
                   :account-data
                   (list (list (cons 'type "m.ignored_user_list")
                               (cons 'content content-alist)))))
         (requests nil))
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session _endpoint &rest args)
                 (push (plist-get args :data) requests))))
      (leman-ignore-user "@other:x.org" session)
      (should (equal (car requests)
                     "{\"ignored_users\":{\"@other:x.org\":{},\"@bad:x.org\":{}}}"))
      ;; Unignoring removes the entry without corrupting the rest.
      (leman-ignore-user "@other:x.org" session 'unignore)
      (should (equal (car requests)
                     "{\"ignored_users\":{\"@bad:x.org\":{}}}")))))

(ert-deftest leman-room--avatar-content-type ()
  "Avatar media types are detected from the image's magic bytes."
  (should (equal (leman-room--avatar-content-type "\x89PNG\r\n\x1a\nrest") "image/png"))
  (should (equal (leman-room--avatar-content-type "\xFF\xD8\xFFjunk") "image/jpeg"))
  (should (equal (leman-room--avatar-content-type "GIF89ajunk") "image/gif"))
  (should (equal (leman-room--avatar-content-type
                  (concat "RIFF1234WEBPjunk")) "image/webp"))
  (should-not (leman-room--avatar-content-type "not an image")))

(ert-deftest leman-room--crop-avatar ()
  "Avatars are displayed as circular images holding the data."
  (let* ((data "\x89PNG\r\n\x1a\npixels")
         (image (cdr (leman-room--crop-avatar data "image/png" 27)))
         (svg (plist-get image :data)))
    (should-not (plist-get image :height))
    (should (string-prefix-p "<svg" svg))
    (should (string-match-p "clip-path=\"url(#c)\"" svg))
    (should (string-match-p "preserveAspectRatio=\"xMidYMid slice\"" svg))
    (should (string-match-p (regexp-quote
                             (base64-encode-string data :nolinebreak))
                            svg))
    ;; Sized in ems, it scales with the text.
    (should (equal (plist-get (cdr (leman-room--crop-avatar data "image/png" 96 2.5))
                              :height)
                   '(2.5 . em)))))

(ert-deftest leman-room--user-avatar ()
  "User avatars are fetched once, shown once available, never re-fetched.
While a fetch is in flight, re-renders must not amplify it into
duplicate requests (as in `leman-room--fetch-html-image')."
  (let* ((leman-room-user-avatars t)
         (leman-room--fetching-user-avatars (make-hash-table :test #'equal))
         (leman-room--user-avatar-images (make-hash-table :test #'equal))
         (fetches 0)
         (callbacks nil)
         (urls nil)
         (arrived nil)
         (user (make-leman-user :id "@vv:x.org"
                                :avatar-url "mxc://x.org/avatar"))
         (session (make-leman-session
                   :user (make-leman-user :id "@me:x.org")
                   :server (make-leman-server :name "x.org"
                                              :uri-prefix "https://x.org")
                   :token "secret")))
    (cl-letf (((symbol-function #'plz-run) #'ignore)
              ((symbol-function #'plz-queue)
               (lambda (_queue _method url &rest args)
                 (cl-incf fetches)
                 (push url urls)
                 (push (cons (plist-get args :then) (plist-get args :else))
                       callbacks)
                 nil))
              ((symbol-function #'leman-room--avatar-arrived)
               (lambda (user-id) (push user-id arrived))))
      ;; No data yet: a blank placeholder of the avatar's size is
      ;; shown (the avatar plus its trailing space), and a fetch is
      ;; queued.
      (let ((avatar (leman-room--user-avatar user session)))
        (should (equal avatar "  "))
        (should (eq (car-safe (get-text-property 0 'display avatar)) 'space)))
      (should (= fetches 1))
      ;; A thumbnail cropped by the server is requested.
      (should (string-match-p "/media/thumbnail/x.org/avatar\\?.*method=crop"
                              (car urls)))
      ;; Re-rendering while the fetch is in flight does not re-fetch.
      (should (equal (leman-room--user-avatar user session)
                     (leman-room--user-avatar-placeholder)))
      (should (= fetches 1))
      ;; When the data arrives, it is stored on the user and displayed.
      (funcall (caar callbacks) "\x89PNG\r\n\x1a\npixels")
      (should (equal (leman-user-avatar user) "\x89PNG\r\n\x1a\npixels"))
      ;; Room buffers are told, to re-render only this user's nodes.
      (should (equal arrived '("@vv:x.org")))
      (let ((avatar (leman-room--user-avatar user session)))
        (should-not (equal avatar ""))
        (should (string-match-p "<svg" (plist-get (cdr (get-text-property
                                                   0 'display avatar))
                                                  :data)))
        ;; Clicking it shows the user's avatar at full size.
        (should (eq (get-text-property 0 'leman-user avatar) user))
        (should (eq (get-text-property 0 'keymap avatar) leman-room-user-avatar-map)))
      ;; A failed thumbnail request falls back to the original.
      (funcall (cdar callbacks) 'error)
      (should (= fetches 2))
      (should (string-match-p "/media/download/x.org/avatar\\'" (car urls)))
      ;; When that fails too, the avatar is marked unavailable: no
      ;; more fetches for this user this session, and a placeholder
      ;; is shown.
      (funcall (cdar callbacks) 'error)
      (should (equal (leman-user-avatar user) ""))
      (let ((avatar (leman-room--user-avatar user session)))
        (should (equal avatar "  "))
        (should (eq (car-safe (get-text-property 0 'display avatar)) 'space)))
      (should (= fetches 2)))))

(ert-deftest leman-room-user-avatar-show ()
  "Clicking an avatar downloads the original and shows it."
  (let* ((leman-room-user-avatars t)
         (leman-room--user-avatar-images (make-hash-table :test #'equal))
         (user (make-leman-user :id "@vv:x.org"
                                :avatar-url "mxc://x.org/avatar"
                                :avatar "\x89PNG\r\n\x1a\npixels"))
         (requested nil)
         (shown nil))
    (cl-letf (((symbol-function #'leman--media-request)
               (lambda (mxc _session &rest args)
                 ;; The original, not a thumbnail.
                 (should-not (plist-get args :thumbnail))
                 (setf requested mxc)
                 (funcall (plist-get args :then) "full")))
              ((symbol-function #'create-image)
               (lambda (data &rest _) (list 'image :data data)))
              ((symbol-function #'leman-room--pop-to-image-buffer)
               (lambda (name image) (setf shown (list name image)))))
      (with-temp-buffer
        (setq-local leman-session nil)
        (insert (leman-room--user-avatar-image user))
        (goto-char (point-min))
        (leman-room-user-avatar-show)
        (should (equal requested "mxc://x.org/avatar"))
        (should (equal shown '("*Leman avatar: @vv:x.org*" (image :data "full"))))
        ;; Elsewhere, there is no avatar to show.
        (goto-char (point-max))
        (should-error (leman-room-user-avatar-show) :type 'user-error)))))

(ert-deftest leman-room--user-avatar-disabled ()
  "When user avatars are disabled, nothing is displayed or fetched."
  (let ((leman-room-user-avatars nil)
        (leman-room--fetching-user-avatars (make-hash-table :test #'equal))
        (fetches 0)
        (user (make-leman-user :id "@vv:x.org"
                               :avatar-url "mxc://x.org/avatar")))
    (cl-letf (((symbol-function #'plz-run) #'ignore)
              ((symbol-function #'plz-queue)
               (lambda (_queue &rest _args)
                 (cl-incf fetches) nil)))
      (should (equal (leman-room--user-avatar user nil) ""))
      (should (= fetches 0)))))

(ert-deftest leman-room--avatar-gutter-indent ()
  "With sender headers and avatars, message bodies are indented
past the avatar so nothing appears below it; the indent is not
applied when the sender is shown inline, margins are used, or
avatars are disabled."
  (let* ((room (make-leman-room :id "!room:example.com"))
         (leman-room room)
         (leman-session (make-leman-session :user (make-leman-user :id "@me:x.org")))
         (event (make-leman-event :id "$e" :type "m.room.message"
                                  :sender (make-leman-user :id "@other:x.org")
                                  :origin-server-ts 1694000000000
                                  :content '((msgtype . "m.text")
                                             (body . "hello world")))))
    (cl-letf (((symbol-function #'display-images-p) (lambda (&optional _) t)))
      (let ((leman-room-sender-headers t)
            (leman-room-sender-in-headers t)
            (leman-room-user-avatars t))
        ;; Header-style layout: both line and wrap prefixes indent by
        ;; the avatar's width (2 font heights) plus the space
        ;; following it, in font units, to scale with the text.
        (let ((body (leman-room--format-message-body event leman-session)))
          (should (equal body "hello world"))
          (dolist (property '(line-prefix wrap-prefix))
            (let ((prefix (get-text-property 0 property body)))
              (should (equal prefix " "))
              (should (equal (get-text-property 0 'display prefix)
                             '(space :width (+ (2.0 . height) width)))))))
        ;; An inline sender disables the indent.
        (let ((leman-room--format-spec-active "%S> %B"))
          (let ((body (leman-room--format-message-body event leman-session)))
            (should-not (get-text-property 0 'line-prefix body))
            (should (equal (get-text-property 0 'wrap-prefix body)
                           leman-room-body-wrap-prefix))))
        ;; A left margin disables the indent.
        (let ((leman-room--format-spec-active "%L%B"))
          (let ((body (leman-room--format-message-body event leman-session)))
            (should-not (get-text-property 0 'line-prefix body))
            (should (equal (get-text-property 0 'wrap-prefix body)
                           leman-room-body-wrap-prefix)))))
      ;; Avatars disabled: no indent, only the plain wrap-prefix.
      (let ((leman-room-sender-headers t)
            (leman-room-sender-in-headers t)
            (leman-room-user-avatars nil))
        (let ((body (leman-room--format-message-body event leman-session)))
          (should-not (get-text-property 0 'line-prefix body))
          (should (equal (get-text-property 0 'wrap-prefix body)
                         leman-room-body-wrap-prefix)))))))

(ert-deftest leman-room--member-event-updates-avatar-url ()
  "Member events keep the user's avatar URL current.
A changed avatar URL invalidates the cached avatar image so the
new one is fetched."
  (let ((leman-users (make-hash-table :test #'equal))
        (leman-event-handlers nil))
    (load "leman.el" nil t)
    (let ((user (make-leman-user :id "@vv:x.org"
                                 :avatar-url "mxc://x.org/old")))
      (puthash "@vv:x.org" user leman-users)
      ;; A member event with a new avatar URL updates the user.
      (funcall (alist-get "m.room.member" leman-event-handlers
                          nil nil #'equal)
               (make-leman-event :id "$m1" :type "m.room.member"
                                 :state-key "@vv:x.org"
                                 :content '((avatar_url . "mxc://x.org/new")))
               (make-leman-room :id "!room:x.org")
               (make-leman-session :user (make-leman-user :id "@me:x.org")))
      (should (equal (leman-user-avatar-url user) "mxc://x.org/new"))
      (should-not (leman-user-avatar user))
      ;; The same avatar URL again: no invalidation.
      (setf (leman-user-avatar user) "cached")
      (funcall (alist-get "m.room.member" leman-event-handlers
                          nil nil #'equal)
               (make-leman-event :id "$m2" :type "m.room.member"
                                 :state-key "@vv:x.org"
                                 :content '((avatar_url . "mxc://x.org/new")))
               (make-leman-room :id "!room:x.org")
               (make-leman-session :user (make-leman-user :id "@me:x.org")))
      (should (equal (leman-user-avatar user) "cached")))))

(ert-deftest leman-room--animation-tick ()
  "Only visible animated images advance, and stale ones are dropped."
  (let ((visible (list 'image :type 'gif :data "a"))
        (hidden (list 'image :type 'gif :data "b"))
        (redisplays 0)
        (leman-room-animate-message-images t)
        (leman-room--animation-timer nil))
    (with-temp-buffer
      (insert (propertize " " 'display visible) "\n"
              (propertize " " 'display hidden))
      (let ((buffer (current-buffer)))
        ;; Both started 0.25 s ago, with 0.1 s frames.
        (setf leman-room--animations
              (list (list visible (copy-marker 1) 99.75 10 0.1)
                    (list hidden (copy-marker 3) 99.75 10 0.1)))
        ;; A window shows only the first line.
        (cl-letf (((symbol-function #'get-buffer-window-list)
                   (lambda (b &rest _) (when (eq b buffer) '(window))))
                  ((symbol-function #'window-start) (lambda (_) 1))
                  ((symbol-function #'window-end) (lambda (_) 2))
                  ((symbol-function #'float-time) (lambda (&rest _) 100.0))
                  ((symbol-function #'input-pending-p) #'ignore)
                  ((symbol-function #'force-window-update)
                   (lambda (_) (cl-incf redisplays))))
          (leman-room--animation-tick)
          (should (eql (image-property visible :index) 2))
          (should-not (image-property hidden :index))
          (should (= redisplays 1))
          ;; The visible image is replaced (e.g. its event re-rendered):
          ;; its animation is dropped.
          (let ((inhibit-read-only t))
            (put-text-property 1 2 'display (list 'image :type 'gif :data "a")))
          (leman-room--animation-tick)
          (should (equal (mapcar #'car leman-room--animations) (list hidden)))
          ;; Disabling animations drops them all.
          (let ((leman-room-animate-message-images nil))
            (leman-room--animation-tick))
          (should-not leman-room--animations))))))

(ert-deftest leman-room--pp-line-extends-last-line ()
  "The newline ending an event takes its last line's extending faces."
  (let ((leman-room-animate-message-images nil)
        (separator (propertize " " 'display '(space :ascent 75)
                               'leman-room-event-separator t)))
    (with-temp-buffer
      ;; A message ending with a code block: the separator and the
      ;; newline get the block's face, but not the other faces.
      (cl-letf (((symbol-function 'leman-room--format-event)
                 (lambda (&rest _)
                   (concat (propertize "code\nlast" 'face
                                       '(fixed-pitch leman-room-code-block))
                           separator))))
        (leman-room--pp-line (make-leman-event)))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "code\nlast \n"))
      (should (equal (get-text-property (- (point-max) 2) 'face)
                     '(leman-room-code-block)))
      (should (equal (get-text-property (1- (point-max)) 'face)
                     '(leman-room-code-block)))
      ;; A plain message: no face on the newline.
      (erase-buffer)
      (cl-letf (((symbol-function 'leman-room--format-event)
                 (lambda (&rest _) (concat "plain" separator))))
        (leman-room--pp-line (make-leman-event)))
      (should (equal (buffer-string) (concat "plain" separator "\n")))
      (should-not (get-text-property (1- (point-max)) 'face)))))

(ert-deftest leman--media-request-thumbnail ()
  "Thumbnails are requested from the thumbnail endpoint, falling
back to the media itself when the server can't provide one."
  (let ((session (make-leman-session :user (make-leman-user :id "@me:x.org")))
        (requests nil)
        (then (lambda (_data))))
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session endpoint &rest args)
                 (push (list endpoint (plist-get args :params)
                             (plist-get args :then) (plist-get args :else))
                       requests))))
      (leman--media-request "mxc://x.org/media" session
        :then then :else #'ignore :thumbnail '(400 300 "scale"))
      (pcase-let ((`(,endpoint ,params ,request-then ,_) (car requests)))
        (should (equal endpoint "media/thumbnail/x.org/media"))
        (should (equal params '(("width" "400") ("height" "300")
                                ("method" "scale"))))
        (should (eq request-then then)))
      ;; The thumbnail request fails: the media itself is requested.
      (funcall (nth 3 (car requests)) 'error)
      (should (= (length requests) 2))
      (pcase-let ((`(,endpoint ,params ,request-then ,request-else) (car requests)))
        (should (equal endpoint "media/download/x.org/media"))
        (should-not params)
        (should (eq request-then then))
        (should (eq request-else #'ignore)))
      ;; Unless the session was revoked: then ELSE is called.
      (let ((leman--revoked-sessions (make-hash-table :weakness 'key :test #'eq))
            (failed nil))
        (setf requests nil)
        (leman--media-request "mxc://x.org/media" session
          :then then :else (lambda (_) (setf failed t))
          :thumbnail '(400 300 "scale"))
        (puthash session t leman--revoked-sessions)
        (funcall (nth 3 (car requests)) 'error)
        (should failed)
        (should (= (length requests) 1))))))

(ert-deftest leman-room--image-thumbnail ()
  "Thumbnails cover the display size, capped at 800x600, except for
images that may be animated or already fit."
  (cl-flet ((event (info)
              (make-leman-event :content `((msgtype . "m.image")
                                           (url . "mxc://x.org/full")
                                           (info . ,info)))))
    (cl-letf (((symbol-function #'leman-room--image-max-sizes)
               (lambda (_window) '(200 . 1500))))
      (let ((leman-room nil))
        (should (equal (leman-room--image-thumbnail
                        (event '((mimetype . "image/png") (w . 2218) (h . 2072))))
                       '(800 200 "scale")))
        ;; Without info, the server decides.
        (should (equal (leman-room--image-thumbnail (event nil))
                       '(800 200 "scale")))
        ;; GIFs may be animated: servers may return a still frame.
        (should-not (leman-room--image-thumbnail
                     (event '((mimetype . "image/gif") (w . 2000) (h . 2000)))))
        ;; Already small enough.
        (should-not (leman-room--image-thumbnail
                     (event '((mimetype . "image/png") (w . 100) (h . 80)))))))))

(ert-deftest leman-room--image-download-thumbnails ()
  "Image downloads request a thumbnail unless FULL, and record it."
  (let ((requests nil)
        (session (make-leman-session :user (make-leman-user :id "@me:x.org"))))
    (cl-letf (((symbol-function #'leman--media-request)
               (lambda (mxc _session &rest args)
                 (push (list mxc (plist-get args :thumbnail)) requests)))
              ((symbol-function #'leman-room--image-thumbnail)
               (lambda (_event) '(800 200 "scale"))))
      ;; No thumbnail in the event: a server thumbnail is requested.
      (let ((event (make-leman-event
                    :content '((url . "mxc://x.org/full")
                               (info . ((mimetype . "image/png")))))))
        (leman-room--image-download event session)
        (should (equal (car requests) '("mxc://x.org/full" (800 200 "scale"))))
        (should (map-elt (leman-event-local event) 'image-thumbnail))
        ;; FULL: the original, and the flag is kept (the room still
        ;; shows the thumbnail).
        (leman-room--image-download event session :full t)
        (should (equal (car requests) '("mxc://x.org/full" nil)))
        (should (map-elt (leman-event-local event) 'image-thumbnail)))
      ;; The event's own thumbnail is preferred.
      (let ((event (make-leman-event
                    :content '((url . "mxc://x.org/full")
                               (info . ((thumbnail_url . "mxc://x.org/thumb")))))))
        (leman-room--image-download event session)
        (should (equal (car requests) '("mxc://x.org/thumb" nil)))
        (should (map-elt (leman-event-local event) 'image-thumbnail))))))

(ert-deftest leman-room--animate-images-probes-only-animatable-types ()
  "Only GIF and WebP images are decoded to count their frames."
  (let ((leman-room-animate-message-images t)
        (png (list 'image :type 'png :data "\x89PNG\r\n\x1a\nrest"))
        (gif (list 'image :type 'gif :data "GIF89a rest"))
        (probed nil))
    (should-not (leman-room--animatable-type-p png))
    (should (leman-room--animatable-type-p gif))
    (with-temp-buffer
      (insert (propertize " " 'display png) (propertize " " 'display gif))
      (cl-letf (((symbol-function #'image-multi-frame-p)
                 (lambda (image) (push image probed) nil)))
        (leman-room--animate-images (point-min) (point-max)))
      (should (equal probed (list gif))))))

(ert-deftest leman-room--arrived-avatars ()
  "Arrived avatars are coalesced, and only their users' nodes are
re-rendered."
  (let* ((alice (make-leman-user :id "@alice:x.org"))
         (bob (make-leman-user :id "@bob:x.org"))
         (alice-event (make-leman-event :id "$a" :sender alice))
         (bob-event (make-leman-event :id "$b" :sender bob))
         (leman-room--arrived-avatar-user-ids nil)
         (leman-room--arrived-avatars-timer nil)
         (invalidated nil))
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'leman-room-mode)
          (setq-local leman-ewoc (ewoc-create #'ignore nil nil 'nosep))
          (dolist (data (list (leman-room--make-sender-header alice-event)
                              alice-event
                              (leman-room--make-sender-header bob-event)
                              bob-event
                              alice))
            (ewoc-enter-last leman-ewoc data))
          ;; Two arrivals: one pending update.
          (leman-room--avatar-arrived "@alice:x.org")
          (let ((timer leman-room--arrived-avatars-timer))
            (should (timerp timer))
            (leman-room--avatar-arrived "@alice:x.org")
            (should (eq timer leman-room--arrived-avatars-timer)))
          (cl-letf (((symbol-function #'ewoc-invalidate)
                     (lambda (_ewoc &rest nodes)
                       (setf invalidated (mapcar #'ewoc-data nodes)))))
            (leman-room--update-arrived-avatars))
          ;; Alice's header and user node only.
          (should (= (length invalidated) 2))
          (should (cl-every (lambda (data)
                              (or (eq data alice)
                                  (and (leman-room-sender-header-p data)
                                       (eq (leman-room-sender-header-event data)
                                           alice-event))))
                            invalidated))
          (should-not leman-room--arrived-avatar-user-ids)
          (should-not leman-room--arrived-avatars-timer))
      (when (timerp leman-room--arrived-avatars-timer)
        (cancel-timer leman-room--arrived-avatars-timer)))))

(ert-deftest leman-membership-notifications-p ()
  (cl-flet ((session-with (rule)
              (make-leman-session
               :account-data
               `(((type . "m.push_rules")
                  (content (global (override . [,rule]))))))))
    (should (leman-membership-notifications-p
             (session-with '((rule_id . ".m.rule.member_event") (enabled . t)
                             (actions . ["notify" ((set_tweak . "highlight")
                                                   (value . :json-false))])))))
    (should-not (leman-membership-notifications-p
                 (session-with '((rule_id . ".m.rule.member_event") (enabled . t)
                                 (actions . [])))))
    (should-not (leman-membership-notifications-p
                 (session-with '((rule_id . ".m.rule.member_event") (enabled . :json-false)
                                 (actions . ["notify"])))))
    (should-not (leman-membership-notifications-p (make-leman-session)))))

(ert-deftest leman-set-membership-notifications ()
  ;; Sets the rule's actions, then enables it.
  (let ((requests nil))
    (cl-letf (((symbol-function #'leman-api)
               (lambda (_session endpoint &rest args)
                 (push (list endpoint (plist-get args :method)
                             (json-read-from-string (plist-get args :data)))
                       requests)
                 (when-let ((then (plist-get args :then)))
                   (funcall then nil))))
              ((symbol-function #'message) #'ignore))
      (leman-set-membership-notifications nil (make-leman-session)))
    (should (equal (reverse requests)
                   '(("pushrules/global/override/.m.rule.member_event/actions" put
                      ((actions . [])))
                     ("pushrules/global/override/.m.rule.member_event/enabled" put
                      ((enabled . t))))))))

(provide 'leman-tests)

;;; leman-tests.el ends here
