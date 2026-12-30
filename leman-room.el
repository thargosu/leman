;;; leman-room.el --- Leman room buffers             -*- lexical-binding: t; -*-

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

;; This library implements buffers displaying events in a room.

;; EWOC is a great library.  If I had known about it and learned it
;; sooner, it would have saved me a lot of time in other projects.
;; I'm glad I decided to try it for this one.

;;; Code:

;;;; Debugging

;; NOTE: Uncomment this form and `emacs-lisp-byte-compile-and-load' the file to enable
;; `leman-debug' messages.  This is commented out by default because, even though the
;; messages are only displayed when `warning-minimum-log-level' is `:debug' at runtime, if
;; that is so at expansion time, the expanded macro calls format the message and check the
;; log level at runtime, which is not zero-cost.

;; (eval-and-compile
;;   (setq-local warning-minimum-log-level nil)
;;   (setq-local warning-minimum-log-level :debug))

;;;; Requirements

(require 'color)
(require 'ewoc)
(require 'mailcap)
(require 'shr)
(require 'subr-x)
(require 'svg-lib)
(require 'mwheel)
(require 'dnd)
(require 'url-cache)

(require 'leman-api)
(require 'leman-lib)
(require 'leman-macros)
(require 'leman-structs)
(require 'leman-threads)

;;;; Structs

(cl-defstruct leman-room-membership-events
  "Struct grouping membership events.
After adding events, use `leman-room-membership-events--update'
to sort events and update other slots."
  (events nil :documentation "Membership events, latest first.")
  (earliest-ts nil :documentation "Timestamp of earliest event.")
  (latest-ts nil :documentation "Timestamp of latest event."))

(defun leman-room-membership-events--update (struct)
  "Return STRUCT having sorted its events and updated its slots."
  ;; Like the room timeline slot, events are sorted latest-first.  We also deduplicate
  ;; them , because it seems that we can end up with multiple copies of a membership event
  ;; (e.g. when loading old messages).
  (setf (leman-room-membership-events-events struct) (cl-delete-duplicates (leman-room-membership-events-events struct)
                                                                           :key #'leman-event-id :test #'equal)
        (leman-room-membership-events-events struct) (cl-sort (leman-room-membership-events-events struct) #'>
                                                              :key #'leman-event-origin-server-ts)
        (leman-room-membership-events-earliest-ts struct) (leman-event-origin-server-ts
                                                           (car (last (leman-room-membership-events-events struct))))
        (leman-room-membership-events-latest-ts struct) (leman-event-origin-server-ts
                                                         (car (leman-room-membership-events-events struct))))
  struct)

;;;; Variables

(defvar-local leman-ewoc nil
  "EWOC for Leman room buffers.")

(cl-defstruct (leman-room-sender-header
               (:constructor leman-room--make-sender-header (event)))
  "A sender header for EVENT in a room timeline."
  event)

(defvar-local leman-room nil
  "Leman room for current buffer.")

(defvar-local leman-session nil
  "Leman session for current buffer.")

(defvar-local leman-room--svg-enabled-p nil
  "Whether this room buffer is currently rendered with SVG images.
This is set when the buffer is displayed, because image support is a
property of that frame, not of Emacs as a whole.")

;; TODO: Convert some of these buffer-local variables into keys in one buffer-local map variable.

(defvar leman-room--defer-day-separators nil
  "Non-nil while day dividers are to be updated once, afterward.
Bound when inserting a batch of events, so that
`leman-room--insert-event' does not rescan the buffer for each.")

(defvar-local leman-room-retro-loading nil
  "Non-nil when earlier messages are being loaded.
Used to avoid overlapping requests.")

(defvar-local leman-room--prefetch-timer nil
  "Timer to check whether to load earlier messages, or nil.
See `leman-room-retro-prefetch'.")

(defvar-local leman-room-editing-event nil
  "When non-nil, the user is editing this event.
Used by `leman-room-send-message'.")

(defvar-local leman-room-replying-to-event nil
  "When non-nil, the user is replying to this event.
Used by `leman-room-send-message'.")

(defvar-local leman-room-replying-to-overlay nil
  "Used by `leman-room-write-reply'.")

(defvar-local leman-room-read-receipt-request nil
  "Maps event ID to request updating read receipt to that event.
An alist of one entry.")

(defvar leman-room-read-string-setup-hook nil
  "Normal hook run by `leman-room-read-string' after switching to minibuffer.
Should be used to, e.g. propagate variables to the minibuffer.")

(defvar leman-room-compose-hook nil
  "Hook run in compose buffers when created.
Used to, e.g. call `leman-room-compose-org'.")

(declare-function leman-room-list "leman-room-list")
(declare-function leman-view-space "leman-directory")
(declare-function leman-notify-switch-to-mentions-buffer "leman-notify")
(declare-function leman-notify-switch-to-notifications-buffer "leman-notify")
(declare-function leman--update-unread-indicator "leman")
(declare-function leman--make-event "leman")
(declare-function leman-e2ee-encrypt-file "leman-e2ee")
(declare-function leman-e2ee-decrypt-file "leman-e2ee")
(declare-function leman-e2ee--decrypt-event-struct "leman")
(declare-function leman-e2ee--retry-decryption "leman")

(defvar leman-room-mode-self-insert-keymap (make-sparse-keymap)
  "The `leman-room-mode' keymap under `leman-room-self-insert-mode'.

Set as the parent keymap of `leman-room-mode-effective-keymap'
when `leman-room-self-insert-mode' is enabled.

This keymap is derived from the `leman-room-self-insert-chars'
and `leman-room-self-insert-commands' user options, along with
`leman-room-mode-map-prefix-key' which provides access to the
full `leman-room-mode-map'.  (Non-conflicting key bindings from
`leman-room-mode-map' are also available directly).

This keymap is generated when `leman-room-self-insert-mode' is
enabled, and after customizing any of the above options when the
minor mode is enabled.

The hook `leman-room-mode-self-insert-keymap-update-hook' runs
after generating this keymap.

Note: Emacs bug#66792 may cause `describe-keymap' to include
unreachable key bindings from the parent `leman-room-mode-map' in
its help output.  This problem affects only the help, and we work
around it for the `leman-room-mode' help; but when viewing the
keymap directly the issue may be visible.")

(defvar leman-room-mode-map
  (let ((map (make-sparse-keymap))
        (prefixes '(("M-g" . "group:switching")
                    ("s" . "group:messages")
                    ("u" . "group:users")
                    ("r" . "group:room")
                    ("R" . "group:membership"))))
    ;; Use symbols for prefix maps so that `which-key' can display their names.
    (dolist (prefix prefixes)
      (let ((cmd (define-prefix-command (make-symbol (cdr prefix)))))
        (define-key map (kbd (car prefix)) cmd)))

    ;; Menu
    (define-key map (kbd "?") #'leman-room-transient)

    ;; Movement
    (define-key map (kbd "n") #'leman-room-goto-next)
    (define-key map (kbd "N") #'end-of-buffer)
    (define-key map (kbd "p") #'leman-room-goto-prev)
    (define-key map (kbd "SPC") #'leman-room-scroll-up-mark-read)
    (define-key map (kbd "S-SPC") #'leman-room-scroll-down-command)
    (define-key map (kbd "M-g M-p") #'leman-room-goto-fully-read-marker)
    (define-key map (kbd "m") #'leman-room-mark-read)
    (define-key map [remap scroll-down-command] #'leman-room-scroll-down-command)
    (define-key map [remap mwheel-scroll] #'leman-room-mwheel-scroll)
    (define-key map (kbd "<tab>") #'forward-button)
    (define-key map (kbd "<backtab>") #'backward-button)

    ;; Switching
    (define-key map (kbd "M-g M-l") #'leman-room-list)
    (define-key map (kbd "M-g M-r") #'leman-view-room)
    (define-key map (kbd "M-g M-m") #'leman-notify-switch-to-mentions-buffer)
    (define-key map (kbd "M-g M-n") #'leman-notify-switch-to-notifications-buffer)
    (define-key map (kbd "q") #'quit-window)

    ;; Messages
    (define-key map (kbd "RET") #'leman-room-dispatch-new-message)
    (define-key map (kbd "M-RET") #'leman-room-dispatch-new-message-alt)
    (define-key map (kbd "S-<return>") #'leman-room-dispatch-reply-to-message)
    (define-key map (kbd "<insert>") #'leman-room-dispatch-edit-message)
    (define-key map (kbd "C-k") #'leman-room-delete-message)
    (define-key map (kbd "s r") #'leman-room-send-reaction)
    (define-key map (kbd "s t") #'leman-room-view-thread)
    (define-key map (kbd "s q") #'leman-room-quote-message)
    (define-key map (kbd "s e") #'leman-room-send-emote)
    (define-key map (kbd "s f") #'leman-room-send-file)
    (define-key map (kbd "s i") #'leman-room-send-image)
    (define-key map (kbd "v") #'leman-room-view-event)
    (define-key map (kbd "w") #'leman-room-copy-message-link)
    (define-key map (kbd "W") #'leman-room-copy-event-id)
    (define-key map (kbd "D") #'leman-room-download-file)

    ;; Users
    (define-key map (kbd "u RET") #'leman-send-direct-message)
    (define-key map (kbd "u i") #'leman-invite-user)
    (define-key map (kbd "u I") #'leman-ignore-user)

    ;; Room
    (define-key map (kbd "M-s o") #'leman-room-occur)
    (define-key map (kbd "r d") #'leman-describe-room)
    (define-key map (kbd "r m") #'leman-list-members)
    (define-key map (kbd "r t") #'leman-room-set-topic)
    (define-key map (kbd "r f") #'leman-room-set-message-format)
    (define-key map (kbd "r n") #'leman-room-set-notification-state)
    (define-key map (kbd "r N") #'leman-room-override-name)
    (define-key map (kbd "r T") #'leman-tag-room)

    ;; Room membership
    (define-key map (kbd "R c") #'leman-create-room)
    (define-key map (kbd "R j") #'leman-join-room)
    (define-key map (kbd "R l") #'leman-leave-room)
    (define-key map (kbd "R F") #'leman-forget-room)
    (define-key map (kbd "R n") #'leman-room-set-display-name)
    (define-key map (kbd "R s") #'leman-room-toggle-space)

    ;; Other
    (define-key map (kbd "g") #'leman-room-sync)
    map)
  "Keymap for Leman room buffers.")

(defvar leman-room-mode-effective-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map leman-room-mode-map)
    map)
  "The actual keymap used in `leman-room-mode'.

This keymap reflects the state of `leman-room-self-insert-mode',
with a parent of `leman-room-mode-map' when the mode is disabled,
or `leman-room-mode-self-insert-keymap' when the mode is enabled.")

(defvar leman-room-mode--advertised-keymap leman-room-mode-map
  "The keymap advertised by `leman-room-mode'.

This keymap should represent the functional behaviour of
`leman-room-mode-effective-keymap' without the confusion arising
from Emacs bug#66792 on account of the effective keymap having
`leman-room-mode-map' as a parent if `leman-room-self-insert-mode'
is enabled.

Because it does not always have `leman-room-mode-map' as a
parent, it is possible for that map to get out of sync with the
advertised map, but `leman-room-mode-self-insert-keymap-update'
makes a best effort to keep it accurate.")

(defvar leman-room-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (kbd "C-c '") #'leman-room-compose-from-minibuffer)
    map)
  "Keymap used in `leman-room-read-string'.")

(defvar leman-room-reaction-map
  (let ((map (make-sparse-keymap)))
    (define-key map "c" #'insert-char)
    (define-key map "e" #'leman-room-emoji-search)
    (when (commandp 'emoji-insert)
      (define-key map "i" 'emoji-insert))
    (when (commandp 'emoji-search)
      (define-key map "s" 'emoji-search))
    (when (assoc "emoji" input-method-alist)
      (define-key map "m" 'leman-room-use-emoji-input-method))
    map)
  "Keymap used in `leman-room-send-reaction'.")

(defvar leman-room-sender-in-headers nil
  "Non-nil when sender is displayed in headers.
In that case, sender names are aligned to the margin edge.")

(defvar leman-room-messages-filter
  '((lazy_load_members . t))
  ;; NOTE: The confusing differences between what /sync and /messages
  ;; expect.  See <https://github.com/matrix-org/matrix-doc/issues/706>.
  "Default RoomEventFilter for /messages requests.")

(defvar leman-room-typing-timer nil
  "Timer used to send notifications while typing.")

(defvar leman-room-matrix.to-url-regexp
  (rx "http" (optional "s") "://"
      "matrix.to" "/#/"
      (group (1+ (not (any "/"))))
      (optional "/" (group "$" (1+ (not (any "?" "/")))))
      (optional "?" (group (1+ anything))))
  "Regexp matching \"matrix.to\" URLs.
The first group is the URL-encoded room ID, alias, or user ID;
the second, the optional event ID.  Both may be percent-encoded.")

(defcustom leman-room-animate-message-images t
  "Animate images in message bodies, if the format supports it.
Rooms containing many animated images can overload redisplay, in
which case setting this to nil shows their first frame instead.
See also `leman-room-image-animation-interval'."
  :type 'boolean
  :group 'leman-room-images)

(defcustom leman-room-image-animation-interval 0.1
  "Seconds between frame updates of animated images in rooms.
Animated images are advanced together, at most this often, and
only while visible in a window.  Frames shorter than this are
skipped (the animation keeps its speed).  Larger values reduce the
redisplay load in rooms with many animated images.  Takes effect
when the next animation is started."
  :type 'number
  :group 'leman-room-images)

(defvar leman-room-message-history nil
  "History list of messages entered with `leman-room' commands.
Does not include filenames, emotes, etc.")

(defvar leman-room-emote-history nil
  "History list of emotes entered with `leman-room' commands.")

;; Variables from other files.
(defvar leman-sessions)
(defvar leman-syncs)
(defvar leman-auto-sync)
(defvar leman-users)
(defvar leman-images-queue)
(defvar leman-notify-limit-room-name-width)
(defvar leman-view-room-display-buffer-action)

;; Defined later in this file.
(defvar leman-room-images)
(defvar leman-thread-root-id)
(defvar leman-thread--goto-event-id)

;; In-flight HTML image fetches: see `leman-room--fetch-html-image'.
(defvar leman-room--fetching-html-images nil
  "Alist of HTML image fetches already queued.
Each element is (URL . (EVENT . ROOM)...): the fetches currently
in flight, and the events to re-render when their image arrives.
Re-renders while a fetch is in flight register the event as
waiting instead of queueing a duplicate fetch for the same URL.")

;; Defined in Emacs 28.1: silence byte-compilation warning in earlier versions.
(defvar browse-url-handlers)

;;;; Customization

(defgroup leman-room-faces nil
  "Faces for room buffers."
  :group 'leman-room
  :group 'leman-faces)

(defgroup leman-room nil
  "Options for room buffers."
  :group 'leman)

(defcustom leman-room-view-hook
  '(leman-room-view-hook-room-list-auto-update)
  "Functions called when `leman-room-view' is called.
Called with two arguments, the room and the session."
  :type 'hook)

(defcustom leman-room-reaction-emoji-max-size 20
  "Maximum width/height in pixels of custom-emoji images shown as reaction keys.
Custom emoji reactions (e.g. as sent by, e.g. Element) have
mxc:// URIs as their keys; the images are downloaded through the
session's authenticated media endpoint and shown at this size."
  :type 'natnum)

(defcustom leman-room-message-emoji-size 26
  "Height in pixels of custom-emoji images shown in messages.
Custom emoji are images sent with a shortcode as their text, e.g.
\":party:\".  See also `leman-room-reaction-emoji-max-size'."
  :type 'natnum)

(defcustom leman-room-hide-redacted-message-content t
  "Hide content in redacted messages.
If nil, redacted messages' content will remain visible with a
strikethrough face until the session is terminated (a new session
will not receive the redacted content).

Disabling this option may be useful for room administrators and
moderators, so they can see content redacted by other users and
handle it appropriately.  However, one should use this option
with caution, as it will keep unpleasant content visible even
after it has been redacted.

After changing this option, a room's buffer must be killed and
reopened for existing messages to be rendered accordingly."
  :type '(choice (const :tag "Hide content" t)
                 (const :tag "Strikethrough" nil)))

;;;;; Faces

(defface leman-room-name
  '((t (:inherit font-lock-function-name-face)))
  "Room name shown in header line."
  :group 'leman-room-faces)

(defface leman-room-membership
  '((t (:height 0.8 :inherit font-lock-comment-face)))
  "Membership events (join/part)."
  :group 'leman-room-faces)

(defface leman-room-day-separator
  '((t (:inherit font-lock-comment-face :height 0.9)))
  "Day separator lines in room buffers."
  :group 'leman-room-faces)

(defface leman-room-reactions
  '((t (:inherit font-lock-comment-face :height 0.9)))
  "Reactions to messages (including the user count)."
  :group 'leman-room-faces)

(defface leman-room-reactions-key
  '((t (:inherit leman-room-reactions :height 1.5)))
  "Reactions to messages (the key, i.e. the emoji part).
Uses a separate face to allow the key to be shown at a different
size, because in some fonts, emojis are too small relative to
normal text."
  :group 'leman-room-faces)

(defface leman-room-timestamp
  '((t (:inherit font-lock-comment-face)))
  "Event timestamps."
  :group 'leman-room-faces)

(defface leman-room-user
  '((t (:inherit font-lock-function-name-face :weight bold :overline t)))
  "Usernames."
  :group 'leman-room-faces)

(defface leman-room-self
  '((t (:inherit (font-lock-variable-name-face leman-room-user) :weight bold)))
  "Own username."
  :group 'leman-room-faces)

(defface leman-room-message-text
  '((t (:inherit default)))
  "Text message bodies."
  :group 'leman-room-faces)

(defface leman-room-message-emote
  '((t (:inherit italic)))
  "Emote message bodies."
  :group 'leman-room-faces)

(defface leman-room-quote
  '((t (:height 0.9 :inherit font-lock-comment-face)))
  "Quoted parts of messages.
Anything wrapped by HTML BLOCKQUOTE tag."
  :group 'leman-room-faces)

(defface leman-room-redacted
  '((t (:strike-through t)))
  "Redacted messages."
  :group 'leman-room-faces)

(defface leman-room-spoiler
  '((t (:inherit button)))
  "Spoiler labels and unrevealed spoiler placeholders."
  :group 'leman-room-faces)

(defface leman-room-self-message
  '((t (:inherit (font-lock-variable-name-face))))
  "Oneself's message bodies.
Note that this does not need to inherit
`leman-room-message-text', because that face is combined with
this one automatically."
  :group 'leman-room-faces)

(defface leman-room-mention
  ;; TODO(30.1): Remove when not supporting Emacs 27 anymore.
  (if (version< emacs-version "27.1")
      '((t (:inherit hl-line)))
    '((t (:inherit hl-line :extend t))))
  "Messages that mention the local user."
  :group 'leman-room-faces)

(defface leman-room-wrap-prefix
  `((t :inherit highlight))
  "Face applied to `leman-room-wrap-prefix', which see."
  :group 'leman-room-faces)

;;;;; Options

(defcustom leman-room-ellipsis "⋮"
  "String used when abbreviating certain strings."
  :type 'string)

(defcustom leman-room-avatars (display-images-p)
  "Show room avatars."
  :type 'boolean)

(defcustom leman-room-avatar-max-width 32
  "Maximum width in pixels of room avatars shown in header lines."
  :type 'integer)

(defcustom leman-room-avatar-max-height 32
  "Maximum height in pixels of room avatars shown in header lines."
  :type 'integer)

(defcustom leman-room-membership-summary-max-names 3
  "Maximum names shown per type in a membership summary.
When more users than this match a summary type (e.g. \"joined\"),
only this many names are shown, followed by \"and N more\"; the
full list is available in the summary's help-echo.  Summaries
list every name when nil."
  :type '(choice (integer :tag "Maximum names shown")
                 (const :tag "Show every name" nil)))

(defcustom leman-room-coalesce-events 100
  "Coalesce certain events in room buffers.
For example, membership events can be overwhelming in large
rooms, especially ones bridged to IRC.  This option groups them
together so they take less space.

The current, naïve implementation re-renders events as they are
coalesced, which can cause a performance problem in unusual
circumstances, so the number of events coalesced into a single,
rendered event may be limited."
  :type '(choice (integer :tag "Up to this many events")
                 (const :tag "An unlimited number of events"
                        ;; NOTE: As this docstring says, in most cases it should be fine,
                        ;; but since in those rare cases the problem can be unusually bad
                        ;; (e.g. taking 15 minutes to render a room's events), we default
                        ;; to a safer choice.
                        :doc "Note that this choice may cause performance problems in rooms with very large numbers of consecutive membership events, but in most cases it should be fine."
                        t)
                 (const :tag "Don't coalesce" nil)))

(defcustom leman-room-header-line-format
  ;; TODO: Show in new screenshots.
  '(:eval (concat (if leman-room-avatars
                      (or (leman-room-avatar leman-room)
                          "")
                    "")
                  " " (propertize (leman-room--escape-%
                                   (or (leman-room-display-name leman-room)
                                       "[no room name]"))
                                  'face 'leman-room-name)
                  ": " (propertize (leman-room--escape-%
                                    (or (leman-room-topic leman-room)
                                        "[no topic]"))
                                   ;; Also set help-echo in case the topic is too wide to fit.
                                   'help-echo (leman-room-topic leman-room))))
  "Header line format for room buffers.
See Info node `(elisp)Header lines'."
  :type 'sexp)
(put 'leman-room-header-line-format 'risky-local-variable t)

(defcustom leman-room-buffer-name-prefix "*Leman Room: "
  "Prefix for Leman room buffer names."
  :type 'string)

(defcustom leman-room-buffer-name-suffix "*"
  "Suffix for Leman room buffer names."
  :type 'string)

(defcustom leman-room-timestamp-format "%H:%M"
  "Format string for event timestamps.
See function `format-time-string'."
  :type '(choice (const "%H:%M")
                 (const "%H:%M:%S")
                 (const "%Y-%m-%d %H:%M:%S")
                 string))

(defcustom leman-room-timestamp-show-day t
  "Qualify event timestamps with the day when it is not today.
Since a time-only format like \"%H:%M\" gives no temporal context
when scrolling through a backlog, older events show, e.g.,
\"Yesterday 17:07\" or \"Tue 21 Oct 09:31\".  Has no effect when
`leman-room-timestamp-format' already includes a date."
  :type 'boolean)

(defcustom leman-room-left-margin-width 0
  "Width of left margin in room buffers.
When senders are shown in the left margin, the margin is
auto-sized to fit senders' complete display names, never below
this width and never above `leman-room-left-margin-max-width'."
  :type 'integer)

(defcustom leman-room-left-margin-max-width 24
  "Maximum auto-sized left margin width.
Raise it to show longer sender display names in full."
  :type 'integer)

(defcustom leman-room-right-margin-width (length leman-room-timestamp-format)
  "Width of right margin in room buffers."
  :type 'integer)

(defcustom leman-room-sender-headers t
  "Show sender headers.
Automatically set by setting `leman-room-message-format-spec',
but may be overridden manually."
  :type 'boolean)

(defcustom leman-room-sender-header-time-gap 60
  "Re-show a sender header after this many minutes of silence.
When the same sender's consecutive messages are separated by more
than this many minutes, a new header (bearing the later timestamp)
is shown, like Slack's grouping.  Nil never re-shows a header for
the same sender."
  :type '(choice (integer :tag "Minutes of silence")
                 (const :tag "Never re-show" nil)))

(defcustom leman-room-timestamp-align-right t
  "Align the timestamp in sender headers to the right edge.
Sender headers show the sender's name on the left, and the
timestamp at the right edge of the window, as in other chat
clients.  Nil shows the timestamp directly after the name."
  :type 'boolean)

(defcustom leman-room-seen-indicator t
  "Show an indicator when others have read the latest own message.
The marker (a check mark, with the readers' names in its tooltip)
is shown in the sender header of the session user's latest
message, and moves to newer messages as they are sent or read."
  :type 'boolean)

(defcustom leman-room-day-separators t
  "Separate days in room buffers with a divider line."
  :type 'boolean)

(defcustom leman-room-shield-in-headers t
  "Show encryption shields in sender headers rather than on messages.
Verified and plaintext markers are shown only in the sender
header; red and grey warning shields still lead the message
itself, where they demand attention.  Nil shows a shield on every
message line."
  :type 'boolean)

(defcustom leman-room-unread-only-counts-notifications t
  "Only use notification counts to mark rooms unread.
Notification counts are set by the server based on each room's
notification settings.  Otherwise, whether a room is marked
unread depends on the room's fully-read marker, read-receipt
marker, whether the local user sent the latest events, etc."
  :type 'boolean)

(defcustom leman-room-compose-method 'minibuffer
  "How to compose messages.

The value `minibuffer' means the minibuffer will be used to write
and edit messages.  You can use \
\\<leman-room-minibuffer-map>\\[leman-room-compose-from-minibuffer] \
to switch from the minibuffer
to a separate compose buffer, and \\[save-buffer] in the compose buffer
will then return you to the minibuffer to confirm the message
before sending.

The value `compose-buffer' means that the minibuffer is not used --
messages are written in a compose buffer by default, and \\[save-buffer]
sends the composed message directly."
  :type '(choice (const :tag "Minibuffer" minibuffer)
                 (const :tag "Compose buffer" compose-buffer)))

(defcustom leman-room-compose-buffer-display-action
  (cons 'display-buffer-below-selected
        '((window-height . 3)
          (inhibit-same-window . t)
          (reusable-frames . nil)))
  "`display-buffer' action for displaying compose buffers.

See also option `leman-room-compose-buffer-window-auto-height'
and `leman-room-compose-buffer-window-dedicated'."
  :type display-buffer--action-custom-type
  :risky t)

(defcustom leman-room-compose-buffer-window-dedicated 'created
  "Whether windows for compose buffers should be dedicated.

A dedicated compose buffer window will not be used to display any
other buffer, and will be deleted once the message has been sent
or aborted (see `leman-room-compose-buffer-quit-restore-window').

The values t and nil mean \"always\" and \"never\" respectively.

The value `created' means newly-created windows are dedicated.
\(The default `leman-room-compose-buffer-display-action' always
creates a new window.)

The value `auto-height' means that windows will be dedicated if
the option `leman-room-compose-buffer-window-auto-height' is
enabled (this option generally keeps the windows too small to
usefully display other buffers).

The value `delete' means that windows will not be dedicated, but
they will still be deleted once the message is sent or aborted
\(even when they have also been used to display other buffers).

See also `set-window-dedicated-p' and
`switch-to-buffer-in-dedicated-window'."
  :type '(radio (const :tag "Always" t)
                (const :tag "Never" nil)
                (const :tag "Never (but always delete window)" delete)
                (const :tag "Newly-created windows" created)
                (const :tag "When auto-height enabled" auto-height)))

(defcustom leman-room-compose-buffer-window-auto-height t
  "Dynamically match the compose buffer window height to its contents.
See also `leman-room-compose-buffer-window-auto-height-max' and
`leman-room-compose-buffer-window-auto-height-min'."
  :type 'boolean)

;; Experimental.  Disabled by default.  Set to 'height to use this.
(defvar leman-room-compose-buffer-window-auto-height-fixed nil
  "The buffer-local `window-size-fixed' value in compose buffers.")

(defvar leman-room-compose-buffer-window-auto-height-pixelwise t
  "Whether to adjust the window height for pixel-precise lines.")

;; This is a mutex to ensure that auto-height resizing cannot trigger itself
;; recursively.  This may prevent desirable resizing in certain cases, but we
;; get the correct result in the majority of situations, and it is simple.
(defvar leman-room-compose-buffer-window-auto-height-resizing-p)

(defcustom leman-room-compose-buffer-window-auto-height-min nil
  "If non-nil, limits the body height of the compose buffer window.

See also option `leman-room-compose-buffer-window-auto-height'
and `leman-room-compose-buffer-window-auto-height-max'."
  :type '(choice (const :tag "Default" nil)
                 (natnum :tag "Lines")))

(defcustom leman-room-compose-buffer-window-auto-height-max nil
  "If non-nil, limits the body height of the compose buffer window.

See also option `leman-room-compose-buffer-window-auto-height'
and `leman-room-compose-buffer-window-auto-height-min'."
  :type '(choice (const :tag "Default" nil)
                 (natnum :tag "Lines")))

(defcustom leman-room-mode-self-insert-keymap-update-hook nil
  "Hook run after rebuilding `leman-room-mode-self-insert-keymap'.

This happens at the time `leman-room-self-insert-mode' is
enabled, and also if user options `leman-room-self-insert-chars',
`leman-room-self-insert-commands', or
`leman-room-mode-map-prefix-key' are customized while the mode is
enabled.

You can use this hook to define any desired custom bindings which
are not accounted for by those user options."
  :type 'hook)

(defvar leman-room-self-insert-mode)
(defvar leman-room-self-insert-chars)
(defvar leman-room-self-insert-commands)
(defun leman-room-mode-self-insert-keymap-update ()
  "Rebuilds `leman-room-mode-self-insert-keymap'.
Also rebuilds `leman-room-mode--advertised-keymap'."
  ;; Must be defined ahead of `leman-room-self-insert-option-setter'.
  (let ((map (make-sparse-keymap)))
    ;; Ensure that `leman-room-self-insert-chars' start a message.
    (dolist (range leman-room-self-insert-chars)
      (if (consp range)
          ;; Process a range the same way that `global-map' does.
          (let ((vec1 (make-vector 1 nil))
                (from (car range))
                (to (cdr range)))
            (while (<= from to)
              (aset vec1 0 from)
              (define-key map vec1 #'leman-room-self-insert-new-message)
              (setq from (1+ from))))
        ;; Else `range' is a single character.
        (define-key map (vector range) #'leman-room-self-insert-new-message)))
    ;; Provide access to `leman-room-mode-map' via a prefix binding.
    (when (bound-and-true-p leman-room-mode-map-prefix-key)
      (define-key map leman-room-mode-map-prefix-key leman-room-mode-map))
    ;; This is now the basis for `leman-room-mode-self-insert-keymap' and also
    ;; `leman-room-mode--advertised-keymap' (when `leman-room-self-insert-mode'
    ;; is enabled), but we need to keep the remaining differences between them
    ;; separate.  (We do still need some identical `remap' bindings for both
    ;; keymaps, but we can't do that just yet.)
    (setq leman-room-mode-self-insert-keymap (copy-keymap map))
    ;; To `leman-room-mode-self-insert-keymap', add `leman-room-mode-map'
    ;; as the keymap parent.  (This is the keymap which is actually used.)
    (set-keymap-parent leman-room-mode-self-insert-keymap leman-room-mode-map)
    (if (not (bound-and-true-p leman-room-self-insert-mode))
        ;; Advertise the real `leman-room-mode-map'.
        (setq leman-room-mode--advertised-keymap leman-room-mode-map)
      ;; Otherwise we base `leman-room-mode--advertised-keymap' on the same base
      ;; map previously copied to `leman-room-mode-self-insert-keymap'.
      (setq leman-room-mode--advertised-keymap map)
      ;; To `leman-room-mode--advertised-keymap' (the keymap displayed when
      ;; `describe-mode' is called), rather than setting a parent we instead
      ;; copy the non-conflicting top-level bindings from `leman-room-mode-map'.
      ;; Not using a keymap parent means the advertised map doesn't see any
      ;; future changes to `leman-room-mode-map', but having a keymap parent
      ;; would make the `describe-mode' output very confusing on account of
      ;; Emacs bug#66792, so we accept potential inaccuracy as a trade-off for
      ;; showing more comprehensible help.
      ;;
      ;; The following will copy the `remap' keymap verbatim, clobbering any
      ;; pre-existing remappings; so we do this before we define other
      ;; remappings.
      (cl-labels ((copy-from (key definition)
		    (unless (lookup-key leman-room-mode--advertised-keymap
                                        (vector key))
		      (define-key leman-room-mode--advertised-keymap
                                  (vector key) definition))))
        ;; Copy from a copy of `leman-room-mode-map', otherwise the latter will
        ;; also acquire (share) the remap keybindings which are added below.
        (map-keymap #'copy-from (copy-keymap leman-room-mode-map))))
    ;; Now define our additional `remap' bindings in both keymaps.
    (let ((keymaps (if (bound-and-true-p leman-room-self-insert-mode)
                       (list leman-room-mode-self-insert-keymap
                             leman-room-mode--advertised-keymap)
                     (list leman-room-mode-self-insert-keymap))))
      (dolist (keymap keymaps)
        ;; Make `self-insert-command' (and friends) start a new message.
        (dolist (cmd leman-room-self-insert-commands)
          (define-key keymap (vector 'remap cmd)
                      #'leman-room-self-insert-new-message)))))
  (run-hooks 'leman-room-mode-self-insert-keymap-update-hook))

(defun leman-room-mode-effective-keymap-update ()
  "Sets the parent keymap for `leman-room-mode-effective-keymap'.

Either `leman-room-mode-self-insert-keymap' or `leman-room-mode-map',
depending on `leman-room-self-insert-mode'."
  ;; Must be defined ahead of `leman-room-self-insert-option-setter'.
  (set-keymap-parent leman-room-mode-effective-keymap
                     (if (bound-and-true-p leman-room-self-insert-mode)
                         leman-room-mode-self-insert-keymap
                       leman-room-mode-map)))

(defun leman-room-self-insert-option-setter (option value)
  "Setter for options affecting `leman-room-self-insert-mode'.

This is the setter function for `leman-room-self-insert-chars'
and `leman-room-self-insert-commands'.

Sets the value with (set-default-toplevel-value OPTION VALUE),
and then rebuilds `leman-room-mode-self-insert-keymap'."
  ;; Must be defined ahead of `leman-room-self-insert-chars' and
  ;; `leman-room-self-insert-commands'.
  ;;
  ;; Update the variable.
  (set-default-toplevel-value option value)
  ;; Update keymaps when necessary.
  (when (bound-and-true-p leman-room-self-insert-mode)
    (leman-room-mode-self-insert-keymap-update)
    (leman-room-mode-effective-keymap-update)))

(defcustom leman-room-self-insert-chars
  '((33 . 62) (64 . 126))
  "Characters handled by `leman-room-self-insert-mode'.

These are in addition to any `self-insert-command' key bindings
-- this list is to ensure that certain keys will be treated this
way even when they have `leman-room-mode-map' bindings.

Cons cell elements represent the range from the car to the cdr
\(inclusive).  The default value covers the common \"printable\"
ASCII characters excluding SPC (32), ? (63), and DEL (127).

Customizing this option updates `leman-room-mode-self-insert-keymap'
via the setter function `leman-room-self-insert-option-setter'.
To do the same in lisp code, set the option with `setopt'.

See also `leman-room-self-insert-commands'."
  :type '(repeat (choice (character :tag "Character")
                         (cons :tag "Character range"
                               (character :tag "From")
                               (character :tag "To"))))
  :set #'leman-room-self-insert-option-setter)

(defcustom leman-room-self-insert-commands
  '(self-insert-command yank)
  "Commands handled by `leman-room-self-insert-mode'.

When the mode is enabled, the listed commands are remapped to
`leman-room-self-insert-new-message' such that when one of those
commands is invoked in a room buffer, a new message will be
started and the event which triggered the command (typically a
`self-insert-command' key binding) will be re-issued in the
message buffer.

Customizing this option updates `leman-room-mode-self-insert-keymap'
via the setter function `leman-room-self-insert-option-setter'.
To do the same in lisp code, set the option with `setopt'.

See also `leman-room-self-insert-chars'."
  :type '(repeat (function :tag "Command"))
  :set #'leman-room-self-insert-option-setter)

(defcustom leman-room-mode-map-prefix-key (kbd "DEL")
  "A prefix key sequence to access `leman-room-mode-map'.
Active when `leman-room-self-insert-mode' is enabled.

The default key is DEL.

Customizing this option updates `leman-room-mode-self-insert-keymap'
via the setter function `leman-room-self-insert-option-setter'.
To do the same in lisp code, set the option with `setopt'."
  :type 'key-sequence
  :set #'leman-room-self-insert-option-setter)

(defcustom leman-room-reaction-picker #'leman-room-emoji-search
  "Command used to select a reaction by `leman-room-send-reaction'.
Should be set to a command that somehow prompts the user for an
emoji and inserts it into the current buffer.  The default,
`leman-room-emoji-search', completes the room's custom emoji and
Unicode emoji.  In Emacs 29 other reasonable choices include
`emoji-insert' which uses a transient interface, and
`emoji-search' which uses `completing-read'.  If those are not
available, one can use `insert-char'."
  :type `(choice
          (const :tag "Complete emoji name, including custom emoji"
                 leman-room-emoji-search)
          (const :tag "Complete unicode character name" insert-char)
          ,@(when (commandp 'emoji-insert)
              '((const :tag "Categorized emoji menu" emoji-insert)))
          ,@(when (commandp 'emoji-search)
              '((const :tag "Complete emoji name" emoji-search)))
          ,@(when (assoc "emoji" input-method-alist)
              '((const :tag "Emoji input method"
                       leman-room-use-emoji-input-method)))
          (const :tag "Type an emoji without assistance" ignore)
          (function :tag "Use other command")))

(defvar leman-room-sender-in-left-margin nil
  "Whether sender is shown in left margin.
Set by `leman-room-message-format-spec-setter'.")

(defun leman-room--sender-margin-width (room)
  "Return the left margin width fitting ROOM's senders completely.
Bounded below by `leman-room-left-margin-width' and above by
`leman-room-left-margin-max-width', and accounting for the shield
marker."
  (if (not leman-room-sender-in-left-margin)
      leman-room-left-margin-width
    (let ((widest 0))
      (maphash (lambda (_id user)
                 (setf widest (max widest
                                   (string-width (leman--user-displayname-in room user)))))
               (leman-room-members room))
      ;; Shield marker plus one separating space.
      (min (max (+ widest 2) leman-room-left-margin-width)
           leman-room-left-margin-max-width))))

(defun leman-room-message-format-spec-setter (option value &optional local)
  "Set relevant options for `leman-room-message-format-spec', which see.
To be used as that option's setter.  OPTION and VALUE are
received from setting the customization option.  If LOCAL is
non-nil, set the variables buffer-locally (i.e. when called from
`leman-room-set-message-format'."
  (cl-macrolet ((set-vars (&rest pairs)
                  ;; Set variable-value pairs, locally if LOCAL is non-nil.
                  `(progn
                     ,@(cl-loop for (symbol value) on pairs by #'cddr
                                collect `(if local
                                             (set (make-local-variable ',symbol) ,value)
                                           (set ',symbol ,value))))))
    (if local
        (set (make-local-variable option) value)
      (set-default option value))
    (pcase value
      ;; Try to set the margin widths smartly.
      ("%B%r%T" ;; "Elemental"
        (set-vars leman-room-left-margin-width 0
                  leman-room-right-margin-width 0
                  leman-room-sender-headers t
                  leman-room-sender-in-headers t
                  leman-room-sender-in-left-margin nil))
      ("%S%L%B%r%T%R%t" ;; "IRC-style using margins"
        (set-vars leman-room-left-margin-width 12
                  leman-room-right-margin-width 8
                  leman-room-sender-headers nil
                  leman-room-sender-in-headers nil
                  leman-room-sender-in-left-margin t))
      ("[%t] %S> %B%r%T" ;; "IRC-style without margins"
       (set-vars leman-room-left-margin-width 0
                 leman-room-right-margin-width 0
                 leman-room-sender-headers nil
                 leman-room-sender-in-headers nil
                 leman-room-sender-in-left-margin nil))
      (_ (set-vars leman-room-left-margin-width
                   (if (string-match-p "%L" value)
                       12 0)
                   leman-room-right-margin-width
                   (if (string-match-p "%R" value)
                       8 0)
                   leman-room-sender-in-left-margin
                   (if (string-match-p (rx (1+ anything) (or "%S" "%s") (1+ anything) "%L") value)
                       t nil)
                   ;; NOTE: The following two variables may seem redundant, but one is an
                   ;; option that the user may override, while the other is set
                   ;; automatically.
                   leman-room-sender-headers
                   (if (string-match-p (or "%S" "%s") value)
                       ;; If "%S" or "%s" isn't found, assume it's to be shown in headers.
                       nil t)
                   leman-room-sender-in-headers
                   (if (string-match-p (rx (or "%S" "%s")) value)
                       ;; If "%S" or "%s" isn't found, assume it's to be shown in headers.
                       nil t))
         (message "Leman: When using custom message format, setting margin widths may be necessary")))
    (unless leman-room-sender-in-headers
      ;; HACK: Disable overline on sender face.
      (require 'face-remap)
      (if local
          (progn
            (face-remap-reset-base 'leman-room-user)
            (face-remap-add-relative 'leman-room-user '(:overline nil)))
        (set-face-attribute 'leman-room-user nil :overline nil)))
    (unless local
      (when (and (bound-and-true-p leman-sessions) (car leman-sessions))
        ;; Only display when a session is connected (not sure why `bound-and-true-p'
        ;; is required to avoid compilation warnings).
        (message "Leman: Kill and reopen room buffers to display in new format")))))

(defcustom leman-room-message-format-spec "%B%r%T"
  "Format messages according to this spec.
It may contain these specifiers:

  %L  End of left margin
  %R  Start of right margin
  %W  End of wrap-prefix

  %b  Message body (plain-text)
  %B  Message body (formatted if available)
  %i  Event ID
  %O  Room display name (used for mentions buffer)
  %r  Reactions
  %s  Sender ID
  %S  Sender display name
  %t  Event timestamp, formatted according to
      `leman-room-timestamp-format'
  %T  Thread summary (a chip linking to the thread view)

Note that when senders are shown in the left margin, the margin
is auto-sized to fit senders' display names
(`leman-room-left-margin-width' is the floor,
`leman-room-left-margin-max-width' the cap), and margin sizes may
otherwise be set manually with `leman-room-left-margin-width' and
`leman-room-right-margin-width'."
  :type '(choice (const :tag "IRC-style using margins" "%S%L%B%r%T%R%t")
                 (const :tag "IRC-style without margins" "[%t] %S> %B%r%T")
                 (const :tag "IRC-style without margins, with wrap-prefix" "[%t] %S> %W%B%r%T")
                 (const :tag "IRC-style with right margin, with wrap-prefix" "%S> %W%B%r%T%R%t")
                 (const :tag "Elemental" "%B%r%T")
                 (string :tag "Custom format"))
  :set #'leman-room-message-format-spec-setter
  :set-after '(leman-room-left-margin-width leman-room-right-margin-width
                                            leman-room-sender-headers)
  ;; This file must be loaded before calling the setter to define the
  ;; `leman-room-user' face used in it.
  :require 'leman-room)

(defcustom leman-room-retro-messages-number 30
  "Number of messages to retrieve when loading earlier messages."
  :type 'integer)

(defcustom leman-room-retro-prefetch t
  "Load earlier messages before scrolling reaches a room's top.
When non-nil, earlier messages are loaded whenever less than a
window's height of text remains above a room window's start, so
that they are usually there by the time one scrolls up to them."
  :type 'boolean)

(defcustom leman-room-goto-event-limit 2000
  "Maximum number of earlier messages to load when looking for an event.
E.g. when showing a thread's root in its room."
  :type 'natnum)

(defcustom leman-room-thread-only-bridge-protocols '("mautrix-kchat")
  "Protocols of bridged networks whose replies are all in threads.
That is, the protocol IDs, in rooms' \"m.bridge\" state events, of
networks that, like kChat or Mattermost, have no replies outside
threads.  In rooms bridged to them, a reply to a message is sent
in its thread, and a message that is a reply shows the thread of
the message it replies to, as on the network."
  :type '(repeat string))

(defcustom leman-room-replace-edited-messages t
  "Replace edited messages with their new content.
When nil, edited messages are displayed as new messages, leaving
the original messages visible."
  :type 'boolean)

(define-obsolete-variable-alias 'leman-room-shr-use-fonts
  'leman-room-use-variable-pitch "leman-0.14")

(defcustom leman-room-use-variable-pitch nil
  "Use proportional fonts for message bodies.
If non-nil, plain text message bodies are displayed in a
variable-pitch font, and `shr-use-fonts' is enabled for rendering
HTML-formatted message bodies (which includes most replies)."
  :type '(choice (const :tag "Disable variable-pitch fonts" nil)
                 (const :tag "Enable variable-pitch fonts" t)))

(defcustom leman-room-username-display-property nil
  "Display property applied to username strings.
See Info node `(elisp)Other Display Specs'.  By default none:
usernames sit on the text baseline, which keeps them vertically
centered against their avatar."
  :type '(choice (const :tag "None" nil)
                 (list :tag "Raise" (const :tag "Raise" raise) (number :tag "Factor"))
                 (list :tag "Height" (const height)
                       (choice (list :tag "Larger" (const :tag "Larger" +) (number :tag "Steps"))
                               (list :tag "Smaller" (const :tag "Smaller" -) (number :tag "Steps"))
                               (number :tag "Factor")
                               (function :tag "Function")
                               (sexp :tag "Form"))) ))

(defcustom leman-room-event-separator-display-property '(space :ascent 75)
  "Display property applied to invisible space string after events.
Allows visual separation between events without, e.g. inserting
newlines.

See Info node `(elisp)Specified Space'."
  :type 'sexp)

(defcustom leman-room-send-message-filter nil
  "Function through which to pass message content before sending.
Used to, e.g. send an Org-formatted message by exporting it to
HTML first."
  :type '(choice (const :tag "Send messages as-is" nil)
                 (const :tag "Send messages in Org format" leman-room-send-org-filter)
                 (function :tag "Custom filter function"))
  :set (lambda (option value)
         (set-default option value)
         (pcase value
           ('leman-room-send-org-filter
            ;; Activate in compose buffer by default.
            (add-hook 'leman-room-compose-hook #'leman-room-compose-org))
           (_ (remove-hook 'leman-room-compose-hook #'leman-room-compose-org)))))

(defcustom leman-room-mark-rooms-read t
  "Mark rooms as read automatically.
Moves read and fully-read markers in rooms on the server when
`leman-room-scroll-up-mark-read' is called at the end of a
buffer.  When `send', also marks room as read when sending a
message in it.  When disabled, rooms may still be marked as read
manually by calling `leman-room-mark-read'.  Note that this is
not strictly the same as read receipts."
  :type '(choice (const :tag "When scrolling past end of buffer" t)
                 (const :tag "Also when sending" send)
                 (const :tag "Never" nil)))

(defcustom leman-room-send-typing t
  "Send typing notifications to the server while typing a message."
  :type 'boolean)

(defcustom leman-room-join-view-buffer t
  "View room buffer when joining a room."
  :type 'boolean)

(defcustom leman-room-leave-kill-buffer t
  "Kill room buffer when leaving a room.
When disabled, the room's buffer will remain open, but
Matrix-related commands in it will fail."
  :type 'boolean)

(defcustom leman-room-warn-for-already-seen-messages nil
  "Warn when a sent message has already been seen.
Such a case could very rarely indicate a reused transaction ID,
which would prevent further messages from being sent (and would
be solved by logging in with a new session, generating a new
token), but most often it happens when the server echoes back a
sent message before acknowledging the sending of the
message (which is harmless and can be ignored)."
  :type 'boolean)

(defcustom leman-room-wrap-prefix
  (concat (propertize " "
                      'face 'leman-room-wrap-prefix)
          " ")
  "String prefixing certain events in room buffers.
Events include membership events, image attachments, etc.
Generally users should prefer to customize the face
`leman-room-wrap-prefix' rather than this option, because this
option's default value has that face applied to it where
appropriate; if users customize this option, they will need to
apply the face to the string themselves, if desired."
  :type 'string)

(defgroup leman-room-prism nil
  "Colorize usernames and messages in rooms."
  :group 'leman-room)

(defcustom leman-room-prism 'name
  "Display users' names and messages in unique colors."
  :type '(choice (const :tag "Name only" name)
                 (const :tag "Name and message" both)
                 (const :tag "Neither" nil)))

(defcustom leman-room-prism-addressee t
  "Show addressees' names in their respective colors.
Applies to room member names at the beginning of messages,
preceded by a colon or comma.

Note that a limitation applies to the current implementation: if
a message from the addressee is not yet visible in a room at the
time the addressed message is formatted, the color may not be
applied."
  ;; FIXME: When we keep a hash table of members in a room, make this
  ;; smarter.
  :type 'boolean)

(defcustom leman-room-prism-color-adjustment 0
  "Number used to tweak computed username colors.
This may be used to adjust your favorite users' colors if you
don't like the default ones.  (The only way to do it is by
experimentation--there is no direct mapping available, nor a
per-user setting.)

The number is added to the hashed user ID before converting it to
a color.  Note that, since user ID hashes are ratioed against
`most-positive-fixnum', this number must be very large in order
to have any effect; it should be at least 1e13.

After changing this option, a room's buffer must be killed and
recreated to see the effect."
  :type 'number
  :set (lambda (option value)
         (unless (or (= 0 value) (>= value 1e13))
           (user-error "This option must be a very large number, at least 1e13"))
         (set-default option value)))

(defcustom leman-room-prism-minimum-contrast 6
  "Attempt to enforce this minimum contrast ratio for user faces.
This should be a reasonable number from, e.g. 0-7 or so."
  ;; Prot would almost approve of this default.  :) I would go all the way
  ;; to 7, but 6 already significantly dilutes the colors in some cases.
  :type 'number)

(defcustom leman-room-prism-message-desaturation 25
  "Desaturate user colors by this percent for message bodies.
Makes message bodies a bit less intense."
  :type 'integer)

(defcustom leman-room-prism-message-lightening 10
  "Lighten user colors by this percent for message bodies.
Makes message bodies a bit less intense.

When using a light theme, it may be necessary to use a negative
number (to darken rather than lighten)."
  :type 'integer)

;;;; Macros

(defmacro leman-room-with-highlighted-event-at (position &rest body)
  "Highlight event at POSITION while evaluating BODY."
  ;; MAYBE: Accept a marker for POSITION.
  (declare (indent 1))
  `(let (leman-room-replying-to-overlay)
     (unwind-protect
         (progn
           (leman-room-highlight-event-at ,position)
           ,@body)
       (leman-room-unhighlight-event))))

(defmacro leman-room-with-typing (&rest body)
  "Send typing notifications around BODY.
When `leman-room-send-typing' is enabled, typing notifications
are sent while BODY is executing.  BODY is wrapped in an
`unwind-protect' form that cancels `leman-room-typing-timer' and
sends a not-typing notification."
  (declare (indent defun))
  `(unwind-protect
       (progn
         (when leman-room-send-typing
           (when leman-room-typing-timer
             ;; In case there are any stray ones (e.g. a user typing in
             ;; more than room at once, which is possible but unlikely).
             (cancel-timer leman-room-typing-timer))
           (setf leman-room-typing-timer (run-at-time nil 15 #'leman-room--send-typing leman-session leman-room)))
         ,@body)
     (when leman-room-send-typing
       (when leman-room-typing-timer
         (cancel-timer leman-room-typing-timer)
         (setf leman-room-typing-timer nil))
       ;; Cancel typing notifications after sending a message.  (The
       ;; spec doesn't say whether this is needed, but it seems to be.)
       (leman-room--send-typing leman-session leman-room :typing nil))))

(defmacro leman-room-wrap-prefix (string-form &rest properties)
  "Wrap STRING-FORM with `leman-room-wrap-prefix'.
Concats `leman-room-wrap-prefix' to STRING-FORM and applies it as
the `wrap-prefix' property.  Also applies any PROPERTIES."
  (declare (indent defun))
  `(concat leman-room-wrap-prefix
           (propertize ,string-form
                       'wrap-prefix leman-room-wrap-prefix
                       ,@properties)))

(defsubst leman-room--concat-property (string property value &optional append)
  "Return STRING having concatted VALUE with PROPERTY on it.
If APPEND, append it; otherwise prepend.  Assumes PROPERTY is
constant throughout STRING."
  (declare (indent defun))
  (let* ((old-value (get-text-property 0 property string))
         (new-value (if append
                        (concat old-value value)
                      (concat value old-value))))
    (propertize string property new-value)))

;;;;; Event highlighting

(defun leman-room-highlight-event-at (position)
  "Highlight event at POSITION using `leman-room-replying-to-overlay'.
See `leman-room-with-highlighted-event-at'."
  ;; MAYBE: Accept a marker for POSITION.
  (let* ((node (ewoc-locate leman-ewoc position))
         (event (ewoc-data node)))
    (unless (and (leman-event-p event)
                 (leman-event-id event))
      (error "No event at point"))
    (setf leman-room-replying-to-overlay
          (make-overlay (ewoc-location node)
                        ;; NOTE: It doesn't seem possible to get the end position of
                        ;; a node, so if there is no next node, we use point-max.
                        ;; But this might break if we were to use an EWOC footer.
                        (if (ewoc-next leman-ewoc node)
                            (ewoc-location (ewoc-next leman-ewoc node))
                          (point-max)))))
  (overlay-put leman-room-replying-to-overlay 'face 'highlight))

(defun leman-room-unhighlight-event ()
  "Delete overlay in `leman-room-replying-to-overlay'.
See `leman-room-with-highlighted-event-at'."
  (when (overlayp leman-room-replying-to-overlay)
    (delete-overlay leman-room-replying-to-overlay))
  (setf leman-room-replying-to-overlay nil))

(defun leman-room-compose-highlight (compose-buffer)
  "Make `leman-room-with-highlighted-event-at' persistent while COMPOSE-BUFFER exists."
  (when-let ((overlay leman-room-replying-to-overlay))
    ;; Prevent `leman-room-with-highlighted-event-at' from deleting the overlay:
    (setq leman-room-replying-to-overlay nil)
    ;; Instead, make it exist for the lifetime of the compose buffer:
    (cl-flet ((delete-overlay ()
                (when (overlayp overlay)
                  (delete-overlay overlay))))
      (with-current-buffer compose-buffer
        (add-hook 'kill-buffer-hook #'delete-overlay nil :local)))))

;;;;; Event formatting

;; NOTE: When adding specs, also add them to docstring
;; for `leman-room-message-format-spec'.

(defvar leman-room-event-formatters nil
  "Alist mapping characters to event-formatting functions.
Each function is called with three arguments: the event, the
room, and the session.  See macro
`leman-room-define-event-formatter'.")

(defvar leman-room--format-message-margin-p nil
  "Set by margin-related event formatters.")

(defvar leman-room--format-message-wrap-prefix nil
  "Set by margin-related event formatters.")

(defvar leman-room--format-spec-active nil
  "Format spec being expanded by `leman-room--format-message'.
Bound to nil when an event body is formatted directly, which
implies a header-style layout.")

(defmacro leman-room-define-event-formatter (char docstring &rest body)
  "Define an event formatter for CHAR with DOCSTRING and BODY.
BODY is wrapped in a lambda form that binds `event', `room', and
`session', and the lambda is added to the variable
`leman-room-event-formatters', which see."
  (declare (indent defun)
           (debug (characterp stringp def-body)))
  `(setf (alist-get ,char leman-room-event-formatters nil nil #'equal)
         (lambda (event room session)
           ,docstring
           ,@body)))

(leman-room-define-event-formatter ?L
  "Text before this is shown in the left margin."
  (ignore event room session)
  (setf leman-room--format-message-margin-p t)
  (propertize " " 'left-margin-end t))

(leman-room-define-event-formatter ?R
  "Text after this is shown in the right margin."
  (ignore event room session)
  (setf leman-room--format-message-margin-p t)
  (propertize " " 'right-margin-start t))

(leman-room-define-event-formatter ?W
  "Text before this is the length of the event's wrap-prefix.
This emulates the effect of using the left margin (the \"%L\"
spec) without requiring all events to use the same margin width."
  (ignore event room session)
  (setf leman-room--format-message-wrap-prefix t)
  (propertize " " 'wrap-prefix-end t))

;; FIXME(v0.12): The quote-end may be detected in the wrong position when, e.g. a link is
;; in the middle of the quoted part.  We need to search backward from the end to find
;; where the quote face finally ends.

(leman-room-define-event-formatter ?b
  "Plain-text body content."
  ;; NOTE: `save-match-data' is required around calls to `leman-room--format-message-body'.
  (let* ((body (save-match-data
                 (leman-room--format-message-body event session :formatted-p nil)))
         (body-length (length body))
         (face (leman-room--event-body-face event room session))
         (quote-start (leman--text-property-search-forward 'face
                        (lambda (value)
                          (pcase value
                            ('leman-room-quote t)
                            ((pred listp) (member 'leman-room-quote value))))
                        body))
         (quote-end (when quote-start
                      (leman--text-property-search-backward 'face
                        (lambda (value)
                          (pcase value
                            ('leman-room-quote t)
                            ((pred listp) (member 'leman-room-quote value))))
                        body))))
    (add-face-text-property (or quote-end 0) body-length face 'append body)
    (when leman-room-prism-addressee
      (leman-room--add-member-face body room))
    body))

(leman-room-define-event-formatter ?B
  "Formatted body content (i.e. rendered HTML)."
  (let* ((body (save-match-data
                 (leman-room--format-message-body event session)))
         (body-length (length body))
         (face (leman-room--event-body-face event room session))
         (quote-start (leman--text-property-search-forward 'face
                        (lambda (value)
                          (pcase value
                            ('leman-room-quote t)
                            ((pred listp) (member 'leman-room-quote value))))
                        body))
         (quote-end (when quote-start
                      (leman--text-property-search-backward 'face
                        (lambda (value)
                          (pcase value
                            ('leman-room-quote t)
                            ((pred listp) (member 'leman-room-quote value))))
                        body :start (length body)))))
    (add-face-text-property (or quote-end 0) body-length face 'append body)
    (when leman-room-prism-addressee
      (leman-room--add-member-face body room))
    body))

(leman-room-define-event-formatter ?i
  "Event ID."
  ;; Probably only useful for debugging, so might remove later.
  (ignore room session)
  (leman-event-id event))

(leman-room-define-event-formatter ?o
  "Room avatar."
  (ignore event session)
  (or (alist-get 'room-list-avatar (leman-room-local room)) ""))

(leman-room-define-event-formatter ?O
  "Room display name."
  (ignore event session)
  (let ((room-name (propertize (or (leman-room-display-name room)
                                   (leman--room-display-name room))
                               'face 'leman-room-name
                               'help-echo (or (leman-room-canonical-alias room)
                                              (leman-room-id room)))))
    ;; HACK: This will probably only be used in the notifications buffers, anyway.
    (when leman-notify-limit-room-name-width
      (setf room-name (truncate-string-to-width room-name leman-notify-limit-room-name-width
                                                nil nil leman-room-ellipsis)))
    room-name))

;; NOTE: In ?s and ?S, we add nearly-invisible ASCII unit-separator characters ("​")
;; to prevent, e.g. `dabbrev-expand' from expanding display names with body text.

(leman-room-define-event-formatter ?s
  "Sender MXID."
  (ignore room session)
  (concat (propertize (leman-user-id (leman-event-sender event))
                      'face 'leman-room-user)
          "​"))

(leman-room-define-event-formatter ?S
  "Sender display name."
  (ignore session)
  (pcase-let ((sender (leman--format-user (leman-event-sender event) room))
              ((cl-struct leman-room (local (map buffer))) room))
    ;; NOTE: When called from an `leman-notify' function, ROOM may have no buffer.  In
    ;; that case, just use the current buffer (which should be a temp buffer used to
    ;; format the event).
    (with-current-buffer (or buffer (current-buffer))
      (when leman-room-sender-in-left-margin
        ;; Sender in left margin, after the shield marker: pad or
        ;; truncate so the whole margin content fits exactly.
        (let ((margin-width (- leman-room-left-margin-width
                               (if (leman-room--line-shield-p event) 1 0))))
          (setf sender
                (if (< (string-width sender) margin-width)
                    ;; Using :align-to or :width space display properties doesn't
                    ;; seem to have any effect in the margin, so we make a string.
                    (concat (make-string (- margin-width (string-width sender))
                                         ? )
                            sender)
                  ;; String wider than margin: truncate it.
                  (leman-room--concat-property
                    (truncate-string-to-width sender margin-width nil nil "…")
                    'help-echo (concat sender " ")))))))
    ;; NOTE: I'd like to add a help-echo function to display the sender ID, but the Emacs
    ;; manual says that there is currently no way to make text in the margins mouse-sensitive.
    ;; So `leman--format-user' returns a string propertized with `help-echo' as a string.
    (concat sender "​")))

(leman-room-define-event-formatter ?r
  "Reactions."
  (ignore session)
  (leman-room--format-reactions event room))

(leman-room-define-event-formatter ?T
  "Thread summary."
  (ignore session)
  (leman-room--format-thread-chip event room))

(leman-room-define-event-formatter ?t
  "Timestamp."
  (ignore room session)
  (let* ((seconds (/ (leman-event-origin-server-ts event) 1000))
         (format leman-room-timestamp-format))
    (when (and leman-room-timestamp-show-day
               ;; Only qualify time-only formats; a format that
               ;; already shows a date needs no qualification.
               (not (string-match-p "%Y\\|%B\\|%b\\|%d" format)))
      (let ((days (- (time-to-days (seconds-to-time seconds))
                     (time-to-days nil))))
        (setf format (pcase days
                       (0 format)
                       (1 (concat "Yesterday " format))
                       (_ (concat "%a %d %b " format))))))
    (propertize (format-time-string format seconds)
                'face 'leman-room-timestamp
                'help-echo (format-time-string "%Y-%m-%d %H:%M:%S"
                                               seconds))))

(defconst leman-room-variable-pitch-face (or (and (facep 'shr-text) 'shr-text)
                                             'variable-pitch)
  "May be used when formatting plain-text messages.

If user option `leman-room-use-variable-pitch' is non-nil, this
face is applied to plain-text messages for visual consistency
with HTML messages (which will be rendered by shr.el with
`shr-use-fonts' enabled).

The `shr-text' face was added in Emacs 29.1.  Prior to that,
shr.el used the `variable-pitch' face directly.")

(defun leman-room--event-body-face (event room session)
  "Return face definition for EVENT in ROOM on SESSION."
  (ignore room)  ;; Unused for now, but keeping for consistency.
  ;; This used to be a macro in --format-message, which is probably better for
  ;; performance, but using a function is clearer, and avoids premature optimization.
  (pcase-let* (((cl-struct leman-event sender
                           (content (map msgtype format ('m.new_content new-content)))
                           (unsigned (map ('redacted_by unsigned-redacted-by)))
                           (local (map ('redacted-by local-redacted-by))))
                event)
               ((cl-struct leman-user (id sender-id)) sender)
               ((cl-struct leman-session user) session)
               ((cl-struct leman-user (id user-id)) user)
               (self-message-p (equal sender-id user-id))
               (type-face (pcase msgtype
                            ("m.emote" 'leman-room-message-emote)
                            (_ 'leman-room-message-text)))
               (context-face (cond (self-message-p
                                    'leman-room-self-message)
                                   ((or (leman-room--event-mentions-user-p event user)
                                        (leman--event-mentions-room-p event))
                                    'leman-room-mention)))
               (prism-color (unless self-message-p
                              (when (eq 'both leman-room-prism)
                                (or (leman-user-message-color sender)
                                    (setf (leman-user-message-color sender)
                                          (let ((message-color (color-desaturate-name (leman--user-color sender)
                                                                                      leman-room-prism-message-desaturation)))
                                            (if (leman--color-dark-p (color-name-to-rgb (face-background 'default)))
                                                (color-lighten-name message-color leman-room-prism-message-lightening)
                                              (color-darken-name message-color leman-room-prism-message-lightening))))))))
               (redacted-face (when (or local-redacted-by unsigned-redacted-by)
                                'leman-room-redacted))
               ;; For visual consistency, apply the variable-pitch `shr-text' face to
               ;; non-HTML messages when `leman-room-use-variable-pitch' is non-nil.
               ;; (HTML messages are fontified by shr itself.)
               (shr-text-face (when (and leman-room-use-variable-pitch
                                         (not (equal (or format (alist-get 'format new-content))
                                                     "org.matrix.custom.html")))
                                leman-room-variable-pitch-face))
               (body-face (list :inherit (delq nil (list redacted-face context-face type-face shr-text-face)))))
    (if prism-color
        (plist-put body-face :foreground prism-color)
      body-face)))

(defun leman-room--user-named (member-name buffer room)
  "Return the user in ROOM whose displayname is MEMBER-NAME.
Searches the events visible in ROOM's BUFFER for a sender whose
displayname in ROOM matches MEMBER-NAME.  Returns nil if no such
sender is found."
  ;; HACK: Since we don't currently keep a list of all members in a
  ;; room, we look to see if this displayname has any mentions in the
  ;; room so far.
  (save-match-data
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (cl-labels ((found-sender-p (ewoc-data)
                      (when (leman-event-p ewoc-data)
                        (equal member-name
                               (gethash (leman-event-sender ewoc-data) (leman-room-displaynames room))))))
          (cl-loop with regexp = (regexp-quote member-name)
                   while (re-search-forward regexp nil t)
                   ;; NOTE: I don't know why, but sometimes the regexp
                   ;; search ends on a non-event line, like a timestamp
                   ;; header, so for now we just try to handle that case.
                   for maybe-event = (ewoc-data (ewoc-locate leman-ewoc))
                   when (found-sender-p maybe-event)
                   return (leman-event-sender maybe-event)))))))

(defun leman-room--add-member-face (string room)
  "Add member faces in ROOM to STRING.
If STRING begins with the name of a member in ROOM followed by a
colon or comma (as if STRING is a message addressing that
member), apply that member's displayname color face to that part
of the string.

Note that, if ROOM has no buffer, STRING is returned unchanged."
  ;; This only looks for a member name at the beginning of the string.  It would be neat to add
  ;; colors to every member mentioned in a message, but that would probably not perform well.

  ;; NOTE: This function may be called by `leman-notify' functions even when the room has
  ;; no buffer, and this function is designed to use events in a room buffer to more
  ;; quickly find the data it needs, so, for now, if the room has no buffer, we return
  ;; STRING unchanged.
  (pcase-let (((cl-struct leman-room (local (map buffer))) room))
    (if (buffer-live-p buffer)
        (save-match-data
          ;; This function may be called from a chain of others that use the match data, so
          ;; rather than depending on all of them to save the match data, we do it here.
          ;; FIXME: Member names containing spaces aren't matched.  Can this even be fixed reasonably?
          (when (string-match (rx bos (group (1+ (not blank))) (or ":" ",") (1+ blank)) string)
            (when-let* ((member-name (match-string 1 string))
                        (user (leman-room--user-named member-name buffer room))
                        (prism-color (or (leman-user-color user)
                                         (setf (leman-user-color user)
                                               (leman-room--user-color user)))))
              (add-face-text-property (match-beginning 1) (match-end 1)
                                      (list :foreground prism-color) nil string))))
      ;; Room has no buffer: return STRING as-is.
      string)))

;;;; Bookmark support

;; Especially useful with Burly: <https://github.com/alphapapa/burly.el>

(require 'bookmark)

(defun leman-room-bookmark-make-record ()
  "Return a bookmark record for the current `leman-room' buffer."
  (pcase-let* (((cl-struct leman-room (id room-id) canonical-alias display-name) leman-room)
               ((cl-struct leman-session user) leman-session)
               ((cl-struct leman-user (id session-id)) user))
    ;; MAYBE: Support bookmarking specific events in a room.
    (list (concat "Leman room: " display-name " (" canonical-alias ")")
          (cons 'session-id session-id)
          (cons 'room-id room-id)
          (cons 'handler #'leman-room-bookmark-handler))))

(defun leman-room-bookmark-handler (bookmark)
  "Show Leman room buffer for BOOKMARK."
  (pcase-let* ((`(,_name . ,(map session-id room-id)) bookmark)
               (session (leman-aprog1
                            (alist-get session-id leman-sessions nil nil #'equal)
                          (unless it
                            ;; MAYBE: Automatically connect.
                            (user-error "Session %s not connected: call `leman-connect' first" session-id))))
               (room (leman-aprog1
                         (leman-afirst (equal room-id (leman-room-id it))
                           (leman-session-rooms session))
                       (cl-assert it nil "Room %S not found on session %S" room-id session-id))))
    (leman-view-room room session)
    ;; HACK: Put point at the end of the room buffer.  This seems unusually difficult,
    ;; apparently because the bookmark library itself moves point after jumping to a
    ;; bookmark.  My attempts at setting the buffer's and window's points after calling
    ;; `leman-view-room' have had no effect.  `bookmark-after-jump-hook' sounds ideal, but
    ;; it does not seem to actually get run, so we use a timer that runs immediately after
    ;; `bookmark-jump' returns.
    (run-at-time nil nil (lambda ()
                           (goto-char (point-max))))))

;;;; Commands

(defun leman-room-override-name (name room session)
  "Set display NAME override for ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  If NAME is the empty string, remove
the override.

Sets account-data event of type
\"org.matrix.msc3015.m.room.name.override\".  This name is only
used by clients that respect this proposed override.  See
<https://github.com/matrix-org/matrix-spec-proposals/pull/3015#issuecomment-1451017296>."
  (interactive
   (leman-with-room-and-session
     (let* ((prompt (format "Set name override (%s): " (leman--format-room leman-room)))
            (name (read-string prompt nil nil (leman-room-display-name leman-room))))
       (list name leman-room leman-session))))
  (leman-put-account-data session "org.matrix.msc3015.m.room.name.override"
    (if (string-empty-p name)
        ;; `json-encode' wants an empty hash table to represent an empty map.  And
        ;; apparently there's no way to DELETE account-data events, so we have to re-PUT
        ;; it with empty content.
        (make-hash-table)
      (leman-alist "name" name))
    :room room))

(defun leman-room--redisplay ()
  "Redisplay events in all open room buffers."
  (dolist (buffer (buffer-list))
    (when (eq 'leman-room-mode (buffer-local-value 'major-mode buffer))
      (with-current-buffer buffer
        (let ((window-start (when (get-buffer-window buffer)
                              (window-start (get-buffer-window buffer)))))
          (save-excursion
            (ewoc-refresh leman-ewoc))
          (when window-start
            (setf (window-start (get-buffer-window buffer)) window-start)))))))

(defun leman-room-flush-colors ()
  "Flush generated username/message colors.
Also, redisplay events in all open buffers.  The colors will be
regenerated according to the current background color.  Helpful
when switching themes or adjusting `leman-prism' options."
  (interactive)
  (cl-loop for user being the hash-values of leman-users
           do (setf (leman-user-color user) nil
                    (leman-user-message-color user) nil))
  (leman-room--redisplay)
  ;; Flush notify-background-color colors.
  (cl-loop for (_id . session) in leman-sessions
           do (cl-loop for room in (leman-session-rooms session)
                       do (setf (alist-get 'notify-background-color (leman-room-local room)) nil)))
  ;; NOTE: The notifications buffer can't be refreshed because each event is from a
  ;; different room, and the `leman-room' variable is unset in the buffer.

  ;; (when-let (buffer (get-buffer "*Leman Notifications*"))
  ;;   (with-current-buffer buffer
  ;;     (ewoc-refresh leman-ewoc)))
  )

(defun leman-room--find-room-in-session (room-id room-alias session)
  "Return room in SESSION matching ROOM-ID or ROOM-ALIAS, if any."
  (or (and room-id (cl-find room-id (leman-session-rooms session)
                            :key #'leman-room-id :test #'equal))
      (and room-alias (cl-find room-alias (leman-session-rooms session)
                               :key #'leman-room-canonical-alias :test #'equal))))

(defun leman-room--browse-url-in-browser (url args)
  "Open URL in the web browser, bypassing Leman's matrix.to handler.
ARGS are passed to `browse-url'."
  (let ((handler (cons leman-room-matrix.to-url-regexp #'leman-room-browse-url)))
    ;; Note that `browse-url-handlers' was added in 28.1; prior to that
    ;; `browse-url-browser-function' served double-duty.
    ;; TODO: Remove compat code when requiring Emacs >=28.
    ;; (See also `leman-room--set-browse-url-handler'.)
    (cond ((boundp 'browse-url-handlers)
           (let ((browse-url-handlers (remove handler browse-url-handlers)))
             (apply #'browse-url url args)))
          ((consp browse-url-browser-function)
           (let ((browse-url-browser-function (remove handler browse-url-browser-function)))
             (apply #'browse-url url args)))
          (t
           (apply #'browse-url url args)))))

(defun leman-room-browse-url (url &rest args)
  "Browse URL, using Leman for matrix.to URLs when possible.
Otherwise, fall back to `browse-url'.  When called outside of an
`leman-room' buffer, the variable `leman-session' must be bound
to the session in which to look for URL's room and event.  ARGS
are passed to `browse-url'."
  (interactive)
  (if (not (string-match leman-room-matrix.to-url-regexp url))
      ;; Not a matrix.to URL: leave it to the browser.
      (leman-room--browse-url-in-browser url args)
    ;; NOTE: Room IDs and event IDs in matrix.to URLs may be
    ;; percent-encoded (e.g. "!"/"#"/"$" as "%21"/"%23"/"%24").  All
    ;; groups must be extracted before unhexing, since that clobbers
    ;; the match data.
    (let* ((target-string (match-string 1 url))
           (event-string (match-string 2 url))
           (target (url-unhex-string target-string))
           (event-id (when event-string
                       (url-unhex-string event-string)))
           (room-id (when (string-prefix-p "!" target) target))
           (room-alias (when (string-prefix-p "#" target) target))
           ;; Prefer a joined room in the current session, then one in
           ;; any other session.  FOUND is a (ROOM . SESSION) cons.
           (found (or (when-let* ((session leman-session)
                                  (room (leman-room--find-room-in-session
                                         room-id room-alias session)))
                        (cons room session))
                      (cl-loop for (_id . session) in leman-sessions
                               for room = (leman-room--find-room-in-session
                                           room-id room-alias session)
                               when room
                               return (cons room session)))))
      (if found
          (progn
            ;; Found a joined room: view it and find the event.
            (pcase-let ((`(,room . ,session) found))
              (leman-view-room room session)
              (when event-id
                (leman-room-find-event event-id))))
        (pcase target
          ;; User links aren't handled yet; leave them to the browser.
          ((pred (string-prefix-p "@"))
           (leman-room--browse-url-in-browser url args))
          (_
           ;; Room not joined: offer to join it or load link in browser.
           (pcase-exhaustive
               (cadr (leman--read-multiple-choice
                      (format "Room <%s> not joined on current session.  Join it, or load link with browser?"
                              (or room-alias room-id))
                      '((?j "join" "Join room in Léman")
                        (?w "web browser" "Open URL in web browser"))
                      "\
You are not currently joined to that room.  You can either join the room
in Léman, or visit the link URL in your web browser."))
             ("join"
              (leman-join-room (or room-alias room-id) leman-session
                               :then (when event-id
                                       (lambda (room session)
                                         (leman-view-room room session)
                                         (leman-room-find-event event-id)))))
             ("web browser"
              (leman-room--browse-url-in-browser url args)))))))))

(defun leman-room-find-event (event-id)
  "Go to EVENT-ID in current buffer."
  (interactive)
  (cl-labels ((goto-event (event-id)
                (if-let ((position (leman-room--event-position event-id)))
                    (progn (push-mark)
                           (goto-char position))
                  (user-error "Event %s is not shown in this room" event-id))))
    (if-let ((event (or (cl-find event-id (leman-room-timeline leman-room)
                                 :key #'leman-event-id :test #'equal)
                        (cl-find event-id (leman-room-state leman-room)
                                 :key #'leman-event-id :test #'equal))))
        (if-let ((root-id (leman--event-thread-root-id event leman-session)))
            ;; A thread reply: not shown in the room, but in its thread.
            (leman-room--view-thread root-id :goto-event-id event-id)
          ;; Found event in timeline: it should be in the EWOC, so go to it.
          (goto-event event-id))
      ;; Event not found in timeline: try to retro-load it.
      (message "Event %s not seen in current room.  Looking in history..." event-id)
      (let ((room leman-room))
        (leman-room-retro-to leman-room leman-session event-id
          ;; TODO: Add an ELSE argument to `leman-room-retro-to' and use it to give
          ;; a useful error here.
          :then (lambda ()
                  (with-current-buffer (alist-get 'buffer (leman-room-local room))
                    (leman-room-find-event event-id))))))))

(defun leman-room-set-composition-format (&optional localp)
  "Set message composition format.
If LOCALP (interactively, with prefix), set in current room's
buffer.  Sets `leman-room-send-message-filter'."
  (interactive (list current-prefix-arg))
  (let* ((formats (list (cons "Plain-text" nil)
                        (cons "Org-mode" #'leman-room-send-org-filter)))
         (selected-name (completing-read "Composition format: " formats nil 'require-match nil nil
                                         leman-room-send-message-filter))
         (selected-filter (alist-get selected-name formats nil nil #'equal)))
    (if localp
        (setq-local leman-room-send-message-filter selected-filter)
      (setq leman-room-send-message-filter selected-filter))))

(defun leman-room-set-message-format (format-spec)
  "Set `leman-room-message-format-spec' in current buffer to FORMAT-SPEC.
Interactively, prompts for the spec using suggested values of the
option."
  (interactive (list (let* ((choices (thread-last
                                       (get 'leman-room-message-format-spec 'custom-type)
                                       cdr
                                       (seq-filter (lambda (it)
                                                     (eq (car it) 'const)))
                                       (mapcar (lambda (it)
                                                 (cons (nth 2 it) (nth 3 it))))))
                            (choice (completing-read "Format: " (mapcar #'car choices))))
                       (or (alist-get choice choices nil nil #'equal)
                           choice))))
  (cl-assert leman-ewoc)
  (leman-room-message-format-spec-setter 'leman-room-message-format-spec format-spec 'local)
  (setf left-margin-width leman-room-left-margin-width
        right-margin-width leman-room-right-margin-width)
  (set-window-margins nil left-margin-width right-margin-width)
  (if leman-room-sender-in-headers
      (leman-room--insert-sender-headers leman-ewoc)
    (ewoc-filter leman-ewoc (lambda (node-data)
                              ;; Return non-nil for nodes that should stay.
                              (not (or (leman-user-p node-data)
                                       (leman-room-sender-header-p node-data))))))
  (leman-room--insert-day-separators leman-ewoc)
  (ewoc-refresh leman-ewoc))

(defun leman-room-set-topic (session room topic)
  "Set ROOM's TOPIC on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  (interactive
   (leman-with-room-and-session
     (list leman-session leman-room
           (read-string (format "New topic (%s): "
                                (leman-room-display-name leman-room))
                        (leman-room-topic leman-room) nil nil 'inherit-input-method))))
  (pcase-let* (((cl-struct leman-room (id room-id) display-name) room)
               (endpoint (format "rooms/%s/state/m.room.topic" (url-hexify-string room-id)))
               (data (leman-alist "topic" topic)))
    (leman-api session endpoint :method 'put :data (json-encode data)
      :then (lambda (_data)
              (message "Topic set (%s): %s" display-name topic)))))

(defun leman-room--encrypted-file-object (file-info content-uri)
  "Return the spec's EncryptedFile object for FILE-INFO and CONTENT-URI.
FILE-INFO is `leman-e2ee-encrypt-file''s response; CONTENT-URI is
the mxc:// URI of the uploaded ciphertext."
  (pcase-let* (((map ('key key) ('iv iv) ('sha256 sha256)) file-info))
    (leman-alist "url" content-uri
                 "v" "v2"
                 "key" (leman-alist "kty" "oct"
                                    "alg" "A256CTR"
                                    "k" key
                                    "ext" t
                                    "key_ops" (list "encrypt" "decrypt"))
                 "iv" iv
                 "hashes" (leman-alist "sha256" sha256))))

(cl-defun leman-room-send-file (file body room session
                                     &key (msgtype "m.file")
                                     (thread-root-id
                                      (leman-room--current-thread-root-id room)))
  "Send FILE to ROOM on SESSION, using message BODY and MSGTYPE.
THREAD-ROOT-ID is as in `leman-room-send-message'.
In an encrypted room, FILE is encrypted before upload (spec:
\"Sending encrypted attachments\"): the ciphertext is uploaded and
the event references it with a \"file\" object carrying the key,
IV, and hash, Megolm-encrypted like any other message content.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  ;; TODO: Support URLs to remote files.
  (interactive
   (leman-with-room-and-session
     (leman-room-with-typing
       (let* ((file (read-file-name (format "Send file (%s): " (leman-room-display-name leman-room))
                                    nil nil 'confirm))
              (body (leman-room-read-string
                     (format "Message body (%s): " (leman-room-display-name leman-room))
                     (file-name-nondirectory file) 'file-name-history nil 'inherit-input-method)))
         (list file body leman-room leman-session)))))
  ;; NOTE: The typing notification won't be quite right, because it'll be canceled while waiting
  ;; for the file to upload.  It would be awkward to handle that, so this will do for now.
  (when (yes-or-no-p (format "Upload file %S to room %S? "
                             file (leman-room-display-name room)))
    (pcase-let* ((filename (file-name-nondirectory file))
                 (extension (or (file-name-extension file) ""))
                 (mime-type (mailcap-extension-to-mime extension))
                 (size (file-attribute-size (file-attributes file)))
                 ;; E2EE: the file must be encrypted BEFORE upload
                 ;; (the homeserver must never see the plaintext), so
                 ;; the agent is required up front: failing here means
                 ;; nothing plaintext was uploaded.
                 (agent (and (leman-room--encrypted-p room)
                             leman-encrypt-send-content-function
                             (leman-session-e2ee session)))
                 (encrypted-file-info
                  (when (leman-room--encrypted-p room)
                    (unless agent
                      (signal 'leman-e2ee-error
                              (list "encrypt"
                                    (format "room %s is encrypted but no E2EE agent is running; see M-x leman-e2ee-status"
                                            (leman-room-id room)))))
                    (let ((encrypted (make-temp-file "leman-encrypt-"))
                          encrypted-info)
                      (unwind-protect
                          (progn
                            (setf encrypted-info
                                  (leman-e2ee-encrypt-file agent file encrypted)
                                  file encrypted)
                            encrypted-info)
                        ;; Once encryption succeeded this file is owned
                        ;; by the upload callbacks below.  On failure,
                        ;; remove the empty or partial ciphertext now.
                        (unless encrypted-info
                          (ignore-errors (delete-file encrypted)))))))
                 (data `(file ,file)))
      (leman-upload session :data data
        ;; The event's filename is Megolm-encrypted, but this upload
        ;; parameter is not.  Do not disclose it to the homeserver.
        :filename (unless encrypted-file-info filename)
        :content-type (if encrypted-file-info "application/octet-stream" mime-type)
        :then (lambda (data)
                (unwind-protect
                    (progn
                      (message "Uploaded file %S.  Sending message..." filename)
                      (pcase-let* (((map ('content_uri content-uri)) data)
                                   ((cl-struct leman-room (id room-id)) room)
                                   ;; Per spec: "file" (an EncryptedFile)
                                   ;; replaces "url" for encrypted
                                   ;; attachments.
                                   (media-entry (if encrypted-file-info
                                                    (cons "file" (leman-room--encrypted-file-object
                                                                  encrypted-file-info content-uri))
                                                  (cons "url" content-uri)))
                                   (content (cons media-entry
                                                  (leman-alist "msgtype" msgtype
                                                               "body" body
                                                               "filename" filename
                                                               "info" (rassq-delete-all
                                                                       nil (leman-alist "mimetype" mime-type
                                                                                        "size" size)))))
                                   (content (if thread-root-id
                                                (leman-room--add-thread-relation
                                                 content thread-root-id room session)
                                              content))
                                   (event-type "m.room.message"))
                        ;; E2EE: Megolm-encrypt the message content like any
                        ;; other message (the file key must not be visible
                        ;; to the homeserver).
                        (when leman-encrypt-send-content-function
                          (pcase-let ((`(,encrypted-content . ,encrypted-type)
                                       (funcall leman-encrypt-send-content-function session room content)))
                            (setf content encrypted-content
                                  event-type encrypted-type)))
                        (leman-api session (format "rooms/%s/send/%s/%s"
                                                   (url-hexify-string room-id) event-type
                                                   (leman--update-transaction-id session))
                          :method 'put :data (json-encode content)
                          :then (apply-partially #'leman-room-send-event-callback
                                                 :room room :session session :content content :data))))
                  (when encrypted-file-info
                    (ignore-errors (delete-file file)))))
        :else (lambda (error)
                (unwind-protect
                    (leman-api-error error)
                  (when encrypted-file-info
                    (ignore-errors (delete-file file)))))))))

(defun leman-room-send-image (file body room session)
  "Send image FILE to ROOM on SESSION, using message BODY.
Interactively, with prefix, prompt for room and session,
otherwise use current room."
  ;; TODO: Support URLs to remote files.
  (interactive
   (leman-with-room-and-session
     (leman-room-with-typing
       (let* ((file (read-file-name (format "Send image file (%s): " (leman-room-display-name leman-room))
                                    nil nil 'confirm))
              (body (leman-room-read-string
                     (format "Message body (%s): " (leman-room-display-name leman-room))
                     (file-name-nondirectory file) 'file-name-history nil 'inherit-input-method)))
         (list file body leman-room leman-session)))))
  (leman-room-send-file file body room session :msgtype "m.image"))

(defun leman-room-dnd-upload-file (uri _action)
  "Upload the file as specified by URI to the current room."
  (when-let ((file (dnd-get-local-file-name uri t)))
    (leman-room-send-file file (file-name-nondirectory file) leman-room leman-session
                          :msgtype (if (string-prefix-p "image/" (mailcap-file-name-to-mime-type file))
                                       "m.image"
                                     "m.file"))))

(cl-defun leman-room-join (id-or-alias session &key then via)
  "Join room by ID-OR-ALIAS on SESSION.
THEN may be a function to call after joining the room (and when
`leman-room-join-view-buffer' is non-nil, after viewing the room
buffer).  It receives two arguments, the room and the session.
VIA may be a list of server names through which to join, which
the homeserver needs when it cannot tell them from the room ID
(e.g. room IDs without a server part)."
  (interactive (list (read-string "Join room (ID or alias): ")
                     (or leman-session
                         (leman-complete-session))))
  (cl-assert id-or-alias) (cl-assert session)
  (unless (string-match-p
           ;; According to tulir in #matrix-dev:matrix.org, ": is not
           ;; allowed in the localpart, all other valid unicode is
           ;; allowed.  (user ids and room ids are the same over
           ;; federation).  it's mostly a lack of validation in
           ;; synapse (arbitrary unicode isn't intentionally allowed,
           ;; but it's not disallowed either)".  See
           ;; <https://matrix.to/#/!jxlRxnrZCsjpjDubDX:matrix.org/$Cnb53UQdYnGFizM49Aje_Xs0BxVdt-be7Dnm7_k-0ho>.
           ;; Also, some homeservers (e.g. Conduit) generate room IDs
           ;; without a server name part, so the server part is
           ;; optional; the server still does the authoritative
           ;; validation.
           (rx bos (or "#" "!") (1+ (not (any ":")))
               (optional ":" (1+ (not (any ":")))))
           id-or-alias)
    (user-error "Invalid room ID or alias (use, e.g. \"#ROOM-ALIAS:SERVER\")"))
  (let ((endpoint (format "join/%s" (url-hexify-string id-or-alias)))
        ;; "server_name" is the older name of "via"; servers only
        ;; implementing one of them ignore the other.
        (params (when via
                  (list (cons "via" via) (cons "server_name" via)))))
    (leman-api session endpoint :method 'post :data "{}" :params params
      :then (lambda (data)
              ;; NOTE: This generates a symbol and sets its function value to a lambda
              ;; which removes the symbol from the hook, removing itself from the hook.
              ;; TODO: When requiring Emacs 27, use `letrec'.
              (pcase-let* (((map ('room_id room-id)) data)
                           (then-fns (delq nil
                                           (list (when leman-room-join-view-buffer
                                                   (lambda (room session)
                                                     (leman-view-room room session)))
                                                 then)))
                           (then-fn-symbol (gensym (format "leman-join-%s" id-or-alias)))
                           (then-fn (lambda (session)
                                      (when-let ((room (cl-loop for room in (leman-session-rooms session)
                                                                when (equal room-id (leman-room-id room))
                                                                return room)))
                                        ;; In case the join event is not in this next sync
                                        ;; response, make sure the room is found before removing
                                        ;; the function and joining the room.
                                        (remove-hook 'leman-sync-callback-hook then-fn-symbol)
                                        ;; FIXME: Probably need to unintern the symbol.
                                        (dolist (fn then-fns)
                                          (funcall fn room session))))))
                (setf (symbol-function then-fn-symbol) then-fn)
                (add-hook 'leman-sync-callback-hook then-fn-symbol)
                (message "Joined room: %s" room-id)))
      :else (lambda (plz-error)
              (pcase-let* (((cl-struct plz-error response) plz-error)
                           ((cl-struct plz-response status body) response)
                           ((map error) (json-read-from-string body)))
                (if error
                    (error "Unable to join room %s: %s (HTTP %s)" id-or-alias error status)
                  (error "Unable to join room %s: %s %S" id-or-alias status plz-error)))))))
(defalias 'leman-join-room #'leman-room-join)

(defun leman-room--invite-servers (room)
  "Return the server names to join invited ROOM through.
They are those of the invite-state events' senders, the inviter's
first, as these servers are in the room."
  (cl-labels ((server-of (event)
                (let ((id (leman-user-id (leman-event-sender event))))
                  (when (string-match ":\\(.+\\)\\'" id)
                    (match-string 1 id)))))
    (let ((invite-events (cl-remove-if-not
                          (lambda (event)
                            (and (equal "m.room.member" (leman-event-type event))
                                 (equal "invite" (alist-get 'membership
                                                            (leman-event-content event)))))
                          (leman-room-invite-state room))))
      (delete-dups (delq nil (mapcar #'server-of
                                     (append invite-events
                                             (leman-room-invite-state room))))))))

(defun leman-room-goto-prev ()
  "Go to the previous message in buffer."
  (interactive)
  (if (>= (point) (- (point-max) 2))
      ;; Point is actually on the last event, but it doesn't appear to be: move point to
      ;; the beginning of that event.
      (ewoc-goto-node leman-ewoc (leman-room--ewoc-last-matching leman-ewoc #'leman-event-p))
    ;; Go to previous event.
    (leman-room-goto-next :next-fn #'ewoc-prev)))

(cl-defun leman-room-goto-next (&key (next-fn #'ewoc-next))
  "Go to the next message in buffer.
NEXT-FN is passed to `leman-room--ewoc-next-matching', which
see."
  (interactive)
  (if-let (node (leman-room--ewoc-next-matching leman-ewoc
                  (ewoc-locate leman-ewoc) #'leman-event-p next-fn))
      (ewoc-goto-node leman-ewoc node)
    (if (= (point) (point-max))
        ;; Already at end of buffer: signal error.
        (user-error "End of events")
      ;; Go to end-of-buffer so new messages will auto-scroll.
      (goto-char (point-max)))))

(defun leman-room-scroll-down-command ()
  "Scroll down, and load NUMBER earlier messages when at top."
  (interactive)
  (condition-case _err
      (scroll-down nil)
    (beginning-of-buffer
     (call-interactively #'leman-room-retro))))

(defun leman-room-mwheel-scroll (event)
  "Scroll according to EVENT, loading earlier messages when at top."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (mwheel-scroll event)
    (when (= (point-min) (window-start))
      (call-interactively #'leman-room-retro))))

;; TODO: Unify these retro-loading functions.

(cl-defun leman-room-retro
    (room session number &key buffer
          (then (apply-partially #'leman-room-retro-callback room session)))
  ;; FIXME: Naming things is hard.
  "Retrieve NUMBER older messages in ROOM on SESSION."
  (interactive (list leman-room leman-session
                     (cl-typecase current-prefix-arg
                       (null leman-room-retro-messages-number)
                       (list (read-number "Number of messages: "))
                       (number current-prefix-arg))
                     :buffer (current-buffer)))
  (cond
   (leman-room-retro-loading)
   ((map-elt (leman-room-local room) 'history-complete)
    (message "Leman: No earlier messages"))
   (t
    (pcase-let* (((cl-struct leman-room id prev-batch) room)
                 (endpoint (format "rooms/%s/messages" (url-hexify-string id))))
      ;; We use a timeout of 30, because sometimes the server can take a while to
      ;; respond, especially if loading, e.g. hundreds or thousands of events.
      (leman-api session endpoint :timeout 30
        :params (remq nil
                      (list (when prev-batch
                              (list "from" prev-batch))
                            (list "dir" "b")
                            (list "limit" (number-to-string number))
                            (list "filter" (json-encode leman-room-messages-filter))))
        :then then
        :else (lambda (plz-error)
                (when buffer
                  (with-current-buffer buffer
                    (setf leman-room-retro-loading nil)))
                (signal 'leman-api-error (list (format "Loading %s earlier messages failed" number)
                                               plz-error))))
      (message "Loading %s earlier messages..." number)
      (setf leman-room-retro-loading t)))))

(defun leman-room--prefetch-maybe (window _start)
  "Load earlier messages soon, if WINDOW's start is near its room's top.
See `leman-room-retro-prefetch'.  To be called in
`window-scroll-functions'."
  (let ((buffer (window-buffer window)))
    (when (and leman-room-retro-prefetch
               (not (buffer-local-value 'leman-room--prefetch-timer buffer)))
      (with-current-buffer buffer
        ;; Not from redisplay, which runs this function.
        (setf leman-room--prefetch-timer
              (run-with-timer 0.05 nil #'leman-room--prefetch buffer window))))))

(defun leman-room--prefetch (buffer window)
  "Load earlier messages in BUFFER, if WINDOW's start is near its top.
That is, if less than WINDOW's height of text is above its start."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setf leman-room--prefetch-timer nil)
      (when (and leman-room
                 (window-live-p window)
                 (eq buffer (window-buffer window))
                 (not leman-room-retro-loading)
                 (not (map-elt (leman-room-local leman-room) 'history-complete))
                 (< (count-lines (point-min) (window-start window))
                    (window-body-height window)))
        (leman-room-retro leman-room leman-session leman-room-retro-messages-number
                          :buffer buffer)))))

(cl-defun leman-room-retro-to (room session event-id &key then (batch-size 100) (limit 1000))
  "Retrieve messages in ROOM on SESSION back to EVENT-ID.
When event is found, call function THEN.  Search in batches of
BATCH-SIZE events up to a total of LIMIT."
  (declare (indent defun))
  (cl-assert
   ;; Ensure the event hasn't already been retrieved.
   (not (gethash event-id (leman-session-events session))))
  (let* ((total-retrieved 0)
         ;; TODO: Use letrec someday.
         (callback-symbol (gensym "leman-room-retro-to-callback-"))
         (callback (lambda (data)
                     (leman-room-retro-callback room session data)
                     (if (gethash event-id (leman-session-events session))
                         (progn
                           (message "Found event %S" event-id)
                           ;; FIXME: Probably need to unintern the symbol.
                           (when then
                             (funcall then)))
                       ;; FIXME: What if it hits the beginning of the timeline?
                       (if (>= (cl-incf total-retrieved batch-size) limit)
                           (message "%s older events retrieved without finding event %S"
                                    limit event-id)
                         (message "Looking back for event %S (%s/%s events retrieved)"
                                  event-id total-retrieved limit)
                         (leman-room-retro room session  batch-size
                                           :buffer (alist-get 'buffer (leman-room-local room))
                                           :then callback-symbol))))))
    (fset callback-symbol callback)
    (leman-room-retro room session batch-size
                      :buffer (alist-get 'buffer (leman-room-local room))
                      :then callback-symbol)))

(cl-defun leman-room-retro-to-token (room session from to
                                          &key (batch-size 100) (limit 1000))
  "Retrieve messages in ROOM on SESSION back from FROM to TO.
Retrieve batches of BATCH-SIZE up to total LIMIT.  FROM and TO
are sync batch tokens.  Used for, e.g. filling gaps in
\"limited\" sync responses."
  ;; NOTE: We don't set `leman-room-retro-loading' since the room may
  ;; not have a buffer.  This could theoretically allow a user to
  ;; overlap manual scrollback-induced loading of old messages with
  ;; this gap-filling loading, but that shouldn't matter, and probably
  ;; would be very rare, anyway.
  ;; A gap request may already have a response queued when the user
  ;; disconnects.  Its callback must not start the next page.
  (when (leman--session-connected-p session)
  (pcase-let* (((cl-struct leman-room id) room)
               (endpoint (format "rooms/%s/messages" (url-hexify-string id)))
               (then
                (lambda (data)
                  (when (leman--session-connected-p session)
                    (leman-room-retro-callback room session data
                                               :set-prev-batch nil)
                    (pcase-let* (((map end chunk) data))
                      ;; HACK: Comparing the END and TO tokens ought to
                      ;; work for determining whether we are done
                      ;; filling, but it isn't (maybe the server isn't
                      ;; returning the TO token as END when there are no
                      ;; more events), so instead we'll check the length
                      ;; of the chunk.
                      (unless (< (length chunk) batch-size)
                        ;; More pages remain to be loaded.
                        (let ((remaining-limit (- limit batch-size)))
                          (if (not (> remaining-limit 0))
                              ;; FIXME: This leaves a gap if it's larger than 1,000 events.
                              ;; Probably, the limit should be configurable, but it would be good
                              ;; to find some way to remember the gap and fill it if the user
                              ;; scrolls to it later (although that might be very awkward to do).
                              (display-warning 'leman-room-retro-to-token
                                               (format "Loaded events in %S (%S) without filling gap; not filling further"
                                                       (leman-room-display-name room)
                                                       (or (leman-room-canonical-alias room)
                                                           (leman-room-id room))))
                            ;; FIXME: Remove this message after further testing.
                            (message "Leman: Continuing to fill gap in %S (%S) (remaining limit: %s)"
                                     (leman-room-display-name room)
                                     (or (leman-room-canonical-alias room)
                                         (leman-room-id room))
                                     remaining-limit)
                            (leman-room-retro-to-token
                             room session end to :limit remaining-limit)))))))))
    ;; FIXME: Remove this message after further testing.
    (message "Leman: Filling gap in %S (%S)"
             (leman-room-display-name room)
             (or (leman-room-canonical-alias room)
                 (leman-room-id room)))
    (leman-api session endpoint :timeout 30
      :params (list (list "from" from)
                    (list "to" to)
                    (list "dir" "b")
                    (list "limit" (number-to-string batch-size))
                    (list "filter" (json-encode leman-room-messages-filter)))
      :then then
      :else (lambda (plz-error)
              (signal 'leman-api-error
                      (list (format "Filling gap in %S (%S) failed"
                                    (leman-room-display-name room)
                                    (or (leman-room-canonical-alias room)
                                        (leman-room-id room)))
                            plz-error)))))))

;; NOTE: `declare-function' doesn't recognize cl-defun forms, so this declaration doesn't work.
(declare-function leman--session-connected-p "leman" (session))
(declare-function leman--sync "leman" t t)
(defun leman-room-sync (session &optional force)
  "Sync SESSION (interactively, current buffer's).
If FORCE (interactively, with prefix), cancel any outstanding
sync requests.  Also, update any room list buffers."
  (interactive (list leman-session current-prefix-arg))
  (leman--sync session :force force)
  (cl-loop for buffer in (buffer-list)
           when (member (buffer-local-value 'major-mode buffer)
                        '(leman-room-list-mode leman-tabulated-room-list-mode))
           do (with-current-buffer buffer
                (revert-buffer))))

(defun leman-room-retry-decryption ()
  "Retry decryption of undecryptable events of the current session.
Events that failed to decrypt because their room keys had not
arrived yet (e.g. old messages fetched before importing keys with
`leman-e2ee-import-keys' or restoring a key backup) are decrypted
in place when this succeeds.  It also runs automatically after a
sync delivers room keys."
  (interactive)
  (unless (leman-session-e2ee leman-session)
    (user-error "Leman E2EE: no agent running (try reconnecting)"))
  (pcase-let* ((`(,decrypted . ,pending)
                (leman-e2ee--retry-decryption leman-session)))
    (leman-message "Leman E2EE: decrypted %s of %s undecryptable events (%s remaining)"
                   decrypted pending (- pending decrypted))))

(defun leman-room-view-event (event)
  "Pop up buffer showing details of EVENT (interactively, the one at point).
EVENT should be an `leman-event' or `leman-room-membership-events' struct."
  (interactive (list (ewoc-data (ewoc-locate leman-ewoc))))
  (require 'pp)
  (cl-labels ((event-alist (event)
                (leman-alist :id (leman-event-id event)
                             :sender (leman-user-id (leman-event-sender event))
                             :content (leman-event-content event)
                             :origin-server-ts (leman-event-origin-server-ts event)
                             :type (leman-event-type event)
                             :state-key (leman-event-state-key event)
                             :unsigned (leman-event-unsigned event)
                             :receipts (leman-event-receipts event)
                             :local (leman-event-local event))))
    (let* ((buffer-name (format "*Leman event: %s*"
                                (cl-typecase event
                                  (leman-room-membership-events "[multiple events]")
                                  (leman-event (leman-event-id event)))))
           (event (cl-typecase event
                    (leman-room-membership-events
                     (mapcar #'event-alist (leman-room-membership-events-events event)))
                    (leman-event (event-alist event))))
           (inhibit-read-only t))
      (with-current-buffer (get-buffer-create buffer-name)
        (erase-buffer)
        (pp event (current-buffer))
        (view-mode)
        (pop-to-buffer (current-buffer))))))

(defun leman-room-dispatch-new-message ()
  "Write a new message in accordance with `leman-room-compose-method'."
  (interactive)
  (call-interactively
   (cl-case leman-room-compose-method
     (compose-buffer 'leman-room-compose-message)
     (t 'leman-room-send-message))))

(defun leman-room-dispatch-new-message-alt ()
  "Inverse of `leman-room-dispatch-new-message'."
  (interactive)
  (call-interactively
   (cl-case leman-room-compose-method
     (compose-buffer 'leman-room-send-message)
     (t 'leman-room-compose-message))))

(defun leman-room-dispatch-edit-message ()
  "Edit a message in accordance with `leman-room-compose-method'."
  (interactive)
  (call-interactively
   (cl-case leman-room-compose-method
     (compose-buffer 'leman-room-compose-edit)
     (t 'leman-room-edit-message))))

(defun leman-room-dispatch-reply-to-message ()
  "Reply to a message in accordance with `leman-room-compose-method'."
  (interactive)
  (call-interactively
   (cl-case leman-room-compose-method
     (compose-buffer 'leman-room-compose-reply)
     (t 'leman-room-write-reply))))

(defun leman-room-dispatch-send-message ()
  "Send a message in accordance with `leman-room-compose-method'."
  (interactive)
  (call-interactively
   (cl-case leman-room-compose-method
     (compose-buffer #'leman-room-compose-send-direct)
     (t #'leman-room-compose-send))))

(cl-defun leman-room-send-message (room session &key body formatted-body replying-to-event
                                        (thread-root-id
                                         (leman-room--current-thread-root-id room)))
  "Send message to ROOM on SESSION with BODY and FORMATTED-BODY.
Interactively, with prefix, prompt for room and session,
otherwise use current room.

REPLYING-TO-EVENT may be an event the message is in reply to; the
message will reference it appropriately.  THREAD-ROOT-ID may be
the root event ID of a thread to send the message in; by default,
that of the thread shown in the current buffer.  In rooms bridged
to networks whose replies are all in threads (see
`leman-room-thread-only-bridge-protocols'), a reply is sent in
the thread of REPLYING-TO-EVENT.

If `leman-room-send-message-filter' is non-nil, the message's
content alist is passed through it before sending.  This may be
used to, e.g. process the BODY into another format and add it to
the content (e.g. see `leman-room-send-org-filter')."
  (interactive
   (leman-with-room-and-session
     (let* ((prompt (format "Send message (%s): " (leman-room-display-name leman-room)))
            (body (leman-room-with-typing
                    (leman-room-read-string prompt nil 'leman-room-message-history
                                            nil 'inherit-input-method))))
       (list leman-room leman-session :body body))))
  (when (and replying-to-event (not thread-root-id)
             (leman-room--thread-only-p room))
    (setf thread-root-id (leman-room--reply-thread-root-id replying-to-event room session)))
  (leman-send-message room session :body body :formatted-body formatted-body
    :replying-to-event replying-to-event :thread-root-id thread-root-id
    :filter leman-room-send-message-filter
    :then #'leman-room-send-event-callback)
  ;; NOTE: This assumes that the selected window is the buffer's window.  For now
  ;; this is almost surely the case, but in the future, we might let the function
  ;; send messages to other rooms more easily, so this assumption might not hold.
  (when-let* ((buffer (alist-get 'buffer (leman-room-local room)))
              (window (get-buffer-window buffer)))
    (with-selected-window window
      (when (>= (window-point) (ewoc-location (ewoc-nth leman-ewoc -1)))
        ;; Point is on last event: advance it to eob so that when the event is received
        ;; back, the window will scroll.  (This might not always be desirable, because
        ;; the user might have point on that event for a reason, but I think in most
        ;; cases, it will be what's expected and most helpful.)
        (setf (window-point) (point-max))))))

(cl-defun leman-room-send-emote (room session &key body
                                      (thread-root-id
                                       (leman-room--current-thread-root-id room)))
  "Send emote to ROOM on SESSION with BODY.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  THREAD-ROOT-ID is as in
`leman-room-send-message'.

If `leman-room-send-message-filter' is non-nil, the message's
content alist is passed through it before sending.  This may be
used to, e.g. process the BODY into another format and add it to
the content (e.g. see `leman-room-send-org-filter')."
  (interactive
   (leman-with-room-and-session
     (let* ((prompt (format "Send emote (%s): " (leman-room-display-name leman-room)))
            (body (leman-room-with-typing
                    (leman-room-read-string prompt nil 'leman-room-emote-history
                                            nil 'inherit-input-method))))
       (list leman-room leman-session :body body))))
  (cl-assert (not (string-empty-p body)))
  (pcase-let* (((cl-struct leman-room (local (map buffer))) room)
               (window (when buffer (get-buffer-window buffer))))
    (leman-send-message room session :body body :msgtype "m.emote"
      :thread-root-id thread-root-id
      :filter leman-room-send-message-filter
      :then (apply-partially #'leman-room-send-event-callback :room room
                             :session session))
    ;; NOTE: This assumes that the selected window is the buffer's window.  For now
    ;; this is almost surely the case, but in the future, we might let the function
    ;; send messages to other rooms more easily, so this assumption might not hold.
    (when window
      (with-selected-window window
        (when (>= (window-point) (ewoc-location (ewoc-nth leman-ewoc -1)))
          ;; Point is on last event: advance it to eob so that when the event is received
          ;; back, the window will scroll.  (This might not always be desirable, because
          ;; the user might have point on that event for a reason, but I think in most
          ;; cases, it will be what's expected and most helpful.)
          (setf (window-point) (point-max)))))))

(cl-defun leman-room-send-event-callback (&key data room session content)
  "Callback for event-sending functions.
DATA is the parsed JSON object.  If DATA's event ID is already
present in SESSION's events table, show an appropriate warning
mentioning the ROOM and CONTENT."
  (pcase-let* (((map ('event_id event-id)) data))
    (when (and leman-room-warn-for-already-seen-messages
               (gethash event-id (leman-session-events session)))
      (let ((message (format "Event ID %S already seen in session %S.  This may indicate a reused transaction ID, which could mean that the event was not sent to the room (%S).  You may need to disconnect, delete the `leman-sessions-file', and connect again to start a new session.  Alternatively, this can happen if the event's sent-confirmation is received after the event itself is received in the next sync response, in which case no action is needed."
                             event-id (leman-user-id (leman-session-user session))
                             (leman-room-display-name room))))
        (when content
          (setf message (concat message (format " Event content: %S" content))))
        (display-warning 'leman-room-send-event-callback message)))
    (when (eq 'send leman-room-mark-rooms-read)
      ;; Move read markers.
      (when-let ((buffer (alist-get 'buffer (leman-room-local room))))
        (with-current-buffer buffer
          ;; NOTE: The new event may not exist in the buffer yet, so
          ;; we just have to use the last one.
          ;; FIXME: When we add local echo, this can be fixed.
          (save-excursion
            (goto-char (ewoc-location
                        (leman-room--ewoc-last-matching leman-ewoc #'leman-event-p)))
            (call-interactively #'leman-room-mark-read)))))))

(defun leman-room-edit-message-prepare ()
  "Bindings for `leman-room-edit-message' and `leman-room-compose-edit'."
  (cl-assert leman-ewoc) (cl-assert leman-session)
  (unless (leman-event-p (ewoc-data (ewoc-locate leman-ewoc)))
    (user-error "No event at point"))
  ;; Bindings for... `event' (from ewoc).
  (pcase-let* ((event (ewoc-data (ewoc-locate leman-ewoc)))
               ;; `user' (from leman-session).
               ((cl-struct leman-session user) leman-session)
               ;; `sender', `body' (from event).
               ((cl-struct leman-event sender (content (map body))) event))
    (unless (equal (leman-user-id sender) (leman-user-id user))
      (user-error "You may only edit your own messages"))
    ;; Remove any leading asterisk from the plain-text body.
    (setf body (replace-regexp-in-string (rx bos "*" (1+ space)) "" body t t))
    (list event body)))

(defun leman-room-edit-message (event room session body)
  "Edit EVENT in ROOM on SESSION to have new BODY.
The message must be one sent by the local user.  If EVENT is
itself an edit of another event, the original event is edited."
  ;; See also `leman-room-compose-edit'.
  (interactive (leman-room-with-highlighted-event-at (point)
                 (cl-destructuring-bind (leman-room-editing-event body)
                     (leman-room-edit-message-prepare)
                   (leman-room-with-typing
                     (let* ((prompt (format "Edit message (%s): "
                                            (leman-room-display-name leman-room)))
                            (body (leman-room-read-string prompt body 'leman-room-message-history
                                                          nil 'inherit-input-method)))
                       (when (string-empty-p body)
                         (user-error "To delete a message, use command `leman-room-delete-message'"))
                       (when (yes-or-no-p (format "Edit message to: %S? " body))
                         (list leman-room-editing-event leman-room leman-session body)))))))
  (let* ((new-content (leman-alist "body" body
                                   "msgtype" "m.text"))
         (_ (when leman-room-send-message-filter
              (setf new-content (funcall leman-room-send-message-filter new-content room))))
         (original-event (leman--original-event-for event session))
         (content (leman-alist "msgtype" "m.text"
                               "body" body
                               "m.new_content" new-content
                               "m.relates_to" (leman-alist
                                               "rel_type" "m.replace"
                                               "event_id" (leman-event-id original-event))))
         ;; E2EE: like `leman-send-message', encrypt the edit when the
         ;; room requires it (the function also determines the event
         ;; type to send).
         (event-type "m.room.message")
         (_ (when leman-encrypt-send-content-function
              (pcase-let ((`(,encrypted-content . ,encrypted-type)
                           (funcall leman-encrypt-send-content-function session room content)))
                (setf content encrypted-content
                      event-type encrypted-type))))
         (endpoint (format "rooms/%s/send/%s/%s" (url-hexify-string (leman-room-id room))
                           event-type (leman--update-transaction-id session))))
    (leman-api session endpoint :method 'put :data (json-encode content)
      :then (apply-partially #'leman-room-send-event-callback :room room :session session
                             :content content :data))))

(defun leman-room-delete-message (event room session &optional reason)
  "Delete EVENT in ROOM on SESSION, optionally with REASON."
  (interactive (leman-room-with-highlighted-event-at (point)
                 (unless (leman-event-p (ewoc-data (ewoc-locate leman-ewoc)))
                   (user-error "No event at point"))
                 (if (yes-or-no-p "Delete this event? ")
                     (list (ewoc-data (ewoc-locate leman-ewoc))
                           leman-room leman-session (read-string "Reason (optional): " nil nil nil 'inherit-input-method))
                   ;; HACK: This isn't really an error, but is there a cleaner way to cancel?
                   (user-error "Message not deleted"))))
  (leman-redact (leman--original-event-for event session) room session reason))

(defun leman-room-write-reply (event)
  "Write and send a reply to EVENT.
Interactively, to event at point."
  ;; See also `leman-room-compose-reply'.
  (interactive (progn (cl-assert leman-ewoc)
                      (list (ewoc-data (ewoc-locate leman-ewoc)))))
  (cl-assert leman-room) (cl-assert leman-session) (cl-assert (leman-event-p event))
  (let ((leman-room-replying-to-event event))
    (leman-room-with-highlighted-event-at (point)
      (pcase-let* ((room leman-room)
                   (session leman-session)
                   (prompt (format "Send reply (%s): " (leman-room-display-name room)))
                   (leman-room-read-string-setup-hook
                    (lambda ()
                      (setq-local leman-room-replying-to-event event)))
                   (body (leman-room-with-typing
                           (leman-room-read-string prompt nil 'leman-room-message-history
                                                   nil 'inherit-input-method))))
        ;; NOTE: `leman-room-send-message' looks up the original event, so we pass `event'
        ;; as :replying-to-event.
        (leman-room-send-message room session :body body :replying-to-event event)))))

(defun leman-room--quote-text (event room)
  "Return message EVENT in ROOM quoted, to begin a new message.
In rooms bridged to networks whose replies are all in threads
(see `leman-room--thread-only-p'), that is a link to EVENT, which,
like those networks' (e.g. kChat's) own quotes, they show with a
preview of the message.  Otherwise, it is EVENT's text, quoted in
the composition format's syntax (see
`leman-room-send-message-filter'), leaving out a reply's fallback
quote of the message it replies to."
  (if (leman-room--thread-only-p room)
      (concat (leman-room--message-link event room) "\n")
    (leman-room--quote-body event)))

(defun leman-room--message-link (event room)
  "Return a \"matrix.to\" link to message EVENT in ROOM.
For an edit, the link is to the edited message (see
`leman-room--original-event-id')."
  (format "https://matrix.to/#/%s/%s"
          (url-hexify-string (leman-room-id room))
          (leman-room--original-event-id event)))

(defun leman-room--quote-body (event)
  "Return the text of message EVENT quoted.
See `leman-room--quote-text'."
  (let* ((content (leman-event-content event))
         (body (string-trim (or (map-nested-elt content '(m.new_content body))
                                (alist-get 'body content)
                                "")))
         (body (if (map-nested-elt content '(m.relates_to m.in_reply_to))
                   (leman-room--strip-reply-fallback body)
                 body)))
    (if (eq leman-room-send-message-filter #'leman-room-send-org-filter)
        (format "#+begin_quote\n%s\n#+end_quote\n\n" body)
      (concat (replace-regexp-in-string "^" "> " body) "\n\n"))))

(defun leman-room-quote-message (event)
  "Write a new message quoting EVENT, in a compose buffer.
Interactively, quote the message at point.  As other clients'
\"Quote\" action, this is not a reply: the new message only
begins with EVENT quoted (see `leman-room--quote-text')."
  (interactive (list (leman-room--event-at (point))))
  (leman-room-compose-message leman-room leman-session
                              :body (leman-room--quote-text event leman-room)))

(defun leman-room-copy-message-link (event)
  "Copy a \"matrix.to\" link to message EVENT to the kill ring.
Interactively, the message at point.  For an edit, the link is
to the edited message, as replies and threads refer to it."
  (interactive (list (leman-room--event-at (point))))
  (let ((link (leman-room--message-link event leman-room)))
    (kill-new link)
    (message "Copied %s" link)))

(defun leman-room-copy-event-id (event)
  "Copy the ID of message EVENT to the kill ring.
Interactively, the message at point.  For an edit, that is the
edited message's ID, as replies and threads refer to it."
  (interactive (list (leman-room--event-at (point))))
  (let ((id (leman-room--original-event-id event)))
    (kill-new id)
    (message "Copied %s" id)))

(when (assoc "emoji" input-method-alist)
  (defun leman-room-use-emoji-input-method ()
    "Activate the emoji input method in the current buffer."
    (interactive)
    (set-input-method "emoji")))

(defun leman-room--image-packs (room)
  "Return the latest version of each of ROOM's image packs (MSC2545).
Return its \"im.ponies.room_emotes\" state events, one per state
key, latest first.  Both ROOM's state and its timeline are
searched: a pack set or changed since the initial sync (e.g. by a
bridge filling it lazily) arrives in the timeline only."
  (let ((packs (make-hash-table :test #'equal)))
    ;; Both lists may hold several versions of a pack, and loading
    ;; earlier messages appends older ones to the timeline: compare
    ;; timestamps rather than rely on the lists' order.
    (dolist (events (list (leman-room-timeline room) (leman-room-state room)))
      (dolist (event events)
        (when-let* (((leman-event-p event))
                    ((equal "im.ponies.room_emotes" (leman-event-type event)))
                    (state-key (leman-event-state-key event)))
          (let ((latest (gethash state-key packs)))
            (when (or (null latest)
                      (> (or (leman-event-origin-server-ts event) 0)
                         (or (leman-event-origin-server-ts latest) 0)))
              (puthash state-key event packs))))))
    (sort (hash-table-values packs)
          (lambda (a b)
            (> (or (leman-event-origin-server-ts a) 0)
               (or (leman-event-origin-server-ts b) 0))))))

(defun leman-room--custom-emojis (room session)
  "Return the custom emoji usable in ROOM on SESSION.
Return an alist mapping shortcodes (without colons) to mxc URIs,
from the image packs (MSC2545) of the user's account data, of
ROOM, and of the rooms whose packs the user enabled everywhere.
Stickers are omitted."
  (let ((emojis (make-hash-table :test #'equal)))
    (cl-labels ((key-name (key)
                  (if (symbolp key) (symbol-name key) key))
                (account-data (type)
                  (alist-get 'content (cl-find-if (lambda (event)
                                                    (equal type (alist-get 'type event)))
                                                  (leman-session-account-data session))))
                (sticker-only-p (usage)
                  (and (> (length usage) 0)
                       (seq-every-p (lambda (use) (equal "sticker" use)) usage)))
                (add-pack (content)
                  (let ((pack-usage (map-nested-elt content '(pack usage))))
                    (cl-loop for (shortcode . image) in (alist-get 'images content)
                             for url = (alist-get 'url image)
                             for name = (key-name shortcode)
                             when (and (stringp url)
                                       (not (sticker-only-p (or (alist-get 'usage image)
                                                                pack-usage)))
                                       (not (gethash name emojis)))
                             do (puthash name url emojis))))
                (add-room-packs (room &optional state-keys)
                  (dolist (event (leman-room--image-packs room))
                    (when (or (null state-keys)
                              (member (leman-event-state-key event) state-keys))
                      (add-pack (leman-event-content event))))))
      (add-pack (account-data "im.ponies.user_emotes"))
      (add-room-packs room)
      (cl-loop for (room-id . packs) in (alist-get 'rooms (account-data "im.ponies.emote_rooms"))
               for other = (cl-find (key-name room-id) (leman-session-rooms session)
                                    :key #'leman-room-id :test #'equal)
               when (and other (not (eq other room)))
               do (add-room-packs other (mapcar (lambda (pack) (key-name (car pack)))
                                                packs))))
    (map-pairs emojis)))

(defvar leman-room-emoji-search-max-fetches 50
  "Maximum number of candidates whose images `leman-room-emoji-search' fetches.
Images are fetched for the candidates displayed, unless more
than this many are, as when the completion UI shows them all.")

(defun leman-room-emoji-search ()
  "Insert an emoji chosen with completion, custom ones included.
Offers the custom emoji of the current room (see
`leman-room--custom-emojis'), displayed as images, and Unicode
emoji.  A custom emoji is inserted as its mxc URI, which is how
reactions refer to it."
  (declare (function emoji--init "emoji"))
  (interactive)
  (defvar emoji--all-bases)
  (pcase-let* ((buffer (if (minibufferp)
                           (window-buffer (minibuffer-selected-window))
                         (current-buffer)))
               (room (buffer-local-value 'leman-room buffer))
               (session (buffer-local-value 'leman-session buffer))
               (candidates (make-hash-table :test #'equal))
               (images (make-hash-table :test #'equal)))
    (pcase-dolist (`(,shortcode . ,mxc) (leman-room--custom-emojis room session))
      (puthash (format ":%s:" shortcode) mxc candidates))
    (when (and (require 'emoji nil t) (fboundp 'emoji--init))
      (emoji--init)
      (maphash (lambda (name glyph)
                 (unless (gethash name candidates)
                   (puthash name glyph candidates)))
               emoji--all-bases))
    (cl-labels ((image (mxc fetch)
                  (or (gethash mxc images)
                      (let ((url (leman--mxc-to-authenticated-url mxc session)))
                        (if-let ((data (leman-room--shr-image-data url)))
                            (puthash mxc (leman-room--emoji-image data) images)
                          ;; Shown when displayed again after it arrives.
                          (when fetch
                            (leman-room--fetch-html-image url nil nil
                              (leman-session-token session)))
                          nil))))
                (affixate (names)
                  (let ((fetch (<= (length names) leman-room-emoji-search-max-fetches)))
                    (mapcar (lambda (name)
                              (let* ((value (gethash name candidates))
                                     (image (and leman-room-images
                                                 (string-prefix-p "mxc://" value)
                                                 (image value fetch))))
                                (list name
                                      (concat (cond (image (propertize " " 'display image))
                                                    ((string-prefix-p "mxc://" value) " ")
                                                    (t value))
                                              " ")
                                      "")))
                            names))))
      (let ((choice (completing-read
                     "Emoji: "
                     (lambda (string predicate action)
                       (if (eq action 'metadata)
                           `(metadata (category . emoji)
                                      (affixation-function . ,#'affixate))
                         (complete-with-action action candidates string predicate)))
                     nil t)))
        (if-let ((value (gethash choice candidates)))
            (insert value)
          (user-error "No emoji chosen"))))))

(defun leman-room-send-reaction (key position &optional event)
  "Send reaction of KEY to event at POSITION.
KEY should be a reaction string, e.g. \"👍\".

Interactively, send reaction to event at point.  The user option
`leman-room-reaction-picker' controls how the reaction string
is selected, or rather controls the initial mechanism, since the
user can always cancel that command with \\[keyboard-quit] and
choose a different one using the key bindings in
`leman-room-reaction-map' (note that other than `insert-char',
these all require at least version 29 of Emacs):

\\{leman-room-reaction-map}"
  (interactive
   (progn
     (leman-room--event-at (point))
     (list (minibuffer-with-setup-hook
               (lambda ()
                 (setq-local after-change-functions
                             (list (lambda (&rest _)
                                     (catch 'exit
                                       (exit-minibuffer))
                                     (throw 'selected (minibuffer-contents)))))
                 (use-local-map
                  (make-composed-keymap leman-room-reaction-map (current-local-map)))
                 (let ((enable-recursive-minibuffers t))
                   (call-interactively leman-room-reaction-picker)))
             (catch 'selected
               (read-string "Reaction: ")))
           (point))))
  ;; SPEC: MSC2677 <https://github.com/matrix-org/matrix-doc/pull/2677>
  ;; HACK: We could simplify this by storing the key in a text property...
  (leman-room-with-highlighted-event-at position
    (pcase-let* ((event (or event (leman-room--event-at position)))
                 ;; NOTE: Sadly, `face-at-point' doesn't work here because, e.g. if
                 ;; hl-line-mode is enabled, it only returns the hl-line face.
                 ((cl-struct leman-event (id event-id)) event)
                 ((cl-struct leman-room (id room-id)) leman-room)
                 (shortcode (when (string-prefix-p "mxc://" key)
                              (let ((shortcode (leman-room--reaction-shortcode key leman-room)))
                                (unless (equal shortcode key)
                                  shortcode))))
                 (content (append (leman-alist "m.relates_to"
                                               (leman-alist "rel_type" "m.annotation"
                                                            "event_id" event-id
                                                            "key" key))
                                  ;; For custom emoji, so that clients
                                  ;; can show their name (MSC4027, and
                                  ;; e.g. Cinny's key).
                                  (when shortcode
                                    (leman-alist "com.beeper.reaction.shortcode" shortcode
                                                 "shortcode" shortcode))))
                 (event-type "m.reaction"))
      ;; E2EE: like `leman-send-message', encrypt the reaction when
      ;; the room requires it, failing closed.  (Its "m.relates_to",
      ;; with the key, stays in clear for the server to aggregate.)
      (when leman-encrypt-send-content-function
        (pcase-let ((`(,encrypted-content . ,encrypted-type)
                     (funcall leman-encrypt-send-content-function
                              leman-session leman-room content event-type)))
          (setf content encrypted-content
                event-type encrypted-type)))
      (leman-api leman-session (format "rooms/%s/send/%s/%s" (url-hexify-string room-id)
                                       event-type
                                       (leman--update-transaction-id leman-session))
        :method 'put :data (json-encode content)
        :then (apply-partially #'leman-room-send-event-callback
                               :room leman-room :session leman-session :content content
                               :data)))))

(defun leman-room-toggle-reaction (key event room session)
  "Toggle reaction of KEY to EVENT in ROOM on SESSION."
  (interactive
   (cl-labels
       ((face-at-point-p (face)
          (let ((face-at-point (get-text-property (point) 'face)))
            (or (eq face face-at-point)
                (and (listp face-at-point)
                     (member face face-at-point)))))
        (buffer-substring-while (beg pred &key (forward-fn #'forward-char))
          "Return substring of current buffer from BEG while PRED is true."
          (save-excursion
            (goto-char beg)
            (cl-loop while (funcall pred)
                     do (funcall forward-fn)
                     finally return (buffer-substring-no-properties beg (point)))))
        (key-at (pos)
          (or (get-text-property pos 'leman-reaction-key)
              (cond ((face-at-point-p 'leman-room-reactions-key)
                     (buffer-substring-while
                      pos (lambda () (face-at-point-p 'leman-room-reactions-key))))
                    ((face-at-point-p 'leman-room-reactions)
                     ;; Point is in a reaction button but after the key.
                     (buffer-substring-while
                      (button-start (button-at pos))
                      (lambda () (face-at-point-p 'leman-room-reactions-key))))))))
     (list (or (key-at (point))
               (char-to-string (read-char-by-name "Reaction (prepend \"*\" for substring search): ")))
           (leman-room--event-at (point))
           leman-room leman-session)))
  (pcase-let* (((cl-struct leman-event (local (map reactions))) event)
               ((cl-struct leman-session user) session)
               ((cl-struct leman-user (id user-id)) user))
    (if-let (reaction-event (cl-find-if (lambda (event)
                                          (and (equal user-id (leman-user-id (leman-event-sender event)))
                                               (equal key (map-nested-elt (leman-event-content event) '(m.relates_to key)))))
                                        reactions))
        ;; Already sent this reaction: redact it.
        (leman-redact reaction-event room session)
      ;; Send reaction.
      (leman-room-send-reaction key (point)))))

(defun leman-room-reaction-button-action (button)
  "Push reaction BUTTON at point."
  ;; TODO: Toggle reactions off with redactions (not in spec yet, but Element does it).
  (save-excursion
    (goto-char (button-start button))
    (call-interactively #'leman-room-toggle-reaction)))

(defun leman-room-toggle-space (room space session)
  ;; Naming things is hard, but this seems the best balance between concision, ambiguity,
  ;; and consistency.  The docstring is always there.  (Or there's the sci-fi angle:
  ;; "spacing" a room...)
  "Toggle ROOM's membership in SPACE on SESSION."
  (interactive
   (leman-with-room-and-session
     :prompt-form (leman-complete-room :session leman-session
                    :predicate (lambda (room) (not (leman--space-p room))) )
     (pcase-let* ((prompt (format "Toggle room %S's membership in space: "
                                  (leman--format-room leman-room)))
                  ;; TODO: Use different face for spaces the room is already in.
                  (`(,space ,_session) (leman-complete-room :session leman-session :prompt prompt :suggest nil
                                         :predicate #'leman--space-p)))
       (list leman-room space leman-session))))
  (pcase-let* (((cl-struct leman-room (id child-id)) room)
               (routing-server (progn
                                 (string-match (rx (1+ (not (any ":"))) ":" (group (1+ anything))) child-id)
                                 (match-string 1 child-id)))
               (action (if (leman--room-in-space-p room space)
                           'remove 'add))
               (data (pcase action
                       ('add (leman-alist "via" (vector
                                                 ;; FIXME: Finish and use the routing function.
                                                 ;; (leman--room-routing room)
                                                 routing-server)))
                       ('remove (make-hash-table)))))
    (leman-put-state space "m.space.child" child-id data session
      :then (lambda (response-data)
              ;; It appears that the server doesn't send the new event in the next sync (at
              ;; least, not to the client that put the state), so we must simulate receiving it.
              (pcase-let* (((map event_id) response-data)
                           ((cl-struct leman-session user) session)
                           ((cl-struct leman-room (id child-id)) room)
                           (fake-event (make-leman-event :id event_id :type "m.space.child"
                                                         :sender user :state-key child-id
                                                         :content (json-read-from-string (json-encode data)))))
                (push fake-event (leman-room-timeline space))
                (run-hook-with-args 'leman-event-hook fake-event space session))
              (leman-message "Room %S %s space %S"
                             (leman--format-room room)
                             (pcase action
                               ('add "added to")
                               ('remove "removed from"))
                             (leman--format-room space))))))

;;;; Functions

(defun leman-room-view (room session)
  "Switch to a buffer showing ROOM on SESSION.
Uses action `leman-view-room-display-buffer-action', which see."
  (interactive (leman-complete-room :session (leman-complete-session) :suggest nil
                 :predicate (lambda (room)
                              (not (leman--space-p room)))))
  (pcase-let* (((cl-struct leman-room (local (map buffer))) room))
    (unless (buffer-live-p buffer)
      (setf buffer (leman-room--buffer session room (leman-room--buffer-name room))
            (alist-get 'buffer (leman-room-local room))  buffer))
    ;; FIXME: This doesn't seem to work as desired, e.g. when
    ;; `leman-view-room-display-buffer-action' is set to `display-buffer-no-window'; I
    ;; guess because `pop-to-buffer' selects a window.
    (pop-to-buffer buffer leman-view-room-display-buffer-action)
    ;; `display-images-p' is frame-specific.  The room was initially
    ;; formatted before it had a window, so refresh it now that its
    ;; actual display is known.  This also switches back to text when
    ;; viewing the room in a terminal frame.
    (with-current-buffer buffer
      (let ((svg-enabled-p (and (display-images-p (selected-frame))
                                (image-type-available-p 'svg))))
        (unless (eq svg-enabled-p leman-room--svg-enabled-p)
          (setq-local leman-room--svg-enabled-p svg-enabled-p)
          (ewoc-refresh leman-ewoc))))
    (run-hook-with-args 'leman-room-view-hook room session)))
(defalias 'leman-view-room #'leman-room-view)

(defun leman-room-view-hook-room-list-auto-update (_room session)
  "Call `leman-room-list-auto-update' with SESSION.
To be used in `leman-room-view-hook', which see."
  ;; This function is necessary because the hook is called with the room argument, which
  ;; `leman-room-list-auto-update' doesn't need.
  (declare (function leman-room-list-auto-update "leman-room-list"))
  (leman-room-list-auto-update session))

(defun leman-room--buffer-name (room)
  "Return name for ROOM's buffer."
  (concat leman-room-buffer-name-prefix
          (or (leman-room-display-name room)
              (setf (leman-room-display-name room)
                    (leman--room-display-name room)))
          leman-room-buffer-name-suffix))

(defun leman-room-goto-event (event)
  "Go to EVENT in current buffer."
  (if-let ((node (leman-room--ewoc-last-matching leman-ewoc
                   (lambda (data)
                     (and (leman-event-p data)
                          (equal (leman-event-id event) (leman-event-id data)))))))
      (goto-char (ewoc-location node))
    (error "Event not found in buffer: %S" (leman-event-id event))))

(defun leman-room--event-at (pos)
  "Return event at POS or signal an error."
  ;; TODO: Use this where appropriate.
  (save-excursion
    (goto-char pos)
    (cl-assert leman-ewoc)
    (let ((data (when-let ((node (ewoc-locate leman-ewoc)))
                  (ewoc-data node))))
      (cl-typecase data
        (leman-event data)
        (otherwise (user-error "No event at point"))))))

(defun leman-room--event-position (event-id)
  "Return the position of EVENT-ID's node in the current buffer, or nil.
An edited message is shown by its edit, so the edited message's
ID matches too."
  (when-let ((node (leman-room--ewoc-last-matching leman-ewoc
                     (lambda (data)
                       (and (leman-event-p data)
                            (or (equal event-id (leman-event-id data))
                                (equal event-id
                                       (leman-room--original-event-id data))))))))
    (ewoc-location node)))

(defun leman-room--process-retro-chunk (chunk session)
  "Process \"dir=b\" CHUNK of events for SESSION.
Convert the events to `leman-event' structs, discarding events
already known to SESSION, and return the new events as a list."
  ;; NOTE: The events are converted in place in the vector, which is
  ;; regrettable, but it's how we discard already-seen events.
  (declare (function leman--make-event "leman")
           (function leman--put-event "leman"))
  (cl-loop for event across-ref chunk
           do (if (gethash (alist-get 'event_id event) (leman-session-events session))
                  ;; Duplicate event: set to nil to be ignored.
                  (setf event nil)
                 ;; New event.  Decrypt E2EE events, if possible (the
                 ;; /messages endpoint's events include the room ID).
                 (setf event (leman-e2ee--decrypt-event-struct
                              session (alist-get 'room_id event) event))
                ;; HACK: Put events on events table.  See FIXME in caller about using the event hook.
                (leman--put-event event nil session))
           (leman-progress-update)
           finally do (setf chunk (seq-remove #'null chunk))
           finally return chunk))

(defmacro leman-room--keeping-window-positions (&rest body)
  "Run BODY, keeping the windows showing the current buffer in place.
That is, each window keeps showing, at the same height, the text
it showed at its start, and point, when BODY inserts text before
them, e.g. earlier events.  (Otherwise, text inserted at a window's
start shows at the window's top.)"
  (declare (indent 0) (debug t))
  (let ((windows (gensym "windows")))
    `(let ((,windows
            (cl-loop for window in (get-buffer-window-list nil nil t)
                     for start = (window-start window)
                     ;; The first event's text, below the ewoc header.
                     for anchor = (max start
                                       (or (when-let ((node (ewoc-nth leman-ewoc 0)))
                                             (ewoc-location node))
                                           start))
                     collect (list window
                                   (copy-marker anchor t)
                                   (count-lines start anchor)
                                   ;; Not above the anchor, where the
                                   ;; window would scroll back to.
                                   (copy-marker (max (window-point window) anchor) t)))))
       (unwind-protect
           (progn ,@body)
         (pcase-dolist (`(,window ,anchor ,lines ,point) ,windows)
           (when (window-live-p window)
             (set-window-point window point)
             (set-window-start window (save-excursion
                                        (goto-char anchor)
                                        (forward-line (- lines))
                                        (point))
                               t))
           (set-marker anchor nil)
           (set-marker point nil))))))

(defun leman-room--insert-retro-events (room buffer chunk set-prev-batch end)
  "Insert earlier CHUNK events into ROOM's BUFFER.
If SET-PREV-BATCH and END, set ROOM's prev-batch slot to END."
  (with-current-buffer buffer
    (save-window-excursion
      ;; NOTE: See note in `leman--update-room-buffers'.
      (when-let ((buffer-window (get-buffer-window buffer)))
        (select-window buffer-window))
      ;; Always reset the flag, even if processing an event signals:
      ;; a stuck flag would block all future retro loading for the
      ;; room's buffer.
      (unwind-protect
          (progn
            ;; FIXME: Use retro-loading in event handlers, or in --handle-events, anyway.
            (leman-room--keeping-window-positions
              ;; Update the buffer at once, not event by event.
              (let ((inhibit-redisplay t)
                    (leman-room--defer-day-separators t))
                (leman-room--process-events chunk))
              (leman-room--insert-day-separators leman-ewoc))
            ;; Don't set the slot if the response doesn't include an "end" token (that
            ;; would cause subsequent retro requests to fetch events from the end of the
            ;; timeline, as if we had just joined).
            (when (and set-prev-batch end)
              ;; This feels a little hacky, but maybe not too bad.
              (setf (leman-room-prev-batch room) end))
            (when (and set-prev-batch (not end))
              ;; No "end" token: the start of the room's history.
              (setf (map-elt (leman-room-local room) 'history-complete) t)))
        (setf leman-room-retro-loading nil)))))

(cl-defun leman-room-retro-callback (room session data
                                           &key (set-prev-batch t))
  "Push new DATA to ROOM on SESSION and add events to room buffer.
If SET-PREV-BATCH is nil, don't set ROOM's prev-batch slot to the
\"prev_batch\" token in response DATA (this should be set,
e.g. when filling timeline gaps as opposed to retrieving messages
before the earliest-seen message)."
  (declare (function leman--make-event "leman")
           (function leman--put-event "leman"))
  (pcase-let* (((cl-struct leman-room local) room)
	       ((map _start end chunk state) data)
                ((map buffer) local)
                (num-events (length chunk))
                ;; We do 3 things for chunk events, so we count them 3 times when
                ;; reporting progress.  (We also may receive some state events for
                ;; these chunk events, but we don't bother to include them in the
                ;; count, and we don't report progress for them, because they are
                ;; likely very few compared to the number of timeline events, which is
                ;; what the user is interested in (e.g. when loading 1000 earlier
                ;; messages in #emacs:matrix.org, only 31 state events were received).
                (progress-max-value (* 3 num-events)))
    ;; NOTE: Put the newly retrieved events at the end of the slots, because they should be
    ;; older events.  But reverse them first, because we're using "dir=b", which the
    ;; spec says causes the events to be returned in reverse-chronological order, and we
    ;; want to process them oldest-first (important because a membership event having a
    ;; user's displayname should be older than a message event sent by the user).
    ;; NOTE: The events in `chunk' and `state' are vectors, so we
    ;; convert them to a list before appending.
    (leman-debug num-events progress-max-value)
    (setf chunk (nreverse chunk)
          state (nreverse state))
    ;; FIXME: Like `leman--push-joined-room-events', this should probably run the `leman-event-hook' on the newly seen events.
    ;; Append state events.
    (cl-loop for event across-ref state
             do (setf event (leman--make-event event))
             finally do (setf (leman-room-state room)
                              (append (leman-room-state room) (append state nil))))
    (leman-with-progress-reporter (:reporter ("Leman: Processing earlier events..." 0 progress-max-value))
      (setf chunk (leman-room--process-retro-chunk chunk session)
            ;; The slot is latest-first, like the response's chunk.
            (leman-room-timeline room) (append (leman-room-timeline room) (reverse chunk)))
      ;; Of `leman-event-hook', only record thread events: the others
      ;; are for new events (e.g. notifications).
      (dolist (event chunk)
        (leman-room--thread-event event room session))
      (when buffer
        ;; Insert events into the room's buffer.
        (leman-room--insert-retro-events room buffer chunk set-prev-batch end)))
    (message "Leman: Loaded %s earlier events." num-events)))

(cl-defun leman-room--send-typing (session room &key (typing t))
  "Send a typing notification for ROOM on SESSION."
  (when (leman-session-revoked-p session)
    ;; The session is signed out: stop the repeating timer and send
    ;; nothing.
    (when leman-room-typing-timer
      (when (timerp leman-room-typing-timer)
        (cancel-timer leman-room-typing-timer))
      (setf leman-room-typing-timer nil))
    (cl-return-from leman-room--send-typing))
  (pcase-let* (((cl-struct leman-session user) session)
               ((cl-struct leman-user (id user-id)) user)
               ((cl-struct leman-room (id room-id)) room)
               (endpoint (format "rooms/%s/typing/%s"
                                 (url-hexify-string room-id) (url-hexify-string user-id)))
               ;; Encode a real JSON boolean: `nil' would encode as `null', which
               ;; some servers (e.g. Conduit) reject because the spec requires a
               ;; boolean for "typing".  Also, the timeout is meaningless when
               ;; sending a not-typing notification, so it is omitted.
               (data (if typing
                         (leman-alist "typing" t "timeout" 20000)
                       (leman-alist "typing" json-false))))
    (leman-api session endpoint :method 'put :data (json-encode data)
      ;; We don't really care about the response, I think.
      :then #'ignore)))

(defcustom leman-room-mode-hook nil
  ;; Due to Emacs bug#68600, define the mode hook separately to avoid the mode
  ;; line constructs in the `leman-room-mode' mode name being copied verbatim
  ;; into the auto-generated docstring.
  "Hook run after entering `leman-room-mode'."
  :options '(visual-line-mode)
  :type 'hook
  :group 'leman-room)

(defun leman-room--set-browse-url-handler ()
  "Make matrix.to URLs in the current buffer open in Leman.
See `leman-room-browse-url'."
  ;; Note that `browse-url-handlers' was added in 28.1; prior to that
  ;; `browse-url-browser-function' served double-duty.
  ;; TODO: Remove compat code when requiring Emacs >=28.
  (let ((handler (cons leman-room-matrix.to-url-regexp #'leman-room-browse-url)))
    (if (boundp 'browse-url-handlers)
        (setq-local browse-url-handlers (cons handler browse-url-handlers))
      (setq-local browse-url-browser-function
                  (cons handler
                        (if (consp browse-url-browser-function)
                            browse-url-browser-function
                          (and browse-url-browser-function
                               (list (cons "." browse-url-browser-function)))))))))

(define-derived-mode leman-room-mode fundamental-mode
  `("Leman-Room"
    (:eval (unless (map-elt leman-syncs leman-session)
             (propertize ":Not-syncing"
                         'face 'font-lock-warning-face
                         'help-echo "Automatic syncing was interrupted; press \"g\" to resume"))))
  "Major mode for Leman room buffers.
This mode initializes a buffer to be used for showing events in
an Leman room.  It kills all local variables, removes overlays,
and erases the buffer.

\\{leman-room-mode--advertised-keymap}"
  (use-local-map leman-room-mode-effective-keymap)
  (let ((inhibit-read-only t))
    (erase-buffer))
  (remove-overlays)
  (setf buffer-read-only t
        left-margin-width leman-room-left-margin-width
        right-margin-width leman-room-right-margin-width
        ;; TODO: Use EWOC header/footer for, e.g. typing messages.
        ;; NOTE: Without separators: `leman-room--pp-line' ends
        ;; each node's line itself (see there), and
        ;; `leman-room--ewoc-set-hf' the header's and footer's.
        leman-ewoc (ewoc-create #'leman-room--pp-line "\n" "\n" 'nosep))
  ;; Prevent line/wrap-prefix formatting properties being included in copied text.
  (setq-local filter-buffer-substring-function #'leman-room--buffer-substring-filter)
  (leman-room--set-browse-url-handler)
  (setq-local completion-at-point-functions
              '(leman-room--complete-members-at-point leman-room--complete-rooms-at-point))
  (add-hook 'window-scroll-functions #'leman-room--prefetch-maybe nil t)
  (setq-local dnd-protocol-alist (append '(("^file:///" . leman-room-dnd-upload-file)
                                           ("^file:" . leman-room-dnd-upload-file))
                                         dnd-protocol-alist)))

(add-hook 'leman-room-mode-hook 'visual-line-mode)

;;;###autoload
(define-minor-mode leman-room-self-insert-mode
  "When enabled, `self-insert-command' keys begin a new message.

The user options `leman-room-self-insert-chars' and
`leman-room-self-insert-commands' determine the specific keys and
commands which will have this effect.

When this mode is enabled, `leman-room-mode-self-insert-keymap'
takes precedence over `leman-room-mode-map', with the shadowed
key bindings in `leman-room-mode-map' becoming accessible via
`leman-room-mode-map-prefix-key'.

If you define custom key bindings in `leman-room-mode-map', you
should call `leman-room-self-insert-mode' after defining those
keys (rather than before).  Your bindings will be functional in
either case, but they may not appear in the help for
`leman-room-mode' if you define them afterwards.

If you bind keys in `leman-room-mode-self-insert-keymap', do so
via `leman-room-mode-self-insert-keymap-update-hook' (see which)."
  :init-value nil
  :global t
  :keymap nil
  :group 'leman-room
  ;; Ensure the self-insert and advertised keymaps are up to date.
  (if leman-room-self-insert-mode
      (leman-room-mode-self-insert-keymap-update)
    (setq leman-room-mode--advertised-keymap leman-room-mode-map))
  ;; Make the local keymap used by `leman-room-mode' reflect the state
  ;; of `leman-room-self-insert-mode'.
  (leman-room-mode-effective-keymap-update))

(defun leman-room-self-insert-new-message ()
  "Compose a new message beginning with the just-typed character."
  (interactive)
  ;; Re-issue the event which triggered this command.
  ;; (Typically a `self-insert-command' key binding.)
  (seq-doseq (key (reverse (this-command-keys-vector)))
    (push key unread-command-events))
  (call-interactively #'leman-room-dispatch-new-message))

(defun leman-room-read-string (prompt &optional initial-input history default-value inherit-input-method)
  "Call `read-from-minibuffer', binding variables and keys for Leman.
Arguments PROMPT, INITIAL-INPUT, HISTORY, DEFAULT-VALUE, and
INHERIT-INPUT-METHOD are as those expected by `read-string',
which see.  Runs hook `leman-room-read-string-setup-hook', which
see."
  (let ((room leman-room)
        (session leman-session)
        (thread-root-id leman-thread-root-id))
    (minibuffer-with-setup-hook
        (lambda ()
          "Bind keys and variables locally (to be called in minibuffer)."
          (setq-local leman-room room)
          (setq-local leman-session session)
          (setq-local leman-thread-root-id thread-root-id)
          (setq-local completion-at-point-functions
                      '(leman-room--complete-members-at-point leman-room--complete-rooms-at-point))
          (visual-line-mode 1)
          (run-hooks 'leman-room-read-string-setup-hook))
      (read-from-minibuffer prompt initial-input leman-room-minibuffer-map
                            nil history default-value inherit-input-method))))

(defun leman-room--encrypted-p (room)
  "Return non-nil if ROOM's state or invite state indicates encryption."
  (cl-loop for state in (list (leman-room-state room)
                              (leman-room-invite-state room))
           thereis (cl-find "m.room.encryption" state
                            :test #'equal :key #'leman-event-type)))

(defun leman-room--button (label action)
  "Return LABEL propertized as a button which calls ACTION."
  (propertize label
              'button '(t)
              'category 'default-button
              'mouse-face 'highlight
              'follow-link t
              'action action))

(defun leman-room--initial-header (_room)
  "Return initial header string for ROOM's buffer."
  "")

(defun leman-room--invite-details (room)
  "Return a string describing the invitation to ROOM, or \"\".
The details (inviter, room name, topic, etc.) come from ROOM's
invite-state events, which are all we know before joining."
  (cl-labels ((state-content (type &optional state-key)
                (cl-loop for event in (leman-room-invite-state room)
                         when (and (equal type (leman-event-type event))
                                   (or (null state-key)
                                       (equal state-key (leman-event-state-key event))))
                         return (leman-event-content event)))
              (non-empty (string)
                (unless (or (null string) (string-empty-p string))
                  string)))
    (let* ((invite-event (cl-loop for event in (leman-room-invite-state room)
                                  when (and (equal "m.room.member" (leman-event-type event))
                                            (equal "invite" (alist-get 'membership
                                                                       (leman-event-content event))))
                                  return event))
           (inviter-id (when invite-event
                         (leman-user-id (leman-event-sender invite-event))))
           (inviter-name (when inviter-id
                           (non-empty (alist-get 'displayname
                                                 (state-content "m.room.member" inviter-id)))))
           (name (non-empty (alist-get 'name (state-content "m.room.name"))))
           (alias (non-empty (alist-get 'alias (state-content "m.room.canonical_alias"))))
           (topic (non-empty (alist-get 'topic (state-content "m.room.topic"))))
           (reason (when invite-event
                     (non-empty (alist-get 'reason (leman-event-content invite-event)))))
           (members (cl-loop for event in (leman-room-invite-state room)
                             count (and (equal "m.room.member" (leman-event-type event))
                                        (equal "join" (alist-get 'membership
                                                                 (leman-event-content event))))))
           (kind (string-join
                  (delq nil (list (when (and invite-event
                                             (alist-get 'is_direct (leman-event-content invite-event)))
                                    "direct chat")
                                  (when (leman--space-p room) "space")
                                  (when (leman-room--encrypted-p room) "encrypted")
                                  (when-let ((rule (alist-get 'join_rule
                                                              (state-content "m.room.join_rules"))))
                                    (format "join rule: %s" rule))))
                  ", "))
           (lines (delq nil
                        (list (when inviter-id
                                (concat "Invited by "
                                        (propertize (if inviter-name
                                                        (format "%s (%s)" inviter-name inviter-id)
                                                      inviter-id)
                                                    'face 'bold)))
                              (when reason (format "Reason: %s" reason))
                              (when (or name alias)
                                (format "Room: %s" (string-join (delq nil (list name alias)) " ")))
                              (when topic (format "Topic: %s" topic))
                              (unless (string-empty-p kind) (format "Type: %s" kind))
                              (when (> members 0) (format "Members: %d" members))))))
      (if lines
          (concat (string-join lines "\n") "\n")
        ""))))

(defun leman-room--initial-footer (room)
  "Return initial footer string for ROOM's buffer."
  (pcase (leman-room-status room)
    ;; Set header and footer for an invited room.
    ('invite
     (concat (propertize "You've been invited to this room.  "
                         'face 'font-lock-warning-face)
             (leman-room--button
              "[Join this room]"
              (lambda (_button)
                ;; Kill the room buffer so it can be recreated after joining
                ;; (which will cleanly update the room's name, footer, etc).
                (let ((room leman-room)
                      (session leman-session))
                  (kill-buffer)
                  (message "Joining room... (buffer will be reopened after joining)")
                  (leman-room-join (leman-room-id room) session
                                   :via (leman-room--invite-servers room)))))
             (let ((details (leman-room--invite-details room)))
               (if (string-empty-p details)
                   ""
                 (concat "\n\n" details)))))
    (_ (if (leman--space-p room)
           (concat (propertize "This room is a space.  It is not for messaging, but only a grouping of other rooms.  "
                               'face 'font-lock-type-face)
                   (leman-room--button
                    "[View rooms in this space]"
                    (lambda (_button)
                      ;; Kill the room buffer so it can be recreated after viewing
                      ;; (which will cleanly update the room's name, footer, etc).
                      (let ((room leman-room)
                            (session leman-session))
                        (kill-buffer)
                        (message "Viewing space...")
                        (leman-view-space room session)))))
         ""))))

(defun leman-room--buffer (session room name)
  "Return buffer named NAME showing ROOM's events on SESSION.
If ROOM has no buffer, one is made and stored in the room's local
data slot."
  (or (map-elt (leman-room-local room) 'buffer)
      (let ((new-buffer (generate-new-buffer name)))
        (with-current-buffer new-buffer
          (leman-room-mode)
          ;; Auto-size the left margin to fit senders' display names
          ;; (member state events have been processed, so the data is
          ;; known).
          (when leman-room-sender-in-left-margin
            (setq-local leman-room-left-margin-width
                        (leman-room--sender-margin-width room)
                        left-margin-width leman-room-left-margin-width))
          (setf header-line-format (when leman-room-header-line-format
                                     'leman-room-header-line-format)
                leman-session session
                leman-room room
                list-buffers-directory (or (leman-room-canonical-alias room)
                                           (leman-room-id room))
                ;; Track buffer in room's local slot.
                (map-elt (leman-room-local room) 'buffer) (current-buffer))
          (add-hook 'kill-buffer-hook
                    (lambda ()
                      (setf (map-elt (leman-room-local room) 'buffer) nil))
                    nil 'local)
          (setq-local bookmark-make-record-function #'leman-room-bookmark-make-record)
          ;; Set initial header and footer.  (Do this before processing events, which
          ;; might cause the header/footer to be changed (e.g. a tombstone event).
          (leman-room--ewoc-set-hf leman-ewoc
                                   (leman-room--initial-header room)
                                   (leman-room--initial-footer room))
          ;; Clear new-events, because those only matter when a buffer is already open.
          (setf (alist-get 'new-events (leman-room-local room)) nil)
          ;; NOTE: We handle the events in chronological order (i.e. the reverse of the
          ;; stored order, which is latest-first), because some logic depends on this
          ;; (e.g. processing a message-edit event before the edited event would mean the
          ;; edited event would not yet be in the buffer).
          (setf (leman-room-state room) (leman-room--sanitize-events (leman-room-state room))
                (leman-room-timeline room) (leman-room--sanitize-events (leman-room-timeline room)))
          (leman-room--process-events (reverse (leman-room-state room)))
          (leman-room--process-events (reverse (leman-room-timeline room)))
          (when leman-room-sender-in-headers
            (leman-room--insert-sender-headers leman-ewoc))
          (leman-room--insert-day-separators leman-ewoc)
          (leman-room-move-read-markers room
            :read-event (when-let ((event (alist-get "m.read" (leman-room-account-data room) nil nil #'equal)))
                          (map-nested-elt event '(content event_id)))
            :fully-read-event (when-let ((event (alist-get "m.fully_read" (leman-room-account-data room) nil nil #'equal)))
                                (map-nested-elt event '(content event_id)))))
        ;; Return the buffer!
        new-buffer)))

(defun leman-room--event-data (id)
  "Return event struct for event ID in current buffer."
  ;; Search from bottom, most likely to be faster.
  (cl-loop with node = (ewoc-nth leman-ewoc -1)
           while node
           for data = (ewoc-data node)
           when (and (leman-event-p data)
                     (equal id (leman-event-id data)))
           return data
           do (setf node (ewoc-prev leman-ewoc node))))

(defun leman-room--escape-% (string)
  "Return STRING with \"%\" escaped.
Needed to display things in the header line."
  (replace-regexp-in-string (rx "%") "%%" string t t))

(defun leman-room--buffer-substring-filter (beg end &optional delete)
  "Value for `filter-buffer-substring-function' in Leman rooms.

Strips the `line-prefix' and `wrap-prefix' text properties which
are used when formatting certain Matrix events, but which should
not be copied into other buffers."
  (let ((string (funcall (default-value 'filter-buffer-substring-function)
                         beg end delete)))
    (remove-list-of-text-properties
     0 (length string) '(line-prefix wrap-prefix) string)
    string))

;;;;; Occur

(defvar-local leman-room-occur-pred nil
  "Predicate used to refresh `leman-room-occur' buffers.")

(define-derived-mode leman-room-occur-mode leman-room-mode "Leman-Room-Occur")

(progn
  (define-key leman-room-occur-mode-map [remap leman-room-send-message]  #'leman-room-occur-find-event)
  (define-key leman-room-occur-mode-map (kbd "g") #'revert-buffer)
  (define-key leman-room-occur-mode-map (kbd "n") #'leman-room-occur-next)
  (define-key leman-room-occur-mode-map (kbd "p") #'leman-room-occur-prev))

(cl-defun leman-room-occur (&key user-id regexp pred header)
  "Show known events in current buffer matching args in a new buffer.
If REGEXP, show events whose sender or body content match it.  Or
if USER-ID, show events from that user.  Or if PRED, show events
matching it.  HEADER is used if given, or set according to other
arguments."
  (interactive (let* ((regexp (read-regexp "Regexp (leave empty to select user instead)"))
                      (user-id (when (string-empty-p regexp)
                                 (leman-complete-user-id))))
                 (list :regexp regexp :user-id user-id)))
  (let* ((session leman-session)
         (room leman-room)
         (occur-buffer (get-buffer-create (format "*Leman Room Occur: %s*" (leman-room-display-name room))))
         (pred (cond (pred)
                     ((not (string-empty-p regexp))
                      (lambda (data)
                        (and (leman-event-p data)
                             (or (string-match regexp (leman-user-id (leman-event-sender data)))
                                 (when-let ((room-display-name
                                             (gethash (leman-event-sender data) (leman-room-displaynames room))))
                                   (string-match regexp room-display-name))
                                 (when-let ((body (alist-get 'body (leman-event-content data))))
                                   (string-match regexp body))))))
                     (user-id
                      (lambda (data)
                        (and (leman-event-p data)
                             (equal user-id (leman-user-id (leman-event-sender data))))))))
         (header (cond (header)
                       ((not (string-empty-p regexp))
                        (format "Events matching %S in %s" regexp (leman-room-display-name room)))
                       (user-id
                        (format "Events from %s in %s" user-id (leman-room-display-name room))))))
    (with-current-buffer occur-buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (leman-room-occur-mode)
      (setf header-line-format header
            leman-session session
            leman-room room)
      (setq-local revert-buffer-function (lambda (&rest _)
                                           (interactive)
                                           (let ((event-at-point (ewoc-data (ewoc-locate leman-ewoc))))
                                             (with-current-buffer (alist-get 'buffer (leman-room-local room))
                                               (leman-room-occur :pred pred :header header)
                                               (when-let ((node (leman-room--ewoc-last-matching leman-ewoc
                                                                  (lambda (data)
                                                                    (eq event-at-point data)))))
                                                 (ewoc-goto-node leman-ewoc node))))))
      (setf (leman-room-state room) (leman-room--sanitize-events (leman-room-state room))
            (leman-room-timeline room) (leman-room--sanitize-events (leman-room-timeline room)))
      (leman-room--process-events (reverse (leman-room-state room)))
      (leman-room--process-events (reverse (leman-room-timeline room)))
      (ewoc-filter leman-ewoc pred))
    (pop-to-buffer occur-buffer)))

(defun leman-room-occur-find-event (event)
  "Find EVENT in room's main buffer."
  (interactive (list (ewoc-data (ewoc-locate leman-ewoc))))
  (pcase-let* (((cl-struct leman-room (local (map buffer))) leman-room)
               ((cl-struct leman-event id) event))
    (display-buffer buffer)
    (with-selected-window (get-buffer-window buffer)
      (leman-room-find-event id))))

(cl-defun leman-room-occur-next (&optional (n 1))
  "Go to Nth next event."
  (interactive)
  (let ((command (if (> n 0)
                     #'leman-room-goto-next
                   #'leman-room-goto-prev)))
    (cl-loop for i below (abs n)
             do (call-interactively command))
    (leman-room-occur-find-event (ewoc-data (ewoc-locate leman-ewoc)))))

(cl-defun leman-room-occur-prev (&optional (n 1))
  "Go to Nth previous event."
  (interactive)
  (leman-room-occur-next (- n)))

;;;;; Events

;; Functions to handle types of events.

;; NOTE: At the moment, this only handles "m.typing" ephemeral events.  Message
;; events are handled elsewhere.  A better framework should be designed...
;; TODO: Define other handlers this way.

;; MAYBE: Should we intern these functions?  That means every event
;; handled has to concat and intern.  Should we use lambdas in an
;; alist or hash-table instead?  For now let's use an alist.

(defvar leman-users)

(defvar leman-room-event-fns nil
  "Alist mapping event types to functions which process events in room buffers.")

;; NOTE: While transitioning to the defevent-based handler system, we
;; define both a handle-events and handle-event function that do the
;; same thing.

;; TODO: Tidy this up.

;; NOTE: --handle-events and --handle-event need to be called in the room
;; buffer's window, when it has one.  This is absolutely necessary,
;; otherwise the events may be inserted at the wrong place.  (I'm not
;; sure if this is a bug in EWOC or in my code, but doing this fixes it.)

(defun leman-room--sanitize-events (events)
  "Return EVENTS with any raw events converted to structs.
Raw (unconverted) events may end up in rooms' event slots, e.g.
from sync responses with unexpected formats; nils, e.g. from
`leman-room--process-retro-chunk'.  Since event slots are
iterable by many functions which expect structs (e.g.
`leman--user-displayname-in'), convert or discard such entries."
  (declare (function leman--make-event "leman"))
  (cl-loop for event in events
           when event
           collect (if (leman-event-p event)
                       event
                     (leman--make-event event))))

(defun leman-room--process-events (events)
  "Process EVENTS in current buffer.
Calls `leman-progress-update' for each event.  Uses handlers
defined in `leman-room-event-fns'.  The current buffer should be
a room's buffer."
  (cl-loop for entry being the elements of events ;; EVENTS may be a list or array.
           ;; NOTE: Raw events may be present (e.g. from unconverted sync
           ;; responses or, for already-seen events, nils, e.g. from
           ;; `leman-room--process-retro-chunk'); convert or discard them.
           for event = (if (leman-event-p entry)
                           entry
                         (when-let* ((raw entry)
                                     ((alist-get 'event_id raw)))
                           (leman--make-event raw)))
           for handler = (when event
                           (alist-get (leman-event-type event) leman-room-event-fns nil nil #'equal))
           when handler
           ;; A malformed event must not abort processing of the
           ;; remaining events in the batch.
           do (with-demoted-errors "Leman: Error processing event: %S"
                (funcall handler event))
           do (leman-progress-update)))

;;;;;; Event handlers

(defmacro leman-room-defevent (type &rest body)
  "Define an event handling function for events of TYPE.
Around the BODY, the variable `event' is bound to the event being
processed.  The function is called in the room's buffer.  Adds
function to `leman-room-event-fns', which see."
  (declare (debug (stringp def-body))
           (indent defun))
  `(setf (alist-get ,type leman-room-event-fns nil nil #'string=)
         (lambda (event)
           ,(concat "`leman-room' handler function for " type " events.")
           ,@body)))

(leman-room-defevent "m.reaction"
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('m.relates_to relates-to)) content)
               ((map ('event_id related-id) ('rel_type rel-type) _key) relates-to))
    ;; TODO: Handle other rel_types?
    (pcase rel-type
      ("m.annotation"
       ;; Look for related event in timeline.
       (if-let ((related-event (leman-room--event-for-id related-id leman-room)))
           ;; Found related event: add reaction to local slot and invalidate node.
           (progn
             ;; Every time a room buffer is made, these reaction events are processed again, so we use pushnew to
             ;; avoid duplicates.  (In the future, as event-processing is refactored, this may not be necessary.)
             (cl-pushnew event (map-elt (leman-event-local related-event) 'reactions))
             ;; The node may hold the related event itself or an
             ;; edit of it (edits replace the original in the
             ;; buffer), so match either.
             (when-let ((nodes (leman-room--ewoc-last-matching leman-ewoc
                                 (lambda (data)
                                   (and (leman-event-p data)
                                        (or (equal related-id (leman-event-id data))
                                            (equal related-id
                                                   (map-nested-elt (leman-event-content data)
                                                                   '(m.relates_to event_id)))))))))
               (ewoc-invalidate leman-ewoc nodes))))
         ;; No known related event in the timeline.  (Reactions to
         ;; thread replies, which are not shown in the timeline, are
         ;; recorded by `leman-room--thread-event'.)
         (leman-debug "No known related event for" event)))))

(leman-room-defevent "m.room.power_levels"
  (leman-room--insert-event event))

(defun leman-room--format-power-levels-event (event room _session)
  "Return power-levels EVENT in ROOM formatted as a string."
  (pcase-let (((cl-struct leman-event sender
                          (content (map ('users new-users)))
                          (unsigned (map ('prev_content (map ('users old-users))))))
               event))
    (when old-users
      (pcase-let* ((sender-id (leman-user-id sender))
                   (sender-displayname (leman--user-displayname-in room sender))
                   (`(,changed-user-id-symbol . ,new-level)
                    (cl-find-if (lambda (new-user)
                                  (let ((old-user (cl-find (car new-user) old-users
                                                           :key #'car)))
                                    (or (not old-user)
                                        (not (equal (cdr new-user) (cdr old-user))))))
                                new-users))
                   (changed-user-id (symbol-name changed-user-id-symbol))
                   (changed-user (when changed-user-id-symbol
                                   (gethash changed-user-id leman-users)))
                   (user-displayname (if changed-user
                                         (leman--user-displayname-in room changed-user)
                                       changed-user-id)))
        (leman-room--indent
         (leman-room-wrap-prefix
           (if (not changed-user)
               (format "%s sent a power-level event"
                       (propertize sender-displayname
                                   'help-echo sender-id))
             (format "%s set %s's power level to %s"
                     (propertize sender-displayname
                                 'help-echo sender-id)
                     (propertize user-displayname 'help-echo changed-user-id)
                     new-level))
           'face 'leman-room-membership))))))

(leman-room-defevent "m.room.canonical_alias"
  (leman-room--insert-event event))

(defun leman-room--format-canonical-alias-event (event room _session)
  "Return canonical alias EVENT in ROOM formatted as a string."
  (pcase-let (((cl-struct leman-event sender
                          ;; TODO: Include alt_aliases, maybe.
                          ;; TODO: Include old alias when it is being replaced.
                          (content (map alias)))
               event))
    (leman-room--indent
     (leman-room-wrap-prefix
       (format "%s set the canonical alias to <%s>"
               (propertize (leman--user-displayname-in room sender)
                           'help-echo (leman-user-id sender))
               alias)
       'face 'leman-room-membership))))

(leman-room-defevent "m.room.redaction"
  ;; We handle redaction events here rather than an `leman-defevent' handler.  This way we
  ;; do less work for events in rooms that the user isn't looking at, at the cost of doing
  ;; a bit more work when a room's buffer is prepared.
  (pcase-let* (((cl-struct leman-event (local (map ('redacts redacted-id)))) event)
               ((cl-struct leman-room timeline) leman-room)
               (redacted-event (cl-find redacted-id timeline
                                        :key #'leman-event-id :test #'equal))
               (redacted-edit-events (cl-remove-if-not (lambda (timeline-event)
                                                         (pcase-let (((cl-struct leman-event
                                                                                 (content
                                                                                  (map ('m.relates_to
                                                                                        (map ('event_id related-id)
                                                                                             ('rel_type rel-type))))))
                                                                      timeline-event))
                                                           (and (equal redacted-id related-id)
                                                                (equal "m.replace" rel-type))))
                                                       timeline)))
    (leman-debug event redacted-event redacted-edit-events)
    (cl-loop for edit-event in redacted-edit-events
             do (cl-pushnew event (alist-get 'redacted-by (leman-event-local edit-event))))
    (when redacted-event
      (cl-pushnew event (alist-get 'redacted-by (leman-event-local redacted-event)))
      (pcase-let* (((cl-struct leman-event (content
                                            (map ('m.relates_to
                                                  (map ('event_id related-id)
                                                       ('rel_type rel-type))))))
                    redacted-event))
        (pcase rel-type
          ("m.annotation"
           ;; Redacted annotation/reaction.  NOTE: Since we link annotations in a -room
           ;; event handler (rather than in a non-room handler), we also unlink redacted
           ;; ones here.
           (when-let (annotated-event (cl-find related-id timeline
                                               :key #'leman-event-id :test #'equal))
             ;; Remove it from the related event's local slot.
             (setf (map-elt (leman-event-local annotated-event) 'reactions)
                   (cl-remove redacted-id (map-elt (leman-event-local annotated-event) 'reactions)
                              :key #'leman-event-id :test #'equal))
             ;; Invalidate the related event's node.
             (when-let (node (leman-room--ewoc-last-matching leman-ewoc
                               (lambda (data)
                                 (and (leman-event-p data)
                                      (equal related-id (leman-event-id data))))))
               (ewoc-invalidate leman-ewoc node)))))))
    ;; Invalidate the redacted event's node.
    (when-let ((node (leman-room--ewoc-last-matching leman-ewoc
                       (lambda (data)
                         (and (leman-event-p data)
                              (pcase-let (((cl-struct leman-event id
                                                      (content
                                                       (map ('m.relates_to
                                                             (map ('event_id related-id)
                                                                  ('rel_type rel-type))))))
                                           data))
                                (or (equal redacted-id id)
                                    (and (equal "m.replace" rel-type)
                                         (equal redacted-id related-id)))))))))
      (leman-debug node)
      (ewoc-invalidate leman-ewoc node))))

(defun leman-room--svg-rendering-p (room)
  "Return non-nil when ROOM is currently rendered with SVG images."
  (when-let* ((buffer (map-elt (leman-room-local room) 'buffer))
              ((buffer-live-p buffer)))
    (buffer-local-value 'leman-room--svg-enabled-p buffer)))

(defun leman-room--typing-footer (names room)
  "Return the EWOC footer string showing NAMES typing."
  (if (null names)
      ""
    (concat
     (if (leman-room--svg-rendering-p room)
         (propertize " " 'display
                     (svg-lib-tag "typing" (svg-lib-style-compute-default
                                             'leman-room-reactions)))
       (propertize "Typing:" 'face 'leman-room-reactions))
     " "
     (propertize (string-join names ", ") 'face 'leman-room-reactions))))

(leman-room-defevent "m.typing"
  (pcase-let* (((cl-struct leman-session user) leman-session)
               ((cl-struct leman-user (id local-user-id)) user)
               ((cl-struct leman-event content) event)
               ((map ('user_ids user-ids)) content)
               (names))
    (setf user-ids (delete local-user-id user-ids))
    (unless (zerop (length user-ids))
      (setf names (cl-loop for id across user-ids
                           for user = (gethash id leman-users)
                           if user
                           collect (leman--user-displayname-in leman-room user)
                           else collect id)))
    (with-silent-modifications
      (setf (map-elt (leman-room-local leman-room) 'typing) names)
      (leman-room--ewoc-set-hf leman-ewoc "" (leman-room--typing-footer names leman-room)))))

(leman-room-defevent "m.room.avatar"
  (leman-room--insert-event event))

(leman-room-defevent "org.matrix.msc3015.m.room.name.override"
  (ignore event)
  (setf (leman-room-display-name leman-room) (leman--room-display-name leman-room))
  (rename-buffer (leman-room--buffer-name leman-room)))

(leman-room-defevent "m.room.member"
  (with-silent-modifications
    (leman-room--insert-event event)
    ;; A member's display name may be wider than the left margin:
    ;; grow the margin so names still show in full.  Existing lines
    ;; re-flow, as their margin fillers re-evaluate `left-margin' on
    ;; redisplay.
    (when-let* ((leman-room-sender-in-left-margin)
                (user (gethash (leman-event-state-key event) leman-users))
                ((> (+ (string-width (leman--user-displayname-in leman-room user)) 2)
                    leman-room-left-margin-width))
                (width (leman-room--sender-margin-width leman-room))
                ((> width leman-room-left-margin-width)))
      (setf leman-room-left-margin-width width
            left-margin-width width)
      (when-let ((window (get-buffer-window)))
        (set-window-margins window width right-margin-width)))))

(leman-room-defevent "m.room.encrypted"
  (leman-room--insert-event event))

(leman-room-defevent "m.room.message"
  (pcase-let* (((cl-struct leman-event content unsigned) event)
               ((map ('m.relates_to (map ('rel_type rel-type) ('event_id replaces-event-id)))) content)
               ((map ('m.relations (map ('m.replace (map ('event_id replaced-by-id)))))) unsigned))
    ;; NOTE: Thread replies, and their edits, are recorded in the
    ;; thread data, and shown in open thread views, by
    ;; `leman-room--thread-event', for rooms without buffers too.
    (cond ((and (equal "m.replace" rel-type)
                (leman-room--thread-event-for-id replaces-event-id leman-room))
           ;; Event edits a thread reply, which is not shown in the main timeline.
           nil)
          ((equal "m.thread" rel-type)
           ;; Thread reply: not shown in the main timeline, but in its root's chip.
           (leman-room--invalidate-thread-root (leman-room--thread-root-id event)))
          ((and leman-room-replace-edited-messages
                replaces-event-id (equal "m.replace" rel-type))
           ;; Event replaces existing event: find and replace it in buffer if possible, otherwise insert it.
           (or (leman-room--replace-event event)
               (progn
                 (leman-debug "Unable to replace event ID: inserting instead." replaces-event-id)
                 (leman-room--insert-event event))))
          ;; New event.
          (replaced-by-id
           (leman-debug "Event replaced: not inserting." replaced-by-id))
          ;; Not replaced: insert it.
          (t (when (leman-room--own-visible-message-p event
                          (leman-user-id (leman-session-user leman-session)))
               ;; The previous own message's seen marker moves to this
               ;; one: re-render its header.
               (leman-room--refresh-seen-marker leman-room))
             (if-let ((edit-node (leman-room--edit-node event)))
                 ;; An edit of the event came first (e.g. the event is in
                 ;; an earlier batch of messages than its edit), and was
                 ;; inserted alone: insert the event, and replace it with
                 ;; the edit, in its place.
                 (let ((edit (ewoc-data edit-node)))
                   (leman-room--delete-event-node edit-node)
                   (leman-room--insert-event event)
                   (leman-room--replace-event edit))
               (leman-room--insert-event event))))))

(leman-room-defevent "m.room.tombstone"
  (pcase-let* (((cl-struct leman-event content) event)
               ((map body ('replacement_room new-room-id)) content)
               (session leman-session)
               (button (leman--button-buttonize
                        (propertize new-room-id 'help-echo "Join replacement room")
                        (lambda (_)
                          (leman-room-join new-room-id session))))
               (banner (format "This room has been replaced.  Explanation:%S  Replacement room: <%s>" body button)))
    (add-face-text-property 0 (length banner) 'font-lock-warning-face t banner)
    ;; NOTE: We assume that no more typing events will be received,
    ;; which would replace the footer.
    (leman-room--insert-event event)
    (leman-room--ewoc-set-hf leman-ewoc banner banner)))

;;;;; Read markers

;; Marking rooms as read and showing lines where marks are.

(leman-room-defevent "m.read"
  (leman-room-move-read-markers leman-room
    :read-event (leman-event-id event)))

(leman-room-defevent "m.fully_read"
  (leman-room-move-read-markers leman-room
    :fully-read-event (leman-event-id event)))

(defvar-local leman-room-read-receipt-marker nil
  "EWOC node for the room's read-receipt marker.")

(defvar-local leman-room-fully-read-marker nil
  "EWOC node for the room's fully-read marker.")

(defface leman-room-read-receipt-marker
  '((t (:inherit show-paren-match)))
  "Read marker line in rooms."
  :group 'leman-room-faces)

(defface leman-room-fully-read-marker
  '((t (:inherit isearch)))
  "Fully read marker line in rooms."
  :group 'leman-room-faces)

(defcustom leman-room-send-read-receipts t
  "Whether to send read receipts.
Also controls whether the read-receipt marker in a room is moved
automatically."
  :type 'boolean
  :group 'leman-room)

(defun leman-room-read-receipt-idle-timer ()
  "Update read receipts in visible Leman room buffers.
To be called from timer stored in
`leman-read-receipt-idle-timer'."
  (when leman-room-send-read-receipts
    (dolist (window (window-list))
      (when (and (eq 'leman-room-mode (buffer-local-value 'major-mode (window-buffer window)))
                 (buffer-local-value 'leman-room (window-buffer window))
                 (not (leman-session-revoked-p
                       (buffer-local-value 'leman-session (window-buffer window)))))
        (leman-room-update-read-receipt window)))))

(defun leman-room-update-read-receipt (window)
  "Update read receipt for room displayed in WINDOW.
Also, mark room's buffer as unmodified."
  (with-selected-window window
    (let ((read-receipt-node (leman-room--ewoc-last-matching leman-ewoc
                               (lambda (node-data)
                                 (eq 'leman-room-read-receipt-marker node-data))))
          (window-end-node (or (ewoc-locate leman-ewoc (window-end nil t))
                               (ewoc-nth leman-ewoc -1))))
      (when (or
             ;; The window's end has been scrolled to or past the position of the
             ;; receipt marker.
             (and read-receipt-node
                  (>= (window-end nil t) (ewoc-location read-receipt-node)))
             ;; The read receipt is outside of retrieved events.
             (not read-receipt-node))
        (let* ((event-node (when window-end-node
                             ;; It seems like `window-end-node' shouldn't ever be nil,
                             ;; but just in case...
                             (cl-typecase (ewoc-data window-end-node)
                               (leman-event window-end-node)
                               (t (leman-room--ewoc-next-matching leman-ewoc window-end-node
                                    #'leman-event-p #'ewoc-prev)))))
               (node-after-event (ewoc-next leman-ewoc event-node))
               (event))
          (when event-node
            (unless (or (when node-after-event
                          (<= (ewoc-location node-after-event) (window-end nil t)))
                        (>= (window-end) (point-max)))
              ;; The entire event is not visible: use the previous event.  (NOTE: This
              ;; isn't quite perfect, because apparently `window-end' considers a position
              ;; visible if even one pixel of its line is visible.  This will have to be
              ;; good enough for now.)
              ;; FIXME: Workaround that an entire line's height need not be displayed for it to be considered so.
              (setf event-node (leman-room--ewoc-next-matching leman-ewoc event-node
                                 #'leman-event-p #'ewoc-prev)))
            (setf event (ewoc-data event-node))
            ;; Mark the buffer as not modified so that will not contribute to its being
            ;; considered unread.  NOTE: This will mean that any room buffer displayed in
            ;; a window will have its buffer marked unmodified when this function is
            ;; called.  This is probably for the best.
            (set-buffer-modified-p nil)
            (unless (alist-get event leman-room-read-receipt-request)
              ;; No existing request for this event: cancel any outstanding request and
              ;; send a new one.
              (when-let ((request-process (car (map-values leman-room-read-receipt-request))))
                (when (process-live-p request-process)
                  (interrupt-process request-process)))
              (setf leman-room-read-receipt-request nil)
              (setf (alist-get event leman-room-read-receipt-request)
                    (leman-room-mark-read leman-room leman-session
                      :read-event event)))))))))

(defun leman-room-goto-fully-read-marker ()
  "Move to the fully-read marker in the current room."
  (interactive)
  (if-let ((fully-read-pos (when leman-room-fully-read-marker
                             (ewoc-location leman-room-fully-read-marker))))
      (with-suppressed-warnings ((obsolete point))
        ;; I like using `point' as a GV, and I object to its being obsoleted (and said so
        ;; on emacs-devel).
        (setf (point) fully-read-pos (window-start) fully-read-pos))
    ;; Unlike the fully-read marker, there doesn't seem to be a
    ;; simple way to get the user's read-receipt marker.  So if
    ;; we haven't seen either marker in the retrieved events, we
    ;; go back to the fully-read marker.
    (if-let* ((fully-read-event (alist-get "m.fully_read" (leman-room-account-data leman-room) nil nil #'equal))
              (fully-read-event-id (map-nested-elt fully-read-event '(content event_id))))
        ;; Fully-read account-data event is known.
        (if (gethash fully-read-event-id (leman-session-events leman-session))
            ;; The fully-read event (i.e. the message event that was read, not the
            ;; account-data event) is already retrieved, but the marker is not present in
            ;; the buffer (this shouldn't happen, but somehow, it can): Reset the marker,
            ;; which should work around the problem.
            (leman-room-mark-read leman-room leman-session
              :fully-read-event (gethash fully-read-event-id (leman-session-events leman-session)))
          ;; Fully-read event not retrieved: search for it in room history.
          (let ((buffer (current-buffer)))
            (message "Searching for first unread event...")
            (leman-room-retro-to leman-room leman-session fully-read-event-id
              :then (lambda ()
                      (with-current-buffer buffer
                        ;; HACK: Should probably call this function elsewhere, in a hook or something.
                        (leman-room-move-read-markers leman-room)
                        (leman-room-goto-fully-read-marker))))))
      (error "Room has no fully-read event"))))

(cl-defun leman-room-mark-read (room session &key read-event fully-read-event)
  "Mark ROOM on SESSION as read on the server.
Set \"m.read\" to READ-EVENT and \"m.fully_read\" to
FULLY-READ-EVENT.  Return the API request.

Interactively, mark both types as read up to event at point."
  (declare (indent defun))
  (interactive
   (progn
     (cl-assert (equal 'leman-room-mode major-mode) nil
                "This command is to be used in `leman-room-mode' buffers")
     (let* ((node (ewoc-locate leman-ewoc))
            (event-at-point (cl-typecase (ewoc-data node)
                              (leman-event (ewoc-data node))
                              (t (when-let ((prev-event-node (leman-room--ewoc-next-matching leman-ewoc node
                                                               #'leman-event-p #'ewoc-prev)))
                                   (ewoc-data prev-event-node)))))
            (last-event (ewoc-data (leman-room--ewoc-last-matching leman-ewoc #'leman-event-p)))
            (event-to-mark-read (if (eq event-at-point last-event)
                                    ;; The node is at the end of the buffer: use the last event in the timeline
                                    ;; instead of the last node in the EWOC, because the last event in the timeline
                                    ;; might not be the last event in the EWOC (e.g. a reaction to an earlier event).
                                    ;; Thread replies are skipped: they are read in their thread.
                                    (or (leman-threads-latest-main-event leman-room leman-session)
                                        last-event)
                                  event-at-point)))
       (list leman-room leman-session
             :read-event event-to-mark-read
             :fully-read-event event-to-mark-read))))
  (cl-assert room) (cl-assert session) (cl-assert (or read-event fully-read-event))
  (if (not fully-read-event)
      ;; Sending only a read receipt, which uses a different endpoint
      ;; than when setting the fully-read marker or both.
      (leman-room-send-receipt room session read-event)
    ;; Setting the fully-read marker, and maybe the "m.read" one too.
    (pcase-let* (((cl-struct leman-room (id room-id)) room)
                 (endpoint (format "rooms/%s/read_markers" (url-hexify-string room-id)))
                 (data (leman-alist "m.fully_read" (leman-event-id fully-read-event))))
      (when read-event
        (push (cons "m.read" (leman-event-id read-event)) data))
      ;; NOTE: See similar code in `leman-room-update-read-receipt'.
      (let ((request-process (leman-api session endpoint :method 'post :data (json-encode data)
                               :then (lambda (_data)
                                       (leman-room-move-read-markers room
                                         :read-event read-event :fully-read-event fully-read-event)
                                       (leman--update-unread-indicator))
                               :else (lambda (plz-error)
                                       (pcase (plz-error-message plz-error)
                                         ("curl process interrupted"
                                          ;; Ignore this, because it happens when we
                                          ;; update a read marker before the previous
                                          ;; update request is completed.
                                          nil)
                                         (_ (signal 'leman-api-error
                                                    (list (format "Leman: (leman-room-mark-read) Unexpected API error: %s"
                                                                  plz-error)
                                                          plz-error))))))))
        (when-let ((room-buffer (alist-get 'buffer (leman-room-local room))))
          ;; NOTE: Ideally we would do this before sending the new request, but to make
          ;; the code much simpler, we do it afterward.
          (with-current-buffer room-buffer
            (when-let ((request-process (car (map-values leman-room-read-receipt-request))))
              (when (process-live-p request-process)
                (interrupt-process request-process)))
            (setf leman-room-read-receipt-request nil
                  (alist-get read-event leman-room-read-receipt-request) request-process)))))))

(cl-defun leman-room-send-receipt (room session event &key (type "m.read"))
  "Send receipt of TYPE for EVENT to ROOM on SESSION."
  (pcase-let* (((cl-struct leman-room (id room-id)) room)
               ((cl-struct leman-event (id event-id)) event)
               (endpoint (format "rooms/%s/receipt/%s/%s"
                                 (url-hexify-string room-id) type
                                 (url-hexify-string event-id))))
    (leman-api session endpoint :method 'post :data "{}"
      :then (pcase type
              ("m.read" (lambda (_data)
                          (leman-room-move-read-markers room
                            :read-event event)))
              ;; No other type is yet specified.
              (_ #'ignore)))))

(cl-defun leman-room-move-read-markers
    (room &key
          (read-event (when-let ((event (alist-get "m.read" (leman-room-account-data room) nil nil #'equal)))
                        (map-nested-elt event '(content event_id))))
          (fully-read-event (when-let ((event (alist-get "m.fully_read" (leman-room-account-data room) nil nil #'equal)))
                              (map-nested-elt event '(content event_id)))))
  "Move read markers in ROOM to READ-EVENT and FULLY-READ-EVENT.
Each event may be an `leman-event' struct or an event ID.  This
updates the markers in ROOM's buffer, not on the server; see
`leman-room-mark-read' for that."
  (declare (indent defun))
  (cl-labels ((update-marker (symbol to-event)
                (let* ((old-node (symbol-value symbol))
                       (new-event-id (cl-etypecase to-event
                                       (leman-event (leman-event-id to-event))
                                       (string to-event)))
                       ;; FIXME: Some events, like reactions, are not inserted into the
                       ;; EWOC directly, and if a read marker refers to such an event, the
                       ;; place for the read marker will not be found.
                       (event-node (leman-room--ewoc-last-matching leman-ewoc
                                     (lambda (data)
                                       (and (leman-event-p data)
                                            (equal (leman-event-id data) new-event-id)))))
                       (inhibit-read-only t))
                  (with-silent-modifications
                    (when old-node
                      (ewoc-delete leman-ewoc old-node))
                    (set symbol (when event-node
                                  ;; If the event hasn't been inserted into the buffer yet,
                                  ;; this might be nil.  That shouldn't happen, but...
                                  (ewoc-enter-after leman-ewoc event-node symbol)))))))
    (when-let ((buffer (alist-get 'buffer (leman-room-local room))))
      ;; MAYBE: Error if no buffer?  Or does it matter?
      (with-current-buffer buffer
        (when read-event
          (update-marker 'leman-room-read-receipt-marker read-event))
        (when fully-read-event
          (update-marker 'leman-room-fully-read-marker fully-read-event))))
    ;; NOTE: Return nil so that, in the event this function is called manually with `eval-expression',
    ;; it does not cause an error due to the return value being an EWOC node, which is a structure too
    ;; big and/or circular to print.  (This was one of those bugs that only happens WHEN debugging.)
    nil))

(defun leman-room-scroll-up-mark-read ()
  "Scroll buffer contents up, move fully read marker, and bury when at end.
Moves fully read marker to the top of the window (when the
marker's position is within the range of received events).  At
end-of-buffer, moves fully read marker to after the last event,
buries the buffer and shows the next unread room, if any."
  (declare (function leman-tabulated-room-list-next-unread "leman-tabulated-room-list")
           (function leman-room-list-next-unread "leman-room-list"))
  (interactive)
  (if (= (window-point) (point-max))
      (progn
        ;; At the bottom of the buffer: mark read and show next unread room.
        (when leman-room-mark-rooms-read
          (leman-room-mark-read leman-room leman-session
            :read-event (ewoc-data (leman-room--ewoc-last-matching leman-ewoc
                                     (lambda (data) (leman-event-p data))))
            :fully-read-event (ewoc-data (leman-room--ewoc-last-matching leman-ewoc
                                           (lambda (data) (leman-event-p data))))))
        (set-buffer-modified-p nil)
        (if-let ((rooms-window (cl-find-if (lambda (window)
                                             (member (buffer-name (window-buffer window))
                                                     '("*Leman Taxy*" "*Leman Rooms*")))
                                           (window-list))))
            ;; Rooms buffer already displayed: select its window and move to next unread room.
            (progn
              (select-window rooms-window)
              (funcall (pcase-exhaustive major-mode
                         ('leman-tabulated-room-list-mode #'leman-tabulated-room-list-next-unread)
                         ('leman-room-list-mode #'leman-room-list-next-unread))))
          ;; Rooms buffer not displayed: bury this room buffer, which should usually
          ;; result in another room buffer or the rooms list buffer being displayed.
          (bury-buffer))
        (when (member major-mode '(leman-tabulated-room-list-mode leman-room-list-mode))
          ;; Back in the room-list buffer: revert it.
          (revert-buffer)))
    ;; Not at the bottom of the buffer: scroll.
    (condition-case _err
        (scroll-up-command)
      (end-of-buffer (set-window-point nil (point-max))))
    (when-let* ((node (ewoc-locate leman-ewoc (window-start)))
                (event-node (leman-room--ewoc-next-matching leman-ewoc node
                              #'leman-event-p #'ewoc-prev))
                (fully-read-pos (and leman-room-fully-read-marker
                                     (ewoc-location leman-room-fully-read-marker)))
                ((< fully-read-pos (ewoc-location event-node))))
      ;; Move fully-read marker to top of window.
      (leman-room-mark-read leman-room leman-session :fully-read-event (ewoc-data event-node)))))

;;;;; EWOC

(cl-defun leman-room--ewoc-next-matching (ewoc node pred &optional (move-fn #'ewoc-next))
  "Return the next node in EWOC after NODE that PRED is true of.
PRED is called with node's data.  Moves to next node by MOVE-FN."
  (declare (indent defun))
  (cl-loop do (setf node (funcall move-fn ewoc node))
           until (or (null node)
                     (funcall pred (ewoc-data node)))
           finally return node))

(defun leman-room--ewoc-last-matching (ewoc predicate)
  "Return the last node in EWOC matching PREDICATE.
PREDICATE is called with node's data.  Searches backward from
last node."
  (declare (indent defun))
  ;; Intended to be like `ewoc-collect', but returning as soon as a match is found.
  (cl-loop with node = (ewoc-nth ewoc -1)
           while node
           when (funcall predicate (ewoc-data node))
           return node
           do (setf node (ewoc-prev ewoc node))))

(cl-defun leman-room--insert-sender-headers
    (ewoc &optional (start-node (ewoc-nth ewoc 0)) (end-node (ewoc-nth ewoc -1)))
  ;; TODO: Use this in appropriate places.
  "Insert sender headers into EWOC.
Inserts headers between START-NODE and END-NODE, which default to
the first and last nodes in the buffer, respectively."
  (cl-labels ((message-event-p (data)
                (and (leman-event-p data)
                     (equal "m.room.message" (leman-event-type data)))))
    (when (and start-node (not (message-event-p (ewoc-data start-node))))
      ;; Start node not a message event: forward to next message event (and if none are
      ;; found, there's nothing to do).
      (setf start-node (leman-room--ewoc-next-matching ewoc start-node #'message-event-p)))
    (when end-node
      ;; Set end node to first message event after it.  (This simplifies the loop by
      ;; continuing until processing `end-node' or the last node, and ensures we fix
      ;; headers after any inserted messages: e.g. a message inserted before another
      ;; sender's, as thread buffers do, newest first.)
      (setf end-node (leman-room--ewoc-next-matching ewoc end-node #'message-event-p)))
    (let ((event-node start-node) prev-node done)
      (while (and event-node (not done))
        (setf done (eq event-node end-node))
        (setf prev-node
              ;; Find previous message or user header.
              (leman-room--ewoc-next-matching ewoc event-node
                (lambda (data)
                  (or (leman-room-sender-header-p data) (message-event-p data)))
                #'ewoc-prev))
        (let ((sender (leman-event-sender (ewoc-data event-node))))
          (cond ((not prev-node)
                 ;; No previous message/sender: insert sender.
                 (ewoc-enter-before ewoc event-node
                                    (leman-room--make-sender-header (ewoc-data event-node))))
                ((leman-room-sender-header-p (ewoc-data prev-node))
                 ;; Previous node is a sender.
                 (unless (equal sender
                                (leman-event-sender
                                 (leman-room-sender-header-event (ewoc-data prev-node))))
                   ;; Previous node is the wrong sender: fix it.
                   (ewoc-set-data prev-node
                                  (leman-room--make-sender-header (ewoc-data event-node)))))
                ((and (message-event-p (ewoc-data prev-node))
                      (not (equal sender (leman-event-sender (ewoc-data prev-node)))))
                 ;; Previous node is a message from a different sender: insert header.
                 (ewoc-enter-before ewoc event-node
                                    (leman-room--make-sender-header (ewoc-data event-node))))
                ((and (message-event-p (ewoc-data prev-node))
                      leman-room-sender-header-time-gap
                      (> (- (leman-event-origin-server-ts (ewoc-data event-node))
                            (leman-event-origin-server-ts (ewoc-data prev-node)))
                         (* leman-room-sender-header-time-gap 60000)))
                 ;; Same sender after a long silence: show the header
                 ;; again, so the new timestamp is visible.
                 (ewoc-enter-before ewoc event-node
                                    (leman-room--make-sender-header (ewoc-data event-node))))))
        (setf event-node (leman-room--ewoc-next-matching ewoc event-node #'message-event-p))))))

(defun leman-room--coalesce-nodes (a b ewoc)
  "Try to coalesce events in nodes A and B in EWOC.
Return absorbing node if coalesced."
  ;; NOTE: This does not coalesce two `leman-room-membership-events' nodes; it only
  ;; coalesces an individual membership event into another one or into an
  ;; `leman-room-membership-events' node.
  ;; TODO: Allow two `leman-room-membership-events' nodes to be coalesced.
  (cl-labels ((coalescable-p (node)
                (or (and (leman-event-p (ewoc-data node))
                         (member (leman-event-type (ewoc-data node)) '("m.room.member")))
                    (leman-room-membership-events-p (ewoc-data node)))))
    (when (and (coalescable-p a) (coalescable-p b))
      (let* ((absorbing-node (if (or (leman-room-membership-events-p (ewoc-data a))
                                     (not (leman-room-membership-events-p (ewoc-data b))))
                                 a b))
             (absorbed-node (if (eq absorbing-node a) b a)))
        (when (cl-etypecase (ewoc-data absorbing-node)
                (leman-room-membership-events
                 (pcase-exhaustive leman-room-coalesce-events
                   ((pred integerp)
                    (< (length (leman-room-membership-events-events (ewoc-data absorbing-node)))
                       leman-room-coalesce-events))
                   (`t t)))
                (leman-event
                 (setf (ewoc-data absorbing-node)
                       (leman-room-membership-events--update
                        (make-leman-room-membership-events
                         :events (list (ewoc-data absorbing-node)))))))
          (push (ewoc-data absorbed-node)
                (leman-room-membership-events-events (ewoc-data absorbing-node)))
          (leman-room-membership-events--update (ewoc-data absorbing-node))
          (ewoc-delete ewoc absorbed-node)
          (ewoc-invalidate ewoc absorbing-node)
          absorbing-node)))))

(defun leman-room--timestamped-node-p (data)
  "Return non-nil if ewoc node datum DATA has a timestamp."
  (pcase data
    ((pred leman-event-p) t)
    ((pred leman-room-membership-events-p) t)))

(defun leman-room--read-marker-node-p (data)
  "Return non-nil if ewoc node datum DATA is a read marker."
  (member data '(leman-room-fully-read-marker
                 leman-room-read-receipt-marker)))

(defun leman-room--node-ts (data)
  "Return the timestamp of ewoc node datum DATA in milliseconds."
  (pcase data
    ((pred leman-event-p) (or (map-elt (leman-event-local data) 'original-ts)
                              (leman-event-origin-server-ts data)))
    ((pred leman-room-membership-events-p)
     ;; Not sure whether to use earliest or latest ts; let's try this for now.
     (leman-room-membership-events-earliest-ts data))))

(defun leman-room--node-ts< (a b)
  "Return non-nil if ewoc node datum A's timestamp is before B's."
  (< (leman-room--node-ts a) (leman-room--node-ts b)))

(defun leman-room--insert-event (event)
  "Insert EVENT into current buffer."
  (cl-labels ((format-event (event)
                (format "TS:%S (%s)  Sender:%s  Message:%S"
                        (/ (leman-event-origin-server-ts event) 1000)
                        (format-time-string "%Y-%m-%d %H:%M:%S"
                                            (/ (leman-event-origin-server-ts event) 1000))
                        (leman-user-id (leman-event-sender event))
                        (when (alist-get 'body (leman-event-content event))
                          (substring-no-properties
                           (truncate-string-to-width (alist-get 'body (leman-event-content event)) 20))))))
    (leman-debug "INSERTING NEW EVENT: " (format-event event))
    (let* ((ewoc leman-ewoc)
           (event-node-before (leman-room--ewoc-node-before ewoc event #'leman-room--node-ts< :pred #'leman-room--timestamped-node-p))
           new-node)
      ;; HACK: Insert after any read markers.
      (cl-loop for node-after-node-before = (ewoc-next ewoc event-node-before)
               while node-after-node-before
               while (leman-room--read-marker-node-p (ewoc-data node-after-node-before))
               do (setf event-node-before node-after-node-before))
      (setf new-node (if (not event-node-before)
                         (let ((first-node (ewoc-nth ewoc 0)))
                           (cond ((not first-node)
                                  (leman-debug "No event before it: add first.")
                                  (leman-debug "EWOC empty: add first.")
                                  (ewoc-enter-first ewoc event))
                                 ((and (leman-room-sender-header-p (ewoc-data first-node))
                                       (equal (leman-event-sender event)
                                              (leman-event-sender
                                               (leman-room-sender-header-event
                                                (ewoc-data first-node)))))
                                  (leman-debug "No event before it: add first.")
                                  (leman-debug "EWOC not empty.")
                                  (leman-debug "First node is header for this sender: insert after it, instead.")
                                  (setf event-node-before first-node)
                                  (ewoc-enter-after ewoc first-node event))
                                 (t
                                  (leman-debug "No event before it: add first.")
                                  (leman-debug "EWOC not empty.")
                                  (leman-debug "First node is not header for this sender: insert first.")
                                  (ewoc-enter-first ewoc event))))
                       (leman-debug "Found event before new event: insert after it.")
                       (when-let ((next-node (ewoc-next ewoc event-node-before)))
                         (when (and (leman-room-sender-header-p (ewoc-data next-node))
                                    (equal (leman-event-sender event)
                                           (leman-event-sender
                                            (leman-room-sender-header-event
                                             (ewoc-data next-node)))))
                           (leman-debug "Next node is header for this sender: insert after it, instead.")
                           (setf event-node-before next-node)))
                       (leman-debug "Inserting after event"
                                    ;; NOTE: `format-event' is only for debugging, and it
                                    ;; doesn't handle user headers, so commenting it out or now.
                                    ;; (format-event (ewoc-data event-node-before))

                                    ;; NOTE: And it's *Very Bad* to pass the raw node data
                                    ;; to `leman-debug', because it makes event insertion
                                    ;; *Very Slow*.  So we just comment that out for now.
                                    ;; (ewoc-data event-node-before)
                                    )
                       (ewoc-enter-after ewoc event-node-before event)))
      (when leman-room-coalesce-events
        ;; Try to coalesce events.
        ;; TODO: Move this to a separate function and call it from where this function is called.
        (setf new-node (or (when event-node-before
                             (leman-room--coalesce-nodes event-node-before new-node ewoc))
                           (when (ewoc-next ewoc new-node)
                             (leman-room--coalesce-nodes new-node (ewoc-next ewoc new-node) ewoc))
                           new-node)))
      (when leman-room-sender-in-headers
        (leman-room--insert-sender-headers ewoc new-node new-node))
      ;; NOTE: A full rescan: coalescing may have deleted nodes a
      ;; divider preceded, leaving it stale; rescanning the whole
      ;; buffer fixes such dividers, whatever the arrival order was.
      (unless leman-room--defer-day-separators
        (leman-room--insert-day-separators ewoc))
      ;; Return new node.
      new-node)))

(defun leman-room--replace-event (new-event)
  "Replace appropriate event with NEW-EVENT in current buffer.
If replaced event is not found, return nil, otherwise non-nil."
  (let* ((ewoc leman-ewoc)
         (old-event-node (leman-room--ewoc-last-matching ewoc
                           (lambda (data)
                             (cl-typecase data
                               (leman-event (leman--events-equal-p data new-event)))))))
    (when old-event-node
      ;; TODO: Record old events in new event's local data, and make it accessible when inspecting the new event.
      (let ((node-before (ewoc-prev ewoc old-event-node))
            (inhibit-read-only t)
            (old-event (ewoc-data old-event-node)))
        ;; The original event's client-side data (e.g. reactions) and
        ;; read receipts are attached to it: carry them over so they
        ;; aren't lost when the edit replaces it in the buffer.
        (when-let ((old-local (leman-event-local old-event)))
          (setf (leman-event-local new-event)
                (append (leman-event-local new-event) old-local)))
        ;; The edit is in the original's place: events inserted later
        ;; are sorted by the original's timestamp (see
        ;; `leman-room--node-ts').
        (setf (map-elt (leman-event-local new-event) 'original-ts)
              (leman-room--node-ts old-event))
        (when-let ((old-receipts (leman-event-receipts old-event)))
          (setf (leman-event-receipts new-event) old-receipts))
        (ewoc-delete ewoc old-event-node)
        (if node-before
            (ewoc-enter-after ewoc node-before new-event)
          (ewoc-enter-first ewoc new-event))))))

(defun leman-room--edit-node (event)
  "Return the node of an edit of EVENT in current buffer, if any."
  (let ((id (leman-event-id event)))
    (leman-room--ewoc-last-matching leman-ewoc
      (lambda (data)
        (and (leman-event-p data)
             (not (equal id (leman-event-id data)))
             (equal id (leman-room--original-event-id data)))))))

(defun leman-room--delete-event-node (node)
  "Delete event NODE from current buffer.
Also delete its sender header, if no message is left under it."
  (let* ((ewoc leman-ewoc)
         (prev (ewoc-prev ewoc node))
         (next (ewoc-next ewoc node))
         (inhibit-read-only t))
    (ewoc-delete ewoc node)
    (when (and prev (leman-room-sender-header-p (ewoc-data prev))
               (not (and next (leman-event-p (ewoc-data next))
                         (equal "m.room.message" (leman-event-type (ewoc-data next))))))
      (ewoc-delete ewoc prev))))

(cl-defun leman-room--ewoc-node-before (ewoc data <-fn
                                             &key (from 'last) (pred #'identity))
  "Return node in EWOC that matches PRED and belongs before DATA by <-FN.
Search from FROM (either `first' or `last')."
  (cl-assert (member from '(first last)))
  (if (null (ewoc-nth ewoc 0))
      (leman-debug "EWOC is empty: returning nil.")
    (leman-debug "EWOC has data: add at appropriate place.")
    (cl-labels ((next-matching (ewoc node next-fn pred)
                  (cl-loop do (setf node (funcall next-fn ewoc node))
                           until (or (null node)
                                     (funcall pred (ewoc-data node)))
                           finally return node)))
      (let* ((next-fn (pcase from ('first #'ewoc-next) ('last #'ewoc-prev)))
             (start-node (ewoc-nth ewoc (pcase from ('first 0) ('last -1)))))
        (unless (funcall pred (ewoc-data start-node))
          (setf start-node (next-matching ewoc start-node next-fn pred)))
        (if (funcall <-fn (ewoc-data start-node) data)
            (progn
              (leman-debug "New data goes before start node.")
              start-node)
          (leman-debug "New data goes after start node: find node before new data.")
          (let ((compare-node start-node))
            (cl-loop while (setf compare-node (next-matching ewoc compare-node next-fn pred))
                     until (funcall <-fn (ewoc-data compare-node) data)
                     finally return (if compare-node
                                        (progn
                                          (leman-debug "Found place: enter there.")
                                          compare-node)
                                      (leman-debug "Reached end of collection: insert there.")
                                      (pcase from
                                        ('first (ewoc-nth ewoc -1))
                                        ('last nil))))))))))

;;;;; Formatting

(cl-defstruct (leman-room-day-separator
               (:constructor leman-room--make-day-separator (ts)))
  "A divider marking the start of a new day in the timeline.
TS is the timestamp, in milliseconds, of the first event of the
day."
  ts)

(defun leman-room--node-day (data)
  "Return the day number of node datum DATA's timestamp.
DATA may be an event or a membership-events node."
  (time-to-days (/ (leman-room--node-ts data) 1000)))

(defun leman-room--day-separator-label (ts)
  "Return the label for the day containing timestamp TS."
  (pcase (- (time-to-days (/ ts 1000)) (time-to-days nil))
    (0 "Today")
    (1 "Yesterday")
    (_ (format-time-string "%A %d %B" (/ ts 1000)))))

(defun leman-room--insert-day-separators (ewoc)
  "Make EWOC's day dividers precede the first event of each day.
Dividers already in place are kept, their text untouched (so that,
e.g. a window's start on one stays put); stale ones are removed,
and missing ones inserted.  The pass is idempotent."
  (when leman-room-day-separators
    ;; The buffer is read-only, and `ewoc-delete' below removes text
    ;; without inhibiting that itself.
    (let ((inhibit-read-only t)
          (node (ewoc-nth ewoc 0))
          last-day separators)
      (cl-flet ((separator-day (node)
                  (time-to-days (/ (leman-room-day-separator-ts (ewoc-data node)) 1000))))
        (while node
          (let ((data (ewoc-data node))
                (next (ewoc-next ewoc node)))
            (cond ((leman-room-day-separator-p data)
                   (push node separators))
                  ((leman-room--timestamped-node-p data)
                   (let ((day (leman-room--node-day data))
                         (keep nil))
                     (when (and last-day (/= day last-day))
                       ;; The divider goes above the event's sender
                       ;; header (if any), not between the header and
                       ;; its message.
                       (let ((insert-at node))
                         (cl-loop for prev = (ewoc-prev ewoc insert-at)
                                  while (and prev (or (leman-room-sender-header-p (ewoc-data prev))
                                                      (leman-user-p (ewoc-data prev))))
                                  do (setf insert-at prev))
                         (setf keep (cl-find-if (lambda (separator)
                                                  (and (eq separator (ewoc-prev ewoc insert-at))
                                                       (= day (separator-day separator))))
                                                separators))
                         (if keep
                             ;; E.g. "Today" has become "Yesterday".
                             (unless (save-excursion
                                       (goto-char (ewoc-location keep))
                                       (search-forward (leman-room--day-separator-label
                                                        (leman-room-day-separator-ts
                                                         (ewoc-data keep)))
                                                       (line-end-position) t))
                               (ewoc-invalidate ewoc keep))
                           (ewoc-enter-before ewoc insert-at
                                              (leman-room--make-day-separator
                                               (leman-room--node-ts data))))))
                     (dolist (separator separators)
                       (unless (eq separator keep)
                         (ewoc-delete ewoc separator)))
                     (setf last-day day
                           separators nil))))
            (setf node next)))
        ;; Dividers after the last event.
        (dolist (separator separators)
          (ewoc-delete ewoc separator))))))

(defun leman-room--display-width (string)
  "Return the display width of STRING in columns.
Accounts for image display specifications, e.g. the shield's."
  (declare (function image-size "image"))
  (or (when-let* ((display (get-text-property 0 'display string))
                  ((and (consp display) (eq (car display) 'image)))
                  ((display-images-p)))
        (ceiling (/ (car (image-size display t))
                    (float (frame-char-width)))))
      (string-width string)))

(defun leman-room--own-visible-message-p (event my-id)
  "Return non-nil when EVENT is MY-ID's own displayable message.
That is, a \"m.room.message\" event that is neither an edit nor a
thread reply (neither shows as its own line in the timeline)."
  (and (equal (leman-event-type event) "m.room.message")
       (equal (leman-user-id (leman-event-sender event)) my-id)
       (not (member (map-nested-elt (leman-event-content event)
                                    '(m.relates_to rel_type))
                    '("m.replace" "m.thread")))))

(defun leman-room--seen-users (event room session)
  "Return the user IDs who have read up to EVENT in ROOM on SESSION.
A read receipt counts when it points at EVENT or at any later
event in ROOM's timeline (the timeline is ordered latest-first)."
  (when-let* ((my-index (cl-position (leman-event-id event)
                                     (leman-room-timeline room)
                                     :key #'leman-event-id :test #'equal))
              (my-id (leman-user-id (leman-session-user session)))
              (readers (make-hash-table :test #'equal)))
    (cl-loop for user-id being the hash-keys of (leman-room-receipts room)
             using (hash-value receipt)
             unless (equal user-id my-id)
             do (cl-pushnew user-id (gethash (car receipt) readers nil)
                            :test #'equal))
    (cl-loop for index from 0
             for other in (leman-room-timeline room)
             while (<= index my-index)
             nconc (gethash (leman-event-id other) readers))))

(defun leman-room--format-seen (event room session)
  "Return the seen-indicator string for EVENT in ROOM on SESSION.
The marker is shown only on SESSION user's latest message, and
only when at least one other member's read receipt covers it."
  (when-let* ((my-id (leman-user-id (leman-session-user session)))
              ((equal (leman-user-id (leman-event-sender event)) my-id))
              ;; Only the latest own message gets the marker.
              (latest (cl-loop for other in (leman-room-timeline room)
                               when (leman-room--own-visible-message-p other my-id)
                               return other))
              ((equal (leman-event-id latest) (leman-event-id event)))
              (user-ids (leman-room--seen-users event room session))
              ((not (null user-ids))))
    (let ((names (mapcar (lambda (user-id)
                           (or (when-let ((user (gethash user-id leman-users)))
                                 (leman--user-displayname-in room user))
                               user-id))
                         user-ids)))
      (propertize (if (cdr user-ids) (format " ✓%d" (length user-ids)) " ✓")
                  'face 'leman-room-timestamp
                  'help-echo (concat "Seen by " (string-join names ", "))))))

(defun leman-room--format-sender-header (event session)
  "Return the sender header for EVENT on SESSION."
  (let* ((sender (leman-event-sender event))
         (timestamp (funcall (alist-get ?t leman-room-event-formatters)
                             event leman-room session))
         (seen (when leman-room-seen-indicator
                 (leman-room--format-seen event leman-room leman-session)))
         (shield (let ((shield (and (leman-room--shield-in-headers-p)
                                    (leman-room--format-shield event leman-room))))
                   (unless (or (null shield) (string-empty-p shield))
                     (concat " " shield)))))
    ;; The leading newline gives the header its own blank row above:
    ;; event text does not end with a newline (events are separated
    ;; by an invisible display space), and the avatar image would
    ;; otherwise share the last row of the previous message.
    (concat "\n"
            (leman-room--user-avatar sender session)
            (propertize (leman--format-user sender)
                        'display leman-room-username-display-property)
            ;; With `leman-room-timestamp-align-right', the timestamp
            ;; (with the seen marker and shield) sits at the right
            ;; edge of the window, as in other chat clients; the
            ;; display space stretches to push it there.
            (if leman-room-timestamp-align-right
                (propertize
                 " " 'display
                 `(space :align-to (- right ,(+ (leman-room--display-width timestamp)
                                                (if seen (string-width seen) 0)
                                                (if shield
                                                    (leman-room--display-width shield)
                                                  0)))))
              "  ")
            timestamp
            (or seen "")
            (or shield ""))))

(defun leman-room--refresh-seen-marker (room)
  "Re-render the sender header of ROOM's latest own message.
The seen marker only appears on the latest own message, so its
header must be re-rendered when a new message is sent or a read
receipt arrives."
  (when-let* ((buffer (map-elt (leman-room-local room) 'buffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when-let* ((my-id (leman-user-id (leman-session-user leman-session)))
                  (node (leman-room--ewoc-last-matching leman-ewoc
                          (lambda (data)
                            (and (leman-event-p data)
                                 (leman-room--own-visible-message-p data my-id)))))
                  (header-node (ewoc-prev leman-ewoc node))
                  ((leman-room-sender-header-p (ewoc-data header-node))))
        (ewoc-invalidate leman-ewoc header-node)))))

(defun leman-room--extending-faces (face)
  "Return the faces in FACE that extend to the end of the line.
FACE is a `face' property value.  On a newline, these faces
extend to the window's edge; see `:extend' in Info node
`(elisp)Face Attributes'."
  (cl-loop for f in (if (or (symbolp face) (keywordp (car-safe face)))
                        (list face)
                      face)
           when (if (symbolp f)
                    (and f (facep f) (eq t (face-attribute f :extend nil t)))
                  (and (consp f) (plist-get f :extend)))
           collect f))

(defun leman-room--pp-line (thing)
  "Insert THING with `leman-room--pp-thing', then end its line.
To be used as the pretty-printer of a separator-less ewoc.  Unlike
ewoc's own separator, the newline (and the event separator before
it, if any) takes the extending faces of THING's last character,
so that, e.g. a code block's background reaches the window's edge
on the block's last line too, as on its other lines."
  (let ((beg (point)))
    (leman-room--pp-thing thing)
    (let* ((end (point))
           (separator-p (and (> end beg)
                             (get-text-property (1- end) 'leman-room-event-separator)))
           (last (if separator-p (1- end) end))
           (faces (and (> last beg)
                       (leman-room--extending-faces
                        (get-text-property (1- last) 'face)))))
      (when (and faces separator-p)
        (put-text-property (1- end) end 'face faces))
      (insert (propertize "\n" 'face faces)))))

(defun leman-room--ewoc-set-hf (ewoc header footer)
  "Set EWOC's HEADER and FOOTER, each ending its own line.
The room ewoc has no separators (see `leman-room--pp-line')."
  (ewoc-set-hf ewoc (concat header "\n") (concat footer "\n")))

(defun leman-room--pp-thing (thing)
  "Pretty-print THING.
To be used as the pretty-printer for `ewoc-create'.  THING may be
an `leman-event', `leman-user', or `leman-room-sender-header'
struct."
  ;; TODO: Use handlers to insert so e.g. membership events can be inserted silently.

  ;; TODO: Use `cl-defmethod' and define methods for each of these THING types.  (I've
  ;; benchmarked thoroughly and found no difference in performance between using
  ;; `cl-defmethod' and using a `defun' with `pcase', so as long as the `cl-defmethod'
  ;; specializer is sufficient, I see no reason not to use it.)
  (pcase-exhaustive thing
    ((pred leman-event-p)
     (let ((beg (point)))
       (insert "" (leman-room--format-event thing leman-room leman-session))
       ;; Animations can only be started once the images are in this
       ;; buffer (see `leman-room--animate-images').
       (leman-room--animate-images beg (point))))
    ((pred leman-room-sender-header-p)
     (insert (leman-room--format-sender-header
              (leman-room-sender-header-event thing) leman-session)))
    ((pred leman-user-p)
     (insert (leman-room--user-avatar thing leman-session)
             (propertize (leman--format-user thing)
                         'display leman-room-username-display-property)))
    ((or 'leman-room-read-receipt-marker 'leman-room-fully-read-marker)
     (insert (propertize " "
                         'display '(space :width text :height (1))
                         'face thing)))
    ((pred leman-room-day-separator-p)
     (insert (propertize
              ;; The trailing dashes stretch to the right edge of the
              ;; window, so the divider spans it like in other chat
              ;; clients.
              (concat "  ────  "
                      (leman-room--day-separator-label
                       (leman-room-day-separator-ts thing))
                      (propertize " " 'display '(space :align-to (- right 8)))
                      "  ────  ")
              'face 'leman-room-day-separator)))
    ((pred leman-room-membership-events-p)
     (let ((formatted-events (leman-room--format-membership-events thing leman-room)))
       (add-face-text-property 0 (length formatted-events)
                               'leman-room-membership 'append formatted-events)
       (insert (leman-room--indent (leman-room-wrap-prefix formatted-events)))))))

;; (defun leman-room--format-event (event)
;;   "Format `leman-event' EVENT."
;;   (pcase-let* (((cl-struct leman-event sender type content origin-server-ts) event)
;;                ((map body format ('formatted_body formatted-body)) content)
;;                (ts (/ origin-server-ts 1000)) ; Matrix timestamps are in milliseconds.
;;                (body (if (not formatted-body)
;;                          body
;;                        (pcase format
;;                          ("org.matrix.custom.html"
;;                           (leman-room--render-html formatted-body))
;;                          (_ (format "[unknown formatted-body format: %s] %s" format body)))))
;;                (timestamp (propertize
;;                            " " 'display `((margin left-margin)
;;                                           ,(propertize (format-time-string leman-room-timestamp-format ts)
;;                                                        'face 'leman-room-timestamp))))
;;                (body-face (pcase type
;;                             ("m.room.member" 'leman-room-membership)
;;                             (_ (if (equal (leman-user-id sender)
;;                                           (leman-user-id (leman-session-user leman-session)))
;;                                 'leman-room-self-message 'default))))
;;                (string (pcase type
;;                          ("m.room.message" body)
;;                          ("m.room.member" "")
;;                          (_ (format "[unknown event-type: %s] %s" type body)))))
;;     (add-face-text-property 0 (length body) body-face 'append body)
;;     (prog1 (concat timestamp string)
;;       ;; Hacky or elegant?  We return the string, but for certain event
;;       ;; types, we also insert a widget (this function is called by
;;       ;; EWOC with point at the insertion position).  Seems to work...
;;       (pcase type
;;         ("m.room.member"
;;          (widget-create 'leman-room-membership
;;                      :button-face 'leman-room-membership
;;                         :value (list (alist-get 'membership content))))))))

(defconst leman-room--shield-points
  '((12 . 1) (3 . 5) (3 . 11) (5.5 . 15.5) (12 . 23) (18.5 . 15.5) (21 . 11) (21 . 5))
  "Shield outline points (24x24 units).")

(defvar leman-room--shield-images (make-hash-table :test #'equal)
  "Cache of shield images, keyed by their visual parameters.")

(defun leman-room--shield-color (face fallback)
  "Return FACE's foreground color, or FALLBACK if unspecified.
The color is normalized to `#rrggbb': librsvg (used to render the
SVG shields) does not know X11 color names like \"Green1\" or
\"grey70\" from theme faces; with such a name the outlined shield
silently renders without a stroke, and solid ones may render with
the wrong color."
  (let ((color (face-foreground face nil 'default)))
    (when (and (stringp color) (string-match-p "unspecified" color))
      (setq color fallback))
    (if-let* ((rgb (and (stringp color) (color-name-to-rgb color))))
        (apply #'color-rgb-to-hex (append rgb '(2)))
      color)))

(defun leman-room--shield-image (kind)
  "Return the shield image for KIND, cached in `leman-room--shield-images'.
Solid \"verified\", \"red\", and \"grey\" shields, and an outlined
\"open\" shield."
  (let* ((color (pcase kind
                  ("open" (leman-room--shield-color 'shadow "gray"))
                  ("verified" (leman-room--shield-color 'success "green"))
                  ("red" (leman-room--shield-color 'error "red"))
                  (_ (leman-room--shield-color 'shadow "gray"))))
         (max-height (round (* 0.9 (window-font-height))))
         ;; A room is initially formatted before it has a window.  Do
         ;; not reuse the image built with that window's font height
         ;; (or the old theme's color) after it is displayed.
         (key (list kind color max-height)))
    (or (gethash key leman-room--shield-images)
        (let ((svg (svg-create 24 24)))
          (if (equal kind "open")
              (svg-polygon svg leman-room--shield-points
                           :fill "none" :stroke color :stroke-width 2)
            (svg-polygon svg leman-room--shield-points :fill color))
          ;; 83% ascent centers the ~0.9-line shield on the text
          ;; (0.3 + 0.45 = 0.75 of the 0.9-line image = 83%).
          (puthash key (svg-image svg :ascent 83 :max-height max-height)
                   leman-room--shield-images)))))

(defun leman-room--shield (kind help)
  "Return the shield marker string of KIND, with HELP in tooltip."
  (propertize " " 'display (leman-room--shield-image kind) 'help-echo help))

(defun leman-room--shield-p (event)
  "Return non-nil when EVENT gets an authenticity marker."
  (or (alist-get 'shield (leman-event-local event))
      (equal (leman-event-type event) "m.room.message")))

(defun leman-room--shield-in-headers-p ()
  "Return non-nil when shields are shown in sender headers."
  (and leman-room-shield-in-headers leman-room-sender-headers))

(defun leman-room--line-shield-p (event)
  "Return non-nil when EVENT's line leads with a shield marker.
With `leman-room-shield-in-headers', only warning shields (red and
grey) lead the line; the other states are shown in the sender
header instead."
  (or (not (leman-room--shield-in-headers-p))
      (when-let ((shield (alist-get 'shield (leman-event-local event))))
        (memq (car shield) '(red grey)))))

(defun leman-room--format-shield (event room)
  "Return the authenticity marker for EVENT in ROOM.
Encrypted messages get a solid shield when the sending device is
verified, a red or grey shield otherwise, with the reason in the
tooltip (the sdk's shield state, stashed by the decrypt path).
Plaintext messages get an outlined shield.  On non-graphical
displays, emojis are used instead, and plaintext gets no marker."
  (if (leman-room--svg-rendering-p room)
      (pcase (alist-get 'shield (leman-event-local event))
        (`(none) (leman-room--shield "verified"
                                     "Encrypted message (the sending device is verified)"))
        (`(red ,_code ,message)
         (leman-room--shield "red" (format "Encrypted message: %s" message)))
        (`(grey ,_code ,message)
         (leman-room--shield "grey" (format "Encrypted message: %s" message)))
        (_ (when (equal (leman-event-type event) "m.room.message")
             (leman-room--shield "open" "Not encrypted"))))
    (pcase (alist-get 'shield (leman-event-local event))
      (`(none) (propertize "🛡" 'help-echo
                           "Encrypted message (the sending device is verified)"))
      (`(red ,_code ,message)
       (propertize "⚠️" 'face 'error
                   'help-echo (format "Encrypted message: %s" message)))
      (`(grey ,_code ,message)
       (propertize "⚠️" 'face 'shadow
                   'help-echo (format "Encrypted message: %s" message)))
      (_ ""))))

(defun leman-room--format-event (event room session)
  "Return EVENT in ROOM on SESSION formatted.
Formats according to `leman-room-message-format-spec', which see."
  (concat
   ;; The shield leads the line, before the sender.  With
   ;; `leman-room-shield-in-headers', only warning shields (red and
   ;; grey) lead the line; the rest appear in the sender header.
   (if (leman-room--line-shield-p event)
       (leman-room--format-shield event room)
     "")
   (pcase (leman-event-type event)
     ;; TODO: Define these with a macro, like the defevent and format-spec ones.
     ("m.room.message" (leman-room--format-message event room session))
     ("m.room.member"
      (widget-create 'leman-room-membership
                     :button-face 'leman-room-membership
                     :value event)
      "")
     ("m.reaction"
      ;; Handled by defevent-based handler.
      "")
     ("m.room.avatar"
      (leman-room--indent
       (leman-room-wrap-prefix
         (format "%s changed the room's avatar."
                 (propertize (leman--user-displayname-in room (leman-event-sender event))
                             'help-echo (leman-user-id (leman-event-sender event))))
         'face 'leman-room-membership)))
     ("m.room.power_levels"
      (leman-room--format-power-levels-event event room session))
     ("m.room.canonical_alias"
      (leman-room--format-canonical-alias-event event room session))
     ;; NOTE: Only undecryptable events have this type in the
     ;; buffer: successfully decrypted ones are made into
     ;; events of their decrypted type before rendering.
     ("m.room.encrypted"
      (leman-room--indent
       (leman-room-wrap-prefix
        (format "%s sent an encrypted message (unable to decrypt)."
                (propertize (leman--user-displayname-in room (leman-event-sender event))
                            'help-echo (leman-user-id (leman-event-sender event))))
        'face 'leman-room-membership)))
     (_ (leman-room--indent
         (leman-room-wrap-prefix
          (format "[sender:%s type:%s]"
                  (leman-user-id (leman-event-sender event))
                  (leman-event-type event))
          'help-echo (format "%S" (leman-event-content event))))))
   (propertize " "
               'display leman-room-event-separator-display-property
               'leman-room-event-separator t)))

(defun leman-room--emoji-image (data)
  "Return an image of custom emoji DATA, sized like reaction keys.
DATA is as returned by `leman-room--shr-image-data'.  Return nil
if it can't be made into an image."
  ;; NOTE: `shr-get-image-data' returns (DATA CONTENT-TYPE) in Emacs
  ;; 30+, and just DATA (a string) in older versions; normalize to
  ;; the data string.
  (condition-case err
      (create-image (if (consp data) (car data) data)
                    nil 'data-p :ascent 'center
                    :max-width leman-room-reaction-emoji-max-size
                    :max-height leman-room-reaction-emoji-max-size)
    ;; Don't let an unreadable image break message rendering.
    (error (leman-debug "Reaction emoji image error:" err) nil)))

(defun leman-room--reaction-shortcode (key room)
  "Return the shortcode for reaction KEY in ROOM.
For custom emoji, look up KEY's mxc URI in the room's emoji pack
\(in its state or, when changed since the initial sync, its
timeline).  For Unicode emoji, derive a readable shortcode from its
Unicode name."
  (or (when (string-prefix-p "mxc://" key)
        (cl-loop for events in (list (leman-room-timeline room) (leman-room-state room))
                 thereis (cl-loop for event in events
                                  when (and (leman-event-p event)
                                            (equal (leman-event-type event) "im.ponies.room_emotes"))
                                  thereis (cl-loop for (name . image) in
                                                   (alist-get 'images (leman-event-content event))
                                                   when (equal key (alist-get 'url image))
                                                   return (format ":%s:" name)))))
      (when-let ((name (and (not (string-prefix-p "mxc://" key))
                            (get-char-code-property (string-to-char key) 'name))))
        (format ":%s:" (replace-regexp-in-string " " "_" (downcase name))))
      key))

(defun leman-room--reaction-key-fallback (key room)
  "Return a textual fallback for custom-emoji reaction KEY in ROOM.
Used when KEY's image cannot be rendered (not yet fetched, or
image display unavailable): show the emoji's shortcode, or a
shortened media ID when KEY is not in the room's emoji pack."
  (let ((short (leman-room--reaction-shortcode key room)))
    (if (equal short key)
        (format ":%s:" (if (string-match "\\`mxc://[^/]+/\\(.\\{1,8\\}\\)" key)
                           (match-string 1 key)
                         "emoji"))
      short)))

(defun leman-room--format-reactions (event room)
  "Return formatted reactions to EVENT in ROOM."
  ;; TODO: Like other events, pop to a buffer showing the raw reaction events when a key is pressed.
  (cl-labels
       ((reaction-image (key)
          (when-let* ((leman-room-images)
                      ((string-prefix-p "mxc://" key))
                      (session leman-session)
                      (url (leman--mxc-to-authenticated-url key session))
                      (data (or (leman-room--shr-image-data url)
                                ;; Not in the URL cache: fetch it in the
                                ;; background; the event will be re-rendered
                                ;; (showing the image) when it arrives.
                                (progn
                                  (leman-room--fetch-html-image
                                   url event room (leman-session-token session))
                                  nil))))
            (leman-room--emoji-image data)))
       (format-reaction (ks)
          (pcase-let* ((`(,raw-key . ,senders) ks)
                       (key-image (reaction-image raw-key))
                       (key (cond (key-image
                                   (propertize " " 'display key-image))
                                  ((string-prefix-p "mxc://" raw-key)
                                   ;; Custom emoji whose image is
                                   ;; unavailable: show its shortcode
                                   ;; instead of the raw mxc URI.
                                   (propertize
                                    (leman-room--reaction-key-fallback raw-key room)
                                    'face 'leman-room-reactions-key))
                                  (t (propertize raw-key
                                                 'face 'leman-room-reactions-key))))
                       (count (propertize (format " %s" (length senders))
                                          'face 'leman-room-reactions))
                       (string
                        (propertize (concat key count)
                                    ;; NOTE: The raw key is stored in a text property so it can be
                                    ;; toggled when the displayed key is, e.g., an image for a
                                    ;; custom-emoji reaction (in which case the raw key does not
                                    ;; appear in the buffer text).
                                    'leman-reaction-key raw-key
                                    'button '(t)
                                    'category 'default-button
                                    'action #'leman-room-reaction-button-action
                                    'follow-link t
                                    'help-echo (lambda (_window buffer _pos)
                                                 (concat (leman-room--reaction-shortcode
                                                          raw-key (buffer-local-value 'leman-room buffer))
                                                         ": "
                                                         (senders-names
                                                          senders
                                                          (buffer-local-value 'leman-room buffer))))))
                      (local-user-p (cl-member (leman-user-id (leman-session-user leman-session)) senders
                                               :key #'leman-user-id :test #'equal)))
           (when local-user-p
             (add-face-text-property 0 (length string) '(:box (:style pressed-button) :inverse-video t)
                                     nil string))
           (leman--remove-face-property string 'button)
           string))
       (senders-names (senders room)
         (cl-loop for sender in senders
                  collect (leman--user-displayname-in room sender)
                  into names
                  finally return (string-join names ", "))))
     (if-let ((reactions (map-elt (leman-event-local event) 'reactions)))
         (cl-loop with keys-senders
                  for reaction in reactions
                  for key = (map-nested-elt (leman-event-content reaction) '(m.relates_to key))
                  for sender = (leman-event-sender reaction)
                  do (push sender (alist-get key keys-senders nil nil #'string=))
                  finally do (setf keys-senders (cl-sort keys-senders #'> :key (lambda (pair) (length (cdr pair)))))
                  finally return (concat "\n"
                                         (or (leman-room--avatar-gutter-indent) "  ")
                                         (mapconcat #'format-reaction keys-senders "  ")))
        "")))

;;;;; User avatars

(defcustom leman-room-user-avatars (and (display-images-p)
                                        (image-type-available-p 'svg))
  "Show speakers' avatars next to their names in room buffers.
Avatars are downloaded from the homeserver in the background the
first time a speaker is displayed, and shown once they arrive."
  :type 'boolean)

(defvar leman-room--user-avatar-images (make-hash-table :test #'equal)
  "Cache of user avatar images, keyed by their visual parameters.")

(defvar leman-room--fetching-user-avatars (make-hash-table :test #'equal)
  "Hash table of user IDs whose avatar is being fetched.")

(defun leman-room--user-avatar-ems ()
  "Return the side of user avatars in room buffers, in ems.
Avatars are two lines high.  They are sized in ems, i.e. in
multiples of the font size where they are displayed, so that they
scale with the text, e.g. with `text-scale-adjust'."
  (let ((info (and (display-graphic-p)
                   (font-info (face-font 'default)))))
    (if info
        ;; Two font heights, in multiples of the font's size.
        (/ (* 2.0 (aref info 3)) (aref info 2))
      2.5)))

(defvar-keymap leman-room-user-avatar-map
  :doc "Keymap for user avatars in room buffers."
  "<mouse-1>" #'leman-room-user-avatar-show
  "RET" #'leman-room-user-avatar-show)

(defun leman-room--avatar-content-type (data)
  "Return the media type of avatar image DATA, or nil if unknown."
  (cond ((string-prefix-p "\x89PNG" data) "image/png")
        ((string-prefix-p "\xFF\xD8\xFF" data) "image/jpeg")
        ((string-prefix-p "GIF8" data) "image/gif")
        ((and (> (length data) 12)
              (string-prefix-p "RIFF" data)
              (equal (substring data 8 12) "WEBP"))
         "image/webp")))

(defun leman-room--crop-avatar (data content-type size &optional ems)
  "Return a circular image spec of avatar image DATA.
CONTENT-TYPE is the image's media type, and SIZE the side, in
pixels, of the resulting image (larger avatars are center-cropped
to fit).  If EMS, the image is displayed EMS ems high instead (see
`leman-room--user-avatar-ems')."
  (apply
   #'svg-image
   (concat
    (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\" viewBox=\"0 0 %d %d\">"
            size size size size)
    (format "<clipPath id=\"c\"><circle cx=\"%d\" cy=\"%d\" r=\"%d\"/></clipPath>"
            (/ size 2) (/ size 2) (/ size 2))
    (format "<image clip-path=\"url(#c)\" x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"xMidYMid slice\" xlink:href=\"data:%s;base64,%s\"/>"
            size size content-type
            (base64-encode-string data :nolinebreak))
    "</svg>")
   ;; 65% ascent centers a one-line text against the two-line
   ;; avatar: the text's optical center sits ~0.3 lines above the
   ;; baseline, so the image's ascent must be 0.3 + half its height
   ;; (0.3 + 1.0 of a 2-line image = 65%).  With `center' the
   ;; baseline lands at (font + image) / 2 and the text sags low.
   :ascent 65
   (when ems
     (list :height (cons ems 'em)))))

(defun leman-room--user-avatar-image (user)
  "Return the circular avatar image of USER, if available.
The image is cached in `leman-room--user-avatar-images', keyed by
its visual parameters.  Clicking it shows the avatar at full size
\(see `leman-room-user-avatar-show')."
  (when-let* ((data (leman-user-avatar user))
              ((not (equal data "")))
              (content-type (leman-room--avatar-content-type data))
              (ems (leman-room--user-avatar-ems))
              (key (list (leman-user-id user) (leman-user-avatar-url user) ems)))
    (or (gethash key leman-room--user-avatar-images)
        (puthash key (concat (propertize " "
                                         ;; Drawn at the thumbnail's size
                                         ;; (see `leman--avatar-thumbnail'),
                                         ;; so that it stays sharp when
                                         ;; scaled up.
                                         'display (leman-room--crop-avatar
                                                   data content-type
                                                   (car leman--avatar-thumbnail) ems)
                                         'leman-user user
                                         'keymap leman-room-user-avatar-map
                                         'mouse-face 'highlight
                                         'help-echo "mouse-1: show avatar at full size")
                             " ")
                 leman-room--user-avatar-images))))

(defun leman-room-user-avatar-show (&optional event)
  "Show the full-size avatar of the user at point, or at mouse EVENT."
  (interactive (list (and (mouse-event-p last-command-event) last-command-event)))
  (let* ((start (and event (event-start event)))
         (pos (if start (posn-point start) (point)))
         (buffer (if start (window-buffer (posn-window start)) (current-buffer)))
         (user (or (get-text-property pos 'leman-user buffer)
                   (user-error "No avatar at point")))
         (session (buffer-local-value 'leman-session buffer))
         (buffer-name (format "*Leman avatar: %s*" (leman-user-id user))))
    (message "Leman: Downloading avatar...")
    (leman--media-request (leman-user-avatar-url user) session
      :queue leman-images-queue
      :then (lambda (data)
              (message nil)
              (leman-room--pop-to-image-buffer
               buffer-name (create-image data nil 'data-p)))
      :else (lambda (_plz-error)
              (message "Leman: Failed to download the avatar")))))

(defun leman-room--fetch-user-avatar (user session)
  "Fetch USER's avatar from its mxc URI on SESSION in the background.
When the data arrives, it is stored on USER and the nodes showing
USER are re-rendered (see `leman-room--avatar-arrived'); on
failure, no avatar is shown (and none fetched again for USER
during this session)."
  (let ((id (leman-user-id user)))
    (puthash id t leman-room--fetching-user-avatars)
    (leman--fetch-avatar
     (leman-user-avatar-url user) session
     (lambda (data)
       (remhash id leman-room--fetching-user-avatars)
       ;; NOTE: `leman-room--user-avatar-images' needs no flushing:
       ;; it is keyed by avatar URL, and nothing was cached for this
       ;; URL before its data arrived.
       (setf (leman-user-avatar user) data)
       (leman-room--avatar-arrived id))
     (lambda (plz-error)
       (remhash id leman-room--fetching-user-avatars)
       ;; Mark as unavailable to avoid re-fetching on every
       ;; redisplay.
       (setf (leman-user-avatar user) "")
       (leman-debug "User avatar fetch failed:" plz-error)))))

(defvar leman-room--arrived-avatar-user-ids nil
  "IDs of users whose avatar arrived since room buffers were updated.
See `leman-room--avatar-arrived'.")

(defvar leman-room--arrived-avatars-timer nil
  "Timer updating room buffers for arrived avatars, if pending.")

(defun leman-room--avatar-arrived (user-id)
  "Show USER-ID's newly arrived avatar in room buffers, shortly.
Opening a room can fetch dozens of avatars, so arrivals are
coalesced, and only the nodes showing these users are re-rendered
(see `leman-room--update-arrived-avatars'), rather than whole
buffers."
  (cl-pushnew user-id leman-room--arrived-avatar-user-ids :test #'equal)
  (unless (timerp leman-room--arrived-avatars-timer)
    (setf leman-room--arrived-avatars-timer
          (run-with-timer 0.5 nil #'leman-room--update-arrived-avatars))))

(defun leman-room--update-arrived-avatars ()
  "Re-render the room nodes showing users whose avatar arrived.
That is, their sender headers, and user nodes (when
`leman-room-sender-in-headers' is nil)."
  (let ((user-ids leman-room--arrived-avatar-user-ids))
    (setf leman-room--arrived-avatar-user-ids nil
          leman-room--arrived-avatars-timer nil)
    (dolist (buffer (buffer-list))
      (when (eq 'leman-room-mode (buffer-local-value 'major-mode buffer))
        (with-current-buffer buffer
          (let ((node (ewoc-nth leman-ewoc 0))
                (nodes nil))
            (while node
              (let* ((data (ewoc-data node))
                     (user (cond ((leman-room-sender-header-p data)
                                  (leman-event-sender
                                   (leman-room-sender-header-event data)))
                                 ((leman-user-p data) data))))
                (when (and user (member (leman-user-id user) user-ids))
                  (push node nodes)))
              (setf node (ewoc-next leman-ewoc node)))
            (when nodes
              (apply #'ewoc-invalidate leman-ewoc nodes))))))))

(defun leman-room--user-avatar (user session)
  "Return USER's avatar string, or a blank placeholder if there is none (yet).
The avatar is fetched in the background the first time it is
needed; it is displayed once the download completes.  When
avatars are enabled but no image is available, a blank space of
the same size is returned, so headers do not shift when the
avatar arrives and senders' names stay aligned."
  (when leman-room-user-avatars
    ;; Fetch in the background the first time it is needed; a failed
    ;; fetch marks the avatar as unavailable, ending further fetches.
    (when (and (leman-user-avatar-url user)
               (null (leman-user-avatar user))
               (not (gethash (leman-user-id user)
                             leman-room--fetching-user-avatars)))
      (leman-room--fetch-user-avatar user session)))
  (or (when leman-room-user-avatars
        (or (leman-room--user-avatar-image user)
            (leman-room--user-avatar-placeholder)))
      ""))

(defun leman-room--user-avatar-placeholder ()
  "Return a blank string occupying an avatar's width in the header."
  ;; Two font heights, as the avatar (see `leman-room--user-avatar-ems').
  (concat (propertize " " 'display '(space :width (2.0 . height)))
          " "))

(defun leman-room--avatar-gutter-indent ()
  "Return a display space indenting past the sender avatar, or nil.
Non-nil when messages are displayed beneath sender headers with
avatar images and their bodies begin at column 0 (i.e. the format
spec shows neither an inline sender nor margins).  The space's
width matches the avatar plus the space following it, so the
message body aligns with the sender's name in the header above."
  (when (and leman-room-sender-in-headers
             leman-room-user-avatars
             (display-images-p)
             (or (null leman-room--format-spec-active)
                 (not (string-match-p (rx (or "%S" "%s" "%L" "%W"))
                                      leman-room--format-spec-active))))
    ;; In font units, so that it scales with the text, as the avatar
    ;; (see `leman-room--user-avatar-ems').
    (propertize " " 'display '(space :width (+ (2.0 . height) width)))))

(defun leman-room--indent (string)
  "Return STRING indented past the sender avatar, when applicable.
Otherwise return STRING unchanged."
  (if-let ((indent (leman-room--avatar-gutter-indent)))
      (concat indent string)
    string))

;;;; Threads

;; Threads (MSC3440): replies relating to a thread root with a
;; "m.thread" relationship.  Thread replies are not shown in the main
;; timeline; the root shows a summary chip which opens a thread view
;; buffer (see `leman-room-view-thread').

(defun leman-room--threads-table (room)
  "Return ROOM's table of thread events, keyed by root event ID.
The table is created if necessary."
  (or (map-elt (leman-room-local room) 'threads)
      (let ((table (make-hash-table :test #'equal)))
        (setf (map-elt (leman-room-local room) 'threads) table)
        table)))

(defun leman-room--thread-events (room root-id)
  "Return known thread events for root ROOT-ID in ROOM."
  (gethash root-id (leman-room--threads-table room)))

(defun leman-room--add-thread-event (event room)
  "Store thread-reply EVENT in ROOM's thread data.
EVENT is a reply relating to a thread root with an \"m.thread\"
relationship.  Returns the root's event ID."
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('m.relates_to (map ('event_id root-id)))) content))
    (cl-pushnew event (gethash root-id (leman-room--threads-table room))
                :key #'leman-event-id :test #'equal)
    root-id))

(defun leman-room--thread-event-for-id (event-id room)
  "Return the thread event with ID in ROOM, if known."
  (cl-loop for events being the hash-values of (leman-room--threads-table room)
           thereis (cl-find event-id events :key #'leman-event-id :test #'equal)))

(defun leman-room--replace-thread-event (event room)
  "Replace the thread event in ROOM that EVENT edits.
Returns non-nil if the replaced event was found in a thread.
NOTE: The original event is replaced by a copy whose content is
merged with the edit's \"m.new_content\", so the event keeps its
original ID and relationships.  An edit already applied (e.g. by
both `leman-room--thread-event' and the room's buffer) is not
applied again."
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('m.relates_to (map ('event_id replaced-id)))) content)
               (table (leman-room--threads-table room))
               (new-content (map-elt content 'm.new_content)))
    (cl-loop for events being the hash-values of table
             for pos = (cl-position replaced-id events :key #'leman-event-id :test #'equal)
             when (and pos new-content)
             do (let ((replaced (nth pos events)))
                  (unless (and (leman-event-id event)
                               (equal (leman-event-id event)
                                      (map-elt (leman-event-local replaced) 'edit-id)))
                    (let ((copy (copy-leman-event replaced)))
                      ;; NOTE: New keys are prepended so they take
                      ;; precedence in `alist-get' lookups.
                      (setf (leman-event-content copy)
                            (append new-content (leman-event-content copy))
                            (leman-event-local copy)
                            (cons (cons 'edit-id (leman-event-id event))
                                  (leman-event-local copy))
                            (nth pos events) copy))))
             and return t)))

(defun leman-room--edit-thread-event (event room)
  "Apply edit EVENT to the thread reply it edits in ROOM, if any.
Return (ROOT-ID . REPLY-ID), the IDs of the thread's root and of
the edited reply, or nil if EVENT isn't an edit of a known thread
reply."
  (pcase-let (((map ('rel_type rel-type) ('event_id reply-id))
               (map-elt (leman-event-content event) 'm.relates_to)))
    (when-let (((equal "m.replace" rel-type))
               ((leman-room--replace-thread-event event room))
               (reply (leman-room--thread-event-for-id reply-id room)))
      (cons (leman-room--thread-root-id reply) reply-id))))

(defun leman-room--redact-thread-event (event room)
  "Mark the thread reply that redaction EVENT redacts in ROOM, if any.
Return (ROOT-ID . REPLY-ID), the IDs of the thread's root and of
the redacted reply, or nil if EVENT doesn't redact a known thread
reply."
  (when-let* ((redacted-id (or (map-elt (leman-event-local event) 'redacts)
                               ;; Room version 11 moved the key into
                               ;; the content.
                               (map-elt (leman-event-content event) 'redacts)))
              (reply (leman-room--thread-event-for-id redacted-id room)))
    (cl-pushnew event (alist-get 'redacted-by (leman-event-local reply))
                :key #'leman-event-id :test #'equal)
    (cons (leman-room--thread-root-id reply) redacted-id)))

(defun leman-room--thread-buffer (root-id room)
  "Return the open thread buffer for thread rooted at ROOT-ID in ROOM, if any."
  (cl-find-if (lambda (buffer)
                (with-current-buffer buffer
                  (and (derived-mode-p 'leman-thread-mode)
                       (equal leman-thread-root-id root-id)
                       (equal leman-room room))))
              (buffer-list)))

(defun leman-room--thread-root-id (event)
  "Return the thread root ID for thread-reply EVENT, if any."
  (when (equal (map-nested-elt (leman-event-content event) '(m.relates_to rel_type))
               "m.thread")
    (map-nested-elt (leman-event-content event) '(m.relates_to event_id))))

(defun leman-room--original-event-id (event)
  "Return the ID of the message EVENT shows in a room buffer.
That is, for an edit (which replaces the edited event in the
buffer), the edited event's ID; otherwise, EVENT's.  Threads and
replies relate to that ID."
  (pcase-let (((map ('m.relates_to (map ('rel_type rel-type) ('event_id related-id))))
               (leman-event-content event)))
    (if (and (equal "m.replace" rel-type) related-id)
        related-id
      (leman-event-id event))))

(defun leman-room--invalidate-thread-root (root-id)
  "Redisplay the thread root ROOT-ID in the current room buffer.
This updates its thread chip."
  (when-let ((node (leman-room--ewoc-last-matching leman-ewoc
                     (lambda (data)
                       (and (leman-event-p data)
                            (equal root-id (leman-room--original-event-id data)))))))
    (ewoc-invalidate leman-ewoc node)))

(defun leman-room--thread-event (event room session)
  "Record thread-reply EVENT in ROOM on SESSION.
Also record reactions to thread events, edits and redactions of
thread replies, and redactions of reactions.  Update the open
thread view showing it, if any, and when it is
displayed, mark the thread read.  To be called in
`leman-event-hook', so that thread data is kept for every room,
not only for ones with buffers."
  (if-let ((root-id (leman-room--thread-root-id event)))
      (progn
        (leman-room--add-thread-event event room)
        (cl-incf leman-threads--tick)
        (leman-room--refresh-thread-buffer root-id room session))
    (pcase-let ((`(,root-id . ,target-id)
                 (pcase (leman-event-type event)
                   ("m.reaction"
                    (leman-room--add-thread-reaction event room session))
                   ("m.room.redaction"
                    (or (leman-room--remove-thread-reaction event room session)
                        (leman-room--redact-thread-event event room)))
                   ("m.room.message"
                    (leman-room--edit-thread-event event room)))))
      (when root-id
        (leman-room--refresh-thread-buffer root-id room session (list target-id))))))

(defun leman-room--refresh-thread-buffer (root-id room session &optional changed-ids)
  "Update the open view of thread ROOT-ID in ROOM on SESSION, if any.
CHANGED-IDS are as in `leman-room--render-thread'.  When it is
displayed, mark the thread read."
  (when-let ((buffer (leman-room--thread-buffer root-id room)))
    (leman-room--render-thread
     buffer (or (gethash root-id (leman-session-events session))
                (make-leman-event :id root-id))
     changed-ids)
    (when (get-buffer-window buffer 'visible)
      (leman-threads-mark-read room session root-id))))

(defun leman-room--thread-reaction-target (event-id room session)
  "Return (TARGET . ROOT-ID) for thread event EVENT-ID in ROOM, or nil.
TARGET is the thread reply or root with EVENT-ID, on SESSION, and
ROOT-ID its thread's root.  Any known event other than a thread
reply is a root, as it may become one."
  (if-let ((reply (leman-room--thread-event-for-id event-id room)))
      (cons reply (leman-room--thread-root-id reply))
    (when-let ((root (gethash event-id (leman-session-events session))))
      (cons root event-id))))

(defun leman-room--add-thread-reaction (event room session)
  "Attach reaction EVENT to the thread event it annotates in ROOM.
On SESSION.  Return (ROOT-ID . TARGET-ID), the IDs of the thread's
root and of the annotated event, or nil if EVENT isn't a reaction
to a thread's event.  (Room buffers attach reactions to
their events, but thread replies are not in them, and they may
not be open.)"
  (pcase-let (((map ('rel_type rel-type) ('event_id related-id))
               (map-elt (leman-event-content event) 'm.relates_to)))
    (when-let (((equal "m.annotation" rel-type))
               (target (leman-room--thread-reaction-target related-id room session)))
      (cl-pushnew event (map-elt (leman-event-local (car target)) 'reactions)
                  :key #'leman-event-id :test #'equal)
      (cons (cdr target) related-id))))

(defun leman-room--remove-thread-reaction (event room session)
  "Detach the reaction that redaction EVENT redacts from its thread event.
In ROOM on SESSION.  Return (ROOT-ID . TARGET-ID), the IDs of the
thread's root and of the event the reaction annotated, or nil if
the redacted event isn't a known reaction to a thread's event."
  (pcase-let* ((redacted-id (or (map-elt (leman-event-local event) 'redacts)
                                ;; Room version 11 moved the key into the
                                ;; content.
                                (map-elt (leman-event-content event) 'redacts)))
               (reaction (and redacted-id
                              (gethash redacted-id (leman-session-events session))))
               ((map ('rel_type rel-type) ('event_id related-id))
                (and reaction (map-elt (leman-event-content reaction) 'm.relates_to))))
    (when-let (((equal "m.annotation" rel-type))
               (target (leman-room--thread-reaction-target related-id room session))
               (reactions (map-elt (leman-event-local (car target)) 'reactions))
               ((cl-find redacted-id reactions :key #'leman-event-id :test #'equal)))
      (setf (map-elt (leman-event-local (car target)) 'reactions)
            (cl-remove redacted-id reactions :key #'leman-event-id :test #'equal))
      (cons (cdr target) related-id))))

(defun leman-room--thread-read (room _session root-id)
  "Update the chip of thread ROOT-ID in ROOM's buffer, after it was read.
To be called in `leman-threads-read-functions'."
  (when-let ((buffer (alist-get 'buffer (leman-room-local room)))
             ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (leman-room--invalidate-thread-root root-id))))

(add-hook 'leman-threads-read-functions #'leman-room--thread-read)

(defun leman-room--rerender-thread-for-event (event room)
  "Redisplay EVENT in any open thread buffer for ROOM that shows it.
EVENT may be the thread's root or a reply in it.  This is
necessary for events that are not in the room buffer's main
timeline (i.e. thread replies), whose fetched images or late
decryption could otherwise never be shown."
  (let ((root-id (or (leman-room--thread-root-id event)
                     (leman-event-id event))))
    (when-let ((thread-buffer (leman-room--thread-buffer root-id room)))
      (with-current-buffer thread-buffer
        (leman-room--render-thread
         thread-buffer
         (or (gethash root-id (leman-session-events leman-session))
             (make-leman-event :id root-id))
         (list (leman-event-id event)))))))

(defun leman-room--thread-summary (event)
  "Return EVENT's server-side thread summary, if any.
This is the \"m.thread\" aggregation in EVENT's unsigned data."
  (map-nested-elt (leman-event-unsigned event) '(m.relations m.thread)))

(defun leman-room--format-thread-chip (event room)
  "Return a summary chip for the thread rooted at EVENT in ROOM.
If EVENT is not a thread root with known replies, return an empty
string.  EVENT may be an edit of the root, which replaces it in
the room buffer."
  (let* ((root-id (leman-room--original-event-id event))
         (root (if (equal root-id (leman-event-id event))
                   event
                 (or (gethash root-id (leman-session-events leman-session))
                     event)))
         (local-events (leman-room--thread-events room root-id))
         ;; NOTE: The server-side summary may know about replies we
         ;; haven't seen; the local events may include ones the
         ;; summary doesn't (e.g. while the server aggregates).
         (summary (leman-room--thread-summary root))
         (count (max (length local-events)
                     (or (alist-get 'count summary) 0))))
    (if (and (> count 0)
             ;; Not in the thread's own buffer.
             (not (equal root-id leman-thread-root-id)))
        (let* ((latest-event (or (car (cl-sort (copy-sequence local-events) #'> :key #'leman-event-origin-server-ts))
                                 ;; NOTE: The summary's "latest_event" is
                                 ;; a raw event alist; make it into an
                                 ;; event struct for uniform access.
                                 (when-let ((raw (alist-get 'latest_event summary)))
                                   (leman--make-event raw))))
               (snippet (when latest-event
                          (truncate-string-to-width
                           ;; On one line, without a reply's quote.
                           (string-trim
                            (replace-regexp-in-string
                             "[ \t\n]+" " "
                             (leman-room--strip-reply-fallback
                              (or (map-elt (leman-event-content latest-event) 'body) ""))))
                           40 nil nil "…")))
               (unread (leman-threads-unread-thread room leman-session root-id))
               (label (concat (if (= count 1) "1 reply" (format "%d replies" count))
                              (when unread
                                (format " · %d new" (leman-thread-count unread)))))
               (chip (if (leman-room--svg-rendering-p room)
                         (propertize " " 'display
                                     (svg-lib-tag label (svg-lib-style-compute-default
                                                         'leman-room-reactions)))
                       (propertize label 'face 'leman-room-reactions))))
          (concat
           ;; On its own line: if the body ends with a tall element
           ;; (like an image rendered as a multi-line display
           ;; specification), an inline chip would be vertically
           ;; centered against it and become hard to notice.
           "\n"
           (or (leman-room--avatar-gutter-indent) "  ")
           (leman--button-buttonize
            chip
            (lambda (_button) (leman-room-view-thread)))
           (when snippet
             (propertize " " 'display (propertize snippet 'face 'leman-room-reactions)))))
      "")))

(defun leman-room-view-thread (&optional position)
  "View the thread at POSITION in the current room buffer.
The thread root is the event at POSITION (the edited one, for an
edit), or the event that a thread reply at POSITION relates to;
or, in rooms bridged to networks whose replies are all in threads,
the root of the thread a reply at POSITION is in (see
`leman-room--reply-thread-root-id').  A message without replies
yet starts a new thread: reply in the thread view to create it."
  (interactive "d")
  (pcase-let* ((event (ewoc-data (ewoc-locate leman-ewoc (or position (point))))))
    (unless (leman-event-p event)
      (user-error "No event at point"))
    (leman-room--view-thread (leman-room--reply-thread-root-id
                              event leman-room leman-session))))

(cl-defun leman-room--view-thread (root-id &key (room leman-room) (session leman-session)
                                            display-action goto-event-id)
  "Open a buffer showing the thread rooted at ROOT-ID in ROOM on SESSION.
The buffer is displayed with `pop-to-buffer' and DISPLAY-ACTION.
The thread's known events are shown, and it is marked read; the
full thread is fetched from the server and the buffer re-rendered
when it arrives.  With GOTO-EVENT-ID, point is moved to that
event of the thread, and kept there until the thread is fetched."
  (let* ((root-event (or (gethash root-id (leman-session-events session))
                         (make-leman-event :id root-id)))
         (buffer (get-buffer-create
                  (format "*Leman Thread: %s*"
                          (or (leman-room-display-name room)
                              (leman-room-id room))))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'leman-thread-mode)
        (leman-thread-mode)
        ;; As in room buffers (see `leman-room--buffer').
        (when leman-room-sender-in-left-margin
          (setq-local leman-room-left-margin-width
                      (leman-room--sender-margin-width room)
                      left-margin-width leman-room-left-margin-width)))
      (unless (equal root-id leman-thread-root-id)
        ;; Another thread: shown anew.
        (let ((inhibit-read-only t))
          (ewoc-filter leman-ewoc #'ignore)))
      (setf leman-thread-root-id root-id
            leman-room room
            leman-session session
            leman-thread--goto-event-id goto-event-id)
      (leman-room--render-thread buffer root-event))
    (pop-to-buffer buffer display-action)
    (leman-threads-mark-read room session root-id)
    (unless (leman-event-type root-event)
      ;; Root not known yet (e.g. a thread opened from the inbox):
      ;; fetch it too.
      (leman-api session (format "rooms/%s/event/%s"
                                 (url-hexify-string (leman-room-id room))
                                 (url-hexify-string root-id))
        :version "v3"
        :then (lambda (data)
                (let ((event (leman--make-event data)))
                  (puthash root-id event (leman-session-events session))
                  (setf root-event event)
                  (leman-room--rerender-thread buffer root-id root-event)))
        :else #'ignore))
    (leman-room--fetch-thread room session root-id
      (lambda ()
        (when (leman-room--rerender-thread buffer root-id root-event)
          ;; The thread is complete: later renders keep point free.
          (setf (buffer-local-value 'leman-thread--goto-event-id buffer) nil)
          (when (get-buffer-window buffer 'visible)
            (leman-threads-mark-read room session root-id)))))))

(defun leman-room--rerender-thread (buffer root-id root-event &optional changed-ids)
  "Render ROOT-EVENT in thread BUFFER if it still shows thread ROOT-ID.
Thread buffers are per room, so another thread of the room may
have been opened since a request was made.  CHANGED-IDS are as in
`leman-room--render-thread'.  Return non-nil if rendered."
  (when (and (buffer-live-p buffer)
             (equal root-id (buffer-local-value 'leman-thread-root-id buffer)))
    (leman-room--render-thread buffer root-event changed-ids)
    t))

(defun leman-room--fetch-thread (room session root-id then &optional from)
  "Fetch the replies of thread ROOT-ID in ROOM on SESSION, then call THEN.
The replies are added to ROOM's thread data.  FROM is a
pagination token, for the following pages."
  (declare (indent defun))
  ;; NOTE: Fetched newest first (the default direction): some servers
  ;; (e.g. Conduit) return no events for "dir=f" without a "from"
  ;; token.  The order doesn't matter, as replies are sorted when
  ;; rendered.
  (leman-api session
      (format "rooms/%s/relations/%s/m.thread"
              (url-hexify-string (leman-room-id room))
              (url-hexify-string root-id))
    :version "v1"
    :params (append '(("limit" "100"))
                    (when from (list (list "from" from))))
    :then (lambda (data)
            (cl-loop for raw-event across (alist-get 'chunk data)
                     for event = (leman--make-event raw-event)
                     do (leman-room--process-fetched-thread-event event room))
            (cl-incf leman-threads--tick)
            (if-let ((next (alist-get 'next_batch data))
                     ((> (length (alist-get 'chunk data)) 0)))
                (leman-room--fetch-thread room session root-id then next)
              (funcall then)))))

(defun leman-room--process-fetched-thread-event (event room)
  "Add fetched thread EVENT to ROOM's thread data."
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('m.relates_to (map ('rel_type rel-type)))) content))
    (pcase rel-type
      ("m.thread" (leman-room--add-thread-event event room))
      ("m.replace" (leman-room--replace-thread-event event room)))))

(defun leman-room--render-thread (buffer root-event &optional changed-ids)
  "Show in BUFFER the thread rooted at ROOT-EVENT.
The root and its replies are shown as in room buffers, updating
what BUFFER shows: events not shown yet are inserted, ones not in
the thread (e.g. of a thread shown before) deleted, and ones
replaced (e.g. by an edit) or whose ID is in CHANGED-IDS (e.g.
changed in place by a reaction) redisplayed; all of them, if
CHANGED-IDS is t.  Point, in each
window showing BUFFER, stays on its event; or moves to
`leman-thread--goto-event-id', if set.  When the thread is first
shown, it is at the end."
  (with-current-buffer buffer
    (let* ((inhibit-read-only t)
           (events (append
                    ;; The root is a placeholder until it is fetched.
                    (when (leman-event-type root-event)
                      (list root-event))
                    (leman-room--thread-events leman-room (leman-event-id root-event))))
           (event-node (lambda (event-id)
                         (leman-room--ewoc-last-matching leman-ewoc
                           (lambda (data)
                             (and (leman-event-p data)
                                  (equal event-id (leman-event-id data)))))))
           (event-id-at (lambda (position)
                          (when-let ((node (ewoc-locate leman-ewoc position))
                                     ((leman-event-p (ewoc-data node))))
                            (leman-event-id (ewoc-data node)))))
           (first-p (not (ewoc-nth leman-ewoc 0)))
           (window-events (cl-loop for window in (get-buffer-window-list buffer nil t)
                                   collect (cons window (funcall event-id-at
                                                                 (window-point window)))))
           (point-event (funcall event-id-at (point))))
      (let ((leman-room--defer-day-separators t))
        (dolist (node (cl-loop for node = (ewoc-nth leman-ewoc 0) then (ewoc-next leman-ewoc node)
                               while node
                               when (and (leman-event-p (ewoc-data node))
                                         (not (cl-find (leman-event-id (ewoc-data node)) events
                                                       :key #'leman-event-id :test #'equal)))
                               collect node))
          (leman-room--delete-event-node node))
        (dolist (event events)
          (if-let ((node (funcall event-node (leman-event-id event))))
              (unless (and (eq event (ewoc-data node))
                           (not (eq changed-ids t))
                           (not (member (leman-event-id event) changed-ids)))
                (ewoc-set-data node event)
                (ewoc-invalidate leman-ewoc node))
            (leman-room--insert-event event))))
      (leman-room--insert-day-separators leman-ewoc)
      (cl-flet ((position-of (event-id)
                  (or (and leman-thread--goto-event-id
                           (leman-room--event-position leman-thread--goto-event-id))
                      (and event-id (leman-room--event-position event-id))
                      (and first-p (point-max)))))
        (when-let ((position (position-of point-event)))
          (goto-char position))
        (pcase-dolist (`(,window . ,event-id) window-events)
          (when-let ((position (position-of event-id)))
            (set-window-point window position)))))))

(defun leman-room--thread-footer ()
  "Return the footer of thread buffers, listing their main keys."
  (propertize (concat (propertize "RET" 'face 'help-key-binding)
                      " Send in thread  "
                      (propertize "S-RET" 'face 'help-key-binding)
                      " Reply to message  "
                      (propertize "o" 'face 'help-key-binding)
                      " Show in room  "
                      (propertize "s r" 'face 'help-key-binding)
                      " React  "
                      (propertize "g" 'face 'help-key-binding)
                      " Refresh  "
                      (propertize "q" 'face 'help-key-binding)
                      " Quit")
              'face 'leman-room-timestamp))

(defvar leman-thread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'leman-room-refresh-thread)
    (define-key map (kbd "o") #'leman-room-thread-goto-root)
    ;; Room read markers don't apply to thread replies.
    (define-key map [remap leman-room-mark-read] #'leman-room-thread-mark-read)
    (define-key map [remap leman-room-scroll-up-mark-read] #'scroll-up-command)
    (define-key map [remap leman-room-goto-fully-read-marker] #'ignore)
    map)
  "Keymap for Leman thread buffers.
Its parent is `leman-room-mode-map'.")

(defvar-local leman-thread-root-id nil
  "Event ID of the thread root shown in the current thread buffer.")

(defvar-local leman-thread--goto-event-id nil
  "Event ID to move point to when the current thread buffer is rendered.
Set while the thread is fetched; see `leman-room--view-thread'.")

(define-derived-mode leman-thread-mode leman-room-mode "Leman-Thread"
  "Major mode for buffers showing a Leman thread.
Like `leman-room-mode', but showing a thread's root and replies.

\\{leman-thread-mode-map}"
  ;; Earlier room messages are not part of the thread.
  (remove-hook 'window-scroll-functions #'leman-room--prefetch-maybe t)
  (leman-room--ewoc-set-hf leman-ewoc
                           (propertize "Thread:" 'face 'leman-room-name)
                           (leman-room--thread-footer)))

(defun leman-room-thread-mark-read ()
  "Mark the current buffer's thread read."
  (interactive)
  (leman-threads-mark-read leman-room leman-session leman-thread-root-id))

(defun leman-room-refresh-thread ()
  "Refresh the current thread buffer."
  (interactive)
  (when-let ((root-id leman-thread-root-id))
    (let ((buffer (current-buffer))
          (session leman-session))
      (leman-room--fetch-thread leman-room session root-id
        (lambda ()
          (leman-room--rerender-thread
           buffer root-id
           (or (gethash root-id (leman-session-events session))
               (make-leman-event :id root-id))
           t))))))

(defun leman-room-thread-goto-root ()
  "Show the current thread's root in its room's buffer.
The room is shown in the thread's window.  If the root is not
loaded yet, earlier messages are loaded until it is found."
  (interactive)
  (unless (derived-mode-p 'leman-thread-mode)
    (user-error "Not in a Leman thread buffer"))
  (let ((root-id leman-thread-root-id)
        (leman-view-room-display-buffer-action '(display-buffer-same-window)))
    (leman-view-room leman-room leman-session)
    (leman-room--goto-event-id root-id)))

(defun leman-room--goto-event-id (event-id &optional retrieved)
  "Move to the event EVENT-ID in the current room buffer.
If it is not in the buffer, load earlier messages until it is, up
to `leman-room-goto-event-limit'.  RETRIEVED is the number of
messages loaded so far."
  (if-let ((node (leman-room--ewoc-last-matching leman-ewoc
                   (lambda (data)
                     (and (leman-event-p data)
                          (equal event-id (leman-event-id data)))))))
      (let ((pos (ewoc-location node)))
        (goto-char pos)
        (when-let ((window (get-buffer-window (current-buffer))))
          (set-window-point window pos)
          (with-selected-window window
            (recenter 0)))
        (pulse-momentary-highlight-region
         pos (if-let ((next (ewoc-next leman-ewoc node)))
                 (ewoc-location next)
               (point-max))))
    (let ((retrieved (or retrieved 0))
          (buffer (current-buffer))
          (room leman-room)
          (session leman-session))
      (cond ((>= retrieved leman-room-goto-event-limit)
             (message "Leman: Event not found in the latest %d messages" retrieved))
            ((not (leman-room-prev-batch room))
             (message "Leman: Event not found in the room's history"))
            (t
             (message "Leman: Looking back for event (%d messages loaded)..." retrieved)
             (leman-room-retro room session 100
               :buffer buffer
               :then (lambda (data)
                       (leman-room-retro-callback room session data)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (leman-room--goto-event-id event-id (+ retrieved 100)))))))))))

(defun leman-room--current-thread-root-id (room)
  "Return the root ID of the thread shown in the current buffer, if in ROOM.
That is, the thread new messages to ROOM sent from the current
buffer belong to."
  (and leman-thread-root-id (eq room leman-room) leman-thread-root-id))

(defun leman-room--thread-latest-event-id (room session root-id)
  "Return the ID of the latest known event in thread ROOT-ID of ROOM.
On SESSION.  That is the latest reply, or the root without one."
  (let ((latest-event (car (cl-sort (copy-sequence
                                     (leman-room--thread-events room root-id))
                                    #'> :key #'leman-event-origin-server-ts))))
    (or (and latest-event (leman-event-id latest-event))
        (when-let* ((summary (leman-room--thread-summary
                              (gethash root-id (leman-session-events session)))))
          (map-nested-elt summary '(latest_event event_id)))
        root-id)))

(defun leman-room--thread-only-p (room)
  "Return non-nil if ROOM is bridged to a network whose replies are in threads.
See `leman-room-thread-only-bridge-protocols'."
  (cl-loop for event in (leman-room-state room)
           thereis (and (member (leman-event-type event) '("m.bridge" "uk.half-shot.bridge"))
                        (member (map-nested-elt (leman-event-content event) '(protocol id))
                                leman-room-thread-only-bridge-protocols))))

(defun leman-room--reply-thread-root-id (event room session &optional depth)
  "Return the root ID of the thread a reply to EVENT belongs in.
In ROOM on SESSION.  That is EVENT's thread, if it is in one, or
a thread rooted at EVENT (the edited event, for an edit).  In
rooms whose replies are all in threads (see
`leman-room--thread-only-p'), a reply is in the thread of the
event it replies to.  DEPTH is the length of the reply chain
followed so far."
  (let* ((depth (or depth 0))
         (original (leman--original-event-for event session))
         (replied-id (map-nested-elt (leman-event-content original)
                                     '(m.relates_to m.in_reply_to event_id))))
    (or (leman--event-thread-root-id event session)
        (and replied-id (< depth 20) (leman-room--thread-only-p room)
             (if-let ((replied (gethash replied-id (leman-session-events session))))
                 (leman-room--reply-thread-root-id replied room session (1+ depth))
               replied-id))
        (leman-event-id original))))

(defun leman-room--add-thread-relation (content root-id room session)
  "Return message CONTENT made part of thread ROOT-ID in ROOM on SESSION.
CONTENT is an unsent event's content alist, with string keys.  If
it is a reply, it stays one, within the thread.  Otherwise, for
clients without threads, it falls back to a reply to the thread's
latest event."
  (let ((relates-to (alist-get "m.relates_to" content nil nil #'string=)))
    (setf (alist-get "m.relates_to" content nil nil #'string=)
          (append (leman-alist "rel_type" "m.thread"
                               "event_id" root-id)
                  (or relates-to
                      (leman-alist "m.in_reply_to"
                                   (leman-alist "event_id" (leman-room--thread-latest-event-id
                                                            room session root-id))
                                   "is_falling_back" t))))
    content))

(defun leman-room--propertize-margins ()
  "Propertize margin text in current buffer."
  (when leman-room--format-message-wrap-prefix
    (when-let ((wrap-prefix-end (next-single-property-change (point-min) 'wrap-prefix-end)))
      (goto-char wrap-prefix-end)
      (delete-char 1)
      (let* ((prefix-width (string-width (buffer-substring-no-properties
                                          (line-beginning-position) (point))))
             (prefix (propertize " " 'display `((space :width ,prefix-width)))))
        ;; We apply the prefix to the entire event as `wrap-prefix', and to just the
        ;; body as `line-prefix'.
        (put-text-property (point-min) (point-max) 'wrap-prefix prefix)
        (put-text-property (point) (point-max) 'line-prefix prefix))))
  (when leman-room--format-message-margin-p
    (when-let ((left-margin-end (next-single-property-change (point-min) 'left-margin-end)))
      (goto-char left-margin-end)
      (delete-char 1)
      (let ((left-margin-text-width (string-width (buffer-substring-no-properties (point-min) (point)))))
        ;; It would be preferable to not have to allocate a string to
        ;; calculate the display width, but I don't know of another way.
        (put-text-property (point-min) (point)
                           'display `((margin left-margin)
                                      ,(buffer-substring (point-min) (point))))
        (save-excursion
          (goto-char (point-min))
          ;; Insert a string with a display specification that causes it to be displayed in the
          ;; left margin as a space that displays with the width of the difference between the
          ;; left margin's width and the display width of the text in the left margin (whew).
          ;; This is complicated, but it seems to work (minus a possible Emacs/Gtk bug that
          ;; sometimes causes the space to have a little "junk" displayed in it at times, but
          ;; that's not our fault).  (And this is another example of how well-documented Emacs
          ;; is: this was only possible by carefully reading the Elisp manual.)
          (insert (propertize " " 'display `((margin left-margin)
                                             (space :width (- left-margin ,left-margin-text-width))))))))
    (when-let ((right-margin-start (next-single-property-change (point-min) 'right-margin-start)))
      (goto-char right-margin-start)
      (delete-char 1)
      (let ((string (buffer-substring (point) (point-max))))
        ;; Relocate its text to the beginning so it won't be
        ;; displayed at the last line of wrapped messages.
        (delete-region (point) (point-max))
        (goto-char (point-min))
        (insert-and-inherit
         (propertize " "
                     'display `((margin right-margin) ,string)))))))

(defun leman-room--format-spec-value (formatter event room session spec)
  "Return the value that formatter FORMATTER gives for format spec SPEC.
EVENT, ROOM, and SESSION are passed to FORMATTER.  If FORMATTER
returns nil, return a placeholder string."
  (or (funcall formatter event room session)
      (let ((print-level 1))
        (propertize (format "[Event has no value for spec \"?%s\"]" (char-to-string spec))
                    'face 'font-lock-comment-face
                    'help-echo (format "%S" event)))))

(cl-defun leman-room--format-message (event room session &optional (format leman-room-message-format-spec))
  "Return EVENT in ROOM on SESSION formatted according to FORMAT.
Format defaults to `leman-room-message-format-spec', which see."
  ;; Bind this locally so formatters can modify it for this call.
  (let ((leman-room--format-message-margin-p)
        (leman-room--format-spec-active format)
        (left-margin-width leman-room-left-margin-width)
        (right-margin-width leman-room-right-margin-width)
        ;; Read in the calling buffer, which may have it set locally
        ;; (e.g. by `leman-room-set-message-format').
        (sender-in-headers leman-room-sender-in-headers)
        (thread-root-id leman-thread-root-id))
    (cl-labels ((expand-format-spec ()
                  ;; Copied from `format-spec'.
                  (insert format)
                  (goto-char (point-min))
                  (while (search-forward "%" nil t)
                    (cond
                     ((eq (char-after) ?%)
                      ;; Quoted percent sign.
                      (delete-char 1))
                     ((looking-at "\\([-0-9.]*\\)\\([a-zA-Z]\\)")
                      ;; Valid format spec.
                      (let* ((num (match-string 1))
                             (spec (string-to-char (match-string 2)))
                             (_
                              ;; We delete the specifier now, because the formatter may change the
                              ;; match data, and we already have what we need.
                              (delete-region (1- (match-beginning 0)) (match-end 0)))
                             (formatter (or (alist-get spec leman-room-event-formatters)
                                            (error "Invalid format character: `%%%c'" spec)))
                             (val (leman-room--format-spec-value formatter event room session spec))
                             ;; Pad result to desired length.
                             (text (format (concat "%" num "s") val)))
                        (insert text)))
                     (t
                      ;; Signal an error on bogus format strings.
                      (error "leman-room--format-message: Invalid format string: %S" format))))))
      ;; Copied from `format-spec'.
      (with-current-buffer
          (or (get-buffer " *leman-room--format-message*")
              ;; TODO: Kill this buffer when disconnecting from all sessions.
              (with-current-buffer (get-buffer-create " *leman-room--format-message*")
                (setq buffer-undo-list t)
                (current-buffer)))
        (erase-buffer)
        ;; Pretend this is a room buffer (or a thread buffer).
        (setf leman-session session
              leman-room room
              leman-thread-root-id thread-root-id)
        ;; HACK: Setting these buffer-locally in a temp buffer is ugly.
        (setq-local leman-room-left-margin-width left-margin-width)
        (setq-local leman-room-right-margin-width right-margin-width)
        (setq-local leman-room-sender-in-headers sender-in-headers)
        (expand-format-spec)
        ;; Propertize margin text.
        (leman-room--propertize-margins)
        (buffer-string)))))

(defface leman-room-reply-quote
  '((t (:inherit font-lock-comment-face)))
  "Quoted original message in the reply context."
  :group 'leman-room-faces)

(defface leman-room-code-block
  '((t (:background "grey12" :extend t)))
  "Code blocks (<pre>) in message bodies.
A slightly different background, as in other chat clients, so
pasted console output and code read as a block.  The face
extends to the end of each line, so the whole block, including
its empty lines, is one contiguous panel."
  :group 'leman-room-faces)

(defface leman-room-edited
  '((t (:inherit shadow :height 0.9)))
  "The \"[edited]\" marker on edited messages."
  :group 'leman-room-faces)

(defface leman-room-mention
  '((t (:weight bold :background "grey20")))
  "Mentions in message bodies (users, aliases, and @room)."
  :group 'leman-room-faces)

(defun leman-room--mention-user-face (href)
  "Return a face spec tinting the mention link HREF's user, or nil.
HREF is a \"https://matrix.to/#/@user:server\" link; the face
uses the user's prism color, like Element's mention pills."
  (when-let* ((user-id (and (string-prefix-p "https://matrix.to/#/@" href)
                            (substring href (length "https://matrix.to/#/"))))
              (user (gethash user-id leman-users)))
    (list :foreground (or (leman-user-color user)
                          (setf (leman-user-color user)
                                (leman--prism-color user))))))

(defun leman-room--mention-face (href)
  "Return the face spec for the matrix.to link HREF, or nil.
HREF is a matrix.to link; user and alias mentions get
`leman-room-mention' (tinted with the user's prism color for
users).  Room-ID links are plain links: nil."
  (when (and href
             (string-prefix-p "https://matrix.to/#/" href)
             ;; Room-ID links are plain links, not mentions.
             (not (string-prefix-p "https://matrix.to/#/!" href)))
    (if-let ((user-face (leman-room--mention-user-face href)))
        (append '(:inherit leman-room-mention) user-face)
      'leman-room-mention)))

(defconst leman-room--literal-mention-regexp
  (rx (or bos (not (any alnum "_.@/-")))
      (group "@" (any alnum "_")
             (? (* (any alnum "_.:-"))
                (any alnum "_"))))
  "Regexp matching literal mentions, e.g. \"@room\" or \"@some-team\".
Group 1 is the mention.  Not matched: e-mail addresses and URL
paths (preceded by a word character or slash), and trailing
punctuation.")

(defun leman-room--highlight-mentions (body)
  "Apply `leman-room-mention' to literal mentions in BODY.
That is, to \"@room\", and to people's and groups' handles typed
as plain text, e.g. \"@team-engineering\" (as bridges and some
clients send them), rather than as matrix.to links (which shr
already highlights, see `leman-room--mention-face').  Mentions in
code and in links are left alone.  BODY is modified."
  (let ((start 0))
    (while (string-match leman-room--literal-mention-regexp body start)
      (let ((beg (match-beginning 1))
            (end (match-end 1)))
        (unless (or (get-text-property beg 'shr-url body)
                    (let ((face (get-text-property beg 'face body)))
                      (cl-intersection (ensure-list face)
                                       '(leman-room-code-block leman-room-mention))))
          (add-face-text-property beg end 'leman-room-mention 'append body))
        (setf start end)))))

(defun leman-room--shr-face-region (fn dom face)
  "Call shr's original tag handler FN on DOM, applying FACE.
The face is appended to the text FN inserts, so any faces FN
applies are preserved underneath."
  (let ((beg (point-marker)))
    (funcall fn dom)
    (add-face-text-property beg (point) face 'append)))

(defcustom leman-room-body-wrap-prefix "  "
  "Indentation of lines wrapped within message bodies.
Applied as the `wrap-prefix' display property, so only lines
wrapped by the display engine are indented: lines that begin
after a real newline (code blocks, ASCII art, tables) are left
alone.  Nil or an empty string for no indentation."
  :type '(choice string (const :tag "None" nil)))

(defcustom leman-room-reply-snippet-max-width 64
  "Maximum display width of quoted snippets in reply context."
  :type 'integer)

(defun leman-room--event-for-id (event-id room)
  "Return the event with ID in ROOM's timeline, or nil."
  (cl-loop with fake-event = (make-leman-event :id event-id)
           for timeline-event in (leman-room-timeline room)
           when (leman--events-equal-p fake-event timeline-event)
           return timeline-event))

(defun leman-room--format-reply-quote (event-id room &optional anchor)
  "Return the reply-context quote lines for the event EVENT-ID in ROOM.
When EVENT-ID is found in ROOM's timeline, quote the original
message's sender and a one-line snippet of its body.  Otherwise
(a bridge cross-post, or the original is not loaded), return a
muted fallback line, using ANCHOR -- the anchor text of the
message's own reply fallback -- when it is informative.
The quote is a button that jumps to the original message."
  (let ((face 'leman-room-reply-quote))
    (if-let ((target (leman-room--event-for-id event-id room)))
        (let* ((sender (leman--user-displayname-in room (leman-event-sender target)))
               (content (leman-event-content target))
               (raw-body (or (map-nested-elt content '(m.new_content body))
                             (map-elt content 'body)
                             ""))
               ;; Nested replies quote their parent: drop that
               ;; fallback.
               (raw-body (leman-room--strip-reply-fallback raw-body))
               (first-line (if (string-match "\n" raw-body)
                               (substring raw-body 0 (match-beginning 0))
                             raw-body))
               (snippet (truncate-string-to-width
                         first-line (1- leman-room-reply-snippet-max-width)
                         nil nil "…"))
               (string (concat (propertize (concat "┃ " sender) 'face face)
                               "\n"
                               (propertize (concat "┃ " snippet) 'face face
                                           'help-echo raw-body))))
          ;; The quote jumps to the original message when clicked.
          (add-text-properties
           0 (length string)
           (list 'leman-room-reply-event-id event-id
                 'button '(t)
                 'category 'default-button
                 'action #'leman-room--reply-quote-action
                 'follow-link t)
           string)
          string)
      (propertize (concat "┃ ↩ "
                          (or (and anchor (not (equal anchor "In reply to")) anchor)
                              "reply to an earlier message"))
                  'face face))))

(defun leman-room--reply-quote-action (button)
  "Jump to the original message of the reply quote BUTTON."
  (leman-room--jump-to-event (get-text-property (button-start button)
                                                'leman-room-reply-event-id)))

(defun leman-room--jump-to-event (event-id)
  "Display ROOM's buffer and highlight its event EVENT-ID."
  (when-let* ((room leman-room)
              (buffer (alist-get 'buffer (leman-room-local room)))
              ((buffer-live-p buffer)))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (if-let ((node (leman-room--ewoc-last-matching leman-ewoc
                       (lambda (data)
                         (and (leman-event-p data)
                              (equal event-id (leman-event-id data)))))))
          (progn
            (goto-char (marker-position (ewoc--node-start-marker node)))
            (leman-room-highlight-event-at (point))
            (recenter 3))
        (message "Original message not in the buffer (load earlier messages)")))))

(defun leman-room--strip-reply-fallback (body)
  "Return the plain-text BODY of a reply without its fallback quote.
That is the quote of the replied-to message that such bodies begin
with: a \"> <sender> text\" line, its continuation \"> \" lines,
and the blank line after them."
  (if (string-match (rx bos "> <" (0+ nonl) "\n"
                        (0+ "> " (0+ nonl) "\n")
                        (? "\n"))
                    body)
      (substring body (match-end 0))
    body))

(cl-defun leman-room--format-message-body (event session &key (formatted-p t))
  "Return formatted body of \"m.room.message\" EVENT on SESSION.
If FORMATTED-P, return the formatted body content, when available."
  (pcase-let* (((cl-struct leman-event content
                           (unsigned (map ('redacted_by unsigned-redacted-by)))
                           (local (map ('redacted-by local-redacted-by))))
                event)
               ((map ('body main-body) msgtype ('format content-format) ('formatted_body formatted-body)
                     ('m.relates_to (map ('rel_type rel-type)
                                         ('m.in_reply_to (map ('event_id in-reply-to-id)))
                                         ('is_falling_back falling-back)))
                     ('m.new_content (map ('body new-body) ('formatted_body new-formatted-body)
                                          ('format new-content-format))))
                content)
               (reply-anchor nil)
               (body (or new-body main-body))
               (formatted-body (or new-formatted-body formatted-body))
               ;; Plain-text replies embed the Matrix fallback quote
               ;; ("> <sender> text"): drop it, our own reply-context
               ;; quote replaces it.
               (body (if in-reply-to-id
                         (leman-room--strip-reply-fallback body)
                       body))
               (body (if (or (not formatted-p) (not formatted-body))
                         ;; Copy the string so as not to add face properties to the one in the struct.
                         (copy-sequence body)
                       (pcase (or new-content-format content-format)
                          ("org.matrix.custom.html"
                           (save-match-data
                             ;; Strip the <mx-reply> fallback: our own
                             ;; reply-context quote replaces it.  Salvage
                             ;; the fallback's anchor text for events
                             ;; whose original is in another room (e.g.
                             ;; bridge cross-posts).
                             (when (string-match "<mx-reply>\\(?:.\\|\n\\)*</mx-reply>"
                                                 formatted-body)
                               (let ((fallback (match-string 0 formatted-body)))
                                 (setf formatted-body (replace-match "" t t formatted-body))
                                 (when (string-match "<a[^>]*>\\([^<]+\\)</a>" fallback)
                                   (setf reply-anchor (match-string 1 fallback)))))
                             (let ((rendered (leman-room--render-html formatted-body session)))
                               ;; Fetch any mxc:// images in the body
                               ;; asynchronously; the event is
                               ;; re-rendered when they arrive.
                               ;; NOTE: The loop's match position
                               ;; must be captured before calling
                               ;; 'leman--mxc-to-authenticated-url',
                               ;; which clobbers the match data.
                               (let ((start 0))
                                 (while (string-match "mxc://[^\"' >]+" formatted-body start)
                                   (let ((mxc (match-string 0 formatted-body))
                                         (next (match-end 0)))
                                     (leman-room--fetch-html-image
                                      (leman--mxc-to-authenticated-url mxc session)
                                      event leman-room
                                      (leman-session-token session))
                                     (setf start next))))
                               rendered)))
                         (_ (format "[unknown body format: %s] %s"
                                    (or new-content-format content-format) body)))))
               (appendix (pcase msgtype
                           ;; TODO: Face for m.notices.
                           ((or "m.text" "m.emote" "m.notice") nil)
                           ("m.image" (leman-room--format-m.image event session))
                           ("m.file" (leman-room--format-m.file event))
                           ("m.video" (leman-room--format-m.video event))
                           ("m.audio" (leman-room--format-m.audio event))
                           (_ (if (or local-redacted-by unsigned-redacted-by)
                                  nil
                                (format "[unsupported msgtype: %s]" msgtype ))))))
    (when body
      ;; HACK: Once I got an error when body was nil, so let's avoid that.
      (setf body (leman-room--linkify-urls body)))
    ;; HACK: Ensure body isn't nil (e.g. redacted messages can have empty bodies).
    (unless body
      (setf body (copy-sequence
                  ;; Yes, copying this string is necessary here too, otherwise a single
                  ;; string will be used across every call to this function, whose face
                  ;; properties will be added to every time in other functions, which will
                  ;; make a very big mess of face properties if a room's buffer is opened
                  ;; and closed a few times.
                  (cond ((or local-redacted-by unsigned-redacted-by)
                         "[redacted]")
                        ;; Malformed or unsupported events collapse to a
                        ;; single marker (the msgtype is in the tooltip).
                        ((not (member msgtype '("m.text" "m.emote" "m.notice"
                                                "m.image" "m.file" "m.video" "m.audio")))
                         (propertize "[unsupported message]"
                                     'help-echo (format "msgtype: %s" msgtype)))
                        (t "[message has no body content]")))))
    (when (and appendix (not (string-prefix-p "[unsupported message]" body)))
      (setf body (concat body " " appendix)))
    (when (equal "m.replace" rel-type)
      ;; Message is an edit.
      (setf body (concat body " " (propertize "[edited]" 'face 'leman-room-edited))))
    (when (and (or local-redacted-by unsigned-redacted-by)
               leman-room-hide-redacted-message-content)
      ;; Message is redacted and hiding is enabled: override the body to hide the content.
      ;; (This is a bit of a hack, since we've already prepared the body at this point,
      ;; but retrofitting this into the existing logic is more than I want to do right
      ;; now.  There are probably 3 or 4 different ways and places we could handle
      ;; redaction of content, and this seems like the simplest.)
      (setf body "[redacted]"))
    (when (and in-reply-to-id
               ;; Thread replies (MSC3440) reference the thread root
               ;; or the latest event in it as a fallback, not as a
               ;; deliberate reply: render them flat, as other clients
               ;; do in their thread views.  Replies within a thread
               ;; aren't fallbacks.
               (not (and (equal rel-type "m.thread")
                         (eq falling-back t)))
               (not (equal body "[redacted]")))
      ;; Reply context: our own quote box, above the message.
      (setf body (concat (leman-room--format-reply-quote in-reply-to-id leman-room reply-anchor)
                         "\n" body)))
    (leman-room--highlight-mentions body)
    ;; Hanging indent.  When the body is displayed beneath a sender
    ;; header with an avatar, both the first line and wrapped lines
    ;; are indented past the avatar, so nothing appears below it.
    ;; Otherwise only lines wrapped by the display engine are
    ;; indented (`line-prefix' would also indent lines that begin
    ;; after a real newline, i.e. code blocks and ASCII art, which
    ;; should keep their shape).
    (if-let ((indent (leman-room--avatar-gutter-indent)))
        (progn
          (put-text-property 0 (length body) 'line-prefix indent body)
          (put-text-property 0 (length body) 'wrap-prefix indent body))
      (when (and leman-room-body-wrap-prefix (not (string-empty-p leman-room-body-wrap-prefix)))
        (put-text-property 0 (length body) 'wrap-prefix leman-room-body-wrap-prefix body)))
    body))

(defun leman-room--store-image-in-url-cache (url data)
  "Store image DATA in the URL cache for URL.
The file mimics a raw HTTP response, the format that
`shr-get-image-data' expects to find in the URL cache."
  (let ((filename (url-cache-create-filename url)))
    (make-directory (file-name-directory filename) t)
    (with-temp-file filename
      (set-buffer-multibyte nil)
      (insert (format "HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\nContent-Length: %d\r\n\r\n"
                      (length data)))
      (insert data))))

(defun leman-room--invalidate-event-node (event room)
  "Invalidate EVENT's node in ROOM's buffer, if any.
This re-renders the event, displaying any images fetched since
its last rendering.  The node is found by event ID, so the event
is also re-rendered when its node now holds another struct for
the same event.  If EVENT has no node in the main timeline (e.g.
a thread reply), or is also shown in an open thread view (e.g. a
thread root), the thread view is re-rendered too."
  (let ((id (leman-event-id event)))
    (when-let* ((buffer (map-elt (leman-room-local room) 'buffer))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (when-let ((node (leman-room--ewoc-last-matching leman-ewoc
                           (lambda (node-data)
                             (and (leman-event-p node-data)
                                  (equal (leman-event-id node-data) id))))))
          ;; Only redisplayed: not a change of the room's buffer
          ;; (e.g. which would make it look unread).
          (with-silent-modifications
            (ewoc-invalidate leman-ewoc node)))))
    (leman-room--rerender-thread-for-event event room)))

(cl-defun leman-room--fetch-html-image (url event room &optional token)
  "Fetch image URL for EVENT in ROOM, asynchronously.
TOKEN is the bearer token, for authenticated media URLs.  When
the data arrives, it is stored in the URL cache -- where the
renderer picks it up -- and every event waiting for the URL (at
least EVENT) is invalidated, re-rendering its message with the
image displayed.  EVENT and ROOM may be nil, to only fill the
cache.

While a fetch for URL is already in flight, EVENT is registered
as waiting and no new request is made: re-renders (e.g. caused by
receipts or typing notifications) must not amplify the fetch into
a duplicate request each time."
  (declare (indent defun))
  (unless (url-is-cached url)
    (if-let ((fetching (assoc url leman-room--fetching-html-images)))
        ;; Already fetching: register EVENT to be re-rendered when
        ;; the image arrives.
        (cl-pushnew (cons event room) (cdr fetching) :test #'equal)
      (cl-pushnew (list url (cons event room)) leman-room--fetching-html-images
                  :test #'equal)
      (plz-run
       (plz-queue leman-images-queue
         'get url :as 'binary :noquery t
         :headers (when token
                    (list (cons "Authorization" (concat "Bearer " token))))
         :then (lambda (data)
                 (leman-room--store-image-in-url-cache url data)
                 ;; Re-render every event waiting for this URL, and
                 ;; stop tracking the fetch.
                 (when-let ((entry (assoc url leman-room--fetching-html-images)))
                   (setf leman-room--fetching-html-images
                         (delq entry leman-room--fetching-html-images))
                   (pcase-dolist (`(,waiting-event . ,waiting-room) (cdr entry))
                     (when waiting-event
                       (leman-room--invalidate-event-node waiting-event waiting-room)))))
         :else (lambda (plz-error)
                 ;; Stop tracking the failed fetch: waiting events
                 ;; keep their current rendering (as before).
                 (setf leman-room--fetching-html-images
                       (delq (assoc url leman-room--fetching-html-images)
                             leman-room--fetching-html-images))
                 (leman-debug "HTML image fetch failed:" url plz-error)))))))

(defun leman-room--shr-image-data (url)
  "Return image spec for URL from the URL cache, if present.
Unlike shr's own image handling, this never fetches: rendering
never blocks on the network."
  (and (url-is-cached url)
       (shr-get-image-data url)))

(defun leman-room--table-rows (dom)
  "Return the top-level rows (tr) of table DOM, ignoring nesting."
  (cl-loop for child in (dom-non-text-children dom)
           append (pcase (dom-tag child)
                    ('tr (list child))
                    ((or 'thead 'tbody 'tfoot)
                     (cl-loop for tr in (dom-non-text-children child)
                              when (eq (dom-tag tr) 'tr)
                              collect tr)))))

(defun leman-room--table-cell (dom)
  "Return table cell DOM rendered to a string.
Like shr, don't render images in table cells."
  (string-trim
   (with-temp-buffer
     (let ((shr-inhibit-images t))
       (shr-generic dom))
     (buffer-string))))

(defun leman-room--table-row-string (row widths)
  "Return ROW of cell strings aligned to column WIDTHS.
Multi-line cells are padded on every line."
  (let* ((cell-lines (mapcar (lambda (cell) (split-string cell "\n")) row))
         (height (apply #'max 1 (mapcar #'length cell-lines))))
    (string-join
     (cl-loop for line-number below height
              collect (concat "| "
                              (string-join
                               (cl-loop for lines in cell-lines
                                        for width in widths
                                        for line = (or (nth line-number lines) "")
                                        collect (concat line
                                                        (make-string (max 0 (- width (string-width line)))
                                                                     ?\s)))
                               " | ")
                              " |"))
     "\n")))

(defun leman-room--table-separator (widths)
  "Return an org table separator line for column WIDTHS."
  (concat "|-"
          (string-join (mapcar (lambda (width) (make-string width ?-)) widths) "-+-")
          "-|"))

(defun leman-room--shr-tag-table (dom)
  "Insert table DOM as an org-style table.
Unlike shr's own tables, the borders are real characters (so they
show with any theme), and the content is monospace.  Tables with
no rows fall back to shr's rendering."
  (shr-ensure-paragraph)
  (let ((rows (leman-room--table-rows dom)))
    (if (not rows)
        (shr-generic dom)
      (let* ((grid (mapcar (lambda (row)
                             (mapcar #'leman-room--table-cell
                                     (cl-loop for cell in (dom-non-text-children row)
                                              when (memq (dom-tag cell) '(th td))
                                              collect cell)))
                           rows))
             (ncols (apply #'max (mapcar #'length grid)))
             (widths (cl-loop for col below ncols
                              collect (apply #'max
                                             (mapcar (lambda (row)
                                                       (apply #'max 0
                                                              (mapcar #'string-width
                                                                      (split-string (or (nth col row) "")
                                                                                    "\n"))))
                                                     grid))))
             (header-p (seq-find (lambda (cell) (eq (dom-tag cell) 'th))
                                 (dom-non-text-children (car rows))))
             (beg (point)))
        (cl-loop for row in grid
                 for i from 0
                 do (insert (leman-room--table-row-string row widths) "\n")
                 when (and (= i 0) header-p)
                 do (insert (leman-room--table-separator widths) "\n"))
        (add-face-text-property beg (point) 'fixed-pitch 'append)))))

(defun leman-room--render-html (string session)
  "Return rendered version of HTML STRING from SESSION.
HTML is rendered to Emacs text using `shr-insert-document'."
  ;; NOTE: libxml's parser drops valueless attributes, so normalize
  ;; the valueless spoiler and emoticon forms (e.g. as sent by
  ;; Element's /spoiler command) to the empty-valued form, which is
  ;; preserved.
  (setq string (replace-regexp-in-string
                "data-mx-\\(spoiler\\|emoticon\\)\\([ \t\r\n/>]\\)" "data-mx-\\1=\"\"\\2" string))
  (with-current-buffer
      (or (get-buffer " *leman-room--render-html*")
          ;; TODO: Kill this buffer when disconnecting from all sessions.
          (with-current-buffer (get-buffer-create " *leman-room--render-html*")
            (setq buffer-undo-list t)
            (current-buffer)))
    (erase-buffer)
    (insert string)
    (save-excursion
      ;; NOTE: We workaround `shr`'s not indenting the blockquote properly (it
      ;; doesn't seem to compensate for the margin).  I don't know exactly how
      ;; `shr-tag-blockquote' and `shr-mark-fill' and `shr-fill-line' and
      ;; `shr-indentation' work together, but through trial-and-error, this
      ;; seems to work.  It even seems to work properly when a window is
      ;; resized (i.e. the wrapping is adjusted automatically by redisplay
      ;; rather than requiring the message to be re-rendered to HTML).
      (let ((shr-use-fonts leman-room-use-variable-pitch)
            ;; NOTE: Don't let shr start animations here: it anchors
            ;; them to this temporary buffer, which the rendered text
            ;; is immediately copied out of, killing them (or making
            ;; them janky).  They are started in the room buffer by
            ;; `leman-room--animate-images' instead.
            (shr-image-animate nil)
            (old-fn (symbol-function 'shr-tag-blockquote)) ;; Bind to a var to avoid unknown-function linting errors.
            (old-span-fn (symbol-function 'shr-tag-span))
            (old-pre-fn (symbol-function 'shr-tag-pre))
            (old-code-fn (symbol-function 'shr-tag-code))
            (old-a-fn (symbol-function 'shr-tag-a)))
        (cl-letf (((symbol-function 'shr-fill-line) #'ignore)
                  ;; NOTE: Replace `shr-tag-img' to fetch images
                  ;; synchronously: shr's normal behavior inserts a
                  ;; placeholder and downloads asynchronously, but the
                  ;; render result is copied into the room buffer
                  ;; before that could ever complete.  Also, images
                  ;; with mxc:// sources are downloaded through the
                  ;; session's authenticated media endpoint.
                  ((symbol-function 'shr-tag-img)
                   (lambda (dom &optional _url)
                     (let* ((alt (or (dom-attr dom 'alt) ""))
                            (beg (point))
                            ;; Custom emoji, per MSC2545, or as the
                            ;; kChat bridge sends them: alt ":name:".
                            (emoji-p (or (dom-attr dom 'data-mx-emoticon)
                                         (string-match-p "\\`:[^: ]+:\\'" alt)))
                            (src (and dom (or (dom-attr dom 'src)
                                              (dom-attr dom 'srcset))))
                            (url (and src (not (string-empty-p src))
                                      (if (string-prefix-p "mxc://" src)
                                          src (shr-expand-url src))))
                            (image (cond
                                    ((and url (string-prefix-p "mxc://" url)
                                          session)
                                     (leman-room--shr-image-data
                                      (leman--mxc-to-authenticated-url url session)))
                                    ((and url (not shr-inhibit-images)
                                          (not (shr-image-blocked-p url)))
                                     (if (string-prefix-p "data:" url)
                                         (shr-image-from-data
                                          (substring url (length "data:")))
                                       (leman-room--shr-image-data url)))
                                    (t nil)))
                            (put-image (when image
                                         (funcall shr-put-image-function
                                                  image alt
                                                  (if emoji-p
                                                      (list :height leman-room-message-emoji-size)
                                                    (list :width (shr-string-number (dom-attr dom 'width))
                                                          :height (shr-string-number (dom-attr dom 'height))))))))
                       (cond ((and (imagep put-image) emoji-p)
                              ;; Sized after the message's text, not
                              ;; the sender's height attribute.
                              (setf (image-property put-image :ascent) 'center
                                    (image-property put-image :max-height)
                                    leman-room-message-emoji-size
                                    (image-property put-image :max-width)
                                    (* 2 leman-room-message-emoji-size)))
                             ((imagep put-image)
                              ;; Cap the displayed size: shr's own
                              ;; rescaling does not run here, because
                              ;; the render buffer is never displayed.
                              (setf (image-property put-image :max-width)
                                    (round (* shr-max-image-proportion (frame-pixel-width)))
                                    (image-property put-image :max-height)
                                    (round (* shr-max-image-proportion (frame-pixel-height))))
                              (when-let ((height (shr-string-number (dom-attr dom 'height))))
                                (setf (image-property put-image :max-height) height))
                              (when-let ((width (shr-string-number (dom-attr dom 'width))))
                                (setf (image-property put-image :max-width) width)))
                             ((display-graphic-p)
                              ;; Non-graphic displays: `shr-put-image'
                              ;; already inserted the alt text.
                              (shr-insert (if (string-empty-p (string-trim alt))
                                              "*" (string-trim alt)))))
                       ;; E.g. a custom emoji's shortcode.
                       (when-let ((tooltip (or (dom-attr dom 'title)
                                               (and emoji-p alt))))
                         (unless (string-empty-p tooltip)
                           (put-text-property beg (point) 'help-echo tooltip))))))
                  ((symbol-function 'shr-tag-blockquote)
                   (lambda (dom)
                     (let ((beg (point-marker)))
                       (funcall old-fn dom)
                       (add-text-properties beg (point-max)
                                            '( wrap-prefix "    "
                                               line-prefix "    "))
                       ;; NOTE: We use our own gv, `leman-text-property'; very convenient.
                       (add-face-text-property beg (point-max) 'leman-room-quote 'append))))
                  ;; NOTE: Render tables as org-style tables: real
                  ;; borders, monospace, one flat table (shr's own
                  ;; header+body handling can produce nested tables).
                  ((symbol-function 'shr-tag-table)
                   #'leman-room--shr-tag-table)
                  ;; Code blocks: a subtly different background, so
                  ;; pasted console output and code read as a block.
                  ((symbol-function 'shr-tag-pre)
                   (lambda (dom)
                     (leman-room--shr-face-region
                      old-pre-fn dom 'leman-room-code-block)))
                  ;; Inline code: the same background as blocks.
                  ((symbol-function 'shr-tag-code)
                   (lambda (dom)
                     (leman-room--shr-face-region
                      old-code-fn dom 'leman-room-code-block)))
                  ;; Mentions: matrix.to links to users and aliases.
                  ((symbol-function 'shr-tag-a)
                   (lambda (dom)
                     (let ((face (leman-room--mention-face
                                  (dom-attr dom 'href))))
                       (if face
                           (leman-room--shr-face-region old-a-fn dom face)
                         (funcall old-a-fn dom)))))
                  ;; NOTE: Render tables as org-style tables: real
                  ;; borders, monospace, one flat table (shr's own
                  ;; header+body handling can produce nested tables).
                  ((symbol-function 'shr-tag-table)
                   #'leman-room--shr-tag-table)
                  ;; Matrix spoilers (MSC2014), e.g. as sent by
                  ;; Element's /spoiler command.
                  ((symbol-function 'shr-tag-span)
                   (lambda (dom)
                     (if-let ((reason (assq 'data-mx-spoiler (dom-attributes dom))))
                         (let ((reason (cdr reason)))
                           (leman-room--shr-tag-spoiler
                            dom (and (stringp reason) (not (string-empty-p reason)) reason)))
                       (funcall old-span-fn dom)))))
          (shr-insert-document
           (libxml-parse-html-region (point-min) (point-max))))))
    (string-trim (buffer-substring (point) (point-max)))))

(defvar leman-room-spoiler-keymap
  (let ((map (make-sparse-keymap)))
    ;; NOTE: Bind `mouse-2', not `mouse-1': spoilers have a
    ;; `follow-link' property, so a quick mouse-1 click is translated
    ;; to a mouse-2 click before key lookup; a mouse-1 binding would
    ;; never be invoked, and the click would fall through to the
    ;; global mouse-2 binding (yanking into the read-only buffer).
    (define-key map [mouse-2] #'leman-room-toggle-spoiler)
    (define-key map (kbd "RET") #'leman-room-toggle-spoiler)
    map)
  "Keymap on spoiler labels and revealed spoiler content.")

(defun leman-room-toggle-spoiler (&optional event)
  "Toggle visibility of the spoiler at point or where EVENT occurred.
EVENT should be a mouse event, or nil to toggle at point.
NOTE: The interactive spec must accept keyboard invocation (e.g.
RET), so it cannot use the \"e\" code, which requires a mouse
event; see also `leman-room-spoiler-keymap'."
  (interactive
   (list (and (mouse-event-p last-command-event) last-command-event)))
  (let* ((start (and event (mouse-event-p event) (event-start event)))
         (pos (if start (posn-point start) (point)))
         (buffer (if start (window-buffer (posn-window start)) (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (goto-char pos)
          (leman-room--toggle-spoiler-at-point))))))

(defun leman-room--toggle-spoiler-at-point ()
  "Toggle visibility of the spoiler content containing or following point."
  (let* ((content-beg (cond ((get-text-property (point) 'leman-spoiler-content)
                             ;; Point is in the content: its run is its extent.
                             (or (previous-single-property-change (1+ (point)) 'leman-spoiler-content)
                                 (point-min)))
                            ;; Point is on the label: content follows it.
                            (t (next-single-property-change (point) 'leman-spoiler-content))))
         (content-end (when content-beg
                        ;; Nil when the content extends to the end of
                        ;; the buffer.
                        (or (next-single-property-change content-beg 'leman-spoiler-content)
                            (point-max)))))
    (when (and content-beg content-end)
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (if (get-text-property content-beg 'invisible)
            (remove-text-properties content-beg content-end '(invisible nil))
          (add-text-properties content-beg content-end
                               '(invisible leman-spoiler)))))))

(defun leman-room--shr-tag-spoiler (dom reason)
  "Insert DOM rendered by shr as a spoiler labeled with REASON.
The content is hidden; clicking the label or pressing RET reveals
it (see `leman-room-toggle-spoiler')."
  (let ((label (if (and reason (not (string-empty-p reason)))
                    (format "[spoiler: %s] " reason)
                  "[spoiler] "))
        (props (list 'leman-spoiler-content t
                     'invisible 'leman-spoiler
                     'keymap leman-room-spoiler-keymap
                     'mouse-face 'highlight
                     'follow-link t
                     'help-echo "RET/click to reveal or hide this spoiler")))
    (insert (propertize label
                        'face 'leman-room-spoiler
                        'keymap leman-room-spoiler-keymap
                        'mouse-face 'highlight
                        'follow-link t
                        'help-echo "RET/click to reveal or hide this spoiler"))
    (let ((content-beg (point))
          (inhibit-read-only t))
      (funcall (symbol-function 'shr-generic) dom)
      (add-text-properties content-beg (point) props))))

(defvar-local leman-room--animations nil
  "Animated images in this buffer.
A list of (IMAGE MARKER START COUNT DELAY): IMAGE is displayed at
MARKER, and has COUNT frames shown DELAY seconds each, starting at
time START.  See `leman-room--animation-tick'.")

(defvar leman-room--animation-timer nil
  "Timer advancing animated images in room buffers.")

(defun leman-room--display-image (display)
  "Return the image in DISPLAY property value, if any."
  (cond ((imagep display) display)
        ((and (consp display) (imagep (car display)))
         (car display))))

(defun leman-room--animatable-type-p (image)
  "Return non-nil if IMAGE is of a type that may be animated.
That is GIF or WebP, as detected from the data's header.  Cheap,
unlike `image-multi-frame-p', which decodes the image (tens of
milliseconds for a screenshot, even if it's not displayed)."
  (let ((data (image-property image :data))
        (file (image-property image :file)))
    (memq (cond (data (image-type-from-data data))
                (file (image-type-from-file-header file))
                (t (image-property image :type)))
          '(gif webp))))

(defun leman-room--animate-images (beg end)
  "Start animating multi-frame images between BEG and END.
Images are rendered by shr in a temporary buffer, where an
animation cannot be anchored (the rendering is copied out of that
buffer), so instead the animations are registered here, after the
rendering has been inserted into the room buffer.

NOTE: Images are not animated with `image-animate', which runs a
timer per image at the image's own frame rate (often 30-50 fps for
custom emoji), and forces a redisplay of the whole window for each
frame, even when the image is scrolled out of view or its buffer is
hidden.  A room with a few dozen animated emoji then keeps Emacs
busy redisplaying.  Instead, `leman-room--animation-tick' advances
all of them together, and only those actually visible."
  (when leman-room-animate-message-images
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (when-let* ((image (leman-room--display-image
                            (get-text-property (point) 'display)))
                    ((leman-room--animatable-type-p image))
                    (multi-frame (image-multi-frame-p image))
                    ((cdr multi-frame)))
          (setf leman-room--animations
                (cons (list image (copy-marker (point)) (float-time)
                            (car multi-frame)
                            (max (cdr multi-frame) image-minimum-frame-delay))
                      (cl-delete image leman-room--animations
                                 :key #'car :test #'eq))))
        (goto-char (or (next-single-property-change (point) 'display nil end)
                       end))))
    (when (and leman-room--animations
               (not (memq leman-room--animation-timer timer-list)))
      (setf leman-room--animation-timer
            (run-with-timer leman-room-image-animation-interval
                            leman-room-image-animation-interval
                            #'leman-room--animation-tick)))))

(defun leman-room--animation-tick ()
  "Advance the animated images of room buffers.
Only images within a window's visible range are advanced, with one
redisplay per buffer.  Frames are chosen by elapsed time, so
animations keep their speed even when frames are skipped.
Animations of images no longer displayed (e.g. their event was
re-rendered) are dropped, and the timer is cancelled when none
remain."
  (let ((now (float-time))
        (remaining nil))
    (dolist (buffer (buffer-list))
      (when (buffer-local-value 'leman-room--animations buffer)
        (with-current-buffer buffer
          (with-demoted-errors "Leman: Error animating images: %S"
            (setf leman-room--animations
                  (cl-delete-if-not
                   (pcase-lambda (`(,image ,marker . ,_))
                     (and leman-room-animate-message-images
                          (marker-position marker)
                          (eq image (leman-room--display-image
                                     (get-text-property marker 'display)))))
                   leman-room--animations))
            (when leman-room--animations
              (setf remaining t)
              ;; Don't delay input handling with redisplays.
              (unless (input-pending-p)
                (let ((ranges (mapcar (lambda (window)
                                        (cons (window-start window)
                                              (window-end window)))
                                      (get-buffer-window-list buffer nil 'visible)))
                      (changed nil))
                  (when ranges
                    (pcase-dolist (`(,image ,marker ,start ,count ,delay)
                                   leman-room--animations)
                      (when (cl-loop for (beg . end) in ranges
                                     thereis (<= beg marker end))
                        (let ((frame (mod (floor (- now start) delay) count)))
                          (unless (eql frame (or (image-property image :index) 0))
                            (setf (image-property image :index) frame
                                  changed t)))))
                    (when changed
                      (force-window-update buffer))))))))))
    (unless remaining
      (when leman-room--animation-timer
        (cancel-timer leman-room--animation-timer))
      (setf leman-room--animation-timer nil))))

(cl-defun leman-room--event-mentions-user-p (event user &optional (room leman-room))
  "Return non-nil if EVENT in ROOM mentions USER."
  (pcase-let* (((cl-struct leman-event content) event)
               ((map body formatted_body) content)
               (body (or formatted_body body)))
    ;; FIXME: `leman--user-displayname-in' may not be returning the right result for the
    ;; local user, so test the displayname slot too.  (But even that may be nil sometimes?
    ;; Something needs to be fixed...)
    ;; HACK: So we use the username slot, which was created just for this, for now.
    (when body
      (cl-macrolet ((matches-body-p
                      (form) `(when-let ((string ,form))
                                (string-match-p (regexp-quote string) body))))
        (or (matches-body-p (leman-user-username user))
            (matches-body-p (leman--user-displayname-in room user))
            (matches-body-p (leman-user-id user)))))))

(defun leman-room--event-ping-p (event _room session)
  "Return non-nil when EVENT pings SESSION's user.
That is, when its \\+`m.mentions\\+` names the user or the room.
Messages from bridges and clients that predate \\+`m.mentions\\+`
don't ping."
  (unless (equal (leman-user-id (leman-session-user session))
                 (leman-user-id (leman-event-sender event)))
    (pcase-let* (((cl-struct leman-event content) event)
                 ((map ('m.mentions (map ('user_ids user-ids)
                                         ('room room-mention))))
                  content))
      (or (and user-ids
               (member (leman-user-id (leman-session-user session))
                       (append user-ids nil)))
          (eq room-mention t)))))

(defun leman-room--linkify-urls (string)
  "Return STRING with URLs in it made clickable.
Links to a message are shown as \"Message in ROOM\" (see
`leman-room--message-link-label'), as other clients send them."
  ;; Is there an existing Emacs function to do this?  I couldn't find one.
  ;; Yes, maybe: `goto-address-mode'.  TODO: Try goto-address-mode.
  (let ((session leman-session))
    (with-temp-buffer
      (insert string)
      (goto-char (point-min))
      (cl-loop while (re-search-forward (rx bow "http" (optional "s") "://" (1+ (not space)))
                                        nil 'noerror)
               for url = (match-string 0)
               for beg = (match-beginning 0)
               ;; NOTE: This clobbers the match data.
               for label = (leman-room--message-link-label url session)
               do (when label
                    (delete-region beg (point))
                    (insert label))
               do (make-text-button beg (point)
                                    'mouse-face 'highlight
                                    'face 'link
                                    'help-echo url
                                    'leman-url url
                                    'action (lambda (button)
                                              (browse-url (button-get button 'leman-url)))
                                    'follow-link t))
      (buffer-string))))

(defun leman-room--message-link-label (url session)
  "Return the label of URL if it links to a message, or nil.
That is \"Message in ROOM\", ROOM being the name of the room, if
known in SESSION, or its ID or alias."
  (when (and (string-match leman-room-matrix.to-url-regexp url)
             (match-string 2 url)
             ;; The whole URL.
             (= (match-end 0) (length url)))
    (let* ((target (url-unhex-string (match-string 1 url)))
           (room (and session
                      (pcase (aref target 0)
                        (?! (leman-room--find-room-in-session target nil session))
                        (?# (leman-room--find-room-in-session nil target session))))))
      (when (memq (aref target 0) '(?! ?#))
        (format "Message in %s" (or (and room (leman-room-display-name room))
                                    target))))))

;; NOTE: This function is not useful when displaynames are shown in the margin, because
;; margins are not mouse-interactive in Emacs, therefore the help-echo function is called
;; with the string and the position in the string, which leaves the buffer position
;; unknown.  So we have to set the help-echo to a string rather than a function.  But the
;; function may be useful in the future, so leaving it commented for now.

;; (defun leman-room--user-help-echo (window _object pos)
;;   "Return user ID string for POS in WINDOW.
;; For use as a `help-echo' function on `leman-user' headings."
;;   (let ((data (with-selected-window window
;;                 (ewoc-data (ewoc-locate leman-ewoc pos)))))
;;     (cl-typecase data
;;       (leman-event (leman-user-id (leman-event-sender data)))
;;       (leman-user (leman-user-id data)))))

(defun leman-room--user-color (user)
  "Return a color in which to display USER's messages."
  (let* ((id (leman-user-id user))
         (id-hash (float (+ (abs (sxhash id)) leman-room-prism-color-adjustment)))
         ;; TODO: Wrap-around the value to get the color I want.
         (ratio (/ id-hash (float most-positive-fixnum)))
         (color-num (round (* (* 255 255 255) ratio)))
         (color-rgb (list (/ (float (logand color-num 255)) 255)
                          (/ (float (ash (logand color-num 65280) -8)) 255)
                          (/ (float (ash (logand color-num 16711680) -16)) 255)))
         (background-rgb (color-name-to-rgb (face-background 'default))))
    (when (< (leman--contrast-ratio color-rgb background-rgb) leman-room-prism-minimum-contrast)
      (setf color-rgb (leman--increase-contrast color-rgb background-rgb leman-room-prism-minimum-contrast
                                                (color-name-to-rgb (face-foreground 'default)))))
    (apply #'color-rgb-to-hex (append color-rgb (list 2)))))

;;;;; Compose buffer

;; Compose messages in a separate buffer, like `org-edit-special'.

(defvar-local leman-room-compose-buffer nil
  "Non-nil in buffers that are composing a message to a room.")

(cl-defun leman-room-compose-message (room session &key body
                                           (thread-root-id
                                            (leman-room--current-thread-root-id room)))
  "Compose a message to ROOM on SESSION.
Interactively, with prefix, prompt for room and session,
otherwise use current room.  With BODY, use it as the initial
message contents.  THREAD-ROOT-ID is as in
`leman-room-send-message'."
  (interactive
   (leman-with-room-and-session
     (list leman-room leman-session)))
  (let* ((compose-buffer (generate-new-buffer (format "*Leman compose: %s*" (leman--room-display-name leman-room))))
         (send-message-filter leman-room-send-message-filter))
    (leman-room-compose-highlight compose-buffer)
    (with-current-buffer compose-buffer
      (leman-room-init-compose-buffer room session thread-root-id)
      (setf leman-room-send-message-filter send-message-filter)
      ;; TODO: Make mode configurable.
      (when body
        (insert body))

      ;; FIXME: Inexplicably, this doesn't do anything, so we comment it out for now.
      ;; (add-function :override (local 'org-mode)
      ;;               ;; HACK: Since `org-mode' kills buffer-local variables we need, we add
      ;;               ;; buffer-local advice to prevent that from happening in case a user enables it.
      ;;               (lambda (&rest _ignore)
      ;;                 (message "Use `leman-room-compose-org' to activate Org in this buffer")))

      ;; NOTE: Surprisingly, we don't run this hook in `leman-room-init-compose-buffer',
      ;; because if a function in that hook calls the init function (like
      ;; `leman-room-compose-org' does), it makes `run-hooks' recursive.  As long as this
      ;; is the only function that makes the compose buffer, and as long as none of the
      ;; hooks do anything that activating `org-mode' nullifies, this should be okay...
      (run-hooks 'leman-room-compose-hook))
    ;; Display the compose buffer.  This might obscure the room buffer's window
    ;; point, so minimise the amount of scrolling which occurs to restore that
    ;; to a visible position.
    (pop-to-buffer compose-buffer leman-room-compose-buffer-display-action)
    (unless leman-room-compose-buffer-window-auto-height
      (let ((scroll-conservatively 101))
        (redisplay)))))

(defun leman-room-compose-edit (event room session body)
  "Edit EVENT in ROOM on SESSION to have new BODY, using a compose buffer.
The message must be one sent by the local user."
  ;; See also `leman-room-edit-message'.
  (interactive (cl-destructuring-bind (event body)
                   (leman-room-edit-message-prepare)
                 (list event leman-room leman-session body)))
  (cl-assert (leman-event-p event)) (cl-assert room) (cl-assert session)
  (let ((leman-room-editing-event event))
    (leman-room-with-highlighted-event-at (point)
      (leman-room-compose-message room session :body body))))

(defun leman-room-compose-reply (event)
  "Write and send a reply to EVENT, using a compose buffer.
Interactively, to event at point."
  ;; See also `leman-room-write-reply'.
  (interactive (progn (cl-assert leman-ewoc)
                      (list (ewoc-data (ewoc-locate leman-ewoc)))))
  (cl-assert leman-room) (cl-assert leman-session) (cl-assert (leman-event-p event))
  (let ((leman-room-replying-to-event event))
    (leman-room-with-highlighted-event-at (point)
      (leman-room-compose-message leman-room leman-session))))

(defun leman-room-compose-from-minibuffer ()
  "Edit the current message in a compose buffer.
To be called from a minibuffer opened from
`leman-room-read-string'."
  (interactive)
  (cl-assert (minibufferp)) (cl-assert leman-room) (cl-assert leman-session)
  ;; TODO: When requiring Emacs 27, use `letrec'.
  ;; HACK: I can't seem to find a better way to do this, to exit the minibuffer without exiting this command too.
  (let* ((body (minibuffer-contents))
         (compose-fn-symbol (gensym (format "leman-compose-%s" (or (leman-room-canonical-alias leman-room)
                                                                   (leman-room-id leman-room)))))
         (input-method current-input-method) ; Capture this value from the minibuffer.
         (send-message-filter leman-room-send-message-filter)
         (replying-to-event leman-room-replying-to-event)
         (editing-event leman-room-editing-event)
         (thread-root-id leman-thread-root-id)
         (compose-fn (lambda ()
                       ;; HACK: Since exiting the minibuffer restores the previous window configuration,
                       ;; we have to do some magic to get the new compose buffer to appear.
                       ;; TODO: Use letrec with Emacs 27.
                       (remove-hook 'minibuffer-exit-hook compose-fn-symbol)
                       ;; FIXME: Probably need to unintern the symbol.
                       (leman-room-compose-message leman-room leman-session :body body
                                                   :thread-root-id thread-root-id)
		       ;; FIXME: This doesn't propagate the send-message-filter to the minibuffer.
                       (setf leman-room-send-message-filter send-message-filter)
                       (setq-local leman-room-replying-to-event replying-to-event
                                   leman-room-editing-event editing-event)
                       (cond (replying-to-event
                              (setq-local header-line-format
                                          (concat header-line-format
                                                  (format " (Replying to message from %s)"
                                                          (leman--user-displayname-in
                                                           leman-room (leman-event-sender replying-to-event))))))
                             (editing-event
                              (setq-local header-line-format (concat header-line-format " (Editing message)"))))
                       (let* ((compose-buffer (current-buffer))
                              (show-buffer-fn-symbol (gensym "leman-show-compose-buffer"))
                              (show-buffer-fn (lambda ()
                                                (remove-hook 'window-configuration-change-hook show-buffer-fn-symbol)
                                                ;; FIXME: Probably need to unintern the symbol.
                                                (pop-to-buffer compose-buffer leman-room-compose-buffer-display-action)
                                                (set-input-method input-method))))
                         (fset show-buffer-fn-symbol show-buffer-fn)
                         (add-hook 'window-configuration-change-hook show-buffer-fn-symbol)))))
    (fset compose-fn-symbol compose-fn)
    (add-hook 'minibuffer-exit-hook compose-fn-symbol)
    ;; Deactivate minibuffer's input method, otherwise subsequent
    ;; minibuffers will have it, too.
    (deactivate-input-method)
    (abort-recursive-edit)))

(defun leman-room-compose-buffer-string-trimmed ()
  "Like `buffer-string' trimmed with `string-trim'."
  (buffer-substring-no-properties (progn (goto-char (point-min))
                                         (skip-chars-forward " \t\r\n")
                                         (point))
                                  (progn (goto-char (point-max))
                                         (skip-chars-backward " \t\r\n")
                                         (point))))

(defun leman-room-compose-send-prepare ()
  "Bindings for `leman-room-compose-send' and `leman-room-compose-send-direct'."
  (cl-assert leman-room-compose-buffer)
  (cl-assert leman-room) (cl-assert leman-session)
  ;; Capture the necessary values from the compose buffer before killing it and
  ;; switching back to the room buffer.  Return the values as a list.
  (let ((body (leman-room-compose-buffer-string-trimmed))
        (input-method current-input-method)
        (send-message-filter leman-room-send-message-filter)
        (replying-to-event leman-room-replying-to-event)
        (editing-event leman-room-editing-event)
        (thread-root-id leman-thread-root-id)
        (room leman-room)
        (session leman-session))
    (leman-room-compose-buffer-quit-restore-window)
    (if-let ((thread-buffer (and thread-root-id
                                 (leman-room--thread-buffer thread-root-id room))))
        (pop-to-buffer thread-buffer leman-view-room-display-buffer-action)
      (leman-view-room room session))
    (add-to-history 'leman-room-message-history body)
    (list body input-method send-message-filter replying-to-event editing-event
          thread-root-id room session)))

(defun leman-room-compose-send ()
  "Prompt to send the current compose buffer's contents.
To be called from an `leman-room-compose' buffer.
See also `leman-room-compose-send-direct'."
  (interactive)
  (cl-destructuring-bind (body input-method send-message-filter
                               replying-to-event editing-event thread-root-id room session)
      (leman-room-compose-send-prepare)
    (let* ((prompt (format "Send message (%s): " (leman-room-display-name room)))
           (current-input-method input-method) ; Bind around read-string call.
           (leman-room-send-message-filter send-message-filter)
           (body (if (or editing-event replying-to-event)
                     (let ((pos (ewoc-location (leman-room--ewoc-last-matching leman-ewoc
                                                 (lambda (data)
                                                   (eq data (or editing-event
                                                                replying-to-event)))))))
                       (leman-room-with-highlighted-event-at pos
                         (leman-room-read-string prompt body 'leman-room-message-history
                                                 nil 'inherit-input-method)))
                   (leman-room-read-string prompt body 'leman-room-message-history
                                           nil 'inherit-input-method))))
      (if editing-event
          (leman-room-edit-message (leman--original-event-for editing-event session)
                                   room session body)
        (leman-room-send-message room session
                                 :body body
                                 :replying-to-event (and replying-to-event
                                                         (leman--original-event-for
                                                          replying-to-event session))
                                 :thread-root-id thread-root-id)))))

(defun leman-room-compose-send-direct ()
  "Directly send the current compose buffer's contents.
To be called from an `leman-room-compose' buffer.
See also `leman-room-compose-send'."
  (interactive)
  (cl-destructuring-bind (body _input-method send-message-filter
                               replying-to-event editing-event thread-root-id room session)
      (leman-room-compose-send-prepare)
    (let ((leman-room-send-message-filter send-message-filter))
      (if editing-event
          (leman-room-edit-message (leman--original-event-for editing-event session)
                                   room session body)
        (leman-room-send-message room session
                                 :body body
                                 :replying-to-event (and replying-to-event
                                                         (leman--original-event-for
                                                          replying-to-event session))
                                 :thread-root-id thread-root-id)))))

(defun leman-room-compose-abort (&optional no-history)
  "Kill the compose buffer and window.
With prefix arg NO-HISTORY, do not add to `leman-room-message-history'."
  (interactive "P")
  (let ((body (leman-room-compose-buffer-string-trimmed))
        (room leman-room))
    (unless no-history
      (add-to-history 'leman-room-message-history body))
    (leman-room-compose-buffer-quit-restore-window)
    ;; Make sure we end up with the associated room buffer selected.
    (when-let ((win (catch 'room-win
                      (walk-windows
                       (lambda (win)
                         (with-selected-window win
                           (and (derived-mode-p 'leman-room-mode)
                                (bound-and-true-p leman-room)
                                (eq leman-room room)
                                (throw 'room-win win))))))))
      (select-window win))))

(defun leman-room-compose-abort-no-history ()
  "Kill the compose buffer and window without adding to the history."
  (interactive)
  (leman-room-compose-abort t))

(defun leman-room-init-compose-buffer (room session &optional thread-root-id)
  "Set up the current buffer as a compose buffer.
Sets ROOM, SESSION and THREAD-ROOT-ID (the root of the thread the
message is sent in, if any) buffer-locally, binds `save-buffer'
in a copy of the local keymap, and sets `header-line-format'."
  ;; Using a macro for this seems awkward but necessary.
  (setq-local leman-room room)
  (setq-local leman-session session)
  (setq-local leman-thread-root-id thread-root-id)
  (setq-local leman-room-replying-to-event leman-room-replying-to-event)
  (setq-local leman-room-editing-event leman-room-editing-event)
  (setf leman-room-compose-buffer t)
  (setq-local completion-at-point-functions
              (append '(leman-room--complete-members-at-point leman-room--complete-rooms-at-point)
                      completion-at-point-functions))
  (setq-local dabbrev-select-buffers-function #'leman-compose-dabbrev-select-buffers
              dabbrev-friend-buffer-function #'leman-room-mode-p)
  (setq-local yank-excluded-properties
              (append '(line-prefix wrap-prefix)
                      (default-value 'yank-excluded-properties)))
  (add-hook 'isearch-mode-hook 'leman-room-compose-history-isearch-setup nil t)
  ;; FIXME: Compose with local map?
  (use-local-map (if (current-local-map)
                     (copy-keymap (current-local-map))
                   (make-sparse-keymap)))
  ;; When `leman-room-self-insert-mode' is enabled, deleting the final character of the
  ;; message aborts and kills the compose buffer.
  (local-set-key [remap delete-backward-char]
                 `(menu-item "" leman-room-compose-abort-no-history
                             :filter ,(lambda (cmd)
                                        (and leman-room-self-insert-mode
                                             (<= (buffer-size) 1)
                                             (save-restriction (widen) (eobp))
                                             cmd))))
  (local-set-key [remap save-buffer] #'leman-room-dispatch-send-message)
  (local-set-key (kbd "C-c C-k") #'leman-room-compose-abort)
  (local-set-key (kbd "M-p") #'leman-room-compose-history-prev-message)
  (local-set-key (kbd "M-n") #'leman-room-compose-history-next-message)
  (local-set-key (kbd "M-r") #'leman-room-compose-history-isearch-backward)
  (local-set-key (kbd "C-M-r") #'leman-room-compose-history-isearch-backward-regexp)
  (setq header-line-format
        (concat (substitute-command-keys
                 (format " Press \\[save-buffer] to send message to %s (%s), or \\[leman-room-compose-abort] to cancel."
                         (if thread-root-id "thread in room" "room")
                         (leman-room-display-name room)))
                (cond (leman-room-replying-to-event
                       (format " (Replying to message from %s)"
                               (leman--user-displayname-in
                                leman-room (leman-event-sender
                                            leman-room-replying-to-event))))
                      (leman-room-editing-event
                       " (Editing message)"))))
  ;; Adjust the window height automatically.
  (when leman-room-compose-buffer-window-auto-height
    (add-hook 'post-command-hook
              #'leman-room-compose-buffer-window-auto-height nil :local)
    ;; Our `window-min-height' comprises header & mode line + body lines.
    (setq-local window-min-height
                (+ 2 (if leman-room-compose-buffer-window-auto-height-min
                         (max 1 leman-room-compose-buffer-window-auto-height-min)
                       1)))
    (when leman-room-compose-buffer-window-auto-height-fixed
      (setq-local window-size-fixed
                  leman-room-compose-buffer-window-auto-height-fixed))
    ;; The following helps when `window--sanitize-window-sizes' adjusts all
    ;; windows in a frame (e.g. when splitting windows), as otherwise any
    ;; existing compose buffer windows are liable to be resized line-wise,
    ;; resulting in excess padding being introduced.
    (when leman-room-compose-buffer-window-auto-height-pixelwise
      (setq-local window-resize-pixelwise t)))
  ;; Other compose buffer window behaviours.
  (add-hook 'window-state-change-functions
            #'leman-room-compose-buffer-window-state-change-handler nil :local)
  (add-hook 'window-buffer-change-functions
            #'leman-room-compose-buffer-window-buffer-change-handler nil :local))

(defun leman-room-compose-buffer-window-auto-height ()
  "Ensure that the compose buffer displays the whole message.

Called via `post-command-hook' if option
`leman-room-compose-buffer-window-auto-height' is non-nil."
  ;; We use `post-command-hook' (rather than, say, `after-change-functions'),
  ;; because the required window height might change for reasons other than text
  ;; editing (e.g. changes to the window's width or the font size).
  ;;
  ;; Note that changes to the default face size (e.g. via `text-scale-adjust')
  ;; affect `default-line-height', invalidating the cache even when the text
  ;; itself didn't change.
  ;;
  ;; The following may also clear the cache in order to force a recalculation:
  ;; - `leman-room-compose-buffer-window-state-change-handler'
  ;; - `leman-room-compose-buffer-window-buffer-change-handler'
  ;;
  ;; Global mutex `leman-room-compose-buffer-window-auto-height-resizing-p'
  ;; ensures that we cannot run recursively.  We also resize only the selected
  ;; window, even if there are compose buffers displayed in other windows which
  ;; might also be affected.  This conservative approach can prevent desirable
  ;; resizing in some cases, but restricting our behaviour this way keeps things
  ;; simple so that we needn't consider potential issues such as endless cycles
  ;; of conflicting resizes.
  ;;
  ;; Perfection would in any case be non-trivial -- consider two compose windows
  ;; side-by-side in a horizontal split, each showing a different compose buffer
  ;; with a different desired height.  We cannot have the "correct" size for
  ;; both simultaneously.  The best thing to do would be to maintain the tallest
  ;; height amongst all conflicting windows at all times -- but that is, again,
  ;; considerably more complex.
  ;;
  ;; Most of the time the window arrangements are expected to be very simple and
  ;; so a more comprehensive solution, while possible, is not worth the added
  ;; complexity -- our relatively simplistic approach is good enough for the
  ;; vast majority of situations.

  ;; Skip resizing if we are being called recursively...
  (unless (or (bound-and-true-p leman-room-compose-buffer-window-auto-height-resizing-p)
              ;; ...or there are no other windows to resize...
              (window-full-height-p)
              ;; ...or we have just switched to this buffer from another buffer
              ;; (we may be cycling window buffers, and about to switch again).
              (and (window-old-buffer)
                   (not (eq (window-old-buffer) (current-buffer)))))
    ;; Manipulate the window body height.
    (let* ((pixelwise (and leman-room-compose-buffer-window-auto-height-pixelwise
                           (display-graphic-p)))
           (lineheight (and pixelwise (default-line-height)))
           (buflines (max 1 (count-screen-lines nil nil t)))
           (cache (if pixelwise
                      (* buflines lineheight)
                    buflines))
           (wcache (window-parameter
                    nil 'leman-room-compose-buffer-window-auto-height-cache)))
      ;; Do nothing if the desired height has not changed.
      (unless (and wcache (eql cache wcache))
        ;; Otherwise resize the window...
        (set-window-parameter
         nil 'leman-room-compose-buffer-window-auto-height-cache cache)
        (let* ((leman-room-compose-buffer-window-auto-height-resizing-p t)
               (minheight (if leman-room-compose-buffer-window-auto-height-min
                              (max 1 leman-room-compose-buffer-window-auto-height-min)
                            1))
               (maxheight leman-room-compose-buffer-window-auto-height-max)
               (maxlines (or (and maxheight (min buflines maxheight))
                             buflines))
               (reqlines (max maxlines minheight)))
          (if pixelwise
              ;; In GUI frames we should do this in pixels, as the line-based
              ;; `window-resize' DELTA is based on the default frame character
              ;; height, rather than the buffer's `default-line-height', which
              ;; doesn't take face remapping (e.g. `text-scale-adjust') into
              ;; account and would therefore enlarge the window by the wrong
              ;; value.  Pixel-based resizing also lets us eliminate vertical
              ;; padding resulting from the body lines being a different height
              ;; to the mode- and/or header-line height (which can easily happen
              ;; in GUI frames and is distractingly obvious in a small window
              ;; which is supposed to fit its content).
              (let* ((window-resize-pixelwise t)
                     (pixheight (* lineheight reqlines))
                     (pixels (- pixheight (window-body-height nil t))))
                (when-let ((pixels (window-resizable nil pixels nil t t)))
                  (window-resize nil pixels nil t t)))
            ;; In terminal frames we deal in lines rather than pixels.
            (let ((delta (- reqlines (window-body-height))))
              (when-let ((delta (window-resizable nil delta nil t)))
                (window-resize nil delta nil t))))
          ;; Ask Emacs to "preserve" the new height.  So long as the window
          ;; maintains this height and is displaying this specific buffer, Emacs
          ;; will avoid unnecessary height changes from side-effects of commands
          ;; such as `balance-windows'.  Explicit height changes are allowed.
          ;; We must update this parameter every time we change the height so
          ;; that the "preserved" height value is always correct.
          (window-preserve-size nil nil t)
          ;; In most cases we can fit the whole buffer in the resized window.
          (set-window-start nil (point-min) :noforce)
          ;; The resizing might have obscured the room buffer's window point, so
          ;; minimise the amount of scrolling which occurs to restore that to a
          ;; visible position.
          (let ((scroll-conservatively 101))
            (redisplay)))))))

(defun leman-room-compose-buffer-window-state-change-handler (win)
  "Called via buffer-local `window-state-change-functions' in compose buffers.

Called for any window WIN showing a compose buffer if that window
has been added or assigned another buffer, changed size, or been
selected or deselected.

This prevents a compose buffer window being stuck at the wrong
height (until the number of lines changes again) if something
other than the auto-height feature resizes the window.  We simply
flush the auto-height cache, thus ensuring the required height is
recalculated on the next cycle).

See also `leman-room-compose-buffer-window-buffer-change-handler'."
  ;; Ignore the window state changes triggered by our auto-height resizing.
  ;;
  ;; Also do nothing if the state change is for the selected window, as
  ;; the buffer-local `post-command-hook' is already dealing with that
  ;; case.  We only care about window state changes which are triggered
  ;; from elsewhere.  This means we skip the case whereby the selected
  ;; window has just switched to the compose buffer, and so we use
  ;; `window-buffer-change-functions' as well to capture that case.
  ;; (See `leman-room-compose-buffer-window-buffer-change-handler'.)
  (when leman-room-compose-buffer-window-auto-height
    (unless (or (bound-and-true-p leman-room-compose-buffer-window-auto-height-resizing-p)
                (eq win (selected-window)))
      ;; Clear the auto-height cache for this window.
      (set-window-parameter
       win 'leman-room-compose-buffer-window-auto-height-cache nil))))

(defun leman-room-compose-buffer-window-buffer-change-handler (win)
  "Called via buffer-local `window-buffer-change-functions' in compose buffers.

Called for any window WIN showing a compose buffer if that window
has just been created or assigned that buffer.

Flush the auto-height cache for any window which switches to
displaying a compose buffer, to ensure the required height is
recalculated on the next cycle.

Also detect whether a composer buffer's window was created for
that purpose, as this information affects the behaviour of
`leman-room-compose-buffer-quit-restore-window'.

See also `leman-room-compose-buffer-window-state-change-handler'."
  (with-selected-window win
    (when leman-room-compose-buffer-window-auto-height
      ;; Clear the auto-height cache for this window.
      (set-window-parameter
       win 'leman-room-compose-buffer-window-auto-height-cache nil))
    ;; Establish whether we've processed this window before, and whether it was
    ;; created to display a compose buffer.  We set a window property the first
    ;; time that we see the window, so if it's set at all, we've seen it before.
    (unless (assq 'leman-room-compose-buffer-window-created-p (window-parameters win))
      ;; If the window has never shown any other buffer, then it was created
      ;; specifically to display a compose buffer.
      (let ((created-for-compose-p (set-window-parameter
                                    win 'leman-room-compose-buffer-window-created-p
                                    (not (window-prev-buffers win)))))
        ;; Process `leman-room-compose-buffer-window-dedicated' when the compose
        ;; buffer is first displayed in this window, to decide whether the
        ;; window should be dedicated to the buffer.
        (when (cl-case leman-room-compose-buffer-window-dedicated
                (created created-for-compose-p)
                (auto-height leman-room-compose-buffer-window-auto-height)
                (delete nil)
                (t leman-room-compose-buffer-window-dedicated))
          (set-window-dedicated-p win t))))))

(defun leman-room-compose-buffer-quit-restore-window ()
  "Kill the current compose buffer and deal appropriately with its window.

The default `leman-room-compose-buffer-window-dedicated' value
ensures that the window is dedicated and therefore that it will
be deleted.

A non-dedicated window which has displayed another buffer at any
point will not be deleted."
  ;; N.b. This function exists primarily for documentation purposes,
  ;; to clarify the side-effect of using a dedicated window.
  (when (eq leman-room-compose-buffer-window-dedicated 'delete)
    ;; `quit-restore-window' always deletes a dedicated window.
    (set-window-dedicated-p nil t))
  (quit-restore-window nil 'kill))

(declare-function dabbrev--select-buffers "dabbrev")

(defun leman-compose-dabbrev-select-buffers ()
  "Used as `dabbrev-select-buffers-function' in compose buffers."
  (let ((buflist (dabbrev--select-buffers))
        (roombuf (map-elt (leman-room-local leman-room) 'buffer)))
    (if (and roombuf (buffer-live-p roombuf))
        (cons roombuf (delq roombuf buflist))
      buflist)))

(defun leman-room-mode-p (buffer)
  "Non-nil if BUFFER has `leman-room-mode' as its major mode.
Used with `dabbrev-friend-buffer-function'."
  (with-current-buffer buffer
    (derived-mode-p 'leman-room-mode)))

;;; Message history for compose buffers.  Isearch code is derived from comint.el.

(defvar-local leman-room--compose-message-history-index -1)
(defvar-local leman-room--compose-message-history-initial "")
(defvar-local leman-room--compose-history-isearch nil)

(defun leman-room-compose-message-history-insert (hist-pos &optional with-message)
  "Insert text of the absolute history position HIST-POS."
  ;; Store the not-from-history buffer message.
  (when (< leman-room--compose-message-history-index 0)
    (setq leman-room--compose-message-history-initial
          (leman-room-compose-buffer-string-trimmed)))
  ;; Update the index.
  (setq leman-room--compose-message-history-index (or hist-pos -1))
  (when (and with-message hist-pos (>= hist-pos 0))
    (let ((message-log-max nil))
      (message "History item %d" hist-pos)))
  ;; Update the buffer.
  (erase-buffer)
  (insert (if (< leman-room--compose-message-history-index 0)
              leman-room--compose-message-history-initial
            (or (nth leman-room--compose-message-history-index
                     leman-room-message-history)
                (format "[invalid leman message history element %d]"
                        leman-room--compose-message-history-index)))))

(defun leman-room-compose-history-prev-message (arg)
  "Cycle backward through message history, after saving current message.
With a numeric prefix ARG, go back ARG messages."
  (interactive "*p")
  (let ((len (length leman-room-message-history)))
    ;; Valid index values: -1 <= idx < len.
    (cond ((<= len 0)
           (user-error "Empty message history"))
          ((eql arg 0)) ;; No-op.
          ((and (> arg 0) (>= leman-room--compose-message-history-index (1- len)))
           (user-error "Beginning of history; no preceding item"))
          ((and (< arg 0) (< leman-room--compose-message-history-index 0))
           (user-error "End of history; no next item"))
          (t
           ;; It's still possible to move in the specified direction.
           (leman-room-compose-message-history-insert
            (let ((hist-pos (+ arg leman-room--compose-message-history-index)))
              (cond ((>= hist-pos len) (1- len))
                    ((< hist-pos -1) -1)
                    (t hist-pos)))
            :with-message)))))

(defun leman-room-compose-history-next-message (arg)
  "Cycle forward through message history, after saving current message.
With a numeric prefix ARG, go forward ARG messages."
  (interactive "*p")
  (leman-room-compose-history-prev-message (- arg)))

(defun leman-room-compose-history-isearch-backward ()
  "Search for a string in the message history using Isearch.
Use \\[isearch-backward] and \\[isearch-forward] to continue searching."
  (interactive)
  (setq leman-room--compose-history-isearch t)
  (isearch-backward nil t))

(defun leman-room-compose-history-isearch-backward-regexp ()
  "Search for a regular expression in the message history using Isearch.
Use \\[isearch-backward] and \\[isearch-forward] to continue searching."
  (interactive)
  (setq leman-room--compose-history-isearch t)
  (isearch-backward-regexp nil t))

(defun leman-room-compose-history-isearch-setup ()
  "Set up Isearch to search `leman-room-message-history'.
Intended to be added to `isearch-mode-hook' in an leman compose buffer."
  (when (eq leman-room--compose-history-isearch t)
    (setq isearch-message-prefix-add "history ")
    (setq-local isearch-search-fun-function
                #'leman-room-compose-history-isearch-search)
    (setq-local isearch-message-function
                #'leman-room-compose-history-isearch-message)
    (setq-local isearch-wrap-function
                #'leman-room-compose-history-isearch-wrap)
    (setq-local isearch-push-state-function
                #'leman-room-compose-history-isearch-push-state)
    (setq-local isearch-lazy-count nil)
    (add-hook 'isearch-mode-end-hook 'leman-room-compose-history-isearch-end nil t)))

(defun leman-room-compose-history-isearch-end ()
  "Clean up the buffer after terminating Isearch.
Called via `isearch-mode-end-hook'."
  (setq isearch-message-prefix-add nil)
  (setq isearch-search-fun-function 'isearch-search-fun-default)
  (setq isearch-wrap-function nil)
  (setq isearch-push-state-function nil)
  ;; Force isearch to not change mark.
  (setq isearch-opoint (point))
  (kill-local-variable 'isearch-lazy-count)
  (remove-hook 'isearch-mode-end-hook 'leman-room-compose-history-isearch-end t)
  (unless isearch-suspended
    (setq leman-room--compose-history-isearch nil)))

(defun leman-room-compose-history-isearch-search ()
  "Return the search function for Isearch in message history.
This function is used as the value of `isearch-search-fun-function'."
  #'leman-room-compose-history-isearch-function)

(defun leman-room-compose-history-isearch-function (string bound noerror)
  "Isearch in message history."
  (let ((search-fun
	 ;; Use standard functions to search within message text
	 (isearch-search-fun-default))
	found)
    (or
     ;; 1. First try searching in the initial message
     (funcall search-fun string nil noerror)
     ;; 2. If the above search fails, start putting next/prev history elements in the
     ;; buffer successively, and search the string in them.  Do this only when bound is
     ;; nil (i.e. not while lazy-highlighting search strings in the current message).
     (unless bound
       (condition-case nil
	   (progn
	     (while (not found)
	       (if isearch-forward
		   (leman-room-compose-history-next-message 1)
		 (leman-room-compose-history-prev-message 1))
               (goto-char (if isearch-forward (point-min) (point-max)))
	       (setq isearch-barrier (point)
                     isearch-opoint (point))
	       ;; After putting the next/prev history element, search the string in
               ;; them again, until `leman-room-compose-history-next-message' or
	       ;; `leman-room-compose-history-prev-message' raises an error at the
	       ;; beginning/end of history.
	       (setq found (funcall search-fun string nil noerror)))
	     ;; Return point of the new search result.
	     (point))
	 ;; Return nil on any isearch errors, including the "no next/preceding item"
         ;; user-errors signalled from `leman-room-compose-history-prev-message'.
         (error nil))))))

(defun leman-room-compose-history-isearch-message (&optional c-q-hack ellipsis)
  "Display the isearch message.
This function is used as the value of `isearch-message-function'."
  (setq isearch-message-prefix-add
        (if (and isearch-success
                 (not isearch-error)
                 (>= leman-room--compose-message-history-index 0))
            (format "history item %d: "
                    leman-room--compose-message-history-index)
          "history "))
  (isearch-message c-q-hack ellipsis))

(defun leman-room-compose-history-isearch-wrap ()
  "Wrap the history search when search fails.
Move point to the first history element for a forward search,
or to the last history element for a backward search.
This function is used as the value of `isearch-wrap-function'."
  ;; When `leman-room-compose-history-isearch-search' fails on reaching the
  ;; beginning/end of the history, wrap the search to the first/last
  ;; input history element.
  (leman-room-compose-message-history-insert
   (if isearch-forward
       (1- (length leman-room-message-history))
     -1))
  (goto-char (if isearch-forward (point-min) (point-max))))

(defun leman-room-compose-history-isearch-push-state ()
  "Save a function restoring the state of input history search.
Save `leman-room--compose-message-history-index' to the additional state parameter
in the search status stack.
This function is used as the value of `isearch-push-state-function'."
  (let ((index leman-room--compose-message-history-index))
    (lambda (cmd)
      (leman-room-compose-history-isearch-pop-state cmd index))))

(defun leman-room-compose-history-isearch-pop-state (_cmd hist-pos)
  "Restore the input history search state.
Go to the history element by the absolute history position HIST-POS.
See `leman-room-compose-history-isearch-push-state'."
  (leman-room-compose-message-history-insert hist-pos))

;;;;; Widgets

(require 'widget)

(define-widget 'leman-room-membership 'item
  "Widget for membership events."
  ;; FIXME: This makes it hard to add a timestamp according to the buffer's message format spec.
  ;; NOTE: The widget needs something before and after "%v" to correctly apply the
  ;; `leman-room-membership' face. We could use a zero-width space, but that won't work on
  ;; a TTY. So we use a regular space but replace it with nothing with a display spec.
  :format (let ((zws (propertize " " 'display "")))
            (concat "%{" zws "%v" zws "%}"))
  :sample-face 'leman-room-membership
  :value-create (lambda (widget)
                  (pcase-let* ((event (widget-value widget)))
                    (insert (leman-room-wrap-prefix
                              (leman-room--format-member-event event leman-room))))))

(defun leman-room--format-member-event (event room)
  "Return formatted string for \"m.room.member\" EVENT in ROOM."
  ;; SPEC: Section 9.3.4: "m.room.member".
  (pcase-let* (((cl-struct leman-event sender state-key
                           (content (map reason ('avatar_url new-avatar-url)
                                         ('membership new-membership) ('displayname new-displayname)))
                           (unsigned (map ('prev_content (map ('avatar_url old-avatar-url)
                                                              ('membership prev-membership)
                                                              ('displayname prev-displayname))))))
                event)
               (sender-name (leman--user-displayname-in leman-room sender))
               (reason-suffix (if reason
                                  (format " (%S)" reason)
                                "")))
    (cl-macrolet ((nes (var)
                    ;; For "non-empty-string".  Needed because the displayname can be
                    ;; an empty string, but apparently is never null.  (Note that the
                    ;; argument should be a variable, never any other form, to avoid
                    ;; multiple evaluation.)
                    `(when (and ,var (not (string-empty-p ,var)))
                       ,var))
                  (sender-name-id-string ()
                    `(propertize sender-name
                                 'help-echo (leman-user-id sender)))
                  (new-displayname-sender-name-state-key-string ()
                    `(propertize (or (nes new-displayname) (nes sender-name) (nes state-key))
                                 'help-echo state-key))
                  (sender-name-state-key-string ()
                    `(propertize sender-name
                                 'help-echo state-key))
                  (prev-displayname-id-string ()
                    `(propertize (or prev-displayname sender-name)
                                 'help-echo (leman-user-id sender)))
                  (prev-displayname-state-key-string ()
                    ;; The event's previous displayname, or the state key.
                    `(propertize (or prev-displayname state-key)
                                 'help-echo state-key)))
      ;; Not `pcase-exhaustive': valid rooms may have "knock" and
      ;; "knock_restricted" memberships (rooms v8+), and a malformed
      ;; event could have a nil or garbage membership; render those
      ;; instead of crashing the buffer's rendering.
      (pcase new-membership
        ("invite"
         (pcase prev-membership
           ((or "leave" '())
            (format "%s invited %s"
                    (sender-name-id-string)
                    (new-displayname-sender-name-state-key-string)))
           (_ (format "%s sent unrecognized invite event for %s"
                      (sender-name-id-string)
                      (new-displayname-sender-name-state-key-string)))))
        ("join"
         (pcase prev-membership
           ("invite"
            (format "%s accepted invitation to join"
                    (sender-name-state-key-string)))
           ("join"
            (cond ((not (equal new-displayname prev-displayname))
                   (propertize (format "%s changed name to %s"
                                       prev-displayname (or new-displayname (leman--user-displayname-in room sender)))
                               'help-echo state-key))
                  ((not (equal new-avatar-url old-avatar-url))
                   (format "%s changed avatar"
                           (new-displayname-sender-name-state-key-string)))
                  (t (format "Unrecognized membership event for %s"
                             (sender-name-state-key-string)))))
           ("leave"
            (format "%s rejoined"
                    (sender-name-state-key-string)))
           (`nil
            (format "%s joined"
                    (new-displayname-sender-name-state-key-string)))
           (_ (format "%s sent unrecognized join event for %s"
                      (sender-name-id-string)
                      (new-displayname-sender-name-state-key-string)))))
        ("leave"
         (pcase prev-membership
           ("invite"
            (pcase state-key
              ((pred (equal (leman-user-id sender)))
               (format "%s rejected invitation"
                       (sender-name-id-string)))
              (_ (format "%s revoked %s's invitation"
                         (sender-name-id-string)
                         (new-displayname-sender-name-state-key-string)))))
           ("join"
            (pcase state-key
              ((pred (equal (leman-user-id sender)))
               (format "%s left%s"
                       (prev-displayname-id-string)
                       reason-suffix))
              (_ (format "%s kicked %s%s"
                         (sender-name-id-string)
                         (prev-displayname-state-key-string)
                         reason-suffix))))
           ("ban"
            (format "%s unbanned %s"
                    (sender-name-id-string)
                    state-key))
           (_ (format "%s left%s"
                      (prev-displayname-id-string)
                      reason-suffix))))
        ("ban"
         (pcase prev-membership
           ((or "invite" "leave")
            (format "%s banned %s%s"
                    (sender-name-id-string)
                    (prev-displayname-state-key-string)
                    reason-suffix))
           ("join"
            (format "%s kicked and banned %s%s"
                    (sender-name-id-string)
                    (prev-displayname-state-key-string)
                    reason-suffix))
           (_ (format "%s sent unrecognized ban event for %s"
                      (sender-name-id-string)
                      (prev-displayname-state-key-string)))))
        (_
         ;; "knock" and "knock_restricted" (rooms v8+), or garbage:
         ;; render, don't crash.
         (format "%s sent unrecognized membership event for %s"
                 (sender-name-id-string)
                 (new-displayname-sender-name-state-key-string)))))))
;; NOTE: Widgets are only currently used for single membership events, not grouped ones.

(defun leman-room--pair-events (events others)
  "Pair each event in EVENTS with one in OTHERS by state-key.
Return a list of three lists: the paired OTHERS events, the
EVENTS that had no pair, and the OTHERS that had no pair.  Each
OTHERS event is paired at most once; once an OTHERS event has
been paired, its state-key is consumed, so other OTHERS and
EVENTS events having that state-key are dropped."
  (let ((paired-others nil)
        (remaining-events nil)
        (remaining-others (copy-sequence others))
        (paired-state-keys nil))
    (dolist (event events)
      (let ((state-key (leman-event-state-key event))
            (other (cl-find (leman-event-state-key event) remaining-others
                            :test #'equal :key #'leman-event-state-key)))
        (cond (other
               (push other paired-others)
               (push state-key paired-state-keys)
               (setf remaining-others (cl-delete state-key remaining-others
                                                 :test #'equal :key #'leman-event-state-key)))
              ((not (member state-key paired-state-keys))
               (push event remaining-events)))))
    (list (nreverse paired-others) (nreverse remaining-events) remaining-others)))

(defun leman-room--membership-summary-type (event)
  "Return the summary type for \"m.room.member\" EVENT's membership change.
Return nil when the event should not be shown in a summary."
  (let ((old (map-nested-elt (leman-event-unsigned event) '(prev_content membership)))
        (new (alist-get 'membership (leman-event-content event))))
    (cond ((equal new "join")
           (cond ((equal old "join")
                  (if (not (equal (alist-get 'avatar_url (leman-event-content event))
                                  (map-nested-elt (leman-event-unsigned event)
                                                  '(prev_content avatar_url))))
                      "changed avatar"
                    "changed name"))
                 ((equal old "leave") "rejoined")
                 (t "joined")))
          ((equal new "leave")
           (cond ((equal old "ban") "unbanned")
                 ((equal old "invite") "rejected invitation")
                 (t "left")))
          ((equal new "invite") "invited")
          ((equal new "ban")
           (cond ((equal old "join") "kicked and banned")
                 ((member old '("invite" "leave")) "banned"))))))

(defun leman-room--membership-kicked-p (event)
  "Return non-nil if \"m.room.member\" EVENT is a kick.
I.e. the user was kicked by another user, rather than leaving on
their own."
  (and (equal "join" (map-nested-elt (leman-event-unsigned event) '(prev_content membership)))
       (equal "leave" (alist-get 'membership (leman-event-content event)))
       (not (equal (leman-user-id (leman-event-sender event))
                   (leman-event-state-key event)))))

(defun leman-room--format-membership-summary (events room)
  "Return summary string for \"m.room.member\" EVENTS in ROOM.
EVENTS should contain more than one event."
  (cl-labels ((event-user (event)
                (propertize (if-let (user (gethash (leman-event-state-key event) leman-users))
                                (leman--user-displayname-in room user)
                              (leman-event-state-key event))
                            'help-echo (concat (leman-room--format-member-event event room)
                                               " <" (leman-event-state-key event) ">")))
              (state-key-in (events)
                (lambda (event)
                  (cl-find (leman-event-state-key event) events
                           :test #'equal :key #'leman-event-state-key))))
    (let* ((kicked-events (cl-remove-if-not #'leman-room--membership-kicked-p events))
           (buckets (let (buckets)
                      (dolist (event events)
                        (when-let ((type (leman-room--membership-summary-type event)))
                          (push event (alist-get type buckets nil nil #'equal))))
                      ;; The buckets were built by pushing, which
                      ;; reverses the events' order; restore it.
                      (cl-loop for (type . bucket-events) in buckets
                               collect (cons type (nreverse bucket-events)))))
           (rejoin-events (alist-get "rejoined" buckets nil nil #'equal))
           (join-events (alist-get "joined" buckets nil nil #'equal))
           (left-events (alist-get "left" buckets nil nil #'equal))
           ;; Events that are both joined and rejoined are counted as rejoined.
           (join-events (cl-delete-if (state-key-in rejoin-events) join-events)))
      ;; Joins followed by a leave are counted as "joined and left"; rejoins
      ;; following a kick are counted as "was kicked and rejoined", and the
      ;; paired kicks are removed from the left events, in which they would
      ;; otherwise be counted as merely leaving; and remaining rejoins
      ;; followed by a leave are counted as "rejoined and left".
      (pcase-let* ((`(,joined-and-left-events ,join-events ,left-events)
                    (leman-room--pair-events join-events left-events))
                   (`(,kicked-and-rejoined-events ,rejoin-events _)
                    (leman-room--pair-events rejoin-events kicked-events))
                   (`(,rejoined-and-left-events ,rejoin-events ,left-events)
                    (leman-room--pair-events
                     rejoin-events
                     (cl-delete-if (state-key-in kicked-and-rejoined-events)
                                   left-events))))
        (format "Membership: %s."
                (string-join
                 (cl-loop for (type . events)
                          in (leman-alist "rejoined" rejoin-events
                                          "joined" join-events
                                          "left" left-events
                                          "joined and left" joined-and-left-events
                                          "was kicked and rejoined" kicked-and-rejoined-events
                                          "rejoined and left" rejoined-and-left-events
                                          "invited" (alist-get "invited" buckets nil nil #'equal)
                                          "rejected invitation" (alist-get "rejected invitation" buckets nil nil #'equal)
                                          "banned" (alist-get "banned" buckets nil nil #'equal)
                                          "unbanned" (alist-get "unbanned" buckets nil nil #'equal)
                                          "kicked and banned" (alist-get "kicked and banned" buckets nil nil #'equal)
                                          "changed name" (alist-get "changed name" buckets nil nil #'equal)
                                          "changed avatar" (alist-get "changed avatar" buckets nil nil #'equal))
                          for users = (mapcar #'event-user
                                              (cl-delete-duplicates
                                               events :key #'leman-event-state-key))
                          when events
                          collect (let* ((shown (if (<= (length users)
                                                        leman-room-membership-summary-max-names)
                                                    users
                                                  (cl-subseq users 0
                                                             leman-room-membership-summary-max-names)))
                                         (hidden (- (length users) (length shown))))
                                    (format "%s %s (%s%s)"
                                            (length users)
                                            (propertize type 'face 'bold)
                                            (string-join shown ", ")
                                            (if (> hidden 0)
                                                (propertize (format ", and %d more" hidden)
                                                            'help-echo (string-join users ", "))
                                              ""))))
                 "; "))))))

(defun leman-room--format-membership-events (struct room)
  "Return string for STRUCT in ROOM.
STRUCT should be an `leman-room-membership-events' struct."
  (pcase-let* (((cl-struct leman-room-membership-events events) struct))
    (pcase (length events)
      (0 (warn "No events in `leman-room-membership-events' struct"))
      (1 (leman-room--format-member-event (car events) room))
      (_ (leman-room--format-membership-summary events room)))))

;;;;; Images

;; Downloading and displaying images in messages, room/user avatars, etc.

(require 'image)

(defvar leman-room-image-keymap
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map image-map)
    (define-key map (kbd "M-RET") #'leman-room-image-scale)
    (define-key map (kbd "RET") #'leman-room-image-show)
    (define-key map [mouse-1] #'leman-room-image-scale-mouse)
    (define-key map [double-mouse-1] #'leman-room-image-show-mouse)
    map)
  "Keymap for images in room buffers.")

(defgroup leman-room-images nil
  "Showing images in rooms."
  :group 'leman-room)

(defcustom leman-room-images t
  "Download and show images in messages, avatars, etc."
  :type 'boolean
  :set (lambda (option value)
         (if (or (fboundp 'imagemagick-types)
                 (when (fboundp 'image-transforms-p)
                   (image-transforms-p)))
             (set-default option value)
           (set-default option nil)
           (when (and value (display-images-p))
             (display-warning 'leman "This Emacs was not built with ImageMagick support, nor does it support Cairo/XRender scaling, so images can't be displayed in Leman")))))

(defcustom leman-room-image-thumbnail-height 0.2
  "Scale thumbnail images to this multiple of the window body height.
Should be a number between 0 and 1.
See also `leman-room-image-thumbnail-height-min'."
  :type '(number :tag "Multiple of the window body height"))

(defcustom leman-room-image-thumbnail-height-min 30
  "Minimum height in pixels when scaling thumbnail images.
See also `leman-room-image-thumbnail-height'."
  :type 'natnum)

(defcustom leman-room-image-initial-height leman-room-image-thumbnail-height
  "Limit images' initial display height.
If a number, it should be no larger than 1 (because Emacs can't
display images larger than the window body height)."
  :type '(choice (const :tag "Use full window height (or width)" nil)
                 (number :tag "Multiple of the window body height")))

(defcustom leman-room-image-margin 5
  "How many pixels to add as an extra margin around the image."
  :type 'natnum)

(defcustom leman-room-image-relief 2
  "Width in pixels of shadow rectangle around the image.
If negative, shadows are drawn so that the image appears as a
pressed button; otherwise, it appears as an unpressed button."
  :type 'integer)

(defun leman-room-image-scale-mouse (event)
  "Toggle scale of image at mouse EVENT.
Scale image to fit within the window's body.  If image is already
fit to the window, reduce its max-height to 10% of the window's
height."
  (interactive "e")
  (let* ((pos (event-start event))
         (window (posn-window pos)))
    (with-selected-window window
      (leman-room-image-scale (posn-point pos)))))

(defun leman-room-image-scale (pos)
  "Toggle scale of image at POS.
Scale image to fit the window body.  If the image already fits
the window body, reduce its max-height in accordance with user
options `leman-room-image-thumbnail-height' and
`leman-room-image-thumbnail-height-min'."
  (interactive "d")
  (pcase-let* ((image (get-text-property pos 'display))
               (max-height (image-property image :max-height))
               (xy (posn-x-y (posn-at-point pos)))
               (window-width (window-body-width nil t))
               (max-width (- window-width (car xy)))
               (window-height (window-body-height nil t))
               (use-window-body-size (not (and (numberp max-height)
                                               (= window-height max-height))))
               ;; Image scaling commands set :max-height and friends to nil.
               (new-height (if use-window-body-size
                               window-height
                             (max leman-room-image-thumbnail-height-min
                                  ;; Emacs doesn't like floats as the max-height.
                                  (truncate (* window-height
                                               leman-room-image-thumbnail-height))))))
    (when (fboundp 'imagemagick-types)
      ;; Only do this when ImageMagick is supported.
      ;; FIXME: When requiring Emacs 27+, remove this (I guess?).
      (setf (image-property image :type) 'imagemagick))
    ;; Set :scale to nil since image scaling commands might have changed it.
    (setf (image-property image :scale) nil
          (image-property image :max-width) max-width
          (image-property image :max-height) new-height)
    ;; When maximising, eliminate all padding around the image, so that the line
    ;; height will not exceed the window height.  This prevents window scrolling
    ;; issues.  Set the window start to ensure the image is displayed in full.
    (if use-window-body-size
        (setf (image-property image :relief) nil
              (image-property image :margin) nil
              (window-start) pos)
      (setf (image-property image :relief) leman-room-image-relief
            (image-property image :margin) leman-room-image-margin))))

(defun leman-room-image-show-mouse (event)
  "Show image at mouse EVENT in a new buffer."
  (interactive "e")
  (let* ((pos (event-start event))
         (window (posn-window pos)))
    (with-selected-window window
      (leman-room-image-show (posn-point pos)))))

(defun leman-room-image-show (pos)
  "Show image at POS in a new buffer.
When the room shows a thumbnail of the image, the original is
downloaded and shown."
  (interactive "d")
  (pcase-let* ((image (copy-sequence (get-text-property pos 'display)))
               (leman-event (ewoc-data (ewoc-locate leman-ewoc pos)))
               ((cl-struct leman-event id local) leman-event)
               (buffer-name (format "*Leman image: %s*" id)))
    (cond ((get-buffer buffer-name)
           (leman-room--pop-to-image-buffer buffer-name))
          ((map-elt local 'image-thumbnail)
           (message "Leman: Downloading full-size image...")
           (leman-room--image-download leman-event leman-session :full t
             :then (lambda (data)
                     (leman-room--pop-to-image-buffer
                      buffer-name (create-image data nil 'data-p)))
             :else (lambda (_plz-error)
                     (message "Leman: Failed to download the full-size image"))))
          (t (leman-room--pop-to-image-buffer buffer-name image)))))

(defun leman-room--pop-to-image-buffer (buffer-name &optional image)
  "Pop to buffer BUFFER-NAME, showing IMAGE at full size.
If IMAGE is nil, the buffer must already exist."
  (when image
    (when (fboundp 'imagemagick-types)
      ;; Only do this when ImageMagick is supported.
      ;; FIXME: When requiring Emacs 27+, remove this (I guess?).
      (setf (image-property image :type) 'imagemagick))
    (setf (image-property image :scale) 1.0
          (image-property image :max-width) nil
          (image-property image :max-height) nil)
    (with-current-buffer (get-buffer-create buffer-name)
      (erase-buffer)
      (insert-image image)
      (image-mode)))
  (pop-to-buffer buffer-name
                 '((display-buffer-pop-up-frame
                    (pop-up-frame-parameters . ((fullscreen . t) (maximized . t)))))))

(cl-defun leman-room--image-download (event session &key then else (authenticatedp t) full)
  "Download image EVENT on SESSION and call THEN, else ELSE.
If AUTHENTICATEDP, send authenticated request to new
endpoint (Matrix 1.11, MSC3911); otherwise send old-style,
unauthenticated request to old endpoint.

Unless FULL, prefers the event's thumbnail, if any, or else a
thumbnail scaled by the server to the size the image is shown at
(see `leman-room--image-thumbnail'): Emacs rescales images from
their original size every time they are drawn, which takes
hundreds of milliseconds for a large screenshot.  When a
thumbnail is requested, EVENT's `image-thumbnail' local is set,
so that `leman-room-image-show' downloads the original (with
FULL)."
  (declare (indent defun))
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('url mxc)) content)
               ((map ('info (map ('thumbnail_url thumbnail-mxc)))) content)
               (thumbnail (unless (or full thumbnail-mxc)
                            (leman-room--image-thumbnail event)))
               (mxc (if (and thumbnail-mxc (not full)) thumbnail-mxc mxc)))
    (unless full
      (setf (map-elt (leman-event-local event) 'image-thumbnail)
            (and (or thumbnail-mxc thumbnail) t)))
    (leman--media-request mxc session :then then :else else
      :queue leman-images-queue :authenticatedp authenticatedp
      :thumbnail thumbnail)))

(defun leman-room--image-thumbnail (event)
  "Return the thumbnail to request for image EVENT, or nil.
Return a (WIDTH HEIGHT \"scale\") list (see
`leman--thumbnail-params') covering the size the image is shown
at in the current room (see `leman-room--image-max-sizes'),
capped at 800x600, the largest size servers commonly
pre-generate.  Return nil when the original should be downloaded:
for types that may be animated (servers may return a still frame)
or that servers can't scale, and for images that already fit."
  (pcase-let* (((cl-struct leman-event content) event)
               ((map ('info (map mimetype w h))) content)
               (buffer (and (bound-and-true-p leman-room)
                            (map-elt (leman-room-local leman-room) 'buffer)))
               (`(,max-height . ,max-width)
                (leman-room--image-max-sizes
                 (and (buffer-live-p buffer) (get-buffer-window buffer))))
               (width (min max-width 800))
               (height (min max-height 600)))
    (unless (or (member mimetype '("image/gif" "image/webp" "image/svg+xml"))
                (and (numberp w) (numberp h) (<= w width) (<= h height)))
      (list width height "scale"))))

(defun leman-room--m.image-download-error (event session then plz-error)
  "Handle PLZ-ERROR from a failed request to download EVENT's image on SESSION.
THEN is the success continuation, to which the request may be
retried unauthenticated if the server returns M_UNRECOGNIZED."
  ;; Allow a later re-rendering (e.g. after a network failure is
  ;; resolved) to retry the download.
  (setf (map-elt (leman-event-local event) 'image-downloading) nil)
  (pcase-let* (((cl-struct plz-error response
                           (message plz-message)
                           (curl-error `(,curl-exit-code . ,curl-message)))
                plz-error)
               (status (when (plz-response-p response)
                         (plz-response-status response)))
               (body (when (plz-response-p response)
                       (plz-response-body response)))
               (json-object (when body
                              (ignore-errors
                                (json-read-from-string body))))
               (errcode (alist-get 'errcode json-object))
               (error-message (format "%S: %s"
                                      (or curl-exit-code status)
                                      (or (when json-object
                                            (alist-get 'error json-object))
                                          curl-message
                                          plz-message))))
    (pcase errcode
      ("M_UNRECOGNIZED"
       ;; Resend unauthenticated media request for older servers.
       ;; FIXME: Test the "/versions" endpoint to see what's supported.  See
       ;; <https://matrix.org/blog/2024/06/20/matrix-v1.11-release/>.
       (leman-room--image-download event session :authenticatedp nil
         :then then))
      (_ (signal 'leman-api-error (list error-message))))))

(defun leman-room--image-max-sizes (buffer-window)
  "Return (MAX-HEIGHT . MAX-WIDTH) for an image shown in BUFFER-WINDOW.
Uses user options `leman-room-image-initial-height' and
`leman-room-image-thumbnail-height-min'; if BUFFER-WINDOW is nil,
uses the frame's size."
  (let (max-height max-width)
    (cond (leman-room-image-initial-height
           ;; Use configured value.
           (setf max-height (max leman-room-image-thumbnail-height-min
                                 ;; Emacs doesn't like floats as the max-height.
                                 (truncate
                                  (* (window-body-height buffer-window t)
                                     leman-room-image-initial-height)))
                 max-width (window-body-width buffer-window t)))
          (buffer-window
           ;; Buffer displayed: use window size.
           (setf max-height (window-body-height buffer-window t)
                 max-width (window-body-width buffer-window t)))
          (t
           ;; Buffer not displayed: use frame size.
           (setf max-height (frame-pixel-height)
                 max-width (frame-pixel-width))))
    (cons max-height max-width)))

(defun leman-room--format-m.image (event session)
  "Return \"m.image\" EVENT on SESSION formatted as a string.
When `leman-room-images' is non-nil, also download it and then
show it in the buffer."
  (pcase-let* (((cl-struct leman-event (local event-local)) event)
               ;; HACK: Get the room's buffer from the variable (the current buffer
               ;; will be a temp formatting buffer when this is called, but it still
               ;; inherits the `leman-room' variable from the room buffer, thankfully).
               ((cl-struct leman-room local) leman-room)
               ((map buffer) local)
               ;; TODO: Thumbnail support.
               ((map image) event-local)
               (then (apply-partially #'leman-room--m.image-callback event leman-room))
               (else (apply-partially #'leman-room--m.image-download-error
                                      event session then)))
    (if (and leman-room-images image)
        ;; Images enabled and image downloaded: create image and
        ;; return it in a string.
        (condition-case err
            (let ((image (create-image image nil 'data-p :ascent 'center))
                  (buffer-window (when buffer
                                   (get-buffer-window buffer))))
              (pcase-let ((`(,max-height . ,max-width)
                           (leman-room--image-max-sizes buffer-window)))
                (when (and (fboundp 'imagemagick-types)
                           ;; ImageMagick rescales every frame of an
                           ;; animated image on each display, which is
                           ;; very slow; use it only for static images.
                           (not (cdr (image-multi-frame-p image))))
                  ;; Only do this when ImageMagick is supported.
                  ;; FIXME: When requiring Emacs 27+, remove this (I guess?).
                  (setf (image-property image :type) 'imagemagick))
                (setf (image-property image :max-width) max-width
                      (image-property image :max-height) max-height
                      (image-property image :relief) leman-room-image-relief
                      (image-property image :margin) leman-room-image-margin
                      (image-property image :pointer) 'hand)
                (concat "\n"
                        (leman-room-wrap-prefix " "
                          'display image
                          'keymap leman-room-image-keymap))))
          (error (format "\n [error inserting image: %s]" (error-message-string err))))
      ;; Image not downloaded: insert URL as button, and download if enabled.
      (prog1
          (leman-room-wrap-prefix "[image]"
            'action (apply-partially #'apply #'leman-room--image-download)
            'button t
            'button-data (list event session
                               :then (lambda (&rest args)
                                       ;; Bind non-nil to force the image to be displayed.
                                       (let ((leman-room-images t))
                                         (apply then args)))
                               :else else)
            'category t
            'face 'button
            'follow-link t
            'help-echo "Show image"
            'keymap button-map
            'mouse-face 'highlight)
        (when (and leman-room-images
                   (not (map-elt (leman-event-local event) 'image-downloading)))
          ;; Images enabled: download it, unless a download is
          ;; already in flight.  Re-rendering the event while the
          ;; image is being downloaded (e.g. when the buffer is
          ;; re-created or the event is invalidated) must not start
          ;; another download.
          (setf (map-elt (leman-event-local event) 'image-downloading) t)
          (leman-room--image-download event session
            :then then :else else))))))
(defun leman-room--m.image-callback (event room data)
  "Add downloaded image from DATA to EVENT in ROOM.
Then invalidate EVENT's node to show the image."
  (setf (map-elt (leman-event-local event) 'image) data
        ;; The download has finished, so allow re-rendering to show
        ;; the image without starting another download.
        (map-elt (leman-event-local event) 'image-downloading) nil)
  (leman-room--invalidate-event-node event room))

(defun leman-room--format-m.file (event)
  "Return \"m.file\" EVENT formatted as a string."
  ;; TODO: Insert thumbnail images when enabled.
  (pcase-let* (((cl-struct leman-event
                           (content (map body
                                         filename
                                         ('info (map mimetype size))
                                         ('url mxc-url))))
                event)
               ;; The spec now prefers "filename", but older events
               ;; only have "body".
               (filename (or filename body))
               (human-size (when size
                             (file-size-human-readable size)))
               (string (concat "[file: " filename
                               (when mimetype
                                 (format " (%s)" mimetype))
                               (when human-size
                                 (format " (%s)" human-size))
                               "]")))
    (concat (propertize string
                        'action #'call-interactively
                        'button t
                        'button-data #'leman-room-download-file
                        'category t
                        'face 'button
                        'follow-link t
                        'help-echo mxc-url
                        'keymap button-map
                        'mouse-face 'highlight)
            (propertize " "
                        'display '(space :relative-height 1.5)))))

(defun leman-room--format-m.video (event)
  "Return \"m.video\" EVENT formatted as a string."
  ;; TODO: Insert thumbnail images when enabled.
  (pcase-let* (((cl-struct leman-event
                           (content (map body
                                         ('info (map mimetype size w h))
                                         ('url mxc-url))))
                event)
               (human-size (when size
                             (file-size-human-readable size)))
               (string (concat "[video: " body
                               (when mimetype
                                 (format " (%s)" mimetype))
                               (when (and w h)
                                 (format " (%sx%s)" w h))
                               (when human-size
                                 (format " (%s)" human-size))
                               "]")))
    (concat (propertize string
                        'action #'call-interactively
                        'button t
                        'button-data #'leman-room-download-file
                        'category t
                        'face 'button
                        'follow-link t
                        'help-echo mxc-url
                        'keymap button-map
                        'mouse-face 'highlight)
            (propertize " "
                        'display '(space :relative-height 1.5)))))

(defun leman-room--format-m.audio (event)
  "Return \"m.audio\" EVENT formatted as a string."
  (pcase-let* (((cl-struct leman-event
                           (content (map body
                                         ('info (map mimetype duration size))
                                         ('url mxc-url))))
                event)
               (human-size (when size
                             (file-size-human-readable size)))
               (human-duration (when (> (or duration 0) 0)
                                 (format-seconds "%m:%s" (/ duration 1000))))
               (string (concat "[audio: " body
                               (when mimetype
                                 (format " (%s)" mimetype))
                               (when human-duration
                                 (format " (%s)" human-duration))
                               (when human-size
                                 (format " (%s)" human-size))
                               "]")))
    (concat (propertize string
                        'action #'leman-room-download-file
                        'button t
                        'button-data event
                        'category t
                        'face 'button
                        'follow-link t
                        'help-echo mxc-url
                        'keymap button-map
                        'mouse-face 'highlight)
            (propertize " "
                        'display '(space :relative-height 1.5)))))

;;;;; Org format sending

;; Some of these declarations may need updating as Org changes.

(defvar org-export-with-toc)
(defvar org-export-with-broken-links)
(defvar org-export-with-section-numbers)
(defvar org-export-with-sub-superscripts)
(defvar org-html-inline-images)

(declare-function org-elleman-property "org-element")
(declare-function org-export-data "ox")
(declare-function org-export-get-caption "ox")
(declare-function org-export-get-ordinal "ox")
(declare-function org-export-get-reference "ox")
(declare-function org-export-read-attribute "ox")
(declare-function org-html--has-caption-p "ox-html")
(declare-function org-html--textarea-block "ox-html")
(declare-function org-html--translate "ox-html")
(declare-function org-html-export-as-html "ox-html")
(declare-function org-html-format-code "ox-html")

(defun leman-room-compose-org ()
  "Activate `org-mode' in current compose buffer.
Configures the buffer appropriately so that saving it will export
the Org buffer's contents."
  (interactive)
  (unless leman-room-compose-buffer
    (user-error "This command should be run in a compose buffer.  Use `leman-room-compose-message' first"))
  ;; Calling `org-mode' seems to wipe out local variables.
  (let ((room leman-room)
        (session leman-session)
        (thread-root-id leman-thread-root-id))
    (org-mode)
    (leman-room-init-compose-buffer room session thread-root-id))
  (setq-local leman-room-send-message-filter #'leman-room-send-org-filter))

(defun leman-room-send-org-filter (content room)
  "Return event CONTENT for ROOM having processed its Org content.
The CONTENT's body is exported with
`org-html-export-as-html' (with some adjustments for
compatibility), and the result is added to the CONTENT as
\"formatted_body\"."
  (require 'ox-html)
  ;; The CONTENT alist has string keys before being sent.
  (pcase-let* ((body (alist-get "body" content nil nil #'equal))
               (formatted-body
                (save-window-excursion
                  (with-temp-buffer
                    (insert (leman--format-body-mentions body room
                              :template "[[https://matrix.to/#/%s][%s]]"))
                    (cl-letf (((symbol-function 'org-html-src-block)
                               (symbol-function 'leman-room--org-html-src-block)))
                      (let ((org-export-with-toc nil)
                            (org-export-with-broken-links t)
                            (org-export-with-section-numbers nil)
                            (org-export-with-sub-superscripts nil)
                            (org-html-inline-images nil)
                            (display-buffer-alist (cons '("^\\*Org HTML Export\\*$"
                                                          . (display-buffer-no-window nil))
                                                        display-buffer-alist)))
                        (org-html-export-as-html nil nil nil 'body-only)))
                    (with-current-buffer "*Org HTML Export*"
                      (prog1 (string-trim (buffer-string))
                        (kill-buffer)))))))
    (setf (alist-get "formatted_body" content nil nil #'equal) formatted-body
          (alist-get "format" content nil nil #'equal) "org.matrix.custom.html")
    content))

(defun leman-room--org-html-src-block (src-block _contents info)
  "Transcode a SRC-BLOCK element from Org to HTML.
CONTENTS holds the contents of the item.  INFO is a plist holding
contextual information.

This is a copy of `org-html-src-block' that uses Riot
Web-compatible HTML output, using HTML like:

<pre><code class=\"language-python\">..."
  (if (org-export-read-attribute :attr_html src-block :textarea)
      (org-html--textarea-block src-block)
    (let ((lang (pcase (org-elleman-property :language src-block)
                  ;; Riot's syntax coloring doesn't support "elisp", but "lisp" works.
                  ("elisp" "lisp")
                  (else else)))
	  (code (org-html-format-code src-block info))
	  (label (let ((lbl (and (org-elleman-property :name src-block)
				 (org-export-get-reference src-block info))))
		   (if lbl (format " id=\"%s\"" lbl) ""))))
      (if (not lang) (format "<pre class=\"example\"%s>\n%s</pre>" label code)
	(format "<div class=\"org-src-container\">\n%s%s\n</div>"
		;; Build caption.
		(let ((caption (org-export-get-caption src-block)))
		  (if (not caption) ""
		    (let ((listing-number
			   (format
			    "<span class=\"listing-number\">%s </span>"
			    (format
			     (org-html--translate "Listing %d:" info)
			     (org-export-get-ordinal
			      src-block info nil #'org-html--has-caption-p)))))
		      (format "<label class=\"org-src-name\">%s%s</label>"
			      listing-number
			      (string-trim (org-export-data caption info))))))
		;; Contents.
		(format "<pre><code class=\"src language-%s\"%s>%s</code></pre>"
			lang label code))))))

;;;;; Completion

;; Completing member and room names.

(defun leman-room--complete-members-at-point ()
  "Complete member names and IDs at point.
Uses members in the current buffer's room.  For use in
`completion-at-point-functions'."
  (let ((beg (save-excursion
               (when (re-search-backward (rx (or bol bos blank)) nil t)
                 (skip-syntax-forward "-")
                 (point))))
        (end (point))
        (collection-fn (completion-table-dynamic
                        ;; The manual seems to show the FUN ignoring any
                        ;; arguments, but the `completion-table-dynamic' docstring
                        ;; seems to say that it should use the argument.
                        (lambda (_ignore)
                          (leman-room--member-names-and-ids)))))
    (when beg
      (list beg end collection-fn :exclusive 'no))))

(defun leman-room--complete-rooms-at-point ()
  "Complete room aliases and IDs at point.
For use in `completion-at-point-functions'."
  (let ((beg (save-excursion
               (when (re-search-backward (rx (or bol bos blank) (or "!" "#")) nil t)
                 (skip-syntax-forward "-")
                 (point))))
        (end (point))
        (collection-fn (completion-table-dynamic
                        ;; The manual seems to show the FUN ignoring any
                        ;; arguments, but the `completion-table-dynamic' docstring
                        ;; seems to say that it should use the argument.
                        (lambda (_ignore)
                          (leman-room--room-aliases-and-ids)))))
    (when beg
      (list beg end collection-fn :exclusive 'no))))

;; TODO: Use `cl-pushnew' in these two functions instead of `delete-dups'.

(defun leman-room--member-names-and-ids ()
  "Return a list of member names and IDs seen in current room.
If room's `members' table is filled, use it; otherwise, fetch
members list and return already-seen members instead.  For use in
`completion-at-point-functions'."
  ;; For now, we just collect a list of members from events we've seen.
  ;; TODO: In the future, we may maintain a per-room table of members, which
  ;; would be more suitable for completing names according to the spec.
  (pcase-let* ((room (if (minibufferp)
                         (buffer-local-value
                          'leman-room (window-buffer (minibuffer-selected-window)))
                       leman-room))
               (session (if (minibufferp)
                            (buffer-local-value
                             'leman-session (window-buffer (minibuffer-selected-window)))
                          leman-session))
               ((cl-struct leman-room members) room)
               (members (if (alist-get 'fetched-members-p (leman-room-local room))
                            (hash-table-values members)
                          ;; HACK: Members table empty: update list and use known events
                          ;; for now.
                          (leman-singly (alist-get 'getting-members-p (leman-room-local room))
                            (leman--get-joined-members room session
                              :then (lambda (_) (setf (alist-get 'getting-members-p (leman-room-local room)) nil))
                              :else (lambda (_) (setf (alist-get 'getting-members-p (leman-room-local room)) nil))))
                          (mapcar #'leman-event-sender
                                  (leman-room-timeline leman-room)))))
    (delete-dups
     (cl-loop for member in members
              collect (leman-user-id member)
              collect (leman--user-displayname-in room member)))))

(defun leman-room--room-aliases-and-ids ()
  "Return a list of room names and aliases seen in current session.
For use in `completion-at-point-functions'."
  (let* ((session (if (minibufferp)
                      (buffer-local-value
                       'leman-session (window-buffer (minibuffer-selected-window)))
                    leman-session)))
    (delete-dups
     (delq nil (cl-loop for room in (leman-session-rooms session)
                        collect (leman-room-id room)
                        collect (leman-room-canonical-alias room))))))

;;;;; Transient

(require 'transient)

(transient-define-prefix leman-room-transient ()
  "Transient for Leman Room buffers."
  [:pad-keys t
             ["Movement"
              ("TAB" "Next event" leman-room-goto-next)
              ("<backtab>" "Previous event" leman-room-goto-prev)
              ("SPC" "Scroll up and mark read" leman-room-scroll-up-mark-read)
              ("S-SPC" "Scroll down" leman-room-scroll-down-command)
              ("M-SPC" "Jump to fully-read marker" leman-room-goto-fully-read-marker)
              ("m" "Move read markers to point" leman-room-mark-read)]
             ["Switching"
              ("M-g M-l" "List rooms" leman-room-list)
              ("M-g M-r" "Switch to other room" leman-view-room)
              ("M-g M-m" "Switch to mentions buffer" leman-notify-switch-to-mentions-buffer)
              ("M-g M-n" "Switch to notifications buffer" leman-notify-switch-to-notifications-buffer)
              ("q" "Quit window" quit-window)]]
  [:pad-keys t
             ["Messages"
              ("c" "Composition format" leman-room-set-composition-format
               :description (lambda ()
                              (concat "Composition format: "
                                      (propertize (car (cl-rassoc leman-room-send-message-filter
                                                                  (list (cons "Plain-text" nil)
                                                                        (cons "Org-mode" 'leman-room-send-org-filter))
                                                                  :test #'equal))
                                                  'face 'transient-value))))
              ("RET" "Write message" leman-room-dispatch-new-message)
              ("M-RET" "Write message (alternative)" leman-room-dispatch-new-message-alt)
              ("S-<return>" "Write reply" leman-room-dispatch-reply-to-message)
              ("<insert>" "Edit message" leman-room-dispatch-edit-message)
              ("C-k" "Delete message" leman-room-delete-message)
              ("s r" "Send reaction" leman-room-send-reaction)
              ("s q" "Quote message" leman-room-quote-message)
              ("s e" "Send emote" leman-room-send-emote)
              ("s f" "Send file" leman-room-send-file)
              ("s i" "Send image" leman-room-send-image)
              ("D" "Download event media" leman-room-download-file)
              ("w" "Copy message link" leman-room-copy-message-link)
              ("W" "Copy message ID" leman-room-copy-event-id)]
             ["Users"
              ("u RET" "Send direct message" leman-send-direct-message)
              ("u i" "Invite user" leman-invite-user)
              ("u I" "Ignore user" leman-ignore-user)]]
  [:pad-keys t
             ["Room"
              ("M-s o" "Occur search in room" leman-room-occur)
              ("r d" "Describe room" leman-describe-room)
              ("r m" "List members" leman-list-members)
              ("r t" "Set topic" leman-room-set-topic)
              ("r f" "Set message format" leman-room-set-message-format)
              ("r N" "Override name" leman-room-override-name
               :description (lambda ()
                              (format "Name override: %s"
                                      (if-let* ((event (alist-get "org.matrix.msc3015.m.room.name.override"
                                                                  (leman-room-account-data leman-room) nil nil #'equal))
                                                (name (map-nested-elt event '(content name))))
                                          (propertize name 'face 'transient-value)
                                        (propertize "none" 'face 'transient-inactive-value)))))
              ("r n" "Set notification state" leman-room-set-notification-state
               :description (lambda ()
                              (let ((state (leman-room-notification-state leman-room leman-session)))
                                (format "Notifications (%s|%s|%s|%s|%s)"
                                        (propertize "default"
                                                    'face (pcase state
                                                            (`nil 'transient-value)
                                                            (_ 'transient-inactive-value)))
                                        (propertize "all-loud"
                                                    'face (pcase state
                                                            ('all-loud 'transient-value)
                                                            (_ 'transient-inactive-value)))
                                        (propertize "all"
                                                    'face (pcase state
                                                            ('all 'transient-value)
                                                            (_ 'transient-inactive-value)))
                                        (propertize "mentions"
                                                    'face (pcase state
                                                            ('mentions-and-keywords 'transient-value)
                                                            (_ 'transient-inactive-value)))
                                        (propertize "none"
                                                    'face (pcase state
                                                            ('none 'transient-value)
                                                            (_ 'transient-inactive-value)))))))
              ("r T" "Tag/untag room" leman-tag-room
               :description (lambda ()
                              (format "Tag/untag room (%s|%s)"
                                      (propertize "Fav"
                                                  'face (if (leman--room-tagged-p "m.favourite" leman-room)
                                                            'transient-value 'transient-inactive-value))
                                      (propertize "Low-prio"
                                                  'face (if (leman--room-tagged-p "m.lowpriority" leman-room)
                                                            'transient-value 'transient-inactive-value)))))]
             ["Room membership"
              ("R c" "Create room" leman-create-room)
              ("R j" "Join room" leman-join-room)
              ("R l" "Leave room" leman-leave-room)
              ("R F" "Forget room" leman-forget-room)
              ("R n" "Set nick" leman-room-set-display-name
               :description (lambda ()
                              (format "Set nick (%s)"
                                      (propertize (leman--user-displayname-in
                                                   leman-room (gethash (leman-user-id (leman-session-user leman-session))
                                                                       leman-users))
                                                  'face 'transient-value))))
              ("R s" "Toggle spaces" leman-room-toggle-space
               :description (lambda ()
                              (format "Toggle spaces (%s)"
                                      (if-let ((spaces (leman--room-spaces leman-room leman-session)))
                                          (string-join
                                           (mapcar (lambda (space)
                                                     (propertize (leman-room-display-name space)
                                                                 'face 'transient-value))
                                                   spaces)
                                           ", ")
                                        (propertize "none" 'face 'transient-inactive-value)))))]]
  ["Other"
   ("v" "View event" leman-room-view-event)
   ("g" "Sync new messages" leman-room-sync
    :if (lambda ()
          (interactive)
          (or (not leman-auto-sync)
              (not (map-elt leman-syncs leman-session)))))])

;;;; Browsing URLs, EWW

(defun leman-room-browse-mxc (mxc)
  ;; TODO: If prefix arg, prompt for destination and download to file.
  "Browse MXC URL on current `leman-session'."
  ;; For authenticated media, we have to provide our own version of `eww-retrieve'.
  (let ((session leman-session))
    (cl-letf (((symbol-function 'eww-retrieve)
               (lambda (mxc callback cbargs)
                 (leman--media-request mxc session
                   :as (lambda ()
                         ;; EWW wants to parse the headers itself, so widen and decode them.
                         (widen)
                         (decode-coding-region (point-min) (point) 'utf-8)
                         ;; HACK: This STATUS argument to `eww-render' is bogus.
                         (apply callback 'status cbargs))))))
      (eww-browse-url mxc))))

;;;; Downloading media/files

;; We load `eww' to define this variable on-demand.
(defvar eww-download-directory)

(defun leman-room-download-file (event destination)
  "Download EVENT's file to DESTINATION.
If DESTINATION is a directory, use the file's default name;
otherwise, download to the filename.  Interactively, download to
`eww-download-directory'; with prefix, prompt for destination."
  (interactive (progn
                 (require 'eww)
                 (list (leman-room--event-at (point))
                       (if current-prefix-arg
                           (expand-file-name
                            (read-file-name
                             "Download to: "
                             (cl-typecase eww-download-directory
                               (string eww-download-directory)
                               (function (funcall eww-download-directory)))))
                         (expand-file-name
                          (cl-typecase eww-download-directory
                            (string eww-download-directory)
                            (function (funcall eww-download-directory))))))))
  (pcase-let* (((cl-struct leman-event
                           (content (map ('filename event-filename) ('url plain-url)
                                         ('file encrypted-file) body)))
                event)
               ;; For encrypted attachments, the mxc:// URI of the
               ;; ciphertext lives inside the "file" object.
               (mxc-url (or plain-url (map-elt encrypted-file 'url)))
               (started-at (current-time))
               (filename (if (not event-filename)
                             body
                           (if (equal body event-filename)
                               body
                             event-filename)))
               ;; The remote sender controls the attachment's filename:
               ;; keep only its base name so a crafted name can't write
               ;; outside DESTINATION (blank, ".", or ".." becomes
               ;; "download").
               (filename (cond ((member filename '("" "." "..")) "download")
                               (filename (directory-file-name
                                          (file-name-nondirectory filename)))
                               (t filename))))
    (when (file-directory-p destination)
      (unless (file-exists-p destination)
        (make-directory destination 'parents))
      (setf destination (file-name-concat destination filename)))
    (unless (file-writable-p destination)
      ;; FIXME: Pressing "C-u" before clicking a download link doesn't work.
      (user-error "Destination path not writable: %S (Call with prefix to prompt for filename)"
                  destination))
    (when (file-exists-p destination)
      (user-error "File already exists: %S (Call with prefix to prompt for filename)" destination))
    ;; TODO: For bonus points, provide a way to cancel a download (otherwise the user
    ;; would have to use `list-processes' and find the right one to delete), and to see
    ;; progress (perhaps borrowing some of the relevant code in hyperdrive.el).
    (let ((download-file (if encrypted-file
                             (make-temp-file "leman-download-")
                           destination)))
      (leman--media-request mxc-url leman-session :authenticatedp t
        :as `(file ,download-file)
        :then (lambda (&rest _)
                (when encrypted-file
                  ;; Verify and decrypt the downloaded ciphertext
                  ;; (hash first), then remove it.
                  (unwind-protect
                      (leman-room--decrypt-download-file
                       encrypted-file download-file destination)
                    (ignore-errors (delete-file download-file))))
                (let* ((file-size (file-attribute-size
                                   (file-attributes destination)))
                       (duration (float-time (time-subtract (current-time) started-at)))
                       (speed (file-size-human-readable (/ file-size duration))))
                  (message "File downloaded: %S (%s in %s at %s/sec) "
                           destination (file-size-human-readable file-size)
                           (format-seconds "%h:%m:%s%z seconds" duration)
                           speed)))
        :else (lambda (plz-error)
                (ignore-errors (delete-file download-file))
                (leman-api-error plz-error)))
      (message "Downloading to %S..." destination))))

(defun leman-room--decrypt-download-file (encrypted-file input output)
  "Decrypt the downloaded ciphertext at INPUT to OUTPUT.
ENCRYPTED-FILE is the event content's \"file\" object.  The
ciphertext's hash is verified with the agent before decrypting
(the hash is of the ciphertext, as included in the event)."
  (let ((agent (leman-session-e2ee leman-session)))
    (unless agent
      (user-error "No E2EE agent running to decrypt the downloaded file; see M-x leman-e2ee-status"))
    (leman-e2ee-decrypt-file agent input output
                             (map-nested-elt encrypted-file '(key k))
                             (map-elt encrypted-file 'iv)
                             (map-nested-elt encrypted-file '(hashes sha256)))))

;;;; Footer

(provide 'leman-room)

;;; leman-room.el ends here
