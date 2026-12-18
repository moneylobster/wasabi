;;; wasabi-chat.el --- Chat buffer for wasabi  -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
;; URL: https://github.com/xenodium/wasabi

;; This file is not part of GNU Emacs.

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; wasabi-chat provides the chat buffer functionality for wasabi,
;; handling the display and interaction with individual WhatsApp
;; conversations.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'browse-url)
(require 'map)
(require 'parse-time)
(require 'seq)
(require 'text-property-search)
(require 'wasabi-icon)

(declare-function wasabi--add-action-to-text "wasabi")
(declare-function wasabi--make-action-keymap "wasabi")
(declare-function wasabi--buffer "wasabi")
(declare-function wasabi--face-height-pixels "wasabi")
(declare-function wasabi--header-graphical-p "wasabi")
(declare-function wasabi--log "wasabi")
(declare-function wasabi--contacts-table "wasabi")
(declare-function wasabi--write-data-file "wasabi")
(declare-function wasabi--send-chat-history-request "wasabi")
(declare-function wasabi--send-response-timestamp "wasabi")
(declare-function wasabi--parse-scheduled-time "wasabi")
(declare-function wasabi--schedule-message "wasabi")
(declare-function wasabi--cancel-scheduled-message "wasabi")
(declare-function wasabi--scheduled-for-chat "wasabi")
(defvar wasabi-video-player-function)
(declare-function wasabi--send-chat-send-text-request "wasabi")
(declare-function wasabi--send-chat-send-image-request "wasabi")
(declare-function wasabi--send-chat-markread-request "wasabi")
(defvar wasabi-send-read-receipts)
(declare-function wasabi--send-download-image-request "wasabi")
(declare-function wasabi--send-download-video-request "wasabi")
(declare-function wasabi--canonical-jid "wasabi")
(declare-function wasabi--contact-display-name "wasabi")
(declare-function wasabi--date-label "wasabi")
(declare-function wasabi--group-jid-p "wasabi")
(declare-function wasabi--jid-identifier "wasabi")
(declare-function wasabi--jid-string "wasabi")
(declare-function wasabi--jid-variants "wasabi")
(declare-function wasabi--learn-from-message-info "wasabi")
(declare-function wasabi--parse-timestamp "wasabi")
(declare-function wasabi--push-name "wasabi")
(declare-function wasabi--normalize-jid "wasabi")
(declare-function wasabi--remember-chat-time "wasabi")
(declare-function wasabi--reparse-chat-index "wasabi")
(declare-function wasabi--send-chat-index-request "wasabi")
(declare-function wasabi--save-jid-aliases "wasabi")
(declare-function wasabi--save-jid-aliases-soon "wasabi")
(declare-function wasabi--same-chat-p "wasabi")
(declare-function wasabi--timestamp-older-p "wasabi")
(declare-function wasabi-data-dir "wasabi")

(cl-defun wasabi-chat--make-chat (&key chat-jid contact-name max-sender-width messages)
  "Create a chat alist with CHAT-JID, CONTACT-NAME, MAX-SENDER-WIDTH, and MESSAGES."
  (list (cons :chat-jid chat-jid)
        (cons :contact-name contact-name)
        (cons :max-sender-width (or max-sender-width 0))
        (cons :messages (or messages nil))))

(defvar-local wasabi-chat--chat (wasabi-chat--make-chat)
  "Alist containing chat information for this buffer.
Keys:
  :chat-jid - The chat JID
  :contact-name - The contact name
  :max-sender-width - Maximum sender name width for alignment")

(defvar-local wasabi-chat--prompt-marker nil
  "Marker for the start of the prompt.")

(defvar-local wasabi-chat--input-start-marker nil
  "Marker for the start of user input.")

(defvar-local wasabi-chat--render-pending nil
  "Older messages still to be prepended, newest first.")

(defvar-local wasabi-chat--render-anchor nil
  "Marker before the already-rendered messages older chunks go above.")

(defvar-local wasabi-chat--render-latest-own-id nil
  "The latest message we sent, as of the render being drawn.")

(defvar-local wasabi-chat--render-timer nil
  "Timer drawing the rest of this buffer's messages, if any.")

(defun wasabi-chat--update-chat (key value)
  "Update KEY in wasabi-chat--chat with VALUE, preserving other keys."
  (setq wasabi-chat--chat
        (cons (cons key value)
              (assq-delete-all key wasabi-chat--chat))))

(defcustom wasabi-chat-animate-stickers 10
  "Seconds to play an animated sticker for, or nil to keep them still.

Each plays when its chat opens, or when it arrives, and then holds
still: a short burst rather than a chat full of animation playing all
the while.  Toggle it with `wasabi-chat-toggle-sticker-animation'."
  :type '(choice (const :tag "Still" nil)
                 (number :tag "Seconds"))
  :group 'wasabi)

(defcustom wasabi-chat-sticker-size 90
  "Maximum width and height, in pixels, of stickers shown in a chat.

Stickers are the message rather than an attachment to it, so they
render larger than image and video thumbnails do.  Press RET on one to
open it at full size."
  :type 'natnum
  :group 'wasabi)

(defcustom wasabi-chat-render-chunk-size 100
  "How many messages to draw before letting Emacs handle input.

A chat can hold a thousand messages, each with a thumbnail to decode,
and drawing them all in one go froze Emacs until it was done.  Drawing
a chunk at a time leaves it answering while the rest are drawn."
  :type 'natnum
  :group 'wasabi)

(defvar-keymap wasabi-chat-mode-map
  :doc "Keymap for `wasabi-chat-mode'."
  "q" #'wasabi-chat-quit
  "r" #'wasabi-chat-reply-or-insert
  "C-c C-r" #'wasabi-chat-reply
  "C-c C-k" #'wasabi-chat-cancel-reply
  "n" #'wasabi-chat-next-message
  "p" #'wasabi-chat-previous-message
  "g" #'wasabi-chat-refresh
  "RET" #'wasabi-chat-send-input
  "C-c C-t" #'wasabi-chat-send-timed
  "C-c C-x" #'wasabi-chat-cancel-timed
  "C-c C-a" #'wasabi-chat-attach
  "C-a" #'wasabi-chat-beginning-of-line
  "TAB" #'wasabi-chat-next-actionable
  "S-TAB" #'wasabi-chat-previous-actionable
  "<tab>" #'wasabi-chat-next-actionable
  "<backtab>" #'wasabi-chat-previous-actionable)

;; Parsing functions - convert protocol structures to internal format

(defconst wasabi-chat--wrappers
  '(associatedChildMessage botInvokeMessage ephemeralMessage viewOnceMessage
    viewOnceMessageV2 viewOnceMessageV2Extension documentWithCaptionMessage)
  "Message types that carry another message, under their `message' key.
A photo in an album arrives as an associatedChildMessage, for one.")

(defun wasabi-chat--unwrap (p-message)
  "Return the message protocol P-MESSAGE carries, or P-MESSAGE itself."
  (let ((inner (seq-some (lambda (wrapper)
                           (map-nested-elt p-message (list wrapper 'message)))
                         wasabi-chat--wrappers)))
    (if (consp inner)
        (wasabi-chat--unwrap inner)
      p-message)))

(defun wasabi-chat--message-type (p-message)
  "Return the name of protocol P-MESSAGE's type, as a symbol, or nil.
That is its first key that is not bookkeeping riding along with it."
  (seq-find (lambda (key)
              (not (memq key '(messageContextInfo senderKeyDistributionMessage))))
            (map-keys p-message)))

(defun wasabi-chat--silent-p (p-message)
  "Return non-nil when protocol P-MESSAGE is no message to show.
Bookkeeping, like a change of disappearing-message timer or a group's
encryption keys going round.  Edits and deletions are taken out before
this is asked."
  (memq (wasabi-chat--message-type (wasabi-chat--unwrap p-message))
        '(nil protocolMessage)))

(defvar wasabi-chat--p-data-cache nil
  "When non-nil, a hash table of protocol messages to parsed data_json.
Bound around one `wasabi-chat--parse-messages' pass, so a row's JSON is
parsed once and shared by reactions, changes, receipts and replies.")

(defun wasabi-chat--parse-data-json (data-json)
  "Parse DATA-JSON into an alist, or return nil when there is none."
  (when (and (stringp data-json) (not (string-empty-p data-json)))
    (ignore-errors
      (json-parse-string data-json :object-type 'alist
                         :null-object nil :false-object nil))))

(defun wasabi-chat--p-data (p-message)
  "Return P-MESSAGE's parsed data_json, or nil.
Within `wasabi-chat--parse-messages' the result is cached, so the same
row is not parsed again for reactions, changes, receipts or replies."
  (if wasabi-chat--p-data-cache
      (let ((cached (gethash p-message wasabi-chat--p-data-cache 'missing)))
        (if (eq cached 'missing)
            (let ((data (wasabi-chat--parse-data-json
                         (map-elt p-message 'data_json))))
              (puthash p-message data wasabi-chat--p-data-cache)
              data)
          cached))
    (wasabi-chat--parse-data-json (map-elt p-message 'data_json))))

(defun wasabi-chat--map-link (location)
  "Return a map link for the protocol LOCATION, or nil without one."
  (let ((latitude (map-elt location 'degreesLatitude))
        (longitude (map-elt location 'degreesLongitude)))
    (when (and (numberp latitude) (numberp longitude)
               (not (and (zerop latitude) (zerop longitude))))
      (format "https://maps.google.com/?q=%s,%s" latitude longitude))))

(defun wasabi-chat--label (p-message)
  "Return a line or two describing protocol P-MESSAGE's less common types.
Text, images, video, documents, audio and stickers are not among them.
A type not known here at all is named, so it can be told apart."
  (let* ((type (wasabi-chat--message-type p-message))
         (body (map-elt p-message type))
         (text (lambda (value) (and (stringp value) (not (string-empty-p value)) value)))
         (labelled (lambda (label &optional detail)
                     (if-let ((detail (funcall text detail)))
                         (format "[%s: %s]" label detail)
                       (format "[%s]" label))))
         (plural (lambda (count noun)
                   (format "%d %s%s" count noun (if (= count 1) "" "s")))))
    (pcase type
      ('albumMessage
       (let ((images (or (map-elt body 'expectedImageCount) 0))
             (videos (or (map-elt body 'expectedVideoCount) 0)))
         (funcall labelled "album"
                  (string-join (delq nil (list (and (> images 0) (funcall plural images "photo"))
                                               (and (> videos 0) (funcall plural videos "video"))))
                               ", "))))
      ('contactMessage (funcall labelled "contact" (map-elt body 'displayName)))
      ('contactsArrayMessage
       (funcall labelled "contacts"
                (string-join (delq nil (mapcar (lambda (contact)
                                                 (funcall text (map-elt contact 'displayName)))
                                               (map-elt body 'contacts)))
                             ", ")))
      ((or 'locationMessage 'liveLocationMessage)
       (string-join (delq nil (list (funcall labelled
                                             (if (eq type 'liveLocationMessage)
                                                 "live location"
                                               "location")
                                             (or (funcall text (map-elt body 'name))
                                                 (funcall text (map-elt body 'address))))
                                    (wasabi-chat--map-link body)))
                    " "))
      ((or 'pollCreationMessage 'pollCreationMessageV2 'pollCreationMessageV3)
       (concat (funcall labelled "poll" (map-elt body 'name))
               (mapconcat (lambda (option) (concat "\n• " (map-elt option 'optionName)))
                          (map-elt body 'options) "")))
      ((or 'pollUpdateMessage 'pollUpdateMessageV2) "[poll vote]")
      ('eventMessage
       (concat (funcall labelled (if (map-elt body 'isCanceled) "cancelled event" "event")
                        (map-elt body 'name))
               (when-let ((start (wasabi--parse-timestamp (map-elt body 'startTime))))
                 (format-time-string " %b %-d, %H:%M" start))))
      ('groupInviteMessage
       (concat (funcall labelled "group invite" (map-elt body 'groupName))
               (when-let ((caption (funcall text (map-elt body 'caption))))
                 (concat "\n" caption))))
      ('stickerPackMessage (funcall labelled "sticker pack" (map-elt body 'name)))
      ;; A scheduled message reaches us early as an encrypted placeholder;
      ;; once its reveal key arrives it is replaced by the real message
      ;; under the same ID.
      ('conditionalRevealMessage "[scheduled message]")
      ('templateMessage
       (funcall labelled "business message"
                (or (map-nested-elt body '(hydratedTemplate hydratedContentText))
                    (map-nested-elt body '(Format HydratedFourRowTemplate hydratedContentText)))))
      ('interactiveMessage
       (funcall labelled "business message" (map-nested-elt body '(body text))))
      ;; Text that came with none, as a quote wuzapi kept no text for.
      ((or 'nil 'conversation 'extendedTextMessage) "[message]")
      (_ (format "[%s]" type)))))

(defun wasabi-chat--thumbnail-display (label thumbnail &rest args)
  "Return LABEL with THUMBNAIL drawn, or LABEL alone if it cannot be.
ARGS are passed to `wasabi-chat--create-rounded-image'."
  (condition-case err
      (propertize label 'display
                  (apply #'wasabi-chat--create-rounded-image
                         :image-data (base64-decode-string thumbnail)
                         :image-type 'jpeg
                         :max-width 50
                         :max-height 50
                         :corner-radius 6
                         :padding-top 5
                         :padding-bottom 5
                         args))
    (error
     (wasabi--log "Couldn't render %s thumbnail: %s"
                  (downcase label) (error-message-string err))
     (copy-sequence label))))

(defun wasabi-chat--parse-content (p-message)
  "Parse displayable content from protocol P-MESSAGE structure.
Returns string like \"Hello\" or \"[image]\"."
  (setq p-message (wasabi-chat--unwrap p-message))
  (cond
   ((map-elt p-message 'conversation)
    (map-elt p-message 'conversation))
   ((map-elt p-message 'extendedTextMessage)
    (map-nested-elt p-message '(extendedTextMessage text)))
   ((map-elt p-message 'imageMessage)
    (wasabi--log "Image message arrived")
    (let* ((thumbnail (map-nested-elt p-message '(imageMessage JPEGThumbnail)))
           (image-text (if thumbnail
                           (wasabi-chat--thumbnail-display "[image]" thumbnail)
                         (copy-sequence "[image]"))))
      ;; Store metadata as text properties
      (add-text-properties 0 (length image-text)
                           `(image-url ,(map-nested-elt p-message '(imageMessage URL))
                                       image-direct-path ,(map-nested-elt p-message '(imageMessage directPath))
                                       image-media-key ,(map-nested-elt p-message '(imageMessage mediaKey))
                                       image-mimetype ,(map-nested-elt p-message '(imageMessage mimetype))
                                       image-file-enc-sha256 ,(map-nested-elt p-message '(imageMessage fileEncSHA256))
                                       image-file-sha256 ,(map-nested-elt p-message '(imageMessage fileSHA256))
                                       image-file-length ,(map-nested-elt p-message '(imageMessage fileLength))
                                       image-width ,(map-nested-elt p-message '(imageMessage width))
                                       image-height ,(map-nested-elt p-message '(imageMessage height))
                                       image-thumbnail ,thumbnail)
                           image-text)
      ;; Add action to view image on RET
      (setq image-text (wasabi--add-action-to-text
                        image-text
                        (lambda ()
                          (interactive)
                          (wasabi-chat-view-image-at-point))))
      (concat image-text
              (when-let ((caption (map-nested-elt p-message '(imageMessage caption))))
                (concat "\n" caption)))))
   ((map-elt p-message 'videoMessage)
    (wasabi--log "Video message arrived")
    (let* ((thumbnail (map-nested-elt p-message '(videoMessage JPEGThumbnail)))
           (video-text (if thumbnail
                           (wasabi-chat--thumbnail-display
                            "[video]" thumbnail :is-video t)
                         (copy-sequence "[video]"))))
      ;; Store metadata as text properties
      (add-text-properties 0 (length video-text)
                           `(video-url ,(map-nested-elt p-message '(videoMessage URL))
                                       video-direct-path ,(map-nested-elt p-message '(videoMessage directPath))
                                       video-media-key ,(map-nested-elt p-message '(videoMessage mediaKey))
                                       video-mimetype ,(map-nested-elt p-message '(videoMessage mimetype))
                                       video-file-enc-sha256 ,(map-nested-elt p-message '(videoMessage fileEncSHA256))
                                       video-file-sha256 ,(map-nested-elt p-message '(videoMessage fileSHA256))
                                       video-file-length ,(map-nested-elt p-message '(videoMessage fileLength))
                                       video-seconds ,(map-nested-elt p-message '(videoMessage seconds))
                                       video-width ,(map-nested-elt p-message '(videoMessage width))
                                       video-height ,(map-nested-elt p-message '(videoMessage height)))
                           video-text)
      ;; Add action to play video on RET
      (setq video-text (wasabi--add-action-to-text
                        video-text
                        (lambda ()
                          (interactive)
                          (wasabi-chat-play-video-at-point))))
      (concat video-text
              (when-let ((caption (map-nested-elt p-message '(videoMessage caption))))
                (concat "\n" caption)))))
   ((map-elt p-message 'documentMessage) "[document]")
   ((map-elt p-message 'audioMessage) "[audio]")
   ((map-elt p-message 'stickerMessage)
    (wasabi--log "Sticker message arrived")
    (let* ((file-sha256 (map-nested-elt p-message '(stickerMessage fileSHA256)))
           (mimetype (map-nested-elt p-message '(stickerMessage mimetype)))
           ;; Unlike an image or a video, a sticker message carries no
           ;; thumbnail at all, so the only way to show one is to have
           ;; fetched it.  `wasabi-chat--load-stickers' fetches the rest
           ;; once the chat is on screen.
           (preview (wasabi-chat--sticker-image
                     (wasabi-chat--sticker-cache-file file-sha256 mimetype)))
           (sticker-text (if preview
                             (propertize "[sticker]" 'display preview)
                           ;; A fresh string: properties are added to it
                           ;; below, and a literal would be shared by every
                           ;; sticker still to be fetched.
                           (copy-sequence "[sticker]"))))
      ;; Store metadata as text properties
      (add-text-properties 0 (length sticker-text)
                           `(sticker-url ,(map-nested-elt p-message '(stickerMessage URL))
                                         sticker-direct-path ,(map-nested-elt p-message '(stickerMessage directPath))
                                         sticker-media-key ,(map-nested-elt p-message '(stickerMessage mediaKey))
                                         sticker-mimetype ,(map-nested-elt p-message '(stickerMessage mimetype))
                                         sticker-file-enc-sha256 ,(map-nested-elt p-message '(stickerMessage fileEncSHA256))
                                         sticker-file-sha256 ,(map-nested-elt p-message '(stickerMessage fileSHA256))
                                         sticker-file-length ,(map-nested-elt p-message '(stickerMessage fileLength))
                                         sticker-width ,(map-nested-elt p-message '(stickerMessage width))
                                         sticker-height ,(map-nested-elt p-message '(stickerMessage height)))
                           sticker-text)
      ;; Add action to view the sticker on RET
      (wasabi--add-action-to-text
       sticker-text
       (lambda ()
         (interactive)
         (wasabi-chat-view-sticker-at-point)))))
   ((map-elt p-message 'reactionMessage)
    ;; (message "[reaction]\n\n%s" p-message)
    "[reaction]")
   (t (wasabi-chat--label p-message))))

(defun wasabi-chat--mention-context (p-message)
  "Return P-MESSAGE's contextInfo, or nil."
  (let* ((message (wasabi-chat--unwrap p-message))
         (type (wasabi-chat--message-type message)))
    (and type
         (map-nested-elt message (list type 'contextInfo)))))

(defun wasabi-chat--mention-pairs (p-message contacts)
  "Return TOKEN . NAME replacements for P-MESSAGE's mentions.
TOKEN is what WhatsApp wrote in the text, NAME what to show instead.
CONTACTS resolves each mentioned JID."
  (let ((pairs '()))
    (dolist (jid (append (map-nested-elt (wasabi-chat--mention-context p-message)
                                         '(mentionedJID))
                         nil))
      (when-let ((jid (wasabi--jid-string jid)))
        (let ((name (or (wasabi--contact-display-name jid contacts)
                        (wasabi--jid-identifier jid))))
          (dolist (variant (seq-uniq (cons jid (wasabi--jid-variants jid))))
            (when-let ((id (wasabi--jid-identifier variant)))
              (push (cons (concat "@" id) (concat "@" name)) pairs))
            (when-let ((full (wasabi--normalize-jid variant)))
              (push (cons (concat "@" full) (concat "@" name)) pairs))))))
    (seq-uniq pairs (lambda (a b) (equal (car a) (car b))))))

(defun wasabi-chat--mention-names (text p-message contacts)
  "Return TEXT with P-MESSAGE's @mentions replaced by display names.
TEXT is the already parsed message content; CONTACTS resolves JIDs."
  (let ((pairs (wasabi-chat--mention-pairs p-message contacts)))
    (when pairs
      (dolist (pair (sort pairs (lambda (a b)
                                  (> (length (car a)) (length (car b))))))
        (setq text (replace-regexp-in-string
                    (concat (regexp-quote (car pair)) "\\_>")
                    (cdr pair) text t t))))
    text))

(cl-defun wasabi-chat--parse-sender-name (p-data p-sender-jid &key contacts contact-name)
  "Parse sender name from P-DATA and P-SENDER-JID.
CONTACTS is the internal contacts alist for name resolution.
CONTACT-NAME is an optional fallback name."
  (or (when (map-nested-elt p-data '(Info IsFromMe))
        "Me")
      ;; Resolved across every known JID variant: contacts are keyed by
      ;; whichever addressing WhatsApp stored, not necessarily the
      ;; sender's.
      (wasabi--contact-display-name p-sender-jid contacts)
      (wasabi--push-name (map-nested-elt p-data '(Info PushName)))
      ;; The chat's own name only names the sender one to one.  In a
      ;; group it is the group's name, not a participant's.
      (and contact-name
           (not (string-empty-p contact-name))
           (not (wasabi--group-jid-p (map-nested-elt p-data '(Info Chat))))
           contact-name)
      (wasabi--jid-identifier p-sender-jid)
      "Unknown"))

(cl-defun wasabi-chat--parse-message (p-message &key chat-jid contact-name contacts reactions)
  "Parse a protocol message (from database) into internal display format.
Returns alist with :sender-name, :timestamp, :time, :content,
:message-id, and :reactions.
Returns nil for reaction messages (they're handled separately).
CONTACTS should be internal contacts alist for sender name resolution.
REACTIONS is a hash table of message-id -> list of reactions."
  (let* ((p-data (wasabi-chat--p-data p-message))
         (timestamp (map-elt p-message 'timestamp))
         (msg-id (map-elt p-message 'message_id)))
    (if p-data
        ;; Parse from data_json (preferred - has full info)
        (progn
          ;; Stored history carries the same Info as a live event, so use
          ;; it to learn LID/phone-number pairings for chats we have not
          ;; seen a message in yet.
          (wasabi--learn-from-message-info (map-elt p-data 'Info))
          ;; Skip reaction messages - they're already in reactions - and
          ;; bookkeeping that is no message at all.
          (let ((p-message (wasabi-chat--unwrap (map-elt p-data 'Message))))
          (unless (or (map-elt p-message 'reactionMessage)
                      (wasabi-chat--silent-p p-message))
            (let* ((p-timestamp (map-nested-elt p-data '(Info Timestamp)))
                   (time (wasabi--parse-timestamp p-timestamp))
                   (p-sender-jid (map-nested-elt p-data '(Info Sender)))
                   (p-sender-name (wasabi-chat--parse-sender-name p-data p-sender-jid
                                                                  :contacts contacts
                                                                  :contact-name contact-name))
                   (content (wasabi-chat--mention-names
                             (wasabi-chat--parse-content p-message)
                             p-message
                             contacts)))
              (if (and msg-id reactions (map-elt reactions msg-id))
                  `((:message-id . ,msg-id)
                    (:sender-name . ,p-sender-name)
                    (:timestamp . ,p-timestamp)
                    (:time . ,time)
                    (:content . ,content)
                    (:reactions . ,(reverse (map-elt reactions msg-id))))
                `((:message-id . ,msg-id)
                  (:sender-name . ,p-sender-name)
                  (:timestamp . ,p-timestamp)
                  (:time . ,time)
                  (:content . ,content)))))))
      ;; Fallback: parse from basic fields (outgoing messages without data_json)
      (let* ((is-from-me (string= (map-elt p-message 'sender_jid) "me"))
             (sender-name (if is-from-me "Me" (or contact-name chat-jid)))
             (time (wasabi--parse-timestamp timestamp))
             (content (wasabi-chat--stored-content p-message))
             (reactions (when (and msg-id reactions)
                          (map-elt reactions msg-id))))
        (if reactions
            `((:message-id . ,msg-id)
              (:sender-name . ,sender-name)
              (:timestamp . ,timestamp)
              (:time . ,time)
              (:content . ,content)
              (:reactions . ,(reverse reactions)))
          `((:message-id . ,msg-id)
            (:sender-name . ,sender-name)
            (:timestamp . ,timestamp)
            (:time . ,time)
            (:content . ,content)))))))

(cl-defun wasabi-chat--parse-notification (&key p-message p-info contact-name chat-jid contacts)
  "Parse protocol notification P-MESSAGE and P-INFO into internal format.
CONTACT-NAME is the chat's display name, CHAT-JID its JID, and CONTACTS
the internal contacts alist used to resolve the sender.
Returns alist with :sender-name, :timestamp, :time and :content.
For reaction messages, also includes :is-reaction, :target-id and :emoji.
Returns nil for bookkeeping that is no message; see `wasabi-chat--silent-p'."
  (unless (wasabi-chat--silent-p p-message)
  (let* ((p-message (wasabi-chat--unwrap p-message))
         (is-from-me (map-elt p-info 'IsFromMe))
         (sender-jid (map-elt p-info 'Sender))
         (timestamp (map-elt p-info 'Timestamp))
         (push-name (map-elt p-info 'PushName))
         (is-group (or (map-elt p-info 'IsGroup)
                       (wasabi--group-jid-p chat-jid)))
         (sender-name
          (or (when is-from-me "Me")
              ;; Resolved across every known JID variant: a sender can be
              ;; addressed differently to the contact we have stored.
              (wasabi--contact-display-name sender-jid contacts)
              (wasabi--push-name push-name)
              ;; The chat's own name only names the sender one to one.  In
              ;; a group it is the group's name, not a participant's.
              (and (not is-group) contact-name)
              (wasabi--jid-identifier sender-jid)
              (wasabi--jid-string chat-jid))))
    (if-let ((reaction-msg (map-elt p-message 'reactionMessage)))
        ;; This is a reaction
        `((:is-reaction . t)
          (:target-id . ,(map-nested-elt reaction-msg '(key ID)))
          (:emoji . ,(map-elt reaction-msg 'text))
          (:sender-name . ,sender-name))
      ;; Regular message
      `((:sender-name . ,sender-name)
        (:timestamp . ,timestamp)
        (:time . ,(wasabi--parse-timestamp timestamp))
        (:content . ,(wasabi-chat--mention-names
                      (wasabi-chat--parse-content p-message)
                      p-message
                      contacts))
        (:message-id . ,(map-elt p-info 'ID))
        (:from-me . ,(and is-from-me t))
        (:sender-jid . ,(wasabi--jid-string sender-jid))
        (:chat-jid . ,(or (wasabi--jid-string (map-elt p-info 'Chat)) chat-jid))
        (:quote . ,(wasabi-chat--quote p-message)))))))

(defun wasabi-chat--receipt-fields (p-message chat-jid)
  "Return what a read receipt for the stored P-MESSAGE needs to know.
That is whether we sent it, who did, and the chat it is filed under,
falling back to CHAT-JID."
  (let ((info (map-elt (wasabi-chat--p-data p-message) 'Info)))
    (list (cons :from-me (if info
                             (and (map-elt info 'IsFromMe) t)
                           (equal (map-elt p-message 'sender_jid) "me")))
          (cons :sender-jid (or (map-elt info 'Sender)
                                (map-elt p-message 'sender_jid)))
          (cons :chat-jid (or (map-elt info 'Chat)
                              (map-elt p-message 'chat_jid)
                              chat-jid)))))

(defvar wasabi-chat--read-receipts-sent (make-hash-table :test 'equal)
  "Message IDs a read receipt has gone out for this session.")

(defconst wasabi-chat--read-receipts-max 50
  "How many of a chat's latest incoming messages to mark read at once.
Enough to cover what arrived while away without sending WhatsApp a
receipt for a chat's entire history the first time it is opened.")

(defun wasabi-chat--pending-receipts (messages)
  "Group the incoming MESSAGES still owed a read receipt.

Takes the latest `wasabi-chat--read-receipts-max' of them and returns
a list of (CHAT SENDER . IDS), one per request: in a group each sender
needs their own, and in a one-to-one chat SENDER is nil."
  (let* ((pending (seq-filter
                   (lambda (message)
                     (and (not (map-elt message :from-me))
                          (map-elt message :message-id)
                          (map-elt message :chat-jid)
                          (not (gethash (map-elt message :message-id)
                                        wasabi-chat--read-receipts-sent))))
                   messages))
         (latest (last pending wasabi-chat--read-receipts-max))
         (groups '()))
    (dolist (message latest)
      (let* ((chat (map-elt message :chat-jid))
             (sender (when (string-suffix-p "@g.us" chat)
                       (map-elt message :sender-jid)))
             (key (cons chat sender))
             (group (assoc key groups)))
        (if group
            (setcdr group (append (cdr group) (list (map-elt message :message-id))))
          (push (cons key (list (map-elt message :message-id))) groups))))
    (mapcar (lambda (group)
              (cons (car (car group)) (cons (cdr (car group)) (cdr group))))
            (nreverse groups))))

(defun wasabi-chat--send-read-receipts ()
  "Tell senders this chat's messages have been read, if we are to.

Called on opening a chat and on sending to it.  A receipt that fails to
go out is tried again next time rather than forgotten."
  (when (and wasabi-send-read-receipts
             (derived-mode-p 'wasabi-chat-mode)
             (get-buffer "*Wasabi*"))
    (let ((requests (wasabi-chat--pending-receipts
                     (map-elt wasabi-chat--chat :messages))))
      (when requests
        (with-current-buffer (wasabi--buffer)
          (dolist (request requests)
            (let ((ids (cddr request)))
              (wasabi--send-chat-markread-request
               :chat (car request)
               :sender (cadr request)
               :ids ids
               :on-success (lambda (_response)
                             (dolist (id ids)
                               (puthash id t wasabi-chat--read-receipts-sent)))))))))))

;;; Replies

(defvar wasabi--own-jid)
(defvar wasabi--state)

(defvar wasabi-chat--own-jids '()
  "JIDs seen on our own messages, which may differ from `wasabi--own-jid'.
WhatsApp addresses us by phone number or by linked identity depending
on the chat, and history is the only place to learn the latter.")

(defun wasabi-chat--strip-device (jid)
  "Return JID without its device suffix."
  (when (and (stringp jid) (not (string-empty-p jid)))
    (replace-regexp-in-string ":[0-9]+@" "@" jid)))

(defun wasabi-chat--jid-user (jid)
  "Return the user part of JID."
  (when (and (stringp jid) (string-match "\\`\\([^@:]+\\)" jid))
    (match-string 1 jid)))

(defun wasabi-chat--own-jid-p (jid)
  "Return non-nil when JID is one of ours."
  (when-let ((user (wasabi-chat--jid-user jid)))
    (seq-some (lambda (own)
                (or (equal (wasabi-chat--jid-user own) user)
                    ;; Ours under the other addressing, once paired.
                    (wasabi--same-chat-p own jid)))
              (delq nil (cons wasabi--own-jid wasabi-chat--own-jids)))))

(defun wasabi-chat--jid-display-name (jid)
  "Return a name for JID from the contact list, or its number."
  (when-let ((jid (wasabi-chat--strip-device jid)))
    (let* ((buffer (get-buffer "*Wasabi*"))
           (state (and buffer (buffer-local-value 'wasabi--state buffer))))
      ;; Across the JID's other addressing, and learned push names.
      (or (wasabi--contact-display-name jid (map-elt state :contacts))
          (wasabi-chat--jid-user jid)))))

(defun wasabi-chat--summarize (p-message)
  "Return a one-line summary of protocol P-MESSAGE, for a quote."
  (let* ((p-message (wasabi-chat--unwrap p-message))
         (labelled (lambda (label text)
                     (if (and (stringp text) (not (string-empty-p text)))
                         (concat label " " text)
                       label)))
         (conversation (map-elt p-message 'conversation))
         (summary
          (cond
           ((and (stringp conversation) (not (string-empty-p conversation)))
            conversation)
           ((map-nested-elt p-message '(extendedTextMessage text)))
           ((map-elt p-message 'imageMessage)
            (funcall labelled "[image]"
                     (map-nested-elt p-message '(imageMessage caption))))
           ((map-elt p-message 'videoMessage)
            (funcall labelled "[video]"
                     (map-nested-elt p-message '(videoMessage caption))))
           ((map-elt p-message 'stickerMessage) "[sticker]")
           ((map-elt p-message 'audioMessage) "[audio]")
           ((map-elt p-message 'documentMessage)
            (funcall labelled "[document]"
                     (or (map-nested-elt p-message '(documentMessage title))
                         (map-nested-elt p-message '(documentMessage fileName)))))
           (t (wasabi-chat--label p-message)))))
    (truncate-string-to-width (replace-regexp-in-string "[\n\r]+" " " summary)
                              80 nil nil "…")))

(defun wasabi-chat--quote (p-message)
  "Return what protocol P-MESSAGE replies to, or nil if it is no reply.
An alist of :id, the quoted message's ID, :participant, who wrote it,
and :text, a summary of it."
  (let ((p-message (wasabi-chat--unwrap p-message)))
    (seq-some (lambda (entry)
                (let* ((value (cdr entry))
                       (context (and (consp value) (map-elt value 'contextInfo)))
                       (id (and (consp context) (map-elt context 'stanzaID))))
                  (when (and (stringp id) (not (string-empty-p id)))
                    (list (cons :id id)
                          (cons :participant (map-elt context 'participant))
                          (cons :text (wasabi-chat--summarize
                                       (map-elt context 'quotedMessage)))))))
              (and (consp p-message) p-message))))

;; Replies sent from here lose their quote on the way into wuzapi's
;; history, which stores only their text, so the quote is kept here.

(defvar wasabi-chat--sent-quotes nil
  "Hash table of message ID to the quote a reply sent from here carried.")

(defun wasabi-chat--sent-quotes-file ()
  "Return the file keeping the quotes of replies sent from here."
  (expand-file-name "sent-quotes.eld" (wasabi-data-dir)))

(defun wasabi-chat--sent-quotes ()
  "Return the sent quotes table, loading it from disk the first time."
  (unless wasabi-chat--sent-quotes
    (setq wasabi-chat--sent-quotes (make-hash-table :test 'equal))
    (ignore-errors
      (when (file-exists-p (wasabi-chat--sent-quotes-file))
        (dolist (entry (with-temp-buffer
                         (insert-file-contents (wasabi-chat--sent-quotes-file))
                         (read (current-buffer))))
          (puthash (car entry) (cdr entry) wasabi-chat--sent-quotes)))))
  wasabi-chat--sent-quotes)

(defun wasabi-chat--remember-sent-quote (message-id quoted)
  "Remember that the reply sent as MESSAGE-ID carried the quote QUOTED."
  (when (and (stringp message-id) (not (string-empty-p message-id)) quoted)
    (puthash message-id quoted (wasabi-chat--sent-quotes))
    (let ((entries '()))
      (maphash (lambda (id quoted) (push (cons id quoted) entries))
               wasabi-chat--sent-quotes)
      (wasabi--write-data-file
       (wasabi-chat--sent-quotes-file)
       (lambda ()
         (let ((print-length nil) (print-level nil))
           (prin1 entries (current-buffer))))))))

(defun wasabi-chat--reply-fields (p-message)
  "Return what replying to, or quoting, stored P-MESSAGE needs.
That is :from-me, :sender-jid and, when it is itself a reply, :quote."
  (let* ((p-data (wasabi-chat--p-data p-message))
         (info (map-elt p-data 'Info))
         (from-me (if info
                      (and (map-elt info 'IsFromMe) t)
                    (equal (map-elt p-message 'sender_jid) "me")))
         (sender (wasabi-chat--strip-device (map-elt info 'Sender))))
    (when (and from-me sender (not (member sender wasabi-chat--own-jids)))
      (push sender wasabi-chat--own-jids))
    (list (cons :from-me from-me)
          (cons :sender-jid (or sender
                                (unless from-me (map-elt p-message 'sender_jid))))
          (cons :quote (if p-data
                           (wasabi-chat--quote (map-elt p-data 'Message))
                         (gethash (map-elt p-message 'message_id)
                                  (wasabi-chat--sent-quotes)))))))

(defun wasabi-chat--quote-author (quote-info)
  "Return who wrote the message the quote QUOTE-INFO refers to."
  (let ((quoted-message (seq-find (lambda (message)
                                    (equal (map-elt message :message-id)
                                           (map-elt quote-info :id)))
                                  (map-elt wasabi-chat--chat :messages))))
    (cond
     (quoted-message
      (let ((name (map-elt quoted-message :sender-name)))
        (if (equal name "Me") "You" name)))
     ((wasabi-chat--own-jid-p (map-elt quote-info :participant)) "You")
     ((wasabi-chat--jid-display-name (map-elt quote-info :participant)))
     (t "Someone"))))

(defun wasabi-chat--render-quote (quote-info)
  "Return the line showing the quote QUOTE-INFO, above the reply that carries it.
RET on it goes to the quoted message."
  (let ((id (map-elt quote-info :id)))
    (wasabi--add-action-to-text
     (propertize (concat "│ " (wasabi-chat--quote-author quote-info) ": "
                         (or (map-elt quote-info :text) ""))
                 'face 'font-lock-comment-face
                 'wasabi-quoted-id id)
     (lambda ()
       (interactive)
       (wasabi-chat-goto-quoted id)))))

(defun wasabi-chat-goto-quoted (id)
  "Go to the message with ID, which a reply quotes."
  (let ((match (save-excursion
                 (goto-char (point-min))
                 (text-property-search-forward 'wasabi-message-id id #'equal))))
    (if (not match)
        (message "That message is not loaded")
      (goto-char (prop-match-beginning match))
      (beginning-of-line)
      (pulse-momentary-highlight-one-line (point)))))

(defun wasabi-chat--message-at-point ()
  "Return the message point is on, or the latest one from the prompt."
  (save-excursion
    (unless (get-text-property (point) 'wasabi-sender)
      (text-property-search-backward 'wasabi-sender t t))
    (when (get-text-property (point) 'wasabi-sender)
      (let ((id (get-text-property (point) 'wasabi-message-id)))
        (when id
          (seq-find (lambda (message) (equal (map-elt message :message-id) id))
                    (map-elt wasabi-chat--chat :messages)))))))

(defun wasabi-chat--reply-participant (message)
  "Return the JID of whoever sent MESSAGE, as a reply must name them."
  (let ((sender (map-elt message :sender-jid)))
    (if (map-elt message :from-me)
        (or wasabi--own-jid
            (car wasabi-chat--own-jids)
            (and sender (not (equal sender "me")) sender))
      (wasabi-chat--strip-device sender))))

(defun wasabi-chat--message-summary (message)
  "Return a one-line summary of internal MESSAGE's content."
  (truncate-string-to-width
   (replace-regexp-in-string "[\n\r]+" " "
                             (substring-no-properties (or (map-elt message :content) "")))
   80 nil nil "…"))

(defun wasabi-chat-reply ()
  "Reply to the message at point, or to the latest one from the prompt.
The next message sent goes out as the reply.  Cancel with
\\<wasabi-chat-mode-map>\\[wasabi-chat-cancel-reply]."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (user-error "Not in a chat buffer"))
  (let ((message (wasabi-chat--message-at-point)))
    (unless message
      (user-error "No message here to reply to"))
    (unless (wasabi-chat--reply-participant message)
      (user-error "Can't tell who sent that message, so can't reply to it"))
    (wasabi-chat--update-chat :reply-to message)
    (goto-char (point-max))
    (wasabi-chat--update-header-line)
    (message "Replying to %s" (wasabi-chat--message-summary message))))

(defun wasabi-chat-reply-or-insert ()
  "Reply to the message at point, or insert the key in the input area."
  (interactive)
  (if (wasabi-chat--in-input-area-p)
      (self-insert-command 1)
    (wasabi-chat-reply)))

(defun wasabi-chat-cancel-reply ()
  "Stop replying: the next message goes out as a plain message."
  (interactive)
  (wasabi-chat--update-chat :reply-to nil)
  (wasabi-chat--update-header-line)
  (message "Not replying"))

(cl-defun wasabi-chat--parse-reactions (p-messages &key contacts)
  "Parse reactions from P-MESSAGES into message-id -> reactions.
Each reaction is an alist with :emoji and :sender keys.
CONTACTS is used to resolve sender names."
  (let ((reactions (make-hash-table :test 'equal))
        (found '()))
    (dolist (p-msg (append p-messages nil))
      (when-let* ((p-data (wasabi-chat--p-data p-msg))
                  (reaction (map-elt (wasabi-chat--unwrap
                                      (map-elt p-data 'Message))
                                     'reactionMessage))
                  (p-target-id (map-nested-elt reaction '(key ID)))
                  (p-sender-jid (map-nested-elt p-data '(Info Sender)))
                  (p-sender-name (wasabi-chat--parse-sender-name p-data p-sender-jid
                                                                 :contacts contacts)))
        (push (list (map-nested-elt p-data '(Info Timestamp))
                    p-target-id
                    (map-elt reaction 'text)
                    p-sender-name)
              found)))
    ;; Oldest first, as they were made: each person has one reaction to a
    ;; message, so a later one replaces theirs, and an empty one takes it
    ;; back.  Kept newest first, as the callers expect.
    (dolist (reaction (sort found (lambda (a b)
                                    (wasabi--timestamp-older-p (car a) (car b)))))
      (pcase-let ((`(,_time ,target ,emoji ,sender) reaction))
        (map-put! reactions target
                  (wasabi-chat--react (map-elt reactions target) emoji sender t))))
    reactions))

(defun wasabi-chat--react (reactions emoji sender &optional newest-first)
  "Return REACTIONS with SENDER's reaction now EMOJI.
It replaces any SENDER had; an empty EMOJI takes theirs back.  REACTIONS
are in the order they were made, or NEWEST-FIRST."
  (let ((others (seq-remove (lambda (reaction)
                              (equal (map-elt reaction :sender) sender))
                            reactions))
        (new (when (and (stringp emoji) (not (string-empty-p emoji)))
               (list (list (cons :emoji emoji) (cons :sender sender))))))
    (if newest-first
        (append new others)
      (append others new))))

(defun wasabi-chat--message-time (message)
  "Return MESSAGE's parsed time, or nil.
Parsed messages carry it in :time; fall back to :timestamp for a
message built by hand."
  (if (assq :time message)
      (cdr (assq :time message))
    (wasabi--parse-timestamp (map-elt message :timestamp))))

(defun wasabi-chat--message-older-p (a b)
  "Return non-nil when internal message A precedes B.
Unreadable times sort first, as `wasabi--timestamp-older-p' does."
  (let ((ta (wasabi-chat--message-time a))
        (tb (wasabi-chat--message-time b)))
    (cond ((and ta tb) (time-less-p ta tb))
          (tb t)
          (t nil))))

(cl-defun wasabi-chat--parse-messages (p-messages &key chat-jid contact-name contacts)
  "Parse array of protocol messages into list of internal display messages.
Returns list of message alists, sorted by timestamp (oldest first).
Messages with reactions will have a :reactions field."
  (let* (;; One hash table for the whole batch: looking up a name in the
         ;; contacts alist used to scan every contact for every message.
         (contacts (wasabi--contacts-table contacts))
         (wasabi-chat--p-data-cache (make-hash-table :test 'eq))
         (reactions (wasabi-chat--parse-reactions p-messages :contacts contacts))
         (parsed (delq nil
                       (mapcar (lambda (p-msg)
                                 (condition-case err
                                     (if-let ((change (wasabi-chat--stored-change p-msg)))
                                         ;; Not a message: a note against one.
                                         (progn (wasabi-chat--record-change change) nil)
                                       (when-let ((message
                                                   (wasabi-chat--parse-message p-msg
                                                                               :chat-jid chat-jid
                                                                               :contact-name contact-name
                                                                               :contacts contacts
                                                                               :reactions reactions)))
                                         (append message
                                                 (wasabi-chat--receipt-fields p-msg chat-jid)
                                                 (wasabi-chat--reply-fields p-msg))))
                                   (error
                                    (wasabi--log "Skipping malformed message %s: %s"
                                                 (map-elt p-msg 'message_id)
                                                 (error-message-string err))
                                    nil)))
                               (append p-messages nil)))))
    ;; Parsing learns JID pairings from each message's Info; persist
    ;; whatever this batch turned up, in one go, once the burst of
    ;; histories WhatsApp is sending has stopped.
    (wasabi--save-jid-aliases-soon)
    (wasabi-chat--save-changes)
    (wasabi-chat--attach-changes
     (sort parsed #'wasabi-chat--message-older-p))))

;;; Edits and deletions

(defface wasabi-chat-day-heading
  '((t :inherit (shadow bold)))
  "Face for the heading over each day's messages in a chat."
  :group 'wasabi)

(defface wasabi-chat-deleted
  '((t :inherit error :slant italic :weight normal))
  "Face for the note that a message has been deleted."
  :group 'wasabi)

(defface wasabi-chat-edited
  '((t :inherit font-lock-doc-face :slant italic))
  "Face for the note of how a message was edited."
  :group 'wasabi)

(defvar wasabi-chat--changes nil
  "Hash table of message ID to the edits and deletion it has seen.
Each value is an alist of :deleted, the time, and :edits, a list of
\(TIME . TEXT).  Kept on disk: wuzapi stores deletions, but never
edits.")

(defvar wasabi-chat--changes-dirty nil
  "Non-nil when `wasabi-chat--changes' has yet to be written to disk.")

(defun wasabi-chat--changes-file ()
  "Return the file keeping the edits and deletions seen."
  (expand-file-name "message-changes.eld" (wasabi-data-dir)))

(defun wasabi-chat--changes ()
  "Return the table of changes, loading it from disk the first time."
  (unless wasabi-chat--changes
    (setq wasabi-chat--changes (make-hash-table :test 'equal))
    (ignore-errors
      (when (file-exists-p (wasabi-chat--changes-file))
        (dolist (entry (with-temp-buffer
                         (insert-file-contents (wasabi-chat--changes-file))
                         (read (current-buffer))))
          (puthash (car entry) (cdr entry) wasabi-chat--changes)))))
  wasabi-chat--changes)

(defun wasabi-chat--save-changes ()
  "Write the table of changes to disk, if anything is new."
  (when wasabi-chat--changes-dirty
    (let ((entries '()))
      (maphash (lambda (id changes) (push (cons id changes) entries))
               (wasabi-chat--changes))
      (when (wasabi--write-data-file
             (wasabi-chat--changes-file)
             (lambda ()
               (let ((print-length nil) (print-level nil))
                 (prin1 entries (current-buffer)))))
        (setq wasabi-chat--changes-dirty nil)))))

(defun wasabi-chat--edit-text (p-message)
  "Return the text of protocol P-MESSAGE, what an edit changed it to."
  (setq p-message (wasabi-chat--unwrap p-message))
  (let ((conversation (map-elt p-message 'conversation)))
    (cond
     ((and (stringp conversation) (not (string-empty-p conversation)))
      conversation)
     ((map-nested-elt p-message '(extendedTextMessage text)))
     ((map-nested-elt p-message '(imageMessage caption)))
     ((map-nested-elt p-message '(videoMessage caption)))
     (t "…"))))

(defun wasabi-chat--change (p-message p-info)
  "Return how protocol P-MESSAGE changes an earlier message, or nil.

An alist of :target, the ID of the message it changes, :kind, either
`deleted' or `edited', :time, from P-INFO, and for an edit :text."
  (when-let* ((p-message (wasabi-chat--unwrap p-message))
              (protocol (map-elt p-message 'protocolMessage))
              ((consp protocol))
              (target (map-nested-elt protocol '(key ID)))
              ((stringp target))
              ((not (string-empty-p target))))
    (let ((type (map-elt protocol 'type))
          (time (map-elt p-info 'Timestamp)))
      ;; The type arrives as its number or its name, depending on who
      ;; marshalled it.
      (cond
       ((member type '(0 "REVOKE"))
        (list (cons :target target) (cons :kind 'deleted) (cons :time time)))
       ((member type '(14 "MESSAGE_EDIT"))
        (list (cons :target target) (cons :kind 'edited) (cons :time time)
              (cons :text (wasabi-chat--edit-text
                           (map-elt protocol 'editedMessage)))))))))

(defun wasabi-chat--stored-change (p-message)
  "Return how stored P-MESSAGE changes an earlier message, or nil.
wuzapi stores a deletion as a row of its own, of type \"delete\", with
the deleted message's ID as its text."
  (let ((p-data (wasabi-chat--p-data p-message)))
    (or (and p-data
             (wasabi-chat--change (map-elt p-data 'Message) (map-elt p-data 'Info)))
        (when (equal (map-elt p-message 'message_type) "delete")
          (let ((target (map-elt p-message 'text_content)))
            (when (and (stringp target) (not (string-empty-p target)))
              (list (cons :target target)
                    (cons :kind 'deleted)
                    (cons :time (map-elt p-message 'timestamp)))))))))

(defun wasabi-chat--record-change (change)
  "Record CHANGE against the message it changes."
  (let* ((table (wasabi-chat--changes))
         (target (map-elt change :target))
         (before (gethash target table))
         (after (copy-alist before)))
    (pcase (map-elt change :kind)
      ('deleted
       (unless (assq :deleted after)
         (push (cons :deleted (map-elt change :time)) after)))
      ('edited
       (let ((edit (cons (map-elt change :time) (map-elt change :text)))
             (edits (cdr (assq :edits after))))
         (unless (member edit edits)
           (setq after (cons (cons :edits
                                   (sort (append edits (list edit))
                                         (lambda (a b)
                                           (string< (format "%s" (car a))
                                                    (format "%s" (car b))))))
                             (assq-delete-all :edits after)))))))
    (unless (equal before after)
      (puthash target after table)
      (setq wasabi-chat--changes-dirty t))))

(defun wasabi-chat--attach-changes (messages)
  "Return MESSAGES, each carrying the changes recorded against it."
  (let ((table (wasabi-chat--changes)))
    (mapcar (lambda (message)
              (if-let ((changes (and (map-elt message :message-id)
                                     (gethash (map-elt message :message-id) table))))
                  (cons (cons :changes changes)
                        (assq-delete-all :changes (copy-alist message)))
                message))
            messages)))

(defun wasabi-chat--change-time (time sent-at)
  "Return TIME for an annotation: the hour, or the date too when it is
not the day the message was SENT-AT."
  (when-let ((parsed (and (stringp time)
                          (ignore-errors (parse-iso8601-time-string time)))))
    (let ((sent (and (stringp sent-at)
                     (ignore-errors (parse-iso8601-time-string sent-at)))))
      (format-time-string (if (and sent
                                   (equal (format-time-string "%F" sent)
                                          (format-time-string "%F" parsed)))
                              "%H:%M"
                            "%b %-d %H:%M")
                          parsed))))

(defun wasabi-chat--render-changes (changes sent-at)
  "Return the annotations for CHANGES to a message SENT-AT.

\(DELETED) after it, and a line of (EDITED TIME: TEXT) under it for each
edit.  Marked with `wasabi-annotation', and set in their own faces, to
tell them from the message itself."
  (concat
   (when (assq :deleted changes)
     (concat " " (propertize "(DELETED)"
                             'face 'wasabi-chat-deleted
                             'wasabi-annotation t)))
   (mapconcat (lambda (edit)
                (let ((time (wasabi-chat--change-time (car edit) sent-at)))
                  (concat "\n"
                          (propertize (if time
                                          (format "(EDITED %s: %s)" time (cdr edit))
                                        (format "(EDITED: %s)" (cdr edit)))
                                      'face 'wasabi-chat-edited
                                      'wasabi-annotation t))))
              (cdr (assq :edits changes))
              "")))

(defun wasabi-chat--apply-change (target-id)
  "Show the changes recorded against TARGET-ID, if this chat has it."
  (let ((messages (map-elt wasabi-chat--chat :messages)))
    (when-let ((index (seq-position messages target-id
                                    (lambda (message id)
                                      (equal (map-elt message :message-id) id)))))
      (let ((updated (car (wasabi-chat--attach-changes (list (nth index messages))))))
        (wasabi-chat--update-chat :messages
                                  (append (seq-take messages index)
                                          (list updated)
                                          (seq-drop messages (1+ index))))
        (wasabi-chat--rerender-message updated)))))

(cl-defun wasabi-chat--render
    (message &key (latest-own-id (wasabi-chat--latest-own-id
                                  (map-elt wasabi-chat--chat :messages))))
  "Render internal MESSAGE as it sits in this chat.
LATEST-OWN-ID is the ID of the last message we sent in it, the only one
to say whether it was read; given, it saves looking it up again."
  (wasabi-chat--render-message
   :sender-name (map-elt message :sender-name)
   :timestamp (map-elt message :timestamp)
   :time (map-elt message :time)
   :content (map-elt message :content)
   :max-sender-width (map-elt wasabi-chat--chat :max-sender-width)
   :reactions (map-elt message :reactions)
   :message-id (map-elt message :message-id)
   :quote (map-elt message :quote)
   :changes (map-elt message :changes)
   :receipt (when (and latest-own-id
                       (equal (map-elt message :message-id) latest-own-id))
              (wasabi-chat--render-receipt message))))

;;; Receipts for what we sent

(defvar wasabi-show-read-receipts)

(defface wasabi-chat-receipt
  '((t :inherit shadow :slant italic))
  "Face for the line saying whether your latest message was read."
  :group 'wasabi)

(defvar wasabi-chat--receipts nil
  "Hash table of message ID to the receipts it has had.
Each value is an alist of :seen, when one last arrived, and :readers,
an alist of reader JID to :name, :delivered and :read times.  Kept on
disk: wuzapi passes receipts on but never stores them.")

(defvar wasabi-chat--receipts-dirty nil
  "Non-nil when `wasabi-chat--receipts' has yet to be written to disk.")

(defvar wasabi-chat--receipts-save-timer nil
  "Timer to write the receipts once a burst of them is over.")

(defconst wasabi-chat--receipts-kept 2000
  "How many messages' receipts to keep on disk, the most recent.
Only each chat's latest message shows them, so older ones are no loss.")

(defun wasabi-chat--receipts-file ()
  "Return the file keeping the receipts seen."
  (expand-file-name "message-receipts.eld" (wasabi-data-dir)))

(defun wasabi-chat--receipts ()
  "Return the table of receipts, loading it from disk the first time."
  (unless wasabi-chat--receipts
    (setq wasabi-chat--receipts (make-hash-table :test 'equal))
    (ignore-errors
      (when (file-exists-p (wasabi-chat--receipts-file))
        (dolist (entry (with-temp-buffer
                         (insert-file-contents (wasabi-chat--receipts-file))
                         (read (current-buffer))))
          (puthash (car entry) (cdr entry) wasabi-chat--receipts)))))
  wasabi-chat--receipts)

(defun wasabi-chat--save-receipts ()
  "Write the most recent receipts to disk, if anything is new."
  (setq wasabi-chat--receipts-save-timer nil)
  (when wasabi-chat--receipts-dirty
    (let ((entries '()))
      (maphash (lambda (id receipts) (push (cons id receipts) entries))
               wasabi-chat--receipts)
      (setq entries (seq-take (sort entries
                                    (lambda (a b)
                                      (> (or (map-elt (cdr a) :seen) 0)
                                         (or (map-elt (cdr b) :seen) 0))))
                              wasabi-chat--receipts-kept))
      (when (wasabi--write-data-file
             (wasabi-chat--receipts-file)
             (lambda ()
               (let ((print-length nil) (print-level nil))
                 (prin1 entries (current-buffer)))))
        ;; Keep memory in step with the capped file.
        (let ((kept (make-hash-table :test 'equal)))
          (dolist (entry entries)
            (puthash (car entry) (cdr entry) kept))
          (setq wasabi-chat--receipts kept
                wasabi-chat--receipts-dirty nil))))))

(defun wasabi-chat--true-p (value)
  "Return non-nil when JSON VALUE is true, however false was decoded."
  (and value (not (memq value '(:false :json-false)))))

(defun wasabi-chat--receipt (event state contacts)
  "Return what the receipt EVENT, of STATE, says, or nil.

An alist of :chat, :reader, :name, :ids, :kind, `read' or `delivered',
and :time.  Only others' receipts for what we sent count: those from our
own other devices, ReadSelf among them, say what we read.  CONTACTS
name the reader."
  (let ((kind (pcase state ("Read" 'read) ("Delivered" 'delivered)))
        (ids (seq-filter #'stringp (append (map-elt event 'MessageIDs) nil)))
        (reader (wasabi--normalize-jid (wasabi--jid-string (map-elt event 'Sender))))
        (time (wasabi--parse-timestamp (map-elt event 'Timestamp))))
    (when (and kind ids reader
               (not (wasabi-chat--true-p (map-elt event 'IsFromMe))))
      (list (cons :chat (wasabi--jid-string (map-elt event 'Chat)))
            (cons :reader reader)
            (cons :name (or (wasabi--contact-display-name reader contacts)
                            (wasabi--jid-identifier reader)))
            (cons :ids ids)
            (cons :kind kind)
            (cons :time (format-time-string "%Y-%m-%dT%H:%M:%S%z" time))))))

(defun wasabi-chat--record-receipt (receipt)
  "Record RECEIPT against each message it is for.
Each reader's first delivery and first read are kept; a later receipt
of the same kind changes nothing."
  (let ((table (wasabi-chat--receipts))
        (reader (map-elt receipt :reader))
        (kind (if (eq (map-elt receipt :kind) 'read) :read :delivered)))
    (dolist (id (map-elt receipt :ids))
      (let* ((readers (copy-tree (map-elt (gethash id table) :readers)))
             (seen (map-elt readers reader)))
        (unless (map-elt seen kind)
          (setf (alist-get reader readers nil nil #'equal)
                (append (list (cons kind (map-elt receipt :time))
                              (cons :name (map-elt receipt :name)))
                        (assq-delete-all :name (assq-delete-all kind seen))))
          (puthash id (list (cons :seen (float-time)) (cons :readers readers))
                   table)
          (setq wasabi-chat--receipts-dirty t))))
    (when (and wasabi-chat--receipts-dirty
               (not wasabi-chat--receipts-save-timer))
      (setq wasabi-chat--receipts-save-timer
            (run-with-idle-timer 2 nil #'wasabi-chat--save-receipts)))))

(defun wasabi-chat--latest-own-id (messages)
  "Return the ID of the last of MESSAGES that we sent, or nil."
  (seq-some (lambda (message)
              (and (map-elt message :from-me) (map-elt message :message-id)))
            (reverse messages)))

(defun wasabi-chat--render-receipt (message)
  "Return the line saying whether MESSAGE was read, or nil if unknown.

One to one: when it was read, or else delivered.  In a group: by how
many, with who and when on hover."
  (when-let* ((wasabi-show-read-receipts)
              (id (map-elt message :message-id))
              (readers (map-elt (gethash id (wasabi-chat--receipts)) :readers)))
    (let* ((sent-at (map-elt message :timestamp))
           (group (wasabi--group-jid-p (map-elt wasabi-chat--chat :chat-jid)))
           (read (seq-filter (lambda (reader) (map-elt (cdr reader) :read)) readers))
           (delivered (seq-filter (lambda (reader)
                                    (and (map-elt (cdr reader) :delivered)
                                         (not (map-elt (cdr reader) :read))))
                                  readers))
           (earliest (lambda (key)
                       (car (sort (delq nil (mapcar (lambda (reader)
                                                      (map-elt (cdr reader) key))
                                                    readers))
                                  #'wasabi--timestamp-older-p))))
           (time (lambda (stamp) (or (wasabi-chat--change-time stamp sent-at) "")))
           (list-of (lambda (heading who key)
                      (when who
                        (concat heading
                                (mapconcat (lambda (reader)
                                             (format "\n  %s  %s"
                                                     (map-elt (cdr reader) :name)
                                                     (funcall time (map-elt (cdr reader) key))))
                                           ;; In the order they got to it.
                                           (sort (copy-sequence who)
                                                 (lambda (a b)
                                                   (wasabi--timestamp-older-p
                                                    (map-elt (cdr a) key)
                                                    (map-elt (cdr b) key))))
                                           "")))))
           (text (cond ((and read group) (format "Read by %d" (length read)))
                       (read (string-trim (concat "Read " (funcall time (funcall earliest :read)))))
                       ((not delivered) nil)
                       (group (format "Delivered to %d" (length delivered)))
                       (t (string-trim (concat "Delivered "
                                               (funcall time (funcall earliest :delivered))))))))
      (when text
        (propertize text
                    'face 'wasabi-chat-receipt
                    'wasabi-annotation t
                    'help-echo (if group
                                   (string-join (delq nil (list (funcall list-of "Read by:" read :read)
                                                                (funcall list-of "Delivered to:" delivered :delivered)))
                                                "\n")
                                 (string-join
                                  (delq nil
                                        (list (when-let ((at (funcall earliest :delivered)))
                                                (concat "Delivered " (funcall time at)))
                                              (when-let ((at (funcall earliest :read)))
                                                (concat "Read " (funcall time at)))))
                                  "\n")))))))

(defun wasabi-chat--rerender-id (id)
  "Draw the message with ID again in place, if this chat has it."
  (when-let ((message (and id
                           (seq-find (lambda (message)
                                       (equal (map-elt message :message-id) id))
                                     (map-elt wasabi-chat--chat :messages)))))
    (wasabi-chat--rerender-message message)))

(defun wasabi-chat--redraw-latest-own ()
  "Draw our latest message in this chat again, with its receipt line."
  (wasabi-chat--rerender-id
   (wasabi-chat--latest-own-id (map-elt wasabi-chat--chat :messages))))

(defun wasabi-chat--apply-receipt (receipt)
  "Show RECEIPT in this chat, if it is for our latest message here."
  (let ((latest (wasabi-chat--latest-own-id (map-elt wasabi-chat--chat :messages))))
    (when (member latest (map-elt receipt :ids))
      (wasabi-chat--rerender-id latest))))

(defun wasabi-chat--rerender-message (message)
  "Draw MESSAGE again in place, keeping the rest of the chat as it is.
Unlike a refresh, this leaves whatever is being typed alone."
  (let ((inhibit-read-only t)
        (id (map-elt message :message-id)))
    ;; A message still waiting to be drawn has no place in the buffer yet,
    ;; so update its queued copy and let the render draw it later.
    (when id
      (dolist (pending wasabi-chat--render-pending)
        (when (equal (map-elt pending :message-id) id)
          (setcar pending message))))
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward 'wasabi-message-id id #'equal))
                  (sender-start (prop-match-beginning match)))
        (goto-char sender-start)
        (beginning-of-line)
        (let* ((start (point))
               (after-sender (next-single-property-change sender-start 'wasabi-sender))
               (next-sender (when after-sender
                              (next-single-property-change after-sender 'wasabi-sender)))
               ;; Up to the next message's line, or the prompt, taking in
               ;; the blank line each message ends with.
               (end (if next-sender
                        (save-excursion
                          (goto-char next-sender)
                          (line-beginning-position))
                      (or wasabi-chat--prompt-marker (point-max))))
               ;; Short of the next day's heading, which is not this
               ;; message's to redraw.
               (heading (and after-sender
                             (text-property-any after-sender end
                                                'wasabi-day-heading t)))
               (end (if heading
                        (save-excursion
                          (goto-char heading)
                          (line-beginning-position))
                      end)))
          (delete-region start end)
          (goto-char start)
          (insert (wasabi-chat--render message))
          (put-text-property start (point) 'read-only t))))))

(defun wasabi-chat--calculate-max-sender-width (messages)
  "Calculate maximum sender name width from internal MESSAGES for alignment."
  (if (null messages)
      0
    (apply #'max
           (mapcar (lambda (msg)
                     (string-width (map-elt msg :sender-name)))
                   messages))))

;; UI functions

(defun wasabi-chat--has-actionable-items-p ()
  "Return non-nil if buffer contains at least one actionable item."
  (save-excursion
    (goto-char (point-min))
    (let ((pos (next-single-property-change (point) 'keymap)))
      (and pos (get-text-property pos 'keymap)))))

(defun wasabi-chat--get-binding-string (command)
  "Get the key binding string for COMMAND, or nil if not bound."
  (when-let ((keys (where-is-internal command wasabi-chat-mode-map)))
    (propertize (key-description (car keys)) 'face 'help-key-binding)))

(defun wasabi-chat--update-header-line ()
  "Update the header line with chat name and key bindings.
Shows different bindings depending on whether point is in input area."
  (let* ((in-input-area (wasabi-chat--in-input-area-p))
         (has-actionables (wasabi-chat--has-actionable-items-p))
         (scheduled (when-let ((jid (and wasabi-chat--chat
                                         (map-elt wasabi-chat--chat :chat-jid))))
                      (wasabi--scheduled-for-chat jid)))
         (title (or (map-elt wasabi-chat--chat :contact-name)
                    (map-elt wasabi-chat--chat :chat-jid))))
    (setq header-line-format
          (concat
           (when (wasabi--header-graphical-p)
             (concat
              " "
              (wasabi-icon (wasabi--face-height-pixels 'font-lock-doc-face))))
           (when title
             (concat
              " "
              (propertize title 'face 'font-lock-doc-face) " "))
           (when scheduled
             (concat
              (propertize
               (format "%d timed (%s) "
                       (length scheduled)
                       (format-time-string
                        "%b %-d %H:%M"
                        (seconds-to-time (map-elt (car scheduled) :send-at))))
               'face 'warning)
              (wasabi-chat--get-binding-string #'wasabi-chat-cancel-timed)
              " cancel "))
           (when-let ((reply (map-elt wasabi-chat--chat :reply-to)))
             (concat (propertize (format "replying to %s: %s"
                                         (if (map-elt reply :from-me)
                                             "yourself"
                                           (map-elt reply :sender-name))
                                         (truncate-string-to-width
                                          (wasabi-chat--message-summary reply)
                                          30 nil nil "…"))
                                 'face 'warning)
                     " "
                     (wasabi-chat--get-binding-string #'wasabi-chat-cancel-reply)
                     " cancel "))
           (if in-input-area
               ;; In input area
               (if has-actionables
                   (concat
                    (wasabi-chat--get-binding-string #'wasabi-chat-previous-actionable)
                    "/"
                    (wasabi-chat--get-binding-string #'wasabi-chat-next-actionable)
                    " media "
                    (wasabi-chat--get-binding-string #'wasabi-chat-send-input)
                    " to send message "
                    (wasabi-chat--get-binding-string #'wasabi-chat-reply)
                    " reply "
                    (wasabi-chat--get-binding-string #'wasabi-chat-send-timed)
                    " timed")
                 ;; No actionables
                 (concat
                  (wasabi-chat--get-binding-string #'wasabi-chat-send-input)
                  " to send message "
                  (wasabi-chat--get-binding-string #'wasabi-chat-reply)
                  " reply "
                  (wasabi-chat--get-binding-string #'wasabi-chat-send-timed)
                  " timed"))
             ;; Outside input area
             (concat
              (when has-actionables
                (concat
                 (wasabi-chat--get-binding-string #'wasabi-chat-previous-actionable)
                 "/"
                 (wasabi-chat--get-binding-string #'wasabi-chat-next-actionable)))
              " media "
              (wasabi-chat--get-binding-string #'wasabi-chat-next-message)
              "/"
              (wasabi-chat--get-binding-string #'wasabi-chat-previous-message)
              " message "
              (wasabi-chat--get-binding-string #'wasabi-chat-reply-or-insert)
              " reply "
              (wasabi-chat--get-binding-string #'wasabi-chat-refresh)
              " refresh"))))))

(defun wasabi-chat--setup-prompt ()
  "Set up the read-only prompt at the end of the buffer."
  (goto-char (point-max))
  (let ((inhibit-read-only t)
        (prompt-start (point)))
    ;; Ensure we're on a new line
    (unless (bolp)
      (insert "\n"))
    (insert "> ")
    (setq wasabi-chat--prompt-marker (copy-marker prompt-start))
    (setq wasabi-chat--input-start-marker (point-marker))
    (set-marker-insertion-type wasabi-chat--input-start-marker nil)
    (set-marker-insertion-type wasabi-chat--prompt-marker t)
    (put-text-property prompt-start (point) 'read-only t)
    (put-text-property prompt-start (point) 'rear-nonsticky '(read-only))
    (put-text-property prompt-start (point) 'front-sticky '(read-only))))

(defun wasabi-chat--get-prompt-input ()
  "Get the current input text after the prompt."
  (when wasabi-chat--input-start-marker
    (buffer-substring-no-properties wasabi-chat--input-start-marker (point-max))))

(defun wasabi-chat--clear-prompt-input ()
  "Clear the input area after the prompt."
  (when wasabi-chat--input-start-marker
    (delete-region wasabi-chat--input-start-marker (point-max))))

(define-derived-mode wasabi-chat-mode fundamental-mode "Wasabi"
  "Major mode for displaying individual chat conversations.

\\{wasabi-chat-mode-map}"
  (setq-local inhibit-read-only nil)
  (add-hook 'post-command-hook #'wasabi-chat--update-header-line nil t)
  ;; Stickers once paused and resumed as their chat left and came back
  ;; into view, which slowed them to a crawl; a session still running
  ;; that code has this to undo.
  (remove-hook 'window-buffer-change-functions #'wasabi-chat--sync-animations)
  (add-hook 'kill-buffer-hook #'wasabi-chat--cancel-render nil t)
  (wasabi-chat--update-header-line))

(defun wasabi-chat--in-input-area-p ()
  "Return non-nil if point is in the input area."
  (and wasabi-chat--input-start-marker
       (>= (point) wasabi-chat--input-start-marker)))

(defun wasabi-chat-beginning-of-line ()
  "Like `move-beginning-of-line' but prompt-aware."
  (interactive)
  (if (and (wasabi-chat--in-input-area-p)
           wasabi-chat--input-start-marker)
      (if (= (point) wasabi-chat--input-start-marker)
          ;; Already at input start, go to real beginning
          (move-beginning-of-line 1)
        ;; Go to input start
        (goto-char wasabi-chat--input-start-marker))
    ;; Not in input area, use default behavior
    (move-beginning-of-line 1)))

(defun wasabi-chat-quit ()
  "Quit the chat buffer."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (if (wasabi-chat--in-input-area-p)
      (self-insert-command 1)
    (quit-restore-window (get-buffer-window (current-buffer)) 'kill)))

(defun wasabi-chat-send-input (&optional timed)
  "Send the current input as a message.
With prefix argument TIMED, schedule it instead; see
`wasabi-chat-send-timed'."
  (interactive "P")
  (if timed
      (wasabi-chat-send-timed)
    (wasabi-chat--send-input-now)))

(defun wasabi-chat--send-input-now ()
  "Send the current input as a message immediately."
  (unless (wasabi-chat--in-input-area-p)
    (user-error "Press RET after > prompt to send a message"))
  (when (string-empty-p (string-trim (wasabi-chat--get-prompt-input)))
    (user-error "Nothing to send"))
  (unless wasabi-chat--chat
    (error "No chat information available"))
  (unless (map-elt wasabi-chat--chat :chat-jid)
    (error "No chat JID available"))
  (let* ((text (string-trim (wasabi-chat--get-prompt-input)))
         (chat-jid (map-elt wasabi-chat--chat :chat-jid))
         (chat-buffer (current-buffer))
         (reply-to (map-elt wasabi-chat--chat :reply-to))
         (reply-quote (when reply-to
                  (list (cons :id (map-elt reply-to :message-id))
                        (cons :participant (wasabi-chat--reply-participant reply-to))
                        (cons :text (wasabi-chat--message-summary reply-to))))))
    (wasabi-chat--clear-prompt-input)
    (message "Sending...")
    (with-current-buffer (wasabi--buffer)
      (wasabi--send-chat-send-text-request
       ;; Send to the canonical JID: when a contact's phone number
       ;; addressing is known, prefer it over a LID.
       :phone (wasabi--canonical-jid chat-jid)
       :body text
       :context-info (when reply-quote
                       `((StanzaID . ,(map-elt reply-quote :id))
                         (Participant . ,(map-elt reply-quote :participant))))
       :quoted-text (map-elt reply-quote :text)
       :on-failure (lambda (error)
                     (message "Failed to send")
                     (wasabi--log "Failed to send message: %s"
                                  (or (map-elt error 'message)
                                      "unknown error"))
                     ;; Restore cleared input
                     (when (buffer-live-p chat-buffer)
                       (with-current-buffer chat-buffer
                         (goto-char (point-max))
                         (insert text))))
       :on-success (lambda (response)
                     (message "Sent")
                     ;; Response Timestamp is usually a Unix timestamp
                     ;; (integer); tolerate a string or a missing one.
                     (let* ((timestamp-str
                             (wasabi--send-response-timestamp response))
                            (message `((:sender-name . "Me")
                                       (:timestamp . ,timestamp-str)
                                       (:content . ,text)
                                       (:message-id . ,(map-elt response 'Id))
                                       (:from-me . t)
                                       (:quote . ,reply-quote))))
                       ;; wuzapi keeps only the text of what we send.
                       (wasabi-chat--remember-sent-quote (map-elt response 'Id) reply-quote)
                       (when (buffer-live-p chat-buffer)
                         (with-current-buffer chat-buffer
                           (when reply-quote
                             (wasabi-chat--update-chat :reply-to nil)
                             (wasabi-chat--update-header-line))
                           (wasabi-chat--append-message message)
                           ;; Replying means having read what they sent.
                           (wasabi-chat--send-read-receipts)))
                       (wasabi-chat--note-sent chat-jid timestamp-str)
                       (when (buffer-live-p chat-buffer)
                         (with-current-buffer chat-buffer
                           (goto-char (point-max))
                           (when (eq (window-buffer (selected-window)) chat-buffer)
                             ;; Recenter to bottom (based on `recenter-top-bottom')
                             (recenter (- -1 (min (max 0 scroll-margin)
                                                  (truncate (/ (window-body-height) 4.0))))
                                       t))))))))))

(defun wasabi-chat-send-timed ()
  "Schedule the current prompt input to be sent at a later time.

Prompts for a time: either +N(s|m|h|d), HH:MM (later today or
tomorrow), or YYYY-MM-DD HH:MM[:SS].  Scheduled text is kept in
`scheduled-messages.eld' in `wasabi-data-dir' and sent while Emacs is
running with a connected Wasabi session."
  (interactive)
  (unless (wasabi-chat--in-input-area-p)
    (user-error "Press C-c C-t after > prompt to schedule a message"))
  (when (string-empty-p (string-trim (wasabi-chat--get-prompt-input)))
    (user-error "Nothing to send"))
  (unless wasabi-chat--chat
    (error "No chat information available"))
  (unless (map-elt wasabi-chat--chat :chat-jid)
    (error "No chat JID available"))
  (let* ((text (string-trim (wasabi-chat--get-prompt-input)))
         (chat-jid (map-elt wasabi-chat--chat :chat-jid))
         (chat-name (or (map-elt wasabi-chat--chat :contact-name)
                        chat-jid))
         (reply-to (map-elt wasabi-chat--chat :reply-to))
         (reply-quote (when reply-to
                        (list (cons :id (map-elt reply-to :message-id))
                              (cons :participant
                                    (wasabi-chat--reply-participant reply-to))
                              (cons :text
                                    (wasabi-chat--message-summary reply-to)))))
         (when-str (read-string
                    "Send at (YYYY-MM-DD HH:MM, HH:MM, or +30m): "))
         (send-at (wasabi--parse-scheduled-time when-str)))
    (wasabi--schedule-message
     :chat-jid chat-jid
     :chat-name chat-name
     :body text
     :send-at send-at
     :reply-quote reply-quote)
    (wasabi-chat--clear-prompt-input)
    (when reply-to
      (wasabi-chat--update-chat :reply-to nil))
    (wasabi-chat--update-header-line)
    (message "Scheduled for %s"
             (format-time-string "%Y-%m-%d %H:%M" send-at))))

(defun wasabi-chat-cancel-timed ()
  "Cancel a scheduled message for this chat."
  (interactive)
  (let* ((chat-jid (and wasabi-chat--chat
                        (map-elt wasabi-chat--chat :chat-jid)))
         (scheduled (wasabi--scheduled-for-chat chat-jid)))
    (unless scheduled
      (user-error "No timed messages scheduled for this chat"))
    (let* ((choices
            (mapcar
             (lambda (entry)
               (cons (format "%s — %s"
                             (format-time-string
                              "%Y-%m-%d %H:%M"
                              (seconds-to-time (map-elt entry :send-at)))
                             (truncate-string-to-width
                              (map-elt entry :body) 50 nil nil "…"))
                     (map-elt entry :id)))
             scheduled))
           (choice (completing-read "Cancel timed message: "
                                    choices nil t))
           (id (cdr (assoc choice choices))))
      (wasabi--cancel-scheduled-message id)
      (wasabi-chat--update-header-line)
      (message "Cancelled timed message"))))

;;; What sending does to the chats list

(defun wasabi-chat--note-sent (chat-jid timestamp)
  "Date CHAT-JID by a message just sent to it at TIMESTAMP.

Incoming messages move their chat up the chats list as they arrive, but
nothing comes back for what we send, so this is where the chat moves.
The index is fetched again too, for a chat this is the first message of."
  (wasabi--remember-chat-time chat-jid timestamp)
  (when-let ((buffer (get-buffer "*Wasabi*")))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'wasabi-mode) wasabi--state)
        ;; Do not make sending wait on an atomic rewrite of ~50 KB of
        ;; aliases; the idle/kill hooks persist it shortly.
        (wasabi--save-jid-aliases-soon)
        (wasabi--reparse-chat-index)
        (ignore-errors (wasabi--send-chat-index-request))))))

(defconst wasabi-chat--sendable-image-types
  '(("jpg" . "image/jpeg")
    ("jpeg" . "image/jpeg")
    ("png" . "image/png")
    ("gif" . "image/gif"))
  "Image extensions that can be sent, and their MIME types.

wuzapi decodes an image to build its thumbnail, and has decoders for
these alone: anything else, WebP and HEIC included, fails on its side.")

(defconst wasabi-chat--max-image-bytes 370000
  "The largest image wuzapi can be handed, in bytes.

wuzapi reads each request from wasabi as one line of at most 512 KB,
and exits altogether when a line is longer.  The image travels in the
request base64-encoded, a third larger again, so this leaves room for
that and for the rest of the request.  Larger images are shrunk to fit:
see `wasabi-chat--fit-image'.")

(defun wasabi-chat--sendable-image-p (file)
  "Return non-nil when FILE is an image wuzapi can send, or a directory.
Directories pass so that `read-file-name' can still browse."
  (or (file-directory-p file)
      (and (assoc (downcase (or (file-name-extension file) ""))
                  wasabi-chat--sendable-image-types)
           t)))

(defun wasabi-chat--image-data-url (file)
  "Return FILE as a base64 data URL, checking it can be sent first."
  (let ((mimetype (cdr (assoc (downcase (or (file-name-extension file) ""))
                              wasabi-chat--sendable-image-types))))
    (unless (file-readable-p file)
      (user-error "Can't read %s" file))
    (unless mimetype
      (user-error "Can't send %s: only JPEG, PNG and GIF images can be sent"
                  (file-name-nondirectory file)))
    (when (> (file-attribute-size (file-attributes file))
             wasabi-chat--max-image-bytes)
      (user-error "%s is too large to send: wuzapi takes images up to %s"
                  (file-name-nondirectory file)
                  (file-size-human-readable wasabi-chat--max-image-bytes)))
    (concat "data:" mimetype ";base64,"
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file)
              (base64-encode-region (point-min) (point-max) t)
              (buffer-string)))))

(defun wasabi-chat--sent-image-copy-name (message-id)
  "Return the file name our copy of the image sent as MESSAGE-ID has.
Without its extension, which is the original's."
  (when (and (stringp message-id) (not (string-empty-p message-id)))
    (expand-file-name (concat "sent-"
                              (replace-regexp-in-string "[^a-zA-Z0-9]" ""
                                                        message-id))
                      (expand-file-name "media" (wasabi-data-dir)))))

(defun wasabi-chat--keep-sent-image (file message-id)
  "Keep a copy of the image FILE, sent as MESSAGE-ID.  Return its path.

wuzapi records a sent image as a caption and nothing else, and WhatsApp
does not echo our own messages back, so this copy is the only way to
show it again when the chat is reloaded."
  (when-let ((name (wasabi-chat--sent-image-copy-name message-id)))
    (ignore-errors
      (let ((copy (concat name "." (downcase (or (file-name-extension file)
                                                 "jpg")))))
        (make-directory (file-name-directory copy) t)
        (copy-file file copy t)
        copy))))

(defun wasabi-chat--sent-image-file (message-id)
  "Return our copy of the image sent as MESSAGE-ID, or nil."
  (when-let ((name (wasabi-chat--sent-image-copy-name message-id)))
    (car (file-expand-wildcards (concat name ".*")))))

(defun wasabi-chat--sent-image-content (file caption)
  "Return how the image FILE, sent with CAPTION, shows in the chat.

Drawn from FILE directly, scaled down like a received thumbnail, and
opened in full with RET.  Embedding a whole photo in the SVG that rounds
received thumbnails' corners could fail on a large one and leave
nothing but the word.  FILE may be nil, when there is no copy to draw."
  (let* ((drawable (and file (file-readable-p file)))
         (preview (when drawable
                    (condition-case nil
                        (create-image file nil nil
                                      :max-width 50
                                      :max-height 50
                                      :ascent 'center)
                      (error nil))))
         (image-text (if preview
                         (propertize "[image]" 'display preview)
                       (copy-sequence "[image]"))))
    (when drawable
      (setq image-text
            (wasabi--add-action-to-text
             image-text
             (lambda ()
               (interactive)
               (wasabi-chat--display-cached-image file nil nil)))))
    (concat image-text
            (when (and (stringp caption) (not (string-empty-p caption)))
              (concat "\n" caption)))))

(defun wasabi-chat--stored-content (p-message)
  "Return the content of stored P-MESSAGE, one with no data_json.

Those are the messages sent from here, of which wuzapi keeps only the
text: a caption at most, for an image.  So an image is drawn from the
copy kept when it was sent, and anything else with no text at all says
what it was rather than showing as a blank line."
  (let ((text (map-elt p-message 'text_content))
        (type (map-elt p-message 'message_type)))
    (cond
     ((equal type "image")
      (wasabi-chat--sent-image-content
       (wasabi-chat--sent-image-file (map-elt p-message 'message_id))
       text))
     ((and (stringp text) (not (string-empty-p text)))
      text)
     ((and (stringp type) (not (member type '("" "text"))))
      (format "[%s]" type))
     (t "[message]"))))

(defun wasabi-chat-send-image (file &optional caption delete-after)
  "Send the image FILE to this chat, with an optional CAPTION.

Offers only images that can be sent: JPEG, PNG and GIF.  One too large
for wuzapi is shrunk to fit first; see `wasabi-chat--fit-image'.
DELETE-AFTER, when non-nil, deletes FILE once the send is done with it,
for a file made only to be sent."
  (interactive
   (progn
     (unless (derived-mode-p 'wasabi-chat-mode)
       (user-error "Open a chat to send an image to"))
     (list (read-file-name "Send image: " nil nil t nil
                           #'wasabi-chat--sendable-image-p)
           (read-string "Caption (optional): "))))
  (unless (derived-mode-p 'wasabi-chat-mode)
    (user-error "Open a chat to send an image to"))
  (unless (map-elt wasabi-chat--chat :chat-jid)
    (error "No chat JID available"))
  (let ((file (expand-file-name file))
        (chat-jid (map-elt wasabi-chat--chat :chat-jid))
        (chat-buffer (current-buffer)))
    (when (file-directory-p file)
      (user-error "Pick an image, not a directory"))
    (let* ((original file)
           (fitted (wasabi-chat--fit-image file))
           (file (car fitted))
           (cleanup (lambda ()
                      (when (cdr fitted) (ignore-errors (delete-file file)))
                      (when delete-after (ignore-errors (delete-file original)))))
           (image (wasabi-chat--image-data-url file)))
      (message "Sending %s..." (file-name-nondirectory original))
      (with-current-buffer (wasabi--buffer)
        (wasabi--send-chat-send-image-request
         ;; As for text: the phone number addressing, when it is known.
         :phone (wasabi--canonical-jid chat-jid)
         :image image
         :caption caption
         :on-failure (lambda (error)
                       (message "Failed to send image: %s"
                                (or (map-elt error 'message) "unknown error"))
                       (funcall cleanup))
         :on-success
         (lambda (response)
           (unwind-protect
               (progn
                 (message "Sent %s" (file-name-nondirectory original))
                 (let ((shown (or (wasabi-chat--keep-sent-image file (map-elt response 'Id))
                                  file))
                       (timestamp (format-time-string
                                   "%Y-%m-%dT%H:%M:%S%z"
                                   (or (wasabi--parse-timestamp
                                        (map-elt response 'Timestamp))
                                       (current-time)))))
                   (wasabi-chat--note-sent chat-jid timestamp)
                   (when (buffer-live-p chat-buffer)
                     (with-current-buffer chat-buffer
                       (wasabi-chat--append-message
                        `((:sender-name . "Me")
                          (:timestamp . ,timestamp)
                          (:content . ,(wasabi-chat--sent-image-content shown caption))
                          ;; So it can be replied to straight away.
                          (:message-id . ,(map-elt response 'Id))
                          (:from-me . t)))
                       ;; An image in reply is as good as a message for having
                       ;; read what they sent.
                       (wasabi-chat--send-read-receipts)))))
             ;; The kept copy is what the chat draws from now.
             (funcall cleanup))))))))

(defconst wasabi-chat--shrink-steps
  '((1600 85) (1600 75) (1280 70) (1024 65) (800 60))
  "Longest side and JPEG quality to try, in turn, to make an image fit.
The first is about what WhatsApp itself sends a photo as.")

(defconst wasabi-chat--w32-shrink-script
  "$ProgressPreference = 'SilentlyContinue'
Add-Type -AssemblyName System.Drawing
$in = '%s'
$out = '%s'
$limit = %d
$steps = @(%s)
$codec = [Drawing.Imaging.ImageCodecInfo]::GetImageEncoders() |
  Where-Object { $_.MimeType -eq 'image/jpeg' }
$source = [Drawing.Image]::FromFile($in)
try {
  foreach ($step in $steps) {
    $scale = [Math]::Min(1.0, $step[0] / [Math]::Max($source.Width, $source.Height))
    $width = [Math]::Max(1, [int]($source.Width * $scale))
    $height = [Math]::Max(1, [int]($source.Height * $scale))
    $bitmap = New-Object Drawing.Bitmap $width, $height
    $graphics = [Drawing.Graphics]::FromImage($bitmap)
    $graphics.Clear([Drawing.Color]::White)
    $graphics.InterpolationMode = [Drawing.Drawing2D.InterpolationMode]::HighQualityBicubic
    $graphics.DrawImage($source, 0, 0, $width, $height)
    $graphics.Dispose()
    $parameters = New-Object Drawing.Imaging.EncoderParameters 1
    $parameters.Param[0] = New-Object Drawing.Imaging.EncoderParameter ([Drawing.Imaging.Encoder]::Quality, [long]$step[1])
    $bitmap.Save($out, $codec, $parameters)
    $bitmap.Dispose()
    if ((Get-Item -LiteralPath $out).Length -le $limit) {
      Write-Output ('FITTED ' + $width + 'x' + $height)
      exit 0
    }
  }
} finally {
  $source.Dispose()
}
exit 1"
  "PowerShell that re-encodes an image as a JPEG small enough to send.
Fills in the image, the JPEG to write, the byte limit and the steps
to try; transparency becomes white, as JPEG has none.")

(defun wasabi-chat--powershell (script)
  "Run SCRIPT in PowerShell and return its standard output, or nil.
Returns nil when it exits unsuccessfully.  Encoded, so that nothing in
it needs quoting; standard error, where PowerShell writes progress
records as CLIXML when given an encoded command, is left out."
  (when (executable-find "powershell")
    (let ((coding-system-for-read 'utf-8))
      (with-temp-buffer
        (and (zerop (call-process "powershell" nil (list t nil) nil
                                  "-NoProfile" "-NonInteractive" "-STA"
                                  "-EncodedCommand"
                                  (base64-encode-string
                                   (encode-coding-string script 'utf-16le) t)))
             (buffer-string))))))

(defun wasabi-chat--powershell-quote (string)
  "Return STRING quoted for a single-quoted PowerShell string."
  (string-replace "'" "''" string))

(defun wasabi-chat--shrink-image (file jpeg)
  "Re-encode the image FILE as JPEG, small enough to send.
Returns non-nil if it could, nil if it could not be made to fit or
there is nothing to do it with: PowerShell on Windows, and ImageMagick
elsewhere."
  (let ((fits (lambda ()
                (and (file-exists-p jpeg)
                     (<= (file-attribute-size (file-attributes jpeg))
                         wasabi-chat--max-image-bytes)))))
    (if (memq system-type '(windows-nt cygwin))
        (let ((output (wasabi-chat--powershell
                       (format wasabi-chat--w32-shrink-script
                               (wasabi-chat--powershell-quote
                                (convert-standard-filename file))
                               (wasabi-chat--powershell-quote
                                (convert-standard-filename jpeg))
                               wasabi-chat--max-image-bytes
                               (mapconcat (lambda (step)
                                            (format "@(%d, %d)" (car step) (cadr step)))
                                          wasabi-chat--shrink-steps
                                          ", ")))))
          (and output (string-match-p "^FITTED " output) (funcall fits)))
      ;; Not "convert" on Windows, which is a disk utility there.
      (when-let ((magick (or (executable-find "magick")
                             (executable-find "convert"))))
        (seq-some (lambda (step)
                    (and (ignore-errors
                           (zerop (call-process magick nil nil nil
                                                (concat file "[0]")
                                                "-resize" (format "%dx%d>" (car step) (car step))
                                                "-background" "white" "-flatten"
                                                "-quality" (number-to-string (cadr step))
                                                jpeg)))
                         (funcall fits)))
                  wasabi-chat--shrink-steps)))))

(defun wasabi-chat--fit-image (file)
  "Return (FILE . nil) if wuzapi can take FILE as it is.
Otherwise return (JPEG . t), a smaller copy made to be sent and then
deleted, or signal a `user-error' when there is no making one.

wuzapi exits altogether when handed a request much over 512 KB, which
an image as small as 380 KB makes, so a larger one is shrunk the way
WhatsApp would shrink it anyway."
  (if (<= (file-attribute-size (file-attributes file))
          wasabi-chat--max-image-bytes)
      (cons file nil)
    (let ((jpeg (make-temp-file "wasabi-send-" nil ".jpg")))
      (if (wasabi-chat--shrink-image file jpeg)
          (progn
            (message "Shrunk %s from %s to %s to send it"
                     (file-name-nondirectory file)
                     (file-size-human-readable
                      (file-attribute-size (file-attributes file)))
                     (file-size-human-readable
                      (file-attribute-size (file-attributes jpeg))))
            (cons jpeg t))
        (ignore-errors (delete-file jpeg))
        (user-error "%s is %s, over the %s wuzapi takes, and could not be shrunk%s"
                    (file-name-nondirectory file)
                    (file-size-human-readable
                     (file-attribute-size (file-attributes file)))
                    (file-size-human-readable wasabi-chat--max-image-bytes)
                    (if (memq system-type '(windows-nt cygwin))
                        ""
                      ": install ImageMagick to have it done"))))))

(defconst wasabi-chat--w32-clipboard-script
  "[Console]::OutputEncoding = [Text.Encoding]::UTF8
$ProgressPreference = 'SilentlyContinue'
Add-Type -AssemblyName System.Windows.Forms, System.Drawing
$out = '%s'
$image = [Windows.Forms.Clipboard]::GetImage()
if ($image -ne $null) {
  $image.Save($out, [Drawing.Imaging.ImageFormat]::Png)
  Write-Output ('IMAGE ' + $out)
  exit 0
}
foreach ($file in [Windows.Forms.Clipboard]::GetFileDropList()) {
  if ($file -match '\\.(png|jpe?g|gif)$') {
    Write-Output ('FILE ' + $file)
    exit 0
  }
}
exit 1"
  "PowerShell that finds an image on the Windows clipboard.
Either a picture, saved as a PNG to the path put in place of %s, or an
image file copied in Explorer.  Prints which, and exits 1 for neither.
Emacs itself can only read text from the clipboard on Windows.")

(defun wasabi-chat--png-file-p (file)
  "Return non-nil when FILE is a non-empty PNG."
  (and (file-readable-p file)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 8)
         (equal (buffer-string) "\x89PNG\r\n\x1a\n"))))

(defun wasabi-chat--clipboard-image-w32 (png)
  "Find an image on the Windows clipboard, saving a picture to PNG.
Returns (FILE . TEMPORARY), or nil if there is no image to be had."
  (pcase (wasabi-chat--clipboard-script-answer
          (wasabi-chat--powershell
           (format wasabi-chat--w32-clipboard-script
                   (wasabi-chat--powershell-quote (convert-standard-filename png)))))
    (`(image . ,_)
     (when (wasabi-chat--png-file-p png)
       (cons png t)))
    (`(file . ,file)
     (when (file-readable-p file)
       (cons file nil)))))

(defun wasabi-chat--clipboard-script-answer (output)
  "Return what the clipboard script's OUTPUT says it found.
\(image . PATH), (file . PATH), or nil.  Looked for on a line of its
own, so that anything else PowerShell prints does not hide it."
  (when (stringp output)
    (seq-some (lambda (line)
                (let ((line (string-trim line)))
                  (cond
                   ((string-prefix-p "IMAGE " line)
                    (cons 'image (string-remove-prefix "IMAGE " line)))
                   ((string-prefix-p "FILE " line)
                    (cons 'file (string-remove-prefix "FILE " line))))))
              (split-string output "[\r\n]+" t))))

(defun wasabi-chat--clipboard-image-gui (png)
  "Save the clipboard's image to PNG through Emacs, where it can.
Returns (PNG . t), or nil."
  (when-let ((data (ignore-errors (gui-get-selection 'CLIPBOARD 'image/png))))
    (when (and (stringp data) (> (length data) 0))
      (let ((coding-system-for-write 'binary))
        (with-temp-file png
          (set-buffer-multibyte nil)
          (insert (if (multibyte-string-p data)
                      (encode-coding-string data 'binary)
                    data))))
      (when (wasabi-chat--png-file-p png)
        (cons png t)))))

(defun wasabi-chat--clipboard-image-command (png)
  "Save the clipboard's image to PNG with whichever tool is installed.
Returns (PNG . t), or nil."
  (when (seq-some
         (lambda (command)
           (when (executable-find (car command))
             (ignore-errors
               (if (equal (car command) "pngpaste")
                   ;; pngpaste writes the file itself.
                   (zerop (call-process "pngpaste" nil nil nil png))
                 (zerop (apply #'call-process (car command) nil (list :file png) nil
                               (cdr command)))))))
         '(("wl-paste" "--no-newline" "--type" "image/png")
           ("xclip" "-selection" "clipboard" "-target" "image/png" "-out")
           ("pngpaste")))
    (when (wasabi-chat--png-file-p png)
      (cons png t))))

(defun wasabi-chat--clipboard-image ()
  "Return (FILE . TEMPORARY) for the image on the clipboard, or nil.
FILE is a picture saved for sending, and TEMPORARY, or an image file
copied in a file manager, which is sent as it is."
  (let* ((png (make-temp-file "wasabi-clipboard-" nil ".png"))
         (found (if (memq system-type '(windows-nt cygwin))
                    (wasabi-chat--clipboard-image-w32 png)
                  (or (wasabi-chat--clipboard-image-gui png)
                      (wasabi-chat--clipboard-image-command png)))))
    ;; When the clipboard holds an image file, or no image at all, the
    ;; eagerly made PNG is unused; only keep it when it is the result.
    (unless (and found (equal (car found) png))
      (ignore-errors (delete-file png)))
    found))

(defun wasabi-chat--read-caption-for (file)
  "Ask for a caption for FILE, showing it so it is not sent unseen."
  (read-string
   (concat (when (display-images-p)
             (when-let ((preview (ignore-errors
                                   (create-image file nil nil
                                                 :max-width 240 :max-height 160))))
               (concat (propertize " " 'display preview) "\n")))
           (format "Send this to %s?  Caption (optional, C-g to cancel): "
                   (or (map-elt wasabi-chat--chat :contact-name) "this chat")))))

(defun wasabi-chat--send-found-image (found)
  "Send FOUND, a (FILE . TEMPORARY) from the clipboard, once seen.
A TEMPORARY file is deleted afterwards, or at once if not sent."
  (let ((file (car found))
        (temporary (cdr found)))
    (condition-case err
        (wasabi-chat-send-image file (wasabi-chat--read-caption-for file) temporary)
      (quit
       (when temporary (ignore-errors (delete-file file)))
       (message "Not sent"))
      ;; Too large to send, say: no send is left to clean up after it.
      (user-error
       (when temporary (ignore-errors (delete-file file)))
       (signal (car err) (cdr err))))))

(defun wasabi-chat-send-clipboard-image ()
  "Send the image on the clipboard to this chat.
A copied picture, a screenshot say, or an image file copied in a file
manager.  Shows it before sending, with a prompt for a caption."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (user-error "Open a chat to send an image to"))
  (wasabi-chat--send-found-image
   (or (wasabi-chat--clipboard-image)
       (user-error "No image on the clipboard"))))

(defun wasabi-chat-attach (&optional pick)
  "Send the clipboard's image if there is one, or pick an image file.
With a prefix argument PICK, always pick a file."
  (interactive "P")
  (unless (derived-mode-p 'wasabi-chat-mode)
    (user-error "Open a chat to send an image to"))
  (if-let ((found (unless pick (wasabi-chat--clipboard-image))))
      (wasabi-chat--send-found-image found)
    (call-interactively #'wasabi-chat-send-image)))

(defun wasabi-chat-refresh ()
  "Refresh the current chat buffer by fetching new messages."
  (interactive)
  (if (wasabi-chat--in-input-area-p)
      (self-insert-command 1)
    (unless wasabi-chat--chat
      (error "No chat information available"))
    (wasabi-chat--update-header-line)
    (let ((chat-jid (or (map-elt wasabi-chat--chat :chat-jid)
                        (error "No chat JID available")))
          (contact-name (map-elt wasabi-chat--chat :contact-name)))
      (with-current-buffer (wasabi--buffer)
        (wasabi--send-chat-history-request
         :chat-jid chat-jid
         :contact-name contact-name
         :on-finished (lambda ()
                        (message "Refreshed")))))))

(defun wasabi-chat-next-message ()
  "Jump to the next message (sender line)."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (if (wasabi-chat--in-input-area-p)
      (self-insert-command 1)
    ;; First, skip past the current sender if we're on one
    (let ((start-pos (save-excursion
                       (end-of-line)
                       (if (get-text-property (point) 'wasabi-sender)
                           (or (next-single-property-change (point) 'wasabi-sender)
                               (point-max))
                         (point)))))
      ;; Then find the next sender
      (let ((pos (next-single-property-change start-pos 'wasabi-sender)))
        (if (and pos (get-text-property pos 'wasabi-sender))
            (progn
              (goto-char pos)
              (beginning-of-line))
          ;; If at last message, bump to prompt.
          (goto-char (point-max)))))))

(defun wasabi-chat-previous-message ()
  "Jump to the previous message (sender line)."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (if (wasabi-chat--in-input-area-p)
      (self-insert-command 1)
    ;; First, skip to the start of current sender if we're in the middle of one
    (let ((start-pos (if (get-text-property (point) 'wasabi-sender)
                         (or (previous-single-property-change (point) 'wasabi-sender)
                             (point-min))
                       (point))))
      ;; Then find the previous sender
      (let ((pos (previous-single-property-change start-pos 'wasabi-sender)))
        (if pos
            ;; Move to the start of that sender region
            (let ((sender-start (or (previous-single-property-change pos 'wasabi-sender)
                                    (point-min))))
              (progn
                (goto-char (if (get-text-property sender-start 'wasabi-sender)
                               sender-start
                             pos))
                (beginning-of-line)))
          (message "No previous message"))))))

(defun wasabi-chat-next-actionable ()
  "Move point to the next actionable item (image/video)."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (if (wasabi-chat--in-input-area-p)
      (user-error "No more left")
    (let ((start-pos (if (get-text-property (point) 'keymap)
                         ;; If on an actionable, move past it first
                         (or (next-single-property-change (point) 'keymap)
                             (point-max))
                       (point))))
      (if-let ((pos (next-single-property-change start-pos 'keymap))
               (actionable (get-text-property pos 'keymap)))
          (goto-char pos)
        (goto-char (point-max))))))

(defun wasabi-chat-previous-actionable ()
  "Move point to the previous actionable item (image/video).
If in input area, move to just before the prompt."
  (interactive)
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (when (and (wasabi-chat--in-input-area-p)
             (wasabi-chat--has-actionable-items-p)
             wasabi-chat--prompt-marker)
    (goto-char wasabi-chat--prompt-marker))
  (let ((start-pos (if (get-text-property (point) 'keymap)
                       ;; If on an actionable, move before it first
                       (or (previous-single-property-change (point) 'keymap)
                           (point-min))
                     (point))))
    (if-let* ((pos (previous-single-property-change start-pos 'keymap))
              (found (and pos (> pos (point-min)))))
        ;; Move back to find a position that actually has the keymap property
        (progn
          (goto-char pos)
          (unless (get-text-property (point) 'keymap)
            (let ((prev (previous-single-property-change (point) 'keymap)))
              (when (and prev (get-text-property prev 'keymap))
                (goto-char prev)))))
      (user-error "No more left"))))

(defun wasabi-chat--refresh (messages)
  "Refresh the current chat buffer with internal MESSAGES.
MESSAGES is a list of already-parsed internal message alists."
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (wasabi-chat--cancel-render)
  (map-put! wasabi-chat--chat :messages messages)
  (map-put! wasabi-chat--chat
            :max-sender-width (wasabi-chat--calculate-max-sender-width messages))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (if (null messages)
        (insert "\n")
      (wasabi-chat--render-messages messages))
    (wasabi-chat--setup-prompt)
    (wasabi-chat--update-header-line)
    (goto-char (point-max)))
  (wasabi-chat--load-stickers)
  (wasabi-chat--send-read-receipts))

;;; Links

(defun wasabi-chat--url-target (url)
  "Return what to open for URL, as written in a message.
A bare www. address is taken to be the web page it names."
  (if (string-prefix-p "www." (downcase url))
      (concat "https://" url)
    url))

(defun wasabi-chat--linkify (text)
  "Return a copy of TEXT with each web address in it made a link.
RET or a click opens it with `browse-url'.  Text that already does
something, like an image or a sticker, is left as it is."
  (let ((text (copy-sequence text))
        (case-fold-search t)
        (start 0))
    (while (string-match browse-url-button-regexp text start)
      (let* ((begin (match-beginning 0))
             (end (match-end 0))
             (target (wasabi-chat--url-target (match-string 0 text))))
        (unless (text-property-not-all begin end 'keymap nil text)
          (add-text-properties
           begin end
           (list 'keymap (wasabi--make-action-keymap
                          (lambda ()
                            (interactive)
                            (browse-url target)))
                 'face 'link
                 'mouse-face 'highlight
                 'help-echo (concat "RET: open " target)
                 'wasabi-url target)
           text))
        (setq start end)))
    text))

(cl-defun wasabi-chat--render-message (&key sender-name timestamp time content max-sender-width reactions message-id ((:quote quoted)) changes receipt)
  "Render a single internal message.
SENDER-NAME is the display name of the sender.
TIMESTAMP is the ISO8601 timestamp string.
TIME, when given, is its already parsed value.
CONTENT is the display content (already parsed, may include text properties).
MAX-SENDER-WIDTH is used for padding alignment.
REACTIONS is a list of reaction alists with :emoji and :sender keys.
MESSAGE-ID is used to tag the rendered message for later updates.
QUOTE, when the message is a reply, is the quote of what it replies to.
CHANGES are the edits and deletion recorded against it, shown as notes.
RECEIPT, when given, is a line under it saying whether it was read."
  (let* ((col1-width max-sender-width)
         (is-from-me (string= sender-name "Me"))
         (sender (propertize sender-name
                             'face `(:inherit ,(if is-from-me
                                                   'font-lock-variable-name-face
                                                 'font-lock-function-name-face) :box nil)
                             'wasabi-sender t
                             'wasabi-message-id message-id))
         (sender-padding (make-string (max 0 (- (or max-sender-width 0)
                                                (string-width sender))) ?\s))
         (parsed-time (or time (wasabi--parse-timestamp timestamp)))
         (time-label (when parsed-time
                       (propertize (format-time-string "%H:%M" parsed-time)
                                   'face 'font-lock-comment-face))))
    ;;
    ;; Intended layout per message:
    ;;
    ;; Mateo 15:32
    ;;       Off to granny's
    ;;
    ;; With reactions:
    ;;
    ;; Mateo 15:32
    ;;       Off to granny's
    ;;       ❤️ George
    ;;       ❤️ Paul
    ;;
    (concat sender-padding sender " " (or time-label "")
            "\n" (make-string col1-width ?\s) " "
            (when quoted
              (concat (wasabi-chat--render-quote quoted)
                      "\n" (make-string col1-width ?\s) " "))
            (string-replace "\n" (concat "\n " (make-string col1-width ?\s))
                            (concat (wasabi-chat--linkify
                                     (concat content
                                             (wasabi-chat--render-changes changes timestamp)))
                                    (when receipt (concat "\n" receipt))))
            ;; Add reactions below the message
            (when reactions
              (concat "\n"
                      (mapconcat
                       (lambda (reaction)
                         (let ((emoji (map-elt reaction :emoji))
                               (reaction-sender (map-elt reaction :sender)))
                           (concat (make-string col1-width ?\s) " "
                                   emoji
                                   " "
                                   (propertize reaction-sender
                                               'face 'font-lock-comment-face))))
                       reactions
                       "\n")))
            "\n\n")))

(defun wasabi-chat--render-messages (messages)
  "Render internal format MESSAGES to current buffer.
MESSAGES is a list of alists with :sender-name, :timestamp, :content.

The newest chunk is drawn synchronously so the chat opens at what was
just said.  Older messages are prepended above it a chunk at a time."
  (let* ((latest-own-id (wasabi-chat--latest-own-id messages))
         (chunk-size (max 1 wasabi-chat-render-chunk-size))
         (older-count (max 0 (- (length messages) chunk-size)))
         (older (seq-take messages older-count))
         (newest (nthcdr older-count messages))
         (pending (reverse older))
         (start (point)))
    (insert "\n")
    (setq wasabi-chat--render-latest-own-id latest-own-id)
    (let ((content-start (point)))
      (setq wasabi-chat--render-anchor (copy-marker content-start))
      (set-marker-insertion-type wasabi-chat--render-anchor nil)
      (wasabi-chat--render-chunk
       newest latest-own-id
       (and pending (wasabi-chat--day (car pending))))
      (put-text-property content-start (point) 'read-only t)
      (setq wasabi-chat--render-pending pending)
      (unless pending
        (set-marker wasabi-chat--render-anchor nil)
        (setq wasabi-chat--render-anchor nil)))
    (when wasabi-chat--render-pending
      (wasabi-chat--schedule-render))
    start))

(defun wasabi-chat--render-chunk (messages latest-own-id day)
  "Draw up to `wasabi-chat--render-chunk-size' of MESSAGES.

LATEST-OWN-ID is the last message we sent, and DAY the day of the last
message drawn.  Return (REST . DAY), REST being what is left to draw."
  (let ((rest messages)
        (left (max 1 wasabi-chat-render-chunk-size)))
    (while (and rest (> left 0))
      (let ((message (car rest)))
        (when-let ((heading (wasabi-chat--day-heading message day)))
          (insert heading)
          (setq day (wasabi-chat--day message)))
        (insert (wasabi-chat--render message :latest-own-id latest-own-id))
        (setq rest (cdr rest)
              left (1- left))))
    (cons rest day)))

(defun wasabi-chat--schedule-render ()
  "Arrange to draw the next chunk of this chat's messages."
  (let ((buffer (current-buffer)))
    (setq wasabi-chat--render-timer
          (run-at-time 0.01 nil
                       (lambda ()
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             (setq wasabi-chat--render-timer nil)
                             (wasabi-chat--render-step t))))))))

(defun wasabi-chat--cancel-render-timer ()
  "Cancel the timer drawing this chat, keeping what is pending."
  (when (timerp wasabi-chat--render-timer)
    (cancel-timer wasabi-chat--render-timer))
  (setq wasabi-chat--render-timer nil))

(defun wasabi-chat--cancel-render ()
  "Stop drawing this chat and forget the messages still waiting."
  (wasabi-chat--cancel-render-timer)
  (when (markerp wasabi-chat--render-anchor)
    (set-marker wasabi-chat--render-anchor nil))
  (setq wasabi-chat--render-pending nil
        wasabi-chat--render-anchor nil))

(defun wasabi-chat--render-step (&optional schedule)
  "Prepend the next older chunk of this chat's messages.
With SCHEDULE, arrange for the chunk after it too."
  (when (and (derived-mode-p 'wasabi-chat-mode)
             wasabi-chat--render-pending
             (markerp wasabi-chat--render-anchor)
             (marker-position wasabi-chat--render-anchor))
    (let* ((chunk-size (max 1 wasabi-chat-render-chunk-size))
           (newest-first (seq-take wasabi-chat--render-pending chunk-size))
           (remaining (nthcdr (length newest-first)
                              wasabi-chat--render-pending))
           (inhibit-read-only t))
      (save-excursion
        (goto-char wasabi-chat--render-anchor)
        (let ((start (point)))
          (wasabi-chat--render-chunk
           (reverse newest-first)
           wasabi-chat--render-latest-own-id
           (and remaining (wasabi-chat--day (car remaining))))
          (put-text-property start (point) 'read-only t)))
      (setq wasabi-chat--render-pending remaining)
      (when (null remaining)
        (set-marker wasabi-chat--render-anchor nil)
        (setq wasabi-chat--render-anchor nil))
      (wasabi-chat--load-stickers)
      (when (and schedule wasabi-chat--render-pending)
        (wasabi-chat--schedule-render)))))

(defun wasabi-chat--day (message)
  "Return the day MESSAGE was sent, as YYYY-MM-DD, or nil if unknown."
  (when-let ((time (wasabi-chat--message-time message)))
    (format-time-string "%F" time)))

(defun wasabi-chat--day-heading (message previous-day)
  "Return the heading to put over MESSAGE, or nil for none.
There is one where a message starts a day other than PREVIOUS-DAY, the
day of the dated message before it.  A message with no readable date
gets none, and is taken to belong to the day it is shown in."
  (when-let* ((time (wasabi-chat--message-time message))
              ((not (equal (format-time-string "%F" time) previous-day))))
    (concat (propertize (concat "── " (wasabi--date-label time) " ──")
                        'face 'wasabi-chat-day-heading
                        'wasabi-day-heading t)
            "\n\n")))

(defun wasabi-chat--last-day (messages)
  "Return the day of the last dated message in MESSAGES, or nil."
  (seq-some #'wasabi-chat--day (reverse messages)))

(defun wasabi-chat--redraw-preserving-input (messages)
  "Redraw this chat with MESSAGES, keeping any prompt input and point."
  (let* ((in-input (wasabi-chat--in-input-area-p))
         (input-offset (when in-input
                         (- (point) wasabi-chat--input-start-marker)))
         (saved-input (wasabi-chat--get-prompt-input)))
    (wasabi-chat--refresh messages)
    (when (and saved-input (not (string-empty-p saved-input)))
      (goto-char (point-max))
      (insert saved-input))
    (when in-input
      (goto-char (min (point-max)
                      (+ wasabi-chat--input-start-marker
                         (max 0 (or input-offset 0))))))))

(defun wasabi-chat--upsert-message (message)
  "Add MESSAGE, or replace an earlier copy with the same :message-id.

A scheduled message first arrives as an encrypted placeholder; when it
is revealed it arrives again under the same ID with its real content
and usually its scheduled time."
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (let* ((id (map-elt message :message-id))
         (messages (map-elt wasabi-chat--chat :messages))
         (existing (and id
                        (seq-find (lambda (item)
                                    (equal (map-elt item :message-id) id))
                                  messages))))
    (if (not existing)
        (wasabi-chat--append-message message)
      ;; Keep anything already known about the message (reactions,
      ;; receipt line) that the fresh copy does not carry.
      (let* ((merged (append message
                             (seq-remove (lambda (cell)
                                           (assq (car cell) message))
                                         existing)))
             (old-time (wasabi-chat--message-time existing))
             (new-time (wasabi-chat--message-time merged))
             (time-changed (not (equal old-time new-time)))
             (updated (mapcar (lambda (item)
                                (if (eq item existing) merged item))
                              messages))
             (updated (if time-changed
                          (sort updated #'wasabi-chat--message-older-p)
                        updated)))
        (wasabi-chat--update-chat :messages updated)
        (wasabi-chat--update-chat
         :max-sender-width (wasabi-chat--calculate-max-sender-width updated))
        (setq wasabi-chat--render-latest-own-id
              (wasabi-chat--latest-own-id updated))
        (if time-changed
            (wasabi-chat--redraw-preserving-input updated)
          (progn
            (wasabi-chat--rerender-message merged)
            (wasabi-chat--load-stickers)))
        (wasabi-chat--update-header-line)))))

(defun wasabi-chat--append-message (message)
  "Append a single internal MESSAGE to current chat buffer.
MESSAGE is an alist with :sender-name, :timestamp, :content.
Updates :messages list and :max-sender-width in chat state."
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (unless message
    (error "message is required"))
  (let* ((sender-width (string-width (map-elt message :sender-name)))
         (old-max-width (or (map-elt wasabi-chat--chat :max-sender-width) 0))
         (new-max-width (max old-max-width sender-width))
         (old-messages (map-elt wasabi-chat--chat :messages))
         (updated-messages (append old-messages (list message)))
         (previous-own-id (wasabi-chat--latest-own-id old-messages)))
    (wasabi-chat--update-chat :max-sender-width new-max-width)
    (wasabi-chat--update-chat :messages updated-messages)
    (setq wasabi-chat--render-latest-own-id
          (wasabi-chat--latest-own-id updated-messages))
    ;; Only the latest of what we sent says whether it was read, so the
    ;; one before gives up its line.
    (when (and (map-elt message :from-me)
               previous-own-id
               (not (equal previous-own-id (map-elt message :message-id))))
      (wasabi-chat--rerender-id previous-own-id))
    ;; Live messages go straight to the bottom even while older history
    ;; is still being prepended above them.  Insert before the existing
    ;; prompt rather than deleting and rebuilding it: other windows
    ;; showing this chat keep their point markers in the draft instead of
    ;; collapsing onto the newly inserted message.
    (let* ((inhibit-read-only t)
           (in-input (wasabi-chat--in-input-area-p))
           (input-offset (when in-input
                           (- (point) wasabi-chat--input-start-marker)))
           (on-prompt (and wasabi-chat--prompt-marker
                           (<= wasabi-chat--prompt-marker (point)
                               wasabi-chat--input-start-marker))))
      (save-excursion
        (goto-char (or wasabi-chat--prompt-marker (point-max)))
        (let ((start (point)))
          (when-let ((heading (wasabi-chat--day-heading
                               message
                               (wasabi-chat--last-day old-messages))))
            (insert heading))
          (insert (wasabi-chat--render message))
          (put-text-property start (point) 'read-only t)))
      (unless wasabi-chat--prompt-marker
        (wasabi-chat--setup-prompt))
      (cond
       (in-input
        ;; Keep point at the same place inside the draft (or at its end).
        (goto-char (min (point-max)
                        (+ wasabi-chat--input-start-marker
                           (max 0 (or input-offset 0))))))
       (on-prompt
        (goto-char wasabi-chat--prompt-marker)))
      ;; Recenter only when this chat is the selected window's buffer.
      (when (eq (window-buffer (selected-window)) (current-buffer))
        (recenter (- -1 (min (max 0 scroll-margin)
                             (truncate (/ (window-body-height) 4.0))))
                  t))
      (wasabi-chat--update-header-line)
      (wasabi-chat--load-stickers))))

(cl-defun wasabi-chat--add-reaction (&key target-id emoji sender)
  "Add a reaction to an existing message with TARGET-ID.
EMOJI is the reaction emoji, SENDER is the name of who reacted.
Finds the message in :messages, updates it, and re-renders just that message."
  (unless (derived-mode-p 'wasabi-chat-mode)
    (error "Not in a chat buffer"))
  (wasabi--log "add-reaction called with target-id: %s, emoji: %s, sender: %s" target-id emoji sender)
  (if-let* ((target-idx (seq-position (map-elt wasabi-chat--chat :messages)
                                      target-id
                                      (lambda (msg id) (string= (map-elt msg :message-id) id))))
            (target-msg (nth target-idx (map-elt wasabi-chat--chat :messages)))
            (updated-msg (cons `(:reactions . ,(wasabi-chat--react (map-elt target-msg :reactions)
                                                                   emoji sender))
                               (assq-delete-all :reactions (copy-alist target-msg))))
            (updated-messages (append (seq-take (map-elt wasabi-chat--chat :messages) target-idx)
                                      (list updated-msg)
                                      (seq-drop (map-elt wasabi-chat--chat :messages) (1+ target-idx)))))
      (progn
        (wasabi--log "Found message at index %d, message-id: %s" target-idx (map-elt target-msg :message-id))
        (wasabi-chat--update-chat :messages updated-messages)
        (wasabi-chat--rerender-message updated-msg))
    (wasabi--log "Could not find message with ID %s to add reaction" target-id)))

(defun wasabi-chat--find-buffer (chat-jid)
  "Return the chat buffer showing CHAT-JID, or nil.

Buffers are matched on chat identity rather than on their name: two
contacts can share a name, and one contact can be addressed under more
than one JID."
  (when chat-jid
    (seq-find (lambda (buffer)
                (with-current-buffer buffer
                  (and (derived-mode-p 'wasabi-chat-mode)
                       (wasabi--same-chat-p (map-elt wasabi-chat--chat :chat-jid)
                                            chat-jid))))
              (buffer-list))))

(defun wasabi-chat--buffer-name (chat-jid contact-name)
  "Return a buffer name for CHAT-JID titled CONTACT-NAME.

The name is for humans; identity lives in `wasabi-chat--chat'.  When a
different chat already holds that name, a unique one is generated
rather than the two chats sharing a buffer."
  (let ((name (format "*Wasabi: %s*" (or contact-name chat-jid))))
    (if-let ((existing (get-buffer name)))
        (if (with-current-buffer existing
              (and (derived-mode-p 'wasabi-chat-mode)
                   (wasabi--same-chat-p (map-elt wasabi-chat--chat :chat-jid)
                                        chat-jid)))
            name
          (generate-new-buffer-name name))
      name)))

(cl-defun wasabi-chat--start (&key chat-jid messages contact-name)
  "Create, or reuse, and display a chat buffer for CHAT-JID.
MESSAGES is a list of already-parsed internal message alists.
CONTACT-NAME is the display name of the contact (or nil if not available).
Displays messages in a two-column format: sender | message."
  (unless chat-jid
    (error ":chat-jid is required"))
  (let ((chat-buffer (wasabi-chat--find-buffer chat-jid)))
    (if chat-buffer
        (with-current-buffer chat-buffer
          ;; Re-point the buffer at this JID.  The same chat reaches us
          ;; under either of its JIDs, and what we send must follow the
          ;; one we were just handed.
          (wasabi-chat--update-chat :chat-jid chat-jid)
          (when contact-name
            (wasabi-chat--update-chat :contact-name contact-name))
          (let ((name (wasabi-chat--buffer-name chat-jid contact-name)))
            (unless (equal (buffer-name) name)
              (rename-buffer name t)))
          (wasabi-chat--refresh messages))
      (setq chat-buffer (get-buffer-create
                         (wasabi-chat--buffer-name chat-jid contact-name)))
      (with-current-buffer chat-buffer
        (unless (derived-mode-p 'wasabi-chat-mode)
          (wasabi-chat-mode))
        (setq wasabi-chat--chat (wasabi-chat--make-chat :chat-jid chat-jid
                                                        :contact-name contact-name))
        (wasabi-chat--refresh messages)))
    (with-current-buffer chat-buffer
      (goto-char (point-max)))
    (switch-to-buffer chat-buffer)))

(defun wasabi-chat-play-video-at-point ()
  "Download and play the video at point using external player."
  (interactive)
  (unless (get-text-property (point) 'video-url)
    (user-error "No video at point"))
  (let* ((url (get-text-property (point) 'video-url))
         (direct-path (get-text-property (point) 'video-direct-path))
         (media-key (get-text-property (point) 'video-media-key))
         (mimetype (get-text-property (point) 'video-mimetype))
         (file-enc-sha256 (get-text-property (point) 'video-file-enc-sha256))
         (file-sha256 (get-text-property (point) 'video-file-sha256))
         (file-length (get-text-property (point) 'video-file-length))
         ;; Check if file already exists
         (file-id (if file-sha256
                      (replace-regexp-in-string "[^a-zA-Z0-9]" "" file-sha256)
                    (format "%d" (random 1000000))))
         (extension (cond
                     ((string-match "video/mp4" mimetype) ".mp4")
                     ((string-match "video/quicktime" mimetype) ".mov")
                     ((string-match "video/x-matroska" mimetype) ".mkv")
                     ((string-match "video/webm" mimetype) ".webm")
                     (t ".mp4")))
         (media-dir (expand-file-name "media" (wasabi-data-dir)))
         (media-file (expand-file-name (concat file-id extension) media-dir)))
    (unless (file-directory-p media-dir)
      (make-directory media-dir t))
    (if (file-exists-p media-file)
        ;; File already downloaded, just open it
        (wasabi-chat--open-video-externally media-file)
      ;; Download the video
      (message "Downloading video...")
      (with-current-buffer (wasabi--buffer)
        (wasabi--send-download-video-request
         :url url
         :direct-path direct-path
         :media-key media-key
         :mimetype mimetype
         :file-enc-sha256 file-enc-sha256
         :file-sha256 file-sha256
         :file-length file-length
         :on-success (lambda (response)
                       (message "Downloading video... done")
                       (wasabi-chat--save-and-play-video
                        :data-url (map-elt response 'Data)
                        :mimetype mimetype
                        :file-sha256 file-sha256))
         :on-failure (lambda (_error)
                       (message "Failed to download video")))))))

(cl-defun wasabi-chat--save-and-play-video (&key data-url mimetype file-sha256)
  "Save video to media directory and open with external player.
DATA-URL is the base64-encoded data URL from the backend.
MIMETYPE is the video MIME type.
FILE-SHA256 is used to create a unique filename."
  (unless data-url
    (error ":data-url is required"))
  ;; Extract base64 data from data URL
  (unless (string-match "data:[^;]+;base64,\\(.*\\)" data-url)
    (error "Invalid data URL format"))
  (let* ((base64-data (match-string 1 data-url))
         (video-data (base64-decode-string base64-data))
         ;; Use fileSHA256 (base64) as unique identifier, sanitize for filename
         (file-id (if file-sha256
                      (replace-regexp-in-string "[^a-zA-Z0-9]" "" file-sha256)
                    (format "%d" (random 1000000))))
         ;; Determine extension from mimetype
         (extension (cond
                     ((string-match "video/mp4" mimetype) ".mp4")
                     ((string-match "video/quicktime" mimetype) ".mov")
                     ((string-match "video/x-matroska" mimetype) ".mkv")
                     ((string-match "video/webm" mimetype) ".webm")
                     (t ".mp4")))
         (media-dir (expand-file-name "media" (wasabi-data-dir)))
         (temp-file (expand-file-name (concat file-id extension) media-dir)))
    ;; Ensure media directory exists
    (unless (file-directory-p media-dir)
      (make-directory media-dir t))
    ;; Write video data to file
    (let ((coding-system-for-write 'binary))
      (with-temp-file temp-file
        (set-buffer-multibyte nil)
        (insert video-data)))
    (wasabi-chat--open-video-externally temp-file)))

(defun wasabi-chat--open-video-externally (file-path)
  "Open video FILE-PATH with configured or system default player."
  (if wasabi-video-player-function
      (funcall wasabi-video-player-function file-path)
    (cond
     ;; macOS
     ((eq system-type 'darwin)
      (start-process "open-video" nil "open" file-path))
     ;; Linux
     ((eq system-type 'gnu/linux)
      (start-process "open-video" nil "xdg-open" file-path))
     ;; Windows: shell-execute avoids cmd.exe interpreting &, % and ().
     ((eq system-type 'windows-nt)
      (w32-shell-execute "open" (convert-standard-filename file-path)))
     ;; Fallback
     (t
      (browse-url-of-file file-path)))))

(defun wasabi-chat-view-image-at-point ()
  "View the full image at point in a *Wasabi photo* buffer."
  (interactive)
  (unless (get-text-property (point) 'image-url)
    (user-error "No image at point"))
  (let* ((url (get-text-property (point) 'image-url))
         (direct-path (get-text-property (point) 'image-direct-path))
         (media-key (get-text-property (point) 'image-media-key))
         (mimetype (get-text-property (point) 'image-mimetype))
         (file-enc-sha256 (get-text-property (point) 'image-file-enc-sha256))
         (file-sha256 (get-text-property (point) 'image-file-sha256))
         (file-length (get-text-property (point) 'image-file-length))
         (width (get-text-property (point) 'image-width))
         (height (get-text-property (point) 'image-height))
         ;; Check if file already exists in cache
         (file-id (if file-sha256
                      (replace-regexp-in-string "[^a-zA-Z0-9]" "" file-sha256)
                    (format "%d" (random 1000000))))
         (extension (cond
                     ((string-match "image/jpeg" mimetype) ".jpg")
                     ((string-match "image/png" mimetype) ".png")
                     ((string-match "image/gif" mimetype) ".gif")
                     ((string-match "image/webp" mimetype) ".webp")
                     (t ".jpg")))
         (media-dir (expand-file-name "media" (wasabi-data-dir)))
         (cached-file (expand-file-name (concat file-id extension) media-dir)))
    ;; Ensure media directory exists
    (unless (file-directory-p media-dir)
      (make-directory media-dir t))
    (if (file-exists-p cached-file)
        ;; File already cached, display it directly
        (wasabi-chat--display-cached-image cached-file width height)
      ;; Download the image
      (message "Downloading image...")
      (with-current-buffer (wasabi--buffer)
        (wasabi--send-download-image-request
         :url url
         :direct-path direct-path
         :media-key media-key
         :mimetype mimetype
         :file-enc-sha256 file-enc-sha256
         :file-sha256 file-sha256
         :file-length file-length
         :on-success (lambda (response)
                       (message "Downloading image... done")
                       (wasabi-chat--save-and-display-image
                        :data-url (map-elt response 'Data)
                        :mimetype mimetype
                        :file-path cached-file
                        :width width
                        :height height))
         :on-failure (lambda (_error)
                       (message "Failed to download image")))))))

(defun wasabi-chat--sticker-cache-file (file-sha256 mimetype)
  "Return where the sticker identified by FILE-SHA256 is cached.

MIMETYPE decides the extension; stickers are WebP unless WhatsApp says
otherwise.  Returns nil when there is no FILE-SHA256 to name it by."
  (when (and file-sha256 (not (string-empty-p file-sha256)))
    (let ((extension (cond
                      ((null mimetype) ".webp")
                      ((string-match-p "image/png" mimetype) ".png")
                      ((string-match-p "image/gif" mimetype) ".gif")
                      ((string-match-p "image/jpeg" mimetype) ".jpg")
                      (t ".webp"))))
      (expand-file-name (concat (replace-regexp-in-string "[^a-zA-Z0-9]" ""
                                                          file-sha256)
                                extension)
                        (expand-file-name "media" (wasabi-data-dir))))))

(defun wasabi-chat--scale-image (data type)
  "Return an image of DATA of TYPE, scaled to fit a sticker.

Stickers are drawn directly rather than wrapped in SVG the way image
and video thumbnails are: they are already transparent cut-outs with
nothing to round off, and the wrapper would flatten an animated one."
  (condition-case err
      (when (image-type-available-p type)
        (create-image data type t
                      :max-width wasabi-chat-sticker-size
                      :max-height wasabi-chat-sticker-size))
    (error
     (wasabi--log "Couldn't render sticker: %s" (error-message-string err))
     nil)))

(defun wasabi-chat--sticker-image (file-path)
  "Return an image of the sticker cached at FILE-PATH, or nil."
  (when (and file-path (file-exists-p file-path))
    (let ((data (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file-path)
                  (buffer-string))))
      (wasabi-chat--scale-image data (wasabi-chat--image-type file-path data)))))

(defvar wasabi-chat--stickers-fetching (make-hash-table :test 'equal)
  "Stickers with a download in flight this session, keyed by file hash.")

(defun wasabi-chat--sticker-regions ()
  "Return the (BEGIN . END) of every sticker shown in the current buffer."
  (let ((regions '())
        (position (point-min)))
    (while (setq position (text-property-not-all position (point-max)
                                                 'sticker-url nil))
      (let ((end (or (next-single-property-change position 'sticker-url)
                     (point-max))))
        (push (cons position end) regions)
        (setq position end)))
    (nreverse regions)))

(defun wasabi-chat--apply-sticker-image (file-sha256 image)
  "Draw IMAGE over every FILE-SHA256 placeholder in this buffer."
  (let ((inhibit-read-only t))
    (dolist (region (wasabi-chat--sticker-regions))
      (when (equal (get-text-property (car region) 'sticker-file-sha256)
                   file-sha256)
        ;; A text property, not a re-render: the placeholder keeps its
        ;; keymap, so RET still opens the sticker at full size.
        (put-text-property (car region) (cdr region) 'display image)))
    (wasabi-chat--animate-stickers)))

(defun wasabi-chat--show-sticker (file-sha256 file-path)
  "Draw the sticker cached at FILE-PATH over every FILE-SHA256 placeholder."
  (when-let ((image (wasabi-chat--sticker-image file-path)))
    (wasabi-chat--apply-sticker-image file-sha256 image)))

(defun wasabi-chat--show-sticker-everywhere (file-sha256 file-path)
  "Draw sticker FILE-SHA256 at FILE-PATH in every live chat buffer."
  (when-let ((image (wasabi-chat--sticker-image file-path)))
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq major-mode 'wasabi-chat-mode)
            (wasabi-chat--apply-sticker-image file-sha256 image)))))))

;;; Animated stickers

(defun wasabi-chat--sticker-images ()
  "Return the images of the stickers drawn in this buffer.
Each image once, even where it is drawn twice; but two images of the
same sticker are two, as each needs its own animation."
  (seq-uniq
   (delq nil (mapcar (lambda (region)
                       (let ((display (get-text-property (car region) 'display)))
                         (and (eq (car-safe display) 'image) display)))
                     (wasabi-chat--sticker-regions)))
   #'eq))

(defvar-local wasabi-chat--stickers-played nil
  "The sticker images in this chat that have had their turn to play.")

(defun wasabi-chat--animate-stickers ()
  "Play the animated stickers newly drawn in this chat, for a while.

Each plays once, for `wasabi-chat-animate-stickers' seconds, from its
first frame: when the chat opens, which draws them all afresh, or when
it arrives.  Drawing the chat again for anything else leaves the ones
that have played alone."
  (when (derived-mode-p 'wasabi-chat-mode)
    (let ((images (wasabi-chat--sticker-images))
          (played (or wasabi-chat--stickers-played
                      (setq wasabi-chat--stickers-played
                            (make-hash-table :test 'eq :weakness 'key)))))
      ;; Turned off, or drawn over since: a redraw puts a new image in
      ;; place and would leave the old one playing where nobody sees it.
      (dolist (timer (wasabi-chat--animation-timers))
        (unless (and wasabi-chat-animate-stickers
                     (memq (car (timer--args timer)) images))
          (cancel-timer timer)))
      (when (numberp wasabi-chat-animate-stickers)
        (dolist (image images)
          (unless (gethash image played)
            (puthash image t played)
            (when (ignore-errors (image-multi-frame-p image))
              (image-animate image 0 wasabi-chat-animate-stickers))))))))

(defun wasabi-chat--animation-timers (&optional buffer)
  "Return timers playing images that were started in BUFFER.
BUFFER defaults to the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (seq-filter (lambda (timer)
                  (and (eq (timer--function timer) #'image-animate-timeout)
                       (eq (plist-get (cdr (car-safe (timer--args timer)))
                                      :animate-buffer)
                           buffer)))
                timer-list)))

(defun wasabi-chat--stop-photo-animation ()
  "Cancel image animations running in the current buffer."
  (dolist (timer (wasabi-chat--animation-timers (current-buffer)))
    (cancel-timer timer)))

(defun wasabi-chat--sync-animations (&optional _frame)
  "Bring every chat's stickers in line with `wasabi-chat-animate-stickers'."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'wasabi-chat-mode)
      (with-current-buffer buffer
        (wasabi-chat--animate-stickers)))))

(defvar wasabi-chat--animate-seconds 10
  "How long stickers play for once turned back on.")

(defun wasabi-chat-toggle-sticker-animation ()
  "Hold animated stickers still, or play them again.

Turned on, every chat's stickers play once more.  Lasts for this
session.  Customize `wasabi-chat-animate-stickers' to change what wasabi
starts with."
  (interactive)
  (if wasabi-chat-animate-stickers
      (setq wasabi-chat--animate-seconds wasabi-chat-animate-stickers
            wasabi-chat-animate-stickers nil)
    (setq wasabi-chat-animate-stickers wasabi-chat--animate-seconds)
    (dolist (buffer (buffer-list))
      (when (eq (buffer-local-value 'major-mode buffer) 'wasabi-chat-mode)
        (with-current-buffer buffer
          (setq wasabi-chat--stickers-played nil)))))
  (wasabi-chat--sync-animations)
  (message "Wasabi sticker animation %s"
           (if wasabi-chat-animate-stickers "on" "off")))

(defun wasabi-chat--load-stickers ()
  "Fetch the stickers shown in this buffer that are not cached yet.

Stickers usually arrive without a preview, and a sticker is the message
rather than an attachment to it, so they are fetched as soon as the chat
is on screen instead of waiting to be asked for."
  (when (get-buffer "*Wasabi*")
    (let ((pending (make-hash-table :test 'equal))
          (drawn (make-hash-table :test 'equal)))
      (dolist (region (wasabi-chat--sticker-regions))
        (let* ((position (car region))
               (file-sha256 (get-text-property position 'sticker-file-sha256))
               (mimetype (get-text-property position 'sticker-mimetype))
               (url (get-text-property position 'sticker-url))
               (cache-file (wasabi-chat--sticker-cache-file file-sha256 mimetype)))
          ;; Already drawn (by parse or a previous load): decoding every
          ;; cached sticker again on each message made sending crawl in
          ;; chats with lots of stickers.
          (unless (eq (car-safe (get-text-property position 'display)) 'image)
            (when cache-file
              (cond
               ;; The file is the truth: a cached sticker is drawn now even
               ;; if another chat fetched it while this one was waiting.
               ((file-exists-p cache-file)
                (unless (gethash file-sha256 drawn)
                  (puthash file-sha256 t drawn)
                  (wasabi-chat--show-sticker file-sha256 cache-file)))
               ((and url
                     (not (gethash file-sha256 pending))
                     (not (gethash file-sha256 wasabi-chat--stickers-fetching)))
                (puthash file-sha256 t pending)
                (puthash file-sha256 t wasabi-chat--stickers-fetching)
                (wasabi-chat--fetch-sticker
                 :file-sha256 file-sha256
                 :cache-file cache-file
                 :url url
                 :direct-path (get-text-property position 'sticker-direct-path)
                 :media-key (get-text-property position 'sticker-media-key)
                 :mimetype mimetype
                 :file-enc-sha256 (get-text-property position
                                                     'sticker-file-enc-sha256)
                 :file-length (get-text-property position 'sticker-file-length))))))))
      ;; Those already cached were drawn as the chat was.
      (wasabi-chat--animate-stickers))))

(cl-defun wasabi-chat--fetch-sticker (&key file-sha256 cache-file url
                                           direct-path media-key mimetype
                                           file-enc-sha256 file-length)
  "Download the sticker at URL and draw it wherever it is shown.

Saves it at CACHE-FILE, named after FILE-SHA256, so later chats draw it
without asking again."
  (when url
    (with-current-buffer (wasabi--buffer)
      (wasabi--send-download-image-request
       :url url
       :direct-path direct-path
       :media-key media-key
       :mimetype (or mimetype "image/webp")
       :file-enc-sha256 file-enc-sha256
       :file-sha256 file-sha256
       :file-length file-length
       :on-success
       (lambda (response)
         (remhash file-sha256 wasabi-chat--stickers-fetching)
         (when-let ((data-url (map-elt response 'Data)))
           (if (wasabi-chat--save-media data-url cache-file)
               ;; Any chat showing this sticker gets it now, including one
               ;; opened while the download was in flight.
               (wasabi-chat--show-sticker-everywhere file-sha256 cache-file)
             (wasabi--log "Couldn't save sticker %s" cache-file))))
       :on-failure
       (lambda (error)
         (remhash file-sha256 wasabi-chat--stickers-fetching)
         (wasabi--log "Failed to download sticker: %s"
                      (or (map-elt error 'message) "unknown")))))))

(defun wasabi-chat--save-media (data-url file-path)
  "Write the base64 payload of DATA-URL to FILE-PATH.

Returns non-nil on success."
  (when (and data-url (string-match "data:[^;]+;base64,\\(.*\\)" data-url))
    (let ((data (ignore-errors
                  (base64-decode-string (match-string 1 data-url)))))
      (when data
        (make-directory (file-name-directory file-path) t)
        (let ((coding-system-for-write 'binary))
          (with-temp-file file-path
            (set-buffer-multibyte nil)
            (insert data)))
        t))))

(defun wasabi-chat-view-sticker-at-point ()
  "View the full sticker at point in a *Wasabi photo* buffer.

Stickers are downloaded through the image endpoint: WhatsApp derives
their media keys the same way it does an image's."
  (interactive)
  (unless (get-text-property (point) 'sticker-url)
    (user-error "No sticker at point"))
  (let* ((url (get-text-property (point) 'sticker-url))
         (direct-path (get-text-property (point) 'sticker-direct-path))
         (media-key (get-text-property (point) 'sticker-media-key))
         (mimetype (or (get-text-property (point) 'sticker-mimetype) "image/webp"))
         (file-enc-sha256 (get-text-property (point) 'sticker-file-enc-sha256))
         (file-sha256 (get-text-property (point) 'sticker-file-sha256))
         (file-length (get-text-property (point) 'sticker-file-length))
         (width (get-text-property (point) 'sticker-width))
         (height (get-text-property (point) 'sticker-height))
         (media-dir (expand-file-name "media" (wasabi-data-dir)))
         (cached-file (or (wasabi-chat--sticker-cache-file file-sha256 mimetype)
                          (expand-file-name (format "%d.webp" (random 1000000))
                                            media-dir))))
    ;; Ensure media directory exists
    (unless (file-directory-p media-dir)
      (make-directory media-dir t))
    (if (file-exists-p cached-file)
        ;; File already cached, display it directly
        (wasabi-chat--display-cached-image cached-file width height)
      ;; Download the sticker
      (message "Downloading sticker...")
      (with-current-buffer (wasabi--buffer)
        (wasabi--send-download-image-request
         :url url
         :direct-path direct-path
         :media-key media-key
         :mimetype mimetype
         :file-enc-sha256 file-enc-sha256
         :file-sha256 file-sha256
         :file-length file-length
         :on-success (lambda (response)
                       (message "Downloading sticker... done")
                       (wasabi-chat--save-and-display-image
                        :data-url (map-elt response 'Data)
                        :mimetype mimetype
                        :file-path cached-file
                        :width width
                        :height height))
         :on-failure (lambda (error)
                       (wasabi--log "Failed to download sticker: %s"
                                    (or (map-elt error 'message) "unknown"))
                       (message "Failed to download sticker")))))))

(defun wasabi-chat--image-type (file-path data)
  "Return the image type of DATA, which was read from FILE-PATH.

Prefers what the data itself says it is, since the extension only
records what WhatsApp claimed the MIME type was."
  (or (ignore-errors (image-type-from-data data))
      (cond
       ((string-suffix-p ".jpg" file-path) 'jpeg)
       ((string-suffix-p ".png" file-path) 'png)
       ((string-suffix-p ".gif" file-path) 'gif)
       ((string-suffix-p ".webp" file-path) 'webp)
       (t 'jpeg))))

(cl-defun wasabi-chat--display-cached-image (file-path width height)
  "Display cached image from FILE-PATH."
  (ignore width height)
  (let* ((image-data (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file-path)
                       (buffer-string)))
         (image-type (wasabi-chat--image-type file-path image-data))
         (photo-buffer (get-buffer-create "*Wasabi photo*")))
    (unless (image-type-available-p image-type)
      ;; Animated stickers are WebP, which not every Emacs is built with.
      (user-error "This Emacs cannot display %s images (saved to %s)"
                  image-type file-path))
    (with-current-buffer photo-buffer
      (wasabi-chat--stop-photo-animation)
      (add-hook 'kill-buffer-hook #'wasabi-chat--stop-photo-animation nil t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (fundamental-mode)
        (setq buffer-read-only t)
        (local-set-key (kbd "q") #'quit-window)
        (insert (propertize "q" 'face 'help-key-binding) " to close")
        (insert "\n\n")))
    (switch-to-buffer photo-buffer)
    ;; Calculate max dimensions based on window size
    (let* ((win-width (window-pixel-width))
           (win-height (window-pixel-height))
           (max-height (- win-height 60))
           (max-width win-width)
           (image-position nil)
           (image (create-image image-data image-type t
                                :max-width max-width
                                :max-height max-height)))
      (with-current-buffer photo-buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (setq image-position (point))
          (insert (propertize "🌄" 'display image))
          (insert "\n")
          (goto-char (point-min))))
      ;; Animated stickers and GIFs play on their own, looping.  POSITION
      ;; lets Emacs stop them once the image is no longer displayed.
      (when (image-multi-frame-p image)
        (image-animate image nil t image-position)))))

(cl-defun wasabi-chat--save-and-display-image (&key data-url mimetype file-path width height)
  "Save image to FILE-PATH and display it.
DATA-URL is the base64-encoded data URL from the backend.
MIMETYPE is the image MIME type.
FILE-PATH is where to save the cached image."
  (ignore mimetype)
  (unless data-url
    (error ":data-url is required"))
  ;; Extract base64 data from data URL
  (unless (string-match "data:[^;]+;base64,\\(.*\\)" data-url)
    (error "Invalid data URL format"))
  ;; Save to cache
  (let ((coding-system-for-write 'binary))
    (with-temp-file file-path
      (set-buffer-multibyte nil)
      (insert (base64-decode-string (match-string 1 data-url)))))
  ;; Display it
  (wasabi-chat--display-cached-image file-path width height))

(cl-defun wasabi-chat--display-image-in-buffer (&key data-url mimetype width height)
  "Display image in *Wasabi photo* buffer.
DATA-URL is the base64-encoded data URL from the backend.
MIMETYPE is the image MIME type."
  (ignore width height)
  (unless data-url
    (error ":data-url is required"))
  ;; Extract base64 data from data URL (format: "data:image/jpeg;base64,...")
  (unless (string-match "data:[^;]+;base64,\\(.*\\)" data-url)
    (error "Invalid data URL format"))
  (let* ((base64-data (match-string 1 data-url))
         (image-data (base64-decode-string base64-data))
         (image-type (cond
                      ((string-match "image/jpeg" mimetype) 'jpeg)
                      ((string-match "image/png" mimetype) 'png)
                      ((string-match "image/gif" mimetype) 'gif)
                      ((string-match "image/webp" mimetype) 'imagemagick)
                      (t 'imagemagick)))
         (photo-buffer (get-buffer-create "*Wasabi photo*")))
    (with-current-buffer photo-buffer
      (wasabi-chat--stop-photo-animation)
      (add-hook 'kill-buffer-hook #'wasabi-chat--stop-photo-animation nil t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (fundamental-mode)
        (setq buffer-read-only t)
        (local-set-key (kbd "q") #'quit-window)
        (insert (propertize "q" 'face 'help-key-binding) " to close")
        (insert "\n\n")))
    (switch-to-buffer photo-buffer)
    ;; Calculate max dimensions based on window size (after switching to buffer)
    (let* ((win-width (window-pixel-width))
           (win-height (window-pixel-height))
           ;; Reserve some space for the header text
           (max-height (- win-height 60))
           (max-width win-width)
           ;; Create initial image to get actual dimensions
           (temp-image (create-image image-data image-type t))
           (image-size (image-size temp-image t))
           (actual-width (car image-size))
           (actual-height (cdr image-size))
           ;; Calculate scale factor to fit window
           (scale-x (/ (float max-width) actual-width))
           (scale-y (/ (float max-height) actual-height))
           (scale (min scale-x scale-y 1.0))
           ;; Create final scaled image
           (image (create-image image-data image-type t :scale scale)))
      (with-current-buffer photo-buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert (propertize "🌄" 'display image))
          (insert "\n")
          (goto-char (point-min)))))))

(cl-defun wasabi-chat--create-rounded-image (&key image-data image-type max-width max-height corner-radius padding-top padding-bottom padding-leading padding-trailing is-video)
  "Create an SVG image with rounded corners containing IMAGE-DATA.
IMAGE-DATA is the raw image data.
IMAGE-TYPE is the image type (jpeg, png, etc.).
MAX-WIDTH and MAX-HEIGHT are the maximum dimensions (excluding padding).
CORNER-RADIUS is the radius for rounded corners.
PADDING-TOP is the top padding (default 0).
PADDING-BOTTOM is the bottom padding (default 0).
PADDING-LEADING is the left padding (default 0).
PADDING-TRAILING is the right padding (default 0).
IS-VIDEO if non-nil, overlays a play button on the thumbnail."
  (let* ((base64-data (base64-encode-string image-data))
         (pad-top (or padding-top 0))
         (pad-bottom (or padding-bottom 0))
         (pad-leading (or padding-leading 0))
         (pad-trailing (or padding-trailing 0))
         ;; Get actual image dimensions
         (temp-image (create-image image-data image-type t))
         (image-size (image-size temp-image t))
         (actual-width (car image-size))
         (actual-height (cdr image-size))
         ;; Calculate scaled dimensions that fit within max-width/max-height while preserving aspect ratio
         (scale-x (/ (float max-width) actual-width))
         (scale-y (/ (float max-height) actual-height))
         (scale (min scale-x scale-y 1.0)) ; Don't scale up, only down
         (display-width (floor (* actual-width scale)))
         (display-height (floor (* actual-height scale)))
         ;; Adjust corner radius to match actual display size (don't use full radius on tiny images)
         (adjusted-radius (min corner-radius (/ display-width 4) (/ display-height 4)))
         (clip-id (format "rounded-%d" (random 1000000)))
         (play-button (when is-video
                        (let* ((center-x (/ display-width 2))
                               (center-y (/ display-height 2))
                               ;; Circle radius: 40% of smaller dimension
                               (circle-radius (* 0.4 (min display-width display-height)))
                               ;; Triangle size: 40% of circle radius
                               (triangle-size (* 0.4 circle-radius))
                               ;; Triangle points (equilateral-ish, pointing right)
                               (tri-left-x (- center-x (* triangle-size 0.5)))
                               (tri-right-x (+ center-x triangle-size))
                               (tri-top-y (- center-y (* triangle-size 0.866))) ; sqrt(3)/2 ≈ 0.866
                               (tri-bottom-y (+ center-y (* triangle-size 0.866))))
                          (format "  <g transform=\"translate(%d,%d)\">
    <circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"rgba(0,0,0,0.6)\"/>
    <polygon points=\"%.1f,%.1f %.1f,%.1f %.1f,%.1f\" fill=\"white\"/>
  </g>"
                                  pad-leading pad-top
                                  center-x center-y circle-radius
                                  tri-left-x tri-top-y
                                  tri-right-x center-y
                                  tri-left-x tri-bottom-y))))
         (svg-template (format
                        "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\">
  <defs>
    <clipPath id=\"%s\">
      <rect x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" rx=\"%d\" ry=\"%d\"/>
    </clipPath>
  </defs>
  <g transform=\"translate(%d,%d)\" clip-path=\"url(#%s)\">
    <image xlink:href=\"data:image/%s;base64,%s\" x=\"0\" y=\"0\" width=\"%d\" height=\"%d\"/>
  </g>
%s</svg>"
                        (+ display-width pad-leading pad-trailing) (+ display-height pad-top pad-bottom)
                        clip-id
                        display-width display-height adjusted-radius adjusted-radius
                        pad-leading pad-top clip-id
                        (symbol-name image-type) base64-data
                        display-width display-height
                        (or play-button ""))))
    (create-image svg-template 'svg t)))

(provide 'wasabi-chat)
;;; wasabi-chat.el ends here
