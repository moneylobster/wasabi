;;; wasabi-chat-test.el --- Tests for wasabi-chat  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;
;;   emacs -Q --batch -L . -L <acp-dir> -l wasabi-chat-test.el \
;;         -f ert-run-tests-batch-and-exit
;;
;; Note that thumbnail rendering is not covered: `create-image' and
;; `image-size' need a display, which batch mode has not got.

;;; Code:

(require 'ert)
(require 'wasabi)
(require 'wasabi-test-helpers)

;;; Stickers

(defun wasabi-chat-test--sticker-message (&rest overrides)
  "Build a protocol sticker message, merging OVERRIDES into stickerMessage."
  `((stickerMessage . ,(append
                        overrides
                        '((URL . "https://mmg.whatsapp.net/enc-sticker")
                          (directPath . "/v/t62.1/sticker.enc")
                          (mediaKey . "c3RpY2tlcm1lZGlha2V5")
                          (mimetype . "image/webp")
                          (fileEncSHA256 . "ZW5jc2hhMjU2")
                          (fileSHA256 . "c2hhMjU2Lw==")
                          (fileLength . 12345)
                          (width . 512)
                          (height . 512))))))

(ert-deftest wasabi-chat-test-sticker-content-carries-media-metadata ()
  (let ((content (wasabi-chat--parse-content
                  (wasabi-chat-test--sticker-message))))
    (should (equal (substring-no-properties content) "[sticker]"))
    ;; Everything the download needs travels with the text.
    (should (equal (get-text-property 0 'sticker-url content)
                   "https://mmg.whatsapp.net/enc-sticker"))
    (should (equal (get-text-property 0 'sticker-direct-path content)
                   "/v/t62.1/sticker.enc"))
    (should (equal (get-text-property 0 'sticker-media-key content)
                   "c3RpY2tlcm1lZGlha2V5"))
    (should (equal (get-text-property 0 'sticker-mimetype content) "image/webp"))
    (should (equal (get-text-property 0 'sticker-file-enc-sha256 content)
                   "ZW5jc2hhMjU2"))
    (should (equal (get-text-property 0 'sticker-file-sha256 content)
                   "c2hhMjU2Lw=="))
    (should (equal (get-text-property 0 'sticker-file-length content) 12345))
    (should (equal (get-text-property 0 'sticker-width content) 512))
    (should (equal (get-text-property 0 'sticker-height content) 512))))

(ert-deftest wasabi-chat-test-stickers-keep-their-own-metadata ()
  ;; Several stickers not fetched yet, parsed before any is drawn, as a
  ;; chat's history is: each must still say which sticker it is.
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (first (wasabi-chat--parse-content
                 (wasabi-chat-test--sticker-message
                  '(fileSHA256 . "Zmlyc3Q=") '(URL . "https://first"))))
         (second (wasabi-chat--parse-content
                  (wasabi-chat-test--sticker-message
                   '(fileSHA256 . "c2Vjb25k") '(URL . "https://second")))))
    (should-not (eq first second))
    (should (equal (get-text-property 0 'sticker-file-sha256 first) "Zmlyc3Q="))
    (should (equal (get-text-property 0 'sticker-url first) "https://first"))
    (should (equal (get-text-property 0 'sticker-file-sha256 second) "c2Vjb25k"))))

(ert-deftest wasabi-chat-test-sticker-is-actionable ()
  (let ((content (wasabi-chat--parse-content
                  (wasabi-chat-test--sticker-message))))
    ;; A keymap is what makes TAB land on it and RET open it.
    (should (get-text-property 0 'keymap content))
    (should (eq (get-text-property 0 'mouse-face content) 'highlight))))

(ert-deftest wasabi-chat-test-sticker-renders-as-text-until-fetched ()
  ;; Sticker messages carry no thumbnail, so one we have not fetched has
  ;; nothing to show yet.  It still has to render, and stay actionable.
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (content (wasabi-chat--parse-content
                   (wasabi-chat-test--sticker-message))))
    (should (equal (substring-no-properties content) "[sticker]"))
    (should-not (get-text-property 0 'display content))
    (should (get-text-property 0 'keymap content))))

(ert-deftest wasabi-chat-test-sticker-renders-inline-once-cached ()
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (cache-file (wasabi-chat--sticker-cache-file "c2hhMjU2Lw==" "image/png")))
    (make-directory (file-name-directory cache-file) t)
    (wasabi-chat-test--write-png cache-file)
    (let ((content (wasabi-chat--parse-content
                    (wasabi-chat-test--sticker-message
                     (cons 'mimetype "image/png")))))
      ;; Fetched once, shown inline from then on.
      (should (eq (car (get-text-property 0 'display content)) 'image))
      (should (get-text-property 0 'keymap content)))))

;;; Fetching stickers into a rendered chat

(defconst wasabi-chat-test--png
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg=="
  "A 1x1 transparent PNG, base64 encoded.")

(defun wasabi-chat-test--write-png (file-path)
  "Write a tiny valid PNG to FILE-PATH."
  (make-directory (file-name-directory file-path) t)
  (let ((coding-system-for-write 'binary))
    (with-temp-file file-path
      (set-buffer-multibyte nil)
      (insert (base64-decode-string wasabi-chat-test--png)))))

(ert-deftest wasabi-chat-test-sticker-cache-file-naming ()
  (let ((wasabi-data-dir (wasabi-test--temp-dir)))
    ;; Named by content hash, so the same sticker is fetched once no
    ;; matter how many chats it turns up in.
    (should (equal (file-name-nondirectory
                    (wasabi-chat--sticker-cache-file "ab/cd+12==" nil))
                   "abcd12.webp"))
    (should (equal (file-name-nondirectory
                    (wasabi-chat--sticker-cache-file "abcd" "image/png"))
                   "abcd.png"))
    ;; Nothing to name it by.
    (should-not (wasabi-chat--sticker-cache-file nil "image/webp"))
    (should-not (wasabi-chat--sticker-cache-file "" "image/webp"))))

(ert-deftest wasabi-chat-test-sticker-regions ()
  (with-temp-buffer
    (insert "before ")
    (insert (propertize "[sticker]" 'sticker-url "u1" 'sticker-file-sha256 "s1"))
    (insert " between ")
    (insert (propertize "[sticker]" 'sticker-url "u2" 'sticker-file-sha256 "s2"))
    (insert " after")
    (let ((regions (wasabi-chat--sticker-regions)))
      (should (equal (length regions) 2))
      (should (equal (buffer-substring-no-properties (car (nth 0 regions))
                                                     (cdr (nth 0 regions)))
                     "[sticker]"))
      (should (equal (get-text-property (car (nth 1 regions))
                                        'sticker-file-sha256)
                     "s2")))))

(ert-deftest wasabi-chat-test-show-sticker-draws-every-copy ()
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (cache-file (expand-file-name "s1.png" wasabi-data-dir)))
    (wasabi-chat-test--write-png cache-file)
    (with-temp-buffer
      (insert (propertize "[sticker]" 'sticker-url "u" 'sticker-file-sha256 "s1"))
      (insert " and again ")
      (insert (propertize "[sticker]" 'sticker-url "u" 'sticker-file-sha256 "s1"))
      (insert " but not ")
      (insert (propertize "[sticker]" 'sticker-url "u" 'sticker-file-sha256 "s2"))
      ;; The same sticker is drawn everywhere it appears, from one fetch.
      (wasabi-chat--show-sticker "s1" cache-file)
      (let ((regions (wasabi-chat--sticker-regions)))
        (should (eq (car (get-text-property (car (nth 0 regions)) 'display)) 'image))
        (should (eq (car (get-text-property (car (nth 1 regions)) 'display)) 'image))
        (should-not (get-text-property (car (nth 2 regions)) 'display))))))

(ert-deftest wasabi-chat-test-load-stickers-skips-already-drawn ()
  ;; Re-decoding every cached sticker on each incoming message made
  ;; sending crawl in chats with lots of stickers.
  (let ((wasabi-chat--stickers-fetching (make-hash-table :test 'equal))
        (wasabi (generate-new-buffer "*Wasabi*"))
        (drawn 0))
    (unwind-protect
        (with-temp-buffer
          (insert (propertize "[sticker]"
                              'sticker-url "https://example.com/s"
                              'sticker-file-sha256 "already-drawn"
                              'sticker-mimetype "image/png"
                              'display '(image :type png :data "x")))
          (cl-letf (((symbol-function 'wasabi-chat--show-sticker)
                     (lambda (&rest _) (setq drawn (1+ drawn))))
                    ((symbol-function 'wasabi-chat--animate-stickers) #'ignore))
            (wasabi-chat--load-stickers)
            (should (= drawn 0))))
      (when (buffer-live-p wasabi) (kill-buffer wasabi)))))

(ert-deftest wasabi-chat-test-sticker-download-draws-in-every-open-chat ()
  (let* ((wasabi-send-read-receipts nil)
         (wasabi-data-dir (wasabi-test--temp-dir))
         (wasabi-chat--stickers-fetching (make-hash-table :test 'equal))
         (p-data '((Info (Sender . "1@s.whatsapp.net")
                         (Timestamp . "2026-11-01T12:00:00Z")
                         (Chat . "2@s.whatsapp.net"))
                   (Message (stickerMessage (URL . "https://example.com/s")
                                            (mimetype . "image/png")
                                            (fileSHA256 . "shared-sticker")
                                            (fileLength . 8)))))
         (row (list (cons 'message_id "S1")
                    (cons 'chat_jid "2@s.whatsapp.net")
                    (cons 'sender_jid "1@s.whatsapp.net")
                    (cons 'timestamp "2026-11-01T12:00:00Z")
                    (cons 'data_json (json-encode p-data))))
         (messages (wasabi-chat--parse-messages
                    (list row) :chat-jid "2@s.whatsapp.net"))
         (buffers (list (generate-new-buffer "*sticker-chat-a*")
                        (generate-new-buffer "*sticker-chat-b*")))
         (requests 0)
         (finish nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'wasabi--send-download-image-request)
                     (lambda (&rest args)
                       (setq requests (1+ requests)
                             finish (plist-get args :on-success)))))
            (with-current-buffer (get-buffer-create "*Wasabi*")
              (wasabi-mode)
              (setq wasabi--state (wasabi--make-state :wasabi-buffer (current-buffer))))
            (dolist (buffer buffers)
              (with-current-buffer buffer
                (wasabi-chat-mode)
                (setq wasabi-chat--chat
                      (wasabi-chat--make-chat :chat-jid "2@s.whatsapp.net"))
                (wasabi-chat--refresh messages)))
            ;; Both chats show the sticker, but only one download is sent.
            (should (= requests 1))
            (funcall finish
                     (list (cons 'Data
                                 (concat "data:image/png;base64,"
                                         wasabi-chat-test--png))))
            ;; The chat opened while the download was in flight gets it too.
            (dolist (buffer buffers)
              (with-current-buffer buffer
                (should (eq (car-safe
                             (get-text-property
                              (car (car (wasabi-chat--sticker-regions)))
                              'display))
                            'image))))))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (when-let ((wasabi (get-buffer "*Wasabi*")))
        (kill-buffer wasabi)))))

(ert-deftest wasabi-chat-test-show-sticker-keeps-text-actionable ()
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (cache-file (expand-file-name "s1.png" wasabi-data-dir)))
    (wasabi-chat-test--write-png cache-file)
    (with-temp-buffer
      (insert (propertize "[sticker]"
                          'sticker-url "u"
                          'sticker-file-sha256 "s1"
                          'keymap (make-sparse-keymap)))
      (wasabi-chat--show-sticker "s1" cache-file)
      ;; Drawing over the placeholder must not cost it its bindings.
      (should (get-text-property (point-min) 'keymap))
      (should (get-text-property (point-min) 'sticker-url)))))

(ert-deftest wasabi-chat-test-save-media ()
  (let* ((wasabi-data-dir (wasabi-test--temp-dir))
         (file-path (expand-file-name "media/out.png" wasabi-data-dir)))
    (should (wasabi-chat--save-media
             (concat "data:image/png;base64," wasabi-chat-test--png)
             file-path))
    (should (file-exists-p file-path))
    (should (eq (wasabi-chat--image-type file-path
                                         (with-temp-buffer
                                           (set-buffer-multibyte nil)
                                           (insert-file-contents-literally file-path)
                                           (buffer-string)))
                'png))
    ;; Not a data URL.
    (should-not (wasabi-chat--save-media "https://example.com/x.png" file-path))
    (should-not (wasabi-chat--save-media nil file-path))))

(ert-deftest wasabi-chat-test-view-sticker-needs-a-sticker ()
  (with-temp-buffer
    (insert "no sticker here")
    (goto-char (point-min))
    (should-error (wasabi-chat-view-sticker-at-point) :type 'user-error)))

(ert-deftest wasabi-chat-test-other-media-still-parses ()
  ;; The sticker branch must not have shadowed its neighbours.
  (should (equal (wasabi-chat--parse-content '((conversation . "Hi"))) "Hi"))
  (should (equal (wasabi-chat--parse-content '((audioMessage . ((seconds . 3)))))
                 "[audio]"))
  (should (equal (wasabi-chat--parse-content '((documentMessage . ((title . "x")))))
                 "[document]"))
  (should (equal (wasabi-chat--parse-content '((reactionMessage . ((text . "x")))))
                 "[reaction]"))
  ;; One not known at all says what it is.
  (should (equal (wasabi-chat--parse-content '((somethingElse . t))) "[somethingElse]")))

(ert-deftest wasabi-chat-test-conditional-reveal-placeholder ()
  (should (equal (wasabi-chat--parse-content
                  '((conditionalRevealMessage
                     . ((conditionalRevealMessageType . 1)
                        (encIV . "iv")
                        (encPayload . "payload")
                        (revealKeyID . "rkid")))))
                 "[scheduled message]")))

(ert-deftest wasabi-chat-test-revealed-message-replaces-placeholder ()
  (let ((wasabi-send-read-receipts nil)
        (buffer (generate-new-buffer "*wasabi-reveal-test*"))
        (placeholder (wasabi-chat-test--render-message
                      "S1" "[scheduled message]"))
        (revealed (wasabi-chat-test--render-message "S1" "surprise!")))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh (list placeholder))
            (wasabi-chat--upsert-message revealed)
            (should (= (length (map-elt wasabi-chat--chat :messages)) 1))
            (should (equal (map-elt (car (map-elt wasabi-chat--chat :messages))
                                    :content)
                           "surprise!"))
            (should (string-match-p "surprise!" (buffer-string)))
            (should-not (string-match-p "\\[scheduled message\\]"
                                        (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-revealed-message-moves-to-scheduled-time ()
  (let* ((wasabi-send-read-receipts nil)
         (buffer (generate-new-buffer "*wasabi-reveal-test*"))
         (placeholder (let ((message (wasabi-chat-test--render-message
                                      "S1" "[scheduled message]")))
                        (map-put! message :timestamp "2026-11-01T10:00:00Z")
                        message))
         (other (let ((message (wasabi-chat-test--render-message
                                "M2" "between")))
                  (map-put! message :timestamp "2026-11-01T11:00:00Z")
                  message))
         (revealed (let ((message (wasabi-chat-test--render-message
                                   "S1" "late")))
                     (map-put! message :timestamp "2026-11-01T12:00:00Z")
                     message)))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh (list placeholder other))
            (wasabi-chat--upsert-message revealed)
            (should (equal (mapcar (lambda (m) (map-elt m :message-id))
                                   (map-elt wasabi-chat--chat :messages))
                           '("M2" "S1")))
            (should (< (string-match-p "between" (buffer-string))
                       (string-match-p "late" (buffer-string))))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-bad-thumbnail-falls-back-to-text ()
  ;; A corrupt thumbnail, or one that cannot be rendered without a
  ;; display, must not stop the whole chat history from parsing.
  (let ((content (wasabi-chat--parse-content
                  '((imageMessage . ((JPEGThumbnail . "not base64!!")
                                     (URL . "https://example.com/x")))))))
    (should (equal (substring-no-properties content) "[image]"))
    (should-not (get-text-property 0 'display content))))

(ert-deftest wasabi-chat-test-wrapped-reaction-is-collected ()
  (let* ((p-data '((Info (Sender . "1@s.whatsapp.net")
                         (Timestamp . "2026-11-01T12:00:00Z"))
                   (Message (ephemeralMessage
                             (message
                              (reactionMessage (key (ID . "M1")) (text . "x")))))))
         (row (list (cons 'message_id "R1")
                    (cons 'data_json (json-encode p-data))))
         (reactions (wasabi-chat--parse-reactions (list row))))
    (should (equal (map-elt reactions "M1")
                   '(((:emoji . "x") (:sender . "1")))))))

;;; Parsing stored history

(defun wasabi-chat-test--stored-message (id timestamp text)
  "A stored history row with ID, TIMESTAMP and TEXT."
  `((message_id . ,id)
    (chat_jid . "447123456789@s.whatsapp.net")
    (sender_jid . "447123456789@s.whatsapp.net")
    (message_type . "text")
    (timestamp . ,timestamp)
    (data_json . ,(json-encode
                   `((Info . ((ID . ,id)
                              (Chat . "447123456789@s.whatsapp.net")
                              (Sender . "447123456789@s.whatsapp.net")
                              (IsFromMe . :json-false)
                              (Timestamp . ,timestamp)))
                     (Message . ((conversation . ,text))))))))

(ert-deftest wasabi-chat-test-parse-history-parses-each-row-once ()
  (let* ((rows (list (wasabi-chat-test--stored-message
                      "M1" "2026-11-01T12:00:00Z" "first")
                     (wasabi-chat-test--stored-message
                      "M2" "2026-11-01T12:02:00Z" "third")
                     (wasabi-chat-test--stored-message
                      "M3" "2026-11-01T12:01:00Z" "second")))
         (json-calls 0)
         (time-calls 0)
         (wasabi-data-dir (make-temp-file "wasabi-parse-test" t))
         (wasabi-chat--changes (make-hash-table :test 'equal))
         (wasabi-send-read-receipts nil)
         (parse-json (symbol-function 'json-parse-string)))
    (unwind-protect
        (cl-letf (((symbol-function 'wasabi--save-jid-aliases-soon) #'ignore)
                  ((symbol-function 'json-parse-string)
                   (lambda (&rest args)
                     (setq json-calls (1+ json-calls))
                     (apply parse-json args)))
                  ((symbol-function 'wasabi--parse-timestamp)
                   (lambda (timestamp)
                     (setq time-calls (1+ time-calls))
                     (parse-iso8601-time-string timestamp))))
          (let ((messages (wasabi-chat--parse-messages
                           rows
                           :chat-jid "447123456789@s.whatsapp.net"
                           :contact-name "John")))
            ;; Each row's JSON and time are parsed once, however many
            ;; helpers in the pass want them.
            (should (= json-calls (length rows)))
            (should (= time-calls (length rows)))
            ;; Sorted by the stored timestamps, not the row order.
            (should (equal (mapcar (lambda (message)
                                     (map-elt message :message-id))
                                   messages)
                           '("M1" "M3" "M2")))
            (should (equal (mapcar (lambda (message)
                                     (map-elt message :content))
                                   messages)
                           '("first" "second" "third")))
            (should (equal (mapcar (lambda (message)
                                     (map-elt message :time))
                                   messages)
                           (mapcar #'parse-iso8601-time-string
                                   '("2026-11-01T12:00:00Z"
                                     "2026-11-01T12:01:00Z"
                                     "2026-11-01T12:02:00Z"))))))
      (delete-directory wasabi-data-dir t))))

;;; Mentions

(ert-deftest wasabi-chat-test-stored-mention-uses-contact-name ()
  (let* ((jid "5511999999999@s.whatsapp.net")
         (contacts (list (cons (intern jid) '((:full-name . "Ana Souza")))))
         (p-data `((Info . ((ID . "M1")
                            (Chat . "5511888888888@s.whatsapp.net")
                            (Sender . ,jid)
                            (Timestamp . "2026-11-01T12:00:00Z")))
                   (Message . ((extendedTextMessage
                                . ((text . "@5511999999999 hi")
                                   (contextInfo
                                    . ((mentionedJID . [,jid])))))))))
         (row `((message_id . "M1")
                (chat_jid . "5511888888888@s.whatsapp.net")
                (sender_jid . ,jid)
                (message_type . "text")
                (timestamp . "2026-11-01T12:00:00Z")
                (data_json . ,(json-encode p-data)))))
    (let ((message (wasabi-chat--parse-message
                    row
                    :chat-jid "5511888888888@s.whatsapp.net"
                    :contact-name "Group"
                    :contacts contacts)))
      (should (equal (map-elt message :content) "@Ana Souza hi")))))

(ert-deftest wasabi-chat-test-live-mention-uses-contact-name ()
  (let* ((jid "5511999999999@s.whatsapp.net")
         (contacts (list (cons (intern jid) '((:full-name . "Ana Souza")))))
         (parsed (wasabi-chat--parse-notification
                  :p-message `((extendedTextMessage
                                . ((text . "@5511999999999 hi")
                                   (contextInfo
                                    . ((mentionedJID . [,jid]))))))
                  :p-info `((Chat . "5511888888888@s.whatsapp.net")
                            (Sender . ,jid)
                            (PushName . "Ana")
                            (IsFromMe . nil)
                            (Timestamp . "2026-11-01T12:00:00Z")
                            (ID . "L1"))
                  :contact-name "Group"
                  :chat-jid "5511888888888@s.whatsapp.net"
                  :contacts contacts)))
    (should (equal (map-elt parsed :content) "@Ana Souza hi"))))

(ert-deftest wasabi-chat-test-mention-falls-back-to-push-name ()
  (let* ((jid "5511777777777@s.whatsapp.net")
         (wasabi--push-names-table (make-hash-table :test 'equal))
         (p-message `((extendedTextMessage
                       . ((text . "@5511777777777 hi")
                          (contextInfo . ((mentionedJID . [,jid]))))))))
    (wasabi--learn-push-name jid "Beto")
    (should (equal (wasabi-chat--mention-names
                    (wasabi-chat--parse-content p-message)
                    p-message
                    nil)
                   "@~Beto hi"))))

(ert-deftest wasabi-chat-test-mention-needs-context ()
  ;; A stray @number is text, not a mention.
  (should (equal (wasabi-chat--mention-names
                  "@5511999999999 hi"
                  '((extendedTextMessage . ((text . "@5511999999999 hi"))))
                  nil)
                 "@5511999999999 hi")))

;;; Incremental rendering

(defun wasabi-chat-test--render-message (id content)
  "A simple internal message with ID and CONTENT."
  (list (cons :message-id id)
        (cons :sender-name "A")
        (cons :timestamp "2026-11-01T12:00:00Z")
        (cons :content content)))

(ert-deftest wasabi-chat-test-opens-at-newest-chunk ()
  (let ((wasabi-chat-render-chunk-size 1)
        (wasabi-send-read-receipts nil)
        (buffer (generate-new-buffer "*wasabi-render-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh
             (list (wasabi-chat-test--render-message "M1" "one")
                   (wasabi-chat-test--render-message "M2" "two")
                   (wasabi-chat-test--render-message "M3" "three")))
            (wasabi-chat--cancel-render-timer)
            ;; The latest message is there immediately; older ones are
            ;; prepended afterwards in order.
            (should (string-match-p "three" (buffer-string)))
            (should-not (string-match-p "two" (buffer-string)))
            (should (= (length wasabi-chat--render-pending) 2))
            (wasabi-chat--render-step)
            (should (string-match-p "two" (buffer-string)))
            (should-not (string-match-p "one" (buffer-string)))
            (should (< (string-match-p "two" (buffer-string))
                       (string-match-p "three" (buffer-string))))
            (wasabi-chat--render-step)
            (should (string-match-p "one" (buffer-string)))
            (should (< (string-match-p "one" (buffer-string))
                       (string-match-p "two" (buffer-string))))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-live-message-appends-during-history-render ()
  (let ((wasabi-chat-render-chunk-size 1)
        (wasabi-send-read-receipts nil)
        (buffer (generate-new-buffer "*wasabi-render-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh
             (list (wasabi-chat-test--render-message "M1" "one")
                   (wasabi-chat-test--render-message "M2" "two")))
            (wasabi-chat--cancel-render-timer)
            (wasabi-chat--append-message
             (wasabi-chat-test--render-message "M3" "three"))
            ;; Live message lands at the bottom while older history waits.
            (should (string-match-p "three" (buffer-string)))
            (should (= (length wasabi-chat--render-pending) 1))
            (wasabi-chat--render-step)
            (should (string-match-p "one" (buffer-string)))
            (should (< (string-match-p "one" (buffer-string))
                       (string-match-p "two" (buffer-string))))
            (should (< (string-match-p "two" (buffer-string))
                       (string-match-p "three" (buffer-string))))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-render-step-keeps-cursor-in-draft ()
  (let ((wasabi-chat-render-chunk-size 1)
        (wasabi-send-read-receipts nil)
        (buffer (generate-new-buffer "*wasabi-render-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh
             (list (wasabi-chat-test--render-message "M1" "one")
                   (wasabi-chat-test--render-message "M2" "two")))
            (wasabi-chat--cancel-render-timer)
            (goto-char (point-max))
            (insert "draft")
            (goto-char (- (point-max) 3))
            (let ((offset (- (point) wasabi-chat--input-start-marker)))
              (wasabi-chat--render-step)
              ;; Same place within the draft, not moved to its end.
              (should (= (- (point) wasabi-chat--input-start-marker) offset))
              (should (equal (wasabi-chat--get-prompt-input) "draft")))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-append-message-keeps-draft-cursor ()
  (let ((wasabi-send-read-receipts nil)
        (buffer (generate-new-buffer "*wasabi-cursor-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (wasabi-chat-mode)
          (setq wasabi-chat--chat
                (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
          (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
            (wasabi-chat--refresh
             (list (wasabi-chat-test--render-message "M1" "one")))
            (goto-char (point-max))
            (insert "draft")
            (goto-char (- (point-max) 2))
            (let ((offset (- (point) wasabi-chat--input-start-marker)))
              (wasabi-chat--append-message
               (wasabi-chat-test--render-message "M2" "two"))
              (should (= (- (point) wasabi-chat--input-start-marker) offset))
              (should (equal (wasabi-chat--get-prompt-input) "draft")))))
      (kill-buffer buffer))))

(ert-deftest wasabi-chat-test-append-message-keeps-other-window-point ()
  ;; A window showing the chat but not selected must not have its point
  ;; collapse onto the newly inserted message.
  (let ((wasabi-send-read-receipts nil)
        (chat (generate-new-buffer "*wasabi-cursor-chat*"))
        (other (generate-new-buffer "*wasabi-cursor-other*"))
        (w1 (selected-window))
        (w2 nil))
    (unwind-protect
        (progn
          (setq w2 (split-window w1))
          (let ((old-buffer (window-buffer w1)))
            (unwind-protect
                (progn
                  (set-window-buffer w1 chat)
                  (set-window-buffer w2 other)
                  (with-current-buffer chat
                    (wasabi-chat-mode)
                    (setq wasabi-chat--chat
                          (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"))
                    (cl-letf (((symbol-function 'wasabi-chat--load-stickers) #'ignore))
                      (wasabi-chat--refresh
                       (list (wasabi-chat-test--render-message "M1" "one")))
                      (goto-char (point-max))
                      (insert "draft")
                      (set-window-point w1 (point))
                      (select-window w2)
                      (with-current-buffer chat
                        (wasabi-chat--append-message
                         (wasabi-chat-test--render-message "M2" "two"))
                        (should (= (window-point w1) (point-max)))
                        (should (equal (wasabi-chat--get-prompt-input) "draft"))))))
              (select-window w1)
              (set-window-buffer w1 old-buffer))))
      (when (window-live-p w2) (delete-window w2))
      (kill-buffer chat)
      (kill-buffer other))))

;;; Image type detection

(ert-deftest wasabi-chat-test-image-type-from-data ()
  ;; Magic bytes win over the extension, which only records what
  ;; WhatsApp claimed the MIME type was.
  (should (eq (wasabi-chat--image-type "sticker.webp" "\x89PNG\r\n\x1a\n rest")
              'png))
  (should (eq (wasabi-chat--image-type "sticker.webp" "GIF89a rest") 'gif)))

(ert-deftest wasabi-chat-test-image-type-falls-back-to-extension ()
  (should (eq (wasabi-chat--image-type "sticker.webp" "") 'webp))
  (should (eq (wasabi-chat--image-type "photo.jpg" "") 'jpeg))
  (should (eq (wasabi-chat--image-type "photo.png" "") 'png))
  (should (eq (wasabi-chat--image-type "anim.gif" "") 'gif))
  (should (eq (wasabi-chat--image-type "mystery.dat" "") 'jpeg)))

(provide 'wasabi-chat-test)
;;; wasabi-chat-test.el ends here
