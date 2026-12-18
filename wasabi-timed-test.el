;;; wasabi-timed-test.el --- Tests for scheduled outgoing messages  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for scheduling, persisting, sending, cancelling, and parsing
;; timed messages.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'wasabi)
(require 'wasabi-test-helpers)

(defun wasabi-timed-test--fake-timer (calls)
  "Return a `run-at-time' stub that records (DELAY . FUNCTION) in CALLS.
CALLS is a cons cell whose car is the list of recorded calls."
  (lambda (delay _repeat function &rest _args)
    (setcar calls (cons (cons delay function) (car calls)))
    ;; A truthy value that is not a timer is enough for the tests; no
    ;; timer will actually fire.
    'fake-timer))

(defun wasabi-timed-test--scheduled-delays (calls)
  "Return the delays recorded in CALLS for scheduled messages, oldest first."
  (mapcar #'car
          (seq-filter (lambda (call)
                        (eq (cdr call) #'wasabi--scheduled-message-due))
                      (reverse (car calls)))))

(ert-deftest wasabi-timed-test-parse-times ()
  (let ((now (encode-time (list 0 0 12 18 12 2026 nil -1 nil))))
    (should (equal (float-time (wasabi--parse-scheduled-time "+30m" now))
                   (+ (float-time now) 1800)))
    (should (equal (float-time (wasabi--parse-scheduled-time "2026-12-18 15:30" now))
                   (float-time (encode-time (list 0 30 15 18 12 2026 nil -1 nil)))))
    ;; A bare time already past today means tomorrow.
    (should (equal (float-time (wasabi--parse-scheduled-time "11:00" now))
                   (float-time (encode-time (list 0 0 11 19 12 2026 nil -1 nil)))))
    (should-error (wasabi--parse-scheduled-time "2026-12-18 10:00" now)
                  :type 'user-error)
    (should-error (wasabi--parse-scheduled-time "" now)
                  :type 'user-error)))

(ert-deftest wasabi-timed-test-schedule-persists-and-loads ()
  (wasabi-test--with-temp-data-dir
    (let* ((wasabi--scheduled-messages nil)
           (wasabi--scheduled-loaded t)
           (wasabi--scheduled-timers (make-hash-table :test 'equal))
           (armed (list nil))
           (send-at (time-add (current-time) (seconds-to-time 600)))
           (entry (cl-letf (((symbol-function 'run-at-time)
                             (wasabi-timed-test--fake-timer armed)))
                    (wasabi--schedule-message
                     :chat-jid "1@s.whatsapp.net"
                     :chat-name "Alice"
                     :body "hello later"
                     :send-at send-at
                     :reply-quote nil))))
      (should (file-exists-p (wasabi--scheduled-messages-file)))
      (should (= (length wasabi--scheduled-messages) 1))
      (should (equal (map-elt entry :body) "hello later"))
      (should (equal (map-elt entry :chat-jid) "1@s.whatsapp.net"))
      (should (= (length (wasabi-timed-test--scheduled-delays armed)) 1))
      (should (> (car (wasabi-timed-test--scheduled-delays armed)) 590))
      ;; Reload it in a fresh process-like state.
      (let ((wasabi--scheduled-messages nil)
            (wasabi--scheduled-loaded nil)
            (wasabi--scheduled-timers (make-hash-table :test 'equal))
            (rearmed (list nil)))
        (cl-letf (((symbol-function 'run-at-time)
                   (wasabi-timed-test--fake-timer rearmed)))
          (wasabi--load-scheduled-messages)
          (should (= (length wasabi--scheduled-messages) 1))
          (should (equal (map-elt (car wasabi--scheduled-messages) :body)
                         "hello later"))
          (wasabi--arm-scheduled-messages)
          (should (= (length (wasabi-timed-test--scheduled-delays rearmed)) 1)))))))

(ert-deftest wasabi-timed-test-due-sends-and-removes ()
  (wasabi-test--with-temp-data-dir
    (let* ((wasabi--scheduled-messages
            (list (list (cons :id "S1")
                        (cons :chat-jid "1@s.whatsapp.net")
                        (cons :chat-name "Alice")
                        (cons :body "hello later")
                        (cons :send-at (- (float-time) 10))
                        (cons :reply-quote
                              '((:id . "Q1") (:participant . "1@s.whatsapp.net")
                                (:text . "earlier")))
                        (cons :attempts 0))))
           (wasabi--scheduled-loaded t)
           (wasabi--scheduled-timers (make-hash-table :test 'equal))
           (buffer (generate-new-buffer " *wasabi-timed-test*"))
           (request nil))
      (unwind-protect
          (cl-letf (((symbol-function 'wasabi--session-ready-p) (lambda () t))
                    ((symbol-function 'wasabi--buffer) (lambda () buffer))
                    ((symbol-function 'wasabi-chat--remember-sent-quote) #'ignore)
                    ((symbol-function 'wasabi-chat--find-buffer) (lambda (_jid) nil))
                    ((symbol-function 'wasabi-chat--note-sent) #'ignore)
                    ((symbol-function 'wasabi--send-chat-send-text-request)
                     (lambda (&rest args)
                       (setq request args)
                       (funcall (plist-get args :on-success)
                                '((Id . "SENT1") (Timestamp . 1766060000))))))
            (wasabi--scheduled-message-due "S1")
            (should request)
            (should (equal (plist-get request :phone) "1@s.whatsapp.net"))
            (should (equal (plist-get request :body) "hello later"))
            (should (equal (plist-get request :quoted-text) "earlier"))
            (should (equal (plist-get request :context-info)
                           '((StanzaID . "Q1")
                             (Participant . "1@s.whatsapp.net"))))
            (should-not wasabi--scheduled-messages)
            ;; The empty list was written out too, so a restart won't
            ;; resend it.
            (let ((wasabi--scheduled-messages 'stale)
                  (wasabi--scheduled-loaded nil))
              (wasabi--load-scheduled-messages)
              (should-not wasabi--scheduled-messages)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest wasabi-timed-test-failure-retries-then-drops ()
  (wasabi-test--with-temp-data-dir
    (let* ((wasabi--scheduled-max-attempts 2)
           (wasabi--scheduled-retry-delay 60)
           (wasabi--scheduled-messages
            (list (list (cons :id "S1")
                        (cons :chat-jid "1@s.whatsapp.net")
                        (cons :chat-name "Alice")
                        (cons :body "hello")
                        (cons :send-at 0)
                        (cons :attempts 0))))
           (wasabi--scheduled-loaded t)
           (wasabi--scheduled-timers (make-hash-table :test 'equal))
           (armed (list nil))
           (buffer (generate-new-buffer " *wasabi-timed-test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'wasabi--session-ready-p) (lambda () t))
                    ((symbol-function 'wasabi--buffer) (lambda () buffer))
                    ((symbol-function 'wasabi--send-chat-send-text-request)
                     (lambda (&rest args)
                       (funcall (plist-get args :on-failure)
                                '((message . "not connected")))))
                    ((symbol-function 'run-at-time)
                     (wasabi-timed-test--fake-timer armed)))
            (wasabi--scheduled-message-due "S1")
            (should (= (length wasabi--scheduled-messages) 1))
            (should (= (map-elt (car wasabi--scheduled-messages) :attempts) 1))
            (should (= (length (wasabi-timed-test--scheduled-delays armed)) 1))
            (should (> (car (wasabi-timed-test--scheduled-delays armed)) 50))
            ;; Force the retry to be due now.
            (map-put! (car wasabi--scheduled-messages) :send-at 0)
            (wasabi--scheduled-message-due "S1")
            (should-not wasabi--scheduled-messages))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest wasabi-timed-test-not-ready-waits ()
  (wasabi-test--with-temp-data-dir
    (let* ((wasabi--scheduled-wait-delay 5)
           (wasabi--scheduled-messages
            (list (list (cons :id "S1")
                        (cons :chat-jid "1@s.whatsapp.net")
                        (cons :body "hello")
                        (cons :send-at 0)
                        (cons :attempts 0))))
           (wasabi--scheduled-timers (make-hash-table :test 'equal))
           (armed (list nil)))
      (cl-letf (((symbol-function 'wasabi--session-ready-p) (lambda () nil))
                ((symbol-function 'run-at-time)
                 (wasabi-timed-test--fake-timer armed)))
        (wasabi--scheduled-message-due "S1")
        (should (= (length wasabi--scheduled-messages) 1))
        (should (= (length (wasabi-timed-test--scheduled-delays armed)) 1))
        (should (= (car (wasabi-timed-test--scheduled-delays armed))
                   wasabi--scheduled-wait-delay))
        (should (gethash "S1" wasabi--scheduled-timers))))))

(ert-deftest wasabi-timed-test-send-and-cancel-commands ()
  (should (eq (lookup-key wasabi-chat-mode-map (kbd "C-c C-t"))
              #'wasabi-chat-send-timed))
  (should (eq (lookup-key wasabi-chat-mode-map (kbd "C-c C-x"))
              #'wasabi-chat-cancel-timed))
  (wasabi-test--with-temp-data-dir
    (let* ((wasabi--scheduled-messages nil)
           (wasabi--scheduled-loaded t)
           (wasabi--scheduled-timers (make-hash-table :test 'equal))
           (buffer (generate-new-buffer "*wasabi-timed-chat*")))
      (unwind-protect
          (with-current-buffer buffer
            (wasabi-chat-mode)
            (setq wasabi-chat--chat
                  (wasabi-chat--make-chat :chat-jid "1@s.whatsapp.net"
                                          :contact-name "Alice"))
            (wasabi-chat--setup-prompt)
            (insert "hello later")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "+30m"))
                      ((symbol-function 'run-at-time)
                       (lambda (&rest _) 'fake-timer)))
              (call-interactively #'wasabi-chat-send-timed))
            (should (string-empty-p (wasabi-chat--get-prompt-input)))
            (should (= (length wasabi--scheduled-messages) 1))
            (should (equal (map-elt (car wasabi--scheduled-messages) :body)
                           "hello later"))
            (should (string-match-p "1 timed" header-line-format))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (car (car choices)))))
              (call-interactively #'wasabi-chat-cancel-timed))
            (should-not wasabi--scheduled-messages))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'wasabi-timed-test)
;;; wasabi-timed-test.el ends here
