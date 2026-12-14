;;; agent-shell-rc-tests.el --- Tests for agent-shell-rc -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Deterministic ERT tests for `agent-shell-rc' per-buffer Signal remote control.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(require 'agent-shell-rc)

(ert-deftest agent-shell-rc-test-toggle-header-and-routing ()
  "Per-buffer RC toggle shows header indicator, forwards turns, and routes replies."
  (let* ((agent-shell-rc-signal-chat-id "group-rc-1")
         (sent nil)
         (submitted (make-hash-table :test 'eq))
         (interrupted nil)
         (agent-shell-rc-send-function
          (lambda (_cid text &optional _reply) (push text sent)))
         (agent-shell-rc-status-function (lambda (_buf) 'ready))
         (agent-shell-rc-submit-function
          (lambda (buf text)
            (puthash buf (append (gethash buf submitted) (list text)) submitted)
            'submitted))
         (agent-shell-rc-interrupt-function
          (lambda (buf) (push buf interrupted)))
         (buf1 (generate-new-buffer "Claude Opus @ alpha"))
         (buf2 (generate-new-buffer "Codex @ beta")))
    (agent-shell-rc-reset)
    (unwind-protect
        (progn
          (with-current-buffer buf1
            (setq default-directory "/tmp/alpha/"))
          (with-current-buffer buf2
            (setq default-directory "/tmp/beta/"))
          ;; Initially off: no header segment.
          (should (null (agent-shell-rc-header-segment buf1)))
          ;; Enable RC on buf1 -> header shows RC:rc-1.
          (with-current-buffer buf1 (agent-shell-rc-toggle))
          (should (equal (substring-no-properties (agent-shell-rc-header-segment buf1))
                         "RC:rc-1"))
          (should (null (agent-shell-rc-header-segment buf2)))
          ;; Single RC buffer: plain message routes directly to buf1.
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1" :body "Run cargo test")))
          (should (equal (gethash buf1 submitted) '("Run cargo test")))
          ;; Enable RC on buf2 -> header shows RC:rc-2.
          (with-current-buffer buf2 (agent-shell-rc-toggle))
          (should (equal (substring-no-properties (agent-shell-rc-header-segment buf2))
                         "RC:rc-2"))
          ;; Outbound turn on buf1 forwards tagged message.
          (setq sent nil)
          (agent-shell-rc--on-shell-event buf1 '((:event . agent-message-chunk)
                                                 (:data . ((:text-chunk . "Tests passed.")))))
          (agent-shell-rc--on-shell-event buf1 '((:event . turn-complete)
                                                 (:data . ((:stop-reason . "end_turn")))))
          (should (= (length sent) 1))
          (should (string-match-p "\\[rc-1 · Claude Opus @ alpha\\]" (car sent)))
          (should (string-match-p "Tests passed\\." (car sent)))
          ;; Echo guard: our own message fed back is ignored.
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1" :body (car sent))))
          (should (equal (gethash buf1 submitted) '("Run cargo test")))
          ;; Swipe-reply (quote) routes to buf1 even with 2 RC buffers active.
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1"
                       :body "Nice, commit it"
                       :quote (list :ts 999 :body (car sent)))))
          (should (equal (gethash buf1 submitted) '("Run cargo test" "Nice, commit it")))
          ;; @2 and @beta route to buf2.
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1" :body "@2 Check lint")))
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1" :body "@beta Run fmt")))
          (should (equal (gethash buf2 submitted) '("Check lint" "Run fmt")))
          ;; Ambiguous plain message with 2 RC buffers refuses to guess.
          (setq sent nil)
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1" :body "Ambiguous")))
          (should (string-match-p "Multiple RC buffers active" (car sent)))
          ;; /stop via swipe-reply interrupts buf1.
          (agent-shell-rc--on-sgn-events
           (list (list :kind 'message :chat-id "group-rc-1"
                       :body "/stop"
                       :quote (list :ts 999 :body "[rc-1 · Claude Opus @ alpha]\nhi"))))
          (should (memq buf1 interrupted))
          ;; Toggling off removes header segment and detaches buf1.
          (with-current-buffer buf1 (agent-shell-rc-toggle))
          (should (null (agent-shell-rc-header-segment buf1))))
      (agent-shell-rc-reset)
      (when (buffer-live-p buf1) (kill-buffer buf1))
      (when (buffer-live-p buf2) (kill-buffer buf2)))))

(provide 'agent-shell-rc-tests)

;;; agent-shell-rc-tests.el ends here
