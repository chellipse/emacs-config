;;; agent-shell-rc.el --- Per-buffer Signal remote control for agent-shell -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Generic per-buffer remote control (RC) bridge between any `agent-shell'
;; buffer (standalone sessions, `agent-crew' managers, or workers) and a
;; single solo Signal group chat via `sgn'.
;;
;; Toggle per buffer with `M-x agent-shell-rc-mode' (or `agent-shell-rc-toggle').
;; Active RC buffers show an `RC' indicator in the header line via
;; `agent-shell-rc-header-segment'.
;;
;; Routing from your phone in the single Signal group:
;; - Swipe-reply (quote) to any `[<label> ...]' message -> routes to that buffer.
;; - Prefix with `@<target> ...' (buffer label, short index `@1', project name,
;;   or `agent-crew' ID) -> routes to that buffer.
;; - Plain message -> auto-routes if exactly one buffer has RC on; otherwise
;;   lists active RC buffers instead of guessing.
;; - Commands: `/list' (`/status'), `/stop' (`/interrupt'), plus `/budget <n>'
;;   and `/limit <n>' when the target buffer is an `agent-crew' manager.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(require 'agent-shell)
(require 'agent-shell-prompt-queue)

(declare-function agent-shell--prompt-input-start "agent-shell-prompt")
(declare-function agent-crew--agent-by-buffer "agent-crew")
(declare-function agent-crew--agent-id "agent-crew")
(declare-function agent-crew-header-segment "agent-crew")
(declare-function agent-crew-mark-user-interrupt "agent-crew")
(declare-function agent-crew-set-budget "agent-crew")
(declare-function agent-crew-set-worker-limit "agent-crew")
(declare-function sgn-send-text "sgn-actions")
(declare-function sgn-db-get-chats "sgn-db")
(declare-function sgn-ensure-running "sgn")
(declare-function sgn-chat-address "sgn-actions")
(declare-function sgn-db-now "sgn-db")
(declare-function sgn-db-set-reaction "sgn-db")
(declare-function sgn-rpc-send-reaction "sgn-rpc")
(declare-function sgn-store-changed "sgn-store")
(declare-function sgn-store-self "sgn-store")
(declare-function sgn-store-self-p "sgn-store")

(defvar sgn-account)

;;; Customization

(defgroup agent-shell-rc nil
  "Per-buffer Signal remote control for `agent-shell' buffers."
  :group 'agent-shell)

(defcustom agent-shell-rc-signal-chat-id nil
  "Signal group chat ID (via `sgn') used for remote control.
When nil, toggling `agent-shell-rc-mode' prompts you to pick a Signal
chat once and remembers it for the session."
  :type '(choice (const :tag "Unset" nil) string)
  :group 'agent-shell-rc)

(defcustom agent-shell-rc-max-message-length 3500
  "Maximum character length of a single turn reply forwarded to Signal."
  :type 'integer
  :group 'agent-shell-rc)

(defcustom agent-shell-rc-ack-emoji "👁️"
  "Reaction added to your Signal message once it reaches an agent.
It marks prompts submitted or queued and commands carried out.  When
nil, no reaction is sent."
  :type '(choice (const :tag "No reaction" nil) string)
  :group 'agent-shell-rc)

;;; Hooks (overridable for tests)

(defvar agent-shell-rc-send-function #'agent-shell-rc--real-send
  "Function called with (CHAT-ID TEXT &optional REPLY-TO) to send via Signal.")

(defvar agent-shell-rc-status-function #'agent-shell-rc--real-status
  "Function called with BUFFER to return its status (`ready', `busy', `blocked').")

(defvar agent-shell-rc-submit-function #'agent-shell-rc--real-submit
  "Function called with (BUFFER TEXT) to submit or queue TEXT to BUFFER.")

(defvar agent-shell-rc-interrupt-function #'agent-shell-rc--real-interrupt
  "Function called with BUFFER to interrupt its current turn.")

(defvar agent-shell-rc-react-function #'agent-shell-rc--real-react
  "Function called with (CHAT-ID AUTHOR TIMESTAMP EMOJI) to react to a message.")

;;; State

(defvar agent-shell-rc--buffers (make-hash-table :test 'eq)
  "Map from RC-enabled `agent-shell' buffer to plist (:id :label :subs :chunks).")

(defvar agent-shell-rc--id-counter 0
  "Monotonic short integer counter for RC buffer IDs (`rc-1', `rc-2', ...).")

(defvar agent-shell-rc--last-sent (make-hash-table :test 'equal)
  "Recently sent Signal message bodies -> timestamp, to guard against loops.")

(defvar agent-shell-rc--advice-installed nil
  "Non-nil when `:after' advice is installed on `sgn-store-apply'.")

(defun agent-shell-rc-reset ()
  "Disable RC on all buffers and clear in-memory RC state (for testing)."
  (maphash (lambda (buf _entry)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (when (bound-and-true-p agent-shell-rc-mode)
                   (agent-shell-rc-mode -1)))))
           (copy-hash-table agent-shell-rc--buffers))
  (clrhash agent-shell-rc--buffers)
  (clrhash agent-shell-rc--last-sent)
  (setq agent-shell-rc--id-counter 0))

;;; Signal Transport Helpers

(defun agent-shell-rc--real-send (chat-id text &optional reply-to)
  "Send TEXT to Signal CHAT-ID (optionally quoting REPLY-TO) via `sgn'."
  (require 'sgn-actions)
  (sgn-send-text chat-id text reply-to))

(defun agent-shell-rc--real-react (chat-id author timestamp emoji)
  "React with EMOJI to the message AUTHOR sent to CHAT-ID at TIMESTAMP.
Records the reaction in `sgn' at once, as `sgn-react' does, and takes it
back if Signal refuses it."
  (require 'sgn-actions)
  (let ((self (sgn-store-self)))
    (sgn-db-set-reaction chat-id author timestamp self emoji (sgn-db-now))
    (sgn-store-changed chat-id)
    (sgn-rpc-send-reaction
     (sgn-chat-address chat-id) emoji
     (if (sgn-store-self-p author) sgn-account author)
     timestamp nil nil
     (lambda (error-obj)
       (unless (alist-get 'abandoned error-obj)
         (sgn-db-set-reaction chat-id author timestamp self nil (sgn-db-now))
         (sgn-store-changed chat-id)
         (message "agent-shell-rc: reaction not sent: %s"
                  (alist-get 'message error-obj)))))))

(defun agent-shell-rc--real-status (buffer)
  "Return `agent-shell-status' for BUFFER."
  (agent-shell-status :shell-buffer buffer))

(defun agent-shell-rc--real-submit (buffer text)
  "Submit TEXT to BUFFER if idle (preserving any live draft), or enqueue if busy."
  (with-current-buffer buffer
    (if (eq (agent-shell-status :shell-buffer buffer) 'ready)
        (let* ((input-start (and (fboundp 'agent-shell--prompt-input-start)
                                 (agent-shell--prompt-input-start)))
               (draft (and input-start (< input-start (point-max))
                           (buffer-substring input-start (point-max))))
               (point-offset (and draft (>= (point) input-start)
                                  (- (point) input-start))))
          (when draft
            (delete-region input-start (point-max)))
          (unwind-protect
              (agent-shell-insert :text text :submit t :no-focus t
                                  :shell-buffer buffer)
            (when draft
              (let* ((new-start (or (and (fboundp 'agent-shell--prompt-input-start)
                                         (agent-shell--prompt-input-start))
                                    (point-max)))
                     (win (get-buffer-window buffer t)))
                (goto-char (point-max))
                (insert draft)
                (let ((target (if point-offset
                                  (min (+ new-start point-offset) (point-max))
                                (point-max))))
                  (goto-char target)
                  (when win
                    (set-window-point win target))))))
          'submitted)
      (agent-shell--prompt-queue-enqueue :prompt text)
      'queued)))

(defun agent-shell-rc--real-interrupt (buffer)
  "Interrupt BUFFER's current turn without prompting."
  (with-current-buffer buffer
    (agent-shell-interrupt t)))

(defun agent-shell-rc--send (text &optional reply-to)
  "Send TEXT to `agent-shell-rc-signal-chat-id' if set, recording for loop guard."
  (when (and agent-shell-rc-signal-chat-id
             (stringp text) (not (string-empty-p text)))
    (puthash text (float-time) agent-shell-rc--last-sent)
    (funcall agent-shell-rc-send-function
             agent-shell-rc-signal-chat-id text reply-to)))

(defun agent-shell-rc--truncate (text)
  "Truncate TEXT to `agent-shell-rc-max-message-length' if needed."
  (let ((max-len (or agent-shell-rc-max-message-length 3500)))
    (if (<= (length text) max-len)
        text
      (concat (substring text 0 (max 0 (- max-len 40)))
              "\n... (truncated; see Emacs buffer)"))))

(defun agent-shell-rc--buffer-project (buf)
  "Return short project directory basename for BUF."
  (with-current-buffer buf
    (file-name-nondirectory (directory-file-name (expand-file-name default-directory)))))

(defun agent-shell-rc--buffer-budget-tag (buf)
  "Return crew budget string \"$used/$max\" for BUF if it is a crew manager."
  (when-let* (((fboundp 'agent-crew-header-segment))
              (seg (agent-crew-header-segment buf)))
    (substring-no-properties seg)))

(defun agent-shell-rc--crew-agent-id (buf)
  "Return `agent-crew' agent ID for BUF, or nil."
  (when (and (fboundp 'agent-crew--agent-by-buffer)
             (fboundp 'agent-crew--agent-id))
    (when-let* ((agent (agent-crew--agent-by-buffer buf)))
      (agent-crew--agent-id agent))))

(defun agent-shell-rc--active-entries ()
  "Return list of (BUFFER . ENTRY) for all live RC-enabled buffers, sorted by ID."
  (let (res dead)
    (maphash (lambda (buf entry)
               (if (buffer-live-p buf)
                   (push (cons buf entry) res)
                 (push buf dead)))
             agent-shell-rc--buffers)
    (dolist (b dead)
      (remhash b agent-shell-rc--buffers))
    (sort res (lambda (a b)
                (< (plist-get (cdr a) :num)
                   (plist-get (cdr b) :num))))))

;;; Outbound (Emacs Buffer -> Signal)

(defun agent-shell-rc--publish (buf stop-reason message)
  "Forward BUF's finished turn MESSAGE to Signal."
  (when-let* ((entry (gethash buf agent-shell-rc--buffers))
              ((and agent-shell-rc-signal-chat-id
                    (or (not (string-empty-p (or message "")))
                        (equal stop-reason "error")))))
    (let* ((rc-id (plist-get entry :id))
           (bname (buffer-name buf))
           (btag (agent-shell-rc--buffer-budget-tag buf))
           (err-tag (if (equal stop-reason "error") " · ERROR" ""))
           (header (format "[%s · %s%s%s]"
                           rc-id bname
                           (if btag (concat " · " btag) "")
                           err-tag)))
      (agent-shell-rc--send
       (format "%s\n%s" header (agent-shell-rc--truncate (string-trim (or message ""))))))))

(defun agent-shell-rc--on-shell-event (buf event)
  "Handle `agent-shell' EVENT for RC-enabled BUF."
  (when-let* ((entry (gethash buf agent-shell-rc--buffers)))
    (let ((etype (map-elt event :event))
          (data (map-elt event :data)))
      (pcase etype
        ('agent-message-chunk
         (when-let* ((chunk (map-elt data :text-chunk)))
           (plist-put entry :chunks (cons chunk (plist-get entry :chunks)))))
        ('turn-complete
         (let* ((chunks (nreverse (plist-get entry :chunks)))
                (msg (string-join chunks ""))
                (reason (or (map-elt data :stop-reason) "end_turn")))
           (plist-put entry :chunks nil)
           (unless (equal reason "cancelled")
             (agent-shell-rc--publish buf reason msg))))
        ('error
         (plist-put entry :chunks nil)
         (agent-shell-rc--publish buf "error"
                                  (format "Error: %s" (or (map-elt data :message) "unknown"))))
        ('clean-up
         (agent-shell-rc--detach-buffer buf))))))

;;; Inbound (Signal -> Emacs Buffer)

(defun agent-shell-rc--format-list ()
  "Format all RC-enabled buffers for Signal `/list' output."
  (let ((entries (agent-shell-rc--active-entries)))
    (if (not entries)
        "[rc] No buffers have Remote Control enabled."
      (concat
       "[rc] Active RC buffers:\n"
       (mapconcat
        (lambda (pair)
          (let* ((buf (car pair))
                 (entry (cdr pair))
                 (rc-id (plist-get entry :id))
                 (bname (buffer-name buf))
                 (btag (agent-shell-rc--buffer-budget-tag buf))
                 (st (funcall agent-shell-rc-status-function buf)))
            (format "- %s (%s)%s [%s]"
                    rc-id bname (if btag (concat " " btag) "") st)))
        entries "\n")))))

(defun agent-shell-rc--match-token (token)
  "Resolve target TOKEN (e.g. `rc-1', `1', project name, crew ID) to a buffer."
  (let ((entries (agent-shell-rc--active-entries)))
    (or
     ;; Exact rc-N or bare number N
     (car (seq-find (lambda (p)
                      (or (equal (plist-get (cdr p) :id) token)
                          (and (string-match-p "\\`[0-9]+\\'" token)
                               (equal (plist-get (cdr p) :id) (format "rc-%s" token)))))
                    entries))
     ;; Crew agent ID (e.g. manager-1)
     (car (seq-find (lambda (p)
                      (equal (agent-shell-rc--crew-agent-id (car p)) token))
                    entries))
     ;; Exact buffer name
     (car (seq-find (lambda (p)
                      (equal (buffer-name (car p)) token))
                    entries))
     ;; Unique project directory basename
     (let ((matches (seq-filter (lambda (p)
                                  (equal (agent-shell-rc--buffer-project (car p)) token))
                                entries)))
       (when (= (length matches) 1)
         (caar matches))))))

(defun agent-shell-rc--quote-target (quote)
  "Extract target RC buffer from a Signal QUOTE plist, or nil."
  (when-let* ((qbody (plist-get quote :body))
              ((stringp qbody))
              ((string-match "\\`\\[\\([^ ·\n]+\\)" qbody)))
    (agent-shell-rc--match-token (match-string 1 qbody))))

(defun agent-shell-rc--resolve-target (body quote)
  "Resolve target RC buffer from BODY and QUOTE.
Returns (BUFFER . REMAINING-TEXT), or (nil . ERROR-MESSAGE)."
  (let ((quoted (agent-shell-rc--quote-target quote)))
    (cond
     ;; 1. Explicit @token prefix takes precedence
     ((string-match "\\`@\\([^ \t\n]+\\)\\(?:[ \t\n]+\\(\\(?:.\\|\n\\)*\\)\\)?\\'" body)
      (let* ((tok (match-string 1 body))
             (rest (string-trim (or (match-string 2 body) "")))
             (buf (agent-shell-rc--match-token tok)))
        (if buf
            (cons buf rest)
          (cons nil (format "[rc] Unknown target `@%s'.\n%s"
                            tok (agent-shell-rc--format-list))))))
     ;; 2. Swipe-reply (quote) to an RC message
     (quoted
      (cons quoted body))
     ;; 3. Unambiguous single RC buffer
     (t
      (let ((entries (agent-shell-rc--active-entries)))
        (cond
         ((= (length entries) 1) (cons (caar entries) body))
         ((null entries) (cons nil "[rc] No buffers have Remote Control enabled."))
         (t (cons nil
                  (format "[rc] Multiple RC buffers active — swipe-reply or prefix with @<id>:\n%s"
                          (agent-shell-rc--format-list))))))))))

(defun agent-shell-rc--own-message-p (body)
  "Return non-nil if BODY was sent by `agent-shell-rc' itself."
  (or (string-prefix-p "[rc]" body)
      (string-match-p "\\`\\[rc-[0-9]+ · " body)
      (when-let* ((ts (gethash body agent-shell-rc--last-sent)))
        (remhash body agent-shell-rc--last-sent)
        (< (- (float-time) ts) 300.0))))

(defun agent-shell-rc--handle-message (body quote)
  "Handle one Signal message BODY (with optional QUOTE plist).
Return `delivered' if it reached an agent: a prompt was submitted or
queued, or a command was carried out on a buffer."
  (let ((trimmed (string-trim (or body ""))))
    (unless (or (string-empty-p trimmed)
                (agent-shell-rc--own-message-p trimmed))
      (cond
       ;; /list or /status
       ((string-match-p "\\`/\\(?:list\\|status\\)\\(?:[ \t]*\\)\\'" trimmed)
        (agent-shell-rc--send (agent-shell-rc--format-list)))
       ;; /stop or /interrupt [@target]
       ((string-match "\\`/\\(?:stop\\|interrupt\\)\\(?:[ \t]+\\(.*\\)\\)?\\'" trimmed)
        (let* ((arg (string-trim (or (match-string 1 trimmed) "")))
               (res (agent-shell-rc--resolve-target arg quote)))
          (if (car res)
              (let* ((buf (car res))
                     (entry (gethash buf agent-shell-rc--buffers)))
                (when (fboundp 'agent-crew-mark-user-interrupt)
                  (agent-crew-mark-user-interrupt buf))
                (funcall agent-shell-rc-interrupt-function buf)
                (agent-shell-rc--send
                 (format "[rc] Interrupted %s (%s)."
                         (plist-get entry :id) (buffer-name buf)))
                'delivered)
            (agent-shell-rc--send (cdr res)))))
       ;; /budget [@target] <amount> (for agent-crew managers)
       ((string-match "\\`/budget[ \t]+\\(?:\\(@[^ \t]+\\)[ \t]+\\)?\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\'" trimmed)
        (let* ((tok (or (match-string 1 trimmed) ""))
               (amt (string-to-number (match-string 2 trimmed)))
               (res (agent-shell-rc--resolve-target tok quote)))
          (if (car res)
              (let ((crew-id (agent-shell-rc--crew-agent-id (car res))))
                (if (and crew-id (fboundp 'agent-crew-set-budget))
                    (let ((agent-crew-confirm-function (lambda (_) t)))
                      (ignore agent-crew-confirm-function)
                      (agent-crew-set-budget crew-id amt)
                      (agent-shell-rc--send
                       (format "[rc] Budget for %s set to $%.2f." crew-id (float amt)))
                      'delivered)
                  (agent-shell-rc--send "[rc] Target buffer is not an agent-crew manager.")))
            (agent-shell-rc--send (cdr res)))))
       ;; /limit [@target] <n> (for agent-crew managers)
       ((string-match "\\`/limit[ \t]+\\(?:\\(@[^ \t]+\\)[ \t]+\\)?\\([0-9]+\\)\\'" trimmed)
        (let* ((tok (or (match-string 1 trimmed) ""))
               (lim (string-to-number (match-string 2 trimmed)))
               (res (agent-shell-rc--resolve-target tok quote)))
          (if (car res)
              (let ((crew-id (agent-shell-rc--crew-agent-id (car res))))
                (if (and crew-id (fboundp 'agent-crew-set-worker-limit))
                    (let ((agent-crew-confirm-function (lambda (_) t)))
                      (ignore agent-crew-confirm-function)
                      (agent-crew-set-worker-limit crew-id lim)
                      (agent-shell-rc--send
                       (format "[rc] Worker limit for %s set to %d." crew-id lim))
                      'delivered)
                  (agent-shell-rc--send "[rc] Target buffer is not an agent-crew manager.")))
            (agent-shell-rc--send (cdr res)))))
       ;; Regular prompt
       (t
        (let ((res (agent-shell-rc--resolve-target trimmed quote)))
          (if (car res)
              (let* ((buf (car res))
                     (entry (gethash buf agent-shell-rc--buffers))
                     (prompt (cdr res)))
                (if (string-empty-p prompt)
                    (agent-shell-rc--send
                     (format "[rc] Empty prompt for %s." (plist-get entry :id)))
                  (let ((outcome (funcall agent-shell-rc-submit-function buf prompt)))
                    (when (eq outcome 'queued)
                      (agent-shell-rc--send
                       (format "[rc] Queued for %s (%s)."
                               (plist-get entry :id) (buffer-name buf))))
                    'delivered)))
            (agent-shell-rc--send (cdr res)))))))))

(defun agent-shell-rc--on-sgn-events (events &rest _args)
  "Route the messages among EVENTS sent to `agent-shell-rc-signal-chat-id'.
Runs as `:after' advice on `sgn-store-apply'.  A message that reaches
an agent gets `agent-shell-rc-ack-emoji' as a reaction."
  (when (and agent-shell-rc-signal-chat-id
             (> (hash-table-count agent-shell-rc--buffers) 0))
    (dolist (ev events)
      (when (and (eq (plist-get ev :kind) 'message)
                 (equal (plist-get ev :chat-id) agent-shell-rc-signal-chat-id))
        (condition-case err
            (when (and (eq (agent-shell-rc--handle-message
                            (plist-get ev :body) (plist-get ev :quote))
                           'delivered)
                       agent-shell-rc-ack-emoji
                       (plist-get ev :sender)
                       (plist-get ev :timestamp))
              (funcall agent-shell-rc-react-function
                       (plist-get ev :chat-id) (plist-get ev :sender)
                       (plist-get ev :timestamp) agent-shell-rc-ack-emoji))
          (error
           (message "agent-shell-rc error: %s" (error-message-string err))))))))

(defun agent-shell-rc--ensure-advice ()
  "Install `sgn-store-apply' advice if not already installed."
  (unless agent-shell-rc--advice-installed
    (advice-add 'sgn-store-apply :after #'agent-shell-rc--on-sgn-events)
    (setq agent-shell-rc--advice-installed t)))

(defun agent-shell-rc--maybe-remove-advice ()
  "Remove `sgn-store-apply' advice when no buffers have RC enabled."
  (when (and agent-shell-rc--advice-installed
             (zerop (hash-table-count agent-shell-rc--buffers)))
    (advice-remove 'sgn-store-apply #'agent-shell-rc--on-sgn-events)
    (setq agent-shell-rc--advice-installed nil)))

;;; Signal Chat Picker

(defun agent-shell-rc--read-signal-chat ()
  "Prompt the user to choose a Signal chat via `sgn' and return its chat-id."
  (require 'sgn nil t)
  (when (fboundp 'sgn-ensure-running)
    (sgn-ensure-running))
  (let* ((chats (when (fboundp 'sgn-db-get-chats)
                  (ignore-errors (sgn-db-get-chats t))))
         (choices (mapcar (lambda (c)
                            (cons (format "%s (%s)"
                                          (or (plist-get c :name) (plist-get c :id))
                                          (or (plist-get c :type) "chat"))
                                  (plist-get c :id)))
                          chats)))
    (if choices
        (cdr (assoc (completing-read "Signal chat for Remote Control: " choices nil t)
                    choices))
      (read-string "Signal group chat-id: "))))

;;;###autoload
(defun agent-shell-rc-set-chat (&optional chat-id)
  "Select the Signal group CHAT-ID used for `agent-shell-rc-mode'."
  (interactive (list (agent-shell-rc--read-signal-chat)))
  (setq agent-shell-rc-signal-chat-id chat-id)
  (message "agent-shell-rc Signal chat set to %s" chat-id))

;;; Per-Buffer Minor Mode & Header Segment

(defun agent-shell-rc--attach-buffer (buf)
  "Attach Signal RC to `agent-shell' buffer BUF."
  (unless (gethash buf agent-shell-rc--buffers)
    (let* ((num (cl-incf agent-shell-rc--id-counter))
           (rc-id (format "rc-%d" num))
           (entry (list :num num :id rc-id :subs nil :chunks nil)))
      (puthash buf entry agent-shell-rc--buffers)
      (when (with-current-buffer buf
              (and (derived-mode-p 'agent-shell-mode)
                   (bound-and-true-p agent-shell--state)))
        (let ((tok (agent-shell-subscribe-to
                    :shell-buffer buf
                    :on-event (lambda (ev)
                                (agent-shell-rc--on-shell-event buf ev)))))
          (plist-put entry :subs (list tok))))
      (agent-shell-rc--ensure-advice)
      (agent-shell-rc--send
       (format "[rc] Connected %s (%s)." rc-id (buffer-name buf)))
      (force-mode-line-update t))))

(defun agent-shell-rc--detach-buffer (buf)
  "Detach Signal RC from BUF."
  (when-let* ((entry (gethash buf agent-shell-rc--buffers)))
    (dolist (tok (plist-get entry :subs))
      (ignore-errors (agent-shell-unsubscribe :subscription tok)))
    (remhash buf agent-shell-rc--buffers)
    (agent-shell-rc--maybe-remove-advice)
    (when (buffer-live-p buf)
      (force-mode-line-update t))))

;;;###autoload
(define-minor-mode agent-shell-rc-mode
  "Toggle Signal Remote Control for the current `agent-shell' buffer."
  :lighter " RC"
  :group 'agent-shell-rc
  (if agent-shell-rc-mode
      (progn
        (unless agent-shell-rc-signal-chat-id
          (setq agent-shell-rc-signal-chat-id (agent-shell-rc--read-signal-chat)))
        (agent-shell-rc--attach-buffer (current-buffer)))
    (agent-shell-rc--detach-buffer (current-buffer))))

;;;###autoload
(defun agent-shell-rc-toggle ()
  "Toggle Signal Remote Control (`agent-shell-rc-mode') in the current buffer."
  (interactive)
  (agent-shell-rc-mode 'toggle))

(defun agent-shell-rc-header-segment (&optional buffer)
  "Return a compact header-line indicator for RC-enabled BUFFER, or nil."
  (when-let* ((buf (or buffer (current-buffer)))
              (entry (gethash buf agent-shell-rc--buffers)))
    (let ((rc-id (plist-get entry :id))
          (map (let ((m (make-sparse-keymap)))
                 (define-key m [header-line mouse-1] #'agent-shell-rc-toggle)
                 (define-key m [mode-line mouse-1] #'agent-shell-rc-toggle)
                 m)))
      (propertize (format "RC:%s" rc-id)
                  'face 'agent-shell-success
                  'mouse-face 'mode-line-highlight
                  'local-map map
                  'help-echo (format "Remote Control active (%s on Signal)\nClick to disable"
                                     rc-id)))))

(provide 'agent-shell-rc)

;;; agent-shell-rc.el ends here
