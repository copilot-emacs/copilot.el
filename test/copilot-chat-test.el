;;; copilot-chat-test.el --- Tests for copilot-chat.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Buttercup tests for copilot-chat.el.

;;; Code:

(require 'buttercup)
(require 'copilot-chat)
(require 'log-edit)

(describe "copilot-chat"
  ;; Resolving a default model issues a synchronous request; keep it from
  ;; reaching the (absent) server during specs that don't care about it.
  ;; Specs that exercise resolution override this spy.
  (before-each
    (setq copilot-chat--resolved-model nil
          copilot-chat--model-resolved nil
          copilot-chat--model-retry-time nil
          copilot-chat--session-approved-tools nil)
    (spy-on 'jsonrpc-request :and-return-value nil))

  (describe "loading"
    (it "provides the copilot-chat feature"
      (expect (featurep 'copilot-chat) :to-be-truthy))

    (it "autoloads the commands reachable before the chat is loaded"
      ;; The README, the menu bar and `copilot-menu' point at these.
      (let ((source (with-temp-buffer
                      (insert-file-contents
                       (locate-library "copilot-chat.el" t))
                      (buffer-string))))
        (expect (seq-remove
                 (lambda (command)
                   (string-match-p
                    (format "^;;;###autoload\n(defun %s "
                            (regexp-quote (symbol-name command)))
                    source))
                 '(copilot-chat-select-model
                   copilot-chat-compact
                   copilot-chat-list-mcp-tools
                   copilot-chat-byok-add-key
                   copilot-chat-byok-add-custom-provider
                   copilot-chat-byok-add-model
                   copilot-chat-byok-remove-model
                   copilot-chat-byok-remove-key
                   copilot-chat-byok-list-custom-providers
                   copilot-chat-byok-list))
                :to-equal nil))))

  ;;
  ;; Mode
  ;;

  (describe "copilot-chat-mode"
    (it "derives from special-mode"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect (derived-mode-p 'special-mode) :to-be-truthy)))

    (it "enables visual-line-mode"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect visual-line-mode :to-be-truthy)))

    (it "sets word-wrap"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect word-wrap :to-be-truthy)))

    (it "is read-only"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect buffer-read-only :to-be-truthy)))

    (it "has keybindings for send and stop"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect (lookup-key copilot-chat-mode-map (kbd "C-c RET"))
                :to-equal #'copilot-chat-send)
        (expect (lookup-key copilot-chat-mode-map (kbd "C-c C-c"))
                :to-equal #'copilot-chat-send)
        (expect (lookup-key copilot-chat-mode-map (kbd "C-c C-k"))
                :to-equal #'copilot-chat-stop)
        (expect (lookup-key copilot-chat-mode-map (kbd "C-c C-i"))
                :to-equal #'copilot-chat-insert-code-block)))

    (it "sets a status header line whose :eval yields the status string"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect header-line-format :to-be-truthy)
        ;; Evaluate the actual `(:eval FORM)' element the way redisplay
        ;; would, so a typo in the referenced function fails the test.
        (expect (car header-line-format) :to-be :eval)
        (expect (substring-no-properties (eval (nth 1 header-line-format) t))
                :to-equal
                (substring-no-properties (copilot-chat--status-header)))))

    (it "sets no header line when copilot-chat-show-status-header is nil"
      (let ((copilot-chat-show-status-header nil))
        (with-temp-buffer
          (copilot-chat-mode)
          (expect header-line-format :to-be nil)))))

  ;;
  ;; Status header
  ;;

  (describe "copilot-chat--status-header"
    (it "shows agent mode with the model and the tool count"
      (let ((copilot-chat-use-agent-mode t)
            (copilot-chat-model "gpt-5-codex")
            (copilot-chat--mcp-servers nil))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-equal
                (format "Copilot Chat  Agent mode  •  gpt-5-codex  •  %d tools"
                        (length (copilot-chat--client-tool-names))))))

    (it "shows ask mode without a tool count"
      (let ((copilot-chat-use-agent-mode nil)
            (copilot-chat-model "gpt-4o"))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-equal "Copilot Chat  Ask mode  •  gpt-4o")))

    (it "shows the selected mode name with a tool count for InlineAgent"
      (let ((copilot-chat--mode
             (list :id "inline-agent" :name "InlineAgent"
                   :kind "InlineAgent" :isBuiltIn t))
            (copilot-chat-use-agent-mode nil)
            (copilot-chat-model "gpt-5-codex")
            (copilot-chat--mcp-servers nil))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-equal
                (format "Copilot Chat  InlineAgent mode  •  gpt-5-codex  •  %d tools"
                        (length (copilot-chat--client-tool-names))))))

    (it "falls back to the resolved model when no model is customized"
      (let ((copilot-chat-use-agent-mode nil)
            (copilot-chat-model nil)
            (copilot-chat--resolved-model "gpt-4.1"))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-equal "Copilot Chat  Ask mode  •  gpt-4.1")))

    (it "falls back to the default model when nothing is resolved"
      (let ((copilot-chat-use-agent-mode nil)
            (copilot-chat-model nil)
            (copilot-chat--resolved-model nil))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-equal "Copilot Chat  Ask mode  •  default model")))

    (it "counts MCP tools reported by the server"
      (let ((copilot-chat-use-agent-mode t)
            (copilot-chat-model "gpt-5-codex")
            (copilot-chat--mcp-servers
             '((:name "fetch" :status "running"
                :tools [(:name "fetch_url") (:name "fetch_html")])
               (:name "memory" :status "running"
                :tools [(:name "store")]))))
        (expect (substring-no-properties (copilot-chat--status-header))
                :to-match
                (format "  %d tools\\'"
                        (+ 3 (length (copilot-chat--client-tool-names))))))))

  ;;
  ;; Code blocks
  ;;

  (describe "copilot-chat--code-blocks"
    (it "parses fenced blocks with language and body"
      (with-temp-buffer
        (insert "intro\n```elisp\n(foo)\n(bar)\n```\nmid\n```\nplain\n```\n")
        (let ((blocks (copilot-chat--code-blocks)))
          (expect (length blocks) :to-equal 2)
          (expect (plist-get (nth 0 blocks) :lang) :to-equal "elisp")
          (expect (plist-get (nth 0 blocks) :code) :to-equal "(foo)\n(bar)\n")
          (expect (plist-get (nth 1 blocks) :lang) :to-equal "")
          (expect (plist-get (nth 1 blocks) :code) :to-equal "plain\n"))))

    (it "returns nil when there are no code blocks"
      (with-temp-buffer
        (insert "just prose, no fences")
        (expect (copilot-chat--code-blocks) :to-be nil))))

  (describe "copilot-chat--read-code-block"
    (it "returns the block surrounding point"
      (with-temp-buffer
        (insert "```js\nconsole.log(1)\n```\n")
        (goto-char (point-min))
        (forward-line 1)
        (let ((blocks (copilot-chat--code-blocks)))
          (expect (plist-get (copilot-chat--read-code-block blocks) :code)
                  :to-equal "console.log(1)\n"))))

    (it "uses the only block when point is outside any block"
      (with-temp-buffer
        (insert "prose\n```js\nx\n```\n")
        (goto-char (point-min))
        (let ((blocks (copilot-chat--code-blocks)))
          (expect (plist-get (copilot-chat--read-code-block blocks) :code)
                  :to-equal "x\n"))))

    (it "errors when there are no blocks"
      (expect (copilot-chat--read-code-block nil) :to-throw 'user-error)))

  (describe "copilot-chat-copy-code-block"
    (it "copies the block at point to the kill ring"
      (with-temp-buffer
        (copilot-chat-mode)
        (let ((inhibit-read-only t))
          (insert "```py\nprint(1)\n```\n"))
        (goto-char (point-min))
        (forward-line 1)
        (spy-on 'message)
        (copilot-chat-copy-code-block)
        (expect (current-kill 0) :to-equal "print(1)\n")))

    (it "errors when there are no code blocks"
      (with-temp-buffer
        (copilot-chat-mode)
        (expect (copilot-chat-copy-code-block) :to-throw 'user-error)))

    (it "errors on an empty code block"
      (with-temp-buffer
        (copilot-chat-mode)
        (let ((inhibit-read-only t))
          (insert "```\n\n```\n"))
        (goto-char (point-min))
        (forward-line 1)
        (expect (copilot-chat-copy-code-block) :to-throw 'user-error)))

    (it "errors outside a chat buffer"
      (with-temp-buffer
        (insert "```py\nx\n```\n")
        (expect (copilot-chat-copy-code-block) :to-throw 'user-error))))

  (describe "copilot-chat-insert-code-block"
    (it "inserts the block into the source buffer"
      (let ((src (get-buffer-create "*copilot-apply-src*")))
        (unwind-protect
            (with-temp-buffer
              (copilot-chat-mode)
              (setq copilot-chat--source-buffer src)
              (let ((inhibit-read-only t))
                (insert "```c\nint x;\n```\n"))
              (goto-char (point-min))
              (forward-line 1)
              (spy-on 'message)
              (copilot-chat-insert-code-block)
              (expect (with-current-buffer src (buffer-string))
                      :to-match "int x;"))
          (kill-buffer src))))

    (it "refuses to insert into a read-only target"
      (let ((src (get-buffer-create "*copilot-apply-ro*")))
        (unwind-protect
            (progn
              (with-current-buffer src (setq buffer-read-only t))
              (with-temp-buffer
                (copilot-chat-mode)
                (setq copilot-chat--source-buffer src)
                (let ((inhibit-read-only t))
                  (insert "```c\ny\n```\n"))
                (goto-char (point-min))
                (forward-line 1)
                (expect (copilot-chat-insert-code-block)
                        :to-throw 'user-error)))
          (kill-buffer src)))))

  ;;
  ;; Progress handler
  ;;

  (describe "copilot-chat--extract-reply"
    (it "extracts reply from flat :reply field"
      (expect (copilot-chat--extract-reply '(:reply "hello"))
              :to-equal "hello"))

    (it "extracts reply from :editAgentRounds"
      (expect (copilot-chat--extract-reply
               (list :editAgentRounds
                     (vector (list :roundId 1 :reply "hello from agent"))))
              :to-equal "hello from agent"))

    (it "prefers flat :reply over :editAgentRounds"
      (expect (copilot-chat--extract-reply
               (list :reply "flat"
                     :editAgentRounds
                     (vector (list :roundId 1 :reply "nested"))))
              :to-equal "flat"))

    (it "returns nil when neither field is present"
      (expect (copilot-chat--extract-reply '(:kind "report"))
              :not :to-be-truthy)))

  (describe "copilot-chat--handle-progress"
    (it "ignores tokens not in active-buffers"
      (let ((copilot-chat--active-buffers nil))
        ;; Should not error
        (copilot-chat--handle-progress
         (list :token "unknown" :value (list :kind "begin")))))

    (it "sets streaming-p on begin"
      (let ((buf (get-buffer-create "*copilot-chat-test-progress*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin")))
                (with-current-buffer buf
                  (expect copilot-chat--streaming-p :to-be-truthy))))
          (kill-buffer buf))))

    (it "takes the conversation and turn ids from begin"
      ;; The request's reply only comes once the turn is over, so begin
      ;; is the first place they are known.
      (let ((buf (get-buffer-create "*copilot-chat-test-begin-ids*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin"
                                    :conversationId "conv-1"
                                    :turnId "turn-1")))
                (with-current-buffer buf
                  (expect copilot-chat--conversation-id :to-equal "conv-1")
                  (expect copilot-chat--current-turn-id :to-equal "turn-1")
                  (copilot-chat--stop-thinking-indicator))))
          (kill-buffer buf))))

    (it "appends reply text on report"
      (let ((buf (get-buffer-create "*copilot-chat-test-report*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "report" :reply "Hello ")))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "report" :reply "world")))
                (with-current-buffer buf
                  (expect (buffer-string) :to-match "Hello world"))))
          (kill-buffer buf))))

    (it "appends reply from editAgentRounds on report"
      (let ((buf (get-buffer-create "*copilot-chat-test-agent*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "report"
                                    :editAgentRounds
                                    (vector (list :roundId 1
                                                  :reply "agent reply")))))
                (with-current-buffer buf
                  (expect (buffer-string) :to-match "agent reply"))))
          (kill-buffer buf))))

    (it "clears streaming-p on end"
      (let ((buf (get-buffer-create "*copilot-chat-test-end*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end"
                                    :result (list :followUp "Try this next"))))
                (with-current-buffer buf
                  (expect copilot-chat--streaming-p :not :to-be-truthy)
                  (expect copilot-chat--follow-up :to-equal "Try this next"))))
          (kill-buffer buf))))

    (it "removes token from active-buffers on end"
      (let ((buf (get-buffer-create "*copilot-chat-test-cleanup*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end")))
                (expect copilot-chat--active-buffers :not :to-be-truthy)))
          (kill-buffer buf)))))

  ;;
  ;; Follow-up display
  ;;

  (describe "follow-up display in progress handler"
    (it "inserts follow-up text on end when present"
      (let ((buf (get-buffer-create "*copilot-chat-test-followup*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end"
                                    :result (list :followUp "Try asking about X"))))
                (with-current-buffer buf
                  (expect (buffer-string) :to-match "Follow-up: Try asking about X"))))
          (kill-buffer buf))))

    (it "does not insert follow-up when nil"
      (let ((buf (get-buffer-create "*copilot-chat-test-no-followup*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end")))
                (with-current-buffer buf
                  (expect (buffer-string) :not :to-match "Follow-up"))))
          (kill-buffer buf)))))

  ;;
  ;; Turn-end error display
  ;;

  (describe "turn error display in progress handler"
    (it "surfaces an error reported at the end of a turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-turn-error*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end"
                                    :result (list :error "model overloaded"))))
                (with-current-buffer buf
                  (expect (buffer-string) :to-match "Error: model overloaded"))))
          (kill-buffer buf))))

    (it "shows no error line for a clean turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-clean-turn*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end"
                                    :result (list :followUp "next"))))
                (with-current-buffer buf
                  (expect (buffer-string) :not :to-match "Error:"))))
          (kill-buffer buf))))

    (it "renders a structured error as its message"
      (let ((buf (get-buffer-create "*copilot-chat-test-struct-error*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end"
                                    :result (list :error (list :code 500
                                                               :message "overloaded")))))
                (with-current-buffer buf
                  (expect (buffer-string) :to-match "Error: overloaded")
                  ;; Not the raw plist.
                  (expect (buffer-string) :not :to-match ":code"))))
          (kill-buffer buf))))

    (it "clears a stale follow-up when the result is not an object"
      (let ((buf (get-buffer-create "*copilot-chat-test-stale-fu*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t
                      copilot-chat--follow-up "old suggestion"))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end" :result "not-an-object")))
                (with-current-buffer buf
                  (expect (buffer-string) :not :to-match "old suggestion")
                  (expect copilot-chat--follow-up :to-be nil))))
          (kill-buffer buf)))))

  ;;
  ;; Streaming thinking indicator
  ;;

  (describe "streaming thinking indicator"
    (it "shows an overlay indicator and schedules a timer on begin"
      (let ((buf (get-buffer-create "*copilot-chat-test-thinking-begin*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin")))
                (with-current-buffer buf
                  (expect (overlayp copilot-chat--thinking-overlay)
                          :to-be-truthy)
                  (expect (timerp copilot-chat--thinking-timer)
                          :to-be-truthy)
                  ;; It rides on the overlay's after-string, so it never
                  ;; becomes real buffer text that streamed output could eat.
                  (expect (buffer-string) :not :to-match "Thinking")
                  (expect (overlay-get copilot-chat--thinking-overlay
                                       'after-string)
                          :to-match "Thinking")
                  ;; Never leave a live timer running behind the spec.
                  (copilot-chat--stop-thinking-indicator))))
          (kill-buffer buf))))

    (it "removes the indicator on the first reply chunk"
      (let ((buf (get-buffer-create "*copilot-chat-test-thinking-report*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin")))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "report" :reply "Hi")))
                (with-current-buffer buf
                  (expect copilot-chat--thinking-overlay :to-be nil)
                  (expect copilot-chat--thinking-timer :to-be nil)
                  (expect (buffer-string) :to-match "Hi"))))
          (kill-buffer buf))))

    (it "removes the indicator when a turn ends with no reply"
      (let ((buf (get-buffer-create "*copilot-chat-test-thinking-end*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin")))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "end")))
                (with-current-buffer buf
                  (expect copilot-chat--thinking-overlay :to-be nil)
                  (expect copilot-chat--thinking-timer :to-be nil))))
          (kill-buffer buf))))

    (it "removes the indicator when the turn is cancelled"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil)
                (setq copilot-chat--request-id 42))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin"))))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc-notify)
              (copilot-chat-stop)
              (with-current-buffer buf
                (expect copilot-chat--thinking-overlay :to-be nil)
                (expect copilot-chat--thinking-timer :to-be nil)))
          (kill-buffer buf))))

    (it "removes the indicator when the turn errors"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil
                      copilot-chat--work-done-token "test-token"))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin"))))
              (copilot-chat--handle-request-error "boom" "turn" buf "test-token")
              (with-current-buffer buf
                (expect copilot-chat--thinking-overlay :to-be nil)
                (expect copilot-chat--thinking-timer :to-be nil)))
          (kill-buffer buf))))

    (it "does nothing when the indicator is disabled"
      (let ((buf (get-buffer-create "*copilot-chat-test-thinking-off*"))
            (copilot-chat-show-thinking-indicator nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil))
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "begin")))
                (with-current-buffer buf
                  (expect copilot-chat--thinking-overlay :to-be nil)
                  (expect copilot-chat--thinking-timer :to-be nil))))
          (kill-buffer buf)))))

  ;;
  ;; Sticky scrollback
  ;;

  (describe "sticky scrollback"
    (it "follows the stream in a window parked at the end"
      (let ((buf (get-buffer-create "*copilot-chat-test-sticky-follow*"))
            (other (get-buffer-create "*copilot-chat-test-sticky-other*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t)
                (let ((inhibit-read-only t))
                  (insert "You:\nhi\n\nCopilot:\n")))
              (set-window-buffer (selected-window) other)
              (let ((win (split-window)))
                (set-window-buffer win buf)
                ;; Park this window's point at the very end: it is following.
                (with-current-buffer buf
                  (set-window-point win (point-max)))
                (let ((copilot-chat--active-buffers
                       (list (cons "test-token" buf))))
                  (copilot-chat--handle-progress
                   (list :token "test-token"
                         :value (list :kind "report"
                                      :reply "streamed line\n"))))
                (with-current-buffer buf
                  (expect (window-point win) :to-equal (point-max)))))
          (delete-other-windows)
          (kill-buffer buf)
          (kill-buffer other))))

    (it "leaves a window scrolled up untouched"
      (let ((buf (get-buffer-create "*copilot-chat-test-sticky-scrolled*"))
            (other (get-buffer-create "*copilot-chat-test-sticky-other2*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t)
                (let ((inhibit-read-only t))
                  (insert "You:\nhi\n\nCopilot:\nline\nline\nline\n")))
              (set-window-buffer (selected-window) other)
              (let ((win (split-window)))
                (set-window-buffer win buf)
                ;; Scroll this window up to re-read the top of the buffer.
                (with-current-buffer buf
                  (set-window-point win 3))
                (let ((copilot-chat--active-buffers
                       (list (cons "test-token" buf))))
                  (copilot-chat--handle-progress
                   (list :token "test-token"
                         :value (list :kind "report"
                                      :reply "streamed line\n"))))
                ;; The stream did not yank the window down to the bottom.
                (expect (window-point win) :to-equal 3)))
          (delete-other-windows)
          (kill-buffer buf)
          (kill-buffer other))))

    (it "leaves the SELECTED window scrolled up untouched"
      ;; The common case: the user is reading the chat in the selected
      ;; window, scrolled up.  A bare `goto-char' would move buffer point
      ;; (which is the selected window's point) to the bottom.
      (let ((buf (get-buffer-create "*copilot-chat-test-sticky-selected*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t)
                (let ((inhibit-read-only t))
                  (insert "You:\nhi\n\nCopilot:\nline\nline\nline\n")))
              (set-window-buffer (selected-window) buf)
              (set-window-point (selected-window) 3)
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (copilot-chat--handle-progress
                 (list :token "test-token"
                       :value (list :kind "report" :reply "streamed line\n"))))
              (expect (window-point (selected-window)) :to-equal 3))
          (kill-buffer buf)))))

  ;;
  ;; Turn-end desktop notification
  ;;

  (describe "turn-end notification"
    ;; Drive the streamed "end" progress with a turn start time set far
    ;; enough in the past, and spy on both the notifier and the focus
    ;; check so nothing depends on the real window layout or wall clock.
    (defun copilot-chat-test--drive-end (buf &optional start-offset)
      "Send an \"end\" progress for BUF, its turn having started START-OFFSET seconds ago."
      (with-current-buffer buf
        (copilot-chat-mode)
        (setq copilot-chat--streaming-p t)
        (setq copilot-chat--turn-start-time
              (- (float-time) (or start-offset 60))))
      (let ((copilot-chat--active-buffers (list (cons "test-token" buf))))
        (copilot-chat--handle-progress
         (list :token "test-token" :value (list :kind "end")))))

    (it "notifies when the turn ran long enough and the chat is not focused"
      (let ((buf (get-buffer-create "*copilot-chat-test-notify*"))
            (copilot-chat-notify-after-seconds 10))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--turn-buffer-focused-p
                      :and-return-value nil)
              (spy-on 'copilot-chat--notify)
              (copilot-chat-test--drive-end buf 60)
              (expect 'copilot-chat--notify :to-have-been-called))
          (kill-buffer buf))))

    (it "does not notify when the chat buffer is focused"
      (let ((buf (get-buffer-create "*copilot-chat-test-notify-focused*"))
            (copilot-chat-notify-after-seconds 10))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--turn-buffer-focused-p
                      :and-return-value t)
              (spy-on 'copilot-chat--notify)
              (copilot-chat-test--drive-end buf 60)
              (expect 'copilot-chat--notify :not :to-have-been-called))
          (kill-buffer buf))))

    (it "does not notify when the turn was shorter than the threshold"
      (let ((buf (get-buffer-create "*copilot-chat-test-notify-fast*"))
            (copilot-chat-notify-after-seconds 10))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--turn-buffer-focused-p
                      :and-return-value nil)
              (spy-on 'copilot-chat--notify)
              (copilot-chat-test--drive-end buf 2)
              (expect 'copilot-chat--notify :not :to-have-been-called))
          (kill-buffer buf))))

    (it "does not notify when notifications are disabled"
      (let ((buf (get-buffer-create "*copilot-chat-test-notify-off*"))
            (copilot-chat-notify-after-seconds nil))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--turn-buffer-focused-p
                      :and-return-value nil)
              (spy-on 'copilot-chat--notify)
              (copilot-chat-test--drive-end buf 60)
              (expect 'copilot-chat--notify :not :to-have-been-called))
          (kill-buffer buf))))

    (it "swallows a failing backend without breaking the turn end"
      (let ((buf (get-buffer-create "*copilot-chat-test-notify-throw*"))
            (copilot-chat-notify-after-seconds 10))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--turn-buffer-focused-p
                      :and-return-value nil)
              (spy-on 'copilot-chat--notify
                      :and-throw-error 'error)
              ;; The end handling must still complete: no error escapes,
              ;; streaming stops and the token is cleaned up.
              (let ((copilot-chat--active-buffers
                     (list (cons "test-token" buf))))
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--streaming-p t)
                  (setq copilot-chat--turn-start-time
                        (- (float-time) 60)))
                (copilot-chat--handle-progress
                 (list :token "test-token" :value (list :kind "end")))
                (expect copilot-chat--active-buffers :not :to-be-truthy)
                (with-current-buffer buf
                  (expect copilot-chat--streaming-p :not :to-be-truthy))))
          (kill-buffer buf))))

    (it "clears the start time when a turn is cancelled"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (spy-on 'copilot--connection-alivep :and-return-value nil)
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t
                      copilot-chat--turn-start-time (- (float-time) 60)))
              (copilot-chat-stop)
              (with-current-buffer buf
                (expect copilot-chat--turn-start-time :to-be nil)))
          (kill-buffer buf))))

    (describe "copilot-chat--notify backend cascade"
      (it "falls through to osascript when D-Bus fails"
        (spy-on 'copilot-chat--notify-dbus :and-return-value nil)
        (spy-on 'copilot-chat--notify-osascript :and-return-value t)
        (spy-on 'message)
        (copilot-chat--notify "T" "B")
        (expect 'copilot-chat--notify-osascript :to-have-been-called)
        (expect 'message :not :to-have-been-called))

      (it "falls through to message when no desktop backend works"
        (spy-on 'copilot-chat--notify-dbus :and-return-value nil)
        (spy-on 'copilot-chat--notify-osascript :and-return-value nil)
        (spy-on 'message)
        (copilot-chat--notify "T" "B")
        (expect 'message :to-have-been-called-with "%s: %s" "T" "B")))

    (describe "copilot-chat--applescript-quote"
      (it "escapes quotes and backslashes"
        (expect (copilot-chat--applescript-quote "a\"b\\c")
                :to-equal "\"a\\\"b\\\\c\""))

      (it "escapes a newline as \\n rather than leaving a raw linefeed"
        (expect (copilot-chat--applescript-quote "line1\nline2")
                :to-equal "\"line1\\nline2\"")
        ;; No raw control character survives in the literal.
        (expect (string-match-p "\n"
                                (copilot-chat--applescript-quote "a\nb"))
                :to-be nil))))

  (describe "copilot-chat--error-text"
    (it "returns a bare string error unchanged"
      (expect (copilot-chat--error-text "boom") :to-equal "boom"))

    (it "extracts the message from a structured error"
      (expect (copilot-chat--error-text '(:code 500 :message "overloaded"))
              :to-equal "overloaded"))

    (it "returns nil when there is no error"
      (expect (copilot-chat--error-text nil) :to-be nil)))

  (describe "copilot-chat--handle-request-error"
    (it "shows a failed request's error message, not the raw error"
      (let ((buf (get-buffer-create "*copilot-chat-test-request-error*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--work-done-token "tok"
                      copilot-chat--current-request "q"))
              (spy-on 'message)
              (copilot-chat--handle-request-error
               '(:code -32603 :message "Conversation with id c1 does not exist")
               "turn" buf "tok")
              (with-current-buffer buf
                (expect (buffer-string)
                        :to-match "\\[Error: Conversation with id c1 does not exist\\]")
                (expect (buffer-string) :not :to-match ":code")))
          (kill-buffer buf)))))

  ;;
  ;; Context handler
  ;;

  (describe "copilot-chat--handle-context"
    (it "returns nil for unknown skills"
      (expect (copilot-chat--handle-context
               (list :skillId "unknown-skill"))
              :to-equal nil))

    (it "returns context for current-editor skill"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo () nil)")
        (let* ((source-buf (current-buffer))
               (chat-buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-current-buffer chat-buf
                  (copilot-chat-mode)
                  (setq copilot-chat--source-buffer source-buf))
                ;; jsonrpc dispatches requests inside `with-temp-buffer',
                ;; so the handler never runs with the chat buffer current.
                (let* ((reply (with-temp-buffer
                                (copilot--handle-request
                                 nil 'conversation/context
                                 (list :skillId "current-editor"))))
                       (result (aref reply 0)))
                  (expect result :to-be-truthy)
                  (expect (plist-get result :languageId) :to-equal "emacs-lisp")
                  (expect (plist-get result :uri)
                          :to-equal (with-current-buffer source-buf
                                      (copilot--get-uri)))))
            (kill-buffer chat-buf)))))

    (it "returns nil for current-editor when there is no chat buffer"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (expect (copilot-chat--handle-context
               (list :skillId "current-editor"))
              :to-be nil)))

  (describe "copilot-chat--tuple-reply"
    (it "wraps the handler result in a [result, error] pair"
      (expect (funcall (copilot-chat--tuple-reply
                        (lambda (msg) (list :result (plist-get msg :name))))
                       (list :name "run_in_terminal"))
              :to-equal (vector (list :result "run_in_terminal") nil)))

    (it "is how the server's agent requests are answered"
      (spy-on 'copilot-chat--handle-context :and-return-value nil)
      (spy-on 'copilot-chat--handle-tool-confirmation
              :and-return-value (list :result "accept"))
      (spy-on 'copilot-chat--handle-tool-invocation
              :and-return-value (list :status "success"))
      (dolist (method '(conversation/context
                        conversation/invokeClientToolConfirmation
                        conversation/invokeClientTool))
        (let ((reply (copilot--handle-request nil method (list :name "x"))))
          (expect (vectorp reply) :to-be-truthy)
          (expect (length reply) :to-equal 2)
          (expect (aref reply 1) :to-be nil)))))

  (describe "copilot-chat--json-safe"
    (it "decodes a unibyte string as UTF-8"
      (let ((safe (copilot-chat--json-safe
                   (encode-coding-string "café" 'utf-8))))
        (expect safe :to-equal "café")
        (expect (multibyte-string-p safe) :to-be-truthy)))

    (it "replaces raw bytes and surrogates with U+FFFD"
      (expect (copilot-chat--json-safe
               (concat (decode-coding-string "caf\351" 'utf-8)
                       (string #xd800) "é"))
              :to-equal "caf\ufffd\ufffdé"))

    (it "leaves valid text alone"
      (let ((text "naïve ✓ \0 text"))
        (expect (copilot-chat--json-safe text) :to-be text)))

    (it "walks plists and vectors"
      (expect (copilot-chat--json-safe
               (list :status "success"
                     :content (vector (list :value (string #xd800)))
                     :flag :json-false))
              :to-equal (list :status "success"
                              :content (vector (list :value "\ufffd"))
                              :flag :json-false))))

  (describe "replies with undecodable text"
    ;; jsonrpc serializes the reply after the handler returns; when that
    ;; fails no reply is sent and the agent turn hangs.
    (before-each (spy-on 'copilot-chat--insert-tool-status))

    (it "keeps a tool result serializable"
      (spy-on 'copilot-chat--run-process :and-return-value
              (list :output (decode-coding-string "caf\351\n" 'utf-8)
                    :status 'success :exit-code 0))
      (let ((reply (copilot--handle-request
                    nil 'conversation/invokeClientTool
                    (list :name "run_in_terminal"
                          :input (list :command "cat latin1.txt")))))
        (when (fboundp 'json-serialize)
          (expect (json-serialize reply :null-object nil
                                  :false-object :json-false)
                  :not :to-throw))
        (expect (plist-get (aref (plist-get (aref reply 0) :content) 0)
                           :value)
                :to-equal "caf\ufffd\n")))

    (it "keeps a workspace/readFile reply serializable"
      (let ((tmp (make-temp-file "copilot-read")))
        (unwind-protect
            (let ((coding-system-for-write 'no-conversion))
              (with-temp-file tmp
                (set-buffer-multibyte nil)
                (insert "caf\351\n"))
              (let ((reply (copilot--handle-request
                            nil 'workspace/readFile
                            (list :uri (copilot--path-to-uri tmp)))))
                (when (fboundp 'json-serialize)
                  (expect (json-serialize reply) :not :to-throw))
                (expect (plist-get reply :content) :to-equal "caf\ufffd\n")))
          (delete-file tmp))))

    (it "keeps a workspace/findTextInFiles reply serializable"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value
              (list (concat "a.txt:1:"
                            (decode-coding-string "caf\351" 'utf-8))))
      (let ((reply (copilot--handle-request
                    nil 'workspace/findTextInFiles
                    (list :baseUri "file:///proj" :query "caf"))))
        (when (fboundp 'json-serialize)
          (expect (json-serialize reply) :not :to-throw))
        (expect (plist-get (aref (plist-get reply :matches) 0) :lineText)
                :to-equal "caf\ufffd")))

    (it "keeps a workspace/readDirectory reply serializable"
      ;; A file name that is not valid UTF-8 decodes to raw bytes.
      (spy-on 'file-directory-p :and-return-value t)
      (spy-on 'directory-files-and-attributes :and-return-value
              (list (list (decode-coding-string "caf\351" 'utf-8) nil)))
      (let ((reply (copilot--handle-request
                    nil 'workspace/readDirectory
                    (list :uri "file:///proj"))))
        (when (fboundp 'json-serialize)
          (expect (json-serialize reply) :not :to-throw))
        (expect (plist-get (aref (plist-get reply :entries) 0) :name)
                :to-equal "caf\ufffd"))))

  ;;
  ;; Context doc generation
  ;;

  (describe "copilot-chat--generate-context-doc"
    (it "returns nil when source buffer is nil"
      (with-temp-buffer
        (setq copilot-chat--source-buffer nil)
        (expect (copilot-chat--generate-context-doc) :not :to-be-truthy)))

    (it "returns nil when source buffer is dead"
      (let ((dead-buf (generate-new-buffer " *dead*")))
        (kill-buffer dead-buf)
        (with-temp-buffer
          (setq copilot-chat--source-buffer dead-buf)
          (expect (copilot-chat--generate-context-doc) :not :to-be-truthy))))

    (it "returns a doc for the live source buffer"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(message \"hello\")")
        (let ((source-buf (current-buffer)))
          (with-temp-buffer
            (setq copilot-chat--source-buffer source-buf)
            (let ((doc (copilot-chat--generate-context-doc)))
              (expect doc :to-be-truthy)
              (expect (plist-get doc :uri)
                      :to-equal (with-current-buffer source-buf (copilot--get-uri)))
              (expect (plist-get doc :languageId) :to-equal "emacs-lisp"))))))

    (it "suppresses the indentation-offset warning while generating"
      (with-temp-buffer
        (let ((source-buf (current-buffer))
              (captured 'unset))
          (setq copilot-chat--source-buffer source-buf)
          (spy-on 'copilot--generate-doc :and-call-fake
                  (lambda () (setq captured copilot-indent-offset-warning-disable)
                    '()))
          (copilot-chat--generate-context-doc)
          (expect captured :to-be t))))

    (it "leaves out the buffer's text, which the server reads itself"
      (with-temp-buffer
        (insert "x = 1\n")
        (setq copilot-chat--source-buffer (current-buffer))
        (expect (plist-member (copilot-chat--generate-context-doc) :source)
                :not :to-be-truthy))))

  ;;
  ;; Inline error display
  ;;

  (describe "copilot-chat--insert-error"
    (it "inserts error message in chat buffer"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (copilot-chat--insert-error "Something went wrong")
              (with-current-buffer buf
                (expect (buffer-string) :to-match "\\[Error: Something went wrong\\]")))
          (kill-buffer buf))))

    (it "does nothing when no chat buffer exists"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      ;; Should not error
      (copilot-chat--insert-error "test error"))

    ;; Deciding which windows follow only after inserting would leave
    ;; one behind once the insertion runs past a couple of lines.
    (it "keeps a window at the end of the chat following a long error"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (save-window-excursion
              (with-current-buffer buf (copilot-chat-mode))
              (let ((win (split-window)))
                (set-window-buffer win buf)
                (copilot-chat--insert-error "line 1\nline 2\nline 3\nline 4")
                (expect (window-point win)
                        :to-equal (with-current-buffer buf (point-max)))))
          (kill-buffer buf))))

    (it "keeps a window at the end of the chat following review results"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (save-window-excursion
              (with-current-buffer buf (copilot-chat-mode))
              (let ((win (split-window)))
                (set-window-buffer win buf)
                (spy-on 'copilot-chat--format-review-comment
                        :and-return-value "x.py:1\nexplanation\nmore\nmore\n")
                (copilot-chat--insert-review-results '((:message "m")) "/proj/")
                (expect (window-point win)
                        :to-equal (with-current-buffer buf (point-max)))))
          (kill-buffer buf)))))

  ;;
  ;; Insert prompt
  ;;

  (describe "copilot-chat--insert-prompt"
    (it "inserts formatted prompt into buffer"
      (with-temp-buffer
        (copilot-chat-mode)
        (let ((inhibit-read-only t))
          (copilot-chat--insert-prompt "What is Emacs?")
          (expect (buffer-string) :to-match "You:")
          (expect (buffer-string) :to-match "What is Emacs?")
          (expect (buffer-string) :to-match "Copilot:"))))

    (it "produces the exact markdown scaffolding by default"
      (with-temp-buffer
        (let ((copilot-chat-frontend 'markdown)
              (inhibit-read-only t))
          (copilot-chat-mode)
          (copilot-chat--insert-prompt "What is Emacs?")
          (expect (substring-no-properties (buffer-string))
                  :to-equal "You:\nWhat is Emacs?\n\nCopilot:\n"))))

    (it "produces Org headings with the org frontend"
      (with-temp-buffer
        (let ((copilot-chat-frontend 'org)
              (inhibit-read-only t))
          (copilot-chat-mode)
          (copilot-chat--insert-prompt "What is Emacs?")
          (expect (substring-no-properties (buffer-string))
                  :to-equal "* You\nWhat is Emacs?\n\n** Copilot\n"))))

    ;; `copilot-chat' shows the buffer before inserting the prompt, so a
    ;; fresh chat window starts with its point at the end of an empty
    ;; buffer.  It has to stay there, or the reply never scrolls into view.
    (it "keeps a window that was at the end of the chat following it"
      (with-temp-buffer
        (copilot-chat-mode)
        (save-window-excursion
          (let ((win (split-window)))
            (set-window-buffer win (current-buffer))
            (copilot-chat--insert-prompt "What is Emacs?")
            (expect (window-point win) :to-equal (point-max))))))

    (it "leaves a window scrolled up to earlier output where it is"
      (with-temp-buffer
        (copilot-chat-mode)
        (let ((inhibit-read-only t))
          (insert "You:\nfirst\n\nCopilot:\nline 1\nline 2\nline 3\n"))
        (save-window-excursion
          (let ((win (split-window)))
            (set-window-buffer win (current-buffer))
            (set-window-point win 1)
            (copilot-chat--insert-prompt "second")
            (expect (window-point win) :to-equal 1))))))

  ;;
  ;; Org frontend
  ;;

  (describe "org frontend"
    (it "sets up the buffer without error and keeps special-mode intact"
      (with-temp-buffer
        (let ((copilot-chat-frontend 'org))
          (copilot-chat-mode)
          (expect (derived-mode-p 'special-mode) :to-be-truthy)
          (expect buffer-read-only :to-be-truthy)
          (expect (lookup-key copilot-chat-mode-map (kbd "C-c C-c"))
                  :to-equal #'copilot-chat-send))))

    (it "extracts fenced code blocks from an org-frontend buffer"
      (with-temp-buffer
        (let ((copilot-chat-frontend 'org)
              (inhibit-read-only t))
          (copilot-chat-mode)
          (copilot-chat--insert-prompt "show me elisp")
          (goto-char (point-max))
          (insert "Here you go:\n```elisp\n(foo)\n```\n")
          (let ((blocks (copilot-chat--code-blocks)))
            (expect (length blocks) :to-equal 1)
            (expect (plist-get (nth 0 blocks) :lang) :to-equal "elisp")
            (expect (plist-get (nth 0 blocks) :code)
                    :to-equal "(foo)\n")))))

    (it "actually fontifies Org markup, not just sets up without error"
      (assume (require 'org nil t) "org is not available")
      (with-temp-buffer
        (let ((copilot-chat-frontend 'org)
              (inhibit-read-only t))
          (copilot-chat-mode)
          (copilot-chat--insert-prompt "hi")
          (goto-char (point-max))
          (insert "some *bold* text\n")
          (font-lock-ensure)
          ;; The whole point of the org frontend: emphasis and headings
          ;; must carry Org faces, not render as plain text with literal
          ;; markers.
          (goto-char (point-min))
          (search-forward "bold")
          (expect (memq 'bold
                        (let ((f (get-text-property (match-beginning 0) 'face)))
                          (if (listp f) f (list f))))
                  :to-be-truthy)
          (goto-char (point-min))
          (search-forward "You")
          (expect (get-text-property (match-beginning 0) 'face)
                  :not :to-be nil)))))

  ;;
  ;; Markdown frontend
  ;;

  (describe "markdown frontend"
    :var (buf)
    (before-each
      (setq buf (get-buffer-create "*copilot-chat-test-markdown*"))
      (with-current-buffer buf
        (let ((copilot-chat-frontend 'markdown))
          (copilot-chat-mode))
        (setq copilot-chat--streaming-p t)))

    (after-each
      (kill-buffer buf))

    (it "natively fontifies a fenced code block streamed in chunks"
      (assume (require 'markdown-mode nil t) "markdown-mode is not available")
      ;; Feed the reply in small pieces, fontifying only what each one
      ;; added, the way redisplay does after a change, so the closing
      ;; fence arrives after the rest of the block was already fontified
      ;; and has to widen the refontification back to the opening one.
      (let ((copilot-chat--active-buffers (list (cons "test-token" buf)))
            (reply (concat "Try:\n\n```elisp\n(defun foo () 1)\n```\n\n"
                           "Or:\n\n```python\ndef foo():\n    return 1\n```\n")))
        (dotimes (i (ceiling (length reply) 3.0))
          (let ((start (with-current-buffer buf (point-max))))
            (copilot-chat--handle-progress
             (list :token "test-token"
                   :value (list :kind "report"
                                :reply (substring reply (* i 3)
                                                  (min (length reply)
                                                       (* (1+ i) 3))))))
            (with-current-buffer buf
              (font-lock-fontify-region (min start (point-max))
                                        (point-max))))))
      (with-current-buffer buf
        (goto-char (point-min))
        (dolist (keyword '("defun" "return"))
          (search-forward keyword)
          (let* ((f (get-text-property (match-beginning 0) 'face))
                 (faces (if (listp f) f (list f))))
            (expect (memq 'font-lock-keyword-face faces) :to-be-truthy)
            (expect (memq 'markdown-inline-code-face faces)
                    :not :to-be-truthy)))))

    (it "leaves underscores inside words alone"
      (assume (require 'markdown-mode nil t) "markdown-mode is not available")
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (insert "Write tests for is_prime in test_primes.py\n"))
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "is_prime")
        (let* ((underscore (+ (match-beginning 0) 2))
               (f (get-text-property (1+ underscore) 'face))
               (faces (if (listp f) f (list f))))
          (expect (get-text-property underscore 'invisible) :to-be nil)
          (expect (memq 'markdown-italic-face faces) :not :to-be-truthy))))

    (it "still renders emphasis with underscores around whole words"
      (assume (require 'markdown-mode nil t) "markdown-mode is not available")
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (insert "This is _really_ it\n"))
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "really")
        (let* ((f (get-text-property (match-beginning 0) 'face))
               (faces (if (listp f) f (list f))))
          (expect (memq 'markdown-italic-face faces) :to-be-truthy))))

    (it "keeps a fenced code block native when it is refontified"
      (assume (require 'markdown-mode nil t) "markdown-mode is not available")
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (insert "```elisp\n(defun foo () 1)\n```\n"))
        (font-lock-ensure)
        (font-lock-flush)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "defun")
        (let* ((f (get-text-property (match-beginning 0) 'face))
               (faces (if (listp f) f (list f))))
          (expect (memq 'font-lock-keyword-face faces) :to-be-truthy)
          (expect (memq 'markdown-inline-code-face faces)
                  :not :to-be-truthy)))))

  ;;
  ;; Mode-line lighter
  ;;

  (describe "copilot-chat--mode-line"
    (it "shows streaming status when active"
      (with-temp-buffer
        (copilot-chat-mode)
        (setq copilot-chat--streaming-p t)
        (expect (copilot-chat--mode-line) :to-match "Streaming")))

    (it "shows plain name when idle"
      (with-temp-buffer
        (copilot-chat-mode)
        (setq copilot-chat--streaming-p nil)
        (expect (copilot-chat--mode-line) :to-equal " Copilot-Chat")
        (expect (copilot-chat--mode-line) :not :to-match "Streaming"))))

  ;;
  ;; Reset
  ;;

  (describe "copilot-chat-reset"
    (it "clears state and buffer"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "test-conv")
                (setq copilot-chat--current-turn-id "test-turn")
                (let ((inhibit-read-only t))
                  (insert "some content")))
              (spy-on 'copilot--connection-alivep :and-return-value nil)
              (copilot-chat-reset)
              (with-current-buffer buf
                (expect copilot-chat--conversation-id :not :to-be-truthy)
                (expect copilot-chat--current-turn-id :not :to-be-truthy)
                (expect (buffer-string) :to-equal "")))
          (kill-buffer buf))))

    (it "does nothing when no chat buffer exists"
      ;; Should not error
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (copilot-chat-reset))

    (it "cancels the first turn and ignores its late reply"
      ;; The conversation id is not known yet, so there is nothing to
      ;; destroy; the turn itself must still be stopped, and its reply
      ;; must not bring the old conversation back.
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (let ((copilot-chat--active-buffers nil)
            (captured nil))
        (unwind-protect
            (progn
              (spy-on 'display-buffer)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'jsonrpc-notify)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest args)
                        (push (list method params args) captured)
                        (list 42)))
              (with-temp-buffer (copilot-chat "q1"))
              (let* ((create (assq 'conversation/create captured))
                     (token (plist-get (nth 1 create) :workDoneToken)))
                (copilot-chat--handle-progress
                 (list :token token :value '(:kind "begin")))
                (copilot-chat--handle-progress
                 (list :token token :value '(:kind "report" :reply "old ")))
                (copilot-chat-reset)
                (expect 'jsonrpc-notify :to-have-been-called-with
                        nil '$/cancelRequest '(:id 42))
                (copilot-chat--handle-progress
                 (list :token token :value '(:kind "report" :reply "answer")))
                (copilot-chat--handle-progress
                 (list :token token :value '(:kind "end")))
                (setq captured nil)
                (funcall (plist-get (nth 2 create) :success-fn)
                         '(:conversationId "conv-old" :turnId "t1"))
                (with-current-buffer copilot-chat--buffer-name
                  (expect (buffer-string) :to-equal "")
                  (expect copilot-chat--conversation-id :to-be nil)
                  (expect copilot-chat--streaming-p :to-be nil)
                  (expect copilot-chat--turns :to-be nil))
                ;; The orphaned conversation is destroyed, not leaked.
                (expect (plist-get (nth 1 (assq 'conversation/destroy captured))
                                   :conversationId)
                        :to-equal "conv-old")))
          (kill-buffer copilot-chat--buffer-name)))))

  ;;
  ;; Compaction
  ;;

  (describe "copilot-chat--context-usage-string"
    (it "returns an empty string for nil context-info"
      (expect (copilot-chat--context-usage-string nil) :to-equal ""))

    (it "drops a trailing .0 from a whole-number percentage"
      (expect (copilot-chat--context-usage-string '(:utilizationPercentage 42.0))
              :to-equal " (context 42% used)"))

    (it "keeps a fractional percentage"
      (expect (copilot-chat--context-usage-string '(:utilizationPercentage 42.5))
              :to-equal " (context 42.5% used)"))

    (it "ignores a non-numeric percentage"
      (expect (copilot-chat--context-usage-string '(:utilizationPercentage nil))
              :to-equal "")))

  (describe "copilot-chat-compact"
    (it "errors when there is no active conversation"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (expect (copilot-chat-compact) :to-throw 'user-error))

    (it "errors while a response is streaming"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--streaming-p t))
              (expect (copilot-chat-compact) :to-throw 'user-error))
          (kill-buffer buf))))

    (it "doesn't ask a restarted server to compact a conversation it never had"
      (let ((buf (get-buffer-create copilot-chat--buffer-name))
            (copilot--connection 'server-2))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1)
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--conversation-connection 'server-1))
              (expect (copilot-chat-compact) :to-throw 'user-error)
              (expect 'jsonrpc--async-request-1 :not :to-have-been-called))
          (kill-buffer buf))))

    (it "sends conversation/compress and reports the turn count on success"
      (let ((buf (get-buffer-create copilot-chat--buffer-name))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--streaming-p nil
                      copilot-chat--current-request nil))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              ;; `copilot--async-request' is a macro; mock the inner
              ;; primitive it expands to and capture the wrapped success-fn.
              (spy-on 'jsonrpc--async-request-1 :and-call-fake
                      (lambda (_conn method params &rest args)
                        (setq captured (list method params args))
                        (list 1)))
              (spy-on 'message)
              (copilot-chat-compact)
              (expect (nth 0 captured) :to-equal 'conversation/compress)
              (expect (plist-get (nth 1 captured) :conversationId)
                      :to-equal "conv-1")
              (funcall (plist-get (nth 2 captured) :success-fn)
                       '(:success t :turnCount 3
                                  :contextInfo (:utilizationPercentage 50.0)))
              (expect 'message :to-have-been-called-with
                      "Copilot Chat: Compacted %d turn%s%s"
                      3 "s" " (context 50% used)"))
          (kill-buffer buf))))

    (it "reports nothing to compact when the server declines"
      (let ((buf (get-buffer-create copilot-chat--buffer-name))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1 :and-call-fake
                      (lambda (_conn method params &rest args)
                        (setq captured (list method params args))
                        (list 1)))
              (spy-on 'message)
              (copilot-chat-compact)
              (funcall (plist-get (nth 2 captured) :success-fn)
                       '(:success :json-false
                                  :error "No new turns since last compression"))
              (expect 'message :to-have-been-called-with
                      "Copilot Chat: Nothing to compact (%s)"
                      "No new turns since last compression"))
          (kill-buffer buf)))))

  ;;
  ;; Destroy
  ;;

  (describe "copilot-chat--destroy"
    (it "cleans up active-buffers for this chat"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (let ((copilot-chat--active-buffers
                     (list (cons "token-1" buf)
                           (cons "token-2" (get-buffer-create " *other*")))))
                (spy-on 'copilot--connection-alivep :and-return-value nil)
                (copilot-chat--destroy)
                ;; Only the entry for buf should be removed
                (expect (length copilot-chat--active-buffers) :to-equal 1)
                (expect (cdar copilot-chat--active-buffers) :not :to-equal buf)
                (kill-buffer " *other*")))
          (kill-buffer buf)))))

  ;;
  ;; Input validation
  ;;

  (describe "copilot-chat (command)"
    (it "rejects empty messages"
      (expect (copilot-chat "") :to-throw 'user-error))

    (it "attaches a file-visiting buffer as context source"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (spy-on 'copilot-chat--create)
      (spy-on 'copilot-chat--send-turn)
      (spy-on 'display-buffer)
      (let ((src (get-buffer-create "*copilot-chat-test-src*")))
        (unwind-protect
            (with-current-buffer src
              (setq buffer-file-name "/tmp/copilot-chat-test.el")
              (copilot-chat "hello")
              (expect (buffer-local-value 'copilot-chat--source-buffer
                                          (get-buffer copilot-chat--buffer-name))
                      :to-be src))
          (with-current-buffer src (setq buffer-file-name nil))
          (kill-buffer src))))

    (it "does not attach a non-file buffer as context source"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (spy-on 'copilot-chat--create)
      (spy-on 'copilot-chat--send-turn)
      (spy-on 'display-buffer)
      (let ((src (get-buffer-create "*copilot-chat-test-scratch*")))
        (unwind-protect
            (with-current-buffer src
              (copilot-chat "hello")
              (expect (buffer-local-value 'copilot-chat--source-buffer
                                          (get-buffer copilot-chat--buffer-name))
                      :to-be nil))
          (kill-buffer src))))

    ;; Issue #543: the chat buffer's default-directory is frozen at its
    ;; creation, so the project must be captured where the command runs.
    (it "captures the invoking buffer's workspace for the chat"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (spy-on 'copilot-chat--create)
      (spy-on 'copilot-chat--send-turn)
      (spy-on 'display-buffer)
      (spy-on 'copilot--buffer-workspace-root :and-return-value "/dired/")
      (let ((src (get-buffer-create "*copilot-chat-test-dired*")))
        (unwind-protect
            (with-current-buffer src
              (copilot-chat "hello")
              (expect (buffer-local-value 'copilot-chat--workspace
                                          (get-buffer copilot-chat--buffer-name))
                      :to-equal "/dired/"))
          (kill-buffer src)))))

  (describe "copilot-chat-send"
    (it "rejects empty messages"
      (expect (copilot-chat-send "") :to-throw 'user-error))

    (it "errors when no chat buffer exists"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (expect (copilot-chat-send "hello") :to-throw 'user-error))

    (it "refuses to send while the last message awaits its answer"
      ;; Nothing streams until the server's begin, but a second message
      ;; would start a second conversation streaming into the same chat.
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (let ((copilot-chat--active-buffers nil)
            (captured nil))
        (unwind-protect
            (progn
              (spy-on 'display-buffer)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc-notify)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method &rest _)
                        (push method captured)
                        (list 1)))
              (with-temp-buffer (copilot-chat "first"))
              (expect (copilot-chat-send "second") :to-throw 'user-error)
              (expect (seq-count (lambda (m) (eq m 'conversation/create))
                                 captured)
                      :to-equal 1)
              (with-current-buffer copilot-chat--buffer-name
                (expect (buffer-string) :not :to-match "second")))
          (kill-buffer copilot-chat--buffer-name)))))

  (describe "copilot-chat-compose"
    (before-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (spy-on 'copilot-chat--create)
      (spy-on 'copilot-chat--send-turn)
      (spy-on 'display-buffer))

    (it "sends the composed multi-line message as a new conversation"
      (spy-on 'copilot-chat--edit-in-buffer
              :and-return-value "first line\n\nsecond paragraph")
      (copilot-chat-compose)
      (expect 'copilot-chat--create :to-have-been-called)
      (expect (car (spy-calls-args-for 'copilot-chat--create 0))
              :to-equal "first line\n\nsecond paragraph"))

    (it "sends the composed message as a follow-up turn when a conversation exists"
      (spy-on 'copilot-chat--edit-in-buffer :and-return-value "follow-up text")
      (with-current-buffer (get-buffer-create copilot-chat--buffer-name)
        (copilot-chat-mode)
        (setq copilot-chat--conversation-id "conv-1"))
      (copilot-chat-compose)
      (expect 'copilot-chat--send-turn
              :to-have-been-called-with "follow-up text")
      (expect 'copilot-chat--create :not :to-have-been-called))

    (it "does not send whitespace-only input"
      (spy-on 'copilot-chat--edit-in-buffer :and-return-value "   \n\t ")
      (expect (copilot-chat-compose) :to-throw 'user-error)
      (expect 'copilot-chat--create :not :to-have-been-called)
      (expect 'copilot-chat--send-turn :not :to-have-been-called))

    (it "does not send when the compose buffer is cancelled"
      (spy-on 'copilot-chat--edit-in-buffer
              :and-call-fake (lambda (&rest _) (signal 'quit nil)))
      (copilot-chat-compose)
      (expect 'copilot-chat--create :not :to-have-been-called)
      (expect 'copilot-chat--send-turn :not :to-have-been-called))

    (it "refuses to compose while a response is streaming"
      ;; The busy check runs before the compose buffer opens, so a long
      ;; draft is not composed only to be discarded by the send guard.
      (spy-on 'copilot-chat--edit-in-buffer)
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t))
              (expect (copilot-chat-compose) :to-throw 'user-error)
              (expect 'copilot-chat--edit-in-buffer
                      :not :to-have-been-called))
          (kill-buffer buf)))))

  (describe "copilot-chat-display"
    (it "errors when no chat buffer exists"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (expect (copilot-chat-display) :to-throw 'user-error))

    (it "displays the existing chat buffer"
      (get-buffer-create copilot-chat--buffer-name)
      (spy-on 'display-buffer)
      (copilot-chat-display)
      (expect 'display-buffer
              :to-have-been-called-with
              (get-buffer copilot-chat--buffer-name))))

  ;;
  ;; Conversation creation params
  ;;

  (describe "copilot-chat--create"
    ;; copilot--async-request is a macro that expands to
    ;; jsonrpc--async-request-1, so we spy on the latter to capture params.
    ;; Issue #543: the request is issued from the chat buffer, which
    ;; visits no file, so the workspace must be the captured one.
    (it "sends the workspace folder captured on the chat buffer"
      (let ((captured-params nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--workspace "/proj/"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (with-current-buffer buf
                (copilot-chat--create "hello" #'ignore))
              (expect (plist-get captured-params :workspaceFolders)
                      :to-equal [(:uri "file:///proj/" :name "proj")]))
          (kill-buffer buf))))

    (it "names the current file, which newer servers read only from the request"
      (let ((captured-params nil)
            (src (get-buffer-create "*copilot-chat-test-source*"))
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer src
                (setq buffer-file-name "/proj/fib.py")
                (insert "def fib(n): pass\n"))
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--source-buffer src))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (with-current-buffer buf
                (copilot-chat--create "what does this do?" #'ignore))
              (expect (plist-get (plist-get captured-params :doc) :uri)
                      :to-equal "file:///proj/fib.py"))
          (with-current-buffer src (set-buffer-modified-p nil)
                               (setq buffer-file-name nil))
          (kill-buffer src)
          (kill-buffer buf))))

    (it "sends allSkills as a boolean"
      (let ((captured-params nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (let ((caps (plist-get captured-params :capabilities)))
                (expect caps :to-be-truthy)
                (expect (plist-get caps :allSkills) :to-equal t)))
          (kill-buffer buf))))

    (it "includes model when copilot-chat-model is set"
      (let ((captured-params nil)
            (copilot-chat-model "gpt-4o")
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :model) :to-equal "gpt-4o")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "gpt-4o"))
          (kill-buffer buf))))

    (it "attaches the BYOK provider name to modelInfo"
      (let ((captured-params nil)
            (copilot-chat-model "claude-opus-4-8")
            (copilot-chat--model-provider "Anthropic")
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get (plist-get captured-params :modelInfo)
                                 :providerName)
                      :to-equal "Anthropic")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "claude-opus-4-8"))
          (kill-buffer buf))))

    (it "does not attach a stale provider to a resolved default"
      (let ((captured-params nil)
            (copilot-chat-model nil)
            (copilot-chat--model-provider "Anthropic")
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot-chat--default-model :and-return-value "auto")
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-member (plist-get captured-params :modelInfo)
                                    :providerName)
                      :to-be nil))
          (kill-buffer buf))))

    (it "sends a server-resolved default when copilot-chat-model is nil"
      (let ((captured-params nil)
            (copilot-chat-model nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot-chat--default-model :and-return-value "auto")
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :model) :to-equal "auto")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "auto"))
          (kill-buffer buf))))

    (it "falls back to the auto model when no default can be resolved"
      (let ((captured-params nil)
            (copilot-chat-model nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :model) :to-equal "auto")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "auto"))
          (kill-buffer buf))))

    (it "clears session tool approvals for a new conversation"
      (let ((copilot-chat--session-approved-tools '("read_file"))
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-return-value (cons nil nil))
              (copilot-chat--create "hello" #'ignore)
              (expect copilot-chat--session-approved-tools :to-be nil))
          (kill-buffer buf))))

    ;; The server answers `conversation/create' only once the whole turn
    ;; is done; jsonrpc's default 10s timeout dropped the reply (and with
    ;; it the conversation id) for any longer turn.
    (it "waits for the reply however long the turn takes"
      (let ((captured-args nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method _params &rest args)
                        (setq captured-args args)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-member captured-args :timeout) :to-be-truthy)
              (expect (plist-get captured-args :timeout) :to-be nil))
          (kill-buffer buf)))))

  ;;
  ;; Follow-up turn params
  ;;

  (describe "copilot-chat--send-turn"
    (it "registers tools for a conversation switched to agent mode"
      (let ((copilot-chat-use-agent-mode t)
            (copilot-chat--tools-registered nil)
            (copilot-chat--server nil)
            (sent nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method &rest _)
                        (push method sent)
                        (cons nil nil)))
              (with-current-buffer buf
                (copilot-chat--send-message "now use the tools"))
              (expect (reverse sent)
                      :to-equal '(conversation/registerTools
                                  conversation/turn)))
          (kill-buffer buf))))

    (it "includes model when copilot-chat-model is set"
      (let ((captured-params nil)
            (copilot-chat-model "gpt-4o")
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--send-turn "follow-up")
              (expect (plist-get captured-params :model) :to-equal "gpt-4o")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "gpt-4o"))
          (kill-buffer buf))))

    (it "sends a server-resolved default when copilot-chat-model is nil"
      (let ((captured-params nil)
            (copilot-chat-model nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot-chat--default-model :and-return-value "auto")
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--send-turn "follow-up")
              (expect (plist-get captured-params :model) :to-equal "auto")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "auto"))
          (kill-buffer buf))))

    (it "falls back to the auto model when no default can be resolved"
      (let ((captured-params nil)
            (copilot-chat-model nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--send-turn "follow-up")
              (expect (plist-get captured-params :model) :to-equal "auto")
              (expect (plist-get (plist-get captured-params :modelInfo) :id)
                      :to-equal "auto"))
          (kill-buffer buf))))

    (it "keeps the chat mode and workspace folders on follow-up turns"
      (let ((captured-params nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot-chat--mode-params
                      :and-return-value (list :chatMode "Agent"
                                              :needToolCallConfirmation t))
              (spy-on 'copilot-chat--workspace-root
                      :and-return-value "/tmp/project/")
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--send-turn "follow-up")
              (expect (plist-get captured-params :chatMode) :to-equal "Agent")
              (expect (plist-get captured-params :needToolCallConfirmation)
                      :to-be t)
              (expect (plist-get (aref (plist-get captured-params
                                                  :workspaceFolders)
                                       0)
                                 :name)
                      :to-equal "project"))
          (kill-buffer buf))))

    (it "waits for the reply however long the turn takes"
      (let ((captured-args nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method _params &rest args)
                        (setq captured-args args)
                        (cons nil nil)))
              (copilot-chat--send-turn "follow-up")
              (expect (plist-member captured-args :timeout) :to-be-truthy)
              (expect (plist-get captured-args :timeout) :to-be nil))
          (kill-buffer buf)))))

  ;;
  ;; Session persistence
  ;;

  (describe "chat session persistence"
    :var (history-dir)
    (before-each
      (setq history-dir (make-temp-file "copilot-chat-history" t))
      ;; The test buffers' default-directory is this repository, which is
      ;; itself a project; keep the history global unless a spec says so.
      (spy-on 'copilot--directory-workspace-root :and-return-value nil))
    (after-each
      (delete-directory history-dir t))

    (describe "turn capture"
      (it "records a completed turn when the end notification arrives"
        (let ((buf (get-buffer-create "*copilot-chat-test-capture*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "hi there"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "Hello ")))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "world")))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (with-current-buffer buf
                  (expect copilot-chat--turns
                          :to-equal '(("hi there" . "Hello world")))
                  (expect copilot-chat--current-request :to-be nil)
                  (expect copilot-chat--reply-chunks :to-be nil)))
            (kill-buffer buf))))

      (it "appends turns in chronological order"
        (let ((buf (get-buffer-create "*copilot-chat-test-capture-order*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--turns '(("first q" . "first a"))
                        copilot-chat--current-request "second q"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "second a")))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (with-current-buffer buf
                  (expect copilot-chat--turns
                          :to-equal '(("first q" . "first a")
                                      ("second q" . "second a")))))
            (kill-buffer buf))))

      (it "records nothing when no request is pending"
        (let ((buf (get-buffer-create "*copilot-chat-test-no-capture*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "stray")))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (with-current-buffer buf
                  (expect copilot-chat--turns :to-be nil)))
            (kill-buffer buf))))

      (it "drops an errored turn instead of recording it"
        (let ((buf (get-buffer-create "*copilot-chat-test-err-capture*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "bad q"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "partial")))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "end"
                                      :result (list :error "boom")))))
                (with-current-buffer buf
                  (expect copilot-chat--turns :to-be nil)
                  (expect copilot-chat--current-request :to-be nil)
                  (expect copilot-chat--reply-chunks :to-be nil)))
            (kill-buffer buf))))

      (it "drops a turn whose reply is empty"
        (let ((buf (get-buffer-create "*copilot-chat-test-empty-capture*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "silent q"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (with-current-buffer buf
                  (expect copilot-chat--turns :to-be nil)))
            (kill-buffer buf)))))

    (describe "review hardening"
      (it "refuses a new message while a turn is in flight"
        (let ((buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "pending"))
                (expect (copilot-chat "hello") :to-throw 'user-error))
            (kill-buffer buf))))

      (it "refuses to restore while a turn is in flight"
        (let ((copilot-chat-history-directory history-dir)
              (buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-file-modes #o600
                  (write-region "(:version 1 :turns ((\"q\" . \"a\")))"
                                nil (expand-file-name "global.eld" history-dir)
                                nil 'silent))
                (spy-on 'copilot--workspace-root :and-return-value nil)
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "pending"))
                (expect (copilot-chat-restore) :to-throw 'user-error))
            (kill-buffer buf))))

      (it "strips text properties read from a history file"
        (let ((copilot-chat-history-directory history-dir))
          (write-region
           "(:version 1 :turns ((\"q\" . #(\"pwned\" 0 5 (keymap t)))))"
           nil (expand-file-name "global.eld" history-dir) nil 'silent)
          (let* ((data (copilot-chat--read-history nil))
                 (turn (car (plist-get data :turns))))
            (expect (text-properties-at 0 (cdr turn)) :to-be nil))))

      (it "pins the restored root so later saves target the same file"
        (let* ((copilot-chat-history-directory history-dir)
               (copilot-chat-save-history t)
               (project-file (copilot-chat--history-file "/proj/")))
          (unwind-protect
              (progn
                (write-region "(:version 1 :turns ((\"q\" . \"a\")))"
                              nil project-file nil 'silent)
                (spy-on 'copilot--workspace-root :and-return-value "/proj/")
                (spy-on 'display-buffer)
                (copilot-chat-restore)
                ;; The workspace can no longer be resolved (e.g. saves
                ;; run in the chat buffer after restart); the pinned
                ;; root must still direct them to the same file.
                (spy-on 'copilot--workspace-root :and-return-value nil)
                (with-current-buffer copilot-chat--buffer-name
                  (setq copilot-chat--turns '(("q2" . "a2")))
                  (copilot-chat--save-history))
                (expect (file-exists-p
                         (expand-file-name "global.eld" history-dir))
                        :to-be nil)
                (with-temp-buffer
                  (insert-file-contents project-file)
                  (expect (buffer-string) :to-match "q2")))
            (when (get-buffer copilot-chat--buffer-name)
              (kill-buffer copilot-chat--buffer-name)))))

      (it "saves the history file readable only by its owner"
        (assume (not (eq system-type 'windows-nt)) "POSIX file modes only")
        (let ((copilot-chat-history-directory
               (expand-file-name "fresh" history-dir))
              (copilot-chat-save-history t)
              (buf (get-buffer-create "*copilot-chat-test-modes*")))
          (unwind-protect
              (progn
                (spy-on 'copilot--workspace-root :and-return-value nil)
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--turns '(("q" . "a")))
                  (copilot-chat--save-history))
                (expect (file-modes
                         (expand-file-name "global.eld"
                                           copilot-chat-history-directory))
                        :to-equal #o600))
            (kill-buffer buf))))

      (it "clears the capture state when cancelling a streaming turn"
        (let ((buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (spy-on 'copilot--connection-alivep :and-return-value nil)
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--streaming-p t
                        copilot-chat--current-request "q"
                        copilot-chat--reply-chunks '("x")))
                (copilot-chat-stop)
                (with-current-buffer buf
                  (expect copilot-chat--current-request :to-be nil)
                  (expect copilot-chat--reply-chunks :to-be nil)))
            (kill-buffer buf)))))

    (describe "saving"
      (it "is disabled by default and writes no file"
        (expect (default-value 'copilot-chat-save-history) :to-be nil)
        (let ((buf (get-buffer-create "*copilot-chat-test-no-save*")))
          (unwind-protect
              (let ((copilot-chat-history-directory history-dir))
                (spy-on 'copilot--workspace-root
                        :and-return-value "/tmp/project/")
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "q"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "report" :reply "a")))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (expect (directory-files history-dir nil "\\.eld\\'")
                        :to-be nil))
            (kill-buffer buf))))

      (it "saves the session after a completed turn and round-trips"
        (let ((buf (get-buffer-create "*copilot-chat-test-save*")))
          (unwind-protect
              (let ((copilot-chat-save-history t)
                    (copilot-chat-history-directory history-dir))
                (spy-on 'copilot--workspace-root
                        :and-return-value "/tmp/project/")
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--current-request "what is Emacs?"))
                (let ((copilot-chat--active-buffers (list (cons "tok" buf))))
                  (copilot-chat--handle-progress
                   (list :token "tok"
                         :value (list :kind "report" :reply "An editor.")))
                  (copilot-chat--handle-progress
                   (list :token "tok" :value (list :kind "end"))))
                (let* ((file (copilot-chat--history-file "/tmp/project/"))
                       (data (with-temp-buffer
                               (insert-file-contents file)
                               (read (current-buffer)))))
                  (expect (plist-get data :version) :to-equal 1)
                  (expect (plist-get data :workspace)
                          :to-equal "/tmp/project/")
                  (expect (plist-get data :turns)
                          :to-equal '(("what is Emacs?" . "An editor.")))))
            (kill-buffer buf))))

      (it "keeps one file for a project, named after its true name"
        ;; So a history saved when roots were always resolved still is
        ;; found from a project opened through a symlink.
        (let ((dir (file-truename (make-temp-file "copilot-link" t)))
              (copilot-chat-history-directory history-dir))
          (unwind-protect
              (progn
                (make-directory (expand-file-name "real" dir))
                (assume (ignore-errors
                          (make-symbolic-link (expand-file-name "real" dir)
                                              (expand-file-name "link" dir))
                          t)
                        "symlinks are not available")
                (expect (copilot-chat--history-file
                         (expand-file-name "link/" dir))
                        :to-equal (expand-file-name
                                   (concat (sha1 (expand-file-name "real/" dir))
                                           ".eld")
                                   history-dir)))
            (delete-directory dir t))))

      (it "names the file \"global\" outside any workspace"
        (let ((copilot-chat-history-directory history-dir))
          (expect (file-name-nondirectory (copilot-chat--history-file nil))
                  :to-equal "global.eld")))

      (it "logs a save failure instead of signalling"
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/project/")
        (spy-on 'write-region :and-throw-error 'error)
        (spy-on 'copilot--log)
        (let ((copilot-chat-save-history t)
              (copilot-chat-history-directory history-dir))
          (with-temp-buffer
            (setq-local copilot-chat--turns '(("q" . "a")))
            (copilot-chat--save-history)))
        (expect 'copilot--log :to-have-been-called)))

    (describe "copilot-chat-restore"
      (before-each
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/project/")
        (spy-on 'display-buffer)
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (spy-on 'jsonrpc--async-request-1)
        (spy-on 'message)
        (when (get-buffer copilot-chat--buffer-name)
          (kill-buffer copilot-chat--buffer-name)))

      (it "renders the transcript and stashes the turns without a server"
        (let ((copilot-chat-history-directory history-dir))
          (with-temp-file (copilot-chat--history-file "/tmp/project/")
            (prin1 '(:version 1
                     :timestamp "2026-07-04T00:00:00+0000"
                     :workspace "/tmp/project/"
                     :turns (("first q" . "first a")
                             ("second q" . "second a")))
                   (current-buffer)))
          (copilot-chat-restore)
          (unwind-protect
              (with-current-buffer copilot-chat--buffer-name
                (expect (buffer-string) :to-match "You:")
                (expect (buffer-string) :to-match "first q")
                (expect (buffer-string) :to-match "first a")
                (expect (buffer-string) :to-match "Copilot:")
                (expect (buffer-string) :to-match "second a")
                (expect copilot-chat--turns
                        :to-equal '(("first q" . "first a")
                                    ("second q" . "second a")))
                (expect copilot-chat--restored-turns
                        :to-equal copilot-chat--turns)
                (expect 'jsonrpc--async-request-1
                        :not :to-have-been-called))
            (kill-buffer copilot-chat--buffer-name))))

      (it "leaves a window showing the chat at the top of the transcript"
        (let ((copilot-chat-history-directory history-dir)
              (buf (get-buffer-create copilot-chat--buffer-name)))
          (with-temp-file (copilot-chat--history-file "/tmp/project/")
            (prin1 '(:version 1
                     :timestamp "2026-07-04T00:00:00+0000"
                     :workspace "/tmp/project/"
                     :turns (("first q" . "first a")
                             ("second q" . "second a")))
                   (current-buffer)))
          (unwind-protect
              (save-window-excursion
                (let ((win (split-window)))
                  (set-window-buffer win buf)
                  (copilot-chat-restore)
                  (expect (window-point win) :to-equal 1)))
            (kill-buffer buf))))

      (it "renders the restored transcript with the org frontend"
        (let ((copilot-chat-history-directory history-dir)
              (copilot-chat-frontend 'org))
          (with-temp-file (copilot-chat--history-file "/tmp/project/")
            (prin1 '(:version 1
                     :timestamp "2026-07-04T00:00:00+0000"
                     :workspace "/tmp/project/"
                     :turns (("first q" . "first a")))
                   (current-buffer)))
          (copilot-chat-restore)
          (unwind-protect
              (with-current-buffer copilot-chat--buffer-name
                (expect (substring-no-properties (buffer-string))
                        :to-match "^\\* You")
                (expect (substring-no-properties (buffer-string))
                        :to-match "^\\*\\* Copilot")
                (expect (buffer-string) :to-match "first q")
                (expect (buffer-string) :to-match "first a"))
            (kill-buffer copilot-chat--buffer-name))))

      (it "errors when there is no saved history"
        (let ((copilot-chat-history-directory history-dir))
          (expect (copilot-chat-restore) :to-throw 'user-error)))

      (it "rejects a garbage history file with a user-error"
        (let ((copilot-chat-history-directory history-dir))
          (with-temp-file (copilot-chat--history-file "/tmp/project/")
            (insert "((((not even elisp"))
          (expect (copilot-chat-restore) :to-throw 'user-error)))

      (it "rejects a well-formed file with the wrong shape"
        (let ((copilot-chat-history-directory history-dir))
          (with-temp-file (copilot-chat--history-file "/tmp/project/")
            (prin1 '(:version 99 :turns "nope") (current-buffer)))
          (expect (copilot-chat-restore) :to-throw 'user-error))))

    (describe "creating a conversation from restored turns"
      (it "replays the restored turns ahead of the new message"
        (let ((captured-params nil)
              (captured-args nil)
              (buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--restored-turns
                        '(("old q" . "old a") ("older q" . "older a"))))
                (spy-on 'copilot--connection-alivep :and-return-value t)
                (spy-on 'jsonrpc--async-request-1
                        :and-call-fake
                        (lambda (_conn _method params &rest args)
                          (setq captured-params params
                                captured-args args)
                          (cons nil nil)))
                (copilot-chat--create "new q" #'ignore)
                (let ((turns (plist-get captured-params :turns)))
                  (expect (length turns) :to-equal 3)
                  (expect (aref turns 0)
                          :to-equal '(:request "old q" :response "old a"))
                  (expect (aref turns 1)
                          :to-equal '(:request "older q" :response "older a"))
                  (expect (aref turns 2)
                          :to-equal '(:request "new q" :response "" :turnId "")))
                ;; A successful create clears the pending restored turns.
                (funcall (plist-get captured-args :success-fn)
                         '(:conversationId "c1" :turnId "t1"))
                (expect (buffer-local-value 'copilot-chat--restored-turns buf)
                        :to-be nil))
            (kill-buffer buf))))

      (it "sends only the new turn when nothing was restored"
        (let ((captured-params nil)
              (buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode))
                (spy-on 'copilot--connection-alivep :and-return-value t)
                (spy-on 'jsonrpc--async-request-1
                        :and-call-fake
                        (lambda (_conn _method params &rest _args)
                          (setq captured-params params)
                          (cons nil nil)))
                (copilot-chat--create "hello" #'ignore)
                (let ((turns (plist-get captured-params :turns)))
                  (expect (length turns) :to-equal 1)
                  (expect (aref turns 0)
                          :to-equal '(:request "hello"
                                      :response "" :turnId ""))))
            (kill-buffer buf)))))

    (describe "housekeeping"
      (it "copilot-chat-reset clears the persistence state"
        (let ((buf (get-buffer-create copilot-chat--buffer-name)))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (copilot-chat-mode)
                  (setq copilot-chat--turns '(("q" . "a"))
                        copilot-chat--restored-turns '(("q" . "a"))
                        copilot-chat--current-request "pending"
                        copilot-chat--reply-chunks '("x")))
                (spy-on 'copilot--connection-alivep :and-return-value nil)
                (copilot-chat-reset)
                (with-current-buffer buf
                  (expect copilot-chat--turns :to-be nil)
                  (expect copilot-chat--restored-turns :to-be nil)
                  (expect copilot-chat--current-request :to-be nil)
                  (expect copilot-chat--reply-chunks :to-be nil)))
            (kill-buffer buf))))

      (it "copilot-chat-reset does not delete the history file"
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (let* ((copilot-chat-history-directory history-dir)
               (file (expand-file-name "global.eld" history-dir)))
          (with-temp-file file
            (prin1 '(:version 1 :turns (("q" . "a"))) (current-buffer)))
          (copilot-chat-reset)
          (expect (file-exists-p file) :to-be-truthy)))

      (it "copilot-chat-clear-history deletes the file after confirmation"
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/project/")
        (spy-on 'yes-or-no-p :and-return-value t)
        (spy-on 'message)
        (let* ((copilot-chat-history-directory history-dir)
               (file (copilot-chat--history-file "/tmp/project/")))
          (with-temp-file file
            (prin1 '(:version 1 :turns (("q" . "a"))) (current-buffer)))
          (copilot-chat-clear-history)
          (expect (file-exists-p file) :not :to-be-truthy)))

      (it "copilot-chat-clear-history keeps the file when declined"
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/project/")
        (spy-on 'yes-or-no-p :and-return-value nil)
        (let* ((copilot-chat-history-directory history-dir)
               (file (copilot-chat--history-file "/tmp/project/")))
          (with-temp-file file
            (prin1 '(:version 1 :turns (("q" . "a"))) (current-buffer)))
          (copilot-chat-clear-history)
          (expect (file-exists-p file) :to-be-truthy)))

      (it "copilot-chat-clear-history errors when there is no file"
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/project/")
        (let ((copilot-chat-history-directory history-dir))
          (expect (copilot-chat-clear-history) :to-throw 'user-error)))))

  ;;
  ;; Default model resolution
  ;;

  (describe "copilot-chat--default-model"
    (before-each
      (setq copilot-chat--resolved-model nil
            copilot-chat--model-resolved nil)
      (spy-on 'copilot--connection-alivep :and-return-value t))

    (it "prefers the auto model to the server-designated chat default"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "gpt-4o" :isChatDefault :json-false)
                    (list :id "claude" :isChatDefault t)
                    (list :id "auto" :isChatDefault :json-false)))
      (expect (copilot-chat--default-model) :to-equal "auto"))

    (it "falls back to the server-designated chat default without an auto model"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "gpt-4o" :isChatDefault :json-false)
                    (list :id "claude" :isChatDefault t)))
      (expect (copilot-chat--default-model) :to-equal "claude"))

    (it "falls back to the first chat model otherwise"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "gpt-4o") (list :id "gemini")))
      (expect (copilot-chat--default-model) :to-equal "gpt-4o"))

    (it "returns nil when the model list is unavailable"
      (spy-on 'copilot-chat--chat-models :and-throw-error 'error)
      (expect (copilot-chat--default-model) :to-be nil))

    (it "does not query the server when the connection is down"
      (spy-on 'copilot--connection-alivep :and-return-value nil)
      (spy-on 'copilot-chat--chat-models)
      (expect (copilot-chat--default-model) :to-be nil)
      (expect 'copilot-chat--chat-models :not :to-have-been-called))

    (it "caches the result, including nil, and queries the server once"
      (spy-on 'copilot-chat--chat-models :and-return-value nil)
      (copilot-chat--default-model)
      (copilot-chat--default-model)
      (expect 'copilot-chat--chat-models :to-have-been-called-times 1))

    (it "retries a failed lookup after a delay instead of caching it"
      (let ((now 1000.0))
        (spy-on 'float-time :and-call-fake (lambda (&rest _) now))
        (spy-on 'copilot-chat--chat-models :and-throw-error 'error)
        (expect (copilot-chat--default-model) :to-be nil)
        (spy-on 'copilot-chat--chat-models :and-return-value
                (list (list :id "gpt-4o" :isChatDefault t)))
        ;; Too soon: a failing server must not stall every message.
        (expect (copilot-chat--default-model) :to-be nil)
        (expect 'copilot-chat--chat-models :not :to-have-been-called)
        (setq now (+ now copilot-chat--model-retry-delay))
        (expect (copilot-chat--default-model) :to-equal "gpt-4o"))))

  (describe "copilot-chat--model-supports-tools-p"
    (it "returns non-nil when the model reports tool support"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "gpt-4o"
                          :capabilities (list :supports (list :tool_calls t)))))
      (expect (copilot-chat--model-supports-tools-p "gpt-4o") :to-be-truthy))

    (it "returns nil when the model reports no tool support"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "gpt-4o"
                          :capabilities (list :supports
                                              (list :tool_calls :json-false)))))
      (expect (copilot-chat--model-supports-tools-p "gpt-4o") :to-be nil))

    (it "assumes support when capabilities are absent"
      (spy-on 'copilot-chat--chat-models :and-return-value
              (list (list :id "auto")))
      (expect (copilot-chat--model-supports-tools-p "auto") :to-be-truthy))

    (it "assumes support when the model is unknown"
      (spy-on 'copilot-chat--chat-models :and-return-value nil)
      (expect (copilot-chat--model-supports-tools-p "mystery") :to-be-truthy)))

  (describe "copilot-chat--maybe-warn-model-lacks-tools"
    (before-each
      (spy-on 'message))

    (it "warns in agent mode when the model can't call tools"
      (let ((copilot-chat-use-agent-mode t))
        (spy-on 'copilot-chat--model :and-return-value "gpt-4o")
        (spy-on 'copilot-chat--model-supports-tools-p :and-return-value nil)
        (copilot-chat--maybe-warn-model-lacks-tools)
        (expect 'message :to-have-been-called)))

    (it "stays quiet when the model supports tools"
      (let ((copilot-chat-use-agent-mode t))
        (spy-on 'copilot-chat--model :and-return-value "gpt-4o")
        (spy-on 'copilot-chat--model-supports-tools-p :and-return-value t)
        (copilot-chat--maybe-warn-model-lacks-tools)
        (expect 'message :not :to-have-been-called)))

    (it "stays quiet when agent mode is off"
      (let ((copilot-chat-use-agent-mode nil))
        (spy-on 'copilot-chat--model-supports-tools-p)
        (copilot-chat--maybe-warn-model-lacks-tools)
        (expect 'copilot-chat--model-supports-tools-p :not :to-have-been-called)
        (expect 'message :not :to-have-been-called)))

    (it "never signals when tool support can't be determined"
      (let ((copilot-chat-use-agent-mode t))
        (spy-on 'copilot-chat--model :and-return-value "gpt-4o")
        (spy-on 'copilot-chat--model-supports-tools-p :and-throw-error 'error)
        (expect (copilot-chat--maybe-warn-model-lacks-tools) :not :to-throw))))

  ;;
  ;; Streaming cancellation
  ;;

  (describe "copilot-chat-stop"
    (it "cancels streaming and inserts cancelled marker"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p t)
                (setq copilot-chat--request-id 42))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc-notify)
              (copilot-chat-stop)
              (with-current-buffer buf
                (expect copilot-chat--streaming-p :not :to-be-truthy)
                (expect copilot-chat--request-id :not :to-be-truthy)
                (expect (buffer-string) :to-match "Cancelled"))
              (expect 'jsonrpc-notify :to-have-been-called))
          (kill-buffer buf))))

    (it "falls back to reset when not streaming"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--streaming-p nil)
                (setq copilot-chat--conversation-id "conv-1")
                (let ((inhibit-read-only t))
                  (insert "some content")))
              (spy-on 'copilot--connection-alivep :and-return-value nil)
              (copilot-chat-stop)
              (with-current-buffer buf
                (expect copilot-chat--conversation-id :not :to-be-truthy)
                (expect (buffer-string) :to-equal "")))
          (kill-buffer buf))))

    (it "cancels a turn the server has not started answering yet"
      ;; Between sending and the server's `begin' nothing is streaming,
      ;; but there is a turn to cancel; resetting would wipe the
      ;; transcript and leave the turn running.
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--turns '(("q1" . "a1")))
                (let ((inhibit-read-only t))
                  (insert "You:\nq1\n\nCopilot:\na1\n\n")))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'jsonrpc-notify)
              (spy-on 'jsonrpc--async-request-1 :and-return-value (list 42))
              (with-current-buffer buf
                (copilot-chat--send-turn "q2")
                (let ((token copilot-chat--work-done-token))
                  (copilot-chat-stop)
                  (expect 'jsonrpc-notify :to-have-been-called-with
                          nil '$/cancelRequest '(:id 42))
                  (expect copilot-chat--conversation-id :to-equal "conv-1")
                  (expect copilot-chat--turns :to-equal '(("q1" . "a1")))
                  (expect (buffer-string) :to-match "a1")
                  (expect (buffer-string) :to-match "Cancelled")
                  (expect copilot-chat--current-request :to-be nil)
                  ;; Whatever the server still sends for it is dropped.
                  (copilot-chat--handle-progress
                   (list :token token :value '(:kind "begin")))
                  (copilot-chat--handle-progress
                   (list :token token :value '(:kind "report" :reply "late")))
                  (expect (buffer-string) :not :to-match "late")
                  (expect copilot-chat--streaming-p :to-be nil))))
          (kill-buffer buf)))))

  (describe "late replies and killed chats"
    :var (captured next-id)
    (before-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (setq captured nil
            next-id 0)
      (spy-on 'display-buffer)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'copilot-chat--default-model :and-return-value nil)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1
              :and-call-fake
              (lambda (_conn method params &rest args)
                (push (list method params args) captured)
                (list (setq next-id (1+ next-id))))))

    (after-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (it "keeps a killed chat's late error out of the next chat"
      (let ((copilot-chat--active-buffers nil))
        (with-temp-buffer (copilot-chat "question A"))
        (let ((create-a (assq 'conversation/create captured)))
          (kill-buffer copilot-chat--buffer-name)
          (setq captured nil)
          (with-temp-buffer (copilot-chat "question B"))
          (let ((token-b (plist-get (nth 1 (assq 'conversation/create captured))
                                    :workDoneToken)))
            (copilot-chat--handle-progress
             (list :token token-b :value '(:kind "begin")))
            (copilot-chat--handle-progress
             (list :token token-b :value '(:kind "report" :reply "B so far")))
            (funcall (plist-get (nth 2 create-a) :error-fn)
                     '(:code -32603 :message "old turn failed"))
            (with-current-buffer copilot-chat--buffer-name
              (expect copilot-chat--streaming-p :to-be-truthy)
              (expect copilot-chat--current-request :to-equal "question B")
              (expect (assoc token-b copilot-chat--active-buffers)
                      :to-be-truthy)
              (expect (buffer-string) :not :to-match "old turn failed")
              (copilot-chat--stop-thinking-indicator))))))

    (it "keeps a stopped turn's late error out of the next turn"
      (let ((copilot-chat--active-buffers nil))
        (with-current-buffer (get-buffer-create copilot-chat--buffer-name)
          (copilot-chat-mode)
          (setq copilot-chat--conversation-id "conv-1")
          (copilot-chat--send-turn "q2")
          (copilot-chat-stop)
          (let ((turn-2 (assq 'conversation/turn captured)))
            (copilot-chat--send-turn "q3")
            ;; The server answers the cancelled request with an error.
            (funcall (plist-get (nth 2 turn-2) :error-fn)
                     '(:code -32800 :message "Request cancelled"))
            (expect copilot-chat--current-request :to-equal "q3")
            (expect (assoc copilot-chat--work-done-token
                           copilot-chat--active-buffers)
                    :to-be-truthy)
            (expect (buffer-string) :not :to-match "Request cancelled")))))

    (it "cancels the turn and destroys the conversation when the chat is killed"
      ;; Otherwise the turn runs on, server-side, and keeps asking for
      ;; tool confirmations for a chat that is gone.
      (let ((copilot-chat--active-buffers nil)
            (request-id nil))
        (with-current-buffer (get-buffer-create copilot-chat--buffer-name)
          (copilot-chat-mode)
          (setq copilot-chat--conversation-id "conv-1")
          (copilot-chat--send-turn "q2")
          (setq request-id copilot-chat--request-id))
        (setq captured nil)
        (kill-buffer copilot-chat--buffer-name)
        (expect 'jsonrpc-notify :to-have-been-called-with
                nil '$/cancelRequest (list :id request-id))
        (expect (plist-get (nth 1 (assq 'conversation/destroy captured))
                           :conversationId)
                :to-equal "conv-1")
        (expect copilot-chat--active-buffers :to-be nil))))

  (describe "server restarts"
    ;; `copilot-diagnose', a crash or an auto-restart replaces the
    ;; connection; nothing the old server knew survives it.
    :var (captured)
    (before-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (setq captured nil)
      (spy-on 'display-buffer)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1
              :and-call-fake
              (lambda (_conn method params &rest args)
                (push (list method params args) captured)
                (list 1))))

    (after-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (defun copilot-chat-test--answer (question answer)
      "Ask QUESTION in a new chat and have the server answer ANSWER."
      (with-temp-buffer (copilot-chat question))
      (let* ((create (assq 'conversation/create captured))
             (token (plist-get (nth 1 create) :workDoneToken)))
        (copilot-chat--handle-progress
         (list :token token
               :value '(:kind "begin" :conversationId "conv-old"
                              :turnId "turn-old")))
        (copilot-chat--handle-progress
         (list :token token :value (list :kind "report" :reply answer)))
        (copilot-chat--handle-progress (list :token token :value '(:kind "end")))
        (funcall (plist-get (nth 2 create) :success-fn)
                 '(:conversationId "conv-old" :turnId "turn-old"))))

    (it "starts a new conversation that replays the transcript"
      (let ((copilot-chat--active-buffers nil)
            (copilot-chat--server nil)
            (copilot--connection 'server-1))
        (copilot-chat-test--answer "q1" "a1")
        (setq copilot--connection 'server-2
              captured nil)
        (with-temp-buffer (copilot-chat "q2"))
        (expect (mapcar #'car captured) :not :to-contain 'conversation/turn)
        (expect (plist-get (nth 1 (assq 'conversation/create captured)) :turns)
                :to-equal [(:request "q1" :response "a1")
                           (:request "q2" :response "" :turnId "")])
        (with-current-buffer copilot-chat--buffer-name
          (expect (buffer-string) :to-match "a1"))))

    (it "starts a new conversation after the server crashed"
      ;; The dead connection is still `copilot--connection' until the next
      ;; request starts a new server.
      (let ((copilot-chat--active-buffers nil)
            (copilot-chat--server nil)
            (copilot--connection 'server-1))
        (copilot-chat-test--answer "q1" "a1")
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (spy-on 'copilot--start-server
                :and-call-fake (lambda () (setq copilot--connection 'server-2)))
        (setq captured nil)
        (with-temp-buffer (copilot-chat "q2"))
        (expect (mapcar #'car captured) :not :to-contain 'conversation/turn)
        (expect (mapcar #'car captured) :to-contain 'conversation/create)))

    (it "retries in a new conversation without the exchange it replaces"
      (let ((copilot-chat--active-buffers nil)
            (copilot-chat--server nil)
            (copilot--connection 'server-1))
        (copilot-chat-test--answer "q1" "a1")
        (setq copilot--connection 'server-2
              captured nil)
        (with-current-buffer copilot-chat--buffer-name
          (copilot-chat-retry))
        (expect (mapcar #'car captured) :not :to-contain 'conversation/turnDelete)
        (expect (plist-get (nth 1 (assq 'conversation/create captured)) :turns)
                :to-equal [(:request "q1" :response "" :turnId "")])))

    (it "keeps what it cached from the request that started the server"
      (let ((copilot-chat--server nil)
            (copilot-chat--modes nil)
            (copilot--connection nil))
        (spy-on 'copilot--connection-alivep
                :and-call-fake (lambda () copilot--connection))
        (spy-on 'copilot--start-server
                :and-call-fake (lambda () (setq copilot--connection 'server-1)))
        (spy-on 'jsonrpc-request
                :and-return-value (vector (list :id "m" :name "m" :kind "Ask")))
        (copilot-chat--available-modes)
        (copilot-chat--available-modes)
        (expect 'jsonrpc-request :to-have-been-called-times 1)))

    (it "forgets what it cached from the old server"
      (let ((copilot-chat--server nil)
            (copilot-chat--modes nil)
            (copilot-chat--templates nil)
            (copilot-chat--mcp-servers nil)
            (copilot-mcp-servers nil)
            (copilot--connection 'server-1))
        (spy-on 'jsonrpc-request
                :and-call-fake
                (lambda (conn method &rest _)
                  (let ((id (format "%s %s" conn method)))
                    (pcase method
                      ('conversation/modes
                       (vector (list :id id :name id :kind "Ask")))
                      ('conversation/templates
                       (vector (list :id id :scopes ["chat-panel"])))
                      ('copilot/models
                       (vector (list :id id :isChatDefault t
                                     :scopes ["chat-panel"])))))))
        (copilot-chat--available-modes)
        (copilot-chat--chat-templates)
        (copilot-chat--default-model)
        (copilot-chat--handle-mcp-tools
         (list :servers (vector (list :name "old-mcp" :status "running"))))
        (setq copilot--connection 'server-2)
        (expect (plist-get (car (copilot-chat--available-modes)) :id)
                :to-equal "server-2 conversation/modes")
        (expect (plist-get (car (copilot-chat--chat-templates)) :id)
                :to-equal "server-2 conversation/templates")
        (expect (copilot-chat--default-model)
                :to-equal "server-2 copilot/models")
        (copilot-chat-list-mcp-tools)
        (with-current-buffer copilot-chat--mcp-buffer-name
          (expect (buffer-string) :not :to-match "old-mcp"))
        ;; What the new server reports is kept, of course.
        (copilot-chat--handle-mcp-tools
         (list :servers (vector (list :name "new-mcp" :status "running"))))
        (copilot-chat-list-mcp-tools)
        (with-current-buffer copilot-chat--mcp-buffer-name
          (expect (buffer-string) :to-match "new-mcp"))
        (kill-buffer copilot-chat--mcp-buffer-name))))

  ;;
  ;; Tool definitions
  ;;

  (describe "copilot-chat--tool-definitions"
    (it "returns a vector of tool definitions"
      (let ((tools (copilot-chat--tool-definitions)))
        (expect (vectorp tools) :to-be-truthy)
        (expect (length tools) :to-equal 5)))

    ;; Issue #580: without it the server offers the model no tool for
    ;; editing an existing file.
    (it "includes the insert_edit_into_file tool the server's edit tools call"
      (let ((tool (cl-find "insert_edit_into_file"
                           (append (copilot-chat--tool-definitions) nil)
                           :key (lambda (tl) (plist-get tl :name))
                           :test #'equal)))
        (expect (plist-get (plist-get tool :inputSchema) :required)
                :to-equal ["filePath" "code"])))

    (it "includes run_in_terminal tool"
      (let* ((tools (append (copilot-chat--tool-definitions) nil))
             (tool (cl-find "run_in_terminal" tools
                            :key (lambda (tl) (plist-get tl :name))
                            :test #'equal)))
        (expect tool :to-be-truthy)
        (expect (plist-get tool :description) :to-be-truthy)
        (expect (plist-get tool :inputSchema) :to-be-truthy)))

    ;; Issue #543: the server rejects the whole registration with
    ;; -32602 when any input property lacks a description.
    (it "describes every input property"
      (dolist (tool (append (copilot-chat--tool-definitions) nil))
        (let ((props (plist-get (plist-get tool :inputSchema) :properties)))
          (expect props :to-be-truthy)
          (while props
            (expect (stringp (plist-get (cadr props) :description))
                    :to-be-truthy)
            (setq props (cddr props)))))))

  ;;
  ;; Workspace resolution
  ;;

  (describe "copilot-chat--workspace-root"
    (it "returns the current buffer's workspace root when it has one"
      (spy-on 'copilot--workspace-root :and-return-value "/here/")
      (with-temp-buffer
        (expect (copilot-chat--workspace-root) :to-equal "/here/")))

    (it "falls back to the workspace captured on the chat buffer"
      ;; Tool requests arrive in a scratch buffer that belongs to no
      ;; project; they must still see the conversation's workspace.
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (let ((chat (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer chat
                (setq-local copilot-chat--workspace "/chat/"))
              (with-temp-buffer
                (expect (copilot-chat--workspace-root) :to-equal "/chat/")))
          (kill-buffer chat))))

    (it "returns nil when nothing resolves"
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      (with-temp-buffer
        (expect (copilot-chat--workspace-root) :to-be nil))))

  (describe "copilot-chat--history-root"
    (it "is the chat's own workspace inside the chat buffer"
      (spy-on 'copilot--buffer-workspace-root :and-return-value "/wrong/")
      (with-temp-buffer
        (copilot-chat-mode)
        (setq-local copilot-chat--workspace "/chat/")
        (expect (copilot-chat--history-root) :to-equal "/chat/")))

    (it "is the invoking buffer's workspace elsewhere"
      (spy-on 'copilot--buffer-workspace-root :and-return-value "/dired/")
      (with-temp-buffer
        (expect (copilot-chat--history-root) :to-equal "/dired/"))))

  (describe "copilot-chat--workspace-folders-param"
    (it "builds a percent-encoded folder entry from the resolved root"
      (spy-on 'copilot-chat--workspace-root :and-return-value "/my proj/")
      (expect (copilot-chat--workspace-folders-param)
              :to-equal '(:workspaceFolders
                          [(:uri "file:///my%20proj/" :name "my proj")])))

    (it "sends an empty vector without a workspace"
      (spy-on 'copilot-chat--workspace-root :and-return-value nil)
      (expect (copilot-chat--workspace-folders-param)
              :to-equal '(:workspaceFolders []))))

  (describe "copilot-chat--workspace-folders-query-param"
    (it "omits the parameter without a workspace"
      (spy-on 'copilot-chat--workspace-root :and-return-value nil)
      (expect (copilot-chat--workspace-folders-query-param) :to-be nil))

    (it "carries the folder when there is a workspace"
      (spy-on 'copilot-chat--workspace-root :and-return-value "/proj/")
      (expect (plist-get (copilot-chat--workspace-folders-query-param)
                         :workspaceFolders)
              :to-equal [(:uri "file:///proj/" :name "proj")])))

  ;;
  ;; Tool result helper
  ;;

  (describe "copilot-chat--tool-result"
    (it "builds a result with status and content"
      (let ((result (copilot-chat--tool-result "success" "output")))
        (expect (plist-get result :status) :to-equal "success")
        (let ((content (plist-get result :content)))
          (expect (vectorp content) :to-be-truthy)
          (expect (plist-get (aref content 0) :value) :to-equal "output")))))

  ;;
  ;; Tool confirmation
  ;;

  (describe "copilot-chat--handle-tool-confirmation"
    (it "auto-approves tools in copilot-chat-auto-approve-tools"
      (let ((copilot-chat-auto-approve-tools '("get_errors" "fetch_web_page")))
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "get_errors"
                       :input (list :filePaths ["foo.el"])))
                :to-equal '(:result "accept"))))

    (it "prompts for tools not in auto-approve list"
      (let ((copilot-chat-auto-approve-tools '("get_errors")))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'allow)
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "run_in_terminal"
                       :input (list :command "ls")))
                :to-equal '(:result "accept"))
        (expect 'copilot-chat--ask-tool :to-have-been-called)))

    (it "dismisses when user declines"
      (let ((copilot-chat-auto-approve-tools nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'deny)
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "run_in_terminal"
                       :input (list :command "rm -rf /")))
                :to-equal '(:result "dismiss"))))

    (it "auto-approves a server tool listed by its full name"
      (let ((copilot-chat-auto-approve-tools '("copilot.read_file")))
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "copilot.read_file"
                       :input (list :filePath "/tmp/x.el")))
                :to-equal '(:result "accept"))))

    (it "does not auto-approve a namespaced tool by its base name alone"
      (let ((copilot-chat-auto-approve-tools '("read_file")))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'deny)
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "copilot.read_file"
                       :input (list :filePath "/tmp/x.el")))
                :to-equal '(:result "dismiss"))
        (expect 'copilot-chat--ask-tool :to-have-been-called)))

    (it "remembers a tool approved with `always' for the session"
      (let ((copilot-chat-auto-approve-tools nil)
            (copilot-chat--session-approved-tools nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'always)
        ;; First call prompts and is approved...
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "copilot.read_file"
                       :input (list :filePath "/tmp/x.el")))
                :to-equal '(:result "accept"))
        (expect copilot-chat--session-approved-tools :to-contain "read_file")
        ;; ...the next call to the same tool is auto-approved without asking.
        (spy-calls-reset 'copilot-chat--ask-tool)
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "copilot.read_file"
                       :input (list :filePath "/tmp/y.el")))
                :to-equal '(:result "accept"))
        (expect 'copilot-chat--ask-tool :not :to-have-been-called)))

    (describe "confirmation prompt"
      (it "summarizes the tool"
        (expect (copilot-chat--confirmation-prompt
                 (list :name "run_in_terminal" :input (list :command "make test")))
                :to-match "run shell command: make test"))

      (it "falls back to the server message for unknown tools"
        (let ((prompt (copilot-chat--confirmation-prompt
                       (list :name "copilot.some_new_tool"
                             :input (list :foo "bar")
                             :message "Allow the new tool to run?"))))
          (expect prompt :to-match "Allow the new tool to run?")
          (expect prompt :not :to-match ":foo")))

      (it "shows the raw input when no summary or server message exists"
        (let ((prompt (copilot-chat--confirmation-prompt
                       (list :name "copilot.mystery_tool"
                             :input (list :command "rm -rf /")))))
          (expect prompt :to-match "mystery_tool")
          (expect prompt :to-match "rm -rf /")))

      (it "stays sensible when the request has no tool name"
        (expect (copilot-chat--confirmation-prompt (list :input nil))
                :not :to-match "run nil"))))

  (describe "copilot-chat--ask-tool"
    (it "maps the yes/no/always choices to decisions"
      (spy-on 'read-multiple-choice :and-return-value '(?y "yes" ""))
      (expect (copilot-chat--ask-tool (list :name "x")) :to-equal 'allow)
      (spy-on 'read-multiple-choice :and-return-value '(?n "no" ""))
      (expect (copilot-chat--ask-tool (list :name "x")) :to-equal 'deny)
      (spy-on 'read-multiple-choice :and-return-value '(?a "always" ""))
      (expect (copilot-chat--ask-tool (list :name "x")) :to-equal 'always)))

  (describe "server-side tool activity logging"
    (it "logs a status line for an approved server tool"
      (let ((copilot-chat-auto-approve-tools '("copilot.read_file")))
        (spy-on 'copilot-chat--insert-tool-status)
        (copilot-chat--handle-tool-confirmation
         (list :name "copilot.read_file" :input (list :filePath "/tmp/x.el")))
        (expect 'copilot-chat--insert-tool-status
                :to-have-been-called-with "read_file" "read file: /tmp/x.el")))

    (it "does not log a client tool at confirmation time"
      ;; Client tools (run_in_terminal etc.) log their own progress while
      ;; executing, so they must not also log here.
      (spy-on 'copilot-chat--ask-tool :and-return-value 'allow)
      (spy-on 'copilot-chat--insert-tool-status)
      (copilot-chat--handle-tool-confirmation
       (list :name "run_in_terminal" :input (list :command "ls")))
      (expect 'copilot-chat--insert-tool-status :not :to-have-been-called))

    (it "does not log a dismissed tool"
      (spy-on 'copilot-chat--ask-tool :and-return-value 'deny)
      (spy-on 'copilot-chat--insert-tool-status)
      (copilot-chat--handle-tool-confirmation
       (list :name "copilot.read_file" :input (list :filePath "/tmp/x.el")))
      (expect 'copilot-chat--insert-tool-status :not :to-have-been-called)))

  ;;
  ;; Tool summary
  ;;

  (describe "copilot-chat--tool-summary"
    (it "describes a terminal command concisely"
      (expect (copilot-chat--tool-summary
               "run_in_terminal" (list :command "ls -la"))
              :to-equal "run shell command: ls -la"))

    (it "describes a file creation by path"
      (expect (copilot-chat--tool-summary
               "create_file" (list :filePath "/tmp/x.el" :content "huge"))
              :to-equal "create file: /tmp/x.el"))

    (it "joins multiple fetch URLs"
      (expect (copilot-chat--tool-summary
               "fetch_web_page" (list :urls ["https://a.com" "https://b.com"]))
              :to-equal "fetch: https://a.com, https://b.com"))

    (it "describes reading a server file by path"
      (expect (copilot-chat--tool-summary
               "read_file" (list :filePath "/tmp/x.el" :offset 1 :limit 50))
              :to-equal "read file: /tmp/x.el"))

    (it "describes a namespaced server tool by its base name"
      (expect (copilot-chat--tool-summary
               "copilot.read_file" (list :filePath "/tmp/x.el"))
              :to-equal "read file: /tmp/x.el"))

    (it "includes the explanation when editing a file"
      (expect (copilot-chat--tool-summary
               "insert_edit_into_file"
               (list :filePath "/tmp/x.el" :explanation "add error handling"))
              :to-equal "edit file /tmp/x.el: add error handling"))

    (it "describes a string replacement edit by path"
      (expect (copilot-chat--tool-summary
               "replace_string_in_file"
               (list :filePath "/tmp/x.el" :oldString "a" :newString "b"))
              :to-equal "edit file: /tmp/x.el"))

    (it "returns nil for tools without a tailored summary"
      (expect (copilot-chat--tool-summary
               "copilot.some_new_tool" (list :foo "bar"))
              :to-be nil)))

  ;;
  ;; Tool edit preview
  ;;

  (describe "copilot-chat--tool-preview"
    (it "previews a file creation with its content"
      (let ((preview (copilot-chat--tool-preview
                      "create_file"
                      (list :filePath "/tmp/x.el" :content "line1\nline2"))))
        (expect preview :to-match "Create /tmp/x.el")
        (expect preview :to-match "\\+line1")
        (expect preview :to-match "\\+line2")))

    (it "previews an edit with explanation and code"
      (let ((preview (copilot-chat--tool-preview
                      "copilot.insert_edit_into_file"
                      (list :filePath "/tmp/x.el"
                            :explanation "add guard"
                            :code "(when x y)"))))
        (expect preview :to-match "Edit /tmp/x.el")
        (expect preview :to-match "add guard")
        (expect preview :to-match "(when x y)")))

    (it "previews a string replacement as a diff"
      (let ((preview (copilot-chat--tool-preview
                      "replace_string_in_file"
                      (list :filePath "/tmp/x.el"
                            :oldString "old" :newString "new"))))
        (expect preview :to-match "-old")
        (expect preview :to-match "\\+new")))

    (it "omits the removed side for a pure insertion"
      (let ((preview (copilot-chat--tool-preview
                      "replace_string_in_file"
                      (list :filePath "/tmp/x.el"
                            :oldString "" :newString "added"))))
        (expect preview :to-match "\\+added")
        ;; No misleading lone "-" line for an empty old string.
        (expect preview :not :to-match "^-")))

    (it "returns nil for read-only and unknown tools"
      (expect (copilot-chat--tool-preview
               "copilot.read_file" (list :filePath "/tmp/x.el"))
              :to-be nil)
      (expect (copilot-chat--tool-preview
               "run_in_terminal" (list :command "ls"))
              :to-be nil)))

  (describe "tool confirmation preview"
    (it "shows a preview buffer when approving an edit tool"
      (let ((copilot-chat-preview-tool-edits t)
            (shown nil))
        (spy-on 'read-multiple-choice :and-call-fake
                (lambda (&rest _)
                  (setq shown (get-buffer "*copilot-chat-tool-preview*"))
                  '(?y "yes" "")))
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "create_file"
                       :input (list :filePath "/tmp/x.el" :content "hi")))
                :to-equal '(:result "accept"))
        ;; The preview buffer existed during the prompt...
        (expect shown :to-be-truthy)
        ;; ...and is cleaned up afterwards.
        (expect (get-buffer "*copilot-chat-tool-preview*") :to-be nil)))

    (it "skips the preview when copilot-chat-preview-tool-edits is nil"
      (let ((copilot-chat-preview-tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'allow)
        (copilot-chat--handle-tool-confirmation
         (list :name "create_file"
               :input (list :filePath "/tmp/x.el" :content "hi")))
        (expect (get-buffer "*copilot-chat-tool-preview*") :to-be nil)))

    (it "does not preview non-editing tools"
      (let ((copilot-chat-preview-tool-edits t))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'deny)
        (copilot-chat--handle-tool-confirmation
         (list :name "run_in_terminal" :input (list :command "ls")))
        (expect (get-buffer "*copilot-chat-tool-preview*") :to-be nil))))

  ;;
  ;; Tool invocation dispatch
  ;;

  (describe "copilot-chat--handle-tool-invocation"
    (it "dispatches run_in_terminal"
      (spy-on 'copilot-chat--execute-run-in-terminal
              :and-return-value (copilot-chat--tool-result "success" "ok"))
      (let ((result (copilot-chat--handle-tool-invocation
                     (list :name "run_in_terminal"
                           :input (list :command "echo hi")))))
        (expect 'copilot-chat--execute-run-in-terminal :to-have-been-called)
        (expect (plist-get result :status) :to-equal "success")))

    (it "dispatches create_file"
      (spy-on 'copilot-chat--execute-create-file
              :and-return-value (copilot-chat--tool-result "success" "ok"))
      (copilot-chat--handle-tool-invocation
       (list :name "create_file"
             :input (list :filePath "/tmp/test" :content "content")))
      (expect 'copilot-chat--execute-create-file :to-have-been-called))

    (it "dispatches insert_edit_into_file"
      (spy-on 'copilot-chat--execute-insert-edit
              :and-return-value (copilot-chat--tool-result "success" "ok"))
      (copilot-chat--handle-tool-invocation
       (list :name "insert_edit_into_file"
             :input (list :filePath "/tmp/test" :code "content")))
      (expect 'copilot-chat--execute-insert-edit :to-have-been-called))

    (it "dispatches get_errors"
      (spy-on 'copilot-chat--execute-get-errors
              :and-return-value (copilot-chat--tool-result "success" "ok"))
      (copilot-chat--handle-tool-invocation
       (list :name "get_errors"
             :input (list :filePaths ["foo.el"])))
      (expect 'copilot-chat--execute-get-errors :to-have-been-called))

    (it "dispatches fetch_web_page"
      (spy-on 'copilot-chat--execute-fetch-web-page
              :and-return-value (copilot-chat--tool-result "success" "ok"))
      (copilot-chat--handle-tool-invocation
       (list :name "fetch_web_page"
             :input (list :urls ["https://example.com"])))
      (expect 'copilot-chat--execute-fetch-web-page :to-have-been-called))

    (it "returns error for unknown tools"
      (let ((result (copilot-chat--handle-tool-invocation
                     (list :name "unknown_tool"
                           :input (list :foo "bar")))))
        (expect (plist-get result :status) :to-equal "error"))))

  ;;
  ;; Editable tool input
  ;;

  (describe "copilot-chat--tool-editable-field"
    (it "names the editable field for each editable client tool"
      (expect (copilot-chat--tool-editable-field "run_in_terminal")
              :to-equal :command)
      (expect (copilot-chat--tool-editable-field "create_file")
              :to-equal :content)
      (expect (copilot-chat--tool-editable-field "fetch_web_page")
              :to-equal :urls))

    (it "offers nothing for a client tool with no useful editable input"
      (expect (copilot-chat--tool-editable-field "get_errors") :to-be nil))

    (it "offers nothing for server and MCP tools"
      ;; A namespaced server tool is run by the server, never by us.
      (expect (copilot-chat--tool-editable-field "copilot.read_file") :to-be nil)
      (expect (copilot-chat--tool-editable-field "copilot.create_file") :to-be nil)
      (expect (copilot-chat--tool-editable-field "some_mcp_tool") :to-be nil)))

  (describe "the edit choice at the confirmation prompt"
    (it "is offered for an editable client tool"
      (let (choices)
        (spy-on 'read-multiple-choice :and-call-fake
                (lambda (_prompt cs) (setq choices cs) '(?y "yes" "")))
        (copilot-chat--ask-tool (list :name "run_in_terminal"
                                      :input (list :command "ls")))
        (expect (assq ?e choices) :to-be-truthy)))

    (it "is not offered for a client tool without an editable field"
      (let (choices)
        (spy-on 'read-multiple-choice :and-call-fake
                (lambda (_prompt cs) (setq choices cs) '(?y "yes" "")))
        (copilot-chat--ask-tool (list :name "get_errors"
                                      :input (list :filePaths ["foo.el"])))
        (expect (assq ?e choices) :to-be nil)))

    (it "is not offered for a server tool"
      (let (choices)
        (spy-on 'read-multiple-choice :and-call-fake
                (lambda (_prompt cs) (setq choices cs) '(?y "yes" "")))
        (copilot-chat--ask-tool (list :name "copilot.read_file"
                                      :input (list :filePath "/tmp/x.el")))
        (expect (assq ?e choices) :to-be nil))))

  (describe "editing a tool's input before it runs"
    (it "stashes the edited input and runs the tool with it"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'edit)
        (spy-on 'copilot-chat--read-tool-field :and-return-value "echo safe")
        (spy-on 'copilot-chat--execute-run-in-terminal
                :and-return-value (copilot-chat--tool-result "success" "ok"))
        ;; Confirming with `edit' accepts the call and stashes the new input.
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "run_in_terminal"
                       :toolCallId "cls_1"
                       :input (list :command "rm -rf /")))
                :to-equal '(:result "accept"))
        (expect copilot-chat--tool-edits :not :to-be nil)
        ;; The later invocation runs with the edited command, not the original.
        (copilot-chat--handle-tool-invocation
         (list :name "run_in_terminal"
               :toolCallId "cls_1"
               :input (list :command "rm -rf /")))
        (expect 'copilot-chat--execute-run-in-terminal
                :to-have-been-called-with (list :command "echo safe"))))

    (it "clears the stash once the edited input has been consumed"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'edit)
        (spy-on 'copilot-chat--read-tool-field :and-return-value "echo safe")
        (spy-on 'copilot-chat--execute-run-in-terminal
                :and-return-value (copilot-chat--tool-result "success" "ok"))
        (copilot-chat--handle-tool-confirmation
         (list :name "run_in_terminal"
               :toolCallId "cls_1"
               :input (list :command "danger")))
        (copilot-chat--handle-tool-invocation
         (list :name "run_in_terminal"
               :toolCallId "cls_1"
               :input (list :command "danger")))
        (expect copilot-chat--tool-edits :to-be nil)))

    (it "leaves an unedited invocation on the server's input"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--execute-run-in-terminal
                :and-return-value (copilot-chat--tool-result "success" "ok"))
        (copilot-chat--handle-tool-invocation
         (list :name "run_in_terminal"
               :toolCallId "cls_9"
               :input (list :command "ls")))
        (expect 'copilot-chat--execute-run-in-terminal
                :to-have-been-called-with (list :command "ls"))))

    (it "clears pending edits when the conversation is destroyed"
      (let ((copilot-chat--tool-edits '(("cls_1" . (:command "x")))))
        (copilot-chat--destroy)
        (expect copilot-chat--tool-edits :to-be nil)))

    (it "declines cleanly when the edit is cancelled"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'edit)
        ;; The user aborts the edit (C-c C-k / C-g both raise quit).
        (spy-on 'copilot-chat--read-tool-field
                :and-call-fake (lambda (&rest _) (signal 'quit nil)))
        ;; A quit must not escape the handler (that would leave the
        ;; server's confirmation request unanswered); it dismisses.
        (expect (copilot-chat--handle-tool-confirmation
                 (list :name "run_in_terminal"
                       :toolCallId "cls_1"
                       :input (list :command "rm -rf /")))
                :to-equal '(:result "dismiss"))
        (expect copilot-chat--tool-edits :to-be nil)))

    (it "edits a shell command through the compose buffer"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'edit)
        ;; The compose helper stands in for the recursive-edit buffer.
        (spy-on 'copilot-chat--edit-in-buffer :and-return-value "echo safe")
        (spy-on 'copilot-chat--execute-run-in-terminal
                :and-return-value (copilot-chat--tool-result "success" "ok"))
        (copilot-chat--handle-tool-confirmation
         (list :name "run_in_terminal"
               :toolCallId "cls_c"
               :input (list :command "rm -rf /")))
        (copilot-chat--handle-tool-invocation
         (list :name "run_in_terminal"
               :toolCallId "cls_c"
               :input (list :command "rm -rf /")))
        (expect 'copilot-chat--execute-run-in-terminal
                :to-have-been-called-with (list :command "echo safe"))))

    (it "edits a fetch_web_page URL list back into a vector"
      (let ((copilot-chat--tool-edits nil))
        (spy-on 'copilot-chat--ask-tool :and-return-value 'edit)
        ;; The compose helper returns whitespace/newline-separated URLs,
        ;; which the field reader splits back into a vector.
        (spy-on 'copilot-chat--edit-in-buffer
                :and-return-value "https://a.test\nhttps://b.test")
        (spy-on 'copilot-chat--execute-fetch-web-page
                :and-return-value (copilot-chat--tool-result "success" "ok"))
        (copilot-chat--handle-tool-confirmation
         (list :name "fetch_web_page"
               :toolCallId "cls_u"
               :input (list :urls ["https://old.test"])))
        (copilot-chat--handle-tool-invocation
         (list :name "fetch_web_page"
               :toolCallId "cls_u"
               :input (list :urls ["https://old.test"])))
        (expect 'copilot-chat--execute-fetch-web-page
                :to-have-been-called-with
                (list :urls ["https://a.test" "https://b.test"])))))

  ;;
  ;; Tool execution
  ;;

  (describe "copilot-chat--run-process"
    (it "captures output and a zero exit code on success"
      (let ((result (copilot-chat--run-process "echo hello")))
        (expect (plist-get result :status) :to-equal 'success)
        (expect (plist-get result :output) :to-match "hello")
        (expect (plist-get result :exit-code) :to-equal 0)))

    (it "reports a non-zero exit as error with its code"
      (let ((result (copilot-chat--run-process "exit 3")))
        (expect (plist-get result :status) :to-equal 'error)
        (expect (plist-get result :exit-code) :to-equal 3)))

    (it "leaves no stray process buffers behind"
      (copilot-chat--run-process "echo hi")
      (expect (seq-filter (lambda (b)
                            (string-prefix-p " *copilot-chat-terminal*"
                                             (buffer-name b)))
                          (buffer-list))
              :to-equal nil)))

  ;;
  ;; Workspace search
  ;;

  (describe "copilot-chat--run-argv"
    (it "captures output and a zero exit code"
      (let ((result (copilot-chat--run-argv "t" '("echo" "hi") 30)))
        (expect (plist-get result :status) :to-equal 'success)
        (expect (plist-get result :output) :to-match "hi")
        (expect (plist-get result :exit-code) :to-equal 0))))

  (describe "copilot-chat--run-ripgrep"
    (it "returns matching lines from a real ripgrep run"
      (assume (copilot-chat--ripgrep) "ripgrep not installed")
      (let* ((dir (make-temp-file "copilot-rg" t)))
        (unwind-protect
            (progn
              (with-temp-file (expand-file-name "a.txt" dir) (insert "needle\n"))
              (with-temp-file (expand-file-name "b.txt" dir) (insert "hay\n"))
              ;; exit 0: a match exists.
              (expect (copilot-chat--run-ripgrep
                       '("--no-heading" "-e" "needle" ".") dir)
                      :to-be-truthy)
              ;; exit 1: no match, treated as empty (not an error).
              (expect (copilot-chat--run-ripgrep
                       '("--no-heading" "-e" "zzzmissing" ".") dir)
                      :to-be nil))
          (delete-directory dir t))))

    (it "returns nil when ripgrep is unavailable"
      (spy-on 'copilot-chat--ripgrep :and-return-value nil)
      (expect (copilot-chat--run-ripgrep '("-e" "x" ".") "/tmp") :to-be nil)))

  (describe "copilot-chat--parse-rg-match"
    (it "parses a path:line:text match relative to dir"
      (let ((m (copilot-chat--parse-rg-match "src/foo.el:42:  (defun bar ())"
                                             "/proj/")))
        (expect (plist-get m :lineNumber) :to-equal 42)
        (expect (plist-get m :lineText) :to-equal "  (defun bar ())")
        (expect (plist-get m :uri) :to-match "/proj/src/foo\\.el")))

    (it "returns nil for a non-match line"
      (expect (copilot-chat--parse-rg-match "no colon number here" "/p")
              :to-be nil)))

  (describe "copilot-chat--handle-find-files"
    (it "returns matching files as a vector of URIs"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value
              '("src/a.el" "src/b.el"))
      (let* ((result (copilot-chat--handle-find-files
                      (list :baseUri "file:///proj" :pattern "*.el")))
             (uris (plist-get result :uris)))
        (expect (vectorp uris) :to-be-truthy)
        (expect (length uris) :to-equal 2)
        (expect (aref uris 0) :to-match "/proj/src/a\\.el")))

    (it "caps results at maxResults"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value
              '("a" "b" "c" "d"))
      (let ((result (copilot-chat--handle-find-files
                     (list :baseUri "file:///proj" :maxResults 2))))
        (expect (length (plist-get result :uris)) :to-equal 2)))

    (it "returns an empty vector when ripgrep is unavailable"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value nil)
      (let ((result (copilot-chat--handle-find-files
                     (list :baseUri "file:///proj" :pattern "*.el"))))
        (expect (plist-get result :uris) :to-equal [])))

    (it "returns an empty vector when no directory can be resolved"
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (spy-on 'copilot-chat--run-ripgrep)
      (let ((result (copilot-chat--handle-find-files (list :pattern "*.el"))))
        (expect (plist-get result :uris) :to-equal [])
        (expect 'copilot-chat--run-ripgrep :not :to-have-been-called))))

  (describe "copilot-chat--handle-find-text-in-files"
    (it "returns parsed matches as a vector"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value
              '("src/a.el:3:hello" "src/b.el:7:hello world"))
      (let* ((result (copilot-chat--handle-find-text-in-files
                      (list :baseUri "file:///proj" :query "hello")))
             (matches (plist-get result :matches)))
        (expect (length matches) :to-equal 2)
        (expect (plist-get (aref matches 0) :lineNumber) :to-equal 3)
        (expect (plist-get (aref matches 1) :lineText) :to-equal "hello world")))

    (it "treats the query as a regex by default"
      (let (captured)
        (spy-on 'copilot-chat--run-ripgrep :and-call-fake
                (lambda (args _dir) (setq captured args) nil))
        (copilot-chat--handle-find-text-in-files
         (list :baseUri "file:///proj" :query "f.*o" :isRegexp t))
        (expect (member "--fixed-strings" captured) :to-be nil)))

    (it "passes --fixed-strings for a literal query"
      (let (captured)
        (spy-on 'copilot-chat--run-ripgrep :and-call-fake
                (lambda (args _dir) (setq captured args) nil))
        (copilot-chat--handle-find-text-in-files
         (list :baseUri "file:///proj" :query "literal"))
        (expect (member "--fixed-strings" captured) :to-be-truthy)))

    (it "passes the query after -e so a dash query is not a flag"
      (let (captured)
        (spy-on 'copilot-chat--run-ripgrep :and-call-fake
                (lambda (args _dir) (setq captured args) nil))
        (copilot-chat--handle-find-text-in-files
         (list :baseUri "file:///proj" :query "-foo"))
        ;; "-foo" appears immediately after "-e".
        (expect (cadr (member "-e" captured)) :to-equal "-foo")))

    (it "passes an explicit search path so ripgrep never reads stdin"
      ;; Without a path argument, a piped-stdin ripgrep hangs waiting for
      ;; input instead of searching the directory.
      (let (captured)
        (spy-on 'copilot-chat--run-ripgrep :and-call-fake
                (lambda (args _dir) (setq captured args) nil))
        (copilot-chat--handle-find-text-in-files
         (list :baseUri "file:///proj" :query "x"))
        (expect (member "." captured) :to-be-truthy)))

    (it "returns no matches and runs nothing for a missing query"
      (spy-on 'copilot-chat--run-ripgrep)
      (let ((result (copilot-chat--handle-find-text-in-files
                     (list :baseUri "file:///proj"))))
        (expect (plist-get result :matches) :to-equal [])
        (expect 'copilot-chat--run-ripgrep :not :to-have-been-called))))

  (describe "copilot-chat--handle-watched-files"
    (it "returns workspace files as a vector of URIs"
      (spy-on 'copilot-chat--run-ripgrep :and-return-value
              '("a.el" "src/b.el"))
      (let* ((result (copilot-chat--handle-watched-files
                      (list :uri "file:///proj")))
             (files (plist-get result :files)))
        (expect (vectorp files) :to-be-truthy)
        (expect (length files) :to-equal 2)
        (expect (aref files 0) :to-match "/proj/a\\.el")))

    (it "enumerates files with ripgrep --files"
      (let (captured)
        (spy-on 'copilot-chat--run-ripgrep :and-call-fake
                (lambda (args _dir) (setq captured args) nil))
        (copilot-chat--handle-watched-files (list :uri "file:///proj"))
        (expect (member "--files" captured) :to-be-truthy)))

    (it "returns an empty vector when no directory resolves"
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (spy-on 'copilot-chat--run-ripgrep)
      (let ((result (copilot-chat--handle-watched-files nil)))
        (expect (plist-get result :files) :to-equal [])
        (expect 'copilot-chat--run-ripgrep :not :to-have-been-called)))

    (it "warns once when ripgrep is unavailable"
      (let ((copilot-chat--ripgrep-warned nil))
        (spy-on 'copilot-chat--ripgrep :and-return-value nil)
        (spy-on 'copilot-chat--run-ripgrep)
        (spy-on 'display-warning)
        (copilot-chat--handle-watched-files (list :uri "file:///proj"))
        (copilot-chat--handle-watched-files (list :uri "file:///proj"))
        (expect 'display-warning :to-have-been-called-times 1))))

  (describe "copilot-chat--handle-read-file"
    (it "returns the file contents"
      (let ((tmp (make-temp-file "copilot-read")))
        (unwind-protect
            (progn
              (with-temp-file tmp (insert "hello world\n"))
              (let ((result (copilot-chat--handle-read-file
                             (list :uri (copilot--path-to-uri tmp)))))
                (expect (plist-get result :content) :to-equal "hello world\n")))
          (delete-file tmp))))

    (it "caps content at the byte limit without splitting a character"
      (let ((tmp (make-temp-file "copilot-read"))
            (copilot-chat--read-file-max-bytes 5)
            (coding-system-for-write 'utf-8-unix))
        (unwind-protect
            (progn
              ;; "é" is two UTF-8 bytes; the 5-byte cap lands mid-character.
              (with-temp-file tmp (insert "aaaaéb"))
              (let ((content (plist-get (copilot-chat--handle-read-file
                                         (list :uri (copilot--path-to-uri tmp)))
                                        :content)))
                ;; No raw partial byte at the tail.
                (expect content :to-equal "aaaa")))
          (delete-file tmp))))

    (it "signals an error for an unreadable file"
      (expect (copilot-chat--handle-read-file
               (list :uri "file:///no/such/file.xyz"))
              :to-throw))

    (it "signals an error for a non-file URI"
      (expect (copilot-chat--handle-read-file (list :uri "untitled:/x"))
              :to-throw)))

  (describe "copilot-chat--attr-file-type"
    (it "reports 1 for a regular file (nil attr type)"
      (expect (copilot-chat--attr-file-type "f" "/d" nil) :to-equal 1))

    (it "reports 2 for a directory (t attr type)"
      (expect (copilot-chat--attr-file-type "d" "/d" t) :to-equal 2))

    (it "sets the symlink bit over the target type"
      (let ((target (make-temp-file "copilot-ft"))
            (dir (make-temp-file "copilot-ft" t)))
        (unwind-protect
            (progn
              (make-symbolic-link target (expand-file-name "flink" dir))
              ;; attr type for a symlink is the target path string.
              (expect (copilot-chat--attr-file-type "flink" dir target)
                      :to-equal 65))
          (delete-file target)
          (delete-directory dir t)))))

  (describe "copilot-chat--handle-read-directory"
    (it "lists children with their file types"
      (let ((dir (make-temp-file "copilot-rd" t)))
        (unwind-protect
            (progn
              (with-temp-file (expand-file-name "a.txt" dir) (insert "x"))
              (make-directory (expand-file-name "sub" dir))
              (let* ((result (copilot-chat--handle-read-directory
                              (list :uri (copilot--path-to-uri dir))))
                     ;; Render the entries and match structurally, avoiding
                     ;; a byte-compiled `plist-get' quirk on some Emacsen.
                     (s (prin1-to-string (plist-get result :entries))))
                (expect (length (plist-get result :entries)) :to-equal 2)
                (expect s :to-match ":name \"a.txt\" :type 1")
                (expect s :to-match ":name \"sub\" :type 2")))
          (delete-directory dir t))))

    (it "returns an empty vector for a non-directory file URI"
      (let ((result (copilot-chat--handle-read-directory
                     (list :uri "file:///no/such/dir"))))
        (expect (plist-get result :entries) :to-equal [])))

    (it "lists hidden entries too"
      (let ((dir (make-temp-file "copilot-rd" t)))
        (unwind-protect
            (progn
              (with-temp-file (expand-file-name ".hidden" dir) (insert "x"))
              (let ((result (copilot-chat--handle-read-directory
                             (list :uri (copilot--path-to-uri dir)))))
                (expect (prin1-to-string (plist-get result :entries))
                        :to-match ":name \"\\.hidden\"")))
          (delete-directory dir t)))))

  (describe "copilot-chat--truncate-output"
    (it "keeps short output unchanged"
      (expect (copilot-chat--truncate-output "short") :to-equal "short"))

    (it "truncates long output to the tail with a marker"
      (let* ((copilot-chat--terminal-max-output 10)
             (result (copilot-chat--truncate-output "0123456789ABCDEF")))
        (expect result :to-match "\\[output truncated\\]")
        ;; The tail is preserved.
        (expect result :to-match "ABCDEF")
        (expect result :not :to-match "012345"))))

  (describe "copilot-chat--execute-run-in-terminal"
    (before-each (spy-on 'copilot-chat--insert-tool-status))

    (it "runs the command in the chat's workspace"
      ;; The request is handled in a scratch buffer; the cwd must still
      ;; be the conversation's workspace.
      (spy-on 'copilot-chat--workspace-root :and-return-value "/proj/")
      (spy-on 'copilot-chat--run-process :and-call-fake
              (lambda (_command)
                (list :output default-directory :status 'success
                      :exit-code 0)))
      (let ((result (copilot-chat--execute-run-in-terminal
                     (list :command "pwd"))))
        (expect (plist-get (aref (plist-get result :content) 0) :value)
                :to-equal "/proj/")))

    (it "runs shell command and returns output"
      (let ((result (copilot-chat--execute-run-in-terminal
                     (list :command "echo hello"))))
        (expect (plist-get result :status) :to-equal "success")
        (expect (plist-get (aref (plist-get result :content) 0) :value)
                :to-match "hello")))

    (it "passes a non-zero exit to the model as output with the code"
      (spy-on 'copilot-chat--run-process :and-return-value
              '(:output "boom" :status error :exit-code 2))
      (let ((result (copilot-chat--execute-run-in-terminal
                     (list :command "false"))))
        (expect (plist-get result :status) :to-equal "success")
        (expect (plist-get (aref (plist-get result :content) 0) :value)
                :to-match "exited with status 2")))

    (it "reports a timed-out command as an error"
      (spy-on 'copilot-chat--run-process :and-return-value
              '(:output "" :status timeout :exit-code nil))
      (let ((result (copilot-chat--execute-run-in-terminal
                     (list :command "sleep 99"))))
        (expect (plist-get result :status) :to-equal "error")
        (expect (plist-get (aref (plist-get result :content) 0) :value)
                :to-match "timed out")))

    (it "reports a cancelled command as cancelled"
      (spy-on 'copilot-chat--run-process :and-return-value
              '(:output "" :status cancelled :exit-code nil))
      (let ((result (copilot-chat--execute-run-in-terminal
                     (list :command "sleep 99"))))
        (expect (plist-get result :status) :to-equal "cancelled"))))

  (describe "copilot-chat--execute-create-file"
    (it "creates a file with content"
      (spy-on 'copilot-chat--insert-tool-status)
      (let* ((tmp-file (make-temp-name
                        (expand-file-name "copilot-test-" temporary-file-directory)))
             (result (copilot-chat--execute-create-file
                      (list :filePath tmp-file :content "test content"))))
        (unwind-protect
            (progn
              (expect (plist-get result :status) :to-equal "success")
              (expect (file-exists-p tmp-file) :to-be-truthy)
              (expect (with-temp-buffer
                        (insert-file-contents tmp-file)
                        (buffer-string))
                      :to-equal "test content"))
          (when (file-exists-p tmp-file)
            (delete-file tmp-file)))))

    (it "refuses to overwrite an existing file"
      (spy-on 'copilot-chat--insert-tool-status)
      (let ((tmp-file (make-temp-file "copilot-test-" nil nil "original\n")))
        (unwind-protect
            (let ((result (copilot-chat--execute-create-file
                           (list :filePath tmp-file :content "model content"))))
              (expect (plist-get result :status) :to-equal "error")
              (expect (plist-get (aref (plist-get result :content) 0) :value)
                      :to-match "insert_edit_into_file")
              (expect (with-temp-buffer
                        (insert-file-contents tmp-file)
                        (buffer-string))
                      :to-equal "original\n"))
          (delete-file tmp-file))))

    (it "refuses a relative path"
      ;; It would resolve against whatever `default-directory' the
      ;; request happens to be handled in.
      (spy-on 'copilot-chat--insert-tool-status)
      (let* ((dir (make-temp-file "copilot-test-" t))
             (default-directory (file-name-as-directory dir)))
        (unwind-protect
            (let ((result (copilot-chat--execute-create-file
                           (list :filePath "src/new.el" :content "x"))))
              (expect (plist-get result :status) :to-equal "error")
              (expect (plist-get (aref (plist-get result :content) 0) :value)
                      :to-match "absolute")
              (expect (file-exists-p (expand-file-name "src" dir)) :to-be nil))
          (delete-directory dir t)))))

  (describe "copilot-chat--execute-insert-edit"
    (before-each (spy-on 'copilot-chat--insert-tool-status))

    (cl-flet* ((edit (file code)
                 (copilot-chat--execute-insert-edit
                  (list :filePath file :code code)))
               (message-of (result)
                 (plist-get (aref (plist-get result :content) 0) :value))
               (file-bytes (file)
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally file)
                   (buffer-string)))
               (visiting (content fn)
                 ;; Call FN with the file name, in a buffer visiting a
                 ;; new file holding CONTENT.
                 (let* ((file (make-temp-file "copilot-test-" nil nil content))
                        (buf (find-file-noselect file)))
                   (unwind-protect
                       (with-current-buffer buf (funcall fn file))
                     (with-current-buffer buf (set-buffer-modified-p nil))
                     (kill-buffer buf)
                     (when (file-exists-p file) (delete-file file))))))
      (it "writes the new content to a file no buffer visits"
        (let ((file (make-temp-file "copilot-test-" nil nil "old\n")))
          (unwind-protect
              (let ((result (edit file "new\n")))
                (expect (plist-get result :status) :to-equal "success")
                ;; The server gives the model this as the file's content.
                (expect (message-of result) :to-equal "new\n")
                (expect (file-bytes file) :to-equal "new\n"))
            (delete-file file))))

      (it "creates a missing file and its directory"
        (let* ((dir (make-temp-file "copilot-test-" t))
               (file (expand-file-name "src/new.el" dir)))
          (unwind-protect
              (progn
                (expect (plist-get (edit file "x\n") :status)
                        :to-equal "success")
                (expect (file-bytes file) :to-equal "x\n"))
            (delete-directory dir t))))

      (it "keeps the DOS line endings of a file the server read from disk"
        (let ((file (make-temp-file "copilot-test-" nil nil "a\r\nb\r\n")))
          (unwind-protect
              (progn
                (edit file "a\r\nc\r\n")
                (expect (file-bytes file) :to-equal "a\r\nc\r\n"))
            (delete-file file))))

      (it "updates and saves a buffer visiting the file, keeping point"
        (visiting "one\ntwo\n"
                  (lambda (file)
                    (goto-char (point-min))
                    (forward-line 1)
                    (let ((pos (point))
                          (result (edit file "one\ntwo\nthree\n")))
                      (expect (plist-get result :status) :to-equal "success")
                      (expect (message-of result) :to-equal "one\ntwo\nthree\n")
                      (expect (buffer-string) :to-equal "one\ntwo\nthree\n")
                      (expect (point) :to-equal pos)
                      (expect (buffer-modified-p) :to-be nil)
                      (expect (file-bytes file) :to-equal "one\ntwo\nthree\n")))))

      (it "sends the server the buffer's change before it replies"
        (spy-on 'copilot--track-changes-signal)
        (visiting "one\n"
                  (lambda (file)
                    (setq-local copilot--track-changes-id 'tracker)
                    (edit file "two\n")
                    (expect 'copilot--track-changes-signal
                            :to-have-been-called-with 'tracker))))

      (it "catches up a buffer the server hasn't opened with its changed file"
        ;; The server read the file, so the edit already has the change.
        (visiting "one\n"
                  (lambda (file)
                    (with-temp-file file (insert "two\n"))
                    (set-file-times file (time-add nil 10))
                    (expect (plist-get (edit file "two\nthree\n") :status)
                            :to-equal "success")
                    (expect (buffer-string) :to-equal "two\nthree\n")
                    (expect (file-bytes file) :to-equal "two\nthree\n"))))

      (it "reloads a changed file whose stale buffer the server edited"
        (spy-on 'copilot--doc-opened-p :and-return-value t)
        (visiting "one\n"
                  (lambda (file)
                    (with-temp-file file (insert "two\n"))
                    (set-file-times file (time-add nil 10))
                    (let ((result (edit file "one\nthree\n")))
                      (expect (plist-get result :status) :to-equal "error")
                      (expect (message-of result) :to-match "changed on disk")
                      (expect (buffer-string) :to-equal "two\n")
                      (expect (file-bytes file) :to-equal "two\n")))))

      (it "writes back a file deleted behind its buffer"
        (visiting "one\n"
                  (lambda (file)
                    (delete-file file)
                    (expect (plist-get (edit file "two\n") :status)
                            :to-equal "success")
                    (expect (file-bytes file) :to-equal "two\n"))))

      (it "says the edit is in the buffer when saving it fails"
        (visiting "one\n"
                  (lambda (file)
                    (spy-on 'save-buffer
                            :and-call-fake (lambda (&rest _) (error "Disk full")))
                    (let ((result (edit file "two\n")))
                      (expect (plist-get result :status) :to-equal "error")
                      (expect (message-of result)
                              :to-match "edit is in the buffer.*Disk full")
                      (expect (buffer-string) :to-equal "two\n")
                      (expect (file-bytes file) :to-equal "one\n")))))

      (it "leaves a buffer with unsaved changes alone"
        (visiting "saved\n"
                  (lambda (file)
                    (goto-char (point-max))
                    (insert "unsaved\n")
                    (let ((result (edit file "model\n")))
                      (expect (plist-get result :status) :to-equal "error")
                      (expect (message-of result) :to-match "unsaved changes")
                      (expect (buffer-string) :to-equal "saved\nunsaved\n")
                      (expect (file-bytes file) :to-equal "saved\n")))))

      (it "refuses a relative path"
        (let* ((dir (make-temp-file "copilot-test-" t))
               (default-directory (file-name-as-directory dir)))
          (unwind-protect
              (let ((result (edit "src/new.el" "x")))
                (expect (plist-get result :status) :to-equal "error")
                (expect (message-of result) :to-match "absolute")
                (expect (file-exists-p (expand-file-name "src" dir)) :to-be nil))
            (delete-directory dir t))))))

  (describe "copilot-chat--execute-get-errors"
    (it "reports files not open in editor"
      (spy-on 'copilot-chat--insert-tool-status)
      (let ((result (copilot-chat--execute-get-errors
                     (list :filePaths ["/nonexistent/file.el"]))))
        (expect (plist-get result :status) :to-equal "success")
        (expect (plist-get (aref (plist-get result :content) 0) :value)
                :to-match "not open in editor"))))

  (describe "copilot-chat--execute-fetch-web-page"
    (before-each (spy-on 'copilot-chat--insert-tool-status))

    (cl-flet ((fetch (headers body)
                ;; `url-retrieve-synchronously' hands back the raw,
                ;; undecoded response in a unibyte buffer.
                (let ((buf (generate-new-buffer " *http*")))
                  (with-current-buffer buf
                    (set-buffer-multibyte nil)
                    (insert headers "\n\n" body))
                  (spy-on 'url-retrieve-synchronously :and-return-value buf)
                  (plist-get (aref (plist-get
                                    (copilot-chat--execute-fetch-web-page
                                     (list :urls ["http://example.test/"]))
                                    :content)
                                   0)
                             :value))))
      (it "decodes the body with the charset of the response"
        (expect (fetch "HTTP/1.1 200 OK\nContent-Type: text/html; charset=ISO-8859-1"
                       "caf\351")
                :to-equal "=== http://example.test/ ===\ncafé"))

      (it "decodes the body as UTF-8 when no charset is given"
        (expect (fetch "HTTP/1.1 200 OK\nContent-Type: text/html"
                       (encode-coding-string "café ✓" 'utf-8))
                :to-equal "=== http://example.test/ ===\ncafé ✓"))

      (it "falls back to UTF-8 for a charset Emacs does not know"
        (expect (fetch "HTTP/1.1 200 OK\ncontent-type: text/plain; charset=\"x-bogus\""
                       (encode-coding-string "café" 'utf-8))
                :to-equal "=== http://example.test/ ===\ncafé"))))

  (describe "copilot-chat--buffer-diagnostics"
    (it "uses flymake diagnostics when flymake-mode is on"
      (with-temp-buffer
        (setq-local flymake-mode t)
        (cl-letf (((symbol-function 'flymake-diagnostics) (lambda () (list 'd)))
                  ((symbol-function 'flymake-diagnostic-beg) (lambda (_) (point-min)))
                  ((symbol-function 'flymake-diagnostic-text) (lambda (_) "flym err")))
          (expect (copilot-chat--buffer-diagnostics "/x.el")
                  :to-equal '("/x.el:1: flym err")))))

    (it "falls back to flycheck diagnostics when only flycheck-mode is on"
      (with-temp-buffer
        (setq-local flycheck-mode t)
        (cl-letf (((symbol-function 'flycheck-current-errors) (lambda () (list 'e)))
                  ((symbol-function 'flycheck-error-line) (lambda (_) 7))
                  ((symbol-function 'flycheck-error-message) (lambda (_) "flyc err")))
          (expect (copilot-chat--buffer-diagnostics "/x.el")
                  :to-equal '("/x.el:7: flyc err")))))

    (it "reports no errors when a backend is on but clean"
      (with-temp-buffer
        (setq-local flycheck-mode t)
        (cl-letf (((symbol-function 'flycheck-current-errors) (lambda () nil)))
          (expect (copilot-chat--buffer-diagnostics "/x.el")
                  :to-equal '("/x.el: no errors")))))

    (it "reports when no diagnostics backend is available"
      (with-temp-buffer
        (expect (copilot-chat--buffer-diagnostics "/x.el")
                :to-equal '("/x.el: no diagnostics available"))))

    (it "merges both backends when flymake and flycheck are both on"
      (with-temp-buffer
        (setq-local flymake-mode t flycheck-mode t)
        (cl-letf (((symbol-function 'flymake-diagnostics) (lambda () (list 'd)))
                  ((symbol-function 'flymake-diagnostic-beg) (lambda (_) (point-min)))
                  ((symbol-function 'flymake-diagnostic-text) (lambda (_) "flym err"))
                  ((symbol-function 'flycheck-current-errors) (lambda () (list 'e)))
                  ((symbol-function 'flycheck-error-line) (lambda (_) 7))
                  ((symbol-function 'flycheck-error-message) (lambda (_) "flyc err")))
          (expect (copilot-chat--buffer-diagnostics "/x.el")
                  :to-equal '("/x.el:1: flym err" "/x.el:7: flyc err"))))))

  ;;
  ;; Tool status display
  ;;

  (describe "copilot-chat--insert-tool-status"
    (it "inserts tool status in chat buffer"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (copilot-chat--insert-tool-status "run_in_terminal" "Running: ls")
              (with-current-buffer buf
                (expect (buffer-string) :to-match "\\[Tool: run_in_terminal\\]")
                (expect (buffer-string) :to-match "Running: ls")))
          (kill-buffer buf))))

    (it "does nothing when no chat buffer exists"
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name))
      ;; Should not error
      (copilot-chat--insert-tool-status "test" "noop")))

  ;;
  ;; Agent mode in copilot-chat--create
  ;;

  (describe "copilot-chat--create (agent mode)"
    (it "includes agent mode params when enabled"
      (let ((captured-params nil)
            (copilot-chat-use-agent-mode t)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :chatMode) :to-equal "Agent")
              (expect (plist-get captured-params :needToolCallConfirmation)
                      :to-equal t))
          (kill-buffer buf))))

    (it "omits agent mode params when disabled"
      (let ((captured-params nil)
            (copilot-chat-use-agent-mode nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-member captured-params :chatMode)
                      :not :to-be-truthy))
          (kill-buffer buf))))

    (it "registers tools before the turn they're for starts"
      ;; The server reads them as the turn starts, but answers create only
      ;; once the turn is over.
      (let ((copilot-chat-use-agent-mode t)
            (copilot-chat--tools-registered nil)
            (copilot-chat--server nil)
            (sent nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method &rest _)
                        (push method sent)
                        (cons nil nil)))
              (with-current-buffer buf (copilot-chat--send-message "hello"))
              (expect (reverse sent)
                      :to-equal '(conversation/registerTools
                                  conversation/create)))
          (kill-buffer buf))))

    (it "registers tools once per server"
      (let ((copilot-chat-use-agent-mode t)
            (copilot-chat--tools-registered nil)
            (copilot-chat--server nil)
            (copilot--connection 'server-1)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method _params &rest args)
                        (when (eq method 'conversation/registerTools)
                          (funcall (plist-get args :success-fn) []))
                        (cons nil nil)))
              (with-current-buffer buf
                (copilot-chat--send-message "hello")
                (copilot-chat--send-message "again")
                (setq copilot--connection 'server-2)
                (copilot-chat--send-message "restarted"))
              (expect (seq-count
                       (lambda (args) (eq (nth 1 args) 'conversation/registerTools))
                       (spy-calls-all-args 'jsonrpc--async-request-1))
                      :to-equal 2))
          (kill-buffer buf)))))

  ;;
  ;; Chat mode selection
  ;;

  (describe "copilot-chat--effective-mode"
    (it "falls back to Ask when no mode is selected and agent mode is off"
      (let ((copilot-chat--mode nil)
            (copilot-chat-use-agent-mode nil))
        (expect (plist-get (copilot-chat--effective-mode) :kind)
                :to-equal "Ask")))

    (it "falls back to Agent when no mode is selected and agent mode is on"
      (let ((copilot-chat--mode nil)
            (copilot-chat-use-agent-mode t))
        (expect (plist-get (copilot-chat--effective-mode) :kind)
                :to-equal "Agent")))

    (it "uses the selected mode's kind over the boolean"
      (let ((copilot-chat--mode
             (list :id "inline-agent" :name "InlineAgent"
                   :kind "InlineAgent" :isBuiltIn t))
            (copilot-chat-use-agent-mode nil))
        (expect (plist-get (copilot-chat--effective-mode) :kind)
                :to-equal "InlineAgent")))

    (it "reports no custom id for a built-in mode"
      (let ((copilot-chat--mode
             (list :id "agent" :name "Agent" :kind "Agent" :isBuiltIn t)))
        (expect (plist-get (copilot-chat--effective-mode) :custom-id)
                :to-be nil)))

    (it "reports the id as custom id for a non-built-in mode"
      (let ((copilot-chat--mode
             (list :id "custom-xyz" :name "Reviewer" :kind "Agent"
                   :isBuiltIn :json-false)))
        (expect (plist-get (copilot-chat--effective-mode) :custom-id)
                :to-equal "custom-xyz"))))

  (describe "copilot-chat--agent-mode-p"
    (it "is true for Agent"
      (let ((copilot-chat--mode
             (list :name "Agent" :kind "Agent" :isBuiltIn t)))
        (expect (copilot-chat--agent-mode-p) :to-be-truthy)))

    (it "is true for InlineAgent"
      (let ((copilot-chat--mode
             (list :name "InlineAgent" :kind "InlineAgent" :isBuiltIn t)))
        (expect (copilot-chat--agent-mode-p) :to-be-truthy)))

    (it "is false for Ask"
      (let ((copilot-chat--mode
             (list :name "Ask" :kind "Ask" :isBuiltIn t)))
        (expect (copilot-chat--agent-mode-p) :to-be nil)))

    (it "follows the boolean fallback when no mode is selected"
      (let ((copilot-chat--mode nil))
        (let ((copilot-chat-use-agent-mode t))
          (expect (copilot-chat--agent-mode-p) :to-be-truthy))
        (let ((copilot-chat-use-agent-mode nil))
          (expect (copilot-chat--agent-mode-p) :to-be nil)))))

  (describe "copilot-chat--available-modes"
    (before-each
      (setq copilot-chat--modes nil)
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (spy-on 'copilot--connection-alivep :and-return-value t))
    (after-each (setq copilot-chat--modes nil))

    (it "fetches and caches the modes, querying the server once"
      (spy-on 'jsonrpc-request :and-return-value
              (vector (list :id "ask" :name "Ask" :kind "Ask" :isBuiltIn t)
                      (list :id "agent" :name "Agent" :kind "Agent"
                            :isBuiltIn t)))
      (let ((modes (copilot-chat--available-modes)))
        (expect (length modes) :to-equal 2)
        (expect (plist-get (car modes) :kind) :to-equal "Ask"))
      (copilot-chat--available-modes)
      (expect 'jsonrpc-request :to-have-been-called-times 1))

    (it "falls back to the built-ins when the server returns none"
      ;; Only kinds the server's `chatMode' accepts.
      (spy-on 'jsonrpc-request :and-return-value [])
      (let ((kinds (mapcar (lambda (m) (plist-get m :kind))
                           (copilot-chat--available-modes))))
        (expect kinds :to-equal '("Ask" "Agent"))))

    (it "returns nil when the query fails"
      (spy-on 'copilot--log)
      (spy-on 'jsonrpc-request :and-throw-error 'error)
      (expect (copilot-chat--available-modes) :to-be nil)))

  (describe "copilot-chat-select-mode"
    (before-each (setq copilot-chat--mode nil))
    (after-each (setq copilot-chat--mode nil))

    (it "stores the chosen mode"
      (spy-on 'copilot-chat--available-modes :and-return-value
              (list (list :id "ask" :name "Ask" :kind "Ask" :isBuiltIn t)
                    (list :id "inline-agent" :name "InlineAgent"
                          :kind "InlineAgent" :isBuiltIn t
                          :description "Inline editing")))
      (spy-on 'completing-read
              :and-return-value "InlineAgent  Inline editing")
      (copilot-chat-select-mode)
      (expect (plist-get copilot-chat--mode :kind) :to-equal "InlineAgent"))

    (it "errors when modes cannot be fetched"
      (spy-on 'copilot-chat--available-modes :and-return-value nil)
      (expect (copilot-chat-select-mode) :to-throw 'user-error)))

  (describe "copilot-chat--create (selected mode)"
    (it "sends the selected mode's kind without a custom id for a built-in"
      (let ((captured-params nil)
            (copilot-chat--mode
             (list :id "inline-agent" :name "InlineAgent"
                   :kind "InlineAgent" :isBuiltIn t))
            (copilot-chat-use-agent-mode nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--register-tools)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :chatMode)
                      :to-equal "InlineAgent")
              (expect (plist-get captured-params :needToolCallConfirmation)
                      :to-equal t)
              (expect (plist-member captured-params :customChatModeId)
                      :not :to-be-truthy))
          (kill-buffer buf))))

    (it "sends a custom id for a non-built-in mode"
      (let ((captured-params nil)
            (copilot-chat--mode
             (list :id "custom-xyz" :name "Reviewer" :kind "Agent"
                   :isBuiltIn :json-false))
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--register-tools)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              (expect (plist-get captured-params :chatMode) :to-equal "Agent")
              (expect (plist-get captured-params :customChatModeId)
                      :to-equal "custom-xyz"))
          (kill-buffer buf))))

    (it "sends a custom Ask-kind mode without tool confirmation"
      (let ((captured-params nil)
            (copilot-chat--mode
             (list :id "custom-ask" :name "Docs" :kind "Ask"
                   :isBuiltIn :json-false))
            (copilot-chat-use-agent-mode nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method params &rest _args)
                        (setq captured-params params)
                        (cons nil nil)))
              (copilot-chat--create "hello" #'ignore)
              ;; A custom Ask-kind mode ships its id but is not agent-kind,
              ;; so no tool confirmation is requested.
              (expect (plist-get captured-params :chatMode) :to-equal "Ask")
              (expect (plist-get captured-params :customChatModeId)
                      :to-equal "custom-ask")
              (expect (plist-member captured-params :needToolCallConfirmation)
                      :not :to-be-truthy))
          (kill-buffer buf))))

    (it "registers tools for InlineAgent"
      (let ((copilot-chat--mode
             (list :id "inline-agent" :name "InlineAgent"
                   :kind "InlineAgent" :isBuiltIn t))
            (copilot-chat-use-agent-mode nil)
            (copilot-chat--tools-registered nil)
            (copilot-chat--server nil)
            (buf (get-buffer-create copilot-chat--buffer-name)))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--register-tools)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn _method _params &rest args)
                        (let ((success-fn (plist-get args :success-fn)))
                          (when success-fn
                            (funcall success-fn
                                     (list :conversationId "test"
                                           :turnId "turn-1"))))
                        (cons nil nil)))
              (with-current-buffer buf (copilot-chat--send-message "hello"))
              (expect 'copilot-chat--register-tools :to-have-been-called))
          (kill-buffer buf)))))

  (describe "copilot-chat-send-region"
    (it "formats code with language id"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun bar () t)")
        ;; Spy on copilot-chat to capture the message
        (spy-on 'copilot-chat :and-return-value nil)
        (copilot-chat-send-region (point-min) (point-max) "Explain this")
        (let ((msg (car (spy-calls-args-for 'copilot-chat 0))))
          (expect msg :to-match "Explain this")
          (expect msg :to-match "```emacs-lisp")
          (expect msg :to-match "defun bar"))))

    (it "sends code without prompt when prompt is empty"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(+ 1 2)")
        (spy-on 'copilot-chat :and-return-value nil)
        (copilot-chat-send-region (point-min) (point-max) "")
        (let ((msg (car (spy-calls-args-for 'copilot-chat 0))))
          (expect msg :to-match "```emacs-lisp")
          (expect msg :to-match "(\\+ 1 2)")))))

  ;;
  ;; One-shot task commands
  ;;

  (describe "copilot-chat--task-bounds"
    (it "uses the active region when there is one"
      (with-temp-buffer
        (insert "(defun foo () 1)\n(defun bar () 2)\n")
        (let ((transient-mark-mode t))
          (goto-char (point-min))
          (set-mark (point))
          (goto-char (line-end-position))
          (expect (copilot-chat--task-bounds)
                  :to-equal (cons (point-min) (line-end-position))))))

    (it "falls back to the defun at point when no region is active"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  42)\n")
        (goto-char (+ (point-min) 3))
        (let ((bounds (copilot-chat--task-bounds)))
          (expect (buffer-substring (car bounds) (cdr bounds))
                  :to-match "defun foo"))))

    (it "errors with neither a region nor a defun at point"
      (with-temp-buffer
        (expect (copilot-chat--task-bounds) :to-throw 'user-error)))

    (it "does not treat prose as a defun outside prog-mode"
      ;; In text-ish modes `bounds-of-thing-at-point' returns sections or
      ;; parenthesized fragments; the fallback must not fire there.
      (with-temp-buffer
        (text-mode)
        (insert "Steps:\n(1) do this\n(2) do that\n")
        (goto-char (+ (point-min) 8))
        (expect (copilot-chat--task-bounds) :to-throw 'user-error)))

    (it "still finds the defun in prog-mode buffers"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  42)\n")
        (goto-char (+ (point-min) 3))
        (expect (copilot-chat--task-bounds) :not :to-be nil))))

  (describe "copilot-chat--task-prompt"
    (it "looks up the task's prompt in copilot-chat-task-prompts"
      (let ((copilot-chat-task-prompts '((review . "Do review:"))))
        (expect (copilot-chat--task-prompt 'review) :to-equal "Do review:")))

    (it "errors for a task without a configured prompt"
      (let ((copilot-chat-task-prompts nil))
        (expect (copilot-chat--task-prompt 'review) :to-throw 'user-error))))

  (describe "copilot-chat-task"
    (it "sends the defun at point with the task prompt through the chat"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  42)\n")
        (goto-char (+ (point-min) 3))
        (spy-on 'copilot-chat)
        (copilot-chat-task 'review)
        (let ((msg (car (spy-calls-args-for 'copilot-chat 0))))
          (expect msg :to-match "Review the following code")
          (expect msg :to-match "```emacs-lisp")
          (expect msg :to-match "defun foo"))))

    (it "sends only the active region, not the surrounding code"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo () 1)\n(defun bar () 2)\n")
        (spy-on 'copilot-chat)
        (let ((transient-mark-mode t))
          (goto-char (point-min))
          (set-mark (point))
          (goto-char (line-end-position))
          (copilot-chat-task 'fix))
        (let ((msg (car (spy-calls-args-for 'copilot-chat 0))))
          (expect msg :to-match "defun foo")
          (expect msg :not :to-match "defun bar"))))

    (it "reads the task with completion when called interactively"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo () 1)")
        (goto-char (+ (point-min) 3))
        (spy-on 'completing-read :and-return-value "tests")
        (spy-on 'copilot-chat-send-region)
        (call-interactively #'copilot-chat-task)
        (expect (nth 2 (spy-calls-args-for 'copilot-chat-send-region 0))
                :to-equal (alist-get 'tests copilot-chat-task-prompts))))

    (it "rejects empty interactive input instead of interning it"
      (spy-on 'completing-read :and-return-value "")
      (expect (call-interactively #'copilot-chat-task) :to-throw 'user-error))

    (it "offers only symbol keys for completion"
      (let ((copilot-chat-task-prompts '((review . "Do review:")
                                         ("rogue" . "String key:"))))
        (spy-on 'completing-read :and-return-value "review")
        (spy-on 'copilot-chat-send-region)
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert "(defun foo () 1)")
          (goto-char (+ (point-min) 3))
          (call-interactively #'copilot-chat-task))
        (expect (cadr (spy-calls-args-for 'completing-read 0))
                :to-equal '(review)))))

  (describe "named task commands"
    (it "dispatches each command to its task"
      (spy-on 'copilot-chat-task)
      (copilot-chat-review)
      (copilot-chat-fix)
      (copilot-chat-doc)
      (copilot-chat-optimize)
      (copilot-chat-write-tests)
      (expect 'copilot-chat-task :to-have-been-called-with 'review)
      (expect 'copilot-chat-task :to-have-been-called-with 'fix)
      (expect 'copilot-chat-task :to-have-been-called-with 'doc)
      (expect 'copilot-chat-task :to-have-been-called-with 'optimize)
      (expect 'copilot-chat-task :to-have-been-called-with 'tests)))

  (describe "context references"
    ;; Start from a clean slate: no stale chat buffer leaked from an
    ;; earlier spec, so the "create if needed" path is exercised honestly.
    (before-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))
    (after-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (it "builds a file reference with a file URI"
      (let ((ref (copilot-chat--file-reference "/tmp/foo.el")))
        ;; Compare the whole plist so any divergence prints both values.
        (expect (prin1-to-string ref) :to-match
                "\\`(:type \"file\" :uri \"file://")))

    (it "creates the chat buffer when none exists"
      (spy-on 'message)
      (with-temp-buffer
        (expect (get-buffer copilot-chat--buffer-name) :to-be nil)
        (copilot-chat-add-file-reference "/tmp/foo.el")
        (expect (get-buffer copilot-chat--buffer-name) :to-be-truthy)))

    (it "attaches a region reference with the selection range"
      (spy-on 'message)
      (let ((src (get-buffer-create "*copilot-ref-src*")))
        (unwind-protect
            (with-current-buffer src
              (setq buffer-file-name "/tmp/ref-src.el")
              (insert "line1\nline2\nline3\n")
              (copilot-chat-add-region-reference (point-min) (point-max))
              (with-current-buffer copilot-chat--buffer-name
                (let ((ref (car copilot-chat--references)))
                  (expect (plist-get ref :uri) :to-match "ref-src.el")
                  (expect (plist-get (plist-get ref :selection) :start)
                          :to-be-truthy)
                  (expect (plist-get (plist-get ref :selection) :end)
                          :to-be-truthy))))
          (with-current-buffer src (set-buffer-modified-p nil))
          (kill-buffer src))))

    (it "counts region reference lines from the start of the file"
      ;; The narrowing doesn't apply to a range into the file.
      (spy-on 'message)
      (let ((src (get-buffer-create "*copilot-ref-src*")))
        (unwind-protect
            (with-current-buffer src
              (setq buffer-file-name "/tmp/ref-src.el")
              (dotimes (i 20) (insert (format "line %d\n" (1+ i))))
              (goto-char (point-min))
              (forward-line 10)
              ;; Narrow to file lines 11-20, starting mid-line.
              (narrow-to-region (+ (point) 2) (point-max))
              (goto-char (point-min))
              (forward-line 2)
              ;; Select from the narrowing's start to file line 13.
              (copilot-chat-add-region-reference (point-min) (point))
              (with-current-buffer copilot-chat--buffer-name
                (expect (plist-get (car copilot-chat--references) :selection)
                        :to-equal '(:start (:line 10 :character 2)
                                    :end (:line 12 :character 0)))))
          (with-current-buffer src (set-buffer-modified-p nil))
          (kill-buffer src))))

    (it "errors on a region reference outside a file"
      (with-temp-buffer
        (insert "x")
        (expect (copilot-chat-add-region-reference (point-min) (point-max))
                :to-throw 'user-error)))

    (it "builds a (:references VECTOR) param without consuming it"
      (with-current-buffer (get-buffer-create copilot-chat--buffer-name)
        (copilot-chat-mode)
        (setq copilot-chat--references
              (list (list :type "file" :uri "file:///a")
                    (list :type "file" :uri "file:///b")))
        (let ((param (copilot-chat--references-param)))
          (expect (vectorp (plist-get param :references)) :to-be-truthy)
          (expect (length (plist-get param :references)) :to-equal 2)
          ;; Reverses to insertion order: /b was pushed last, /a first.
          (expect (plist-get (aref (plist-get param :references) 0) :uri)
                  :to-equal "file:///b"))
        ;; Building the param leaves the pending list intact so a failed
        ;; request does not lose the attachment.
        (expect (length copilot-chat--references) :to-equal 2)
        (copilot-chat--consume-references)
        (expect copilot-chat--references :to-be nil)))

    (it "clears pending references on request"
      (with-current-buffer (get-buffer-create copilot-chat--buffer-name)
        (copilot-chat-mode)
        (setq copilot-chat--references (list (list :type "file" :uri "x"))))
      (spy-on 'message)
      (copilot-chat-clear-references)
      (with-current-buffer copilot-chat--buffer-name
        (expect copilot-chat--references :to-be nil))))

  (describe "copilot-chat--chat-templates"
    ;; copilot--request is a macro over jsonrpc-request, so stub the
    ;; transport rather than the macro.
    (before-each
      (setq copilot-chat--templates nil)
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (spy-on 'copilot--connection-alivep :and-return-value t))
    (after-each (setq copilot-chat--templates nil))

    (it "filters templates to the chat-panel scope"
      (let ((copilot-chat-use-agent-mode nil))
        (spy-on 'jsonrpc-request :and-return-value
                (vector (list :id "explain" :scopes ["chat-panel"])
                        (list :id "agentonly" :scopes ["agent-panel"])))
        (let ((tpls (copilot-chat--chat-templates)))
          (expect (length tpls) :to-equal 1)
          (expect (plist-get (car tpls) :id) :to-equal "explain"))))

    (it "filters to the agent-panel scope in agent mode"
      (let ((copilot-chat-use-agent-mode t))
        (spy-on 'jsonrpc-request :and-return-value
                (vector (list :id "explain" :scopes ["chat-panel"])
                        (list :id "agentcmd" :scopes ["agent-panel"])))
        (expect (plist-get (car (copilot-chat--chat-templates)) :id)
                :to-equal "agentcmd")))

    (it "sends a percent-encoded workspace-folder URI"
      (let ((copilot-chat-use-agent-mode nil)
            (captured nil))
        (spy-on 'copilot--workspace-root :and-return-value "/tmp/My Project")
        (spy-on 'jsonrpc-request :and-call-fake
                (lambda (_conn _method params &rest _)
                  (setq captured params)
                  []))
        (copilot-chat--chat-templates)
        (let ((uri (plist-get (aref (plist-get captured :workspaceFolders) 0)
                              :uri)))
          (expect uri :to-match "My%20Project"))))

    (it "caches the result and queries the server once"
      (let ((copilot-chat-use-agent-mode nil))
        (spy-on 'jsonrpc-request :and-return-value
                (vector (list :id "explain" :scopes ["chat-panel"])))
        (copilot-chat--chat-templates)
        (copilot-chat--chat-templates)
        (expect 'jsonrpc-request :to-have-been-called-times 1)))

    (it "returns no templates when the query fails"
      (let ((copilot-chat-use-agent-mode nil))
        (spy-on 'copilot--log)
        (spy-on 'jsonrpc-request :and-throw-error 'error)
        (expect (copilot-chat--chat-templates) :to-be nil))))

  (describe "copilot-chat-slash-command"
    (it "sends the chosen command with arguments as a message"
      (spy-on 'copilot-chat--chat-templates :and-return-value
              (list (list :id "explain" :description "Explain code"
                          :scopes ["chat-panel"])))
      (spy-on 'completing-read :and-return-value "/explain  Explain code")
      (spy-on 'read-string :and-return-value "this function")
      (spy-on 'copilot-chat)
      (copilot-chat-slash-command)
      (expect 'copilot-chat :to-have-been-called-with "/explain this function"))

    (it "sends a bare command when no arguments are given"
      (spy-on 'copilot-chat--chat-templates :and-return-value
              (list (list :id "tests" :description "Generate tests"
                          :scopes ["chat-panel"])))
      (spy-on 'completing-read :and-return-value "/tests  Generate tests")
      (spy-on 'read-string :and-return-value "  ")
      (spy-on 'copilot-chat)
      (copilot-chat-slash-command)
      (expect 'copilot-chat :to-have-been-called-with "/tests"))

    (it "errors when no slash commands are available"
      (spy-on 'copilot-chat--chat-templates :and-return-value nil)
      (expect (copilot-chat-slash-command) :to-throw 'user-error)))

  (describe "copilot-chat-select-model"
    (it "sets copilot-chat-model from user selection"
      (let ((copilot-chat-model nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "GPT-4o" :id "gpt-4o"
                            :scopes (list "chat-panel" "edit-panel"))
                      (list :modelName "Claude 3.5 Sonnet" :id "claude-3.5-sonnet"
                            :scopes (list "chat-panel"))
                      (list :modelName "GPT-4.1 Copilot" :id "gpt-41-copilot"
                            :scopes (list "completion"))))
        (spy-on 'completing-read :and-return-value "Claude 3.5 Sonnet (claude-3.5-sonnet)")
        (copilot-chat-select-model)
        (expect copilot-chat-model :to-equal "claude-3.5-sonnet")))

    (it "selects a BYOK model and records its provider"
      (let ((copilot-chat-model nil)
            (copilot-chat--model-provider nil))
        (spy-on 'copilot-chat--chat-models :and-return-value
                (list (list :modelName "GPT-4o" :id "gpt-4o"
                            :scopes (list "chat-panel"))))
        (spy-on 'copilot-chat--byok-models :and-return-value
                (list (list :modelId "claude-opus-4-8" :providerName "Anthropic"
                            :isRegistered t)))
        (spy-on 'completing-read
                :and-return-value "claude-opus-4-8 (claude-opus-4-8) [BYOK: Anthropic]")
        (copilot-chat-select-model)
        (expect copilot-chat-model :to-equal "claude-opus-4-8")
        (expect copilot-chat--model-provider :to-equal "Anthropic")))

    (it "clears the provider when switching back to a Copilot model"
      (let ((copilot-chat-model "claude-opus-4-8")
            (copilot-chat--model-provider "Anthropic"))
        (spy-on 'copilot-chat--chat-models :and-return-value
                (list (list :modelName "GPT-4o" :id "gpt-4o"
                            :scopes (list "chat-panel"))))
        (spy-on 'copilot-chat--byok-models :and-return-value nil)
        (spy-on 'completing-read :and-return-value "GPT-4o (gpt-4o)")
        (copilot-chat-select-model)
        (expect copilot-chat-model :to-equal "gpt-4o")
        (expect copilot-chat--model-provider :to-be nil)))

    (it "excludes completion-only models"
      (let ((copilot-chat-model nil)
            (captured-choices nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "GPT-4o" :id "gpt-4o"
                            :scopes (list "chat-panel" "edit-panel"))
                      (list :modelName "GPT-4.1 Copilot" :id "gpt-41-copilot"
                            :scopes (list "completion"))))
        (spy-on 'completing-read
                :and-call-fake
                (lambda (_prompt choices &rest _args)
                  (setq captured-choices choices)
                  "GPT-4o (gpt-4o)"))
        (copilot-chat-select-model)
        (expect (length captured-choices) :to-equal 1)
        ;; Each choice maps its display string to the model plist now.
        (expect (plist-get (cdar captured-choices) :id) :to-equal "gpt-4o")))

    (it "flags premium and policy-locked models in the completion list"
      (let ((copilot-chat-model nil)
            (captured-choices nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "Plain" :id "plain"
                            :scopes (list "chat-panel"))
                      (list :modelName "Premium" :id "premium"
                            :scopes (list "chat-panel")
                            :billing (list :is_premium t :multiplier 1))
                      (list :modelName "Locked" :id "locked"
                            :scopes (list "chat-panel")
                            :policy (list :state "unconfigured" :terms "T&C"))
                      (list :modelName "Both" :id "both"
                            :scopes (list "chat-panel")
                            :billing (list :is_premium t)
                            :policy (list :state "unconfigured" :terms "T&C"))))
        (spy-on 'completing-read
                :and-call-fake
                (lambda (_prompt choices &rest _args)
                  (setq captured-choices choices)
                  "Plain (plain)"))
        (copilot-chat-select-model)
        (expect (mapcar #'car captured-choices)
                :to-equal '("Plain (plain)"
                            "Premium (premium) [premium]"
                            "Locked (locked) [locked]"
                            "Both (both) [premium, locked]"))))

    (it "enables a policy-locked model via setModelPolicy on consent"
      (let ((copilot-chat-model nil)
            (captured nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "Locked" :id "locked"
                            :scopes (list "chat-panel")
                            :policy (list :state "unconfigured" :terms "T&C"))))
        (spy-on 'completing-read :and-return-value "Locked (locked) [locked]")
        (spy-on 'yes-or-no-p :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest args)
                  (setq captured (list method params args))
                  (list 1)))
        (spy-on 'message)
        (copilot-chat-select-model)
        ;; The model is not set until the server confirms.
        (expect copilot-chat-model :to-be nil)
        (expect (nth 0 captured) :to-equal 'copilot/setModelPolicy)
        (expect (plist-get (nth 1 captured) :model) :to-equal "locked")
        (expect (plist-get (nth 1 captured) :status) :to-equal "enabled")
        ;; Firing the success callback selects the model.
        (funcall (plist-get (nth 2 captured) :success-fn) "OK")
        (expect copilot-chat-model :to-equal "locked")))

    (it "records the unlock even if the origin buffer is killed"
      ;; The request is issued from a persistent buffer, so killing the
      ;; buffer M-x ran from before the reply arrives must not drop the
      ;; server-accepted unlock.
      (let ((copilot-chat-model nil)
            (captured nil)
            (origin (generate-new-buffer "copilot-select-origin")))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "Locked" :id "locked"
                            :scopes (list "chat-panel")
                            :policy (list :state "unconfigured" :terms "T&C"))))
        (spy-on 'completing-read :and-return-value "Locked (locked) [locked]")
        (spy-on 'yes-or-no-p :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured args)
                  (list 1)))
        (spy-on 'message)
        (with-current-buffer origin
          (copilot-chat-select-model))
        (kill-buffer origin)
        ;; The wrapped success-fn is bound to a live buffer, so it runs.
        (funcall (plist-get captured :success-fn) "OK")
        (expect copilot-chat-model :to-equal "locked")))

    (it "leaves the model untouched when the terms prompt is declined"
      (let ((copilot-chat-model "previous"))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request
                :and-return-value
                (list (list :modelName "Locked" :id "locked"
                            :scopes (list "chat-panel")
                            :policy (list :state "unconfigured" :terms "T&C"))))
        (spy-on 'completing-read :and-return-value "Locked (locked) [locked]")
        (spy-on 'yes-or-no-p :and-return-value nil)
        (spy-on 'jsonrpc--async-request-1)
        (spy-on 'message)
        (copilot-chat-select-model)
        (expect copilot-chat-model :to-equal "previous")
        (expect 'jsonrpc--async-request-1 :not :to-have-been-called))))

  (describe "copilot-chat--byok-models"
    (it "returns only registered models from copilot/byok/listModels"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request
              :and-return-value
              (list :models
                    (list (list :modelId "m1" :providerName "Anthropic"
                                :isRegistered t)
                          (list :modelId "m2" :providerName "OpenAI"
                                :isRegistered :json-false))))
      (let ((models (copilot-chat--byok-models)))
        (expect (length models) :to-equal 1)
        (expect (plist-get (car models) :modelId) :to-equal "m1")))

    (it "returns nil when the request errors (e.g. old server)"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request :and-throw-error 'error)
      (expect (copilot-chat--byok-models) :to-be nil)))

  (describe "copilot-chat--byok-choice"
    (it "formats the display and carries id and provider"
      (let ((choice (copilot-chat--byok-choice
                     '(:modelId "claude-opus-4-8" :providerName "Anthropic"))))
        (expect (car choice)
                :to-equal "claude-opus-4-8 (claude-opus-4-8) [BYOK: Anthropic]")
        (expect (plist-get (cdr choice) :id) :to-equal "claude-opus-4-8")
        (expect (plist-get (cdr choice) :byok-provider) :to-equal "Anthropic")))

    (it "prefers the capability name for the display label"
      (let ((choice (copilot-chat--byok-choice
                     '(:modelId "opus" :providerName "Anthropic"
                       :modelCapabilities (:name "Claude Opus")))))
        (expect (car choice)
                :to-equal "Claude Opus (opus) [BYOK: Anthropic]"))))

  (describe "BYOK management"
    (it "add-key sends saveApiKey with the provider and key"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-read-provider :and-return-value "Anthropic")
        (spy-on 'read-passwd :and-return-value "sk-test")
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-add-key)
        (expect (nth 0 captured) :to-equal 'copilot/byok/saveApiKey)
        (expect (plist-get (nth 1 captured) :providerName) :to-equal "Anthropic")
        (expect (plist-get (nth 1 captured) :apiKey) :to-equal "sk-test")
        (expect (plist-member (nth 1 captured) :modelId) :to-be nil)))

    (it "add-key includes the model id for Azure"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-read-provider :and-return-value "Azure")
        (spy-on 'read-string :and-return-value "gpt-4o")
        (spy-on 'read-passwd :and-return-value "sk")
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn _method params &rest _args)
                  (setq captured params) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-add-key)
        (expect (plist-get captured :modelId) :to-equal "gpt-4o")))

    (it "add-key errors on an empty key without sending"
      (spy-on 'copilot-chat--byok-read-provider :and-return-value "OpenAI")
      (spy-on 'read-passwd :and-return-value "   ")
      (spy-on 'jsonrpc--async-request-1)
      (expect (copilot-chat-byok-add-key) :to-throw 'user-error)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "add-model sends saveModel with capabilities"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-read-provider :and-return-value "Anthropic")
        (spy-on 'read-string :and-call-fake
                (lambda (prompt &rest _)
                  (if (string-prefix-p "Model id" prompt)
                      "claude-opus-4-8" "Claude Opus")))
        (spy-on 'y-or-n-p :and-return-value t)
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-add-model)
        (expect (nth 0 captured) :to-equal 'copilot/byok/saveModel)
        (let ((p (nth 1 captured)))
          (expect (plist-get p :providerName) :to-equal "Anthropic")
          (expect (plist-get p :modelId) :to-equal "claude-opus-4-8")
          (expect (plist-get p :isRegistered) :to-be t)
          (expect (plist-get p :isCustomModel) :to-be :json-false)
          (expect (plist-get (plist-get p :modelCapabilities) :name)
                  :to-equal "Claude Opus")
          (expect (plist-get (plist-get p :modelCapabilities) :toolCalling)
                  :to-be t)
          (expect (plist-member p :deploymentUrl) :to-be nil))))

    (it "remove-model sends deleteModel for the picked model"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-models :and-return-value
                (list (list :modelId "m1" :providerName "Anthropic"
                            :isRegistered t)))
        (spy-on 'completing-read :and-return-value "m1 (Anthropic)")
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-remove-model)
        (expect (nth 0 captured) :to-equal 'copilot/byok/deleteModel)
        (expect (plist-get (nth 1 captured) :modelId) :to-equal "m1")
        (expect (plist-get (nth 1 captured) :providerName) :to-equal "Anthropic")))

    (it "remove-model errors when there are no BYOK models"
      (spy-on 'copilot-chat--byok-models :and-return-value nil)
      (expect (copilot-chat-byok-remove-model) :to-throw 'user-error))

    (it "add-model errors on an empty model id before prompting further"
      (spy-on 'copilot-chat--byok-read-provider :and-return-value "Anthropic")
      (spy-on 'read-string :and-return-value "  ")
      (spy-on 'y-or-n-p)
      (spy-on 'jsonrpc--async-request-1)
      (expect (copilot-chat-byok-add-model) :to-throw 'user-error)
      (expect 'y-or-n-p :not :to-have-been-called)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "remove-key omits Azure from the provider choices"
      (let ((captured-providers nil))
        (spy-on 'completing-read
                :and-call-fake
                (lambda (_prompt providers &rest _args)
                  (setq captured-providers providers)
                  "OpenAI"))
        (spy-on 'yes-or-no-p :and-return-value nil)
        (spy-on 'message)
        (copilot-chat-byok-remove-key)
        (expect captured-providers :not :to-contain "Azure")
        (expect captured-providers :to-contain "OpenAI")))

    (it "remove-key sends deleteApiKey after confirmation"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-read-provider :and-return-value "OpenAI")
        (spy-on 'yes-or-no-p :and-return-value t)
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-remove-key)
        (expect (nth 0 captured) :to-equal 'copilot/byok/deleteApiKey)
        (expect (plist-get (nth 1 captured) :providerName) :to-equal "OpenAI")))

    (it "remove-key sends nothing when declined"
      (spy-on 'copilot-chat--byok-read-provider :and-return-value "OpenAI")
      (spy-on 'yes-or-no-p :and-return-value nil)
      (spy-on 'jsonrpc--async-request-1)
      (spy-on 'message)
      (copilot-chat-byok-remove-key)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "list reports the registered models"
      (spy-on 'copilot-chat--byok-models :and-return-value
              (list (list :modelId "m1" :providerName "Anthropic")))
      (spy-on 'message)
      (copilot-chat-byok-list)
      (expect 'message :to-have-been-called-with
              "Copilot Chat: BYOK models: %s" "m1 (Anthropic)"))

    (it "list reports when there are none"
      (spy-on 'copilot-chat--byok-models :and-return-value nil)
      (spy-on 'message)
      (copilot-chat-byok-list)
      (expect 'message :to-have-been-called-with
              "Copilot Chat: No registered BYOK models"))

    (it "byok-request prefers the server's message on success"
      (let ((captured nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured args) (list 1)))
        (spy-on 'message)
        (copilot-chat--byok-request 'copilot/byok/saveApiKey
                                    '(:providerName "X") "fallback")
        (funcall (plist-get captured :success-fn)
                 '(:success t :message "server says ok"))
        (expect 'message :to-have-been-called-with
                "Copilot Chat: %s" "server says ok"))))

  (describe "BYOK custom providers"
    (it "identifies custom vs built-in providers"
      (expect (copilot-chat--byok-custom-p "Anthropic") :to-be nil)
      (expect (copilot-chat--byok-custom-p "Azure") :to-be nil)
      (expect (copilot-chat--byok-custom-p "my-endpoint") :to-be-truthy))

    (it "lists configured custom provider names"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request
              :and-return-value
              (list :providers
                    (list (list :providerName "my-endpoint"
                                :groupName "g" :apiType "chatCompletions")
                          (list :providerName "other" :apiType "messages"))))
      (expect (copilot-chat--byok-custom-providers)
              :to-equal '("my-endpoint" "other")))

    (it "returns nil when listing custom providers errors"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request :and-throw-error 'error)
      (expect (copilot-chat--byok-custom-providers) :to-be nil))

    (it "add-custom-provider sends saveCustomProviderConfig"
      (let ((captured nil))
        (spy-on 'read-string :and-call-fake
                (lambda (prompt &rest _)
                  (if (string-prefix-p "Custom provider" prompt)
                      "my-endpoint" "my-group")))
        (spy-on 'completing-read :and-return-value "messages")
        (spy-on 'read-passwd :and-return-value "sk-custom")
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-add-custom-provider)
        (expect (nth 0 captured) :to-equal 'copilot/byok/saveCustomProviderConfig)
        (let ((p (nth 1 captured)))
          (expect (plist-get p :providerName) :to-equal "my-endpoint")
          (expect (plist-get p :apiKey) :to-equal "sk-custom")
          (expect (plist-get p :apiType) :to-equal "messages")
          (expect (plist-get p :groupName) :to-equal "my-group"))))

    (it "add-custom-provider rejects a built-in provider name"
      (spy-on 'read-string :and-return-value "OpenAI")
      (spy-on 'jsonrpc--async-request-1)
      (expect (copilot-chat-byok-add-custom-provider) :to-throw 'user-error)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "add-model sends deploymentUrl and isCustomModel for a custom provider"
      (let ((captured nil))
        (spy-on 'copilot-chat--byok-custom-providers
                :and-return-value '("my-endpoint"))
        (spy-on 'copilot-chat--byok-read-provider :and-return-value "my-endpoint")
        (spy-on 'read-string :and-call-fake
                (lambda (prompt &rest _)
                  (cond ((string-prefix-p "Model id" prompt) "llama-3")
                        ((string-prefix-p "Deployment URL" prompt)
                         "https://api.example.com")
                        (t "Llama 3"))))
        (spy-on 'y-or-n-p :and-return-value nil)
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured (list method params)) (list 1)))
        (spy-on 'message)
        (copilot-chat-byok-add-model)
        (expect (nth 0 captured) :to-equal 'copilot/byok/saveModel)
        (let ((p (nth 1 captured)))
          (expect (plist-get p :providerName) :to-equal "my-endpoint")
          (expect (plist-get p :deploymentUrl) :to-equal "https://api.example.com")
          (expect (plist-get p :isCustomModel) :to-be t))))

    (it "add-model errors on an empty deployment URL for a custom provider"
      (spy-on 'copilot-chat--byok-custom-providers :and-return-value '("my-endpoint"))
      (spy-on 'copilot-chat--byok-read-provider :and-return-value "my-endpoint")
      (spy-on 'read-string :and-call-fake
              (lambda (prompt &rest _)
                (cond ((string-prefix-p "Model id" prompt) "llama-3")
                      ((string-prefix-p "Deployment URL" prompt) "  ")
                      (t "Llama 3"))))
      (spy-on 'y-or-n-p :and-return-value nil)
      (spy-on 'jsonrpc--async-request-1)
      (expect (copilot-chat-byok-add-model) :to-throw 'user-error)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "remove-key offers custom providers alongside built-ins"
      (let ((captured-providers nil))
        (spy-on 'copilot-chat--byok-custom-providers
                :and-return-value '("my-endpoint"))
        (spy-on 'completing-read
                :and-call-fake
                (lambda (_prompt providers &rest _args)
                  (setq captured-providers providers)
                  "my-endpoint"))
        (spy-on 'yes-or-no-p :and-return-value nil)
        (spy-on 'message)
        (copilot-chat-byok-remove-key)
        (expect captured-providers :to-contain "my-endpoint")
        (expect captured-providers :to-contain "OpenAI")
        (expect captured-providers :not :to-contain "Azure")))

    (it "list-custom-providers reports configured providers"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request
              :and-return-value
              (list :providers
                    (list (list :providerName "my-endpoint"
                                :apiType "chatCompletions"))))
      (spy-on 'message)
      (copilot-chat-byok-list-custom-providers)
      (expect 'message :to-have-been-called-with
              "Copilot Chat: Custom BYOK providers: %s"
              "my-endpoint (chatCompletions)"))

    (it "list-custom-providers shows the server message on an error"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-request
              :and-call-fake
              (lambda (&rest _)
                (signal 'jsonrpc-error
                        (list "request failed"
                              '(jsonrpc-error-code . -32601)
                              '(jsonrpc-error-message . "Unhandled method")))))
      (spy-on 'message)
      (copilot-chat-byok-list-custom-providers)
      (expect 'message :to-have-been-called-with
              "Copilot Chat: Could not list custom providers: %s"
              "Unhandled method")))

  (describe "copilot-chat--model-annotation"
    (it "returns an empty string for an unrestricted model"
      (expect (copilot-chat--model-annotation '(:id "m")) :to-equal ""))

    (it "does not flag a model whose policy is already enabled"
      (expect (copilot-chat--model-annotation
               '(:id "m" :policy (:state "enabled" :terms "T")))
              :to-equal ""))

    (it "flags a locked model"
      (expect (copilot-chat--model-annotation
               '(:id "m" :policy (:state "unconfigured" :terms "T")))
              :to-equal " [locked]"))

    (it "flags a premium model"
      (expect (copilot-chat--model-annotation
               '(:id "m" :billing (:is_premium t)))
              :to-equal " [premium]"))

    (it "does not flag a non-premium billing entry"
      (expect (copilot-chat--model-annotation
               '(:id "m" :billing (:is_premium :json-false)))
              :to-equal "")))

  (describe "copilot-chat--handle-mcp-tools"
    (before-each (setq copilot-chat--mcp-servers nil
                       copilot-chat--mcp-warned-errors nil))
    (after-each (setq copilot-chat--mcp-servers nil
                      copilot-chat--mcp-warned-errors nil))

    (it "caches the reported servers"
      (copilot-chat--handle-mcp-tools
       (list :servers (vector (list :name "fetch" :status "running"
                                    :tools (vector (list :name "get"))))))
      (expect (length copilot-chat--mcp-servers) :to-equal 1)
      (expect (plist-get (car copilot-chat--mcp-servers) :name)
              :to-equal "fetch"))

    (it "warns once about a newly failed server"
      (spy-on 'copilot--log)
      (let ((msg (list :servers
                       (vector (list :name "bad" :status "error"
                                     :error "spawn failed")))))
        (copilot-chat--handle-mcp-tools msg)
        ;; A repeat notification with the same error does not warn again.
        (copilot-chat--handle-mcp-tools msg))
      (expect 'copilot--log :to-have-been-called-times 1))

    (it "does not warn about a healthy server"
      (spy-on 'copilot--log)
      (copilot-chat--handle-mcp-tools
       (list :servers (vector (list :name "ok" :status "running"))))
      (expect 'copilot--log :not :to-have-been-called))

    (it "does not warn about an empty error string"
      (spy-on 'copilot--log)
      (copilot-chat--handle-mcp-tools
       (list :servers (vector (list :name "ok" :status "stopped" :error ""))))
      (expect 'copilot--log :not :to-have-been-called)))

  (describe "copilot-chat--handle-coding-agent-message"
    (after-each
      (when (get-buffer "*copilot-coding-agent*")
        (kill-buffer "*copilot-coding-agent*")))

    (it "is registered for copilot/codingAgentMessage requests"
      (expect (gethash 'copilot/codingAgentMessage copilot--request-handlers)
              :to-be #'copilot-chat--handle-coding-agent-message))

    (it "appends the message to the coding agent buffer with a timestamp"
      (spy-on 'message)
      (copilot-chat--handle-coding-agent-message
       (list :title "Fix flaky test"
             :description "The agent is working on it."
             :prLink "https://github.com/acme/proj/pull/42"
             :conversationId "c1" :turnId "t1"))
      (with-current-buffer "*copilot-coding-agent*"
        (let ((text (buffer-string)))
          (expect text :to-match "\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}")
          (expect text :to-match "Fix flaky test")
          (expect text :to-match "The agent is working on it\\.")
          (expect text :to-match "https://github.com/acme/proj/pull/42"))))

    (it "echoes the title and PR link"
      (spy-on 'message)
      (copilot-chat--handle-coding-agent-message
       (list :title "Fix flaky test"
             :prLink "https://github.com/acme/proj/pull/42"))
      (expect 'message :to-have-been-called-with
              "Copilot: %s%s" "Fix flaky test"
              " (https://github.com/acme/proj/pull/42)"))

    (it "accumulates multiple messages"
      (spy-on 'message)
      (copilot-chat--handle-coding-agent-message (list :title "First"))
      (copilot-chat--handle-coding-agent-message (list :title "Second"))
      (with-current-buffer "*copilot-coding-agent*"
        (expect (buffer-string) :to-match "First")
        (expect (buffer-string) :to-match "Second")))

    (it "returns a success acknowledgement"
      (spy-on 'message)
      (expect (copilot-chat--handle-coding-agent-message (list :title "T"))
              :to-equal '(:success t)))

    (it "handles a message with no description or PR link"
      (spy-on 'message)
      (expect (copilot-chat--handle-coding-agent-message (list :title "Bare"))
              :to-equal '(:success t))
      (expect 'message :to-have-been-called-with
              "Copilot: %s%s" "Bare" ""))

    (it "falls back to placeholders when the title is missing"
      (spy-on 'message)
      (expect (copilot-chat--handle-coding-agent-message nil)
              :to-equal '(:success t))
      (with-current-buffer "*copilot-coding-agent*"
        (expect (buffer-string) :to-match "(untitled)"))
      (expect 'message :to-have-been-called-with
              "Copilot: %s%s" "coding agent update" ""))

    (it "does not treat percent signs in the title as format directives"
      (spy-on 'message)
      (expect (copilot-chat--handle-coding-agent-message
               (list :title "Fix 100%s of tests %d"))
              :to-equal '(:success t))
      (expect 'message :to-have-been-called-with
              "Copilot: %s%s" "Fix 100%s of tests %d" ""))

    (it "preserves point for a user reading the log"
      (spy-on 'message)
      (copilot-chat--handle-coding-agent-message (list :title "One"))
      (with-current-buffer "*copilot-coding-agent*"
        (goto-char (point-min))
        (copilot-chat--handle-coding-agent-message (list :title "Two"))
        (expect (point) :to-equal (point-min)))))

  (describe "copilot-chat-list-mcp-tools"
    (after-each
      (setq copilot-chat--mcp-servers nil)
      (when (get-buffer "*copilot-mcp-tools*")
        (kill-buffer "*copilot-mcp-tools*")))

    (it "lists servers, status, and tools"
      (let ((copilot-chat--mcp-servers
             (list (list :name "fetch" :status "running"
                         :tools (vector (list :name "get_url"
                                              :description "Fetch a URL"))))))
        (spy-on 'display-buffer)
        (copilot-chat-list-mcp-tools)
        (with-current-buffer "*copilot-mcp-tools*"
          (let ((text (buffer-string)))
            (expect text :to-match "fetch")
            (expect text :to-match "running")
            (expect text :to-match "get_url")
            (expect text :to-match "Fetch a URL")))))

    (it "renders tools with a missing name or non-string description"
      (let ((copilot-chat--mcp-servers
             (list (list :name "weird" :status "running"
                         :tools (vector (list :description 42))))))
        (spy-on 'display-buffer)
        ;; Must not raise on the non-string description.
        (copilot-chat-list-mcp-tools)
        (with-current-buffer "*copilot-mcp-tools*"
          (expect (buffer-string) :to-match "(unnamed)"))))

    (it "distinguishes unconfigured from not-yet-reported"
      (spy-on 'display-buffer)
      (let ((copilot-chat--mcp-servers nil)
            (copilot-mcp-servers nil))
        (copilot-chat-list-mcp-tools)
        (with-current-buffer "*copilot-mcp-tools*"
          (expect (buffer-string) :to-match "No MCP servers configured")))
      (let ((copilot-chat--mcp-servers nil)
            (copilot-mcp-servers '(:fetch (:command "uvx"))))
        (copilot-chat-list-mcp-tools)
        (with-current-buffer "*copilot-mcp-tools*"
          (expect (buffer-string) :to-match "reported yet")))))

  ;;
  ;; Commit message generation
  ;;

  (describe "copilot-chat--staged-diff"
    ;; Real git in temp directories: the earlier spy-based specs stubbed
    ;; out exactly the root resolution this function must get right.
    (it "errors when not inside a git repository"
      (let ((default-directory (make-temp-file "copilot-no-repo" t)))
        (expect (copilot-chat--staged-diff) :to-throw 'user-error)))

    (it "errors when there are no staged changes"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (expect (copilot-chat--staged-diff) :to-throw 'user-error)))

    (it "returns the staged diff with git resolving the repository"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "hello\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (expect (copilot-chat--staged-diff) :to-match "\\+hello"))))

  (describe "copilot-chat--commit-diff"
    ;; Real git again: VC commits straight from the working tree, so the
    ;; repository below has unstaged edits and nothing staged.
    :var (repo)
    (before-each
      (setq repo (file-name-as-directory (make-temp-file "copilot-repo" t)))
      (let ((default-directory repo))
        (process-file "git" nil nil nil "init" "-q")
        (make-directory "sub")
        (write-region "one\n" nil "a.txt" nil 'quiet)
        (write-region "two\n" nil "sub/b.txt" nil 'quiet)
        (process-file "git" nil nil nil "add" ".")
        (process-file "git" nil nil nil
                      "-c" "user.name=Test" "-c" "user.email=test@example.com"
                      "-c" "commit.gpgsign=false"
                      "commit" "-q" "--no-verify" "-m" "init")
        (write-region "changed\n" nil "a.txt" 'append 'quiet)
        (write-region "changed\n" nil "sub/b.txt" 'append 'quiet)))

    (after-each
      (delete-directory repo t))

    (it "diffs the files VC is checking in against HEAD"
      (with-temp-buffer
        (log-edit-mode)
        ;; A subdirectory, as when checking in from a nested file buffer.
        (setq default-directory (expand-file-name "sub/" repo))
        (setq-local vc-log-fileset (list (expand-file-name "a.txt" repo)))
        (let ((diff (copilot-chat--commit-diff)))
          (expect diff :to-match "a\\.txt")
          (expect diff :to-match "\\+changed")
          (expect diff :not :to-match "b\\.txt"))))

    (it "sends the VC changes to git/commitGenerate"
      (with-temp-buffer
        (log-edit-mode)
        (setq default-directory repo)
        (setq-local vc-log-fileset (list (expand-file-name "a.txt" repo)))
        (expect (aref (plist-get (copilot-chat--commit-generate-params)
                                 :changes)
                      0)
                :to-match "\\+changed")))

    (it "includes a file newly registered with VC"
      (let ((default-directory repo))
        (write-region "new\n" nil "new.txt" nil 'quiet)
        (process-file "git" nil nil nil "add" "new.txt"))
      (with-temp-buffer
        (log-edit-mode)
        (setq default-directory repo)
        (setq-local vc-log-fileset (list (expand-file-name "new.txt" repo)))
        (expect (copilot-chat--commit-diff) :to-match "\\+new")))

    (it "diffs against the empty tree before the first commit"
      (let ((fresh (file-name-as-directory (make-temp-file "copilot-repo" t))))
        (unwind-protect
            (progn
              (let ((default-directory fresh))
                (process-file "git" nil nil nil "init" "-q")
                (write-region "first\n" nil "first.txt" nil 'quiet)
                ;; What registering a file with VC does.
                (process-file "git" nil nil nil "add" "first.txt"))
              (with-temp-buffer
                (log-edit-mode)
                (setq default-directory fresh)
                (setq-local vc-log-fileset
                            (list (expand-file-name "first.txt" fresh)))
                (expect (copilot-chat--commit-diff) :to-match "\\+first")))
          (delete-directory fresh t))))

    (it "treats the file names VC is checking in literally"
      (let ((default-directory repo))
        (write-region "one\n" nil "f[1].txt" nil 'quiet)
        (write-region "one\n" nil "f1.txt" nil 'quiet)
        (process-file "git" nil nil nil "add" "f[1].txt" "f1.txt")
        (process-file "git" nil nil nil
                      "-c" "user.name=Test" "-c" "user.email=test@example.com"
                      "-c" "commit.gpgsign=false"
                      "commit" "-q" "--no-verify" "-m" "more")
        (write-region "changed\n" nil "f[1].txt" 'append 'quiet)
        (write-region "changed\n" nil "f1.txt" 'append 'quiet))
      (with-temp-buffer
        (log-edit-mode)
        (setq default-directory repo)
        (setq-local vc-log-fileset (list (expand-file-name "f[1].txt" repo)))
        (let ((diff (copilot-chat--commit-diff)))
          (expect diff :to-match "f\\[1\\]\\.txt")
          (expect diff :not :to-match "f1\\.txt"))))

    (it "errors when the files VC is checking in are unchanged"
      (let ((default-directory repo))
        (process-file "git" nil nil nil "checkout" "-q" "--" "a.txt"))
      (with-temp-buffer
        (log-edit-mode)
        (setq default-directory repo)
        (setq-local vc-log-fileset (list (expand-file-name "a.txt" repo)))
        (expect (copilot-chat--commit-diff) :to-throw 'user-error)))

    (it "passes git the files without a TRAMP prefix"
      (let ((args nil))
        (spy-on 'process-file :and-call-fake
                (lambda (&rest call-args)
                  (setq args call-args)
                  (insert "diff\n")
                  0))
        (with-temp-buffer
          (log-edit-mode)
          (setq-local vc-log-fileset '("/ssh:host:/repo/a.txt"))
          (copilot-chat--commit-diff))
        (expect (last args 2) :to-equal '("--" "/repo/a.txt"))))

    (it "uses the patch when VC checks in a patch"
      (spy-on 'process-file)
      (with-temp-buffer
        (log-edit-mode)
        (setq-local vc-log-fileset (list (expand-file-name "a.txt" repo)))
        (setq-local vc-patch-string "THE PATCH")
        (expect (copilot-chat--commit-diff) :to-equal "THE PATCH"))
      (expect 'process-file :not :to-have-been-called))

    (it "uses the staged diff in a log buffer VC did not set up"
      (spy-on 'copilot-chat--staged-diff :and-return-value "STAGED")
      (with-temp-buffer
        (log-edit-mode)
        (expect (copilot-chat--commit-diff) :to-equal "STAGED")))

    (it "uses the staged diff outside a log buffer"
      (spy-on 'copilot-chat--staged-diff :and-return-value "STAGED")
      (with-temp-buffer
        (expect (copilot-chat--commit-diff) :to-equal "STAGED"))))

  (describe "copilot-chat--commit-message-request"
    (it "prepends the prompt to the staged diff"
      (spy-on 'copilot-chat--staged-diff :and-return-value "THE DIFF")
      (let ((copilot-chat-commit-message-prompt "Write a commit message."))
        (expect (copilot-chat--commit-message-request)
                :to-equal "Write a commit message.\n\nTHE DIFF"))))

  (describe "copilot-chat--strip-code-fences"
    (it "strips a fence wrapping the whole reply"
      (expect (copilot-chat--strip-code-fences "```\nfeat: x\n\nbody\n```")
              :to-equal "feat: x\n\nbody"))

    (it "strips a fence with a language tag and trailing whitespace"
      (expect (copilot-chat--strip-code-fences "```text\nfeat: x\n```\n")
              :to-equal "feat: x"))

    (it "leaves an unfenced reply alone, trimmed"
      (expect (copilot-chat--strip-code-fences "feat: x\n\nbody\n")
              :to-equal "feat: x\n\nbody"))

    (it "keeps a fence that does not wrap the whole reply"
      (expect (copilot-chat--strip-code-fences "feat: x\n\n```\ncode\n```")
              :to-equal "feat: x\n\n```\ncode\n```"))

    (it "strips four-backtick fences"
      (expect (copilot-chat--strip-code-fences "````\nfeat: x\n````")
              :to-equal "feat: x")))

  (describe "copilot-chat--method-not-found-p"
    (it "recognizes a -32601 error"
      (expect (copilot-chat--method-not-found-p '(:code -32601 :message "x"))
              :to-be-truthy))

    (it "rejects other error codes"
      (expect (copilot-chat--method-not-found-p '(:code -32603)) :to-be nil))

    (it "rejects a non-plist error"
      (expect (copilot-chat--method-not-found-p "boom") :to-be nil)))

  (describe "copilot-chat--commit-generate-params"
    (it "builds change and commit arrays with the workspace root"
      (spy-on 'copilot-chat--staged-diff :and-return-value "THE DIFF")
      (spy-on 'copilot-chat--git-lines :and-call-fake
              (lambda (&rest args)
                (cond
                 ((equal args '("config" "user.email")) '("me@example.com"))
                 ((equal args '("rev-parse" "--show-toplevel")) '("/repo"))
                 ((member "--author=me@example.com" args) '("mine 1" "mine 2"))
                 (t '("recent 1" "recent 2")))))
      (let ((params (copilot-chat--commit-generate-params)))
        (expect (plist-get params :changes) :to-equal ["THE DIFF"])
        (expect (plist-get params :userCommits) :to-equal ["mine 1" "mine 2"])
        (expect (plist-get params :recentCommits) :to-equal ["recent 1" "recent 2"])
        (expect (plist-get params :workspaceFolder) :to-equal "file:///repo")))

    (it "omits the workspace folder and user commits when unavailable"
      (spy-on 'copilot-chat--staged-diff :and-return-value "D")
      (spy-on 'copilot-chat--git-lines :and-call-fake
              (lambda (&rest args)
                (cond
                 ((equal args '("config" "user.email")) nil)
                 ((equal args '("rev-parse" "--show-toplevel")) nil)
                 (t '("recent")))))
      (let ((params (copilot-chat--commit-generate-params)))
        (expect (plist-get params :changes) :to-equal ["D"])
        (expect (plist-get params :userCommits) :to-equal [])
        (expect (plist-get params :recentCommits) :to-equal ["recent"])
        (expect (plist-member params :workspaceFolder) :to-be nil))))

  (describe "copilot-chat--insert-commit-message-at"
    (it "inserts the message at the marker"
      (with-temp-buffer
        (insert "prefix ")
        (let ((pos (point-marker)))
          (insert " suffix")
          (spy-on 'message)
          (copilot-chat--insert-commit-message-at "MSG" nil (current-buffer) pos)
          (expect (buffer-string) :to-equal "prefix MSG suffix"))))

    (it "reports an error message"
      (spy-on 'message)
      (copilot-chat--insert-commit-message-at
       nil "boom" (current-buffer) (point-marker))
      (expect 'message :to-have-been-called-with
              "Copilot Chat: Commit message generation failed: %s" "boom"))

    (it "reports an empty message"
      (spy-on 'message)
      (copilot-chat--insert-commit-message-at
       "" nil (current-buffer) (point-marker))
      (expect 'message :to-have-been-called-with
              "Copilot Chat: Got an empty commit message"))

    (it "salvages to the kill ring when the target buffer is read-only"
      (with-temp-buffer
        (setq buffer-read-only t)
        (spy-on 'message)
        (copilot-chat--insert-commit-message-at
         "MSG" nil (current-buffer) (point-marker))
        (expect (current-kill 0) :to-equal "MSG"))))

  (describe "copilot-chat-insert-commit-message"
    (it "sends git/commitGenerate and inserts the returned message"
      (let ((captured nil))
        (spy-on 'copilot-chat--commit-generate-params
                :and-return-value '(:changes ["D"]))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest args)
                  (setq captured (list method params args))
                  (list 1)))
        (with-temp-buffer
          (insert "X")
          (goto-char (point-min))
          (spy-on 'message)
          (copilot-chat-insert-commit-message)
          (expect (nth 0 captured) :to-equal 'git/commitGenerate)
          (funcall (plist-get (nth 2 captured) :success-fn)
                   '(:commitMessage "feat: y"))
          (expect (buffer-string) :to-equal "feat: yX"))))

    (it "falls back to a one-shot conversation on method-not-found"
      (let ((captured nil))
        (spy-on 'copilot-chat--commit-generate-params
                :and-return-value '(:changes ["D"]))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest args)
                  (setq captured (list method params args))
                  (list 1)))
        (spy-on 'copilot-chat--insert-commit-message-fallback)
        (spy-on 'message)
        (with-temp-buffer
          (copilot-chat-insert-commit-message)
          (funcall (plist-get (nth 2 captured) :error-fn)
                   '(:code -32601 :message "no method"))
          (expect 'copilot-chat--insert-commit-message-fallback
                  :to-have-been-called))))

    (it "reports other errors without falling back"
      (let ((captured nil))
        (spy-on 'copilot-chat--commit-generate-params
                :and-return-value '(:changes ["D"]))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn method params &rest args)
                  (setq captured (list method params args))
                  (list 1)))
        (spy-on 'copilot-chat--insert-commit-message-fallback)
        (spy-on 'message)
        (with-temp-buffer
          (copilot-chat-insert-commit-message)
          (funcall (plist-get (nth 2 captured) :error-fn)
                   '(:code -32000 :message "boom"))
          (expect 'copilot-chat--insert-commit-message-fallback
                  :not :to-have-been-called)
          (expect 'message :to-have-been-called-with
                  "Copilot Chat: Commit message generation failed: %s"
                  "boom")))))

  (describe "copilot-chat--handle-progress with a function sink"
    (it "passes progress values to the sink and unregisters it on end"
      (let* ((seen '())
             (copilot-chat--active-buffers
              (list (cons "tok" (lambda (value) (push value seen))))))
        (copilot-chat--handle-progress
         (list :token "tok" :value '(:kind "report" :reply "x")))
        (copilot-chat--handle-progress
         (list :token "tok" :value '(:kind "end")))
        (expect (length seen) :to-equal 2)
        (expect copilot-chat--active-buffers :not :to-be-truthy)))

    (it "unregisters the sink even when its callback signals"
      (let ((copilot-chat--active-buffers
             (list (cons "tok" (lambda (_value) (error "boom")))))
            (copilot-chat--one-shot-requests '(("tok" . 1))))
        (expect (copilot-chat--handle-progress
                 (list :token "tok" :value '(:kind "end")))
                :to-throw 'error)
        (expect copilot-chat--active-buffers :not :to-be-truthy)
        (expect copilot-chat--one-shot-requests :not :to-be-truthy))))

  (describe "copilot-chat--insert-commit-message-fallback"
    (it "starts the one-shot from the commit buffer, not the error handler's"
      (let ((commit-buf (generate-new-buffer "*copilot-chat-test-commit*"))
            (seen nil))
        (unwind-protect
            (progn
              (spy-on 'copilot-chat--commit-message-request
                      :and-return-value "prompt")
              (spy-on 'copilot-chat--one-shot :and-call-fake
                      (lambda (&rest _) (setq seen (current-buffer))))
              (with-temp-buffer
                (copilot-chat--insert-commit-message-fallback
                 commit-buf (with-current-buffer commit-buf (point-marker))))
              (expect seen :to-be commit-buf))
          (kill-buffer commit-buf)))))

  (describe "copilot-chat--one-shot"
    (it "sends the caller's workspace folder, not the hidden buffer's"
      (let ((captured nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'copilot-chat--default-model :and-return-value nil)
        (spy-on 'copilot--workspace-root :and-call-fake
                (lambda () (when buffer-file-name "/proj/")))
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn method params &rest _args)
                  (when (eq method 'conversation/create)
                    (setq captured params))
                  (cons 1 nil)))
        (with-temp-buffer
          (setq buffer-file-name "/proj/COMMIT_EDITMSG")
          (copilot-chat--one-shot "hello" #'ignore))
        (expect (plist-get captured :workspaceFolders)
                :to-equal [(:uri "file:///proj/" :name "proj")])))

    (it "waits for the reply however long the turn takes"
      ;; A timed-out reply loses the conversation id, so the throwaway
      ;; conversation would never be destroyed.
      (let ((copilot-chat--active-buffers nil)
            (copilot-chat--one-shot-requests nil)
            (captured-args nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'copilot-chat--default-model :and-return-value nil)
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-args args)
                  (cons 1 nil)))
        (copilot-chat--one-shot "hello" #'ignore)
        (expect (plist-member captured-args :timeout) :to-be-truthy)
        (expect (plist-get captured-args :timeout) :to-be nil)))

    (it "collects the streamed reply and destroys the conversation"
      (let ((copilot-chat--active-buffers nil)
            (requests '())
            (results '()))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'copilot-chat--default-model :and-return-value nil)
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn method params &rest args)
                  (push (cons method params) requests)
                  (when (eq method 'conversation/create)
                    (funcall (plist-get args :success-fn)
                             '(:conversationId "conv-1" :turnId "t-1")))
                  (cons 1 nil)))
        (copilot-chat--one-shot
         "hello"
         (lambda (reply error-msg) (push (list reply error-msg) results)))
        (let ((token (plist-get (cdr (assq 'conversation/create requests))
                                :workDoneToken)))
          (copilot-chat--handle-progress
           (list :token token :value '(:kind "report" :reply "feat: ")))
          (copilot-chat--handle-progress
           (list :token token :value '(:kind "report" :reply "thing")))
          (copilot-chat--handle-progress
           (list :token token :value '(:kind "end"))))
        (expect results :to-equal '(("feat: thing" nil)))
        (expect (plist-get (cdr (assq 'conversation/destroy requests))
                           :conversationId)
                :to-equal "conv-1")
        (expect copilot-chat--active-buffers :not :to-be-truthy)))

    (it "reports a request error and unregisters the token"
      (let ((copilot-chat--active-buffers nil)
            (results '()))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'copilot-chat--default-model :and-return-value nil)
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (funcall (plist-get args :error-fn) "boom")
                  (cons 1 nil)))
        (copilot-chat--one-shot
         "hello"
         (lambda (reply error-msg) (push (list reply error-msg) results)))
        (expect results :to-equal '((nil "boom")))
        (expect copilot-chat--active-buffers :not :to-be-truthy)))

    (it "registers nothing when the request cannot be issued"
      (let ((copilot-chat--active-buffers nil)
            (copilot-chat--one-shot-requests nil))
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (spy-on 'copilot--start-server :and-throw-error 'user-error)
        (expect (copilot-chat--one-shot "hi" #'ignore) :to-throw 'user-error)
        (expect copilot-chat--active-buffers :not :to-be-truthy)
        (expect copilot-chat--one-shot-requests :not :to-be-truthy))))

  (describe "copilot-chat-stop with a pending one-shot"
    (it "cancels the one-shot instead of resetting the conversation"
      (let* ((results '())
             (copilot-chat--one-shot-requests '(("tok" . 42)))
             (copilot-chat--active-buffers
              (list (cons "tok"
                          (copilot-chat--collecting-sink
                           (lambda (reply err)
                             (push (list reply err) results)))))))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-notify)
        (spy-on 'copilot-chat-reset)
        (copilot-chat-stop)
        (expect 'copilot-chat-reset :not :to-have-been-called)
        (expect 'jsonrpc-notify :to-have-been-called)
        (expect copilot-chat--active-buffers :not :to-be-truthy)
        (expect copilot-chat--one-shot-requests :not :to-be-truthy)
        (expect results :to-equal '(("" "Cancelled"))))))

  ;;
  ;; Native code review
  ;;

  (describe "copilot-chat--changed-files"
    ;; Real git in temp directories, like the copilot-chat--staged-diff
    ;; specs: the point is exactly the git plumbing.
    (it "errors when not inside a git repository"
      (let ((default-directory (make-temp-file "copilot-no-repo" t)))
        (expect (copilot-chat--changed-files) :to-throw 'user-error)))

    (it "errors when there are no uncommitted changes"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "hello\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (expect (copilot-chat--changed-files) :to-throw 'user-error)))

    (it "lists staged and unstaged changes but not deletions"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (dolist (f '("modified.txt" "staged.txt" "deleted.txt"))
          (write-region "hello\n" nil (expand-file-name f) nil 'quiet))
        (process-file "git" nil nil nil "add" ".")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (write-region "changed\n" nil (expand-file-name "modified.txt") nil 'quiet)
        (write-region "restaged\n" nil (expand-file-name "staged.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "staged.txt")
        (delete-file (expand-file-name "deleted.txt"))
        (expect (sort (copilot-chat--changed-files) #'string<)
                :to-equal '("modified.txt" "staged.txt"))))

    (it "does not report untracked files"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "hello\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (write-region "changed\n" nil (expand-file-name "f.txt") nil 'quiet)
        (write-region "loose\n" nil (expand-file-name "untracked.txt") nil 'quiet)
        (expect (copilot-chat--changed-files) :to-equal '("f.txt"))))

    (it "gives an accurate error in a repository with no commits"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "hello\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (condition-case err
            (progn (copilot-chat--changed-files)
                   (buttercup-fail "expected a user-error"))
          (user-error
           (expect (cadr err) :to-match "no commits yet")))))

    (it "returns root-relative paths even with diff.relative set"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (process-file "git" nil nil nil "config" "diff.relative" "true")
        (make-directory (expand-file-name "src"))
        (write-region "hello\n" nil (expand-file-name "src/f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" ".")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (write-region "changed\n" nil (expand-file-name "src/f.txt") nil 'quiet)
        (let ((default-directory (expand-file-name "src/" default-directory)))
          (expect (copilot-chat--changed-files) :to-equal '("src/f.txt"))))))

  (describe "copilot-chat--review-file-text"
    (it "returns nil for a directory (e.g. a dirty submodule entry)"
      (let ((dir (make-temp-file "copilot-subdir" t)))
        (expect (copilot-chat--review-file-text dir) :to-be nil))))

  (describe "copilot-chat--uncommitted-changes"
    (it "pairs each change with its base and head content"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "old\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (write-region "new\n" nil (expand-file-name "f.txt") nil 'quiet)
        (write-region "added\n" nil (expand-file-name "g.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "g.txt")
        (let* ((root (copilot-chat--repo-root))
               (changes (copilot-chat--uncommitted-changes root))
               (f (seq-find (lambda (c) (equal (plist-get c :path) "f.txt"))
                            changes))
               (g (seq-find (lambda (c) (equal (plist-get c :path) "g.txt"))
                            changes)))
          (expect (length changes) :to-equal 2)
          (expect (plist-get f :baseContent) :to-equal "old\n")
          (expect (plist-get f :headContent) :to-equal "new\n")
          (expect (plist-get f :uri) :to-match "\\`file://.*/f\\.txt\\'")
          ;; A newly added file has no base version.
          (expect (plist-get g :baseContent) :to-equal "")
          (expect (plist-get g :headContent) :to-equal "added\n"))))

    (it "skips binary files"
      (let ((default-directory (make-temp-file "copilot-repo" t)))
        (process-file "git" nil nil nil "init" "-q")
        (write-region "text\n" nil (expand-file-name "f.txt") nil 'quiet)
        (process-file "git" nil nil nil "add" "f.txt")
        (process-file "git" nil nil nil
                      "-c" "user.email=t@t" "-c" "user.name=t"
                      "commit" "-q" "-m" "init")
        (write-region "more text\n" nil (expand-file-name "f.txt") nil 'quiet)
        (let ((coding-system-for-write 'binary))
          (write-region (unibyte-string 0 1 2 3) nil
                        (expand-file-name "blob.bin") nil 'quiet))
        (process-file "git" nil nil nil "add" "blob.bin")
        (let* ((root (copilot-chat--repo-root))
               (changes (copilot-chat--uncommitted-changes root)))
          (expect (mapcar (lambda (c) (plist-get c :path)) changes)
                  :to-equal '("f.txt"))))))

  (describe "copilot-chat-review-changes"
    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'display-buffer)
      (spy-on 'message)
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (after-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (it "sends the changes to copilot/codeReview/reviewChanges"
      (let ((captured-method nil)
            (captured-params nil))
        (spy-on 'copilot-chat--repo-root :and-return-value "/repo/")
        (spy-on 'copilot-chat--uncommitted-changes :and-return-value
                '((:uri "file:///repo/a.el" :path "a.el"
                   :baseContent "old" :headContent "new")))
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured-method method
                        captured-params params)
                  (cons nil nil)))
        (copilot-chat-review-changes)
        (expect captured-method :to-equal 'copilot/codeReview/reviewChanges)
        (let ((changes (plist-get captured-params :changes)))
          (expect (length changes) :to-equal 1)
          (expect (aref changes 0)
                  :to-equal '(:uri "file:///repo/a.el" :path "a.el"
                              :baseContent "old" :headContent "new")))
        (expect (plist-get captured-params :workspaceFolders)
                :to-equal (vector '(:uri "file:///repo" :name "repo")))))

    (it "renders the returned comments in the chat buffer"
      (let ((captured-args nil))
        (spy-on 'copilot-chat--repo-root :and-return-value "/repo/")
        (spy-on 'copilot-chat--uncommitted-changes :and-return-value
                '((:uri "file:///repo/a.el" :path "a.el"
                   :baseContent "old" :headContent "new")))
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-args args)
                  (cons nil nil)))
        (copilot-chat-review-changes)
        (funcall (plist-get captured-args :success-fn)
                 '(:comments
                   [(:uri "file:///repo/a.el"
                     :range (:start (:line 4 :character 0)
                             :end (:line 4 :character 10))
                     :message "Something is off here"
                     :kind "bug"
                     :severity "medium"
                     :suggestion "a fixed line")]))
        (with-current-buffer copilot-chat--buffer-name
          ;; Zero-based server line 4 is user-visible line 5.
          (expect (buffer-string) :to-match "a\\.el:5")
          (expect (buffer-string) :to-match "\\[bug\\]")
          (expect (buffer-string) :to-match "Something is off here")
          (expect (buffer-string) :to-match "Suggested change:")
          (expect (buffer-string) :to-match "a fixed line"))))

    (it "reports a clean review when no comments come back"
      (let ((captured-args nil))
        (spy-on 'copilot-chat--repo-root :and-return-value "/repo/")
        (spy-on 'copilot-chat--uncommitted-changes :and-return-value
                '((:uri "file:///repo/a.el" :path "a.el"
                   :baseContent "old" :headContent "new")))
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-args args)
                  (cons nil nil)))
        (copilot-chat-review-changes)
        (funcall (plist-get captured-args :success-fn) '(:comments []))
        (with-current-buffer copilot-chat--buffer-name
          (expect (buffer-string) :to-match "No review comments"))))

    (it "shows the server's error when the review is unavailable"
      (let ((captured-args nil))
        (spy-on 'copilot-chat--repo-root :and-return-value "/repo/")
        (spy-on 'copilot-chat--uncommitted-changes :and-return-value
                '((:uri "file:///repo/a.el" :path "a.el"
                   :baseContent "old" :headContent "new")))
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-args args)
                  (cons nil nil)))
        (copilot-chat-review-changes)
        (funcall (plist-get captured-args :error-fn)
                 '(:code -32603
                   :message "GitHub Copilot Code Review is not enabled."))
        (with-current-buffer copilot-chat--buffer-name
          (expect (buffer-string)
                  :to-match "GitHub Copilot Code Review is not enabled\\.")))))

  (describe "copilot-chat-review-region"
    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'display-buffer)
      (spy-on 'message)
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (after-each
      (when (get-buffer copilot-chat--buffer-name)
        (kill-buffer copilot-chat--buffer-name)))

    (it "errors when the buffer visits no file"
      (with-temp-buffer
        (insert "code\n")
        (expect (copilot-chat-review-region (point-min) (point-max))
                :to-throw 'user-error)))

    (it "sends the selection as a whole-line snippet with one-based lines"
      (let ((captured-method nil)
            (captured-params nil))
        (spy-on 'copilot--workspace-root :and-return-value "/repo/")
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn method params &rest _args)
                  (setq captured-method method
                        captured-params params)
                  (cons nil nil)))
        (with-temp-buffer
          (insert "line one\nline two\nline three\n")
          (setq buffer-file-name "/repo/src/f.el")
          ;; Region from the middle of line 1 to the middle of line 2.
          (copilot-chat-review-region (+ (point-min) 5) 14)
          (set-buffer-modified-p nil))
        (expect captured-method :to-equal 'copilot/codeReview/reviewSnippets)
        (let ((snippet (aref (plist-get captured-params :snippets) 0)))
          (expect (plist-get snippet :uri) :to-equal "file:///repo/src/f.el")
          (expect (plist-get snippet :path) :to-equal "src/f.el")
          (expect (plist-get snippet :content) :to-equal "line one\nline two")
          (expect (plist-get snippet :startLine) :to-equal 1)
          (expect (plist-get snippet :endLine) :to-equal 2))))

    (it "does not include the line a region ends at the start of"
      (let ((captured-params nil))
        (spy-on 'copilot--workspace-root :and-return-value "/repo/")
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method params &rest _args)
                  (setq captured-params params)
                  (cons nil nil)))
        (with-temp-buffer
          (insert "line one\nline two\nline three\n")
          (setq buffer-file-name "/repo/f.el")
          ;; Region covering lines 1-2 whose end sits at the start of
          ;; line 3, as a line-wise selection typically does.
          (copilot-chat-review-region (point-min) 19)
          (set-buffer-modified-p nil))
        (let ((snippet (aref (plist-get captured-params :snippets) 0)))
          (expect (plist-get snippet :content) :to-equal "line one\nline two")
          (expect (plist-get snippet :endLine) :to-equal 2))))

    (it "sends absolute line numbers from a narrowed buffer"
      (let ((captured-params nil))
        (spy-on 'copilot--workspace-root :and-return-value "/repo/")
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method params &rest _args)
                  (setq captured-params params)
                  (cons nil nil)))
        (with-temp-buffer
          (insert "line one\nline two\nline three\n")
          (setq buffer-file-name "/repo/f.el")
          ;; Narrow to lines 2-3, review line 2: the file line is 2
          ;; even though it is the narrowed region's first line.
          (narrow-to-region 10 (point-max))
          (copilot-chat-review-region 10 18)
          (set-buffer-modified-p nil))
        (let ((snippet (aref (plist-get captured-params :snippets) 0)))
          (expect (plist-get snippet :startLine) :to-equal 2)
          (expect (plist-get snippet :endLine) :to-equal 2))))

    (it "sends a generous timeout with a timeout handler"
      (let ((captured-args nil))
        (spy-on 'copilot--workspace-root :and-return-value "/repo/")
        (spy-on 'jsonrpc--async-request-1
                :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-args args)
                  (cons nil nil)))
        (with-temp-buffer
          (insert "line one\n")
          (setq buffer-file-name "/repo/f.el")
          (copilot-chat-review-region (point-min) (point-max))
          (set-buffer-modified-p nil))
        ;; jsonrpc's 10s default would drop most real reviews.
        (expect (plist-get captured-args :timeout) :to-equal 130)
        (expect (functionp (plist-get captured-args :timeout-fn))
                :to-be-truthy)))

    (it "refuses to run while a chat response is streaming"
      (let ((buf (get-buffer-create copilot-chat--buffer-name)))
        (with-current-buffer buf
          (copilot-chat-mode)
          (setq copilot-chat--streaming-p t))
        (with-temp-buffer
          (insert "line one\n")
          (setq buffer-file-name "/repo/f.el")
          (expect (copilot-chat-review-region (point-min) (point-max))
                  :to-throw 'user-error)
          (set-buffer-modified-p nil)))))

  (describe "copilot-chat--format-review-comment"
    (it "renders location, kind, message, and suggestion"
      (let ((rendered (copilot-chat--format-review-comment
                       '(:uri "file:///repo/src/a.el"
                         :range (:start (:line 0 :character 2)
                                 :end (:line 1 :character 4))
                         :message "Watch out"
                         :kind "consistency"
                         :suggestion "(safer)")
                       "/repo/")))
        (expect rendered :to-match "\\*\\*src/a\\.el:1\\*\\* \\[consistency\\]")
        (expect rendered :to-match "Watch out")
        (expect rendered :to-match "Suggested change:")
        (expect rendered :to-match "```\n(safer)\n```")))

    (it "outgrows backtick runs inside the suggestion"
      (let ((rendered (copilot-chat--format-review-comment
                       '(:uri "file:///repo/README.md"
                         :range (:start (:line 0 :character 0)
                                 :end (:line 0 :character 1))
                         :message "Fix the fence"
                         :suggestion "```elisp\n(code)\n```")
                       "/repo/")))
        (expect rendered :to-match "````\n```elisp\n(code)\n```\n````")))

    (it "omits the suggestion block when there is none"
      (let ((rendered (copilot-chat--format-review-comment
                       '(:uri "file:///elsewhere/b.el"
                         :range (:start (:line 9 :character 0)
                                 :end (:line 9 :character 5))
                         :message "Hmm"
                         :kind "bug"
                         :suggestion nil)
                       "/repo/")))
        ;; A file outside the root keeps its full path.
        (expect rendered :to-match "/elsewhere/b\\.el:10")
        (expect rendered :not :to-match "Suggested change:"))))

  (describe "copilot-chat-insert-commit-message (fallback)"
    (it "errors before sending when the diff cannot be collected"
      (spy-on 'copilot-chat--staged-diff :and-throw-error 'user-error)
      (spy-on 'jsonrpc--async-request-1)
      (expect (copilot-chat-insert-commit-message) :to-throw 'user-error)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called))

    (it "inserts the fence-stripped reply from the one-shot fallback"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--staged-diff :and-return-value "diff")
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'message)
        (with-temp-buffer
          (let ((origin (current-buffer))
                (pos (point-marker)))
            (copilot-chat--insert-commit-message-fallback origin pos)
            ;; The reply arrives later, with another buffer current.
            (with-temp-buffer
              (funcall reply-fn "```\nfeat: add thing\n```" nil))
            (expect (with-current-buffer origin (buffer-string))
                    :to-equal "feat: add thing")))))

    (it "reports a server error from the fallback instead of inserting"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--staged-diff :and-return-value "diff")
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'message)
        (with-temp-buffer
          (copilot-chat--insert-commit-message-fallback
           (current-buffer) (point-marker))
          (funcall reply-fn nil "boom")
          (expect (buffer-string) :to-equal "")))))

  (describe "copilot-chat--rewrite-request"
    (it "composes the prompt, instruction, language tag, and code"
      (let ((copilot-chat-rewrite-prompt "PROMPT"))
        (expect (copilot-chat--rewrite-request
                 "make it iterative" "python" "def f(): pass")
                :to-equal
                "PROMPT\n\nInstruction: make it iterative\n\n```python\ndef f(): pass\n```")))

    (it "outgrows backtick runs inside the code"
      (let ((copilot-chat-rewrite-prompt "PROMPT"))
        (expect (copilot-chat--rewrite-request
                 "tidy" "markdown" "text\n```elisp\n(code)\n```\nmore")
                :to-equal
                (concat "PROMPT\n\nInstruction: tidy\n\n"
                        "````markdown\ntext\n```elisp\n(code)\n```\nmore\n````")))))

  (describe "copilot-chat-rewrite"
    (it "errors without an active region"
      (spy-on 'copilot-chat--one-shot)
      (with-temp-buffer
        (insert "code")
        (expect (call-interactively #'copilot-chat-rewrite)
                :to-throw 'user-error))
      (expect 'copilot-chat--one-shot :not :to-have-been-called))

    (it "errors on a blank instruction"
      (spy-on 'copilot-chat--one-shot)
      (with-temp-buffer
        (insert "code")
        (expect (copilot-chat-rewrite (point-min) (point-max) "  ")
                :to-throw 'user-error))
      (expect 'copilot-chat--one-shot :not :to-have-been-called))

    (it "errors on an empty region"
      (spy-on 'copilot-chat--one-shot)
      (with-temp-buffer
        (insert "code")
        (expect (copilot-chat-rewrite (point-min) (point-min) "rewrite")
                :to-throw 'user-error))
      (expect 'copilot-chat--one-shot :not :to-have-been-called))

    (it "drops the rewrite when the region changes during confirmation"
      (let ((reply-fn nil)
            (target nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        ;; Simulate auto-revert firing while y-or-n-p blocks: the
        ;; confirm hook mutates the buffer, then answers yes.
        (spy-on 'copilot-chat--rewrite-confirm
                :and-call-fake
                (lambda (&rest _)
                  (with-current-buffer target
                    (let ((inhibit-read-only t))
                      (erase-buffer)
                      (insert "REVERTED")))
                  t))
        (spy-on 'message)
        (with-temp-buffer
          (setq target (current-buffer))
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "NEW" nil)
          (expect (buffer-string) :to-equal "REVERTED"))))

    (it "applies even when the buffer is narrowed away from the region"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD\nrest")
          (copilot-chat-rewrite (point-min) (+ (point-min) 3) "rewrite")
          (narrow-to-region (- (point-max) 4) (point-max))
          (funcall reply-fn "NEW" nil)
          (widen)
          (expect (buffer-string) :to-equal "NEW\nrest"))))

    (it "salvages to the kill ring when the region has read-only text"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (let ((inhibit-read-only t))
            (put-text-property (point-min) (point-max) 'read-only t))
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "NEW" nil)
          (let ((inhibit-read-only t))
            (expect (buffer-string) :to-equal "OLD")))
        (expect (current-kill 0) :to-equal "NEW")))

    (it "clears the markers when the confirmation exits nonlocally"
      (let ((reply-fn nil)
            (markers '()))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        ;; Stands in for C-g at the y-or-n-p prompt: any nonlocal exit
        ;; must still hit the unwind that clears the markers.
        (spy-on 'copilot-chat--rewrite-confirm
                :and-call-fake (lambda (&rest _) (error "Simulated abort")))
        (spy-on 'copy-marker
                :and-call-fake
                (lambda (pos &optional type)
                  (let ((m (make-marker)))
                    (set-marker m pos)
                    (set-marker-insertion-type m type)
                    (push m markers)
                    m)))
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (expect (funcall reply-fn "NEW" nil) :to-throw 'error)
          ;; The unwind must have cleared both markers despite the abort.
          (expect (length markers) :to-equal 2)
          (expect (seq-filter #'marker-position markers) :to-be nil)
          (expect (buffer-string) :to-equal "OLD"))))

    (it "sends the prompt, instruction, language, and region code"
      (spy-on 'copilot-chat--one-shot)
      (spy-on 'copilot--get-language-id :and-return-value "python")
      (spy-on 'message)
      (let ((copilot-chat-rewrite-prompt "PROMPT"))
        (with-temp-buffer
          (insert "def f(): pass")
          (copilot-chat-rewrite (point-min) (point-max) "make it iterative")))
      (expect (car (spy-calls-args-for 'copilot-chat--one-shot 0))
              :to-equal
              "PROMPT\n\nInstruction: make it iterative\n\n```python\ndef f(): pass\n```"))

    (it "strips code fences before previewing and applying"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "python")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "```python\nNEW\n```" nil)
          (expect (buffer-string) :to-equal "NEW"))
        (expect (cadr (spy-calls-args-for 'copilot-chat--rewrite-confirm 0))
                :to-equal "NEW")))

    (it "reports a server error without touching the buffer"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn nil "boom")
          (expect (buffer-string) :to-equal "OLD"))
        (expect 'copilot-chat--rewrite-confirm :not :to-have-been-called)))

    (it "reports an empty reply without touching the buffer"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "```\n\n```" nil)
          (expect (buffer-string) :to-equal "OLD"))
        (expect 'copilot-chat--rewrite-confirm :not :to-have-been-called)))

    (it "does nothing when the buffer is gone by reply time"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm)
        (spy-on 'message)
        (let ((buf (generate-new-buffer "rewrite-src")))
          (with-current-buffer buf
            (insert "OLD")
            (copilot-chat-rewrite (point-min) (point-max) "rewrite"))
          (kill-buffer buf))
        (funcall reply-fn "NEW" nil)
        (expect 'copilot-chat--rewrite-confirm :not :to-have-been-called)))

    (it "drops the rewrite when the region changed since the request"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          ;; The user edits inside the region before the reply arrives.
          (goto-char 2)
          (insert "X")
          (funcall reply-fn "NEW" nil)
          (expect (buffer-string) :to-equal "OXLD"))
        (expect 'copilot-chat--rewrite-confirm :not :to-have-been-called)))

    (it "leaves the buffer untouched when the preview is declined"
      (let ((reply-fn nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'y-or-n-p :and-return-value nil)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "NEW" nil)
          (expect (buffer-string) :to-equal "OLD"))
        (expect 'y-or-n-p :to-have-been-called)
        (expect (get-buffer copilot-chat--rewrite-preview-buffer-name)
                :not :to-be-truthy)))

    (it "replaces exactly the region on accept"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'y-or-n-p :and-return-value t)
        (spy-on 'message)
        (with-temp-buffer
          (insert "before\nREGION\nafter\n")
          (copilot-chat-rewrite 8 14 "rewrite")
          (funcall reply-fn "NEW" nil)
          (expect (buffer-string) :to-equal "before\nNEW\nafter\n"))
        (expect (get-buffer copilot-chat--rewrite-preview-buffer-name)
                :not :to-be-truthy)))

    (it "follows the region when text before it changes in flight"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'message)
        (with-temp-buffer
          (insert "head\nREGION\ntail\n")
          (copilot-chat-rewrite 6 12 "rewrite")
          ;; The user edits above the region before the reply arrives.
          (goto-char (point-min))
          (insert ";; new line\n")
          (funcall reply-fn "NEW" nil)
          (expect (buffer-string) :to-equal ";; new line\nhead\nNEW\ntail\n"))))

    (it "re-indents the inserted text by default"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent t))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'indent-region)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "NEW" nil))
        (expect 'indent-region :to-have-been-called)))

    (it "skips re-indentation when copilot-chat-rewrite-indent is nil"
      (let ((reply-fn nil)
            (copilot-chat-rewrite-indent nil))
        (spy-on 'copilot-chat--one-shot
                :and-call-fake
                (lambda (_message callback) (setq reply-fn callback)))
        (spy-on 'copilot--get-language-id :and-return-value "text")
        (spy-on 'copilot-chat--rewrite-confirm :and-return-value t)
        (spy-on 'indent-region)
        (spy-on 'message)
        (with-temp-buffer
          (insert "OLD")
          (copilot-chat-rewrite (point-min) (point-max) "rewrite")
          (funcall reply-fn "NEW" nil))
        (expect 'indent-region :not :to-have-been-called))))

  (describe "copilot-chat-apply-preset"
    (before-each
      (setq copilot-chat-presets
            '(("fast" . (:model "gpt-4o" :agent-mode nil))
              ("agent" . (:model "gpt-5-codex" :agent-mode t
                          :auto-approve-tools ("get_errors"
                                               "copilot.read_file")))
              ("ask-off" . (:agent-mode nil))))
      (spy-on 'message))

    (it "applies only the keys the preset carries"
      (let ((copilot-chat-model "old-model")
            (copilot-chat-use-agent-mode t)
            (copilot-chat-auto-approve-tools '("keep")))
        (copilot-chat-apply-preset "ask-off")
        (expect copilot-chat-use-agent-mode :to-be nil)
        (expect copilot-chat-model :to-equal "old-model")
        (expect copilot-chat-auto-approve-tools :to-equal '("keep"))))

    (it "sets every key the preset carries"
      (let ((copilot-chat-model nil)
            (copilot-chat-use-agent-mode nil)
            (copilot-chat-auto-approve-tools nil))
        (copilot-chat-apply-preset "agent")
        (expect copilot-chat-model :to-equal "gpt-5-codex")
        (expect copilot-chat-use-agent-mode :to-be t)
        (expect copilot-chat-auto-approve-tools
                :to-equal '("get_errors" "copilot.read_file"))))

    (it "clears a selected chat mode when it sets agent mode"
      ;; A mode picked with `copilot-chat-select-mode' wins over
      ;; `copilot-chat-use-agent-mode', so the preset would be ignored.
      (let ((copilot-chat-use-agent-mode nil)
            (copilot-chat--mode '(:id "ask" :name "Ask" :kind "Ask"
                                  :isBuiltIn t)))
        (copilot-chat-apply-preset "agent")
        (expect copilot-chat--mode :to-be nil)
        (expect (plist-get (copilot-chat--effective-mode) :kind)
                :to-equal "Agent")))

    (it "keeps a selected chat mode when the preset has no agent mode"
      (let* ((mode '(:id "plan" :name "Plan" :kind "Agent"))
             (copilot-chat--mode mode)
             (copilot-chat-presets '(("model-only" . (:model "gpt-4o")))))
        (copilot-chat-apply-preset "model-only")
        (expect copilot-chat--mode :to-be mode)))

    (it "resets the resolved-model cache when it sets the model"
      (let ((copilot-chat-model nil)
            (copilot-chat--model-resolved t))
        (copilot-chat-apply-preset "fast")
        (expect copilot-chat--model-resolved :to-be nil)))

    (it "leaves the resolved-model cache alone when the model is absent"
      (let ((copilot-chat-model "kept")
            (copilot-chat--model-resolved t))
        (copilot-chat-apply-preset "ask-off")
        (expect copilot-chat--model-resolved :to-be t)))

    (it "clears a stale BYOK provider when it sets the model"
      (let ((copilot-chat-model "byok-model")
            (copilot-chat--model-provider "Anthropic"))
        (copilot-chat-apply-preset "fast")
        (expect copilot-chat-model :to-equal "gpt-4o")
        (expect copilot-chat--model-provider :to-be nil)))

    (it "rejects a non-list :auto-approve-tools without mutating anything"
      (let ((copilot-chat-presets '(("bad" . (:model "m"
                                              :auto-approve-tools "oops"))))
            (copilot-chat-model "before")
            (copilot-chat-auto-approve-tools '("keep")))
        (expect (copilot-chat-apply-preset "bad") :to-throw 'user-error)
        ;; Validation happens before any setq, so nothing is half-applied.
        (expect copilot-chat-model :to-equal "before")
        (expect copilot-chat-auto-approve-tools :to-equal '("keep"))))

    (it "reports the applied preset and what changed"
      (let ((copilot-chat-model nil)
            (copilot-chat-use-agent-mode nil))
        (copilot-chat-apply-preset "fast")
        (expect 'message :to-have-been-called-with
                "Copilot Chat: Applied preset %S%s"
                "fast" " (model gpt-4o, agent mode off)")))

    (it "errors on an unknown preset"
      (expect (copilot-chat-apply-preset "nope") :to-throw 'user-error))

    (it "errors when no presets are configured"
      (let ((copilot-chat-presets nil))
        (expect (copilot-chat-apply-preset "fast") :to-throw 'user-error)))

    (it "reads the preset name with completion when called interactively"
      (let ((copilot-chat-model nil)
            (copilot-chat-use-agent-mode t))
        (spy-on 'completing-read :and-return-value "fast")
        (call-interactively 'copilot-chat-apply-preset)
        (expect 'completing-read :to-have-been-called)
        (expect copilot-chat-model :to-equal "gpt-4o")
        (expect copilot-chat-use-agent-mode :to-be nil))))

  ;;
  ;; Acting on a response
  ;;

  (describe "copilot-chat-copy-response"
    (it "copies the last reply to the kill ring"
      (let ((buf (get-buffer-create "*copilot-chat-test-copy*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--turns '(("q1" . "a1") ("q2" . "a2"))))
              (spy-on 'message)
              (with-current-buffer buf (copilot-chat-copy-response))
              (expect (current-kill 0) :to-equal "a2"))
          (kill-buffer buf))))

    (it "errors when there is no response yet"
      (let ((buf (get-buffer-create "*copilot-chat-test-copy-empty*")))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (expect (with-current-buffer buf (copilot-chat-copy-response))
                      :to-throw 'user-error))
          (kill-buffer buf)))))

  (describe "turn navigation"
    (it "moves between exchanges and errors at the ends (markdown)"
      (let ((copilot-chat-frontend 'markdown)
            (buf (get-buffer-create "*copilot-chat-test-nav-md*")))
        (unwind-protect
            (with-current-buffer buf
              (copilot-chat-mode)
              (let ((inhibit-read-only t))
                (insert "You:\nq1\n\nCopilot:\na1\n\n"
                        "You:\nq2\n\nCopilot:\na2\n\n"))
              (goto-char (point-min))
              (copilot-chat-next-turn)
              (expect (line-number-at-pos) :to-equal 7)
              (copilot-chat-previous-turn)
              (expect (line-number-at-pos) :to-equal 1)
              (expect (copilot-chat-previous-turn) :to-throw 'user-error)
              (copilot-chat-next-turn)
              (expect (copilot-chat-next-turn) :to-throw 'user-error))
          (kill-buffer buf))))

    (it "moves between exchanges and errors at the ends (org)"
      (let ((copilot-chat-frontend 'org)
            (buf (get-buffer-create "*copilot-chat-test-nav-org*")))
        (unwind-protect
            (with-current-buffer buf
              (copilot-chat-mode)
              (let ((inhibit-read-only t))
                (insert "* You\nq1\n\n** Copilot\na1\n\n"
                        "* You\nq2\n\n** Copilot\na2\n\n"))
              (goto-char (point-min))
              (copilot-chat-next-turn)
              (expect (line-number-at-pos) :to-equal 7)
              (copilot-chat-previous-turn)
              (expect (line-number-at-pos) :to-equal 1)
              (expect (copilot-chat-previous-turn) :to-throw 'user-error)
              (copilot-chat-next-turn)
              (expect (copilot-chat-next-turn) :to-throw 'user-error))
          (kill-buffer buf)))))

  (describe "copilot-chat-retry"
    ;; Set up a chat buffer with two rendered exchanges and the state
    ;; retry reads; point `copilot-chat--last-prompt-start' at the last
    ;; `You:' so retry knows the exchange boundary.
    (defun copilot-chat-test--setup-retry (buf)
      (with-current-buffer buf
        (copilot-chat-mode)
        (setq copilot-chat--conversation-id "conv-1"
              copilot-chat--current-turn-id "turn-2"
              copilot-chat--last-request "q2"
              copilot-chat--turns '(("q1" . "a1") ("q2" . "a2")))
        (let ((inhibit-read-only t))
          (insert "You:\nq1\n\nCopilot:\na1\n\n")
          (setq copilot-chat--last-prompt-start (copy-marker (point)))
          (insert "You:\nq2\n\nCopilot:\na2\n\n"))))

    (it "resends the last request and deletes the dead server turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry*"))
            (captured nil))
        (unwind-protect
            (progn
              (copilot-chat-test--setup-retry buf)
              ;; The last prompt marker must reflect the last `You:'.
              (with-current-buffer buf
                (goto-char (point-min))
                (search-forward "You:\nq2")
                (set-marker copilot-chat--last-prompt-start
                            (match-beginning 0)))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--send-turn)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest _args)
                        (push (cons method params) captured)
                        (cons nil nil)))
              (with-current-buffer buf (copilot-chat-retry))
              ;; The dead server turn was deleted, correlated by id.
              (let ((del (assq 'conversation/turnDelete captured)))
                (expect del :to-be-truthy)
                (expect (plist-get (cdr del) :conversationId) :to-equal "conv-1")
                (expect (plist-get (cdr del) :turnId) :to-equal "turn-2"))
              (expect 'copilot-chat--send-turn :to-have-been-called-with "q2")
              (with-current-buffer buf
                ;; Nothing is trimmed yet: the original stays until the
                ;; replacement lands, so a failed retry can't lose it.
                (expect copilot-chat--turns
                        :to-equal '(("q1" . "a1") ("q2" . "a2")))
                (expect (buffer-string) :to-match "a2")
                (expect copilot-chat--retry-pending :to-be-truthy)))
          (kill-buffer buf))))

    (it "trims the replaced exchange once the new answer succeeds"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-ok*")))
        (unwind-protect
            (progn
              (copilot-chat-test--setup-retry buf)
              (with-current-buffer buf
                (goto-char (point-min))
                (search-forward "You:\nq2")
                (set-marker copilot-chat--last-prompt-start
                            (match-beginning 0)))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--send-turn)
              (spy-on 'jsonrpc--async-request-1 :and-return-value (cons nil nil))
              (with-current-buffer buf
                (copilot-chat-retry)
                ;; Simulate the replacement turn completing: a fresh prompt
                ;; was rendered by retry and its answer streamed in.
                (let ((inhibit-read-only t)) (goto-char (point-max)) (insert "a2new\n\n"))
                (setq copilot-chat--turns
                      (append copilot-chat--turns '(("q2" . "a2new"))))
                (copilot-chat--finish-retry t)
                ;; The stale exchange is gone from both the turns and the
                ;; buffer, leaving one clean q2 exchange.
                (expect copilot-chat--turns
                        :to-equal '(("q1" . "a1") ("q2" . "a2new")))
                (expect (buffer-string) :not :to-match "a2\n")
                (expect (buffer-string) :to-match "a2new")
                (expect copilot-chat--retry-pending :to-be nil)))
          (kill-buffer buf))))

    (it "keeps the original exchange when the retry fails"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-fail*")))
        (unwind-protect
            (progn
              (copilot-chat-test--setup-retry buf)
              (with-current-buffer buf
                (goto-char (point-min))
                (search-forward "You:\nq2")
                (set-marker copilot-chat--last-prompt-start
                            (match-beginning 0)))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--send-turn)
              (spy-on 'jsonrpc--async-request-1 :and-return-value (cons nil nil))
              (with-current-buffer buf
                (copilot-chat-retry)
                ;; The replacement fails.
                (copilot-chat--finish-retry nil)
                ;; The original answer is still present, nothing lost.
                (expect copilot-chat--turns
                        :to-equal '(("q1" . "a1") ("q2" . "a2")))
                (expect (buffer-string) :to-match "a2")
                (expect copilot-chat--retry-pending :to-be nil)))
          (kill-buffer buf))))

    (it "retries the last request even when its turn errored"
      ;; Errored turns are not recorded in `copilot-chat--turns', so
      ;; reading the request from there would resend the WRONG (older)
      ;; request; `copilot-chat--last-request' has the real last one.
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-errored*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--current-turn-id "turn-2"
                      copilot-chat--last-request "q2-failed"
                      ;; Only the earlier successful turn is recorded.
                      copilot-chat--turns '(("q1" . "a1")))
                (let ((inhibit-read-only t))
                  (insert "You:\nq1\n\nCopilot:\na1\n\n")
                  (setq copilot-chat--last-prompt-start (copy-marker (point)))
                  (insert "You:\nq2-failed\n\nCopilot:\n[Error]\n\n")))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--send-turn)
              (spy-on 'jsonrpc--async-request-1 :and-return-value (cons nil nil))
              (with-current-buffer buf (copilot-chat-retry))
              ;; Resends the failed request, not the older recorded one.
              (expect 'copilot-chat--send-turn
                      :to-have-been-called-with "q2-failed")
              ;; The recorded turn is not the one being retried, so it is
              ;; not marked for removal.
              (with-current-buffer buf
                (expect (plist-get copilot-chat--retry-pending :recorded)
                        :to-be nil)))
          (kill-buffer buf))))

    (it "never deletes the previous turn when the last one failed early"
      ;; Turn A succeeded; turn B failed before the server named it.  The
      ;; dead turn is B, so A (still a good part of the conversation)
      ;; must survive the retry.
      (let ((buf (get-buffer-create copilot-chat--buffer-name))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--current-turn-id "turn-a"
                      copilot-chat--last-request "qa"
                      copilot-chat--turns '(("qa" . "aa"))))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest args)
                        (push (list method params args) captured)
                        (cons nil nil)))
              (with-current-buffer buf
                (copilot-chat--send-turn "qb"))
              (funcall (plist-get (nth 2 (assq 'conversation/turn captured))
                                  :error-fn)
                       '(:code -32603 :message "boom"))
              (setq captured nil)
              (with-current-buffer buf (copilot-chat-retry))
              (expect (memq 'conversation/turnDelete (mapcar #'car captured))
                      :to-be nil)
              (expect (plist-get (nth 1 (assq 'conversation/turn captured))
                                 :message)
                      :to-equal "qb"))
          (kill-buffer buf))))

    (it "deletes the stopped turn, not the one before it"
      (let ((buf (get-buffer-create copilot-chat--buffer-name))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--current-turn-id "turn-a"
                      copilot-chat--last-request "qa"
                      copilot-chat--turns '(("qa" . "aa"))))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--default-model :and-return-value nil)
              (spy-on 'jsonrpc-notify)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest args)
                        (push (list method params args) captured)
                        (cons 7 nil)))
              (with-current-buffer buf
                (copilot-chat--send-turn "qb")
                (copilot-chat--handle-progress
                 (list :token copilot-chat--work-done-token
                       :value '(:kind "begin" :conversationId "conv-1"
                                      :turnId "turn-b")))
                (copilot-chat-stop))
              (setq captured nil)
              (with-current-buffer buf (copilot-chat-retry))
              (expect (plist-get (nth 1 (assq 'conversation/turnDelete captured))
                                 :turnId)
                      :to-equal "turn-b"))
          (kill-buffer buf))))

    (it "pre-fills the request for editing with a prefix argument"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-edit*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--current-turn-id "turn-1"
                      copilot-chat--last-request "q2"
                      copilot-chat--turns '(("q2" . "a2")))
                (let ((inhibit-read-only t))
                  (insert "You:\nq2\n\nCopilot:\na2\n\n")))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'copilot-chat--send-turn)
              (spy-on 'jsonrpc--async-request-1
                      :and-return-value (cons nil nil))
              (spy-on 'read-string :and-return-value "q2 edited")
              (with-current-buffer buf (copilot-chat-retry t))
              (expect 'read-string
                      :to-have-been-called-with "Copilot Chat (retry): " "q2")
              (expect 'copilot-chat--send-turn
                      :to-have-been-called-with "q2 edited"))
          (kill-buffer buf))))

    (it "refuses to retry while a response is streaming"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-busy*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"
                      copilot-chat--turns '(("q1" . "a1"))
                      copilot-chat--streaming-p t))
              (expect (with-current-buffer buf (copilot-chat-retry))
                      :to-throw 'user-error))
          (kill-buffer buf))))

    (it "refuses to retry with no prior turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-retry-none*")))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--conversation-id "conv-1"))
              (expect (with-current-buffer buf (copilot-chat-retry))
                      :to-throw 'user-error))
          (kill-buffer buf)))))

  (describe "copilot-chat-rate-response"
    (it "sends a positive rating for the current turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-rate-up*"))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--current-turn-id "turn-9"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'message)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest _args)
                        (push (cons method params) captured)
                        (cons nil nil)))
              (with-current-buffer buf (copilot-chat-thumbs-up))
              (let ((r (assq 'conversation/rating captured)))
                (expect r :to-be-truthy)
                (expect (plist-get (cdr r) :turnId) :to-equal "turn-9")
                (expect (plist-get (cdr r) :rating) :to-equal 1)))
          (kill-buffer buf))))

    (it "sends a negative rating for the current turn"
      (let ((buf (get-buffer-create "*copilot-chat-test-rate-down*"))
            (captured nil))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--current-turn-id "turn-9"))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'message)
              (spy-on 'jsonrpc--async-request-1
                      :and-call-fake
                      (lambda (_conn method params &rest _args)
                        (push (cons method params) captured)
                        (cons nil nil)))
              (with-current-buffer buf (copilot-chat-thumbs-down))
              (let ((r (assq 'conversation/rating captured)))
                (expect r :to-be-truthy)
                (expect (plist-get (cdr r) :rating) :to-equal -1)))
          (kill-buffer buf))))

    (it "errors when there is no turn to rate"
      (let ((buf (get-buffer-create "*copilot-chat-test-rate-none*")))
        (unwind-protect
            (progn
              (with-current-buffer buf (copilot-chat-mode))
              (expect (with-current-buffer buf (copilot-chat-thumbs-up))
                      :to-throw 'user-error))
          (kill-buffer buf))))

    (it "errors when the turn was answered by a server that has restarted since"
      (let ((buf (get-buffer-create "*copilot-chat-test-rate-stale*"))
            (copilot--connection 'server-2))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (copilot-chat-mode)
                (setq copilot-chat--current-turn-id "turn-9"
                      copilot-chat--conversation-id "conv-1"
                      copilot-chat--conversation-connection 'server-1))
              (spy-on 'copilot--connection-alivep :and-return-value t)
              (spy-on 'jsonrpc--async-request-1)
              (expect (with-current-buffer buf (copilot-chat-thumbs-up))
                      :to-throw 'user-error)
              (expect 'jsonrpc--async-request-1 :not :to-have-been-called))
          (kill-buffer buf))))))

;;; copilot-chat-test.el ends here
