;;; copilot-test.el --- Tests for copilot.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Buttercup tests for copilot.el.

;;; Code:

(require 'buttercup)
(require 'copilot)
;; `copilot--client-capabilities' reads a chat-side option; load it so the
;; variable is a known special for dynamic let-binding in the specs.
(require 'copilot-chat)
;; Load TRAMP before any spec binds a remote `default-directory'.  Loaded
;; lazily from there, its own `require's search the relative `load-path'
;; entries against the remote directory and recurse.
(require 'tramp)
(require 'tramp-sh)
(require 'tramp-cache)

(defun copilot-test--fake-server (stderr-text)
  "Return a command line for a server that writes STDERR-TEXT and waits."
  (list (expand-file-name invocation-name invocation-directory)
        "-Q" "--batch" "--eval"
        (format "(progn (message %S) (sleep-for 10))" stderr-text)))

(defun copilot-test--stop-connection (conn &optional cleanup)
  "Kill CONN's process, so `jsonrpc-shutdown' won't wait, and shut CONN down.
With CLEANUP, also kill its buffers."
  (delete-process (jsonrpc--process conn))
  (jsonrpc-shutdown conn cleanup))

(defun copilot-test--spawn-process (_class &rest initargs)
  "Stand in for `make-instance' making a jsonrpc connection.
Spawn the server process from INITARGS, as jsonrpc does, and return nil."
  (funcall (plist-get initargs :process))
  nil)

(defun copilot-test--apply-change (text change)
  "Return TEXT with the LSP content CHANGE applied, as a server would.
Positions out of range are clamped, as they are in the server."
  (let ((range (plist-get change :range)))
    (if (not range)
        (plist-get change :text)
      (with-temp-buffer
        (insert text)
        (cl-flet ((offset (pos)
                    (goto-char (point-min))
                    (forward-line (max 0 (plist-get pos :line)))
                    (min (line-end-position)
                         (+ (point) (plist-get pos :character)))))
          (let ((beg (offset (plist-get range :start)))
                (end (offset (plist-get range :end))))
            (delete-region beg end)
            (goto-char beg)
            (insert (plist-get change :text))
            (buffer-string)))))))

(defun copilot-test--server-line (text)
  "Return the line of TEXT at the LSP position of point, cut at point."
  (let* ((pos (copilot--lsp-pos))
         (line (and (>= (plist-get pos :line) 0)
                    (nth (plist-get pos :line) (split-string text "\n")))))
    (and line
         (substring line 0 (min (length line) (plist-get pos :character))))))

(defun copilot-test--open-large-buffer ()
  "Fill the current buffer with 60 lines and open it with point at the end."
  (dotimes (i 60) (insert (format "line_%02d = %d\n" i i)))
  (copilot-mode 1)
  (copilot--ensure-doc-open))

(defun copilot-test--sent-settings (&optional n)
  "Return the settings sent in the Nth spied `jsonrpc-notify' call, or the first."
  (plist-get (nth 2 (spy-calls-args-for 'jsonrpc-notify (or n 0))) :settings))

(defun copilot-test--edit (pos text)
  "Insert TEXT at POS, leaving point after it, and report the change."
  (goto-char pos)
  (insert text)
  (copilot--track-changes-signal copilot--track-changes-id))

(describe "copilot"
  (describe "loading"
    (it "provides the copilot feature"
      (expect (featurep 'copilot) :to-be-truthy))

    (it "provides the copilot-balancer feature"
      (expect (featurep 'copilot-balancer) :to-be-truthy)))

  (describe "no company dependency"
    (it "loads copilot without requiring company-mode"
      (expect (featurep 'copilot) :to-be-truthy)
      ;; copilot.el should not require or reference company-mode
      (expect (featurep 'company) :not :to-be-truthy)))

  (describe "copilot--make-connection"
    (it "falls back to the events buffer initargs older jsonrpc has"
      ;; Every attempt fails here, as each would on a jsonrpc too old
      ;; for its initargs.
      (spy-on 'copilot-server-executable :and-return-value "/bin/true")
      (spy-on 'make-instance :and-call-fake
              (lambda (&rest _) (signal 'invalid-slot-name '(test))))
      (expect (copilot--make-connection) :to-throw 'invalid-slot-name)
      (expect (mapcar (lambda (args) (nth 2 (memq :process args)))
                      (spy-calls-all-args 'make-instance))
              :to-equal '(:events-buffer :events-buffer-config
                          :events-buffer-scrollback-size)))

    (it "spawns the server writing to the stderr buffer jsonrpc reads"
      (spy-on 'copilot--command :and-return-value
              (copilot-test--fake-server "copilot-test-stderr"))
      ;; As left behind by a connection that failed to start.
      (get-buffer-create "*copilot stderr*")
      (let* ((conn (copilot--make-connection))
             (written (lambda ()
                        (with-current-buffer (jsonrpc-stderr-buffer conn)
                          (string-match-p "copilot-test-stderr"
                                          (buffer-string))))))
        (unwind-protect
            (progn
              (with-timeout (5)
                (while (not (funcall written))
                  (accept-process-output nil 0.05)))
              (expect (funcall written) :to-be-truthy))
          (copilot-test--stop-connection conn t))))

    (it "keeps one events buffer across server restarts"
      (spy-on 'copilot--command :and-return-value
              (copilot-test--fake-server "copilot-test-stderr"))
      (let* ((first (copilot--make-connection))
             (events (jsonrpc-events-buffer first)))
        (copilot-test--stop-connection first)
        (let ((second (copilot--make-connection)))
          (unwind-protect
              (progn
                (expect (jsonrpc-events-buffer second) :to-be events)
                (expect (buffer-name events) :to-equal "*copilot events*"))
            (copilot-test--stop-connection second t)))))

    (it "drops the stderr buffer of the server before"
      (spy-on 'copilot--command :and-return-value
              (copilot-test--fake-server "copilot-test-stderr"))
      (let* ((first (copilot--make-connection))
             (stderr (jsonrpc-stderr-buffer first)))
        (copilot-test--stop-connection first)
        (let ((second (copilot--make-connection)))
          (unwind-protect
              (expect (buffer-live-p stderr) :not :to-be-truthy)
            (copilot-test--stop-connection second t))))))

  (describe "copilot-server-executable"
    :var (lookup-dirs)
    (before-each
      (setq lookup-dirs nil)
      ;; Only the installed server under /opt/copilot exists, and only
      ;; when searched for from a local directory.
      (spy-on 'executable-find :and-call-fake
              (lambda (command &optional _remote)
                (push default-directory lookup-dirs)
                (when (and (not (file-remote-p default-directory))
                           (string-prefix-p "/opt/copilot/" command))
                  command))))

    (it "finds the installed server from a buffer visiting a remote file"
      (let ((system-type 'gnu/linux)
            (default-directory "/ssh:example.com:/home/me/")
            (copilot-server-executable "copilot-language-server")
            (copilot-install-dir "/opt/copilot"))
        (expect (copilot-server-executable)
                :to-equal "/opt/copilot/bin/copilot-language-server")
        (expect (seq-some #'file-remote-p lookup-dirs) :not :to-be-truthy)))

    (it "names the expected path when the server is missing"
      (let ((system-type 'gnu/linux)
            (copilot-server-executable "copilot-language-server")
            (copilot-install-dir "/nonexistent/copilot"))
        (expect (copilot-server-executable)
                :to-throw 'error
                '("The package @github/copilot-language-server is not installed.  Unable to find /nonexistent/copilot/bin/copilot-language-server")))))

  (describe "copilot-install-server"
    (it "runs npm locally from a buffer visiting a remote file"
      (let ((default-directory "/ssh:example.com:/home/me/")
            (copilot-install-dir "/opt/copilot")
            (install-dir nil))
        (spy-on 'executable-find :and-call-fake
                (lambda (command &optional _remote)
                  (unless (file-remote-p default-directory)
                    (concat "/usr/bin/" command))))
        (spy-on 'make-directory)
        (spy-on 'copilot-async-start-process :and-call-fake
                (lambda (&rest _)
                  (setq install-dir default-directory)))
        (copilot-install-server)
        (expect (spy-calls-args-for 'copilot-async-start-process 0)
                :to-contain "/usr/bin/npm")
        (expect (file-remote-p install-dir) :not :to-be-truthy))))

  (describe "copilot-node-executable"
    :var (path-at-spawn node-dir)
    (before-each
      (setq path-at-spawn nil
            ;; Windows puts a drive letter in front.
            node-dir (file-name-directory
                      (expand-file-name "/opt/node22/bin/node"))))

    (it "puts the configured Node first on PATH for the server"
      (let ((copilot-node-executable "/opt/node22/bin/node"))
        (spy-on 'copilot--command :and-return-value '("true"))
        (spy-on 'make-process :and-call-fake
                (lambda (&rest _) (setq path-at-spawn (getenv "PATH"))))
        (spy-on 'make-instance :and-call-fake #'copilot-test--spawn-process)
        (copilot--make-connection)
        (expect path-at-spawn :to-match (concat "\\`" (regexp-quote node-dir)))))

    (it "runs the npm next to the configured Node when installing"
      (let ((copilot-node-executable "/opt/node22/bin/node")
            (copilot-install-dir "/opt/copilot"))
        (spy-on 'executable-find :and-call-fake
                (lambda (command &optional _remote)
                  (concat (car exec-path) command)))
        (spy-on 'make-directory)
        (spy-on 'copilot-async-start-process :and-call-fake
                (lambda (&rest _)
                  (setq path-at-spawn (getenv "PATH"))))
        (copilot-install-server)
        (expect (spy-calls-args-for 'copilot-async-start-process 0)
                :to-contain (concat node-dir "npm"))
        (expect path-at-spawn :to-match (concat "\\`" (regexp-quote node-dir)))))

    (it "looks up a bare node name on exec-path"
      (let ((copilot-node-executable "node")
            (default-directory "/tmp/project/"))
        (spy-on 'executable-find :and-call-fake
                (lambda (command &optional _remote)
                  (when (equal command "node") "/usr/local/bin/node")))
        (expect (copilot--node-directory) :to-equal "/usr/local/bin/")))

    (it "leaves PATH alone when unset"
      (let ((copilot-node-executable nil)
            (path (getenv "PATH")))
        (spy-on 'copilot--command :and-return-value '("true"))
        (spy-on 'make-process :and-call-fake
                (lambda (&rest _) (setq path-at-spawn (getenv "PATH"))))
        (spy-on 'make-instance :and-call-fake #'copilot-test--spawn-process)
        (copilot--make-connection)
        (expect path-at-spawn :to-equal path))))

  (describe "copilot-server-environment"
    :var (env-at-spawn)
    (before-each
      (setq env-at-spawn nil)
      (spy-on 'copilot--command :and-return-value '("true"))
      (spy-on 'make-process :and-call-fake
              (lambda (&rest _) (setq env-at-spawn process-environment)))
      (spy-on 'make-instance :and-call-fake #'copilot-test--spawn-process))

    (it "starts the server with its variables, ahead of the inherited ones"
      (let ((process-environment (cons "XDG_CONFIG_HOME=/home/me/.config"
                                       process-environment))
            (copilot-server-environment
             '("XDG_CONFIG_HOME=/home/me/.config/copilot-work")))
        (copilot--make-connection)
        (let ((process-environment env-at-spawn))
          (expect (getenv "XDG_CONFIG_HOME")
                  :to-equal "/home/me/.config/copilot-work"))
        (expect (getenv "XDG_CONFIG_HOME") :to-equal "/home/me/.config")))

    (it "keeps copilot-node-executable in front of its PATH"
      (let* ((node-dir (file-name-directory
                        (expand-file-name "/opt/node22/bin/node")))
             (copilot-node-executable "/opt/node22/bin/node")
             (copilot-server-environment '("PATH=/opt/tools/bin")))
        (copilot--make-connection)
        (let ((process-environment env-at-spawn))
          (expect (getenv "PATH")
                  :to-equal (concat node-dir path-separator "/opt/tools/bin"))))))

  (describe "copilot--connection-alivep"
    (it "is nil when there is no connection"
      (let ((copilot--connection nil))
        (expect (copilot--connection-alivep) :to-be nil)))

    (it "is nil once the server has exited, even cleanly"
      (let ((copilot--connection 'conn))
        (spy-on 'jsonrpc--process :and-return-value 'proc)
        (spy-on 'process-live-p :and-return-value nil)
        (spy-on 'process-exit-status :and-return-value 0)
        (expect (copilot--connection-alivep) :to-be nil)))

    (it "is non-nil while the server runs"
      (let ((copilot--connection 'conn))
        (spy-on 'jsonrpc--process :and-return-value 'proc)
        (spy-on 'process-live-p :and-return-value t)
        (expect (copilot--connection-alivep) :to-be-truthy))))

  (describe "copilot--request"
    (it "sends empty object when params is nil"
      (let ((sent-params nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-request :and-call-fake
                (lambda (_conn _method params)
                  (setq sent-params params)
                  nil))
        (copilot--request 'signInInitiate nil)
        ;; params should be a hash table (serializes to {}), not nil
        (expect (hash-table-p sent-params) :to-be-truthy))))

  (describe "copilot--async-request"
    (it "uses a default error-fn that logs via copilot--log"
      (let ((captured-error-fn nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-error-fn (plist-get args :error-fn))
                  (list 1)))
        (copilot--async-request 'textDocument/inlineCompletion
                                '(:textDocument (:uri "file:///test")))
        (expect captured-error-fn :to-be-truthy)
        ;; Call the error-fn and verify it logs
        (spy-on 'copilot--log)
        (funcall captured-error-fn '(:code -32600 :message "cancelled"))
        (expect 'copilot--log :to-have-been-called)
        (let ((args (spy-calls-args-for 'copilot--log 0)))
          (expect (car args) :to-equal 'error)
          (expect (apply #'format (cdr args)) :to-match "textDocument/inlineCompletion"))))

    (it "uses caller-provided error-fn when supplied"
      (let ((captured-error-fn nil)
            (custom-called nil))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc--async-request-1 :and-call-fake
                (lambda (_conn _method _params &rest args)
                  (setq captured-error-fn (plist-get args :error-fn))
                  (list 1)))
        (copilot--async-request 'test/method '(:foo "bar")
                                :error-fn (lambda (_err)
                                            (setq custom-called t)))
        (expect captured-error-fn :to-be-truthy)
        (funcall captured-error-fn '(:code -1 :message "test"))
        (expect custom-called :to-be-truthy))))

  (describe "copilot-login"
    (defun copilot-test--login-with-confirm-error (confirm-message)
      "Drive `copilot-login' so signInConfirm fails with CONFIRM-MESSAGE.
Return the resulting `user-error' message string."
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'read-from-minibuffer :and-return-value "")
      (spy-on 'browse-url)
      (spy-on 'gui-set-selection)
      (spy-on 'copilot--log)
      (spy-on 'jsonrpc-request :and-call-fake
              (lambda (_conn method &rest _)
                (pcase method
                  ('signInInitiate
                   (list :status "NotSignedIn" :userCode "ABCD-1234"
                         :verificationUri "https://github.com/login/device"))
                  ('signInConfirm
                   (signal 'jsonrpc-error
                           (list "err" '(jsonrpc-error-code . -32000)
                                 (cons 'jsonrpc-error-message confirm-message))))
                  (_ nil))))
      (condition-case err
          (progn (copilot-login) nil)
        (user-error (error-message-string err))))

    (it "gives a proxy/TLS hint when authentication times out"
      (expect (copilot-test--login-with-confirm-error "Timed out")
              :to-match "proxy or a TLS-inspecting"))

    (it "gives the hint for jsonrpc 1.0.31's longer timeout message"
      (expect (copilot-test--login-with-confirm-error
               "Timed out after 30 seconds")
              :to-match "proxy or a TLS-inspecting"))

    (it "reports other authentication errors verbatim"
      (expect (copilot-test--login-with-confirm-error "Device code expired")
              :to-match "Authentication failure: Device code expired"))

    (it "aborts early when the device code comes back empty"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'read-from-minibuffer :and-return-value "")
      (spy-on 'gui-set-selection)
      (spy-on 'browse-url)
      (spy-on 'copilot--log)
      (spy-on 'jsonrpc-request :and-call-fake
              (lambda (_conn method &rest _)
                (pcase method
                  ('signInInitiate
                   (list :status "PromptUserDeviceFlow" :userCode ""
                         :verificationUri "https://github.com/login/device"))
                  ;; The guard must fire before signInConfirm is sent.
                  (_ (error "signInConfirm should not be reached")))))
      (let ((msg (condition-case err
                     (progn (copilot-login) nil)
                   (user-error (error-message-string err)))))
        (expect msg :to-match "could not get a device code"))))

  ;;
  ;; Utility functions
  ;;

  (describe "copilot--mode-symbol"
    (it "strips -mode suffix"
      (expect (copilot--mode-symbol "python-mode") :to-equal "python"))

    (it "strips -ts-mode suffix"
      (expect (copilot--mode-symbol "python-ts-mode") :to-equal "python"))

    (it "strips -ts-mode before -mode"
      (expect (copilot--mode-symbol "rust-ts-mode") :to-equal "rust"))

    (it "handles modes without -mode suffix"
      (expect (copilot--mode-symbol "fundamental") :to-equal "fundamental")))

  (describe "copilot--string-common-prefix"
    (it "finds common prefix of two strings"
      (expect (copilot--string-common-prefix "hello" "help") :to-equal "hel"))

    (it "returns empty string when no common prefix"
      (expect (copilot--string-common-prefix "abc" "xyz") :to-equal ""))

    (it "returns the shorter string when it is a prefix"
      (expect (copilot--string-common-prefix "he" "hello") :to-equal "he"))

    (it "handles identical strings"
      (expect (copilot--string-common-prefix "same" "same") :to-equal "same"))

    (it "handles empty strings"
      (expect (copilot--string-common-prefix "" "hello") :to-equal "")
      (expect (copilot--string-common-prefix "hello" "") :to-equal "")))

  (describe "copilot--get-uri"
    (it "returns buffer URI for non-file buffers"
      (with-temp-buffer
        (rename-buffer "test-buffer" t)
        (let ((uri (copilot--get-uri)))
          (expect uri :to-match "^file:///buffer/"))))

    (it "escapes a # or ? in a buffer name"
      (with-temp-buffer
        (rename-buffer "notes #1?" t)
        (let ((uri (copilot--get-uri)))
          (expect (string-match-p "[#?]" uri) :not :to-be-truthy)
          (expect (copilot--uri-to-path uri)
                  :to-equal (concat "/buffer/" (buffer-name))))))

    (it "returns file URI for file-visiting buffers"
      (let ((temp-file (make-temp-file "copilot-test")))
        (unwind-protect
            (with-current-buffer (find-file-noselect temp-file)
              (let ((uri (copilot--get-uri)))
                (expect uri :to-match "^file://"))
              (kill-buffer))
          (delete-file temp-file)))))

  (describe "copilot--get-relative-path"
    (it "returns empty string for non-file buffers"
      (with-temp-buffer
        (expect (copilot--get-relative-path) :to-equal ""))))

  (describe "copilot--get-language-id"
    (it "returns language ID for known major modes"
      (with-temp-buffer
        (emacs-lisp-mode)
        (expect (copilot--get-language-id) :to-equal "emacs-lisp")))

    (it "maps mode names through copilot-major-mode-alist"
      (with-temp-buffer
        (text-mode)
        (expect (copilot--get-language-id) :to-equal "plaintext"))
      (with-temp-buffer
        (js-mode)
        (expect (copilot--get-language-id) :to-equal "javascript"))
      (with-temp-buffer
        (c++-mode)
        (expect (copilot--get-language-id) :to-equal "cpp"))
      (with-temp-buffer
        (setq major-mode 'sh-mode)
        (expect (copilot--get-language-id) :to-equal "shellscript")))

    (it "maps tree-sitter modes like their classic counterparts"
      (with-temp-buffer
        (setq major-mode 'js-ts-mode)
        (expect (copilot--get-language-id) :to-equal "javascript")))

    (it "honors user additions to copilot-major-mode-alist"
      (with-temp-buffer
        (setq major-mode 'my-lang-mode)
        (let ((copilot-major-mode-alist '(("my-lang" . "mylang"))))
          (expect (copilot--get-language-id) :to-equal "mylang"))))

    (it "infers language from mode name for unknown modes"
      (with-temp-buffer
        (setq major-mode 'frobnicate-mode)
        (expect (copilot--get-language-id) :to-equal "frobnicate"))))

  (describe "copilot--infer-indentation-offset"
    (it "returns mode-specific offset for emacs-lisp-mode"
      (with-temp-buffer
        (emacs-lisp-mode)
        (let ((lisp-indent-offset 2))
          (expect (copilot--infer-indentation-offset) :to-equal 2))))

    (it "falls back to tab-width for unknown modes"
      (with-temp-buffer
        (fundamental-mode)
        (let ((copilot-indent-offset-warning-disable t)
              (tab-width 4))
          (expect (copilot--infer-indentation-offset) :to-equal 4))))

    (it "respects buffer-local tab-width as fallback"
      (with-temp-buffer
        (fundamental-mode)
        (let ((copilot-indent-offset-warning-disable t)
              (tab-width 8))
          (expect (copilot--infer-indentation-offset) :to-equal 8))))

    (it "finds the offset of modes recent editorconfig no longer lists"
      (spy-on 'display-warning)
      (with-temp-buffer
        (c-mode)
        (setq-local c-basic-offset 3)
        (expect (copilot--infer-indentation-offset) :to-equal 3))
      (with-temp-buffer
        (js-mode)
        (setq-local js-indent-level 2)
        (expect (copilot--infer-indentation-offset) :to-equal 2))
      (expect 'display-warning :not :to-have-been-called))

    (it "reads the variables a mode names in editorconfig-indent-size-vars"
      (with-temp-buffer
        (setq major-mode 'frobnicate-mode)
        (setq-local standard-indent 6)
        (setq-local editorconfig-indent-size-vars '(standard-indent))
        (expect (copilot--infer-indentation-offset) :to-equal 6))))

  ;;
  ;; copilot--get-source
  ;;

  (describe "copilot--get-source"
    (it "returns buffer contents"
      (with-temp-buffer
        (insert "hello world")
        (expect (copilot--get-source) :to-equal "hello world")))

    (it "returns the whole buffer past `copilot-max-char'"
      (with-temp-buffer
        (let ((copilot-max-char 10))
          (insert (make-string 50 ?x))
          (expect (length (copilot--get-source)) :to-equal 50))))

    (it "returns the whole buffer when it's narrowed"
      (with-temp-buffer
        (insert "hello world")
        (narrow-to-region 1 6)
        (expect (copilot--get-source) :to-equal "hello world"))))

  ;;
  ;; Overlay management
  ;;

  (describe "copilot--overlay-visible"
    (it "returns nil when no overlay exists"
      (with-temp-buffer
        (setq-local copilot--overlay nil)
        (expect (copilot--overlay-visible) :not :to-be-truthy)))

    (it "returns nil for a deleted overlay"
      (with-temp-buffer
        (insert "test")
        (let ((ov (make-overlay 1 2)))
          (setq-local copilot--overlay ov)
          (delete-overlay ov)
          (expect (copilot--overlay-visible) :not :to-be-truthy)))))

  (describe "copilot-clear-overlay"
    (it "does nothing when overlay is not visible"
      (with-temp-buffer
        (setq-local copilot--overlay nil)
        ;; Should not error
        (copilot-clear-overlay))))

  (describe "copilot--get-overlay"
    (it "creates an overlay if none exists"
      (with-temp-buffer
        (insert "test")
        (setq-local copilot--overlay nil)
        (let ((ov (copilot--get-overlay)))
          (expect (overlayp ov) :to-be-truthy))))

    (it "returns existing overlay"
      (with-temp-buffer
        (insert "test")
        (let ((ov1 (copilot--get-overlay))
              (ov2 (copilot--get-overlay)))
          (expect ov1 :to-equal ov2))))

    (it "sets priority on the overlay"
      (with-temp-buffer
        (insert "test")
        (setq-local copilot--overlay nil)
        (let ((ov (copilot--get-overlay)))
          (expect (overlay-get ov 'priority) :to-equal 100)))))

  ;;
  ;; Global mode buffer filtering
  ;;

  (describe "copilot-turn-on-unless-buffer-read-only"
    (it "enables copilot-mode in writable buffers"
      (let ((buf (get-buffer-create "*writable-test*")))
        (unwind-protect
            (with-current-buffer buf
              (spy-on 'copilot--on-doc-focus)
              (spy-on 'copilot--on-doc-close)
              (copilot-turn-on-unless-buffer-read-only)
              (expect copilot-mode :to-be-truthy)
              (copilot-mode -1))
          (kill-buffer buf))))

    (it "does not enable copilot-mode in read-only buffers"
      (with-temp-buffer
        (setq buffer-read-only t)
        (copilot-turn-on-unless-buffer-read-only)
        (expect copilot-mode :not :to-be-truthy)))

    (it "does not enable copilot-mode in buffers over `copilot-max-char'"
      (let ((buf (get-buffer-create "*large-test*"))
            (copilot-max-char 100))
        (unwind-protect
            (with-current-buffer buf
              (insert (make-string 200 ?x))
              (copilot-turn-on-unless-buffer-read-only)
              (expect copilot-mode :not :to-be-truthy))
          (kill-buffer buf))))

    (it "has no size limit when `copilot-max-char' is -1"
      (let ((buf (get-buffer-create "*large-test*"))
            (copilot-max-char -1))
        (unwind-protect
            (with-current-buffer buf
              (spy-on 'copilot--on-doc-focus)
              (spy-on 'copilot--on-doc-close)
              (insert (make-string 200 ?x))
              (copilot-turn-on-unless-buffer-read-only)
              (expect copilot-mode :to-be-truthy)
              (copilot-mode -1))
          (kill-buffer buf))))

    (it "does not enable copilot-mode in internal buffers"
      (let ((buf (get-buffer-create " *internal-test*")))
        (unwind-protect
            (with-current-buffer buf
              (spy-on 'copilot--on-doc-focus)
              (spy-on 'copilot--on-doc-close)
              (copilot-turn-on-unless-buffer-read-only)
              (expect copilot-mode :not :to-be-truthy))
          (kill-buffer buf))))

    (it "enables copilot-mode in normal named buffers"
      (let ((buf (get-buffer-create "*scratch-test*")))
        (unwind-protect
            (with-current-buffer buf
              (spy-on 'copilot--on-doc-focus)
              (spy-on 'copilot--on-doc-close)
              (copilot-turn-on-unless-buffer-read-only)
              (expect copilot-mode :to-be-truthy)
              (copilot-mode -1))
          (kill-buffer buf))))

    (it "does not enable copilot-mode in Copilot's own buffers"
      (spy-on 'copilot--on-doc-focus)
      (spy-on 'copilot--on-doc-close)
      (dolist (name '("*copilot-panel*" "*copilot-language-server-log*"))
        (let ((buf (get-buffer-create name)))
          (unwind-protect
              (with-current-buffer buf
                (copilot-turn-on-unless-buffer-read-only)
                (expect copilot-mode :not :to-be-truthy))
            (kill-buffer buf)))))

    (it "keeps the global mode out of the stderr buffer jsonrpc sets up"
      ;; jsonrpc runs `fundamental-mode' there while the connection is
      ;; being made, before `copilot--connection' is set; opening that
      ;; buffer would start the server again, recursively.
      (spy-on 'copilot--on-doc-focus)
      (spy-on 'copilot--on-doc-close)
      (let ((buf (get-buffer-create "*copilot stderr*")))
        (unwind-protect
            (progn
              (global-copilot-mode 1)
              (with-current-buffer buf
                (fundamental-mode)
                (expect copilot-mode :not :to-be-truthy)))
          (global-copilot-mode -1)
          (kill-buffer buf)))))

  ;;
  ;; Minor mode
  ;;

  (describe "copilot-mode"
    (it "can be enabled and disabled"
      (with-temp-buffer
        ;; Prevent actual server connection and notifications
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (copilot-mode 1)
        (expect copilot-mode :to-be-truthy)
        (copilot-mode -1)
        (expect copilot-mode :not :to-be-truthy)))

    (it "sets up hooks when enabled"
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (copilot-mode 1)
        (expect (memq #'copilot--post-command post-command-hook) :to-be-truthy)
        (expect (memq #'copilot--pre-command pre-command-hook) :to-be-truthy)
        (copilot-mode -1)))

    (it "removes hooks when disabled"
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (copilot-mode 1)
        (copilot-mode -1)
        (expect (memq #'copilot--post-command post-command-hook) :not :to-be-truthy)
        (expect (memq #'copilot--pre-command pre-command-hook) :not :to-be-truthy)))

    (it "does not open a buffer that isn't shown in the selected window"
      (with-temp-buffer
        (let ((copilot--connection nil)
              (copilot--opened-buffers nil))
          (spy-on 'copilot--start-server)
          (spy-on 'jsonrpc-notify)
          (copilot-mode 1)
          (expect 'copilot--start-server :not :to-have-been-called)
          (expect 'jsonrpc-notify :not :to-have-been-called)
          (expect copilot--opened-buffers :to-be nil)
          (copilot-mode -1))))

    (it "opens the buffer shown in the selected window"
      (with-temp-buffer
        (let ((copilot--opened-buffers nil))
          (spy-on 'copilot--ensure-doc-open)
          (save-window-excursion
            (set-window-buffer (selected-window) (current-buffer))
            (copilot-mode 1))
          (expect 'copilot--ensure-doc-open :to-have-been-called)
          (copilot-mode -1))))

    (it "reopens the buffer as a new document when the major mode changes"
      (with-temp-buffer
        (let ((copilot--opened-buffers nil)
              (copilot--workspace-folders nil)
              (copilot--connection t))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (save-window-excursion
            (set-window-buffer (selected-window) (current-buffer))
            (emacs-lisp-mode)
            (copilot-mode 1)
            (insert "(+ 1 2)")
            ;; What a mode hook or `global-copilot-mode' does afterwards.
            (let ((text-mode-hook (list #'copilot-mode)))
              (text-mode)))
          (let ((calls (spy-calls-all-args 'jsonrpc-notify)))
            (expect (mapcar #'cadr calls)
                    :to-equal '(textDocument/didOpen textDocument/didClose
                                textDocument/didOpen))
            (expect (plist-get (plist-get (nth 2 (nth 2 calls)) :textDocument)
                               :languageId)
                    :to-equal (copilot--get-language-id))
            (expect (plist-get (plist-get (nth 2 (nth 2 calls)) :textDocument)
                               :text)
                    :to-equal "(+ 1 2)"))
          (expect copilot--track-changes-id :to-be-truthy)
          (copilot-mode -1))))

    (it "removes a shown completion when the major mode changes"
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (insert "foo")
        (copilot-mode 1)
        (copilot--display-overlay-completion "bar" nil "bar" (point) (point))
        (expect (copilot--overlay-visible) :to-be-truthy)
        (fundamental-mode)
        (expect (overlays-in (point-min) (point-max)) :to-be nil)))

    (it "gives a cloned indirect buffer its own change tracker"
      (assume (>= emacs-major-version 29)
              "`make-indirect-buffer' runs `clone-indirect-buffer-hook' since Emacs 29")
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (copilot-mode 1)
        (let* ((base-id copilot--track-changes-id)
               (clone (make-indirect-buffer (current-buffer)
                                            (generate-new-buffer-name "clone")
                                            t)))
          (unwind-protect
              (with-current-buffer clone
                (expect copilot--track-changes-id :to-be-truthy)
                (expect copilot--track-changes-id :not :to-be base-id))
            (kill-buffer clone))
          (expect copilot--track-changes-id :to-be base-id))
        (copilot-mode -1)))

    (it "keeps tracking a buffer whose clone was edited"
      (assume (>= emacs-major-version 29)
              "`make-indirect-buffer' runs `clone-indirect-buffer-hook' since Emacs 29")
      ;; A clone that shares the tracker of its base leaves the tracker
      ;; pointing at a state the base buffer never reached, and the next
      ;; fetch in the base fails an assertion of `track-changes'.
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (insert (make-string 1000 ?a))
        (copilot-mode 1)
        (let ((base-id copilot--track-changes-id)
              (clone (make-indirect-buffer (current-buffer)
                                           (generate-new-buffer-name "clone")
                                           t))
              (changes nil))
          (goto-char 100)
          (delete-char 4)
          (insert "bbbb")
          (unwind-protect
              (with-current-buffer clone
                (goto-char 90)
                (delete-char 20)
                (insert (make-string 20 ?c))
                (track-changes-fetch copilot--track-changes-id #'ignore))
            (kill-buffer clone))
          (goto-char 80)
          (delete-char 40)
          (expect (track-changes-fetch
                   base-id
                   (lambda (beg end before)
                     (push (list beg end before) changes)))
                  :not :to-throw)
          (expect (length changes) :to-equal 1))
        (copilot-mode -1))))

  (describe "copilot--start-server"
    (it "refuses to start another server while connecting"
      ;; E.g. a hook run while jsonrpc sets up the connection that asks
      ;; for the server before `copilot--connection' is set.
      (let ((copilot--connection nil)
            (attempts 0))
        (spy-on 'copilot-server-executable
                :and-return-value (expand-file-name invocation-name
                                                    invocation-directory))
        (spy-on 'copilot-installed-version)
        (spy-on 'copilot--make-connection :and-call-fake
                (lambda ()
                  (cl-incf attempts)
                  (copilot--start-server)))
        (expect (copilot--start-server) :to-throw 'error)
        (expect attempts :to-equal 1))))

  (describe "server restart after a crash"
    :var (alive)
    (before-each
      (setq alive nil)
      (spy-on 'copilot--connection-alivep :and-call-fake (lambda () alive))
      (spy-on 'copilot-server-executable
              :and-return-value (expand-file-name invocation-name
                                                  invocation-directory))
      (spy-on 'copilot-installed-version)
      (spy-on 'copilot--make-connection :and-call-fake
              (lambda () (setq alive t) 'new-conn))
      (spy-on 'jsonrpc-request)
      (spy-on 'jsonrpc-notify))

    (it "re-opens a buffer the dead server had open"
      (with-temp-buffer
        (let ((copilot--connection 'dead-conn)
              (copilot--opened-buffers (list (current-buffer)))
              (copilot--workspace-folders nil))
          (copilot--ensure-doc-open)
          (expect 'copilot--make-connection :to-have-been-called)
          (expect (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify))
                  :to-contain 'textDocument/didOpen)
          (expect copilot--opened-buffers :to-equal (list (current-buffer))))))

    (it "sends no didChange for it to the new server"
      (with-temp-buffer
        (let ((copilot--connection 'dead-conn)
              (copilot--opened-buffers (list (current-buffer)))
              (tracker (track-changes-register #'ignore)))
          (insert "x")
          (copilot--track-changes-signal tracker)
          (expect (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify))
                  :not :to-contain 'textDocument/didChange))))

    (it "re-opens it on focus instead of focusing a document the server lacks"
      (with-temp-buffer
        (let ((copilot--connection 'dead-conn)
              (copilot--opened-buffers (list (current-buffer)))
              (copilot--workspace-folders nil)
              (copilot-mode t))
          (copilot--on-doc-focus (selected-window))
          (expect (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify))
                  :to-equal '(initialized workspace/didChangeConfiguration
                              textDocument/didOpen)))))

    (it "runs the start hook once the new server is initialized"
      (let* ((copilot--connection 'dead-conn)
             (notified-before-hook nil)
             (copilot--server-started-hook
              (list (lambda ()
                      (setq notified-before-hook
                            (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify)))))))
        (copilot--start-server)
        (expect notified-before-hook :to-contain 'initialized)))

    (it "goes on after a start hook fails"
      (let ((copilot--connection 'dead-conn)
            (copilot--server-started-hook (list (lambda () (error "Boom"))))
            ;; Buttercup sets it, and errors aren't demoted while it's on.
            (debug-on-error nil))
        (expect (copilot--start-server) :not :to-throw)))

    (it "drops the progress the dead server was reporting"
      (let ((copilot--connection 'dead-conn)
            (copilot--progress-sessions (make-hash-table :test 'equal)))
        (puthash "tok" '(:title "Indexing" :percentage 42)
                 copilot--progress-sessions)
        (copilot--start-server)
        (expect (copilot--progress-lighter) :to-be nil))))

  (describe "copilot--track-changes-signal"
    (it "sends no didChange for a buffer the server hasn't opened"
      (with-temp-buffer
        (let ((copilot--opened-buffers nil)
              (tracker (track-changes-register #'ignore)))
          (spy-on 'copilot--start-server)
          (spy-on 'jsonrpc-notify)
          (insert "x")
          (copilot--track-changes-signal tracker)
          (expect 'copilot--start-server :not :to-have-been-called)
          (expect 'jsonrpc-notify :not :to-have-been-called)
          ;; Still counted, so idle completion sees the buffer changed.
          (expect copilot--doc-version :to-equal 1))))

    (it "sends didChange for an opened buffer"
      (with-temp-buffer
        (setq copilot--doc-uri (copilot--get-uri))
        (let ((copilot--opened-buffers (list (current-buffer)))
              (copilot--connection t)
              (tracker (track-changes-register #'ignore)))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (insert "x")
          (copilot--track-changes-signal tracker)
          (expect (nth 1 (spy-calls-args-for 'jsonrpc-notify 0))
                  :to-be 'textDocument/didChange)))))

  ;;
  ;; Document open/close
  ;;

  (describe "copilot--on-doc-close"
    (it "does not start the server when connection is not alive"
      (with-temp-buffer
        (add-to-list 'copilot--opened-buffers (current-buffer))
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (spy-on 'jsonrpc-notify)
        (copilot--on-doc-close)
        ;; Should not send notification when server is not alive
        (expect 'jsonrpc-notify :not :to-have-been-called)
        ;; But should still clean up opened-buffers
        (expect (seq-contains-p copilot--opened-buffers (current-buffer))
                :not :to-be-truthy)))

    (it "sends notification when connection is alive"
      (with-temp-buffer
        (add-to-list 'copilot--opened-buffers (current-buffer))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-notify)
        (let ((copilot--connection t))
          (copilot--on-doc-close)
          ;; Should send didClose notification
          (expect 'jsonrpc-notify :to-have-been-called)
          ;; And clean up opened-buffers
          (expect (seq-contains-p copilot--opened-buffers (current-buffer))
                  :not :to-be-truthy)))))

  (describe "copilot--track-changes-signal"
    (before-each
      (spy-on 'copilot--on-doc-focus)
      (spy-on 'copilot--on-doc-close)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify))

    (it "sends an edit as an incremental change"
      (with-temp-buffer
        (insert "hello world")
        (copilot-mode 1)
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot--workspace-folders nil))
          (copilot--ensure-doc-open)
          (spy-calls-reset 'jsonrpc-notify)
          (goto-char 6)
          (insert ",")
          (copilot--track-changes-signal copilot--track-changes-id))
        (let ((params (nth 2 (spy-calls-args-for 'jsonrpc-notify 0))))
          (expect (aref (plist-get params :contentChanges) 0)
                  :to-equal '(:range (:start (:line 0 :character 5)
                                      :end (:line 0 :character 5))
                              :text ",")))
        (copilot-mode -1)))

    (it "doesn't send again an edit the didOpen carried"
      (with-temp-buffer
        (copilot-mode 1)
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot--workspace-folders nil))
          ;; track-changes reports it from a timer, after the didOpen.
          (insert "hello")
          (copilot--ensure-doc-open)
          (copilot--track-changes-signal copilot--track-changes-id))
        (expect (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify))
                :not :to-contain 'textDocument/didChange)
        (copilot-mode -1)))

    (it "resends the whole text once track-changes loses track of the buffer"
      (with-temp-buffer
        (insert "hello world")
        (copilot-mode 1)
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot--workspace-folders nil)
              (track-changes-record-errors nil)
              (inhibit-message t))
          (copilot--ensure-doc-open)
          (spy-calls-reset 'jsonrpc-notify)
          (goto-char (point-max))
          ;; An edit the change hooks never see, like one made through an
          ;; indirect buffer, leaves track-changes out of sync.
          (let ((inhibit-modification-hooks t))
            (insert "!"))
          (copilot--track-changes-signal copilot--track-changes-id))
        (expect 'jsonrpc-notify :to-have-been-called-times 1)
        (let ((args (spy-calls-args-for 'jsonrpc-notify 0)))
          (expect (nth 1 args) :to-equal 'textDocument/didChange)
          (expect (aref (plist-get (nth 2 args) :contentChanges) 0)
                  :to-equal '(:text "hello world!")))
        (copilot-mode -1)))

    (describe "in a large buffer"
      :var (server-text last-change)
      ;; The specs apply what the server is sent and compare its copy
      ;; with the buffer.  They set `copilot-max-char' low to show that
      ;; it no longer cuts the buffer.
      (before-each
        (setq server-text nil last-change nil)
        (spy-on 'jsonrpc-notify :and-call-fake
                (lambda (_conn method params)
                  (pcase method
                    ('textDocument/didOpen
                     (setq server-text (plist-get (plist-get params :textDocument)
                                                  :text)))
                    ('textDocument/didChange
                     (seq-doseq (change (plist-get params :contentChanges))
                       (setq last-change change
                             server-text (copilot-test--apply-change
                                          server-text change))))))))

      (it "keeps the server's copy in step with edits all over the buffer"
        (with-temp-buffer
          (let ((copilot-max-char 200)
                (copilot--connection t)
                (copilot--opened-buffers nil)
                (copilot--workspace-folders nil))
            (copilot-test--open-large-buffer)
            (dolist (pos (list (point-max) (point-min) (point-max)
                               (progn (goto-char (point-min))
                                      (forward-line 30)
                                      (point))))
              (copilot-test--edit pos "x")
              (expect (copilot-test--server-line server-text)
                      :to-equal (buffer-substring-no-properties
                                 (line-beginning-position) (point))))
            (copilot-mode -1))))

      (it "sends edits as incremental changes"
        (with-temp-buffer
          (let ((copilot-max-char 200)
                (copilot--connection t)
                (copilot--opened-buffers nil)
                (copilot--workspace-folders nil))
            (copilot-test--open-large-buffer)
            (copilot-test--edit (1- (point-max)) "x")
            (expect (plist-get last-change :range) :to-be-truthy)
            (copilot-mode -1))))

      (it "places a request anywhere in the buffer"
        (with-temp-buffer
          (let ((copilot-max-char 200)
                (copilot--connection t)
                (copilot--opened-buffers nil)
                (copilot--workspace-folders nil))
            (copilot-test--open-large-buffer)
            (goto-char (point-min))
            (forward-line 2)
            (end-of-line)
            (expect (copilot-test--server-line server-text)
                    :to-equal "line_02 = 2")
            (copilot-mode -1))))))

  ;;
  ;; Predicates
  ;;

  (describe "copilot--satisfy-trigger-predicates"
    (it "returns t when all enable predicates return t and no disable predicates"
      (let ((copilot-enable-predicates (list (lambda () t)))
            (copilot-disable-predicates nil))
        (expect (copilot--satisfy-trigger-predicates) :to-be-truthy)))

    (it "returns nil when an enable predicate returns nil"
      (let ((copilot-enable-predicates (list (lambda () nil)))
            (copilot-disable-predicates nil))
        (expect (copilot--satisfy-trigger-predicates) :not :to-be-truthy)))

    (it "returns nil when a disable predicate returns t"
      (let ((copilot-enable-predicates (list (lambda () t)))
            (copilot-disable-predicates (list (lambda () t))))
        (expect (copilot--satisfy-trigger-predicates) :not :to-be-truthy))))

  ;;
  ;; Inline completion params
  ;;

  (describe "copilot--inline-completion-params"
    (it "returns correct structure with uri, position, context"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo () nil)")
        (let ((params (copilot--inline-completion-params 2)))
          (expect (plist-get (plist-get params :textDocument) :uri) :to-be-truthy)
          (expect (plist-get params :position) :to-be-truthy)
          (expect (plist-get (plist-get params :context) :triggerKind) :to-equal 2)
          (expect (plist-get (plist-get params :formattingOptions) :tabSize) :to-be-truthy)
          (expect (plist-member (plist-get params :formattingOptions) :insertSpaces) :to-be-truthy))))

    (it "uses trigger-kind 1 for manual invocation"
      (with-temp-buffer
        (let ((params (copilot--inline-completion-params 1)))
          (expect (plist-get (plist-get params :context) :triggerKind) :to-equal 1)))))

  ;;
  ;; Normalize completion response
  ;;

  (describe "copilot--normalize-completion-response"
    (it "returns nil for nil response"
      (expect (copilot--normalize-completion-response nil) :to-equal nil))

    (it "converts vector response to list"
      (let ((response [(:insertText "foo") (:insertText "bar")]))
        (expect (copilot--normalize-completion-response response) :to-equal
                '((:insertText "foo") (:insertText "bar")))))

    (it "extracts items from plist response"
      (let ((response (list :items [(:insertText "hello")])))
        (expect (copilot--normalize-completion-response response) :to-equal
                '((:insertText "hello")))))

    (it "returns nil for unrecognized response"
      (expect (copilot--normalize-completion-response '(:unknown "data")) :to-equal nil)))

  ;;
  ;; Doc generation
  ;;

  (describe "copilot--generate-doc"
    (it "generates a plist with required keys"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo () nil)")
        (let ((doc (copilot--generate-doc)))
          (expect (plist-get doc :version) :to-be-truthy)
          (expect (plist-get doc :tabSize) :to-be-truthy)
          (expect (plist-get doc :uri) :to-be-truthy)
          (expect (plist-get doc :languageId) :to-equal "emacs-lisp")
          (expect (plist-get doc :position) :to-be-truthy))))

    (it "includes relative path"
      (with-temp-buffer
        (let ((doc (copilot--generate-doc)))
          (expect (plist-member doc :relativePath) :to-be-truthy)))))

  ;;
  ;; Effective LSP settings
  ;;

  (describe "copilot--client-capabilities"
    (it "declares watchedFiles when semantic search is enabled"
      (let ((copilot-chat-enable-semantic-search t))
        (expect (plist-get (plist-get (copilot--client-capabilities) :copilot)
                           :watchedFiles)
                :to-equal t)))

    (it "disables watchedFiles when semantic search is off"
      (let ((copilot-chat-enable-semantic-search nil))
        (expect (plist-get (plist-get (copilot--client-capabilities) :copilot)
                           :watchedFiles)
                :to-equal :json-false)))

    (it "reflects the code-references option"
      (let ((copilot-show-code-references nil))
        (expect (plist-get (plist-get (copilot--client-capabilities) :copilot)
                           :ipCodeCitation)
                :to-equal :json-false)))

    (it "lets the server create its own progress tokens"
      (expect (plist-get (plist-get (copilot--client-capabilities) :window)
                         :workDoneProgress)
              :to-be t)))

  (describe "copilot--effective-lsp-settings"
    (it "sends `copilot-network-proxy' as the server's `http' settings"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings nil)
            (copilot-network-proxy '(:host "127.0.0.1" :port 7890)))
        (expect (plist-get (copilot--effective-lsp-settings) :http)
                :to-equal '(:proxy "http://127.0.0.1:7890"))))

    (it "puts the proxy's credentials in its URL, escaped"
      (let ((copilot-network-proxy '(:host "proxy" :port 80
                                     :username "me@corp" :password "p:ss/w")))
        (expect (plist-get (copilot--proxy-http-settings) :proxy)
                :to-equal "http://me%40corp:p%3Ass%2Fw@proxy:80")))

    (it "turns `:rejectUnauthorized :json-false' into `proxyStrictSSL'"
      (let ((copilot-network-proxy '(:host "proxy" :port 80
                                     :rejectUnauthorized :json-false)))
        (expect (copilot--proxy-http-settings)
                :to-equal '(:proxy "http://proxy:80"
                            :proxyStrictSSL :json-false))))

    (it "keeps a proxy given in `copilot-lsp-settings'"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:http (:proxy "http://other:3128")))
            (copilot-network-proxy '(:host "127.0.0.1" :port 7890)))
        (expect (plist-get (copilot--effective-lsp-settings) :http)
                :to-equal '(:proxy "http://other:3128"))))

    (it "adds the proxy to an `http' section in `copilot-lsp-settings'"
      (let* ((copilot-completion-model nil)
             (copilot-mcp-servers nil)
             (copilot-lsp-settings '(:http (:noProxy ["localhost"])))
             (copilot-network-proxy '(:host "127.0.0.1" :port 7890))
             (http (plist-get (copilot--effective-lsp-settings) :http)))
        (expect (plist-get http :noProxy) :to-equal ["localhost"])
        (expect (plist-get http :proxy) :to-equal "http://127.0.0.1:7890")
        ;; The user's own value is left alone.
        (expect copilot-lsp-settings
                :to-equal '(:http (:noProxy ["localhost"])))))

    (it "always has a Copilot section, so an unset model reaches the server"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:foo "bar")))
        (expect (copilot--effective-lsp-settings)
                :to-equal '(:foo "bar" :github (:copilot (:mcp "{}"))))))

    (it "merges model into empty settings"
      (let ((copilot-completion-model "gpt-4o")
            (copilot-lsp-settings nil))
        (let ((result (copilot--effective-lsp-settings)))
          (expect (plist-get (plist-get (plist-get result :github) :copilot)
                             :selectedCompletionModel)
                  :to-equal "gpt-4o"))))

    (it "merges model when settings has existing :github key"
      (let ((copilot-completion-model "gpt-4o")
            (copilot-lsp-settings '(:github (:copilot (:other "value")))))
        (let ((result (copilot--effective-lsp-settings)))
          (expect (plist-get (plist-get (plist-get result :github) :copilot)
                             :selectedCompletionModel)
                  :to-equal "gpt-4o")
          (expect (plist-get (plist-get (plist-get result :github) :copilot)
                             :other)
                  :to-equal "value"))))

    (it "leaves the user's nested settings untouched when merging the model"
      (let ((copilot-completion-model "gpt-4o")
            (copilot-lsp-settings (list :github (list :copilot (list :other "value")))))
        (copilot--effective-lsp-settings)
        (expect copilot-lsp-settings
                :to-equal '(:github (:copilot (:other "value"))))))

    (it "keeps an MCP config given in `copilot-lsp-settings'"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:github (:copilot (:mcp "{\"m\":{}}")))))
        (expect (copilot--effective-lsp-settings)
                :to-equal '(:github (:copilot (:mcp "{\"m\":{}}"))))))

    (it "encodes configured MCP servers as a JSON string under github.copilot"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers '(:fetch (:command "uvx"
                                           :args ["mcp-server-fetch"])))
            (copilot-lsp-settings nil))
        (let* ((result (copilot--effective-lsp-settings))
               (mcp (plist-get (plist-get (plist-get result :github) :copilot)
                               :mcp)))
          (expect (plist-member result :mcp) :to-be nil)
          (expect (stringp mcp) :to-be-truthy)
          (expect (json-parse-string mcp :object-type 'plist)
                  :to-equal '(:fetch (:command "uvx"
                                      :args ["mcp-server-fetch"]))))))

    (it "merges the MCP config with the model and the user's own settings"
      (let ((copilot-completion-model "gpt-4o")
            (copilot-mcp-servers '(:fetch (:command "uvx")))
            (copilot-lsp-settings (list :github (list :copilot (list :other "value"))
                                        :foo "bar")))
        (expect (copilot--effective-lsp-settings)
                :to-equal '(:github (:copilot (:other "value"
                                               :selectedCompletionModel "gpt-4o"
                                               :mcp "{\"fetch\":{\"command\":\"uvx\"}}"))
                            :foo "bar"))
        (expect copilot-lsp-settings
                :to-equal '(:github (:copilot (:other "value")) :foo "bar")))))

  (describe "options with a setter"
    (it "can be set before the package is loaded"
      ;; Their setter used to run while the package loaded and call a
      ;; function defined further down.
      (let* ((dir (file-name-directory (locate-library "copilot")))
             (form `(progn
                      (setq load-path ',load-path)
                      (setq copilot-completion-model "gpt-x"
                            copilot-lsp-settings '(:github (:copilot nil))
                            copilot-mcp-servers '(:m (:command "x")))
                      (load ,(expand-file-name "copilot.el" dir) nil t)))
             (status (call-process (expand-file-name invocation-name
                                                     invocation-directory)
                                   nil nil nil
                                   "-Q" "--batch"
                                   "--eval" (prin1-to-string form))))
        (expect status :to-equal 0))))

  (describe "copilot--notify-settings"
    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify))

    (it "sends empty sections when nothing is configured"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings nil)
            (copilot-network-proxy nil)
            (copilot--connection t)
            (copilot--enterprise-sent nil))
        (copilot--notify-settings)
        (let* ((settings (copilot-test--sent-settings))
               (http (plist-get settings :http)))
          (expect (nth 1 (spy-calls-args-for 'jsonrpc-notify 0))
                  :to-equal 'workspace/didChangeConfiguration)
          (expect (plist-get settings :github)
                  :to-equal '(:copilot (:mcp "{}")))
          (expect (hash-table-p http) :to-be-truthy)
          (expect (hash-table-count http) :to-equal 0)
          ;; An empty one would reset the URLs a Codespace gave the server.
          (expect (plist-member settings :github-enterprise) :to-be nil))))

    (it "doesn't start a server to send it settings"
      ;; One that starts gets them as it starts.
      (spy-on 'copilot--connection-alivep :and-return-value nil)
      (spy-on 'copilot--start-server)
      (copilot--notify-settings)
      (expect 'copilot--start-server :not :to-have-been-called)
      (expect 'jsonrpc-notify :not :to-have-been-called))

    (it "has the server drop a GitHub Enterprise URI that's been cleared"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:github-enterprise (:uri "https://x.ghe.com")))
            (copilot--connection t)
            (copilot--enterprise-sent nil))
        (copilot--notify-settings)
        (setq copilot-lsp-settings nil)
        (copilot--notify-settings)
        (copilot--notify-settings)
        (cl-flet ((enterprise (n)
                    (plist-get (copilot-test--sent-settings n) :github-enterprise)))
          (expect (enterprise 0) :to-equal '(:uri "https://x.ghe.com"))
          (expect (hash-table-p (enterprise 1)) :to-be-truthy)
          (expect (hash-table-count (enterprise 1)) :to-equal 0)
          ;; Once is enough.
          (expect (enterprise 2) :to-be nil))))

    (it "sends a restarted server no enterprise section it never had"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:github-enterprise (:uri "https://x.ghe.com")))
            (copilot--connection t)
            (copilot--enterprise-sent nil)
            ;; What else `copilot--reset-server-state' clears.
            (copilot--opened-buffers nil)
            (copilot--workspace-folders nil)
            (copilot--progress-sessions (make-hash-table :test #'equal))
            (copilot--progress-tokens (make-hash-table :test #'equal)))
        (copilot--notify-settings)
        (setq copilot-lsp-settings nil)
        (copilot--reset-server-state)
        (copilot--notify-settings)
        (expect (plist-member (copilot-test--sent-settings 1) :github-enterprise)
                :to-be nil)))

    (it "sends the effective settings when something is configured"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings '(:foo "bar"))
            (copilot--connection t)
            (copilot--enterprise-sent nil))
        (copilot--notify-settings)
        (expect (plist-get (plist-get (nth 2 (spy-calls-args-for
                                              'jsonrpc-notify 0))
                                      :settings)
                           :foo)
                :to-equal "bar"))))

  (describe "copilot--mcp-settings-json"
    (it "returns nil when no servers are configured"
      (let ((copilot-mcp-servers nil))
        (expect (copilot--mcp-settings-json) :to-be nil)))

    (it "serializes a stdio and an http server"
      (let ((copilot-mcp-servers
             '(:local (:command "npx" :args ["-y" "srv"])
               :remote (:type "http" :url "https://x/mcp/"))))
        (expect (json-parse-string (copilot--mcp-settings-json)
                                   :object-type 'plist)
                :to-equal copilot-mcp-servers)))

    (it "returns nil and logs when the value cannot be encoded"
      (let ((copilot-mcp-servers '(:bad (:args (1 . 2)))))
        (expect (copilot--mcp-settings-json) :to-be nil))))

  ;;
  ;; LSP position
  ;;

  (describe "copilot--lsp-pos"
    (it "returns correct position at beginning of buffer"
      (with-temp-buffer
        (insert "hello\nworld")
        (goto-char (point-min))
        (let ((pos (copilot--lsp-pos)))
          (expect (plist-get pos :line) :to-equal 0)
          (expect (plist-get pos :character) :to-equal 0))))

    (it "returns correct position in middle of line"
      (with-temp-buffer
        (insert "hello\nworld")
        (goto-char 4) ; 'l' in "hello"
        (let ((pos (copilot--lsp-pos)))
          (expect (plist-get pos :line) :to-equal 0)
          (expect (plist-get pos :character) :to-equal 3))))

    (it "returns correct position on second line"
      (with-temp-buffer
        (insert "hello\nworld")
        (goto-char 8) ; 'r' in "world"
        (let ((pos (copilot--lsp-pos)))
          (expect (plist-get pos :line) :to-equal 1)
          (expect (plist-get pos :character) :to-equal 1))))

    (it "counts BMP characters as 1 UTF-16 unit"
      (with-temp-buffer
        (insert "café")  ; é is U+00E9, BMP
        (let ((pos (copilot--lsp-pos)))
          (expect (plist-get pos :character) :to-equal 4))))

    (it "counts supplementary plane characters as 2 UTF-16 units"
      (with-temp-buffer
        (insert "a😀b")  ; 😀 is U+1F600, supplementary plane
        (let ((pos (copilot--lsp-pos)))
          ;; a(1) + 😀(2) + b(1) = 4 UTF-16 code units
          (expect (plist-get pos :character) :to-equal 4)))))

  ;;
  ;; UTF-16 helpers
  ;;

  (describe "copilot--utf16-strlen"
    (it "returns length for ASCII string"
      (expect (copilot--utf16-strlen "hello") :to-equal 5))

    (it "returns length for BMP characters"
      (expect (copilot--utf16-strlen "café") :to-equal 4))

    (it "counts supplementary plane characters as 2"
      ;; 😀 is U+1F600
      (expect (copilot--utf16-strlen "a😀b") :to-equal 4)))

  (describe "copilot--goto-utf16-offset"
    (it "moves correctly for ASCII text"
      (with-temp-buffer
        (insert "hello")
        (goto-char (point-min))
        (copilot--goto-utf16-offset 3)
        (expect (char-after) :to-equal ?l)))

    (it "moves correctly past emoji"
      (with-temp-buffer
        (insert "a😀b")
        (goto-char (point-min))
        ;; a=1 UTF-16 unit, 😀=2 UTF-16 units => offset 3 should land on 'b'
        (copilot--goto-utf16-offset 3)
        (expect (char-after) :to-equal ?b))))

  ;;
  ;; Settings change
  ;;

  (describe "setting `copilot-network-proxy'"
    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify))

    (it "sends a customized proxy to a running server"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings nil)
            (copilot-network-proxy nil)
            (copilot--connection t))
        ;; What `setopt' and `customize-set-variable' call.
        (funcall (get 'copilot-network-proxy 'custom-set)
                 'copilot-network-proxy '(:host "127.0.0.1" :port 7890))
        (expect (plist-get (copilot-test--sent-settings) :http)
                :to-equal '(:proxy "http://127.0.0.1:7890"))))

    (it "has a running server drop the proxy once it's turned off"
      (let ((copilot-completion-model nil)
            (copilot-mcp-servers nil)
            (copilot-lsp-settings nil)
            (copilot-network-proxy '(:host "127.0.0.1" :port 7890))
            (copilot--connection t))
        (funcall (get 'copilot-network-proxy 'custom-set)
                 'copilot-network-proxy nil)
        (let ((http (plist-get (plist-get (nth 2 (spy-calls-args-for
                                                   'jsonrpc-notify 0))
                                          :settings)
                               :http)))
          (expect (hash-table-p http) :to-be-truthy)
          (expect (hash-table-count http) :to-equal 0)))))

  (describe "copilot--lsp-settings-changed"
    (it "does not restart the server"
      (let ((copilot--connection nil))
        (spy-on 'copilot--start-server)
        (copilot--lsp-settings-changed 'copilot-lsp-settings '(:new "value"))
        (expect 'copilot--start-server :not :to-have-been-called)))

    (it "does not send notification when connection is not alive"
      (let ((copilot--connection nil))
        (spy-on 'jsonrpc-notify)
        (copilot--lsp-settings-changed 'copilot-lsp-settings '(:new "value"))
        (expect 'jsonrpc-notify :not :to-have-been-called)))

    (it "is how a customized completion model reaches a running server"
      (let ((copilot-completion-model nil)
            (copilot-lsp-settings nil)
            (copilot-mcp-servers nil)
            (copilot--connection t))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-notify)
        ;; What `setopt' and `customize-set-variable' call.
        (funcall (or (get 'copilot-completion-model 'custom-set) #'set-default)
                 'copilot-completion-model "gpt-4o")
        (expect copilot-completion-model :to-equal "gpt-4o")
        (expect (plist-get (copilot-test--sent-settings) :github)
                :to-equal '(:copilot (:selectedCompletionModel "gpt-4o"
                                      :mcp "{}")))))

    (it "has a running server drop a completion model that's been unset"
      (let ((copilot-completion-model "gpt-4o")
            (copilot-lsp-settings nil)
            (copilot-mcp-servers nil)
            (copilot--connection t))
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'jsonrpc-notify)
        (funcall (get 'copilot-completion-model 'custom-set)
                 'copilot-completion-model nil)
        (expect (plist-get (copilot-test--sent-settings) :github)
                :to-equal '(:copilot (:mcp "{}"))))))

  ;;
  ;; Workspace root
  ;;

  (describe "copilot--project-root"
    (it "uses project-roots where project.el has no project-root"
      ;; As on Emacs 27.2.
      (spy-on 'project-current :and-return-value '(vc . "/proj/"))
      (spy-on 'project-roots :and-return-value '("/proj/"))
      (cl-letf (((symbol-function 'project-root) nil))
        (expect (copilot--project-root "/proj/src/") :to-equal "/proj/"))))

  (describe "copilot--directory-workspace-root"
    (before-each
      (spy-on 'projectile-project-root :and-return-value nil))

    (it "returns the root of the project containing the directory"
      (spy-on 'project-current :and-return-value '(vc Git "/proj/"))
      (spy-on 'project-root :and-return-value "/proj/")
      (expect (copilot--directory-workspace-root "/proj/src/")
              :to-equal (expand-file-name "/proj/"))
      (expect 'project-current :to-have-been-called-with nil "/proj/src/"))

    (it "falls back to the VC root of the directory itself"
      ;; `vc-root-dir' ignores `default-directory' outside file-visiting
      ;; buffers, so the VC leg must be asked about the directory.
      (spy-on 'project-current :and-return-value nil)
      (spy-on 'vc-responsible-backend :and-return-value 'Git)
      (spy-on 'vc-call-backend :and-return-value "/repo/")
      (expect (copilot--directory-workspace-root "/repo/src/")
              :to-equal (expand-file-name "/repo/"))
      (expect 'vc-call-backend
              :to-have-been-called-with 'Git 'root "/repo/src/"))

    (it "returns nil outside any project"
      (let ((dir (make-temp-file "copilot-test-dir" t)))
        (unwind-protect
            (progn
              (spy-on 'project-current :and-return-value nil)
              (expect (copilot--directory-workspace-root dir) :to-be nil))
          (delete-directory dir)))))

  (describe "copilot--buffer-workspace-root"
    (it "uses the file buffer's workspace when it has one"
      (spy-on 'copilot--workspace-root :and-return-value "/file/")
      (spy-on 'copilot--directory-workspace-root)
      (expect (copilot--buffer-workspace-root) :to-equal "/file/")
      (expect 'copilot--directory-workspace-root :not :to-have-been-called))

    (it "resolves a non-file buffer from its default-directory"
      (spy-on 'copilot--workspace-root :and-return-value nil)
      (spy-on 'copilot--directory-workspace-root :and-return-value "/dir/")
      (with-temp-buffer
        (setq default-directory "/dir/sub/")
        (expect (copilot--buffer-workspace-root) :to-equal "/dir/"))
      (expect 'copilot--directory-workspace-root
              :to-have-been-called-with "/dir/sub/")))

  (describe "copilot--workspace-root"
    (it "returns nil for non-file buffers"
      (with-temp-buffer
        (expect (copilot--workspace-root) :to-equal nil)))

    (it "expands a root the backend abbreviates"
      (spy-on 'copilot--project-root :and-return-value "~/proj/")
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "~/proj/a.py"))
        (expect (copilot--workspace-root)
                :to-equal (expand-file-name "~/proj/"))))

    (it "takes the root as it is when it contains the file as spelled"
      ;; The common case: nothing to resolve.
      (spy-on 'copilot--project-root :and-return-value "/proj/")
      (spy-on 'file-truename)
      (with-temp-buffer
        (setq buffer-file-name "/proj/src/a.py")
        (expect (copilot--workspace-root) :to-equal (expand-file-name "/proj/"))
        (expect 'file-truename :not :to-have-been-called)))

    (describe "in a project reached through a symlink"
      :var (dir)
      (before-each
        (setq dir (file-truename (make-temp-file "copilot-link" t)))
        (make-directory (expand-file-name "real/proj" dir) t)
        (assume (ignore-errors
                  (make-symbolic-link (expand-file-name "real/proj" dir)
                                      (expand-file-name "link" dir))
                  t)
                "symlinks are not available"))

      (after-each
        (delete-directory dir t))

      (it "spells the root as the file is when the backend resolves the link"
        ;; As Projectile does.
        (spy-on 'copilot--project-root
                :and-return-value (expand-file-name "real/proj/" dir))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "link/a.py" dir))
          (expect (copilot--workspace-root)
                  :to-equal (expand-file-name "link/" dir))
          (expect (copilot--get-relative-path) :to-equal "a.py")))

      (it "keeps the link when the backend does"
        ;; As project.el's VC backend does.
        (spy-on 'copilot--project-root
                :and-return-value (expand-file-name "link/" dir))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "link/a.py" dir))
          (expect (copilot--workspace-root)
                  :to-equal (expand-file-name "link/" dir))))

      (it "keeps a root that doesn't hold the file"
        ;; E.g. after `cd' elsewhere in the file's buffer.
        (make-directory (expand-file-name "other" dir))
        (spy-on 'copilot--project-root
                :and-return-value (expand-file-name "other/" dir))
        (with-temp-buffer
          (setq buffer-file-name (expand-file-name "link/a.py" dir))
          (expect (copilot--workspace-root)
                  :to-equal (expand-file-name "other/" dir))))

      (it "spells a directory's root as the directory is"
        (spy-on 'copilot--project-root
                :and-return-value (expand-file-name "real/proj/" dir))
        (expect (copilot--directory-workspace-root
                 (expand-file-name "link/" dir))
                :to-equal (expand-file-name "link/" dir))))

    (it "returns a directory when project is detected"
      (let ((temp-file (make-temp-file "copilot-test")))
        (unwind-protect
            (with-current-buffer (find-file-noselect temp-file)
              ;; Mock project-current to return a fake project
              (spy-on 'project-current :and-return-value
                      (list 'vc 'Git (file-name-directory temp-file)))
              (spy-on 'project-root :and-return-value
                      (file-name-directory temp-file))
              (let ((root (copilot--workspace-root)))
                (expect root :to-be-truthy)
                (expect (file-directory-p root) :to-be-truthy))
              (kill-buffer))
          (delete-file temp-file)))))

  ;;
  ;; Status lighter
  ;;

  (describe "copilot--status-lighter"
    (it "returns \" Copilot\" when status is nil"
      (let ((copilot--status nil))
        (expect (copilot--status-lighter) :to-equal " Copilot")))

    (it "returns \" Copilot\" for Normal and not busy"
      (let ((copilot--status '(:kind "Normal" :busy nil :message "")))
        (expect (copilot--status-lighter) :to-equal " Copilot")))

    (it "returns \" Copilot*\" for Normal and busy"
      (let ((copilot--status '(:kind "Normal" :busy t :message "")))
        (expect (copilot--status-lighter) :to-equal " Copilot*")))

    (it "returns propertized warning string for Warning kind"
      (let ((copilot--status '(:kind "Warning" :busy nil :message "some warning")))
        (let ((result (copilot--status-lighter)))
          (expect result :to-equal " Copilot:Warning")
          (expect (get-text-property 0 'face result) :to-equal 'warning))))

    (it "returns propertized error string for Error kind"
      (let ((copilot--status '(:kind "Error" :busy nil :message "auth failed")))
        (let ((result (copilot--status-lighter)))
          (expect result :to-equal " Copilot:Error")
          (expect (get-text-property 0 'face result) :to-equal 'error))))

    (it "returns propertized inactive string for Inactive kind"
      (let ((copilot--status '(:kind "Inactive" :busy nil :message "")))
        (let ((result (copilot--status-lighter)))
          (expect result :to-equal " Copilot:Inactive")
          (expect (get-text-property 0 'face result) :to-equal 'shadow)))))

  ;;
  ;; Quota
  ;;

  (describe "copilot--quota-snapshot-string"
    (it "describes an unlimited snapshot"
      (expect (copilot--quota-snapshot-string "chat" '(:unlimited t))
              :to-equal "chat: unlimited"))

    (it "describes a percent-remaining snapshot"
      (expect (copilot--quota-snapshot-string "premium" '(:percentRemaining 42))
              :to-equal "premium: 42% remaining"))

    (it "keeps a fractional sliver from rounding to zero"
      (expect (copilot--quota-snapshot-string "premium" '(:percentRemaining 0.4))
              :to-equal "premium: 0.4% remaining"))

    (it "returns nil when the snapshot has no usable data"
      (expect (copilot--quota-snapshot-string "chat" '(:foo "bar")) :to-be nil))

    (it "returns nil for a nil snapshot"
      (expect (copilot--quota-snapshot-string "chat" nil) :to-be nil)))

  (describe "copilot-quota"
    (it "reports when no quota has been seen"
      (let ((copilot--quota nil))
        (spy-on 'message)
        (copilot-quota)
        (expect 'message :to-have-been-called-with
                "Copilot: no quota information reported yet.")))

    (it "summarizes the reported quota"
      (let ((copilot--quota '(:copilotPlan "individual_pro"
                              :premium_interactions (:percentRemaining 80)
                              :chat (:unlimited t))))
        (spy-on 'message)
        (copilot-quota)
        (expect 'message :to-have-been-called-with
                "Copilot quota - %s"
                "plan: individual_pro, chat: unlimited, premium: 80% remaining"))))

  (describe "copilot/quotaChange handler"
    (it "stores the reported quota"
      (let ((copilot--quota nil))
        (copilot--handle-notification nil 'copilot/quotaChange
                                      '(:copilotPlan "business"))
        (expect (plist-get copilot--quota :copilotPlan) :to-equal "business"))))

  (describe "copilot/quotaWarning handler"
    (it "logs the warning message"
      (spy-on 'copilot--log)
      (copilot--handle-notification nil 'copilot/quotaWarning
                                    '(:type "warning" :message "almost out"))
      (expect 'copilot--log :to-have-been-called-with
              'warning "%s" "almost out"))

    (it "logs an informational message at info level"
      (spy-on 'copilot--log)
      (copilot--handle-notification nil 'copilot/quotaWarning
                                    '(:type "info" :message "fyi"))
      (expect 'copilot--log :to-have-been-called-with 'info "%s" "fyi")))

  (describe "$/copilot/rateLimitWarning handler"
    (it "warns with the server's message"
      (spy-on 'copilot--log)
      (copilot--handle-notification
       nil '$/copilot/rateLimitWarning
       '(:type "session"
         :rateLimit (:entitlement 100 :percentRemaining 10
                     :resetDate "2026-12-14T18:00:00.000Z")
         :message "You've used 90% of your session rate limit."))
      (expect 'copilot--log :to-have-been-called-with
              'warning "%s" "You've used 90% of your session rate limit.")))

  ;;
  ;; Public code citations (#471)
  ;;

  (describe "copilot--code-reference-licenses"
    (it "joins and de-duplicates licenses"
      (expect (copilot--code-reference-licenses
               (vector '(:license "MIT") '(:license "GPL-2.0") '(:license "MIT")))
              :to-equal "MIT, GPL-2.0"))

    (it "returns empty string when there are no licenses"
      (expect (copilot--code-reference-licenses []) :to-equal "")))

  (describe "copilot--handle-code-reference"
    (after-each
      (when (get-buffer "*copilot-code-references*")
        (kill-buffer "*copilot-code-references*")))

    (it "announces a match and records its details"
      (let ((copilot-show-code-references t))
        (spy-on 'message)
        (copilot--handle-code-reference
         (list :uri "file:///tmp/foo%20bar.js"
               :range '(:start (:line 6 :character 12))
               :matchingText "function fizzBuzz() {"
               :citations (vector '(:license "GPL-2.0"
                                    :url "https://example.com/ref"))))
        ;; Echo-area announcement names the decoded file, 1-based line,
        ;; and license.
        (expect 'message :to-have-been-called-with
                "Copilot: suggestion near %s:%s matches public code%s"
                "foo bar.js" 7 " (GPL-2.0)")
        ;; Full detail, with URL, is collected in the references buffer.
        (with-current-buffer "*copilot-code-references*"
          (let ((text (buffer-string)))
            (expect text :to-match "foo bar.js:7")
            (expect text :to-match "GPL-2.0")
            (expect text :to-match "https://example.com/ref")))))

    (it "uses a placeholder when the uri is missing"
      (let ((copilot-show-code-references t))
        (spy-on 'message)
        (copilot--handle-code-reference
         (list :citations (vector '(:license "MIT" :url "u"))))
        (expect 'message :to-have-been-called-with
                "Copilot: suggestion near %s:%s matches public code%s"
                "unknown file" "-" " (MIT)")))

    (it "does nothing when copilot-show-code-references is nil"
      (let ((copilot-show-code-references nil))
        (spy-on 'message)
        (copilot--handle-code-reference
         (list :uri "file:///tmp/foo.js"
               :citations (vector '(:license "MIT" :url "u"))))
        (expect 'message :not :to-have-been-called)
        (expect (get-buffer "*copilot-code-references*") :to-be nil))))

  (describe "code-references obsolete aliases"
    (it "keeps the 0.7.0 option name working as an alias"
      (expect (indirect-variable 'copilot-show-code-citations)
              :to-be 'copilot-show-code-references))

    (it "keeps the 0.7.0 command name working as an alias"
      (expect (indirect-function 'copilot-list-code-citations)
              :to-be (symbol-function 'copilot-list-code-references))))

  ;;
  ;; didChangeStatus notification
  ;;

  (describe "didChangeStatus handler"
    (before-each
      (setq copilot--reported-status nil))

    (it "sets copilot--status from notification"
      (let ((copilot--status nil))
        (spy-on 'force-mode-line-update)
        ;; Simulate the notification by looking up and calling the handler
        (let ((handlers (gethash 'didChangeStatus copilot--notification-handlers)))
          (expect handlers :to-be-truthy)
          (funcall (car handlers)
                   '(:kind "Warning" :busy nil :message "something"))
          (expect (plist-get copilot--status :kind) :to-equal "Warning")
          (expect (plist-get copilot--status :busy) :to-equal nil)
          (expect (plist-get copilot--status :message) :to-equal "something")
          (expect 'force-mode-line-update :to-have-been-called-with t))))

    (it "normalizes :json-false to nil for busy flag"
      (let ((copilot--status nil))
        (spy-on 'force-mode-line-update)
        (let ((handlers (gethash 'didChangeStatus copilot--notification-handlers)))
          (funcall (car handlers)
                   '(:kind "Normal" :busy :json-false :message nil))
          (expect (plist-get copilot--status :busy) :to-equal nil))))

    (it "logs the message when the server reports an error"
      (let ((copilot--status '(:kind "Normal" :busy nil :message "")))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (funcall (car (gethash 'didChangeStatus copilot--notification-handlers))
                 '(:kind "Error" :busy :json-false
                   :message "Completions limit reached"))
        (expect 'copilot--log :to-have-been-called-with
                'error "%s" "Completions limit reached")))

    (it "logs a warning status at warning level"
      (let ((copilot--status nil))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (funcall (car (gethash 'didChangeStatus copilot--notification-handlers))
                 '(:kind "Warning" :busy :json-false :message "Quota low"))
        (expect 'copilot--log :to-have-been-called-with
                'warning "%s" "Quota low")))

    (it "logs an error only once while it persists"
      (let ((copilot--status nil)
            (handler (car (gethash 'didChangeStatus
                                   copilot--notification-handlers))))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (funcall handler '(:kind "Error" :busy t
                           :message "Completions limit reached"))
        (funcall handler '(:kind "Error" :busy :json-false
                           :message "Completions limit reached"))
        (expect 'copilot--log :to-have-been-called-times 1)))

    (it "logs a warning once while it flaps around completion requests"
      ;; The server forces its status back to Normal before every
      ;; completion request and re-sends the warning when it fails again.
      (let ((copilot--status nil)
            (handler (car (gethash 'didChangeStatus
                                   copilot--notification-handlers))))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (dotimes (_ 3)
          (funcall handler '(:kind "Warning" :busy :json-false
                             :message "Network exception"))
          (funcall handler '(:kind "Normal" :busy :json-false :message ""))
          (funcall handler '(:kind "Normal" :busy t :message "")))
        (expect 'copilot--log :to-have-been-called-times 1)))

    (it "logs the same warning again after the server restarts"
      (let ((copilot--status nil)
            (copilot--connection nil)
            (handler (car (gethash 'didChangeStatus
                                   copilot--notification-handlers))))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (funcall handler '(:kind "Warning" :busy :json-false
                           :message "Network exception"))
        ;; Stand in for a live connection so the shutdown resets state.
        (setq copilot--connection 'fake)
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server)
        (funcall handler '(:kind "Warning" :busy :json-false
                           :message "Network exception"))
        (expect 'copilot--log :to-have-been-called-times 2)))

    (it "does not log a normal status"
      (let ((copilot--status '(:kind "Error" :busy nil :message "boom")))
        (spy-on 'force-mode-line-update)
        (spy-on 'copilot--log)
        (funcall (car (gethash 'didChangeStatus copilot--notification-handlers))
                 '(:kind "Normal" :busy :json-false :message "Ready"))
        (expect 'copilot--log :not :to-have-been-called))))

  ;;
  ;; window/logMessage notification
  ;;

  (describe "window/logMessage handler"
    :var (handler)
    (before-each
      (setq handler (car (gethash 'window/logMessage
                                  copilot--notification-handlers)))
      (when (get-buffer "*copilot-language-server-log*")
        (kill-buffer "*copilot-language-server-log*")))

    (after-each
      (when (get-buffer "*copilot-language-server-log*")
        (kill-buffer "*copilot-language-server-log*")))

    (it "leaves info lines unstyled"
      (funcall handler '(:type 3 :message "finished with 402 status"))
      (with-current-buffer "*copilot-language-server-log*"
        (expect (buffer-string) :to-equal "finished with 402 status\n")
        (expect (get-text-property (point-min) 'face) :to-be nil)))

    (it "styles error lines with the error face"
      (funcall handler '(:type 1 :message "boom"))
      (with-current-buffer "*copilot-language-server-log*"
        (expect (get-text-property (point-min) 'face) :to-be 'error))))

  ;;
  ;; window/showMessageRequest handler
  ;;

  (describe "window/showMessageRequest handler"
    (it "returns selected action via completing-read"
      (spy-on 'completing-read :and-return-value "Accept")
      (let* ((handler (gethash 'window/showMessageRequest
                                copilot--request-handlers))
             (result (funcall handler
                              '(:type 3 :message "Choose"
                                :actions [(:title "Accept") (:title "Deny")]))))
        (expect 'completing-read :to-have-been-called)
        (expect (plist-get result :title) :to-equal "Accept")))

    (it "replies with a null result jsonrpc can serialize when no actions"
      (spy-on 'message)
      (let* ((handler (gethash 'window/showMessageRequest
                                copilot--request-handlers))
             (result (funcall handler '(:type 3 :message "Info msg"))))
        ;; jsonrpc serializes with `:null-object nil', so nil is null and
        ;; anything else that isn't JSON makes it drop the reply.
        (expect result :to-be nil)
        (when (fboundp 'json-serialize)
          (expect (json-serialize (list :result result) :null-object nil)
                  :to-equal "{\"result\":null}"))
        (expect 'message :to-have-been-called)))

    (it "logs errors at error level"
      (spy-on 'message)
      (let ((handler (gethash 'window/showMessageRequest
                               copilot--request-handlers)))
        (funcall handler '(:type 1 :message "Something failed"))
        (let ((args (spy-calls-args-for 'message 0)))
          (expect (apply #'format args) :to-match "Something failed"))))

    (it "logs warnings at warning level"
      (spy-on 'message)
      (let ((handler (gethash 'window/showMessageRequest
                               copilot--request-handlers)))
        (funcall handler '(:type 2 :message "Watch out"))
        (let ((args (spy-calls-args-for 'message 0)))
          (expect (apply #'format args) :to-match "Watch out")))))

  ;;
  ;; window/showDocument handler
  ;;

  (describe "window/showDocument handler"
    (it "opens HTTP URIs with browse-url"
      (spy-on 'browse-url)
      (let* ((handler (gethash 'window/showDocument
                                copilot--request-handlers))
             (result (funcall handler
                              '(:uri "https://example.com/docs"))))
        (expect 'browse-url :to-have-been-called-with "https://example.com/docs")
        (expect (plist-get result :success) :to-equal t)))

    (it "opens file URIs with find-file when takeFocus is true"
      (let ((temp-file (make-temp-file "copilot-showdoc")))
        (unwind-protect
            (progn
              (spy-on 'find-file)
              (let* ((handler (gethash 'window/showDocument
                                        copilot--request-handlers))
                     (uri (concat "file://" temp-file))
                     (result (funcall handler
                                      (list :uri uri :takeFocus t))))
                (expect 'find-file :to-have-been-called)
                (expect (plist-get result :success) :to-equal t)))
          (delete-file temp-file))))

    (it "opens file URIs with display-buffer when takeFocus is false"
      (let ((temp-file (make-temp-file "copilot-showdoc")))
        (unwind-protect
            (progn
              (spy-on 'find-file-noselect :and-return-value (current-buffer))
              (spy-on 'display-buffer)
              (let* ((handler (gethash 'window/showDocument
                                        copilot--request-handlers))
                     (uri (concat "file://" temp-file))
                     (result (funcall handler
                                      (list :uri uri :takeFocus :json-false))))
                (expect 'display-buffer :to-have-been-called)
                (expect 'find-file-noselect :to-have-been-called)
                (expect (plist-get result :success) :to-equal t)))
          (delete-file temp-file))))

    (it "decodes a UTF-8 file URI before opening it"
      (spy-on 'find-file-noselect :and-return-value (current-buffer))
      (spy-on 'display-buffer)
      (let ((handler (gethash 'window/showDocument copilot--request-handlers)))
        (funcall handler '(:uri "file:///home/u/caf%C3%A9.py"
                           :takeFocus :json-false))
        (expect 'find-file-noselect
                :to-have-been-called-with "/home/u/café.py")))

    (it "does not treat external :json-false as external"
      (let ((temp-file (make-temp-file "copilot-showdoc")))
        (unwind-protect
            (progn
              (spy-on 'browse-url)
              (spy-on 'find-file)
              (let* ((handler (gethash 'window/showDocument
                                        copilot--request-handlers))
                     (uri (concat "file://" temp-file))
                     (result (funcall handler
                                      (list :uri uri :external :json-false
                                            :takeFocus t))))
                (expect 'browse-url :not :to-have-been-called)
                (expect 'find-file :to-have-been-called)
                (expect (plist-get result :success) :to-equal t)))
          (delete-file temp-file))))

    (it "opens external URIs with browse-url"
      (spy-on 'browse-url)
      (let* ((handler (gethash 'window/showDocument
                                copilot--request-handlers))
             (result (funcall handler
                              '(:uri "vscode://extension" :external t))))
        (expect 'browse-url :to-have-been-called-with "vscode://extension")
        (expect (plist-get result :success) :to-equal t)))

    (it "returns success false on error"
      (spy-on 'browse-url :and-call-fake
              (lambda (&rest _) (error "Cannot open")))
      (let* ((handler (gethash 'window/showDocument
                                copilot--request-handlers))
             (result (funcall handler
                              '(:uri "https://example.com"))))
        (expect (plist-get result :success) :to-equal :json-false))))

  (describe "copilot--handle-request"
    (it "answers a request it has no handler for with MethodNotFound"
      (let ((err (condition-case err
                     (copilot--handle-request nil 'copilot/unknownRequest nil)
                   (jsonrpc-error err))))
        (expect (alist-get 'jsonrpc-error-code (cdr err)) :to-equal -32601)
        (expect (alist-get 'jsonrpc-error-message (cdr err))
                :to-match "copilot/unknownRequest"))))

  ;;
  ;; $/progress handler
  ;;

  (describe "$/progress handler"
    :var (saved-tokens)
    (before-each
      (setq saved-tokens copilot--progress-tokens
            copilot--progress-tokens (make-hash-table :test 'equal))
      ;; The server creates a token before it reports progress under it.
      (dolist (token '("tok1" "tok2"))
        (expect (copilot--handle-request nil 'window/workDoneProgress/create
                                         (list :token token))
                :to-be nil)))
    (after-each
      (setq copilot--progress-tokens saved-tokens))

    (it "ignores progress under a token the server didn't create"
      ;; E.g. a chat turn's, which may never end if the turn is cancelled.
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress
         '(:token "copilot-chat-1"
           :value (:kind "begin" :title "Conversation 6f1e Turn 9c3d")))
        (copilot--handle-notification
         nil '$/progress
         '(:token "copilot-chat-1" :value (:kind "report" :reply "Sure")))
        (expect (copilot--progress-lighter) :to-be nil)))

    (it "forgets a token once its progress ends"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress '(:token "tok1" :value (:kind "begin" :title "Indexing")))
        (expect (gethash "tok1" copilot--progress-tokens) :to-be t)
        (copilot--handle-notification
         nil '$/progress '(:token "tok1" :value (:kind "end")))
        (expect (gethash "tok1" copilot--progress-tokens) :to-be nil)))

    (it "forgets the tokens of a server that shuts down"
      (let ((copilot--connection (make-symbol "fake-conn")))
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (expect (hash-table-count copilot--progress-tokens) :to-equal 2)
        (copilot--shutdown-server)
        (expect (hash-table-count copilot--progress-tokens) :to-equal 0)))

    (it "stores session on begin and reports progress"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (expect (gethash '$/progress copilot--notification-handlers) :to-be-truthy)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "begin" :title "Indexing" :message "Starting")))
        (expect (hash-table-count copilot--progress-sessions) :to-equal 1)
        (let ((session (gethash "tok1" copilot--progress-sessions)))
          (expect (plist-get session :title) :to-equal "Indexing")
          (expect (plist-get session :message) :to-equal "Starting"))
        (expect (copilot--progress-lighter) :to-equal " [Indexing: Starting]")
        (expect 'force-mode-line-update :to-have-been-called-with t)))

    (it "updates session on report"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "begin" :title "Indexing" :message "Starting")))
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "report" :message "50 files" :percentage 42)))
        (let ((session (gethash "tok1" copilot--progress-sessions)))
          (expect (plist-get session :message) :to-equal "50 files")
          (expect (plist-get session :percentage) :to-equal 42))
        (expect (copilot--progress-lighter) :to-equal " [Indexing: 50 files]")))

    (it "removes session on end"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "begin" :title "Indexing")))
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "end")))
        (expect (hash-table-count copilot--progress-sessions) :to-equal 0)
        (expect (copilot--progress-lighter) :to-be nil)))

    (it "tracks multiple tokens independently"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal)))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "begin" :title "Indexing")))
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok2"
           :value (:kind "begin" :title "Loading")))
        (expect (hash-table-count copilot--progress-sessions) :to-equal 2)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "end")))
        (expect (hash-table-count copilot--progress-sessions) :to-equal 1)
        (expect (gethash "tok1" copilot--progress-sessions) :to-be nil)
        (expect (gethash "tok2" copilot--progress-sessions) :to-be-truthy)))

    (it "includes progress in mode-line lighter"
      (let ((copilot--progress-sessions (make-hash-table :test 'equal))
            (copilot--status nil))
        (spy-on 'force-mode-line-update)
        (copilot--handle-notification
         nil '$/progress
         '(:token "tok1"
           :value (:kind "begin" :title "Indexing" :percentage 42)))
        (expect (copilot--status-lighter) :to-equal " Copilot [Indexing: 42%]"))))

  ;;
  ;; Server shutdown
  ;;

  (describe "copilot--shutdown-server"
    (it "sends shutdown request and exit notification when connection is alive"
      (let* ((conn (make-symbol "fake-conn"))
             (copilot--connection conn)
             (copilot--opened-buffers '(buf1))
             (copilot--workspace-folders '("file:///tmp")))
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server)
        (expect 'jsonrpc-request :to-have-been-called-with
                conn 'shutdown nil :timeout 3)
        (expect 'jsonrpc-notify :to-have-been-called-with
                conn 'exit nil)
        (expect 'jsonrpc-shutdown :to-have-been-called)))

    (it "handles unresponsive server gracefully"
      (let ((copilot--connection (make-symbol "fake-conn"))
            (copilot--opened-buffers '(buf1))
            (copilot--workspace-folders '("file:///tmp")))
        (spy-on 'jsonrpc-request :and-call-fake
                (lambda (&rest _) (error "Timeout")))
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        ;; Should not signal an error
        (copilot--shutdown-server)
        ;; Should still attempt exit and cleanup
        (expect 'jsonrpc-notify :to-have-been-called)
        (expect 'jsonrpc-shutdown :to-have-been-called)
        (expect copilot--connection :to-be nil)))

    (it "is a no-op when connection is nil"
      (let ((copilot--connection nil))
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server)
        (expect 'jsonrpc-request :not :to-have-been-called)
        (expect 'jsonrpc-notify :not :to-have-been-called)
        (expect 'jsonrpc-shutdown :not :to-have-been-called)))

    (it "resets global state"
      (let ((copilot--connection (make-symbol "fake-conn"))
            (copilot--opened-buffers '(buf1 buf2))
            (copilot--workspace-folders '("file:///a" "file:///b"))
            (copilot--status '(:kind "Error" :busy nil :message "stale")))
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server)
        (expect copilot--connection :to-be nil)
        (expect copilot--opened-buffers :to-be nil)
        (expect copilot--workspace-folders :to-be nil)
        (expect copilot--status :to-be nil)))

    (it "drops the progress of the server it shuts down"
      (let ((copilot--connection (make-symbol "fake-conn"))
            (copilot--progress-sessions (make-hash-table :test 'equal)))
        (puthash "tok" '(:title "Indexing" :percentage 42)
                 copilot--progress-sessions)
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server)
        (expect (copilot--progress-lighter) :to-be nil)))

    (it "skips jsonrpc-shutdown at exit to avoid hanging Emacs"
      (let* ((conn (make-symbol "fake-conn"))
             (copilot--connection conn)
             (copilot--opened-buffers '(buf1))
             (copilot--workspace-folders '("file:///tmp")))
        (spy-on 'jsonrpc-request)
        (spy-on 'jsonrpc-notify)
        (spy-on 'jsonrpc-shutdown)
        (copilot--shutdown-server t)
        ;; The blocking shutdown call must be skipped on exit ...
        (expect 'jsonrpc-shutdown :not :to-have-been-called)
        ;; ... but the server is still told to exit and state is reset.
        (expect 'jsonrpc-notify :to-have-been-called-with conn 'exit nil)
        (expect copilot--connection :to-be nil)))

    (it "delegates to copilot--shutdown-server with at-exit from kill-emacs-hook"
      (spy-on 'copilot--shutdown-server)
      (copilot--shutdown-server-at-exit)
      (expect 'copilot--shutdown-server :to-have-been-called-with t)))

  ;;
  ;; $/cancelRequest
  ;;

  (describe "copilot--cancel-completion"
    (it "sends $/cancelRequest and clears ID when request is in-flight"
      (with-temp-buffer
        (setq-local copilot--completion-request-id 42)
        (let ((copilot--connection t))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (copilot--cancel-completion)
          (expect 'jsonrpc-notify :to-have-been-called-with
                  t '$/cancelRequest '(:id 42))
          (expect copilot--completion-request-id :to-be nil))))

    (it "is a no-op when no request is in-flight"
      (with-temp-buffer
        (setq-local copilot--completion-request-id nil)
        (spy-on 'jsonrpc-notify)
        (copilot--cancel-completion)
        (expect 'jsonrpc-notify :not :to-have-been-called)))

    (it "clears ID without notifying when connection is dead"
      (with-temp-buffer
        (setq-local copilot--completion-request-id 99)
        (let ((copilot--connection nil))
          (spy-on 'jsonrpc-notify)
          (copilot--cancel-completion)
          (expect 'jsonrpc-notify :not :to-have-been-called)
          (expect copilot--completion-request-id :to-be nil)))))

  (describe "copilot-clear-overlay cancellation"
    (it "cancels in-flight request when clearing overlay"
      (with-temp-buffer
        (spy-on 'copilot--cancel-completion)
        (setq-local copilot--overlay nil)
        (copilot-clear-overlay)
        (expect 'copilot--cancel-completion :to-have-been-called))))

  (describe "copilot--post-command"
    (it "does not clear overlay when copilot--completion-initiated-p is set"
      (with-temp-buffer
        (setq-local copilot--completion-initiated-p t)
        (let ((this-command 'my/copilot-wrapper))
          (spy-on 'copilot-clear-overlay)
          (copilot--post-command)
          (expect 'copilot-clear-overlay :not :to-have-been-called)
          (expect copilot--completion-initiated-p :to-be nil))))

    (it "clears overlay for non-copilot commands without the flag"
      (with-temp-buffer
        (setq-local copilot--completion-initiated-p nil)
        (let ((this-command 'my/random-command))
          (spy-on 'copilot-clear-overlay)
          (copilot--post-command)
          (expect 'copilot-clear-overlay :to-have-been-called))))

    (it "resets the flag even when command is a copilot- command"
      (with-temp-buffer
        (setq-local copilot--completion-initiated-p t)
        (let ((this-command 'copilot-complete))
          (spy-on 'copilot-clear-overlay)
          (copilot--post-command)
          (expect copilot--completion-initiated-p :to-be nil)))))

  (describe "copilot--post-command-debounce"
    (it "clears completion-initiated flag after calling copilot-complete"
      (with-temp-buffer
        (setq-local copilot-mode t)
        (spy-on 'copilot-complete)
        (spy-on 'copilot--satisfy-trigger-predicates :and-return-value t)
        (copilot--post-command-debounce (current-buffer))
        (expect 'copilot-complete :to-have-been-called)
        (expect copilot--completion-initiated-p :to-be nil))))

  (describe "copilot-complete"
    :var (reply)
    (before-each
      (setq reply nil)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1 :and-call-fake
              (lambda (_conn _method _params &rest args)
                (setq reply (plist-get args :success-fn))
                (list 1 nil))))

    (it "shows the reply when the buffer and point are unchanged"
      (with-temp-buffer
        (insert "foo")
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot-indent-offset-warning-disable t))
          (copilot-complete)
          (funcall reply [(:insertText "foo()"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 3)))])
          (expect (copilot-current-completion) :to-equal "()"))))

    (it "drops a reply that arrives after point moved"
      (with-temp-buffer
        (insert "foo\nbar")
        (goto-char 4)
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot-indent-offset-warning-disable t))
          (copilot-complete)
          (goto-char (point-max))
          (funcall reply [(:insertText "foo()"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 3)))])
          (expect (copilot--overlay-visible) :not :to-be-truthy)
          (copilot-accept-completion)
          (expect (buffer-string) :to-equal "foo\nbar"))))

    (it "drops a reply that arrives after copilot-mode was turned off"
      (with-temp-buffer
        (insert "foo")
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot-indent-offset-warning-disable t))
          (copilot-mode 1)
          (copilot-complete)
          (copilot-mode -1)
          (funcall reply [(:insertText "foo()"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 3)))])
          (expect (copilot--overlay-visible) :not :to-be-truthy))))

    (it "asks again instead of cycling items fetched before a typed char"
      (with-temp-buffer
        (insert "foo")
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot-indent-offset-warning-disable t))
          (copilot-complete)
          (funcall reply [(:insertText "foo(a)"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 3)))
                          (:insertText "foo(b)"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 3)))])
          ;; As after the command that requested it.
          (setq copilot--completion-initiated-p nil)
          ;; Type the suggestion's first char: the overlay just shrinks.
          (let ((last-command-event ?\()
                (this-command 'self-insert-command))
            (self-insert-command 1)
            (copilot--post-command))
          (expect (copilot-current-completion) :to-equal "a)")
          (copilot-next-completion)
          (expect 'jsonrpc--async-request-1 :to-have-been-called-times 2)
          (expect (buffer-string) :to-equal "foo(")
          (funcall reply [(:insertText "foo(a)"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 4)))
                          (:insertText "foo(b)"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 4)))])
          ;; The new items come in already cycled once.
          (expect (copilot-current-completion) :to-equal "b)")
          (copilot-accept-completion)
          (expect (buffer-string) :to-equal "foo(b)"))))

    (it "asks again instead of cycling items fetched before a partial accept"
      (with-temp-buffer
        (insert "x = ")
        (let ((copilot--connection t)
              (copilot--opened-buffers nil)
              (copilot-indent-offset-warning-disable t))
          (copilot-complete)
          (funcall reply [(:insertText "x = foo + bar"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 4)))
                          (:insertText "x = foo * baz"
                           :range (:start (:line 0 :character 0)
                                   :end (:line 0 :character 4)))])
          (copilot-accept-completion-by-word)
          (expect (buffer-string) :to-equal "x = foo")
          (copilot-next-completion)
          (expect 'jsonrpc--async-request-1 :to-have-been-called-times 2)
          (copilot-accept-completion)
          (expect (buffer-string) :to-equal "x = foo + bar")))))

  ;;
  ;; Native installation helpers
  ;;

  (describe "copilot--system-arch"
    (it "returns a non-nil string"
      (expect (copilot--system-arch) :to-be-truthy))

    (it "returns arm64 or x64"
      (expect (copilot--system-arch) :to-match "\\`\\(arm64\\|x64\\)\\'"))

    (it "recognizes Apple Silicon as named by Emacs 27"
      ;; Its config.guess predates arm64 Macs and keeps `uname -p'.
      (let ((system-configuration "arm-apple-darwin20.3.0"))
        (expect (copilot--system-arch) :to-equal "arm64")))

    (it "rejects 32-bit ARM"
      (let ((system-configuration "armv7l-unknown-linux-gnueabihf"))
        (expect (copilot--system-arch) :to-throw 'error))))

  (describe "copilot--native-platform"
    (it "returns a string matching os-arch pattern"
      (expect (copilot--native-platform) :to-match "\\`\\(darwin\\|linux\\|win32\\)-\\(arm64\\|x64\\)\\'")))

  (describe "copilot--native-binary-name"
    (it "returns copilot-language-server on unix"
      (let ((system-type 'darwin))
        (expect (copilot--native-binary-name) :to-equal "copilot-language-server")))

    (it "returns copilot-language-server.exe on windows"
      (let ((system-type 'windows-nt))
        (expect (copilot--native-binary-name) :to-equal "copilot-language-server.exe"))))

  (describe "copilot--install-server-native"
    :var (install-dir registry-urls downloads host-system-type)
    (before-each
      (setq install-dir (make-temp-file "copilot-install" t)
            registry-urls nil
            downloads nil
            host-system-type system-type)
      (spy-on 'executable-find :and-return-value "/usr/bin/tar")
      ;; The registry as it is since 1.366.0: the main package ships
      ;; only the Node.js server, and each platform's binary comes in a
      ;; package of its own, e.g. @github/copilot-language-server-linux-x64.
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (url &rest _)
                (push url registry-urls)
                (string-match "registry\\.npmjs\\.org/\\(.+\\)/[^/]+\\'" url)
                (let ((name (match-string 1 url)))
                  (with-current-buffer (generate-new-buffer " *npm-registry*")
                    (insert "HTTP/1.1 200 OK\nContent-Type: application/json\n\n"
                            (format "{\"name\": \"%s\", \"version\": \"1.579.0\", \
\"dist\": {\"tarball\": \"https://registry.npmjs.org/%s/-/pkg-1.579.0.tgz\"}}"
                                    name name))
                    (current-buffer)))))
      ;; Remember where each tarball came from, so the fake tar can
      ;; unpack the matching package layout.
      (spy-on 'url-copy-file :and-call-fake
              (lambda (url file &rest _)
                (push (cons file url) downloads)))
      (spy-on 'call-process :and-call-fake
              (lambda (_program _infile _buffer _display &rest args)
                (let* ((url (alist-get (nth 1 args) downloads nil nil #'equal))
                       (dir (file-name-concat (nth 3 args) "package"))
                       ;; Writing a file computes its lock file name the
                       ;; host's way, which breaks under a faked Windows.
                       (system-type host-system-type))
                  (make-directory dir t)
                  (with-temp-file (file-name-concat dir "package.json")
                    (insert "{\n    \"version\": \"1.579.0\"\n}\n"))
                  (if (string-match "copilot-language-server-\\(win32\\)?[a-z0-9-]*/-/" url)
                      (with-temp-file (file-name-concat
                                       dir (if (match-beginning 1)
                                               "copilot-language-server.exe"
                                             "copilot-language-server"))
                        (insert "native binary"))
                    (make-directory (file-name-concat dir "dist") t))
                  0))))
    (after-each
      (delete-directory install-dir t))

    (it "installs the binary from the package for the platform"
      (let ((copilot-install-dir install-dir)
            (copilot-lsp-server-version nil)
            (system-type 'gnu/linux)
            (system-configuration "x86_64-pc-linux-gnu"))
        (copilot--install-server-native)
        (expect registry-urls :to-equal
                '("https://registry.npmjs.org/@github/copilot-language-server-linux-x64/latest"))
        (expect (spy-calls-args-for 'url-copy-file 0) :to-contain
                "https://registry.npmjs.org/@github/copilot-language-server-linux-x64/-/pkg-1.579.0.tgz")
        (expect (with-temp-buffer
                  (insert-file-contents
                   (file-name-concat install-dir "bin" "copilot-language-server"))
                  (buffer-string))
                :to-equal "native binary")
        (expect (copilot--install-dir-version) :to-equal "1.579.0")))

    (it "fetches the pinned version of the platform package"
      (let ((copilot-install-dir install-dir)
            (copilot-lsp-server-version "1.579.0")
            (system-type 'darwin)
            (system-configuration "aarch64-apple-darwin24.1.0"))
        (copilot--install-server-native)
        (expect registry-urls :to-equal
                '("https://registry.npmjs.org/@github/copilot-language-server-darwin-arm64/1.579.0"))
        (expect (file-exists-p
                 (file-name-concat install-dir "bin" "copilot-language-server"))
                :to-be-truthy)))

    (it "says which package lacks the pinned version"
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (with-current-buffer (generate-new-buffer " *npm-registry*")
                  (insert "HTTP/1.1 404 Not Found\n\n\"version not found: 1.350.0\"")
                  (current-buffer))))
      (let ((copilot-install-dir install-dir)
            (copilot-lsp-server-version "1.350.0")
            (system-type 'gnu/linux)
            (system-configuration "x86_64-pc-linux-gnu"))
        (expect (copilot--install-server-native)
                :to-throw 'error
                '("Could not determine the version of @github/copilot-language-server-linux-x64 from the npm registry: version not found: 1.350.0"))))

    (it "installs the Windows binary at the root of the install directory"
      (let ((copilot-install-dir install-dir)
            (copilot-lsp-server-version nil)
            (system-type 'windows-nt)
            (system-configuration "x86_64-w64-mingw32"))
        (copilot--install-server-native)
        (expect registry-urls :to-equal
                '("https://registry.npmjs.org/@github/copilot-language-server-win32-x64/latest"))
        (expect (file-exists-p
                 (file-name-concat install-dir "copilot-language-server.exe"))
                :to-be-truthy)
        (expect (copilot--install-dir-version) :to-equal "1.579.0"))))

  (describe "copilot--executable-version"
    (before-each
      (setq copilot--executable-version-cache nil))

    (it "parses the version from the executable's --version output"
      (spy-on 'copilot-server-executable :and-return-value "/opt/copilot-language-server")
      (spy-on 'call-process :and-call-fake
              (lambda (&rest _) (insert "1.504.0\n") 0))
      (expect (copilot--executable-version) :to-equal "1.504.0"))

    (it "returns nil when the executable exits non-zero"
      (spy-on 'copilot-server-executable :and-return-value "/opt/copilot-language-server")
      (spy-on 'call-process :and-call-fake
              (lambda (&rest _) (insert "boom\n") 1))
      (expect (copilot--executable-version) :to-be nil))

    (it "returns nil when no executable can be resolved"
      (spy-on 'copilot-server-executable :and-call-fake
              (lambda () (error "not installed")))
      (expect (copilot--executable-version) :to-be nil))

    (it "caches the result per executable path"
      (spy-on 'copilot-server-executable :and-return-value "/opt/copilot-language-server")
      (spy-on 'call-process :and-call-fake
              (lambda (&rest _) (insert "1.504.0\n") 0))
      (copilot--executable-version)
      (copilot--executable-version)
      (expect 'call-process :to-have-been-called-times 1))

    (it "queries again when the executable is upgraded in place"
      (let ((file (make-temp-file "copilot-language-server"))
            (version "1.533.0"))
        (unwind-protect
            (progn
              (spy-on 'copilot-server-executable :and-return-value file)
              (spy-on 'call-process :and-call-fake
                      (lambda (&rest _) (insert version "\n") 0))
              (expect (copilot--executable-version) :to-equal "1.533.0")
              ;; What a reinstall over the existing file looks like.
              (setq version "1.551.2")
              (set-file-times file (time-add (current-time) 60))
              (expect (copilot--executable-version) :to-equal "1.551.2"))
          (delete-file file))))

    (it "does not cache a failed query"
      (let ((exit 1))
        (spy-on 'copilot-server-executable :and-return-value "/opt/copilot-language-server")
        (spy-on 'call-process :and-call-fake
                (lambda (&rest _) (insert "1.504.0\n") exit))
        (expect (copilot--executable-version) :to-be nil)
        (setq exit 0)
        (expect (copilot--executable-version) :to-equal "1.504.0")))

    (it "runs the server the way it is started"
      (let ((copilot-server-args '("--stdio" "--debug"))
            (copilot-node-executable "/opt/node22/bin/node")
            (copilot-server-environment '("NODE_EXTRA_CA_CERTS=/etc/ca.pem"))
            (path nil)
            (ca nil))
        (spy-on 'copilot-server-executable :and-return-value "/opt/copilot-language-server")
        (spy-on 'call-process :and-call-fake
                (lambda (&rest _)
                  (setq path (getenv "PATH")
                        ca (getenv "NODE_EXTRA_CA_CERTS"))
                  (insert "1.504.0\n")
                  0))
        (copilot--executable-version)
        (expect (nthcdr 4 (spy-calls-args-for 'call-process 0))
                :to-equal '("--debug" "--version"))
        (expect ca :to-equal "/etc/ca.pem")
        (expect path :to-match
                (concat "\\`" (regexp-quote
                                 (file-name-directory
                                  (expand-file-name copilot-node-executable))))))))

  (describe "copilot-installed-version"
    (it "prefers the resolved executable version"
      (spy-on 'copilot--executable-version :and-return-value "1.504.0")
      (spy-on 'copilot--install-dir-version :and-return-value "1.272.0")
      (expect (copilot-installed-version) :to-equal "1.504.0"))

    (it "falls back to the install-dir version when the executable is unavailable"
      (spy-on 'copilot--executable-version :and-return-value nil)
      (spy-on 'copilot--install-dir-version :and-return-value "1.272.0")
      (expect (copilot-installed-version) :to-equal "1.272.0"))

    (it "returns nil when no version can be determined"
      (spy-on 'copilot--executable-version :and-return-value nil)
      (spy-on 'copilot--install-dir-version :and-return-value nil)
      (expect (copilot-installed-version) :to-be nil)))

  (describe "copilot-diagnose"
    :var (request-uri)
    (before-each
      (setq request-uri nil)
      (spy-on 'copilot--shutdown-server)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1 :and-call-fake
              (lambda (_conn _method params &rest _)
                (setq request-uri (plist-get (plist-get params :textDocument)
                                             :uri))
                (list 1))))

    (it "tests with the current buffer, opening it even if not displayed"
      (let ((buf (generate-new-buffer "diagnose-test")))
        (unwind-protect
            (with-current-buffer buf
              (let ((copilot--opened-buffers nil)
                    (copilot--connection t))
                (copilot-diagnose)
                (expect copilot-mode :to-be-truthy)
                (expect copilot--opened-buffers :to-equal (list buf))
                (expect request-uri :to-equal (copilot--get-uri))
                (copilot-mode -1)))
          (kill-buffer buf))))

    (it "leaves copilot-mode off in Copilot's own buffers"
      (let ((buf (get-buffer-create "*copilot-chat*")))
        (unwind-protect
            (with-current-buffer buf
              (let ((copilot--opened-buffers nil)
                    (copilot--connection t))
                (copilot-diagnose)
                (expect copilot-mode :not :to-be-truthy)
                (expect (memq buf copilot--opened-buffers) :not :to-be-truthy)
                (expect request-uri :not :to-equal (copilot--get-uri))))
          (kill-buffer buf)))))

  (describe "copilot--path-to-uri"
    (it "creates a file URI for unix paths"
      (expect (copilot--path-to-uri "/home/user/project")
              :to-match "^file:///home/user/project"))

    (it "percent-encodes characters that would end the path"
      (expect (copilot--path-to-uri "/home/u/C#/a b/100%/x?.cs")
              :to-equal "file:///home/u/C%23/a%20b/100%25/x%3F.cs"))

    (it "percent-encodes non-ASCII characters as UTF-8"
      (expect (copilot--path-to-uri "/home/u/café/a.py")
              :to-equal "file:///home/u/caf%C3%A9/a.py"))

    (it "keeps the drive letter of a Windows path"
      (let ((system-type 'windows-nt))
        (expect (copilot--path-to-uri "c:/Users/me/a b.py")
                :to-equal "file:///c:/Users/me/a%20b.py"))))

  (describe "copilot--uri-to-path"
    (it "round-trips paths with reserved characters"
      (let ((path "/home/u/C#/100%/x?.cs"))
        (expect (copilot--uri-to-path (copilot--path-to-uri path))
                :to-equal path)))

    (it "decodes UTF-8 into a multibyte path"
      (let ((path (copilot--uri-to-path "file:///home/u/caf%C3%A9/na%C3%AFve.py")))
        (expect path :to-equal "/home/u/café/naïve.py")
        (expect (multibyte-string-p path) :to-be-truthy)))

    (it "drops the slash before a Windows drive letter"
      (let ((system-type 'windows-nt))
        (expect (copilot--uri-to-path "file:///c:/Users/me/a%20b.py")
                :to-equal "c:/Users/me/a b.py")))

    (it "returns non-file URIs unchanged"
      (expect (copilot--uri-to-path "untitled:Untitled-1")
              :to-equal "untitled:Untitled-1")))

  (describe "copilot--ensure-doc-open"
    (it "sends didOpen when buffer is not yet registered"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(+ 1 2)")
        (let ((copilot--opened-buffers nil)
              (copilot--connection t))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (copilot--ensure-doc-open)
          (expect (seq-contains-p copilot--opened-buffers (current-buffer))
                  :to-be-truthy)
          ;; Should have sent textDocument/didOpen
          (let ((calls (spy-calls-all-args 'jsonrpc-notify)))
            (expect (cl-some (lambda (args) (eq (nth 1 args) 'textDocument/didOpen))
                             calls)
                    :to-be-truthy)))))

    (it "is a no-op when buffer is already registered"
      (with-temp-buffer
        (setq copilot--doc-uri (copilot--get-uri))
        (let ((copilot--opened-buffers (list (current-buffer)))
              (copilot--connection t))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (copilot--ensure-doc-open)
          (expect 'jsonrpc-notify :not :to-have-been-called))))

    (describe "after the buffer's URI changes"
      :var (uris)
      (before-each
        (spy-on 'copilot--connection-alivep :and-return-value t)
        (spy-on 'copilot--workspace-root)
        (spy-on 'jsonrpc-notify)
        (setq uris (lambda ()
                     (mapcar (lambda (args)
                               (list (nth 1 args)
                                     (plist-get (plist-get (nth 2 args)
                                                           :textDocument)
                                                :uri)))
                             (spy-calls-all-args 'jsonrpc-notify)))))

      (it "closes the old document and opens the new one"
        (with-temp-buffer
          (let ((copilot--opened-buffers nil)
                (copilot--connection t)
                (old-uri (copilot--get-uri)))
            (copilot--ensure-doc-open)
            ;; Like the first save of a buffer that visited no file.
            (setq buffer-file-name (expand-file-name "/tmp/project/new.py"))
            (copilot--ensure-doc-open)
            (expect (funcall uris)
                    :to-equal `((textDocument/didOpen ,old-uri)
                                (textDocument/didClose ,old-uri)
                                (textDocument/didOpen ,(copilot--get-uri))))
            (setq buffer-file-name nil))))

      (it "reopens a renamed buffer on focus"
        (with-temp-buffer
          (let ((copilot--opened-buffers nil)
                (copilot--connection t)
                (copilot-mode t))
            (copilot--ensure-doc-open)
            (rename-buffer (generate-new-buffer-name "renamed"))
            (copilot--on-doc-focus (selected-window))
            (expect (mapcar #'car (funcall uris))
                    :to-equal '(textDocument/didOpen textDocument/didClose
                                textDocument/didOpen)))))

      (it "sends no didChange under either URI until it is reopened"
        (with-temp-buffer
          (let ((copilot--opened-buffers nil)
                (copilot--connection t)
                (tracker (track-changes-register #'ignore)))
            (copilot--ensure-doc-open)
            (rename-buffer (generate-new-buffer-name "renamed"))
            (insert "x")
            (copilot--track-changes-signal tracker)
            (expect (mapcar #'car (funcall uris))
                    :to-equal '(textDocument/didOpen)))))

      (it "is closed under the URI it was opened with"
        (with-temp-buffer
          (let ((copilot--opened-buffers nil)
                (copilot--connection t)
                (old-uri (copilot--get-uri)))
            (copilot--ensure-doc-open)
            (rename-buffer (generate-new-buffer-name "renamed"))
            (copilot--on-doc-close)
            (expect (cadr (funcall uris))
                    :to-equal `(textDocument/didClose ,old-uri))))))))

;;
;; copilot-balancer
;;

(describe "copilot-balancer"
  (describe "copilot-balancer-trim-closing-pairs-at-end"
    (it "trims trailing closing parens"
      (expect (copilot-balancer-trim-closing-pairs-at-end "foo))") :to-equal "foo"))

    (it "trims mixed trailing closers"
      (expect (copilot-balancer-trim-closing-pairs-at-end "bar)}]") :to-equal "bar"))

    (it "preserves string with no trailing closers"
      (expect (copilot-balancer-trim-closing-pairs-at-end "hello") :to-equal "hello"))

    (it "does not trim escaped closers"
      (expect (copilot-balancer-trim-closing-pairs-at-end "foo\\)") :to-equal "foo\\)"))

    (it "does not trim trailing double quotes"
      (expect (copilot-balancer-trim-closing-pairs-at-end "foo\"") :to-equal "foo\"")))

  (describe "copilot-balancer-fix-completion"
    (it "passes through completion in non-lisp modes"
      (with-temp-buffer
        (text-mode)
        (insert "hello ")
        (let ((result (copilot-balancer-fix-completion (point) (point) "world")))
          (expect (nth 2 result) :to-equal "world"))))

    (it "passes through when balancer is disabled"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  (bar")
        (let ((copilot-enable-parentheses-balancer nil))
          (let ((result (copilot-balancer-fix-completion (point) (point) "")))
            (expect (nth 2 result) :to-equal "")))))

    (it "balances parentheses in emacs-lisp-mode"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  (message \"hello\"")
        (let ((result (copilot-balancer-fix-completion (point) (point) "")))
          ;; The balancer should add closing parens
          (expect (nth 2 result) :to-match ")"))))

    (it "handles already-balanced completion"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  ")
        (let* ((completion "(bar))")
               (result (copilot-balancer-fix-completion (point) (point) completion)))
          ;; Should return something reasonable
          (expect (nth 2 result) :to-be-truthy))))

    (it "ignores parens inside comments"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  ;; a stray (\n  (bar")
        (let ((result (copilot-balancer-fix-completion (point) (point) "")))
          ;; Should close (bar and (defun, not the comment paren
          (expect (nth 2 result) :to-equal "))"))))

    (it "ignores parens inside strings"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  (message \"(\"")
        (let ((result (copilot-balancer-fix-completion (point) (point) "")))
          ;; Should close (message and (defun, not the string paren
          (expect (nth 2 result) :to-equal "))"))))

    (it "handles mixed bracket types"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(let ([a 1]")
        (let ((result (copilot-balancer-fix-completion (point) (point) "")))
          ;; [a 1] is balanced; two ( remain unmatched
          (expect (nth 2 result) :to-equal "))"))))

    (it "accounts for closers in suffix"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun foo ()\n  (bar")
        (save-excursion (insert "))\n"))
        (let ((result (copilot-balancer-fix-completion (point) (point) "")))
          ;; Suffix already has the closing parens, no extras needed
          (expect (nth 2 result) :to-equal ""))))

    (it "strips redundant closers when suffix has them"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun add (a ")
        (save-excursion (insert "))\n"))
        (let ((result (copilot-balancer-fix-completion (point) (point) "b))")))
          ;; Suffix )) already closes both parens; trimmed completion is just "b"
          (expect (nth 2 result) :to-equal "b"))))

    (it "keeps comment closers when server uses a replacement range"
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert ";; (require cl-)")
        (search-backward ")")
        ;; As `copilot--show-completion' passes it: the insert text, minus
        ;; the prefix the line already has, carries the replaced closer.
        (let* ((start (point))
               (end (1+ start))
               (result (copilot-balancer-fix-completion start end "lib)")))
          (expect (nth 2 result) :to-equal "lib)"))))))

(describe "copilot-balancer in strings and comments"
  (it "keeps a closer that ends a comment"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  ;; Returns nil ")
      (save-excursion (insert "\n  nil)\n"))
      (expect (nth 2 (copilot-balancer-fix-completion (point) (point) "(see `g')"))
              :to-equal "(see `g')")))

  (it "keeps a closer inside a string"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  (message \"smile ")
      (save-excursion (insert "\"))\n"))
      (expect (nth 2 (copilot-balancer-fix-completion (point) (point) ":)"))
              :to-equal ":)")))

  (it "adds no closers to an unfinished docstring"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  \"Return the ")
      (expect (nth 2 (copilot-balancer-fix-completion (point) (point) "value of foo."))
              :to-equal "value of foo.")))

  (it "adds no closers to a comment in an unfinished form"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  ;; Returns ")
      (expect (nth 2 (copilot-balancer-fix-completion (point) (point) "the answer"))
              :to-equal "the answer")))

  (it "still balances a completion that closes the string it starts in"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  (message \"hi")
      (expect (nth 2 (copilot-balancer-fix-completion (point) (point) "\")))))"))
              :to-equal "\"))")))

  (it "still balances code after a string with parens in it"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  ")
      (save-excursion (insert ")\n"))
      (expect (nth 2 (copilot-balancer-fix-completion
                      (point) (point) "(message \"(%d)\" 1))"))
              :to-equal "(message \"(%d)\" 1)"))))

  ;;
  ;; copilot-completion-map
  ;;

  (describe "copilot-completion-map"
    (it "binds TAB to accept the completion"
      (expect (keymap-lookup copilot-completion-map "TAB")
              :to-be 'copilot-accept-completion)
      (expect (keymap-lookup copilot-completion-map "<tab>")
              :to-be 'copilot-accept-completion))

    (it "binds C-TAB to accept by word"
      (expect (keymap-lookup copilot-completion-map "C-TAB")
              :to-be 'copilot-accept-completion-by-word)
      (expect (keymap-lookup copilot-completion-map "C-<tab>")
              :to-be 'copilot-accept-completion-by-word))

    (it "binds M-n/M-p to cycle completions"
      (expect (keymap-lookup copilot-completion-map "M-n")
              :to-be 'copilot-next-completion)
      (expect (keymap-lookup copilot-completion-map "M-p")
              :to-be 'copilot-previous-completion)))

  ;;
  ;; copilot-panel-accept-completion
  ;;

  (describe "copilot panel accept"
    ;; Render TEXT into the current buffer exactly as the `PanelSolution'
    ;; handler does: register it in the SHA table and splice it into a
    ;; heading + source block.  Recovery keys off the SHA, never the block.
    (defun copilot-test--panel-insert (text)
      (require 'org)
      (unless (hash-table-p copilot--panel-solutions)
        (setq copilot--panel-solutions (make-hash-table :test 'equal)))
      (let ((sha (secure-hash 'sha256 text)))
        (puthash sha text copilot--panel-solutions)
        (insert "* Solution\n"
                "  :PROPERTIES:\n"
                "  :SCORE: 0.9\n"
                "  :SHA: " sha "\n"
                "  :END:\n"
                "#+BEGIN_SRC emacs-lisp\n"
                text "\n#+END_SRC\n\n")))

    (it "extracts the solution text at the heading"
      (with-temp-buffer
        (org-mode)
        (copilot-test--panel-insert "(+ a b)")
        (goto-char (point-min))
        (expect (copilot--panel-solution-at-point) :to-equal "(+ a b)")))

    (it "extracts the solution when point is inside the src block"
      (with-temp-buffer
        (org-mode)
        (copilot-test--panel-insert "(+ a b)")
        (goto-char (point-min))
        (search-forward "(+ a b)")
        (expect (copilot--panel-solution-at-point) :to-equal "(+ a b)")))

    (it "round-trips a multi-line solution verbatim"
      (with-temp-buffer
        (org-mode)
        (let ((text "(defun add (a b)\n  (+ a b))"))
          (copilot-test--panel-insert text)
          (goto-char (point-min))
          (expect (copilot--panel-solution-at-point) :to-equal text))))

    (it "round-trips a solution containing a #+END_SRC line"
      ;; A naive re-parse of the Org block would treat the embedded
      ;; #+END_SRC as the terminator and silently truncate the text.
      (with-temp-buffer
        (org-mode)
        (let ((text "line1\n#+END_SRC\nline2"))
          (copilot-test--panel-insert text)
          (goto-char (point-min))
          (expect (copilot--panel-solution-at-point) :to-equal text))))

    (it "round-trips a solution whose lines look like Org headings"
      ;; A naive re-parse would see these as headings and fail to find a
      ;; src block, refusing to accept the (perfectly valid) solution.
      (with-temp-buffer
        (org-mode)
        (let ((text "* item one\n* item two"))
          (copilot-test--panel-insert text)
          (goto-char (point-min))
          (expect (copilot--panel-solution-at-point) :to-equal text))))

    (it "returns nil when point is not on a solution"
      (with-temp-buffer
        (org-mode)
        (setq copilot--panel-solutions (make-hash-table :test 'equal))
        (insert "No solutions yet.\n")
        (goto-char (point-min))
        (expect (copilot--panel-solution-at-point) :to-be nil)))

    (it "returns nil when no solutions have been recorded"
      (with-temp-buffer
        (org-mode)
        (setq copilot--panel-solutions nil)
        (insert "* Solution\n  :PROPERTIES:\n  :SHA: abc\n  :END:\n")
        (goto-char (point-min))
        (expect (copilot--panel-solution-at-point) :to-be nil)))

    (it "inserts the solution into the originating buffer at the marker"
      (let ((target (generate-new-buffer "copilot-panel-target"))
            (panel (get-buffer-create "*copilot-panel*"))
            (marker nil))
        (unwind-protect
            (progn
              (with-current-buffer target
                (insert "prefix ")
                (setq marker (point-marker))
                (insert " suffix"))
              (with-current-buffer panel
                (org-mode)
                (copilot-panel-mode)
                (copilot-test--panel-insert "(+ a b)")
                (setq copilot--panel-target marker)
                (goto-char (point-min))
                (switch-to-buffer panel)
                (copilot-panel-accept-completion))
              (expect (with-current-buffer target (buffer-string))
                      :to-equal "prefix (+ a b) suffix"))
          (kill-buffer target)
          (when (buffer-live-p panel) (kill-buffer panel)))))

    (it "errors when the origin buffer is gone"
      (with-temp-buffer
        (org-mode)
        (copilot-test--panel-insert "(+ a b)")
        (goto-char (point-min))
        (setq-local copilot--panel-target nil)
        (expect (copilot-panel-accept-completion) :to-throw 'user-error)))

    (it "binds RET and C-c C-c to accept"
      (expect (keymap-lookup copilot-panel-mode-map "RET")
              :to-be 'copilot-panel-accept-completion)
      (expect (keymap-lookup copilot-panel-mode-map "C-c C-c")
              :to-be 'copilot-panel-accept-completion)))

  ;;
  ;; copilot-accept-completion
  ;;

  (describe "copilot-accept-completion"
    (it "accepts full completion"
      (with-temp-buffer
        (insert "(defun add (a ")
        (save-excursion (insert "))"))
        (spy-on 'copilot--notify)
        (spy-on 'copilot--async-request)
        (copilot--display-overlay-completion "b)" nil nil (point) (+ (point) 2))
        (copilot-accept-completion)
        (expect (buffer-string) :to-equal "(defun add (a b)")
        (expect (copilot--overlay-visible) :not :to-be-truthy)))

    (it "accepts completion by word"
      (with-temp-buffer
        (insert "(defun add (a ")
        (save-excursion (insert "))"))
        (spy-on 'copilot--notify)
        (spy-on 'copilot--async-request)
        (copilot--display-overlay-completion "b)\n  (+ a b))" nil nil (point) (+ (point) 2))
        (copilot-accept-completion-by-word)
        (expect (buffer-substring-no-properties (point-min) (point))
                :to-equal "(defun add (a b")
        (expect (copilot--overlay-visible) :to-be-truthy)
        (expect (overlay-get copilot--overlay 'completion)
                :to-equal ")\n  (+ a b))")))

    (it "accepts by word with replacement range"
      (with-temp-buffer
        (insert "(defun add (a ")
        (let ((start (point)))
          (save-excursion (insert "))"))
          (let ((end (+ start 2)))
            (spy-on 'copilot--notify)
            (spy-on 'copilot--async-request)
            (copilot--display-overlay-completion "b)\n  (+ a b))" nil nil start end)
            (copilot-accept-completion-by-word)
            ;; First word "b" inserted; replacement range "))" preserved
            (expect (buffer-substring-no-properties (point-min) (line-end-position))
                    :to-equal "(defun add (a b))")
            (expect (copilot--overlay-visible) :to-be-truthy)
            ;; Second accept-by-word inserts ")\n  (+ a", deletes "))"
            (copilot-accept-completion-by-word)
            (expect (buffer-string) :to-equal "(defun add (a b)\n  (+ a))")))))

    (it "accepts by word with replacement range and trailing text"
      (with-temp-buffer
        (insert "(let ((x ")
        (let ((start (point)))
          (save-excursion (insert ")) ; trailing"))
          (let ((end (+ start 2)))
            (spy-on 'copilot--notify)
            (spy-on 'copilot--async-request)
            (copilot--display-overlay-completion "(+ 1 2)" nil nil start end)
            (copilot-accept-completion-by-word)
            ;; forward-word on "(+ 1 2)" skips "(+ " then matches "1" -> "(+ 1"
            ;; Replacement range "))" preserved, trailing text intact
            (expect (buffer-string) :to-equal "(let ((x (+ 1)) ; trailing")
            (expect (copilot--overlay-visible) :to-be-truthy)
            ;; Second accept inserts " 2", remaining ")" shown as overlay
            (copilot-accept-completion-by-word)
            (expect (buffer-string) :to-equal "(let ((x (+ 1 2)) ; trailing"))))))

(describe "copilot completion overlay"
  (describe "and edits under it"
    (before-each
      (spy-on 'copilot--notify))

    (it "goes away when other code inserts text at a ghost at end of line"
      (with-temp-buffer
        (insert "\n# Please enter the commit message\n")
        (goto-char (point-min))
        (copilot--display-overlay-completion "Fix" nil "Fix" (point) (point))
        (expect (copilot--overlay-visible) :to-be-truthy)
        ;; E.g. `copilot-chat-insert-commit-message' when the reply lands.
        (insert "Add the frobnicator")
        (expect (copilot--overlay-visible) :not :to-be-truthy)
        (expect (copilot-accept-completion) :not :to-be-truthy)
        (expect (buffer-substring (point-min) (line-end-position))
                :to-equal "Add the frobnicator")))

    (it "goes away when other code inserts text under a mid-line ghost"
      (with-temp-buffer
        (insert "foo(bar)\n")
        (goto-char 5)
        (copilot--display-overlay-completion "x, " nil "x, " (point) (point))
        (save-excursion (insert "INSERTED\n"))
        (expect (copilot--overlay-visible) :not :to-be-truthy)
        (expect (buffer-string) :to-equal "foo(INSERTED\nbar)\n")))

    (it "is left to vterm, which redraws the line under it after every input"
      (with-temp-buffer
        (setq major-mode 'vterm-mode)
        (insert "$ git sta\n")
        (goto-char 10)
        (copilot--display-overlay-completion "tus" nil "tus" (point) (point))
        ;; vterm rewrites the line from its process filter.
        (let ((this-command nil))
          (delete-region (line-beginning-position) (line-end-position))
          (insert "$ git sta"))
        (expect (copilot--overlay-visible) :to-be-truthy)))

    (it "stays while the user types the completion's next character"
      (with-temp-buffer
        (insert "foo")
        (copilot--display-overlay-completion "(a)" nil "foo(a)" (point) (point))
        (let ((last-command-event ?\()
              (this-command 'self-insert-command))
          (self-insert-command 1)
          (copilot--post-command))
        (expect (buffer-string) :to-equal "foo(")
        (expect (copilot-current-completion) :to-equal "a)")))

    (it "stays when electric-pair-mode closes the character typed"
      (with-temp-buffer
        (electric-pair-local-mode 1)
        (insert "foo")
        (copilot--display-overlay-completion "(a)" nil "foo(a)" (point) (point))
        (let ((last-command-event ?\()
              (this-command 'self-insert-command))
          (self-insert-command 1)
          (copilot--post-command))
        (expect (buffer-string) :to-equal "foo()")
        (expect (copilot-current-completion) :to-equal "a)")
        (spy-on 'copilot--async-request)
        (copilot-accept-completion)
        (expect (buffer-string) :to-equal "foo(a)"))))

  (describe "in overwrite-mode"
    (before-each
      (spy-on 'copilot--notify))

    (it "lets a typed char replace one char of a mid-line suggestion's line"
      (with-temp-buffer
        (insert "x = ")
        (save-excursion (insert "old"))
        (overwrite-mode 1)
        (copilot--display-overlay-completion "abc" nil "x = abc" (point) (point))
        (let ((last-command-event ?a)
              (this-command 'self-insert-command))
          (copilot--pre-command)
          (self-insert-command 1)
          (copilot--post-command))
        (expect (buffer-string) :to-equal "x = ald")
        (expect (copilot--overlay-visible) :not :to-be-truthy)))

    (it "still types through a suggestion at the end of a line"
      (with-temp-buffer
        (insert "x = ")
        (overwrite-mode 1)
        (copilot--display-overlay-completion "abc" nil "x = abc" (point) (point))
        (let ((last-command-event ?a)
              (this-command 'self-insert-command))
          (copilot--pre-command)
          (self-insert-command 1)
          (copilot--post-command))
        (expect (buffer-string) :to-equal "x = a")
        (expect (copilot-current-completion) :to-equal "bc")))))

;;; copilot-test.el ends here
