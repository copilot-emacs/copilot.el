;;; copilot.el --- An Emacs plugin for GitHub Copilot -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2026 copilot-emacs maintainers

;; Author: zerol <z@zerol.me>
;; Maintainer: Bozhidar Batsov <bozhidar@batsov.dev>
;; URL: https://github.com/copilot-emacs/copilot.el
;; Package-Requires: ((emacs "27.2") (editorconfig "0.8.2") (jsonrpc "1.0.14") (compat "30") (track-changes "1.4"))
;; Version: 0.10.2
;; Keywords: convenience copilot

;; The MIT License (MIT)

;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:

;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.

;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; An Emacs plugin for GitHub Copilot

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'compile)
(require 'json)
(require 'jsonrpc)
(require 'subr-x)
(require 'url)

(require 'editorconfig)
(require 'track-changes)

(require 'copilot-balancer)

(defgroup copilot nil
  "Copilot."
  :group 'completion
  :prefix "copilot-")

(defcustom copilot-idle-delay 0
  "Time in seconds to wait before starting completion.

Complete immediately if set to 0.
Disable idle completion if set to nil."
  :type '(choice
          (number :tag "Seconds of delay")
          (const :tag "Idle completion disabled" nil))
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-network-proxy nil
  "Network proxy to use for Copilot.

Nil means no proxy.
Format: \='(:host \"127.0.0.1\" :port 80 :username \"username\"
            :password \"password\")
Username and password are optional.

If you are using a MITM proxy which intercepts TLS connections, you may need
to disable TLS verification.  This can be done by setting a pair
':rejectUnauthorized :json-false' in the proxy plist.  For example:

  (:host \"127.0.0.1\" :port 80 :rejectUnauthorized :json-false)

Nil leaves the server to the proxy in its environment's HTTPS_PROXY or
HTTP_PROXY, if any.  Change the value with `setopt' or `customize' to
have a running server pick it up; a plain `setq' takes effect when the
server next starts."
  :type '(plist :tag "Uncheck all to disable proxy" :key-type symbol)
  :options '((:host string) (:port integer) (:username string) (:password string))
  :set #'copilot--lsp-settings-changed
  ;; Don't run the setter while loading: it calls functions defined below.
  :initialize #'custom-initialize-default
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-log-max 0
  "Max size of the `*copilot events*' jsonrpc events buffer.
This buffer records all JSON-RPC traffic between Emacs and the Copilot
language server, which is useful for debugging protocol-level issues.
Set to a positive integer (e.g. 1000) to enable, 0 to disable, or nil
for unlimited size.  Enabling event logging may slightly affect
performance."
  :group 'copilot
  :type '(choice (integer :tag "Maximum size (0 disables)")
                 (const :tag "Unlimited" nil))
  :package-version '(copilot . "0.1"))

(defcustom copilot-server-args '("--stdio")
  "Additional arguments to pass to the Copilot server."
  :group 'copilot
  :type '(repeat string)
  :package-version '(copilot . "0.1"))

(defcustom copilot-max-char 1000000
  "Largest buffer size, in characters, that `global-copilot-mode' turns on in.
The language server gets whole buffers, and sending it a large one
stalls Emacs for a moment.  -1 means no limit.  `copilot-mode' turned
on by hand works in a buffer of any size."
  :group 'copilot
  :type 'integer
  :package-version '(copilot . "0.11.0"))

(defcustom copilot-clear-overlay-ignore-commands nil
  "List of commands that should not clear the overlay when called."
  :group 'copilot
  :type '(repeat function)
  :package-version '(copilot . "0.1"))

(defconst copilot--hardcoded-clear-overlay-ignore-commands
  '(universal-argument digit-argument negative-argument universal-argument-more)
  "Hardcoded list of commands that should not clear the overlay.")

(defcustom copilot-clear-overlay-on-commands '(beginning-of-visual-line)
  "Commands that must clear the Copilot overlay before execution."
  :group 'copilot
  :type '(repeat function)
  :package-version '(copilot . "0.4"))

(defcustom copilot-indent-offset-warning-disable nil
  "Disable indentation warnings.

Warning occurs when the function `copilot--infer-indentation-offset' cannot
find indentation offset."
  :group 'copilot
  :type 'boolean
  :package-version '(copilot . "0.1"))

(defcustom copilot-max-char-warning-disable nil
  "Obsolete: there is no warning about a buffer's size any more."
  :group 'copilot
  :type 'boolean
  :package-version '(copilot . "0.1"))

(make-obsolete-variable 'copilot-max-char-warning-disable
                        "there is no warning about a buffer's size any more."
                        "0.11.0")

(defcustom copilot-show-code-references t
  "When non-nil, report when a suggestion matches public code.
GitHub Copilot can detect when a suggestion closely matches publicly
available code.  GitHub calls such matches \"code references\"; when
enabled, they are announced in the echo area and collected, with their
licenses and source URLs, in the `*copilot-code-references*' buffer (see
`copilot-list-code-references').

Note that these are GitHub's public-code references and have nothing to
do with Emacs `xref' (cross-references to definitions and uses)."
  :group 'copilot
  :type 'boolean
  :package-version '(copilot . "0.7"))

(define-obsolete-variable-alias 'copilot-show-code-citations
  'copilot-show-code-references "0.8.0")

(defcustom copilot-enable-parentheses-balancer t
  "Whether to post-process completions to balance parentheses in Lisp modes.
When non-nil, completions in Lisp modes are adjusted to ensure that
parentheses remain balanced within the surrounding top-level form.
Set to nil to use completions from the server verbatim."
  :type 'boolean
  :group 'copilot
  :package-version '(copilot . "0.4"))

(defcustom copilot-indentation-alist
  (append '((emacs-lisp-mode lisp-indent-offset)
            (latex-mode tex-indent-basic)
            (lisp-mode lisp-indent-offset)
            (nxml-mode nxml-child-indent)
            (python-mode python-indent py-indent-offset python-indent-offset)
            (python-ts-mode python-indent py-indent-offset python-indent-offset)
            (web-mode web-mode-markup-indent-offset web-mode-html-offset))
          editorconfig-indentation-alist)
  "Alist of `major-mode' to indentation map with optional fallbacks."
  :type '(alist :key-type symbol
                :value-type (choice (repeat (choice integer symbol))
                                    function))
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defconst copilot-server-package-name "@github/copilot-language-server"
  "The name of the package to install copilot server.")

(defcustom copilot-install-dir (expand-file-name
                                (locate-user-emacs-file (file-name-concat ".cache" "copilot")))
  "Directory in which the servers will be installed."
  :risky t
  :type 'directory
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-server-executable "copilot-language-server"
  "The executable of copilot server."
  :type 'string
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-node-executable nil
  "Node.js executable to run the server and npm with, or nil.
The npm-installed server and npm itself both start through `env node',
so they run whichever `node' comes first on PATH.  Set this when that
one is too old for the server, say an nvm default pinned to an old
release: its directory is then put first on PATH for the server process
and for `copilot-install-server'.  When nil, PATH is left alone.  The
native server binary doesn't need Node."
  :type '(choice (const :tag "Node on PATH" nil) file)
  :risky t
  :group 'copilot
  :package-version '(copilot . "0.10"))

(defcustom copilot-server-environment nil
  "Extra environment variables for the Copilot server process.
Each element is a \"VAR=VALUE\" string, as in `process-environment',
and takes precedence over the environment Emacs passes down, though
`copilot-node-executable' still goes in front of PATH.  The server keeps
its GitHub credentials in $XDG_CONFIG_HOME/github-copilot, so an
absolute XDG_CONFIG_HOME per GitHub account keeps their sign-ins apart.
The value is read in the buffer that starts the server, and changes
apply the next time it starts; `copilot-diagnose' restarts it."
  :type '(repeat (string :tag "VAR=VALUE"))
  :risky t
  :group 'copilot
  :package-version '(copilot . "0.10"))

(defcustom copilot-lsp-server-version nil
  "Version of the Copilot language server to install, or nil for latest.
`copilot-install-server' installs this version.  When it is set,
starting the server warns if a different version is in use."
  :type '(choice (const :tag "Latest" nil)
                 (string :tag "Specific Version"))
  :group 'copilot
  :package-version '(copilot . "0.1"))

(define-obsolete-variable-alias 'copilot-version 'copilot-lsp-server-version "0.4.0")

(defun copilot--lsp-settings-changed (symbol value)
  "Notify the Copilot LSP that SYMBOL changed to VALUE.

This function will be called by the customization framework when the
`copilot-lsp-settings' (or another option that goes into the settings,
such as `copilot-network-proxy') is changed.  When changed with `setq',
then this function will not be called."
  (set-default symbol value)
  (copilot--notify-settings))

(defcustom copilot-lsp-settings nil
  "Settings for the Copilot LSP server.

This value will always be sent to the server when the server starts or the value
changes.  See
https://github.com/github/copilot-language-server-release?tab=readme-ov-file#configuration-management
for complete documentation.

To change the value of this variable, the customization framework provided by
Emacs must be used.  Either use `setopt' or `customize' to change the value.  If
the value was set without the customization mechanism, then the LSP has to be
manually restarted with `copilot-diagnose'.  Otherwise, the change will not be
applied.

For example to use GitHub Enterprise use the following configuration:
 '(:github-enterprise (:uri \"https://example.ghe.com\"))

Exchange the URI with the correct URI of your organization."
  :set #'copilot--lsp-settings-changed
  ;; Don't run the setter while loading: it calls functions defined below.
  :initialize #'custom-initialize-default
  :type 'sexp
  :group 'copilot
  :package-version '(copilot . "0.2"))

(defcustom copilot-completion-model nil
  "The completion model to use for Copilot suggestions.
When nil, the server's default model is used.
Use `M-x copilot-select-completion-model' to interactively choose
from available models."
  :set #'copilot--lsp-settings-changed
  ;; Don't run the setter while loading: it calls functions defined below.
  :initialize #'custom-initialize-default
  :type '(choice (const :tag "Default" nil)
                 (string :tag "Model ID"))
  :group 'copilot
  :package-version '(copilot . "0.4"))

(defcustom copilot-mcp-servers nil
  "Model Context Protocol servers to expose to Copilot agent mode.
The value is a map from server name to its definition, sent to the
language server so its tools become available in `copilot-chat' agent
mode (see `copilot-chat-use-agent-mode').  Each tool invocation still
prompts for confirmation unless auto-approved.

The map is most naturally written as a plist keyed by server name.  A
stdio server is launched from a command; an HTTP or SSE server is
reached at a URL:

  \\='(:fetch (:command \"uvx\" :args [\"mcp-server-fetch\"])
    :memory (:command \"npx\"
             :args [\"-y\" \"@modelcontextprotocol/server-memory\"]
             :env (:MEMORY_FILE_PATH \"/tmp/memory.json\"))
    :remote (:type \"http\" :url \"https://example.com/mcp/\"
             :headers (:Authorization \"Bearer TOKEN\")))

The value is serialized to JSON, so list-valued fields such as `:args'
must be vectors.  As with `copilot-lsp-settings', change this through
the customization framework (`setopt' or `customize') so the running
server is updated; a plain `setq' takes effect only on restart."
  :set #'copilot--lsp-settings-changed
  ;; Don't run the setter while loading: it calls functions defined below.
  :initialize #'custom-initialize-default
  :type 'sexp
  :group 'copilot
  :package-version '(copilot . "0.7"))

(defvar-local copilot--overlay nil
  "Overlay for Copilot completion.")

(defvar-local copilot--keymap-overlay nil
  "Overlay used to surround point and make copilot-completion-keymap activate.")

(defvar copilot-mode)

(defvar copilot--connection nil
  "Copilot server jsonrpc connection instance.")

(defvar copilot--enterprise-sent nil
  "Non-nil when the server was last sent a `github-enterprise' section.")

(defvar copilot--post-command-timer nil)
(defvar-local copilot--last-doc-version 0
  "The document version of the last completion.")
(defvar-local copilot--doc-version 0
  "The document version of the current buffer.
Incremented after each change.")

;;
;; Utility functions
;;

(defun copilot--buffer-changed ()
  "Return non-nil if the buffer has changed since last completion."
  (not (= copilot--last-doc-version copilot--doc-version)))

(defvar copilot--opened-buffers nil
  "List of buffers that have been opened in Copilot.")

(defvar copilot--workspace-folders nil
  "List of workspace folder URIs already reported to the server.")

(defvar copilot--status nil
  "Current server status from `didChangeStatus' notification.
Plist with keys :kind, :busy, and :message.")

(defvar copilot--reported-status nil
  "The last warning or error status logged, as (KIND . MESSAGE), or nil.
Kept apart from `copilot--status' because the server drops back to
Normal around every completion request, so a persisting warning would
otherwise look new each time it is re-sent.")

(defvar copilot--quota nil
  "Latest quota snapshot from the `copilot/quotaChange' notification.
A plist with keys such as :chat, :completions, :premium_interactions
\(each a snapshot plist with :percentRemaining and :unlimited),
:copilotPlan, and :canUpgradePlan.  Nil until the server reports it.

Note `:premium_interactions' is snake_case in the server payload even
though its siblings are camelCase; this matches the wire format.")

(defvar copilot--progress-sessions (make-hash-table :test 'equal)
  "Hash table of active progress sessions, keyed by token.
Each value is a plist with :title, :message, and :percentage.")

(defvar copilot--progress-tokens (make-hash-table :test 'equal)
  "Set of the progress tokens the server created, as hash table keys.
Only progress reported under these is shown in the mode line: the rest
reports on requests made with a token of the client's own (such as chat
turns), which the code that made them follows itself.")

(defun copilot--progress-lighter ()
  "Compute mode-line progress indicator from active sessions.
Returns nil when no active sessions.  Otherwise returns a string
like \"[title: message]\" or \"[title: 42%]\" from the most
recently updated session."
  (when (> (hash-table-count copilot--progress-sessions) 0)
    (let (latest)
      (maphash (lambda (_k v) (setq latest v)) copilot--progress-sessions)
      (let ((title (plist-get latest :title))
            (message (plist-get latest :message))
            (percentage (plist-get latest :percentage)))
        (cond
         ((stringp message) (format " [%s: %s]" title message))
         ((numberp percentage) (format " [%s: %d%%]" title percentage))
         (t (format " [%s]" title)))))))

(defun copilot--status-lighter ()
  "Compute the mode-line lighter string from `copilot--status'."
  (let ((kind (plist-get copilot--status :kind))
        (busy (plist-get copilot--status :busy))
        (progress (copilot--progress-lighter)))
    (concat
     (cond
      ((or (null kind) (and (equal kind "Normal") (not busy)))
       " Copilot")
      ((and (equal kind "Normal") busy)
       " Copilot*")
      ((equal kind "Warning")
       (propertize " Copilot:Warning" 'face 'warning))
      ((equal kind "Error")
       (propertize " Copilot:Error" 'face 'error))
      ((equal kind "Inactive")
       (propertize " Copilot:Inactive" 'face 'shadow))
      (t " Copilot"))
     progress)))

(defmacro copilot--dbind (pattern source &rest body)
  "Destructure SOURCE against plist PATTERN and eval BODY."
  (declare (indent 2))
  `(cl-destructuring-bind (&key ,@pattern &allow-other-keys) ,source
     ,@body))

(defun copilot--log (level format &rest args)
  "Log message with LEVEL, FORMAT and ARGS."
  (message "%s: %s" (propertize "Copilot" 'face
                                (pcase level
                                  ('error 'error)
                                  ('warning 'warning)
                                  ('info 'success)
                                  (_ 'warning)))
           (apply #'format format args)))

(defun copilot--mode-symbol (mode-name)
  "Infer the language for MODE-NAME."
  (thread-last
    mode-name
    (string-remove-suffix "-ts-mode")
    (string-remove-suffix "-mode")))

(defun copilot--string-common-prefix (str1 str2)
  "Find the common prefix of STR1 and STR2 directly."
  (let ((min-len (min (length str1) (length str2)))
        (i 0))
    (while (and (< i min-len)
                (= (aref str1 i) (aref str2 i)))
      (setq i (1+ i)))
    (substring str1 0 i)))

;;
;; Externals
;;

(declare-function vterm-delete-region "ext:vterm.el")
(declare-function vterm-insert "ext:vterm.el")
(declare-function org-sort-entries "ext:org.el")
(declare-function org-entry-get "ext:org.el")
(declare-function org-map-entries "ext:org.el")

;;
;;; Copilot Server Installation
;;

(defun copilot--install-dir-version ()
  "Return the server version installed under `copilot-install-dir'.
Read it from the `package.json' dropped by `copilot-install-server'.
Return nil when no installed package is found."
  (let ((possible-paths (list
                         (when (eq system-type 'windows-nt)
                           (file-name-concat copilot-install-dir "node_modules" copilot-server-package-name "package.json"))
                         (file-name-concat copilot-install-dir "lib" "node_modules" copilot-server-package-name "package.json")
                         (file-name-concat copilot-install-dir "lib64" "node_modules" copilot-server-package-name "package.json"))))
    (seq-some
     (lambda (path)
       (when (and path (file-exists-p path))
         (with-temp-buffer
           (insert-file-contents path)
           (save-match-data
             (when (re-search-forward "\"version\": \"\\([0-9]+\\.[0-9]+\\.[0-9]+\\)\"" nil t)
               (match-string 1))))))
     possible-paths)))

(defun copilot--system-arch ()
  "Return the npm-style architecture string for the current system.
Returns \"arm64\" for AArch64 systems or \"x64\" for x86-64 systems."
  (let ((config (or system-configuration "")))
    (cond
     ((string-match-p "aarch64" config) "arm64")
     ;; Emacs 27 builds report Apple Silicon as arm-apple-darwin, and
     ;; every ARM Mac is 64-bit.
     ((string-match-p "\\`arm-apple-darwin" config) "arm64")
     ((string-match-p "x86_64" config) "x64")
     (t (error "Unsupported architecture: %s" config)))))

(defun copilot--native-platform ()
  "Return the native platform string like \"darwin-arm64\".
Combines the OS type and architecture for selecting the correct
native binary from the npm package."
  (let ((os (pcase system-type
              ('darwin "darwin")
              ('gnu/linux "linux")
              ('windows-nt "win32")
              (_ (error "Unsupported OS: %s" system-type))))
        (arch (copilot--system-arch)))
    (format "%s-%s" os arch)))

(defun copilot--native-binary-name ()
  "Return the platform-specific binary filename for the Copilot server."
  (if (eq system-type 'windows-nt)
      "copilot-language-server.exe"
    "copilot-language-server"))

(defmacro copilot--with-local-directory (&rest body)
  "Run BODY with a local `default-directory'.
The server and its installer always run on this machine, so the remote
directory of a TRAMP buffer must not leak into executable lookups or
spawned processes."
  (declare (indent 0) (debug t))
  `(let ((default-directory (if (file-remote-p default-directory)
                                (expand-file-name "~/")
                              default-directory)))
     ,@body))

(defun copilot--node-directory ()
  "Return the directory of `copilot-node-executable', or nil when unset.
A bare name such as \"node\" is looked up on the variable `exec-path'
rather than expanded against `default-directory'."
  (when-let* ((node (and copilot-node-executable
                         (if (file-name-absolute-p copilot-node-executable)
                             (expand-file-name copilot-node-executable)
                           (executable-find copilot-node-executable)))))
    (file-name-directory node)))

(defmacro copilot--with-node-path (&rest body)
  "Run BODY with the directory of `copilot-node-executable' first on PATH.
Covers both the variable `exec-path', for executable lookups, and the
PATH handed to child processes, so that their `env node' picks the
configured Node."
  (declare (indent 0) (debug t))
  (let ((dir (make-symbol "node-dir")))
    `(let* ((,dir (copilot--node-directory))
            (exec-path (if ,dir (cons ,dir exec-path) exec-path))
            (process-environment
             (if ,dir
                 (cons (concat "PATH=" ,dir path-separator (getenv "PATH"))
                       process-environment)
               process-environment)))
       ,@body)))

(defmacro copilot--with-server-environment (&rest body)
  "Run BODY with the environment the Copilot server is started in.
That is `copilot-server-environment' in front of the inherited
environment, plus the PATH change of `copilot--with-node-path'."
  (declare (indent 0) (debug t))
  `(let ((process-environment (append copilot-server-environment
                                      process-environment)))
     (copilot--with-node-path
       ,@body)))

(defun copilot-server-executable ()
  "Return the location of the `copilot-server-executable' file.
The lookup is always local, even from a buffer visiting a remote file."
  (copilot--with-local-directory
    (cond
     ((and (file-name-absolute-p copilot-server-executable)
           (file-exists-p copilot-server-executable))
      copilot-server-executable)
     ((executable-find copilot-server-executable))
     (t
      (let ((path (file-name-concat copilot-install-dir
                                    (cond ((eq system-type 'windows-nt) "")
                                          (t "bin"))
                                    copilot-server-executable)))
        (or (executable-find path)
            (error "The package %s is not installed.  Unable to find %s"
                   copilot-server-package-name path)))))))

(defvar copilot--executable-version-cache nil
  "Cached version of the resolved Copilot server executable.
A cons cell of ((TRUENAME . MTIME) . VERSION).  Keying on the file the
executable resolves to and its modification time picks up a change to
`copilot-server-executable' as well as an upgrade in place (a reinstall,
a package manager upgrade or a Nix profile switch).  Cleared by
`copilot-uninstall-server'.")

(defun copilot--executable-version ()
  "Return the version reported by the resolved server executable.
Run the executable returned by `copilot-server-executable' with
`--version', the way the server itself is started (same arguments and
environment), and parse a semantic version from its output.  Return nil
when the executable cannot be found or run, or when its output has no
recognizable version.  A version found is cached in
`copilot--executable-version-cache'; a failure is not, so a later call
can still succeed."
  (when-let* ((executable (ignore-errors (copilot-server-executable)))
              (truename (file-truename executable))
              (key (cons truename
                         (file-attribute-modification-time
                          (file-attributes truename)))))
    (if (equal (car copilot--executable-version-cache) key)
        (cdr copilot--executable-version-cache)
      (let ((version
             (with-temp-buffer
               (when (ignore-errors
                       (eq 0 (copilot--with-server-environment
                               (apply #'call-process executable nil '(t nil) nil
                                      (append (remove "--stdio" copilot-server-args)
                                              '("--version"))))))
                 (goto-char (point-min))
                 (when (re-search-forward
                        "\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" nil t)
                   (match-string 1))))))
        (when version
          (setq copilot--executable-version-cache (cons key version)))
        version))))

(defun copilot-installed-version ()
  "Return the version of the copilot-language-server copilot.el will use.
Query the resolved `copilot-server-executable' with `--version', so the
reported version reflects the server actually in use even when
`copilot-server-executable' points to a binary outside
`copilot-install-dir' (for example one provided by the system
package manager).  Fall back to the package metadata under
`copilot-install-dir' when the executable cannot be queried.  Return
nil when no version can be determined."
  (or (copilot--executable-version)
      (copilot--install-dir-version)))

;; XXX: This function is modified from `lsp-mode'; see `lsp-async-start-process'
;; function for more information.
(defun copilot-async-start-process (callback error-callback &rest command)
  "Start async process COMMAND with CALLBACK and ERROR-CALLBACK."
  (with-current-buffer
      (compilation-start
       (mapconcat
        #'shell-quote-argument
        (seq-filter (lambda (cmd) cmd) command)
        " ")
       t
       (lambda (&rest _)
         (generate-new-buffer-name "*copilot-install-server*")))
    (view-mode +1)
    (add-hook
     'compilation-finish-functions
     (lambda (_buf status)
       (if (string= "finished\n" status)
           (when callback
             (condition-case err
                 (funcall callback)
               (error
                (funcall error-callback (error-message-string err)))))
         (when error-callback
           (funcall error-callback (string-trim-right status)))))
     nil t)))

(defun copilot--npm-registry-info (package)
  "Fetch the metadata of PACKAGE from the npm registry.
Ask for `copilot-lsp-server-version', or the latest version when that
is nil.  Return a plist with `:version' and `:tarball' keys."
  (let* ((url (if copilot-lsp-server-version
                  (format "https://registry.npmjs.org/%s/%s"
                          package copilot-lsp-server-version)
                (format "https://registry.npmjs.org/%s/latest"
                        package)))
         (buf (url-retrieve-synchronously url t)))
    (unless buf
      (error "Failed to fetch package info from %s" url))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (re-search-forward "\n\n")
          (let* ((json-object-type 'plist)
                 (json-key-type 'keyword)
                 (data (json-read))
                 (version (plist-get data :version))
                 (tarball (plist-get (plist-get data :dist) :tarball)))
            (unless version
              ;; For a missing version the registry answers with a
              ;; JSON string such as "version not found: 1.350.0".
              (error "Could not determine the version of %s from the npm registry%s"
                     package (if (stringp data) (format ": %s" data) "")))
            (unless tarball
              (error "Could not determine tarball URL from npm registry"))
            (list :version version :tarball tarball)))
      (kill-buffer buf))))

(defun copilot--install-server-native ()
  "Install the Copilot server using native precompiled binaries."
  (unless (executable-find "tar")
    (error "Cannot install the native server: `tar' is required to extract the package"))
  (let* ((platform (copilot--native-platform))
         ;; The binary ships in a package per platform, such as
         ;; @github/copilot-language-server-darwin-arm64; the main
         ;; package stopped carrying them under native/ in 1.365.0.
         (package (format "%s-%s" copilot-server-package-name platform))
         ;; Unpacked where npm puts the main package, so that
         ;; `copilot--install-dir-version' finds its package.json.
         (pkg-dir (file-name-concat copilot-install-dir "lib" "node_modules"
                                    "@github" "copilot-language-server"))
         (bin-dir (file-name-concat copilot-install-dir "bin"))
         (binary-name (copilot--native-binary-name))
         (native-binary (file-name-concat pkg-dir binary-name))
         (target-binary (if (eq system-type 'windows-nt)
                            (file-name-concat copilot-install-dir binary-name)
                          (file-name-concat bin-dir binary-name))))
    (message "Copilot: Detected platform %s" platform)
    (message "Copilot: Fetching package info from npm registry...")
    (let* ((registry-info (copilot--npm-registry-info package))
           (version (plist-get registry-info :version))
           (tarball-url (plist-get registry-info :tarball))
           (tarball-file (make-temp-file "copilot-server" nil ".tar.gz")))
      (unwind-protect
          (progn
            (message "Copilot: Downloading %s v%s..." package version)
            (url-copy-file tarball-url tarball-file t)
            (make-directory pkg-dir 'parents)
            (message "Copilot: Extracting package...")
            ;; `call-process' returns a string for an abnormal exit, so
            ;; format the code with %s rather than %d.
            (let ((exit-code (call-process "tar" nil nil nil "xzf" tarball-file "-C" pkg-dir)))
              (unless (eq exit-code 0)
                (error "Failed to extract tarball (exit code %s)" exit-code)))
            ;; npm tarballs wrap everything in a `package/' directory; lift
            ;; its contents up into pkg-dir.
            (let ((extracted-dir (file-name-concat pkg-dir "package")))
              (dolist (file (directory-files extracted-dir nil "\\`[^.]"))
                (let ((src (file-name-concat extracted-dir file))
                      (dst (file-name-concat pkg-dir file)))
                  (when (file-exists-p dst)
                    (if (file-directory-p dst)
                        (delete-directory dst t)
                      (delete-file dst)))
                  (rename-file src dst t)))
              (when (file-directory-p extracted-dir)
                (delete-directory extracted-dir t)))
            (unless (file-exists-p native-binary)
              (error "Native binary not found at %s (platform %s may not be supported)"
                     native-binary platform))
            (make-directory (file-name-directory target-binary) 'parents)
            ;; Move rather than copy: the binary is well over 100MB.
            (rename-file native-binary target-binary t)
            (set-file-modes target-binary #o755)
            (message "Copilot: Successfully installed %s v%s (native %s)"
                     copilot-server-package-name version platform))
        (when (file-exists-p tarball-file)
          (delete-file tarball-file))))))

;;;###autoload
(defun copilot-install-server-native ()
  "Install the Copilot server using native binaries (no npm required)."
  (interactive)
  (copilot--install-server-native))

;;;###autoload
(defun copilot-install-server ()
  "Interactively install server.
When npm is available, install using npm.  Otherwise, fall back to
downloading precompiled native binaries from the npm registry."
  (interactive)
  (copilot--with-local-directory
    (copilot--with-node-path
      (if-let* ((npm-binary (executable-find "npm")))
          (progn
            (make-directory copilot-install-dir 'parents)
            (copilot-async-start-process
             nil nil
             npm-binary
             "-g" "--prefix" copilot-install-dir
             "install" (concat copilot-server-package-name
                               (when copilot-lsp-server-version (format "@%s" copilot-lsp-server-version)))))
        (copilot--install-server-native)))))

;;;###autoload
(defun copilot-uninstall-server ()
  "Delete a Copilot server from `copilot-install-dir'."
  (interactive)
  (unless (file-directory-p copilot-install-dir)
    (user-error "Copilot: Couldn't find %s directory" copilot-install-dir))
  (delete-directory copilot-install-dir 'recursive)
  (setq copilot--executable-version-cache nil)
  (copilot--log 'warning "Server `%s' uninstalled." (file-name-nondirectory (directory-file-name copilot-install-dir))))

;;;###autoload
(defun copilot-reinstall-server ()
  "Interactively re-install server."
  (interactive)
  (copilot-uninstall-server)
  (copilot-install-server))

;;
;; Interaction with Copilot Server
;;

(defconst copilot--ignore-response
  (lambda (_))
  "Simply ignore the response.")

(defun copilot--connection-alivep ()
  "Non-nil if the `copilot--connection' is alive."
  (and copilot--connection
       ;; Not a zero exit status: a server that exited cleanly has one too.
       (process-live-p (jsonrpc--process copilot--connection))))

(defun copilot--ensure-server ()
  "Start the Copilot server unless it is running."
  (unless (copilot--connection-alivep)
    (copilot--start-server)))

(defmacro copilot--request (method &optional params &rest args)
  "Send a request to the copilot server for METHOD with PARAMS and ARGS.
When PARAMS is nil, send an empty JSON object so the server does not
reject the request with a schema-validation error."
  `(progn
     (copilot--ensure-server)
     (jsonrpc-request copilot--connection ,method (or ,params (make-hash-table)) ,@args)))

(defmacro copilot--notify (&rest args)
  "Send a notification to the copilot server with ARGS."
  `(progn
     (copilot--ensure-server)
     (jsonrpc-notify copilot--connection ,@args)))

(cl-defmacro copilot--async-request (method params &rest args
                                    &key
                                    (success-fn #'copilot--ignore-response)
                                    (error-fn nil error-fn-supplied-p)
                                    &allow-other-keys)
  "Send an asynchronous request to the copilot server.

Arguments METHOD, PARAMS and ARGS are used in function `jsonrpc-async-request'.

SUCCESS-FN is the CALLBACK.

ERROR-FN is called when the request fails.  When omitted, a default
handler logs the error to *Messages* via `copilot--log'.

Returns the request ID (a number) so callers can cancel the request later."
  (let ((filtered-args (cl-loop for (k v) on args by #'cddr
                                unless (eq k :error-fn)
                                append (list k v))))
    `(progn
       (copilot--ensure-server)
       ;; jsonrpc will use temp buffer for callbacks, so we need to save the
       ;; current buffer and restore it inside callback
       (let ((buf (current-buffer)))
         (car (jsonrpc--async-request-1 copilot--connection
                                        ,method ,params
                                        :success-fn (lambda (result)
                                                      (if (buffer-live-p buf)
                                                          (with-current-buffer buf
                                                            (funcall ,success-fn result))))
                                        :error-fn ,(if error-fn-supplied-p
                                                       error-fn
                                                     `(lambda (err)
                                                        (copilot--log 'error "%s failed: %S"
                                                                      ,method err)))
                                        ,@filtered-args))))))

(defun copilot--reset-server-state ()
  "Forget what the server had: its open documents, settings and progress.
A server that has just started, or replaced one that died, has none."
  (setq copilot--opened-buffers nil
        copilot--workspace-folders nil
        copilot--enterprise-sent nil)
  (clrhash copilot--progress-sessions)
  (clrhash copilot--progress-tokens))

(defun copilot--shutdown-server (&optional at-exit)
  "Shut down the Copilot server with the standard LSP shutdown sequence.
Sends a `shutdown' request followed by an `exit' notification, then
cleans up the connection and resets global state.  Safe to call when
there is no active connection.

When AT-EXIT is non-nil, skip the final `jsonrpc-shutdown' call.  That
function waits on `accept-process-output', which can busy-loop forever
when several jsonrpc connections are alive at once, due to an Emacs bug
fixed only on Emacs 31+ (see https://github.com/copilot-emacs/copilot.el/issues/469).
At exit that would hang Emacs indefinitely, and the server process is
reaped by Emacs anyway, so the `exit' notification is enough."
  (when copilot--connection
    (condition-case _err
        (jsonrpc-request copilot--connection 'shutdown nil :timeout 3)
      (error nil))
    (condition-case _err
        (jsonrpc-notify copilot--connection 'exit nil)
      (error nil))
    (unless at-exit
      (jsonrpc-shutdown copilot--connection))
    (setq copilot--connection nil)
    (copilot--reset-server-state)
    (setq copilot--status nil)
    (setq copilot--reported-status nil)
    (setq copilot--quota nil)))

(defun copilot--shutdown-server-at-exit ()
  "Shut down the Copilot server from `kill-emacs-hook'.
Skips the blocking `jsonrpc-shutdown' step so Emacs can exit without
hanging.  See `copilot--shutdown-server'."
  (copilot--shutdown-server t))

(defun copilot--command ()
  "Return the command-line to start copilot server."
  (append
   (list (copilot-server-executable))
   copilot-server-args))

(defun copilot--make-connection ()
  "Establish copilot jsonrpc connection."
  (let ((make-fn (apply-partially
                  #'make-instance
                  'jsonrpc-process-connection
                  :name "copilot"
                  :request-dispatcher #'copilot--handle-request
                  :notification-dispatcher #'copilot--handle-notification
                  ;; jsonrpc calls this right after making the
                  ;; "*copilot stderr*" buffer it reads the server's
                  ;; stderr from, which since jsonrpc 1.0.31 is a new
                  ;; buffer for each connection.  Resolve the command
                  ;; outside the PATH change, so the server spawned is
                  ;; the one `copilot--start-server' checked for.
                  :process (let ((command (copilot--command)))
                             (lambda ()
                               (copilot--with-server-environment
                                 (make-process :name "copilot server"
                                               :command command
                                               :coding 'utf-8-emacs-unix
                                               :connection-type 'pipe
                                               :stderr (get-buffer-create "*copilot stderr*")
                                               :noquery t)))))))
    ;; jsonrpc 1.0.31 leaves each old server's stderr buffer behind as
    ;; " *copilot stderr*<N>", and a visible leftover would push the one
    ;; jsonrpc makes now to "*copilot stderr*<2>".
    (let ((kill-buffer-query-functions nil))
      (kill-matching-buffers "\\` ?\\*copilot stderr\\*\\(?:<[0-9]+>\\)?\\'" t t))
    (let ((config `(:size ,copilot-log-max)))
      (or (ignore-error invalid-slot-name
            ;; jsonrpc 1.0.31 makes a new events buffer for each
            ;; connection unless handed one, so keep logging to the
            ;; last server's.
            (funcall make-fn :events-buffer (get-buffer "*copilot events*")
                     :events-buffer-config config))
          ;; jsonrpc before 1.0.30
          (ignore-error invalid-slot-name
            (funcall make-fn :events-buffer-config config))
          ;; even older jsonrpc
          (funcall make-fn :events-buffer-scrollback-size copilot-log-max)))))

(defun copilot--mcp-settings-json ()
  "Return `copilot-mcp-servers' encoded as the server's MCP config string.
Return nil when no servers are configured or encoding fails."
  (when copilot-mcp-servers
    (condition-case err
        (json-serialize copilot-mcp-servers)
      (error
       ;; A surfaced warning, not just a log line: the most likely cause
       ;; is a list where a vector is required (e.g. :args), and silently
       ;; dropping every server would be very hard to diagnose.
       (lwarn 'copilot :error
              "Invalid `copilot-mcp-servers' (list-valued fields like :args must be vectors): %S"
              err)
       nil))))

(defun copilot--effective-lsp-settings ()
  "Return the effective LSP settings, including completion model and MCP.
They always have a `github.copilot' section with an MCP config, so a
model or MCP servers that have been unset reach the server too."
  ;; `plist-put' below edits the nested plists in place, so copy them
  ;; all, or the model would be written into the user's own value.
  (let* ((settings (copy-tree copilot-lsp-settings))
         (github (plist-get settings :github))
         (copilot-section (plist-get github :copilot)))
    (when copilot-completion-model
      (setq copilot-section (plist-put copilot-section :selectedCompletionModel copilot-completion-model)))
    ;; The server reads github.copilot.mcp as a JSON *string* (it
    ;; checks the type and JSON-parses it), so this must stay a
    ;; serialized string rather than a nested object like the other
    ;; settings keys.
    (setq copilot-section
          (plist-put copilot-section :mcp
                     (or (copilot--mcp-settings-json)
                         (plist-get copilot-section :mcp)
                         "{}")))
    (setq settings (plist-put settings :github
                              (plist-put github :copilot copilot-section)))
    ;; The server takes its proxy from the `http' settings, where what
    ;; `copilot-lsp-settings' puts wins.
    (when-let* ((proxy (copilot--proxy-http-settings)))
      (let ((http (plist-get settings :http)))
        (cl-loop for (key value) on proxy by #'cddr
                 unless (plist-member http key)
                 do (setq http (plist-put http key value)))
        (setq settings (plist-put settings :http http))))
    settings))

(defun copilot--proxy-http-settings ()
  "Return `copilot-network-proxy' as the server's `http' settings, or nil."
  (when copilot-network-proxy
    (let* ((proxy copilot-network-proxy)
           (username (plist-get proxy :username))
           (password (plist-get proxy :password))
           (port (plist-get proxy :port)))
      `(:proxy ,(concat "http://"
                        (when username
                          (concat (url-hexify-string username)
                                  (when password
                                    (concat ":" (url-hexify-string password)))
                                  "@"))
                        (plist-get proxy :host)
                        (when port (format ":%s" port)))
               ,@(when (eq (plist-get proxy :rejectUnauthorized) :json-false)
                   '(:proxyStrictSSL :json-false))))))

(defun copilot--notify-settings ()
  "Send the effective LSP settings to the server, if it's running.
A server that starts later gets them as it starts.

The server keeps what it was given for a section the settings leave
out, so send the `http' and `github-enterprise' sections, which may
have been cleared since, empty.

An empty `http' section, when there's no proxy, has the server use the
proxy in its environment, as it does when it starts.

An empty `github-enterprise' section goes only after settings that had
one: it resets the server to github.com, also when it started with the
URLs of a GitHub Codespace on another host."
  (when (copilot--connection-alivep)
    (let ((settings (copilot--effective-lsp-settings)))
      (unless (plist-member settings :http)
        (setq settings (plist-put settings :http (make-hash-table))))
      (if (plist-get settings :github-enterprise)
          (setq copilot--enterprise-sent t)
        (when copilot--enterprise-sent
          (setq settings (plist-put settings :github-enterprise (make-hash-table))
                copilot--enterprise-sent nil)))
      (jsonrpc-notify copilot--connection 'workspace/didChangeConfiguration
                      (list :settings settings)))))

(defun copilot--client-capabilities ()
  "Return the client capabilities sent in the `initialize' request.
The `window' block lets the server report the progress of work it
starts itself, under tokens it creates with `window/workDoneProgress/create'.
The `copilot' block opts into server features the user has enabled:
public-code citations (`copilot/ipCodeCitation') and, for whole-codebase
semantic search, watched files (`copilot/watchedFiles')."
  `(:workspace
    (:workspaceFolders t)
    :window
    (:workDoneProgress t)
    :textDocument
    (:inlineCompletion (:dynamicRegistration :json-false))
    :copilot
    (:ipCodeCitation ,(if copilot-show-code-references t :json-false)
     ;; Gated on a chat-side option, read defensively in case chat
     ;; isn't loaded.
     :watchedFiles ,(if (bound-and-true-p copilot-chat-enable-semantic-search)
                        t :json-false))))

(defvar copilot--server-started-hook nil
  "Hook run once a newly started Copilot server has been initialized.")

(defvar copilot--connecting nil
  "Non-nil while the server connection is being made.
Anything that needs the server in that window would start another one
before `copilot--connection' is set, and so on recursively.")

(defun copilot--start-server ()
  "Start the copilot server process in local."
  (cond
   (copilot--connecting
    (error "Copilot: Server start requested while connecting to the server"))
   ((not (file-exists-p (copilot-server-executable)))
    (user-error "Copilot: Server is not installed, install it via `M-x copilot-install-server`"))
   (t
    (let ((installed-version (copilot-installed-version)))
      (when (and copilot-lsp-server-version (not (equal installed-version copilot-lsp-server-version)))
        (warn "`copilot-lsp-server-version' pins Copilot LSP server version %s but version %s has been detected.
You can install the pinned version with `M-x copilot-reinstall-server` or remove this warning by setting `copilot-lsp-server-version' to nil."
              copilot-lsp-server-version installed-version)))
    (setq copilot--connection (let ((copilot--connecting t))
                                (copilot--make-connection)))
    ;; This may be a restart after the previous server died.
    (copilot--reset-server-state)
    (copilot--log 'info "Copilot server started.")
    (let* ((root (copilot--workspace-root))
           (root-uri (when root (copilot--path-to-uri root)))
           (folders (when root-uri
                      (setq copilot--workspace-folders (list root-uri))
                      (vector (list :uri root-uri :name (file-name-nondirectory (directory-file-name root)))))))
      (copilot--request
       'initialize
       `(:processId
         ,(emacs-pid)
         ,@(when root-uri `(:rootUri ,root-uri))
         :capabilities ,(copilot--client-capabilities)
         ,@(when folders `(:workspaceFolders ,folders))
         :initializationOptions
         (:editorInfo
          (:name "Emacs" :version ,emacs-version)
          :editorPluginInfo
          (:name "copilot.el" :version ,(or (package-get-version) "unknown"))))))
    (copilot--notify 'initialized '())
    (copilot--notify-settings)
    (add-hook 'kill-emacs-hook #'copilot--shutdown-server-at-exit)
    ;; The server is up: a failing hook mustn't stop the caller from
    ;; going on to use it.
    (with-demoted-errors "Copilot: %S"
      (run-hooks 'copilot--server-started-hook)))))

;;
;; login / logout
;;

;;;###autoload
(defun copilot-login ()
  "Login to Copilot."
  (interactive)
  (copilot--dbind
      (status user ((:userCode user-code)) ((:verificationUri verification-uri)))
      (copilot--request 'signInInitiate nil)
    (when (string-equal status "AlreadySignedIn")
      (user-error "Copilot: Already signed in as %s" user))
    ;; The language server fills in the one-time code from GitHub's
    ;; device-code endpoint; an empty one means that request never
    ;; reached GitHub (typically a proxy or TLS-inspecting firewall
    ;; answering in its place), so there is no device flow to confirm.
    ;; Bail out with a clear message instead of copying an empty code and
    ;; timing out later on `signInConfirm'.
    (when (or (null user-code) (string-empty-p user-code))
      (user-error "Copilot: The language server could not get a device code \
from GitHub, most likely because a proxy or firewall is blocking it.  See the \
README \"Network proxy\" section"))
    (if (display-graphic-p)
        (progn
          (gui-set-selection 'CLIPBOARD user-code)
          (read-from-minibuffer (format "Your one-time code %s is copied. Press \
ENTER to open GitHub in your browser. If your browser does not open \
automatically, browse to %s." user-code verification-uri))
          (browse-url verification-uri)
          (read-from-minibuffer "Press ENTER if you finish authorizing."))
      (read-from-minibuffer (format "First copy your one-time code: %s. Press ENTER to continue." user-code))
      (read-from-minibuffer (format "Please open %s in your browser. Press ENTER if you finish authorizing." verification-uri)))
    (copilot--log 'info "Verifying...")
    (condition-case err
        ;; The server exchanges the device code for a token with GitHub
        ;; here, so allow more than the default 10s for a slow network.
        (copilot--request 'signInConfirm (list :userCode user-code) :timeout 30)
      (jsonrpc-error
       (let ((msg (alist-get 'jsonrpc-error-message (cddr err))))
         ;; jsonrpc 1.0.31 says "Timed out after N seconds".
         (if (and (stringp msg) (string-prefix-p "Timed out" msg))
             ;; A client-side timeout here means the server could not reach
             ;; GitHub, most often a proxy or TLS-inspecting firewall.
             (user-error "Copilot: Timed out waiting for the language server \
to authenticate with GitHub.  If you are behind a proxy or a TLS-inspecting \
firewall, see the README \"Network proxy\" section (configure \
`copilot-network-proxy' or set NODE_EXTRA_CA_CERTS)")
           (user-error "Copilot: Authentication failure: %s" msg)))))
    (copilot--dbind (user) (copilot--request 'checkStatus nil)
      (copilot--log 'info "Authenticated as GitHub user %s." user))))

;;;###autoload
(defun copilot-logout ()
  "Logout from Copilot."
  (interactive)
  (copilot--request 'signOut nil)
  (copilot--log 'warning "Logged out."))

;;
;; diagnose
;;

;;;###autoload
(defun copilot-diagnose ()
  "Restart the Copilot server and send a test completion request.
Shuts down any running server, starts a fresh one, and fires a
`textDocument/inlineCompletion' request for the current buffer, or for
an empty internal buffer where `global-copilot-mode' wouldn't turn
`copilot-mode' on (Copilot's own buffers, such as the chat, and
read-only buffers).
The result is logged to *Messages*: look for \"Copilot: Copilot OK.\"
on success, or an error/timeout message on failure."
  (interactive)
  (copilot--shutdown-server)
  ;; The test request is for a document open in the server, and only
  ;; `copilot-mode' keeps the server in sync with a buffer once it is
  ;; open.  So turn it on as `global-copilot-mode' would, and where that
  ;; leaves the buffer alone, test with an internal one that never changes.
  (unless copilot-mode
    (copilot-turn-on-unless-buffer-read-only))
  (with-current-buffer (if copilot-mode
                           (current-buffer)
                         (get-buffer-create " *copilot-diagnose*"))
    (copilot--ensure-doc-open)
    (copilot--async-request 'textDocument/inlineCompletion
                            (list :textDocument (list :uri (copilot--get-uri))
                                  :position '(:line 0 :character 0)
                                  :context '(:triggerKind 1))
                            :success-fn (lambda (_)
                                          (copilot--log 'info "Copilot OK."))
                            :timeout-fn (lambda ()
                                          (copilot--log 'warning "Copilot server timeout.")))))

;;
;; completion model selection
;;

;;;###autoload
(defun copilot-select-completion-model ()
  "Interactively select a Copilot completion model."
  (interactive)
  (let* ((models (copilot--request 'copilot/models nil))
         (completion-models
          (seq-filter (lambda (m)
                        (seq-contains-p (plist-get m :scopes) "completion"))
                      models))
         (choices (mapcar (lambda (m)
                            (cons (format "%s (%s)" (plist-get m :modelName) (plist-get m :id))
                                  (plist-get m :id)))
                          completion-models)))
    (if (= (length choices) 1)
        (let ((model-id (cdar choices)))
          (setq copilot-completion-model model-id)
          (copilot--notify-settings)
          (message "Copilot: Only one completion model available: %s" model-id))
      (let* ((choice (completing-read "Completion model: " choices nil t))
             (model-id (cdr (assoc choice choices))))
        (setq copilot-completion-model model-id)
        (copilot--notify-settings)
        (copilot--log 'info "Completion model set to %s" model-id)))))

;;
;; Auto completion
;;

;; based on https://code.visualstudio.com/docs/languages/identifiers
;; (more here https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/)
(defvar copilot-major-mode-alist '(("rustic" . "rust")
                                   ("cperl" . "perl")
                                   ("c++" . "cpp")
                                   ("clojure" . "clojure")
                                   ("clojurescript" . "clojure")
                                   ("objc" . "objective-c")
                                   ("cuda" . "cuda-cpp")
                                   ("docker-compose" . "dockercompose")
                                   ("coffee" . "coffeescript")
                                   ("js" . "javascript")
                                   ("js2" . "javascript")
                                   ("js2-jsx" . "javascriptreact")
                                   ("typescript-tsx" . "typescriptreact")
                                   ("rjsx" . "typescriptreact")
                                   ("less-css" . "less")
                                   ("caml" . "ocaml")
                                   ("tuareg" . "ocaml")
                                   ("text" . "plaintext")
                                   ("ess-r" . "r")
                                   ("enh-ruby" . "ruby")
                                   ("shell-script" . "shellscript")
                                   ("sh" . "shellscript")
                                   ("visual-basic" . "vb")
                                   ("nxml" . "xml"))
  "Alist mapping major mode names (with -mode removed) to copilot language ID's.")

(defvar copilot-minor-mode-alist '(("git-commit" . "git-commit"))
  "Alist mapping minor mode names (with -mode removed) to copilot language ID's.")

(defvar-local copilot--completion-cache nil)
(defvar-local copilot--completion-cache-tick nil
  "`buffer-chars-modified-tick' when `copilot--completion-cache' was filled.
The cached items' ranges are only valid for the text of that moment.")
(defvar-local copilot--completion-idx 0)

(defvar-local copilot--completion-request-id nil
  "Request ID of the in-flight completion request, or nil.")

(defvar-local copilot--completion-initiated-p nil
  "Non-nil when `copilot-complete' was called during the current command.
Used to prevent `copilot--post-command' from immediately cancelling
a request that was just initiated by a wrapper command.")

(defun copilot--cancel-request (id)
  "Ask the server to stop working on request ID, if it is still running.
A dead server has nothing to cancel, so nothing is sent then."
  (when (and id (copilot--connection-alivep))
    (jsonrpc-notify copilot--connection '$/cancelRequest (list :id id))))

(defun copilot--cancel-completion ()
  "Cancel the in-flight completion request, if any.
Sends `$/cancelRequest' to the server and resets the stored request ID."
  (copilot--cancel-request copilot--completion-request-id)
  (setq copilot--completion-request-id nil))

(defvar-local copilot--indent-warning-printed-p nil
  "Flag indicating whether indent warning was already printed.")

(defvar editorconfig-indent-size-vars)

(defun copilot--first-offset (specs)
  "Return the first of SPECS that is a number or a variable bound to one."
  (cl-some (lambda (s)
             (cond ((numberp s) s)
                   ((and (symbolp s) (boundp s) (numberp (symbol-value s)))
                    (symbol-value s))))
           specs))

(defun copilot--editorconfig-indentation-offset ()
  "Return the indentation offset in the variables editorconfig would set.
Recent editorconfig versions, like the one built into Emacs 30, leave
most modes out of `editorconfig-indentation-alist': the major mode
names its variables in `editorconfig-indent-size-vars', or editorconfig
guesses them from the mode's name.  Return nil when that gives none."
  (when (boundp 'editorconfig-indent-size-vars)
    (copilot--first-offset
     (if (functionp editorconfig-indent-size-vars)
         ;; It maps a size to (VARIABLE . VALUE) pairs; any size tells
         ;; us the variables.
         (mapcar #'car-safe (funcall editorconfig-indent-size-vars 1))
       editorconfig-indent-size-vars))))

(defun copilot--infer-indentation-offset ()
  "Infer indentation offset."
  (or (let ((mode major-mode))
        (while (and (not (assq mode copilot-indentation-alist))
                    (setq mode (get mode 'derived-mode-parent))))
        (when mode
          (let ((indent-spec (alist-get mode copilot-indentation-alist)))
            (cond
             ((listp indent-spec)
              (copilot--first-offset indent-spec))
             ((functionp indent-spec) ; editorconfig 0.11.0+
              ;; This points to a setter, which do not call
              nil)))))
      (copilot--editorconfig-indentation-offset)
      (progn
        (when (and
               (not copilot-indent-offset-warning-disable)
               (not copilot--indent-warning-printed-p))
          (display-warning '(copilot copilot-no-mode-indent)
                           "copilot--infer-indentation-offset found no mode-specific indentation offset.")
          (setq-local copilot--indent-warning-printed-p t))
        tab-width)))

(defun copilot--project-root (directory)
  "Return the project.el or Projectile root containing DIRECTORY, or nil."
  (or (and (fboundp 'project-current)
           (when-let* ((proj (project-current nil directory)))
             (if (fboundp 'project-root)
                 (project-root proj)
               ;; Emacs 27's project.el predates `project-root'.  Newer
               ;; ones mark `project-roots' obsolete, but they never get here.
               (car (with-suppressed-warnings ((obsolete project-roots))
                      (project-roots proj))))))
      (and (fboundp 'projectile-project-root)
           (projectile-project-root directory))))

(defun copilot--root-spelled-as (root file)
  "Return the directory ROOT spelled the way FILE's name spells it.
The server tells which workspace folder holds a document by comparing
their URIs, so a folder has to be spelled as the files in it are.  The
root lookups don't agree on symlinks: Projectile resolves them,
project.el's VC backend keeps the spelling of the directory it was asked
about.  FILE may also name a directory.  Return ROOT itself when FILE
isn't in it."
  (let ((root (file-name-as-directory (expand-file-name root)))
        (file (expand-file-name file)))
    (if (string-prefix-p root (file-name-as-directory file))
        root
      ;; Cut FILE where its path inside ROOT starts, when that path is
      ;; spelled the same either way.
      (let* ((true-root (file-name-as-directory (file-truename root)))
             (true-file (file-truename file))
             (inside (and (string-prefix-p true-root true-file)
                          (substring true-file (length true-root)))))
        (if (and inside (string-suffix-p inside file))
            (file-name-as-directory
             (substring file 0 (- (length file) (length inside))))
          root)))))

(defun copilot--workspace-root ()
  "Return the root directory of the current workspace, or nil.
Only file-visiting buffers belong to a workspace; see
`copilot--buffer-workspace-root' for one that also resolves Dired-like
buffers from their directory."
  (when buffer-file-name
    (when-let* ((root (or (copilot--project-root default-directory)
                          ;; Cheap here: VC caches the backend per file.
                          (and (fboundp 'vc-root-dir)
                               (vc-root-dir)))))
      (copilot--root-spelled-as root buffer-file-name))))

(defun copilot--directory-workspace-root (directory)
  "Return the root of the project containing DIRECTORY, or nil.
Try project.el, then Projectile, then VC.  This is the interactive-only
counterpart of `copilot--workspace-root': the VC leg probes every
handled backend, so keep it off the completion path."
  (when-let* ((root (or (copilot--project-root directory)
                        ;; Not `vc-root-dir': outside a file-visiting (or
                        ;; Dired-like) buffer it ignores the directory
                        ;; and returns nil.
                        (when-let* ((backend (ignore-errors
                                               (vc-responsible-backend
                                                directory))))
                          (vc-call-backend backend 'root directory)))))
    (copilot--root-spelled-as root directory)))

(defun copilot--buffer-workspace-root ()
  "Return the workspace root of the current buffer, file-visiting or not.
A buffer without a file (Dired, Magit, ...) is resolved from its
`default-directory'.  Return nil outside any project."
  (or (copilot--workspace-root)
      (copilot--directory-workspace-root default-directory)))

(defun copilot--get-relative-path ()
  "Get relative path to current buffer."
  (cond
   ((not buffer-file-name)
    "")
   (t
    (if-let* ((root (copilot--workspace-root)))
        (file-relative-name buffer-file-name root)
      (file-name-nondirectory buffer-file-name)))))

(defconst copilot--uri-path-allowed-chars
  (let ((chars (copy-sequence url-path-allowed-chars)))
    ;; Unlike `url-encode-url', escape a literal %: the path is raw,
    ;; never already encoded.
    (aset chars ?% nil)
    chars)
  "Characters `copilot--path-to-uri' leaves unescaped in a file path.")

(defun copilot--path-to-uri (path)
  "Convert file PATH to a URI string."
  ;; Not `url-encode-url': it parses PATH as a URL, so a # or ? in a
  ;; directory name started a fragment or a query.
  (let ((encoded (url-hexify-string path copilot--uri-path-allowed-chars)))
    (if (and (eq system-type 'windows-nt)
             (not (string-prefix-p "/" path)))
        (concat "file:///" encoded)
      (concat "file://" encoded))))

(defun copilot--uri-to-path (uri)
  "Convert a file URI to a percent-decoded path.
Non-file URIs are returned unchanged."
  (if (string-prefix-p "file://" uri)
      (let ((path (decode-coding-string
                   (url-unhex-string (string-remove-prefix "file://" uri))
                   'utf-8)))
        ;; A Windows file URI is file:///c:/...; drop the leading slash
        ;; before the drive letter so the path isn't read as /c:/...
        ;; (which Emacs resolves against the current drive).
        (if (and (eq system-type 'windows-nt)
                 (string-match-p "\\`/[a-zA-Z]:" path))
            (substring path 1)
          path))
    uri))

(defun copilot--get-uri ()
  "Get URI of current buffer."
  (if buffer-file-name
      (copilot--path-to-uri buffer-file-name)
    (concat "file:///buffer/"
            (url-hexify-string (buffer-name) copilot--uri-path-allowed-chars))))

(defun copilot--get-source ()
  "Return the whole text of the current buffer, narrowed or not."
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun copilot--get-minor-mode-language-id ()
  "Get language ID from minor mode if available."
  (let ((pair
         (seq-find
          (lambda (pair)
            (let ((minor-mode-symbol (intern (concat (car pair) "-mode"))))
              (and (boundp minor-mode-symbol) (symbol-value minor-mode-symbol))))
          copilot-minor-mode-alist)))
    (cdr pair)))

(defun copilot--get-major-mode-language-id ()
  "Get language ID from major mode."
  (let ((major-mode-symbol (copilot--mode-symbol (symbol-name major-mode))))
    (alist-get major-mode-symbol copilot-major-mode-alist major-mode-symbol nil #'equal)))

(defun copilot--get-language-id ()
  "Get language ID of current buffer."
  (or (copilot--get-minor-mode-language-id)
      (copilot--get-major-mode-language-id)))

(defun copilot--utf16-offset ()
  "Return the number of UTF-16 code units from line start to point.
Characters above U+FFFF (e.g. emoji) count as 2 UTF-16 code units."
  (let ((offset 0)
        (p (line-beginning-position)))
    (while (< p (point))
      (let ((ch (char-after p)))
        (setq offset (+ offset (if (>= ch #x10000) 2 1)))
        (setq p (1+ p))))
    offset))

(defun copilot--utf16-strlen (str)
  "Return the UTF-16 code-unit length of STR."
  (let ((offset 0)
        (i 0)
        (len (length str)))
    (while (< i len)
      (let ((ch (aref str i)))
        (setq offset (+ offset (if (>= ch #x10000) 2 1)))
        (setq i (1+ i))))
    offset))

(defun copilot--goto-utf16-offset (utf16-offset)
  "Move point forward by UTF16-OFFSET UTF-16 code units from line start.
Point must be at line beginning before calling this."
  (let ((remaining utf16-offset))
    (while (and (> remaining 0) (not (eolp)))
      (let ((ch (char-after)))
        (setq remaining (- remaining (if (>= ch #x10000) 2 1))))
      (forward-char 1))))

(defun copilot--lsp-pos (&optional pos)
  "Return an LSP position plist for buffer POS.
POS defaults to point.  Character offset is in UTF-16 code units.
Lines are counted from the start of the buffer, never from the start of
a narrowing."
  (save-excursion
    (save-restriction
      (widen)
      (when pos (goto-char pos))
      (list :line (1- (line-number-at-pos))
            :character (copilot--utf16-offset)))))

(defun copilot--generate-doc ()
  "Generate doc parameters for completion request."
  (save-restriction
    (widen)
    (let ((indent (copilot--infer-indentation-offset)))
      (list :version copilot--doc-version
            :tabSize indent
            ;; indentSize doesn't not appear to be used, but has been in this code
            ;; base from the start. For now leave it as is.
            :indentSize indent
            :insertSpaces (if indent-tabs-mode :json-false t)
            :path (buffer-file-name)
            :uri (copilot--get-uri)
            :relativePath (copilot--get-relative-path)
            :languageId (copilot--get-language-id)
            :position (copilot--lsp-pos)))))

(defun copilot--inline-completion-params (trigger-kind)
  "Build parameters for textDocument/inlineCompletion.
TRIGGER-KIND is 1 for manual invocation, 2 for automatic."
  (save-restriction
    (widen)
    (list :textDocument (list :uri (copilot--get-uri))
          :position (copilot--lsp-pos)
          :context (list :triggerKind trigger-kind)
          :formattingOptions (list :tabSize (copilot--infer-indentation-offset)
                                   :insertSpaces (if indent-tabs-mode :json-false t)))))

(defun copilot--normalize-completion-response (response)
  "Normalize RESPONSE from textDocument/inlineCompletion to a list of items."
  (cond
   ((null response) nil)
   ((vectorp response) (append response nil))
   ((plist-get response :items)
    (append (plist-get response :items) nil))
   (t nil)))

(defun copilot--get-completion (callback &optional trigger-kind)
  "Get completion with CALLBACK.
TRIGGER-KIND is 1 for invoked, 2 for automatic (default)."
  (copilot--cancel-completion)
  (setq copilot--completion-request-id
        (copilot--async-request 'textDocument/inlineCompletion
                                (copilot--inline-completion-params (or trigger-kind 2))
                                :success-fn callback
                                :error-fn (lambda (err)
                                            (unless (= (plist-get err :code) -32800) ; Request canceled
                                              (copilot--log 'error "textDocument/inlineCompletion failed: %S"
                                                            err))))))

(defun copilot--cycle-completion (direction)
  "Cycle completion with DIRECTION."
  (let* ((items copilot--completion-cache)
         (len (length items)))
    (cond ((not (eql copilot--completion-cache-tick
                     (buffer-chars-modified-tick)))
           ;; Text was typed or partially accepted since the items came
           ;; in, so their ranges point at the wrong columns; ask again.
           (funcall-interactively #'copilot-complete direction))
          ((or (null items) (zerop len))
           (copilot--log 'warning "No completion is available."))
          ((= len 1)
           (copilot--log 'warning "Only one completion is available."))
          (t
           (setq copilot--completion-idx (mod (+ copilot--completion-idx direction) len))
           (copilot--show-completion (nth copilot--completion-idx items))))))

(defun copilot--overlay-visible ()
  "Return whether the `copilot--overlay' is available."
  (and (overlayp copilot--overlay)
       (overlay-buffer copilot--overlay)))

(defun copilot-next-completion ()
  "Cycle to next completion."
  (interactive)
  (when (copilot--overlay-visible)
    (copilot--cycle-completion 1)))

(defun copilot-previous-completion ()
  "Cycle to previous completion."
  (interactive)
  (when (copilot--overlay-visible)
    (copilot--cycle-completion -1)))

(defvar copilot--panel-lang nil
  "Language of current panel solutions.")

(defvar-local copilot--panel-target nil
  "Marker in the buffer that requested the current panel solutions.
Points at the position where an accepted solution is inserted.")

(defvar-local copilot--panel-solutions nil
  "Hash table mapping a solution's SHA to its raw completion text.
The panel renders each solution as an Org source block, but the text
is recovered from this table rather than by re-parsing the block, so a
completion that itself contains Org markup (a `#+END_SRC' line, a
`*'-heading line) round-trips intact.")

(defvar copilot--request-handlers (make-hash-table :test 'equal)
  "Hash table storing request handlers.")

(defun copilot-on-request (method handler)
  "Register a request HANDLER for the given METHOD.
Each request METHOD can have only one HANDLER."
  (puthash method handler copilot--request-handlers))

(defun copilot--handle-request (_ method msg)
  "Handle MSG of type METHOD by calling the appropriate registered handler.
A METHOD with no handler gets a MethodNotFound error, as the protocol
asks: the server can tell that from an answer, where it can't tell a
null result from one."
  (if-let* ((handler (gethash method copilot--request-handlers)))
      (funcall handler msg)
    (jsonrpc-error :code -32601 :message (format "Unhandled method %s" method))))

(defvar copilot--notification-handlers (make-hash-table :test 'equal)
  "Hash table storing lists of notification handlers.")

(defun copilot-on-notification (method handler)
  "Register a notification HANDLER for the given METHOD."
  (let ((handlers (gethash method copilot--notification-handlers '())))
    (puthash method (cons handler handlers) copilot--notification-handlers)))

(defun copilot--handle-notification (_ method msg)
  "Handle MSG of type METHOD by calling all appropriate registered handlers."
  (let ((handlers (gethash method copilot--notification-handlers '())))
    (dolist (handler handlers)
      (funcall handler msg))))

(defconst copilot--server-log-buffer-name "*copilot-language-server-log*"
  "Name of the buffer that collects the language server's log messages.")

(defun copilot--server-log (text face)
  "Append the line TEXT, in FACE, to the language server log buffer."
  (with-current-buffer (get-buffer-create copilot--server-log-buffer-name)
    (save-excursion
      (goto-char (point-max))
      (insert (propertize (concat text "\n") 'face face)))))

(copilot-on-notification
 'window/logMessage
 (lambda (msg)
   (copilot--dbind (((:type log-level)) ((:message log-msg))) msg
     ;; Info (3) is left unstyled: the server logs request outcomes
     ;; there, failures such as a 402 included, so painting it green
     ;; made those look like successes.
     (copilot--server-log log-msg (pcase log-level
                                    (4 'shadow)
                                    (2 'warning)
                                    (1 'error))))))

(copilot-on-notification
 'PanelSolution
 (lambda (msg)
   (copilot--dbind (((:completionText completion-text)) ((:score completion-score))) msg
     (with-current-buffer "*copilot-panel*"
       (let ((sha (secure-hash 'sha256 completion-text)))
         (unless (member sha (org-map-entries (lambda () (org-entry-get nil "SHA"))))
           (unless (hash-table-p copilot--panel-solutions)
             (setq copilot--panel-solutions (make-hash-table :test 'equal)))
           (puthash sha completion-text copilot--panel-solutions)
           (let ((inhibit-read-only t))
             (save-excursion
               (goto-char (point-max))
               (insert "* Solution\n"
                       "  :PROPERTIES:\n"
                       "  :SCORE: " (number-to-string completion-score) "\n"
                       "  :SHA: " sha "\n"
                       "  :END:\n"
                       "#+BEGIN_SRC " copilot--panel-lang "\n"
                       completion-text "\n#+END_SRC\n\n")
               (goto-char (point-min))
               (org-sort-entries nil ?R nil nil "SCORE")))))))))

(copilot-on-notification
 'PanelSolutionsDone
 (lambda (_msg)
   (copilot--log 'info "Finished synthesizing solutions.")
   (display-buffer "*copilot-panel*")
   (with-current-buffer "*copilot-panel*"
     (let ((inhibit-read-only t))
       (save-excursion
         (goto-char (point-max))
         (insert "End of solutions.\n"))))))

(copilot-on-notification
 'didChangeStatus
 (lambda (msg)
   (copilot--dbind (kind busy message) msg
     ;; The mode line only says "Copilot:Error", so report the reason
     ;; (e.g. "Completions limit reached" when the plan's quota is used
     ;; up).  The server re-sends its status around every request, so do
     ;; it only when the problem first shows up, not on each repeat.
     (when (and (member kind '("Warning" "Error"))
                (stringp message)
                (not (string-empty-p message))
                (not (equal (cons kind message) copilot--reported-status)))
       (setq copilot--reported-status (cons kind message))
       (copilot--log (if (equal kind "Error") 'error 'warning) "%s" message))
     (setq copilot--status (list :kind kind :busy (eq busy t) :message message))
     (force-mode-line-update t))))

(copilot-on-notification
 'copilot/quotaChange
 (lambda (msg)
   (setq copilot--quota msg)))

(copilot-on-notification
 'copilot/quotaWarning
 (lambda (msg)
   (when-let* ((message (plist-get msg :message)))
     (let ((type (plist-get msg :type)))
       ;; The server flags the urgent ones as type "warning"; everything
       ;; else is informational.
       (copilot--log (if (and (stringp type)
                              (string-equal-ignore-case type "warning"))
                         'warning 'info)
                     "%s" message)))))

;; Sent after a chat reply once a session's or week's use of the rate
;; limit passes 50%, 75%, 90% or 95%, with a message saying how much is
;; used and when it resets.
(copilot-on-notification
 '$/copilot/rateLimitWarning
 (lambda (msg)
   (when-let* ((message (plist-get msg :message)))
     (copilot--log 'warning "%s" message))))

(defun copilot--quota-snapshot-string (label snapshot)
  "Return a one-line description of quota SNAPSHOT under LABEL, or nil.
SNAPSHOT is a plist with :percentRemaining and :unlimited."
  (when snapshot
    (let ((pct (plist-get snapshot :percentRemaining)))
      (cond
       ((eq (plist-get snapshot :unlimited) t)
        (format "%s: unlimited" label))
       ((numberp pct)
        ;; Round rather than %d-truncate so a fractional sliver such as
        ;; 0.4% doesn't read as a flat "0% remaining".
        (format "%s: %s%% remaining" label
                (string-trim-right (format "%.1f" pct) "\\.0")))
       (t nil)))))

;;;###autoload
(defun copilot-quota ()
  "Show the current Copilot usage quota reported by the server."
  (interactive)
  (if (null copilot--quota)
      (message "Copilot: no quota information reported yet.")
    (let* ((plan (plist-get copilot--quota :copilotPlan))
           (parts (delq nil
                        (list (and plan (format "plan: %s" plan))
                              (copilot--quota-snapshot-string
                               "chat" (plist-get copilot--quota :chat))
                              (copilot--quota-snapshot-string
                               "completions"
                               (plist-get copilot--quota :completions))
                              (copilot--quota-snapshot-string
                               "premium"
                               (plist-get copilot--quota
                                          :premium_interactions))))))
      (if parts
          (message "Copilot quota - %s" (string-join parts ", "))
        (message "Copilot: quota details unavailable.")))))

(defconst copilot--code-references-buffer-name "*copilot-code-references*"
  "Name of the buffer collecting public-code reference details.")

(defun copilot--code-reference-licenses (references)
  "Return a comma-separated, de-duplicated license list from REFERENCES."
  (let ((seen '()))
    (dolist (ref (append references nil))
      (when-let* ((license (plist-get ref :license)))
        (cl-pushnew license seen :test #'equal)))
    (string-join (nreverse seen) ", ")))

(defun copilot--code-reference-file-name (uri)
  "Return a display file name for reference URI, or a placeholder."
  (if (and (stringp uri) (not (string-empty-p uri)))
      (file-name-nondirectory (copilot--uri-to-path uri))
    "unknown file"))

(defun copilot--record-code-reference (name line matching references)
  "Append a public-code match to the code references buffer.
NAME, LINE, MATCHING and REFERENCES describe the matched region."
  (with-current-buffer (get-buffer-create copilot--code-references-buffer-name)
    ;; Set the mode only when the buffer is first created, so reading it
    ;; isn't disturbed as later matches are appended.
    (unless (derived-mode-p 'special-mode)
      (special-mode))
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (propertize (format "%s:%s\n" name line) 'face 'bold))
      (when (and (stringp matching) (not (string-empty-p matching)))
        (insert (format "  near: %s\n" (car (split-string matching "\n")))))
      (dolist (ref (append references nil))
        (insert (format "  [%s] %s\n"
                        (or (plist-get ref :license) "unknown")
                        (or (plist-get ref :url) ""))))
      (insert "\n"))))

(defun copilot--handle-code-reference (msg)
  "Handle a `copilot/ipCodeCitation' notification MSG.
Announce the public-code match and record its details.  The server's
method name keeps GitHub's \"citation\" wording, but copilot.el calls
these \"code references\" throughout."
  (when copilot-show-code-references
    (let* ((name (copilot--code-reference-file-name (plist-get msg :uri)))
           ;; `:citations' is the field name in the server payload.
           (references (plist-get msg :citations))
           (start (plist-get (plist-get msg :range) :start))
           (line (if (numberp (plist-get start :line))
                     (1+ (plist-get start :line))
                   "-"))
           (licenses (copilot--code-reference-licenses references)))
      (copilot--record-code-reference name line (plist-get msg :matchingText)
                                      references)
      (message "Copilot: suggestion near %s:%s matches public code%s"
               name line
               (if (string-empty-p licenses) "" (format " (%s)" licenses))))))

(copilot-on-notification 'copilot/ipCodeCitation
                         #'copilot--handle-code-reference)

;;;###autoload
(defun copilot-list-code-references ()
  "Show the buffer collecting public-code reference details.
These are GitHub's public-code references (suggestions that match
publicly available code), unrelated to Emacs `xref' cross-references."
  (interactive)
  (if-let* ((buf (get-buffer copilot--code-references-buffer-name)))
      (display-buffer buf)
    (message "Copilot: no public-code matches recorded yet.")))

(define-obsolete-function-alias 'copilot-list-code-citations
  'copilot-list-code-references "0.8.0")

(copilot-on-request
 'window/showMessageRequest
 (lambda (msg)
   (copilot--dbind (type message actions) msg
     (if (and actions (vectorp actions) (> (length actions) 0))
         (let* ((titles (mapcar (lambda (a) (plist-get a :title))
                                (append actions nil)))
                (chosen (completing-read
                         (format "Copilot (%s): "
                                 (pcase type (1 "Error") (2 "Warning")
                                        (3 "Info") (_ "Log")))
                         titles nil t)))
           (list :title chosen))
       (copilot--log (pcase type (1 'error) (2 'warning) (_ 'info))
                     "%s" message)
       ;; jsonrpc serializes nil as null; `:json-null' isn't valid JSON
       ;; for it and would keep the reply from being sent at all.
       nil))))

(copilot-on-request
 'window/showDocument
 (lambda (msg)
   (condition-case _err
       (copilot--dbind (uri external takeFocus) msg
         (let ((focus (not (eq takeFocus :json-false))))
           (cond
            ((or (eq external t) (string-match-p "\\`https?://" uri))
             (browse-url uri))
            ((string-prefix-p "file://" uri)
             (let* ((path (copilot--uri-to-path uri))
                    (buf (find-file-noselect path)))
               (if focus
                   (find-file path)
                 (display-buffer buf)))))
           (list :success t)))
     (error (list :success :json-false)))))

(copilot-on-request
 'window/workDoneProgress/create
 (lambda (msg)
   (puthash (plist-get msg :token) t copilot--progress-tokens)
   nil))

(copilot-on-notification
 '$/progress
 (lambda (msg)
   (copilot--dbind (token value) msg
     ;; Chat turns report progress too, under tokens of their own that
     ;; the lighter doesn't show: leave the mode line alone for them.
     (when (gethash token copilot--progress-tokens)
       (let ((kind (plist-get value :kind)))
         (cond
          ((equal kind "begin")
           (puthash token
                    (list :title (plist-get value :title)
                          :message (plist-get value :message)
                          :percentage (plist-get value :percentage))
                    copilot--progress-sessions))
          ((equal kind "report")
           (let ((session (gethash token copilot--progress-sessions)))
             (when session
               (when (plist-member value :message)
                 (plist-put session :message (plist-get value :message)))
               (when (plist-member value :percentage)
                 (plist-put session :percentage (plist-get value :percentage))))))
          ((equal kind "end")
           (remhash token copilot--progress-sessions)
           (remhash token copilot--progress-tokens)))
         (force-mode-line-update t))))))

(defun copilot--get-panel-completions (callback)
  "Get panel completions with CALLBACK."
  (copilot--async-request 'getPanelCompletions
                          (list :doc (copilot--generate-doc)
                                :panelId (generate-new-buffer-name "copilot-panel"))
                          :success-fn callback
                          :timeout-fn (lambda ()
                                        (copilot--log 'warning "Copilot server timeout."))))


(declare-function org-back-to-heading "org")

(defun copilot--panel-solution-at-point ()
  "Return the completion text of the panel solution at point, or nil.
The text is recovered from `copilot--panel-solutions' by the SHA
recorded on the enclosing heading, so a solution containing Org markup
is returned verbatim rather than by re-parsing its source block."
  (when (hash-table-p copilot--panel-solutions)
    (save-excursion
      (when (ignore-errors (org-back-to-heading t) t)
        (let ((sha (org-entry-get nil "SHA")))
          (and sha (gethash sha copilot--panel-solutions)))))))

(defun copilot-panel-accept-completion ()
  "Insert the panel solution at point into the buffer that requested it.
Meant to be called from the *copilot-panel* buffer populated by
`copilot-panel-complete'."
  (interactive)
  (let ((text (copilot--panel-solution-at-point))
        (target copilot--panel-target))
    (unless text
      (user-error "No Copilot solution at point"))
    (unless (and (markerp target) (buffer-live-p (marker-buffer target)))
      (user-error "The buffer this panel came from is no longer available"))
    (quit-window)
    (pop-to-buffer (marker-buffer target))
    (goto-char target)
    (insert text)
    (message "Copilot: inserted solution")))

(defvar copilot-panel-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'copilot-panel-accept-completion)
    (keymap-set map "C-c C-c" #'copilot-panel-accept-completion)
    map)
  "Keymap for `copilot-panel-mode'.")

(define-minor-mode copilot-panel-mode
  "Minor mode for the *copilot-panel* buffer.
Accept the solution at point with \\[copilot-panel-accept-completion]."
  :lighter " Copilot-Panel"
  :keymap copilot-panel-mode-map)

;;;###autoload
(defun copilot-panel-complete ()
  "Pop a buffer with a list of suggested completions based on the current file."
  (interactive)
  (require 'org)
  (setq copilot--last-doc-version copilot--doc-version)
  (setq copilot--panel-lang (copilot--get-language-id))
  (let ((target (point-marker)))
    (copilot--get-panel-completions
     (jsonrpc-lambda (&key solutionCountTarget)
       (copilot--log 'info "Synthesizing %d solutions..." solutionCountTarget)))
    (with-current-buffer (get-buffer-create "*copilot-panel*")
      (org-mode)
      (copilot-panel-mode 1)
      (let ((inhibit-read-only t))
        (erase-buffer))
      (setq buffer-read-only t)
      (setq copilot--panel-solutions (make-hash-table :test 'equal))
      (setq copilot--panel-target target))))

;;
;; UI
;;

(defun copilot-current-completion ()
  "Get current completion."
  (and (copilot--overlay-visible)
       (overlay-get copilot--overlay 'completion)))

(defface copilot-overlay-face
  '((t :inherit shadow))
  "Face for Copilot overlay.")

(defvar-local copilot--real-posn nil
  "Posn information without overlay.
To work around posn problems with after-string property.")

(defconst copilot-completion-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<tab>" #'copilot-accept-completion)
    (keymap-set map "TAB" #'copilot-accept-completion)
    (keymap-set map "C-<tab>" #'copilot-accept-completion-by-word)
    (keymap-set map "C-TAB" #'copilot-accept-completion-by-word)
    (keymap-set map "M-n" #'copilot-next-completion)
    (keymap-set map "M-p" #'copilot-previous-completion)
    map)
  "Keymap for Copilot completion overlay.
These bindings are active only while a completion overlay is
visible and otherwise fall through to their usual commands.  To
disable them, rebind or clear this map, for example
\(keymap-unset copilot-completion-map \"TAB\").")

(defun copilot--posn-advice (&rest args)
  "Remap posn if in `copilot-mode' with ARGS."
  (when copilot-mode
    (let ((pos (or (car-safe args) (point))))
      (when (and copilot--real-posn
                 (eq pos (car copilot--real-posn)))
        (cdr copilot--real-posn)))))

(defun copilot--get-or-create-keymap-overlay ()
  "Make or return the local copilot--keymap-overlay."
  (unless (overlayp copilot--keymap-overlay)
    (setq copilot--keymap-overlay (make-overlay 1 1 nil nil t))
    (overlay-put copilot--keymap-overlay 'keymap copilot-completion-map)
    (overlay-put copilot--keymap-overlay 'priority 101))
  copilot--keymap-overlay)

(defun copilot--get-overlay ()
  "Create or get overlay for Copilot."
  (unless (overlayp copilot--overlay)
    (setq copilot--overlay (make-overlay 1 1 nil nil t))
    (overlay-put copilot--overlay 'priority 100)
    (overlay-put
     copilot--overlay 'keymap-overlay (copilot--get-or-create-keymap-overlay))
    (dolist (hook '(modification-hooks insert-in-front-hooks insert-behind-hooks))
      (overlay-put copilot--overlay hook (list #'copilot--overlay-modified))))
  copilot--overlay)

(defun copilot--overlay-modified (_ov after &rest _)
  "Clear the completion overlay once the text under it has changed.
Called from the overlay's modification hooks, with AFTER non-nil after
the change.  Text inserted there by other code, say a chat command
filling in a commit message, would otherwise be hidden by the overlay
and then deleted by accepting it.  Typing is left to
`copilot--post-command', which keeps the overlay when the character
typed is the completion's next one.  So is vterm, which redraws the
line under the overlay from its process filter after every input."
  (when (and after
             (not (eq this-command 'self-insert-command))
             (not (derived-mode-p 'vterm-mode)))
    (copilot-clear-overlay)))

(defun copilot--overlay-end (ov)
  "Return the end position of overlay OV."
  (- (line-end-position) (overlay-get ov 'tail-length)))

(defun copilot--set-overlay-text (ov completion)
  "Set overlay OV with COMPLETION."
  (move-overlay ov (point) (line-end-position))

  ;; set overlay position for the keymap, to activate copilot-completion-map
  ;;
  ;; if the point is at the end of the buffer, we will create a
  ;; 0-length buffer. But this is ok, since the keymap will still
  ;; activate _so long_ as no other overlay contains the point.
  ;;
  ;; see https://github.com/copilot-emacs/copilot.el/issues/251 for details.
  (move-overlay (overlay-get ov 'keymap-overlay) (point) (min (point-max) (+ 1 (point))))

  (let* ((tail (buffer-substring (copilot--overlay-end ov) (line-end-position)))
         (p-completion (concat (propertize completion 'face 'copilot-overlay-face)
                               tail)))
    (if (eolp)
        (progn
          (overlay-put ov 'after-string "") ; make sure posn is correct
          (setq copilot--real-posn (cons (point) (posn-at-point)))
          (put-text-property 0 1 'cursor t p-completion)
          (overlay-put ov 'display "")
          (overlay-put ov 'after-string p-completion))
      (overlay-put ov 'display (substring p-completion 0 1))
      (overlay-put ov 'after-string (substring p-completion 1)))
    (overlay-put ov 'completion completion)
    (overlay-put ov 'start (point))))

(defun copilot--display-overlay-completion (completion command full-insert-text start end)
  "Show COMPLETION with COMMAND and FULL-INSERT-TEXT between START and END.

`save-excursion' is not necessary since there is only one caller, and they are
already saving an excursion.  This is also a private function."
  (copilot-clear-overlay)
  (when (and (not (string-blank-p completion))
             (or (<= start (point))))
    (let* ((ov (copilot--get-overlay)))
      (overlay-put ov 'tail-length (- (line-end-position) end))
      (copilot--set-overlay-text ov completion)
      (overlay-put ov 'command command)
      (overlay-put ov 'full-insert-text full-insert-text)
      (overlay-put ov 'completion-start start)
      (when command
        (copilot--notify 'textDocument/didShowCompletion
                         (list :item (list :command command)))))))

(defun copilot-clear-overlay (&optional _is-accepted)
  "Clear Copilot overlay."
  (interactive)
  (copilot--cancel-completion)
  (when (copilot--overlay-visible)
    (delete-overlay copilot--overlay)
    (delete-overlay copilot--keymap-overlay)
    (setq copilot--real-posn nil)))

(defun copilot-accept-completion (&optional transform-fn)
  "Accept completion.
Return t if there is a completion.  Use TRANSFORM-FN to transform completion if
provided."
  (interactive)
  (when (copilot--overlay-visible)
    (let* ((completion (overlay-get copilot--overlay 'completion))
           (start (overlay-get copilot--overlay 'start))
           (end (copilot--overlay-end copilot--overlay))
           (command (overlay-get copilot--overlay 'command))
           (full-insert-text (overlay-get copilot--overlay 'full-insert-text))
           (t-completion (funcall (or transform-fn #'identity) completion))
           (completion-start (overlay-get copilot--overlay 'completion-start)))
      ;; If there is extra indentation before the point, delete it and shift the completion
      (when (and (< completion-start (point))
                 ;; Region we are about to delete contains only blanks …
                 (string-blank-p (buffer-substring-no-properties completion-start (point)))
                 ;; … *and* everything from BOL to completion-start is blank
                 ;; as well — i.e. we are really inside the leading indentation.
                 (string-blank-p (buffer-substring-no-properties (line-beginning-position) completion-start)))
        (setq start completion-start)
        (setq end (- end (- (point) completion-start)))
        (delete-region completion-start (point)))
      (let ((is-partial (and (string-prefix-p t-completion completion)
                             (not (string-equal t-completion completion)))))
        (if is-partial
            ;; Partial acceptance
            (when command
              (let* ((prefix-len (- (length full-insert-text) (length completion)))
                     (accepted-length (+ prefix-len (length t-completion))))
                (copilot--notify 'textDocument/didPartiallyAcceptCompletion
                                 (list :item (list :command command)
                                       :acceptedLength accepted-length))))
          ;; Full acceptance
          (when command
            (copilot--async-request 'workspace/executeCommand
                                    command)))
        (copilot-clear-overlay t)
        (if (derived-mode-p 'vterm-mode)
            (progn
              (unless is-partial (vterm-delete-region start end))
              (vterm-insert t-completion))
          (unless is-partial (delete-region start end))
          (insert t-completion))
        ;; if it is a partial completion, show remaining text
        (when is-partial
          (copilot--set-overlay-text (copilot--get-overlay) (string-remove-prefix t-completion completion))))
      t)))

(defmacro copilot--define-accept-completion-by-action (func-name action)
  "Define function FUNC-NAME to accept completion by ACTION."
  `(defun ,func-name (&optional n)
     (interactive "p")
     (setq n (or n 1))
     (copilot-accept-completion (lambda (completion)
                                  (with-temp-buffer
                                    (insert completion)
                                    (goto-char (point-min))
                                    (funcall ,action n)
                                    (buffer-substring-no-properties (point-min) (point)))))))

(copilot--define-accept-completion-by-action copilot-accept-completion-by-word #'forward-word)
(copilot--define-accept-completion-by-action copilot-accept-completion-by-line #'forward-line)
(copilot--define-accept-completion-by-action copilot-accept-completion-by-sentence #'forward-sentence)
(copilot--define-accept-completion-by-action copilot-accept-completion-by-paragraph #'forward-paragraph)

(defun copilot--uppercase-char-p (char)
  "Return non-nil when CHAR is uppercase in the current locale."
  (and (characterp char)
       (let ((up (upcase char))
             (down (downcase char)))
         (and (not (eq up down)) (eq char up)))))

(defun copilot--completion-chunk-to-char (completion char count include-char)
  "Return COMPLETION substring up to CHAR.
COUNT specifies the occurrence.  INCLUDE-CHAR toggles whether CHAR stays
in.  Uppercase CHAR disables `case-fold-search'."
  (let ((count (or count 1)))
    (when (<= count 0)
      (user-error "COUNT must be positive"))
    (with-temp-buffer
      (insert completion)
      (goto-char (point-min))
      (let ((case-fold-search (if (copilot--uppercase-char-p char)
                                  nil case-fold-search)))
        (search-forward (char-to-string char) nil nil count)
        (unless include-char
          (backward-char))
        (buffer-substring-no-properties (point-min) (point))))))

(defun copilot-accept-completion-up-to-char (char &optional count)
  "Accept completion up to but excluding CHAR.
COUNT must be positive; signal an error if CHAR does not occur COUNT times.
Uppercase CHAR disables `case-fold-search', mirroring `zap-up-to-char'."
  (interactive (list (read-char "Accept completion up to char: ")
                     (prefix-numeric-value current-prefix-arg)))
  (copilot-accept-completion
   (lambda (completion)
     (copilot--completion-chunk-to-char completion char count nil))))

(defun copilot-accept-completion-to-char (char &optional count)
  "Accept completion up to and including CHAR.
COUNT must be positive; signal an error if CHAR does not occur COUNT times.
Uppercase CHAR disables `case-fold-search', mirroring `zap-to-char'."
  (interactive (list (read-char "Accept completion through char: ")
                     (prefix-numeric-value current-prefix-arg)))
  (copilot-accept-completion
   (lambda (completion)
     (copilot--completion-chunk-to-char completion char count t))))

(defun copilot--show-completion (completion-data)
  "Show COMPLETION-DATA."
  (when (copilot--satisfy-display-predicates)
    (copilot--dbind
        (((:insertText insert-text)) command range)
        completion-data
      (save-excursion
        (save-restriction
          (widen)
          (let* ((p (point))
                 (full-insert-text insert-text)
                 (line (map-nested-elt range '(:start :line)))
                 (start-char (map-nested-elt range '(:start :character)))
                 (end-char (map-nested-elt range '(:end :character)))
                 (goto-line! (lambda ()
                               (goto-char (point-min))
                               (forward-line line)))
                 (start (progn
                          (funcall goto-line!)
                          (copilot--goto-utf16-offset start-char)
                          (let* ((cur-line (buffer-substring-no-properties (point) (line-end-position)))
                                 (common-prefix-len (length (copilot--string-common-prefix insert-text cur-line))))
                            (setq insert-text (substring insert-text common-prefix-len))
                            (forward-char common-prefix-len)
                            (point))))
                 (end (progn
                        (funcall goto-line!)
                        (copilot--goto-utf16-offset end-char)
                        (point)))
                 (fixed-completion (copilot-balancer-fix-completion start end insert-text)))
            (goto-char p)
            (pcase-let ((`(,start ,end ,balanced-text) fixed-completion))
              (copilot--display-overlay-completion balanced-text command full-insert-text start end))))))))

(defvar-local copilot--track-changes-id nil
  "Tracker id from `track-changes-register' for this buffer.")

(defvar-local copilot--doc-uri nil
  "URI the current buffer is open under in the server, or nil.
The buffer's URI follows its file or buffer name, which `write-file',
`set-visited-file-name' or `rename-buffer' can change after the buffer
was opened.")

(defun copilot--ensure-doc-open ()
  "Ensure the current buffer has been opened with the Copilot server.
Sends workspace folder and `textDocument/didOpen' notifications if
the buffer has not been registered yet.  Safe to call multiple times."
  ;; Restart a dead server first, so the checks below look at what the
  ;; new server has open rather than at what the dead one had.
  (copilot--ensure-server)
  ;; Send the edits `track-changes' still holds, so the server is up to
  ;; date before the buffer is opened or anything is asked about it: a
  ;; didOpen would carry them too, and they'd reach the server twice.
  (when copilot--track-changes-id
    (copilot--track-changes-signal copilot--track-changes-id))
  (unless (copilot--doc-opened-p)
    (when-let* ((root (copilot--workspace-root))
                (root-uri (copilot--path-to-uri root)))
      (unless (member root-uri copilot--workspace-folders)
        (push root-uri copilot--workspace-folders)
        (copilot--notify 'workspace/didChangeWorkspaceFolders
                         (list :event
                               (list :added (vector (list :uri root-uri
                                                          :name (file-name-nondirectory
                                                                 (directory-file-name root))))
                                     :removed [])))))
    ;; Close a buffer opened under another URI before opening it under
    ;; the current one, as the server knows it by the URI alone.
    (copilot--on-doc-close)
    (push (current-buffer) copilot--opened-buffers)
    (setq copilot--doc-uri (copilot--get-uri))
    (copilot--notify 'textDocument/didOpen
                     (list :textDocument (list :uri copilot--doc-uri
                                               :languageId (copilot--get-language-id)
                                               :version copilot--doc-version
                                               :text (copilot--get-source))))))

(defun copilot--doc-opened-p ()
  "Return non-nil if the current buffer is open in the running server.
A buffer opened in a server that has since died is not: the server that
replaces it has never seen the buffer.  Nor is one whose URI has changed
since it was opened, which has to be reopened under the new one."
  (and (copilot--connection-alivep)
       (seq-contains-p copilot--opened-buffers (current-buffer))
       (equal copilot--doc-uri (copilot--get-uri))))

(defun copilot--on-doc-focus (window)
  "Notify that the document WINDOW has been focussed or opened."
  ;; When switching windows, this function is called twice, once for the
  ;; window losing focus and once for the window gaining focus. We only want to
  ;; send a notification for the window gaining focus and only if the buffer has
  ;; copilot-mode enabled.
  (when (and copilot-mode (eq window (selected-window)))
    (if (copilot--doc-opened-p)
        (copilot--notify 'textDocument/didFocus
                         (list :textDocument (list :uri (copilot--get-uri))))
      (copilot--ensure-doc-open))))

(defun copilot--on-doc-close (&rest _args)
  "Notify that the document has been closed."
  (when (seq-contains-p copilot--opened-buffers (current-buffer))
    (when (copilot--connection-alivep)
      (jsonrpc-notify copilot--connection 'textDocument/didClose
                      (list :textDocument
                            (list :uri (or copilot--doc-uri (copilot--get-uri))))))
    (setq copilot--opened-buffers (delete (current-buffer) copilot--opened-buffers))
    (setq copilot--doc-uri nil)))

;;;###autoload
(defun copilot-complete (&optional cycle)
  "Complete at the current point.
Show the first suggestion, or with CYCLE 1 or -1 the one after or before
it, as cycling to the server's new suggestions does."
  (interactive)
  (copilot--ensure-doc-open)
  (setq copilot--last-doc-version copilot--doc-version)
  (setq copilot--completion-initiated-p t)

  (setq copilot--completion-cache nil)
  (setq copilot--completion-idx 0)

  (let ((called-interactively (called-interactively-p 'interactive))
        (request-doc-version copilot--doc-version)
        (request-point (point))
        (request-mode copilot-mode))
    (copilot--get-completion
     (lambda (response)
       ;; A late reply is only good for the text and position it was
       ;; asked for; once point moves or the mode goes off, nothing
       ;; would place or clear its overlay correctly.
       (when (and (= request-doc-version copilot--doc-version)
                  (= request-point (point))
                  (eq request-mode copilot-mode))
         (let ((items (copilot--normalize-completion-response response)))
           (setq copilot--completion-cache items
                 copilot--completion-cache-tick (buffer-chars-modified-tick))
           (if items
               (progn
                 (when (and cycle (cdr items))
                   (setq copilot--completion-idx (mod cycle (length items))))
                 (copilot--show-completion
                  (nth copilot--completion-idx items)))
             (when called-interactively
               (copilot--log 'warning "No completion is available."))))))
     (if called-interactively 1 2))))

;;
;; integration with track-changes
;;

(defun copilot--lsp-range-end-from-oldtext (beg oldtext)
  "Compute old end position plist for change at BEG replacing OLDTEXT."
  (if (string-empty-p oldtext)
      ;; Optimization for pure insertions
      (copilot--lsp-pos beg)
    (let* ((start (copilot--lsp-pos beg))
           (start-line (plist-get start :line))
           (start-char (plist-get start :character))
           (end-info (with-temp-buffer
                       (insert oldtext)
                       (goto-char (point-max))
                       (cons (1- (line-number-at-pos))
                             (copilot--utf16-offset))))
           (num-newlines (car end-info))
           (end-char (cdr end-info)))
      (list :line (+ start-line num-newlines)
            :character (if (= num-newlines 0)
                           (+ start-char (copilot--utf16-strlen oldtext))
                         end-char)))))

(defun copilot--track-changes-signal (id &optional _distance)
  "Handle `track-changes' signal for given tracker ID.
Fetch the changes and notify the language server."
  (condition-case err
      (save-restriction
        (widen)
        (track-changes-fetch
         id
         (lambda (beg end before)
           (cl-incf copilot--doc-version)
           ;; A buffer the server hasn't opened yet (or a dead server had
           ;; open) gets its whole text in the `didOpen', so there is
           ;; nothing to send.
           (when (copilot--doc-opened-p)
             (let ((change
                    (if (eq before 'error)
                        ;; `track-changes' lost sync (after an edit through
                        ;; an indirect buffer, say): resend the text.
                        (list :text (copilot--get-source))
                      (list :range
                            (list :start (copilot--lsp-pos beg)
                                  :end (copilot--lsp-range-end-from-oldtext
                                        beg (or before "")))
                            :text (buffer-substring-no-properties beg end)))))
               (copilot--notify
                'textDocument/didChange
                (list :textDocument (list :uri copilot--doc-uri
                                          :version copilot--doc-version)
                      :contentChanges (vector change))))))))
    (error
     (copilot--log 'error "Change fetch failed: %s" (error-message-string err)))))

(defun copilot--on-clone-indirect-buffer ()
  "Give a cloned indirect buffer a change tracker of its own.
`make-indirect-buffer' copies the local variables of the base buffer
into a clone, so the clone starts out holding the tracker of its base."
  (when copilot--track-changes-id
    (copilot--track-changes-forget-inherited)
    (setq copilot--track-changes-id nil)
    (when copilot-mode
      (setq copilot--track-changes-id
            (track-changes-register #'copilot--track-changes-signal)))))

(defun copilot--track-changes-forget-inherited ()
  "Drop the `track-changes' state the current buffer copied from its base.
A clone shares the trackers and state objects of its base buffer, yet
each buffer runs the change hooks for its own edits only.  The two then
update the same objects from different histories, which trips the
assertions of `track-changes-fetch'.  Every tracker the clone inherited
belongs to the base buffer, so all of them are dropped.

Do nothing once the buffer has trackers of its own, so that several
functions on `clone-indirect-buffer-hook' can each call this."
  (let ((base (buffer-base-buffer))
        (trackers (buffer-local-value 'track-changes--trackers
                                      (current-buffer))))
    (when (and base trackers
               (eq trackers
                   (buffer-local-value 'track-changes--trackers base)))
      (remove-hook 'before-change-functions #'track-changes--before t)
      (remove-hook 'after-change-functions #'track-changes--after t)
      (dolist (entry (buffer-local-variables))
        (let ((variable (car-safe entry)))
          (when (and variable
                     (string-prefix-p "track-changes--"
                                      (symbol-name variable)))
            (kill-local-variable variable)))))))

;;
;; minor mode
;;

(defcustom copilot-disable-predicates nil
  "A list of predicate functions with no argument to disable Copilot.
Copilot will not be triggered if any predicate returns t."
  :type '(repeat function)
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-enable-predicates '(evil-insert-state-p copilot--buffer-changed)
  "A list of predicate functions with no argument to enable Copilot.
Copilot will be triggered only if all predicates return t."
  :type '(repeat function)
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-disable-display-predicates nil
  "A list of predicate functions with no argument to disable Copilot.
Copilot will not show completions if any predicate returns t."
  :type '(repeat function)
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defcustom copilot-enable-display-predicates nil
  "A list of predicate functions with no argument to enable Copilot.
Copilot will show completions only if all predicates return t."
  :type '(repeat function)
  :group 'copilot
  :package-version '(copilot . "0.1"))

(defun copilot--satisfy-predicates (enable disable)
  "Return t if all predicates in ENABLE return t and none in DISABLE do."
  (and (cl-every (lambda (pred)
                   (if (functionp pred) (funcall pred) t))
                 enable)
       (cl-notany (lambda (pred)
                    (if (functionp pred) (funcall pred) nil))
                  disable)))

(defun copilot--pre-command ()
  "Handle `pre-command-hook' for Copilot.
Clear the overlay for commands in `copilot-clear-overlay-on-commands' so
that display-based motions (such as `beginning-of-visual-line') work
consistently even when the overlay is visible.
In `overwrite-mode', also clear a mid-line overlay before a character
is typed: the overlay's display string makes the rest of the line one
column wide, so the typed character would replace all of it."
  (when (and this-command
             (copilot--overlay-visible)
             (or (memq this-command copilot-clear-overlay-on-commands)
                 (and overwrite-mode
                      (not (eolp))
                      (or (eq this-command 'self-insert-command)
                          (eq this-original-command 'self-insert-command)))))
    (copilot-clear-overlay)))

(defun copilot--satisfy-trigger-predicates ()
  "Return t if all trigger predicates are satisfied."
  (copilot--satisfy-predicates copilot-enable-predicates copilot-disable-predicates))

(defun copilot--satisfy-display-predicates ()
  "Return t if all display predicates are satisfied."
  (copilot--satisfy-predicates copilot-enable-display-predicates copilot-disable-display-predicates))

(defun copilot--post-command ()
  "Complete in `post-command-hook' hook."
  (let ((completion-initiated copilot--completion-initiated-p))
    (setq copilot--completion-initiated-p nil)
    (when (and this-command
               (not completion-initiated)
               (not (and (symbolp this-command)
                         (or
                          (string-prefix-p "copilot-" (symbol-name this-command))
                          (member this-command copilot-clear-overlay-ignore-commands)
                          ;; `this-original-command' captures remapped helpers like
                          ;; `universal-argument-more' and `digit-argument'.
                          (member this-original-command copilot-clear-overlay-ignore-commands)
                          (member this-original-command copilot--hardcoded-clear-overlay-ignore-commands)
                          (copilot--self-insert this-command)))))
      (copilot-clear-overlay)
      (when copilot--post-command-timer
        (cancel-timer copilot--post-command-timer))
      (when (numberp copilot-idle-delay)
        (setq copilot--post-command-timer
              (run-with-idle-timer copilot-idle-delay
                                   nil
                                   #'copilot--post-command-debounce
                                   (current-buffer)))))))

(defun copilot--self-insert (command)
  "Handle the case where the char just inserted is the start of the completion.
If so, update the overlays and continue.  COMMAND is the command that triggered
in `post-command-hook'."
  (when (and (eq command 'self-insert-command)
             (copilot--overlay-visible)
             (copilot--satisfy-display-predicates))
    (let* ((ov copilot--overlay)
           (completion (overlay-get ov 'completion)))
      ;; The char just inserted is the next char of completion
      (when (eq last-command-event (elt completion 0))
        (if (= (length completion) 1)
            ;; If there is only one char in the completion, accept it
            (copilot-accept-completion)
          (copilot--set-overlay-text ov (substring completion 1)))))))

(defun copilot--post-command-debounce (buffer)
  "Complete in BUFFER."
  (when (and (buffer-live-p buffer)
             (equal (current-buffer) buffer)
             copilot-mode
             (copilot--satisfy-trigger-predicates))
    (copilot-complete)
    ;; Clear the flag: idle timers don't trigger `post-command-hook', so the
    ;; flag would otherwise persist and cause the next real command to skip
    ;; overlay clearing.
    (setq copilot--completion-initiated-p nil)))

;;
;; Minor mode definition
;;

(defvar copilot-mode-map (make-sparse-keymap)
  "Keymap for Copilot minor mode.
Use this for custom bindings in `copilot-mode'.")

(easy-menu-define copilot-mode-menu copilot-mode-map "Copilot menu."
  '("Copilot"
    ["Complete" copilot-complete]
    ["Clear Overlay" copilot-clear-overlay]
    ["Accept Completion" copilot-accept-completion]
    ["Accept Completion by Word" copilot-accept-completion-by-word]
    ["Accept Completion by Line" copilot-accept-completion-by-line]
    ["Accept Completion by Paragraph" copilot-accept-completion-by-paragraph]
    ["Next Completion" copilot-next-completion]
    ["Previous Completion" copilot-previous-completion]
    ["Panel Complete" copilot-panel-complete]
    "--"
    ["Chat" copilot-chat]
    ["Chat Send Region" copilot-chat-send-region]
    ["Chat Reset" copilot-chat-reset]
    "--"
    ["Toggle NES Mode" copilot-nes-mode]
    "--"
    ["Select Completion Model" copilot-select-completion-model]
    ["Select Chat Model" copilot-chat-select-model]
    ["Login" copilot-login]
    ["Logout" copilot-logout]
    "--"
    ["Install Server" copilot-install-server]
    ["Reinstall Server" copilot-reinstall-server]
    ["Uninstall Server" copilot-uninstall-server]
    ["Diagnose" copilot-diagnose]))

(defun copilot--on-change-major-mode ()
  "Turn `copilot-mode' off before the major mode changes.
`kill-all-local-variables' would otherwise wipe the buffer's tracker,
document version and overlay behind the server's back, leaving the
buffer open there with its old language and the overlay stranded.  The
new mode's hooks (or `global-copilot-mode') can then turn it on again
and reopen the buffer as a new document."
  (copilot-mode -1))

(defun copilot--mode-setup ()
  "Set up copilot mode."
  (add-hook 'pre-command-hook #'copilot--pre-command nil 'local)
  (add-hook 'post-command-hook #'copilot--post-command nil 'local)
  ;; Hook onto both window-selection-change-functions and window-buffer-change-functions
  ;; since both are separate ways of 'focussing' a buffer.
  (add-hook 'window-selection-change-functions #'copilot--on-doc-focus nil 'local)
  (add-hook 'window-buffer-change-functions #'copilot--on-doc-focus nil 'local)
  (add-hook 'kill-buffer-hook #'copilot--on-doc-close nil 'local)
  (add-hook 'change-major-mode-hook #'copilot--on-change-major-mode nil 'local)
  (add-hook 'clone-indirect-buffer-hook #'copilot--on-clone-indirect-buffer)
  (unless copilot--track-changes-id
    (setq copilot--track-changes-id
          (track-changes-register #'copilot--track-changes-signal)))
  ;; The mode may be activated manually while focus remains on the current
  ;; window/buffer.  Open the document only if it is really shown there: the
  ;; mode is also enabled in buffers nobody looks at (e.g. by
  ;; `global-copilot-mode' while jsonrpc sets up the server's own buffers),
  ;; and those are opened when first displayed or completed in.
  (when (eq (window-buffer (selected-window)) (current-buffer))
    (copilot--on-doc-focus (selected-window))))

(defun copilot--mode-teardown ()
  "Tear down copilot mode."
  (remove-hook 'pre-command-hook #'copilot--pre-command 'local)
  (remove-hook 'post-command-hook #'copilot--post-command 'local)
  (remove-hook 'window-selection-change-functions #'copilot--on-doc-focus 'local)
  (remove-hook 'window-buffer-change-functions #'copilot--on-doc-focus 'local)
  (remove-hook 'kill-buffer-hook #'copilot--on-doc-close 'local)
  (remove-hook 'change-major-mode-hook #'copilot--on-change-major-mode 'local)
  (when copilot--track-changes-id
    (track-changes-unregister copilot--track-changes-id)
    (setq copilot--track-changes-id nil))
  ;; Send the close event for the active buffer since activating the mode will open it again.
  (copilot--on-doc-close))

;;;###autoload
(define-minor-mode copilot-mode
  "Minor mode for Copilot."
  :init-value nil
  :lighter (:eval (copilot--status-lighter))
  (copilot-clear-overlay)
  (advice-add 'posn-at-point :before-until #'copilot--posn-advice)
  (if copilot-mode
      (copilot--mode-setup)
    (copilot--mode-teardown)))

(defun copilot-turn-on-unless-buffer-read-only ()
  "Turn on `copilot-mode' if the buffer is writable and not internal.
Skip read-only buffers, minibuffers, hidden internal buffers whose
names start with a space, and Copilot's own buffers, whose names start
with \"*copilot\" (the panel, the server log, and the stderr buffer
jsonrpc puts in `fundamental-mode' while connecting to the server).
Skip buffers larger than `copilot-max-char' too, which the language
server would get whole."
  (unless (or buffer-read-only
              (minibufferp)
              (string-prefix-p " " (buffer-name))
              (string-prefix-p "*copilot" (buffer-name))
              (and (>= copilot-max-char 0)
                   (> (buffer-size) copilot-max-char)))
    (copilot-mode 1)))

;;;###autoload
(define-global-minor-mode global-copilot-mode
  copilot-mode copilot-turn-on-unless-buffer-read-only)

(provide 'copilot)
;;; copilot.el ends here
