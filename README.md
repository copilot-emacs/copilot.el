[![JCS-ELPA](https://raw.githubusercontent.com/jcs-emacs/badges/master/elpa/v/copilot.svg)](https://jcs-emacs.github.io/jcs-elpa/#/copilot)
[![MELPA](http://melpa.org/packages/copilot-badge.svg)](http://melpa.org/#/copilot)
[![MELPA Stable](http://stable.melpa.org/packages/copilot-badge.svg)](http://stable.melpa.org/#/copilot)
[![CI](https://github.com/copilot-emacs/copilot.el/actions/workflows/test.yml/badge.svg)](https://github.com/copilot-emacs/copilot.el/actions/workflows/test.yml)

# Copilot.el

Copilot.el is an Emacs plugin for [GitHub Copilot][]. It provides inline
completions (ghost text), an interactive chat interface, and Next Edit
Suggestions — all powered by the official [@github/copilot-language-server][].

![Typing a Python function signature brings up its body as ghost text: C-TAB accepts it a word at a time and TAB takes the rest, then a second function is completed using the first](assets/completion.gif)

The plugin talks to the Copilot language server over JSON-RPC, using `jsonrpc.el`
directly rather than going through an LSP client like eglot. This is a
deliberate choice — most of the Copilot protocol is non-standard LSP, and a
single global server is shared across all buffers and projects. See
[doc/design.md](doc/design.md) for the full rationale.

> [!NOTE]
>
> You need access to [GitHub Copilot][] to use this plugin. The service introduced a free tier in early 2025.

-----------
[![GitHub Sponsors](https://img.shields.io/github/sponsors/bbatsov?style=flat&logo=github&label=Sponsors&color=ea4aaa)](https://github.com/sponsors/bbatsov)
[![Patreon](https://img.shields.io/badge/patreon-donate-orange.svg)](https://www.patreon.com/bbatsov)
[![Paypal](https://www.paypalobjects.com/en_US/i/btn/btn_donate_SM.gif)](https://www.paypal.me/bbatsov)

Bozhidar (a.k.a. Bug, copilot.el's maintainer) spends a lot of time keeping
copilot.el in step with the Copilot language server, which ships new releases
several times a week. That's a lot of work and not all of it is fun!

**Please consider [supporting financially copilot.el's ongoing development](#funding).**

## Requirements

`copilot.el` requires Emacs 27.2+ and the following packages (installed automatically from MELPA):

- `editorconfig`
- `jsonrpc`
- `compat`
- `track-changes`

[@github/copilot-language-server][] ships precompiled native binaries for macOS, Linux, and Windows, each on x64 and ARM64.  `copilot-install-server` installs the server with npm whenever it finds npm, and falls back to downloading the native binary for your platform otherwise.  To skip npm and Node.js even when they are around, run `M-x copilot-install-server-native` instead (with `copilot-lsp-server-version` pinned, the native binaries go back to server 1.366.0).  The npm install needs Node.js 22+.  When the `node` first on your `PATH` is older than that (say, an nvm default pinned to an old release), point `copilot-node-executable` at a newer one; both the server and `copilot-install-server` will use it.

## Quick Start

```elisp
(use-package copilot
  :ensure t
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)
              ("TAB" . copilot-accept-completion)
              ("C-<tab>" . copilot-accept-completion-by-word)
              ("C-TAB" . copilot-accept-completion-by-word)
              ("C-n" . copilot-next-completion)
              ("C-p" . copilot-previous-completion)))
```

Then run `M-x copilot-install-server` and `M-x copilot-login`. That's it!

## Installation

### MELPA

The simplest way to install `copilot.el` is from [MELPA](https://melpa.org/#/copilot):

```elisp
(use-package copilot
  :ensure t)
```

Or `M-x package-install RET copilot RET`.

### Emacs 30+ (use-package :vc)

```elisp
(use-package copilot
  :vc (:url "https://github.com/copilot-emacs/copilot.el"
            :rev :newest
            :branch "main"))
```

### Emacs 27-29 (straight / quelpa)

`straight.el`:

```elisp
(use-package copilot
  :straight (:host github :repo "copilot-emacs/copilot.el" :files ("*.el"))
  :ensure t)
```

`quelpa` + `quelpa-use-package`:

```elisp
(use-package copilot
  :quelpa (copilot :fetcher github
                   :repo "copilot-emacs/copilot.el"
                   :branch "main"
                   :files ("*.el")))
```

### Manual

Clone this repository, make sure the dependencies listed in [Requirements](#requirements) are installed, then:

```elisp
(add-to-list 'load-path "/path/to/copilot.el")
(require 'copilot)
(require 'copilot-chat)
(require 'copilot-nes)
(require 'copilot-menu)
```

There are no autoloads in a manual install, so chat, NES and the menu have to be loaded explicitly. Drop the ones you don't use.

### Doom Emacs

<details>

Add package definition to `~/.doom.d/packages.el`:

```elisp
(package! copilot
  :recipe (:host github :repo "copilot-emacs/copilot.el" :files ("*.el")))
```

Configure copilot in `~/.doom.d/config.el`:

```elisp
;; accept completion from copilot and fallback to company
(use-package! copilot
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . 'copilot-accept-completion)
              ("TAB" . 'copilot-accept-completion)
              ("C-TAB" . 'copilot-accept-completion-by-word)
              ("C-<tab>" . 'copilot-accept-completion-by-word)))
```

Strongly recommend to enable `childframe` option in `company` module (`(company +childframe)`) to prevent overlay conflict.

If pressing tab to complete sometimes doesn't work you might want to bind completion to another key or try:

```elisp
(after! (evil copilot)
  ;; Define the custom function that either accepts the completion or does the default behavior
  (defun my/copilot-tab-or-default ()
    (interactive)
    (if (and (bound-and-true-p copilot-mode)
             ;; Add any other conditions to check for active copilot suggestions if necessary
             )
        (copilot-accept-completion)
      (evil-insert 1))) ; Default action to insert a tab. Adjust as needed.

  ;; Bind the custom function to <tab> in Evil's insert state
  (evil-define-key 'insert 'global (kbd "<tab>") 'my/copilot-tab-or-default))
```

If you would love to configure indentation here, this is an example config that may work for you:

```elisp
(use-package! copilot
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . 'copilot-accept-completion)
              ("TAB" . 'copilot-accept-completion)
              ("C-TAB" . 'copilot-accept-completion-by-word)
              ("C-<tab>" . 'copilot-accept-completion-by-word)
              ("C-n" . 'copilot-next-completion)
              ("C-p" . 'copilot-previous-completion))

  :config
  (add-to-list 'copilot-indentation-alist '(prog-mode 2))
  (add-to-list 'copilot-indentation-alist '(org-mode 2))
  (add-to-list 'copilot-indentation-alist '(text-mode 2))
  (add-to-list 'copilot-indentation-alist '(clojure-mode 2))
  (add-to-list 'copilot-indentation-alist '(emacs-lisp-mode 2)))
```

</details>

### Spacemacs

<details>

Edit your `~/.spacemacs` to include the GitHub Copilot layer this will setup everything for you:

```elisp
;; ===================
;; dotspacemacs/layers
;; ===================

;; add or uncomment the auto-completion layer
;; add the GitHub Copilot layer
dotspacemacs-configuration-layers
'(
  ...
  auto-completion
  github-copilot
  ...
 )
```
For details about the default bindings please refer to the Spacemacs documentation for the
github-copilot layer.

</details>

After installing the package, run `M-x copilot-install-server` to install the language server, then `M-x copilot-login` to authenticate. You can verify everything works with `M-x copilot-diagnose` (`NotAuthorized` means you don't have a valid subscription).

`copilot-install-server` puts the server in `copilot-install-dir` (`.cache/copilot` in your `user-emacs-directory` by default), but that's the last place copilot.el looks for it. It first takes `copilot-server-executable` if that's an absolute path to an existing file, then looks the name (`copilot-language-server` by default) up on `exec-path`. A server installed by Homebrew, Nix or `npm install -g` therefore wins over the managed one, and `copilot-reinstall-server` won't upgrade it. Upgrade it with whatever installed it, or set `copilot-server-executable` to the full path of the binary you want.

## Configuration

### Completion trigger

Use `copilot-mode` to automatically provide completions in a buffer:

```elisp
(add-hook 'prog-mode-hook 'copilot-mode)
```

Or enable it globally with `global-copilot-mode`:

```elisp
(global-copilot-mode)
```

To customize when completions trigger, see `copilot-enable-predicates` and `copilot-disable-predicates`. To customize when completions are displayed, see `copilot-enable-display-predicates` and `copilot-disable-display-predicates`.

If you'd rather ask for completions yourself, keep `copilot-mode` on and set `copilot-idle-delay` to `nil`. Then nothing is requested automatically: `M-x copilot-complete` (bind it to a key you like) shows a completion at point, and moving or typing something else dismisses it. `copilot-mode` is still needed, as it's what keeps the server in sync with your edits.

`copilot-panel-complete` opens a `*copilot-panel*` buffer listing several suggestions for the point at once, sorted by score. Move to the one you want and press `RET` (or `C-c C-c`) to insert it back at the position you invoked the command from.

### Chat

`copilot-chat` opens an interactive chat with GitHub Copilot using the `conversation/*` LSP methods. The chat buffer streams responses in real time and automatically provides the current buffer as context.

```elisp
;; Start a chat (or send a follow-up if one is already open)
M-x copilot-chat

;; Send selected code with an optional prompt
M-x copilot-chat-send-region
```

Here's a chat in agent mode, writing tests for the file at hand and asking before it runs them:

![M-x copilot-chat asks for pytest tests for is_prime; in agent mode Copilot creates test_primes.py, asks for permission to run pytest, reports the tests passing, and the new file is opened](assets/chat.gif)

For anything longer than a quick question, `copilot-chat-compose` (`C-c C-e` in the chat buffer) pops a dedicated writable buffer where you can draft a multi-line, multi-paragraph message with the usual editing and yank commands, then send it with `C-c C-c` or cancel with `C-c C-k`. It sends the same way `copilot-chat` does: as a new conversation when none exists yet, or as a follow-up turn otherwise. `copilot-chat-display` (`C-c C-d`) just shows the existing chat buffer without sending anything.

There are also one-shot task commands that send the active region (or the function at point when no region is active) with a canned prompt, so you don't have to type anything; the answer streams into the chat buffer as usual:

- `copilot-chat-review` — review the code for bugs, risks, and improvements
- `copilot-chat-fix` — fix bugs or problems in the code
- `copilot-chat-doc` — document the code (docstrings and comments)
- `copilot-chat-optimize` — optimize the code for performance and readability
- `copilot-chat-write-tests` — write unit tests for the code

`copilot-chat-task` prompts for the task with completion and dispatches to the same machinery. The prompts live in `copilot-chat-task-prompts` and can be customized (or extended with your own tasks).

Beyond the prose feedback of `copilot-chat-review`, there is also native Copilot Code Review, the same reviewer behind GitHub's code review. `copilot-chat-review-changes` sends the repository's uncommitted changes (staged and unstaged, like a pre-commit review) to the dedicated review service, and `copilot-chat-review-region` does the same for the selected code. Instead of a streamed chat answer, these return structured review comments, rendered in the chat buffer with file, line, an explanation, and a suggested change when there is one. The review runs outside the chat conversation, so it never disturbs one in progress. Note that Copilot Code Review is a separate entitlement; when a subscription doesn't include it, the server's error ("GitHub Copilot Code Review is not enabled.") is shown in the chat buffer.

Key bindings in the `*copilot-chat*` buffer:
- **C-c RET** or **C-c C-c** — send a follow-up message
- **C-c C-e** — compose a multi-line message in a dedicated buffer
- **C-c C-k** — cancel streaming, or reset if idle
- **C-c C-i** — insert the code block at point into the source buffer
- **C-c M-w** — copy the code block at point to the kill ring
- **C-c /** — pick and send a slash command (`/explain`, `/fix`, `/tests`, ...)
- **C-c C-f** — attach a file as context for the next message
- **C-c C-d** — display the chat buffer without sending a message
- **C-c C-w** — copy the most recent response to the kill ring
- **C-c C-n** / **C-c C-p** — move to the next / previous exchange
- **C-c C-r** — regenerate the answer to the last request (with a prefix argument, edit it first)
- **C-c C-t** — rate the current response as good or bad
- **q** — quit the chat window

Attach extra context for the next message with `copilot-chat-add-file-reference` (`C-c C-f`) or `copilot-chat-add-region-reference`; `copilot-chat-clear-references` drops anything pending.

`copilot-chat-retry` regenerates the last answer: it deletes the dead turn on the server and re-sends the request. The original exchange stays put until the new answer arrives and then is replaced, so the buffer ends up with a single clean exchange, and a failed regenerate leaves the original untouched. `copilot-chat-rate-response` (and the `copilot-chat-thumbs-up` / `copilot-chat-thumbs-down` shortcuts) sends good/bad feedback about the current response to GitHub; it is telemetry only and has no local effect.

The chat buffer's header line shows at a glance which mode is active (Agent, Ask, or a selected custom mode), which model answers, and for an agent-kind mode how many tools are available. Set `copilot-chat-show-status-header` to `nil` to hide it; the setting is read when the chat buffer is created, so it takes effect for new chat buffers.

Beyond the `copilot-chat-use-agent-mode` toggle (which flips between plain Agent and Ask), `M-x copilot-chat-select-mode` lets you pick any mode the server reports: the built-in `Ask` and `Agent`, plus any custom project modes. Tool-call confirmation, tool registration, and the tool count in the header apply to every agent-kind mode, not just `Agent`. The choice applies from your next message on, in the current conversation too, since the mode is sent with every turn; until you pick one, `copilot-chat-use-agent-mode` still decides between Agent and Ask.

While a reply is being prepared, a small animated indicator is shown under the `Copilot:` label so the wait before the first streamed chunk no longer looks dead; it disappears as soon as the reply starts (or the turn ends, is cancelled, or errors). Set `copilot-chat-show-thinking-indicator` to `nil` to turn it off. While a reply streams the chat window follows the new output only when it is already at the bottom, so you can scroll up to re-read an earlier part of a long response without the stream yanking you back down.

When a turn finishes and you have looked away from the chat, copilot.el raises a desktop notification so you don't have to keep watching it stream. It fires only if the turn took at least `copilot-chat-notify-after-seconds` (10 by default, `nil` disables it) and the chat buffer is not the one in your selected window. The backend prefers D-Bus, falls back to `osascript` on macOS, and to a plain `message` elsewhere; override it via `copilot-chat-notify-function`.

Chat sessions can be persisted across Emacs restarts. Set `copilot-chat-save-history` to `t` (it is off by default, since transcripts land on disk in plain text) and the whole session is saved after each completed turn, one file per workspace under `copilot-chat-history-directory` (`~/.emacs.d/copilot-chat-history/` by default). `M-x copilot-chat-restore` brings the saved conversation back: the transcript reappears in the chat buffer, and the next message continues it with the full context (the saved turns are replayed to the server when the new conversation starts). `copilot-chat-clear-history` deletes the current workspace's saved history; `copilot-chat-reset` clears only the live session and leaves the file alone.

On a long-running conversation, `copilot-chat-compact` asks the server to summarize the discussion so far, reclaiming token budget while the conversation continues (the visible transcript is left as-is). The server already compacts automatically as the context fills; this triggers the same summarization on demand and reports how many turns were compacted and the resulting context usage. It is a no-op when there have been no new turns since the last compaction.

`copilot-chat-rewrite` rewrites the active region according to a free-form instruction (e.g. "make it iterative"). The rewritten code is shown as a diff-style preview against the region and applied only after you confirm, so nothing is changed behind your back; the region is tracked with markers, so edits elsewhere in the buffer while the request is in flight are fine, while edits to the region itself drop the rewrite. The instruction preamble can be customized via `copilot-chat-rewrite-prompt`, the applied code is re-indented unless `copilot-chat-rewrite-indent` is set to `nil`, and a pending rewrite can be cancelled with `copilot-chat-stop`. Like `copilot-chat-insert-commit-message`, it runs outside the chat panel and never disturbs an ongoing conversation.

`copilot-chat-insert-commit-message` generates a commit message from the staged changes and inserts it at point. It is meant to be called from a commit message buffer (e.g. Magit's `COMMIT_EDITMSG` or any `git-commit` buffer), but works from any buffer inside a git repository. VC has no staging area, so in a VC log buffer (`C-x v v` from VC-Dir or a file buffer) it describes the changes to the files being checked in instead. It uses the language server's native commit-message generator, which also sees your recent commit subjects (so the message matches your repository's style) and the repository's commit instructions. It runs outside the chat panel, so it never disturbs an ongoing conversation. On a server too old to provide the native generator, it falls back to a one-shot chat whose instruction can be customized via `copilot-chat-commit-message-prompt`.

Customization:
- **`copilot-chat-model`** — model to use for chat (default `nil`, meaning a default chat model is resolved from the server)
- **`copilot-chat-use-agent-mode`** — let Copilot run tools (shell commands, file edits, reads, etc.) during a chat (default `nil`)
- **`copilot-chat-preview-tool-edits`** — in agent mode, preview file changes in a temporary buffer before you confirm an edit tool (default `t`)
- **`copilot-chat-terminal-timeout`** — seconds before an agent-mode `run_in_terminal` command is killed (default `30`, `nil` to disable)
- **`copilot-chat-ripgrep-program`** — ripgrep executable used for agent-mode workspace search (default `"rg"`)
- **`copilot-chat-auto-approve-tools`** — tool names that skip the confirmation prompt (default `'("get_errors")`)
- **`copilot-chat-save-history`** — save the chat transcript to disk after each turn, for `copilot-chat-restore` (default `nil`)
- **`copilot-chat-history-directory`** — where saved transcripts live, one file per workspace (default `~/.emacs.d/copilot-chat-history/`)
- **`copilot-chat-presets`** — named bundles of chat settings you can switch between with `copilot-chat-apply-preset` (default `nil`)
- **`copilot-chat-show-thinking-indicator`** — animate a thinking indicator while a reply is being prepared (default `t`)
- **`copilot-chat-notify-after-seconds`** — notify when a turn finishes and you have looked away, but only if it ran at least this long (default `10`, `nil` disables)
- **`copilot-chat-notify-function`** — function called with a title and body to raise the notification (default `copilot-chat--notify`)

If you often flip between a couple of setups (say a quick ask-mode model and a tool-capable agent-mode one), collect them as presets and switch with `M-x copilot-chat-apply-preset`. A preset is a plist that may set `:model`, `:agent-mode`, and `:auto-approve-tools`; any key you leave out is untouched. A preset takes effect on your next message, even in the current conversation, since both the model and the chat mode are sent with every turn.

```elisp
(setopt copilot-chat-presets
        '(("fast"  . (:model "gpt-4o" :agent-mode nil))
          ("agent" . (:model "gpt-5-codex" :agent-mode t
                      :auto-approve-tools ("get_errors" "copilot.read_file")))))
```

At each tool confirmation prompt you can answer `yes`, `no`, or `always`; `always` approves that tool for the rest of the conversation so it stops asking.

For the tools copilot.el runs itself, the prompt also offers `edit`, which lets you change the input before the tool runs: the shell command of `run_in_terminal`, the content of `create_file`, or the URLs of `fetch_web_page`. Each opens in a temporary buffer, confirmed with `C-c C-c` or cancelled with `C-c C-k`. The tool then runs once with your edited input. Server-executed and MCP tools do not offer `edit`, since the server does not accept a modified input back.

When Copilot edits a file you have open, the buffer is updated in place (point and undo survive) and saved, so a command it runs next sees the change. A buffer with unsaved changes is left alone and the edit fails, so your own changes are never overwritten or saved along with it.

> [!IMPORTANT]
>
> Agent mode only works with a model that can call tools. Some chat models (and whatever default the server resolves when `copilot-chat-model` is `nil`) can't, and then Copilot just describes the commands to run instead of running them, so agent mode looks inactive. Pick a tool-capable model with `M-x copilot-chat-select-model`. copilot.el also warns when it starts an agent-mode conversation whose model lacks tool support.

> [!TIP]
>
> Install [`markdown-mode`](https://github.com/jrblevin/markdown-mode) for rich markdown rendering (headings, code blocks, emphasis, etc.) in the chat buffer. Without it, only basic highlighting is used.

By default the chat buffer is rendered as GitHub-flavored Markdown. Org users can set `copilot-chat-frontend` to `org` to render it as Org instead: each exchange becomes a foldable `* You` heading with a nested `** Copilot` heading, the buffer uses Org's own highlighting, and `outline-minor-mode` is enabled so turns fold. This frontend needs the `org` library (bundled with Emacs). The setting is read when the chat buffer is created, so it applies to new chat buffers. Note that only the scaffolding changes: the streamed assistant response is kept exactly as the server sends it, so its body stays markdown-ish (fenced code blocks and all) under either frontend, and the code-block commands keep working. Because the body is left as-is, a reply line that begins with `*` renders as an Org heading, as it would in any Org buffer.

#### MCP servers

When agent mode is enabled, you can extend Copilot with [Model Context Protocol](https://modelcontextprotocol.io) servers. Set `copilot-mcp-servers` to a map of server name to definition and copilot.el forwards it to the language server, whose tools then become available in the chat. Each invocation still prompts for confirmation unless listed in `copilot-chat-auto-approve-tools`.

```elisp
(setopt copilot-mcp-servers
        '(:fetch (:command "uvx" :args ["mcp-server-fetch"])
          :memory (:command "npx"
                   :args ["-y" "@modelcontextprotocol/server-memory"])
          :remote (:type "http" :url "https://example.com/mcp/"
                   :headers (:Authorization "Bearer TOKEN"))))
```

A server with a `:command` is launched locally over stdio; one with a `:type` of `"http"` or `"sse"` is reached at its `:url`. The value is serialized to JSON, so list-valued fields like `:args` must be vectors. Use `setopt` (or `customize`) so a running server picks up the change.

Run `M-x copilot-chat-list-mcp-tools` to see the connected servers, their status, and the tools they expose. A server that fails to start is reported as a warning.

#### Workspace search

In agent mode, Copilot can search the project: copilot.el answers the server's file-glob, text-search, file-read, and directory-list requests using [ripgrep](https://github.com/BurntSushi/ripgrep) (so `.gitignore` is honored). Make sure `rg` is on your `PATH`, or point `copilot-chat-ripgrep-program` at it.

Set `copilot-chat-enable-semantic-search` to `t` to also let the server build a semantic index of the workspace, for whole-codebase ("@workspace"-style) questions. Indexing computes embeddings server-side, so it uses CPU and network; it is off by default and takes effect when the server next starts.

#### Cloud coding agent

When a conversation gets delegated to GitHub's cloud coding agent (the server-side agent that continues work in a pull request), the server reports its progress to the editor. copilot.el echoes each update and records it, with the PR link, in the `*copilot-coding-agent*` buffer.

#### Custom instructions

The language server reads repository instruction files on its own and applies them to chat and agent requests; copilot.el sends the workspace folders, so this works out of the box. The recognized files (same as in VS Code):

- `.github/copilot-instructions.md` — project-wide instructions, always applied
- `AGENTS.md` — applied always, including nested `AGENTS.md` files in subdirectories
- `CLAUDE.md` / `CLAUDE.local.md` — also honored, if you share a repo with Claude users
- `.github/instructions/*.instructions.md` — scoped instructions with `applyTo` glob front matter
- `.github/git-commit-instructions.md` — used when generating commit messages, including by `copilot-chat-insert-commit-message`

Instruction files are enabled by default. To turn them off, set the corresponding server option through `copilot-lsp-settings`:

```elisp
(setopt copilot-lsp-settings
        '(:github (:copilot (:chat (:codeGeneration (:useInstructionFiles :json-false))))))
```

For a more feature-rich chat experience, take a look at [copilot-chat.el](https://github.com/chep/copilot-chat.el).

> [!WARNING]
>
> `copilot-chat.el` (the chep package) and `copilot.el` both provide an Emacs feature called `copilot-chat`, so they **cannot be installed at the same time**. Having both will cause autoload errors such as "failed to define function copilot-chat-display". If you want to use the chat built into `copilot.el`, make sure `chep/copilot-chat.el` is uninstalled, and vice versa.

### Next Edit Suggestions (NES)

NES predicts the next edit you'll want to make anywhere in the file, based on your recent editing patterns. Unlike inline completions (ghost text at the cursor), NES suggestions can replace or delete existing text at any location.

Here a rename of `area` to `rectangle_area` gets carried through the file. NES offers the same rename for `perimeter`, then fixes both calls in `describe`, and TAB jumps to each suggestion and applies it:

![Renaming area to rectangle_area: NES suggests renaming perimeter to rectangle_perimeter, shown as a diff, then updating both calls in describe; TAB jumps to each suggestion and applies it](assets/nes.gif)

> [!NOTE]
>
> NES requires `copilot-language-server` version 1.434.0 or newer. Run `M-x copilot-reinstall-server` to upgrade if needed (a server found on your `PATH` has to be upgraded by whatever installed it, see [Installation](#installation)).

`copilot-nes-mode` works alongside `copilot-mode` and relies on it to start and sync the language server. Enable both in the buffer; on its own `copilot-nes-mode` does not produce any suggestions (it will tell you so when enabled without `copilot-mode`).

```elisp
(add-hook 'prog-mode-hook #'copilot-mode)
(add-hook 'prog-mode-hook #'copilot-nes-mode)
```

When a suggestion is pending:
- **TAB** — accept the suggestion (jumps to it first if far away, applies on second press)
- **C-g** — dismiss the suggestion (it quits as usual, too); Copilot won't suggest the same edit again

> [!NOTE]
>
> Both `copilot-nes-mode` and `copilot-mode` ship default keybindings: NES predefines **TAB**, and `copilot-mode` predefines **TAB** (accept) plus a few more in `copilot-completion-map` (see [Keybindings](#keybindings)). In both cases the bindings only take effect while a suggestion (or completion) is pending and otherwise fall through to their usual commands, so they are safe to leave enabled.

Customization variables:
- **`copilot-nes-idle-delay`** — seconds of idle time before requesting a suggestion (default `0.5`)
- **`copilot-nes-auto-dismiss-move-count`** — cursor movements before auto-dismissing (default `3`)
- **`copilot-nes-auto-dismiss-distance`** — max lines between point and suggestion before auto-dismissing (default `40`)

### Keybindings

`copilot-mode` binds these keys in `copilot-completion-map`, active only while a completion overlay is visible (they otherwise fall through to their usual commands):

```elisp
(keymap-set copilot-completion-map "<tab>" #'copilot-accept-completion)
(keymap-set copilot-completion-map "TAB" #'copilot-accept-completion)
(keymap-set copilot-completion-map "C-<tab>" #'copilot-accept-completion-by-word)
(keymap-set copilot-completion-map "C-TAB" #'copilot-accept-completion-by-word)
(keymap-set copilot-completion-map "M-n" #'copilot-next-completion)
(keymap-set copilot-completion-map "M-p" #'copilot-previous-completion)
```

To change them, rebind the keys you want or clear the map, for example `(keymap-unset copilot-completion-map "TAB")`. The alternatives below are drop-in replacements.

#### Fish-style keybindings

If you use `company-mode` or `corfu`, TAB is already taken. An alternative inspired by Fish shell avoids the conflict entirely — right-arrow accepts, and forward-word/end-of-line accept partially. Unbind the default TAB first, then:

```elisp
(keymap-unset copilot-completion-map "<tab>")
(keymap-unset copilot-completion-map "TAB")
(keymap-set copilot-completion-map "<right>" #'copilot-accept-completion)
(keymap-set copilot-completion-map "C-f" #'copilot-accept-completion)
(keymap-set copilot-completion-map "M-<right>" #'copilot-accept-completion-by-word)
(keymap-set copilot-completion-map "M-f" #'copilot-accept-completion-by-word)
(keymap-set copilot-completion-map "C-e" #'copilot-accept-completion-by-line)
(keymap-set copilot-completion-map "<end>" #'copilot-accept-completion-by-line)
(keymap-set copilot-completion-map "M-n" #'copilot-next-completion)
(keymap-set copilot-completion-map "M-p" #'copilot-previous-completion)
```

#### Zap-style partial acceptance

To remap the built-in zap commands automatically whenever the overlay is visible:

```elisp
(keymap-set copilot-completion-map "<remap> <zap-to-char>" #'copilot-accept-completion-to-char)
(keymap-set copilot-completion-map "<remap> <zap-up-to-char>" #'copilot-accept-completion-up-to-char)
```

### LSP settings

You can configure the underlying LSP settings via `copilot-lsp-settings`. The complete list of available options can be found
[here](https://github.com/github/copilot-language-server-release?tab=readme-ov-file#configuration-management).

Here we set the GitHub Enterprise server to `https://example2.ghe.com`, exchange the URL with your own server.

```elisp
(setopt copilot-lsp-settings '(:github-enterprise (:uri "https://example2.ghe.com"))) ;; allows changing the value without restarting the LSP
(setq copilot-lsp-settings '(:github-enterprise (:uri "https://example2.ghe.com"))) ;; alternatively
```

You have to restart the LSP (`M-x copilot-diagnose`) when using `setq` to change the value. When logging in, the URL for the authentication flow should be the same as the one set in `copilot-lsp-settings`.

### Language detection

Copilot.el detects the programming language of a buffer based on the major-mode
name, stripping the `-mode` part. The resulting languageId should match the table
[here](https://code.visualstudio.com/docs/languages/identifiers#_known-language-identifiers).
You can add unusual major-mode mappings to `copilot-major-mode-alist`. Without
the proper language set suggestions may be of poorer quality.

```elisp
(add-to-list 'copilot-major-mode-alist '("enh-ruby" . "ruby"))
```

### Network proxy

Format: `'(:host "127.0.0.1" :port 7890 :username "user" :password "password")`, where `:username` and `:password` are optional.

For example:

```elisp
(setq copilot-network-proxy '(:host "127.0.0.1" :port 7890))
```

Set it with `setopt` (or Customize) to change the proxy of a server that's already running. With no proxy set, the server uses the one in the `HTTPS_PROXY` or `HTTP_PROXY` environment variable, if any.

#### TLS-inspecting proxies and self-signed certificates

If your network runs a TLS-inspecting proxy or firewall (Zscaler and the like) or uses a self-signed certificate, the language server's own HTTPS connection to GitHub can fail. This usually shows up as `copilot-login` reporting a timeout (`Authentication failure: Timed out`), because the server never manages to reach GitHub. There are two ways to handle it.

Point the language server at your proxy and, when it intercepts TLS, tell it not to verify the proxy's certificate:

```elisp
(setq copilot-network-proxy '(:host "127.0.0.1" :port 7890 :rejectUnauthorized :json-false))
```

Or make the server trust your CA by exporting `NODE_EXTRA_CA_CERTS` (pointing at your CA chain in PEM format) **before Emacs starts**, since the server reads it only when it launches:

```sh
export NODE_EXTRA_CA_CERTS=/path/to/ca-chain.pem
emacs
```

Setting it from your Emacs config with `(setenv "NODE_EXTRA_CA_CERTS" "...")` works too, as long as it happens before the server process starts; restart the server (or Emacs) afterward. Note that this is a TLS issue in the language server's HTTP client, not something copilot.el can resolve on its own.

### Handling server messages

`copilot-on-request` registers a handler for incoming JSON-RPC requests from the language server. Return a JSON-serializable value as the result, or call `jsonrpc-error` for errors. [Read more](https://www.gnu.org/software/emacs/manual/html_node/elisp/JSONRPC-Overview.html). Each method has a single handler, so registering one for a method copilot.el already handles replaces the built-in one. The example below does that for `window/showMessageRequest`: instead of picking one of the message's actions with `completing-read`, you just get a desktop notification.

```elisp
;; Display desktop notification if Emacs is built with D-Bus
(copilot-on-request
 'window/showMessageRequest
 (lambda (msg) (notifications-notify :title "Emacs Copilot" :body (plist-get msg :message))))
```

`copilot-on-notification` registers a listener for incoming LSP notifications.

```elisp
(copilot-on-notification
  'window/logMessage
  (lambda (msg) (message (plist-get msg :message))))
```

## The Copilot Menu

`M-x copilot-menu` opens a transient menu (in the style of Magit) that puts the
most common commands one keystroke away: completions, chat, agent mode, account
and usage info, and server management. It also shows the current state of
`copilot-mode`, agent mode, and the selected chat model, so it doubles as a
quick status overview.

![The copilot-menu transient, with sections for completions, chat, agent mode, account and server commands, and the current state of each toggle](assets/copilot-menu.png)

The menu is built on the `transient` package, which is bundled with Emacs 28.1
and newer. It is a soft dependency: on Emacs 27.2 (where current transient
releases are not installable) the rest of copilot.el works as usual and
`copilot-menu` explains what is missing if invoked.

## Commands

> [!TIP]
>
> You don't need to memorize the list — just type `M-x copilot-` followed by TAB, use `M-x copilot-menu`, or use the Copilot menu in the menubar.

| Command | Description |
|---------|-------------|
| `copilot-menu` | Open a transient menu with the most common commands |
| **Setup** | |
| `copilot-install-server` | Install the language server |
| `copilot-install-server-native` | Install the native server binary, without npm or Node.js |
| `copilot-uninstall-server` | Remove the installed language server |
| `copilot-reinstall-server` | Re-install the language server |
| `copilot-login` | Log in to GitHub Copilot |
| `copilot-logout` | Log out from GitHub Copilot |
| `copilot-diagnose` | Restart the server and show diagnostic info |
| `copilot-quota` | Show the current Copilot usage quota |
| `copilot-list-code-references` | Show suggestions that matched public code |
| `copilot-select-completion-model` | Choose which model to use for completions |
| `copilot-chat-select-model` | Choose which model to use for chat |
| `copilot-chat-select-mode` | Choose the chat mode (Ask, Agent, custom modes) |
| `copilot-chat-byok-add-key` | Save your own API key for a model provider (BYOK) |
| `copilot-chat-byok-add-custom-provider` | Register a custom OpenAI-compatible BYOK endpoint |
| `copilot-chat-byok-add-model` | Register a BYOK model to use in chat |
| `copilot-chat-byok-list` | List your registered BYOK models |
| `copilot-chat-byok-list-custom-providers` | List your configured custom BYOK providers |
| `copilot-chat-byok-remove-model` | Remove a registered BYOK model |
| `copilot-chat-byok-remove-key` | Delete a provider's stored BYOK API key |
| **Completion** | |
| `copilot-mode` | Toggle automatic completions in the current buffer |
| `copilot-complete` | Trigger a completion at point |
| `copilot-panel-complete` | Show a panel buffer with multiple completion suggestions |
| `copilot-panel-accept-completion` | Insert the panel solution at point (`RET`/`C-c C-c` in the panel) |
| `copilot-accept-completion` | Accept the current completion |
| `copilot-accept-completion-by-word` | Accept the next N words (prefix arg) |
| `copilot-accept-completion-by-line` | Accept the next N lines (prefix arg) |
| `copilot-accept-completion-by-sentence` | Accept the next N sentences (prefix arg) |
| `copilot-accept-completion-by-paragraph` | Accept the next N paragraphs (prefix arg) |
| `copilot-accept-completion-to-char` | Accept through a character (inclusive, like `zap-to-char`) |
| `copilot-accept-completion-up-to-char` | Accept up to a character (exclusive, like `zap-up-to-char`) |
| `copilot-clear-overlay` | Dismiss the completion overlay |
| **Navigation** | |
| `copilot-next-completion` | Cycle to the next completion |
| `copilot-previous-completion` | Cycle to the previous completion |
| **Chat** | |
| `copilot-chat` | Open Copilot Chat and send a message |
| `copilot-chat-compose` | Draft a multi-line message in a dedicated buffer and send it |
| `copilot-chat-display` | Display the chat buffer without sending a message |
| `copilot-chat-send` | Send a follow-up message in the current chat |
| `copilot-chat-send-region` | Send the selected region as context with an optional prompt |
| `copilot-chat-task` | Pick a one-shot task and run it on the region or defun at point |
| `copilot-chat-review` | Review the region or defun at point |
| `copilot-chat-fix` | Fix the region or defun at point |
| `copilot-chat-doc` | Document the region or defun at point |
| `copilot-chat-optimize` | Optimize the region or defun at point |
| `copilot-chat-write-tests` | Write tests for the region or defun at point |
| `copilot-chat-rewrite` | Rewrite the region per an instruction, with a diff preview and confirmation |
| `copilot-chat-review-changes` | Review the uncommitted changes with native Copilot Code Review |
| `copilot-chat-review-region` | Review the selected code with native Copilot Code Review |
| `copilot-chat-stop` | Cancel streaming, or reset the conversation if idle |
| `copilot-chat-reset` | Destroy the current conversation and clear the chat buffer |
| `copilot-chat-compact` | Compact the conversation on the server to reclaim context |
| `copilot-chat-restore` | Restore the saved chat for the current workspace |
| `copilot-chat-clear-history` | Delete the saved chat history for the current workspace |
| `copilot-chat-insert-commit-message` | Generate a commit message for the staged changes (or a VC check-in) and insert it at point |
| `copilot-chat-apply-preset` | Switch to a named bundle of chat settings from `copilot-chat-presets` |
| **Next Edit Suggestions** | |
| `copilot-nes-mode` | Toggle NES in the current buffer |
| `copilot-nes-accept` | Accept (or jump to) the current NES suggestion |
| `copilot-nes-dismiss` | Dismiss the current NES suggestion |

## Customization

> [!TIP]
>
> Use <kbd>M-x</kbd> `customize-group` <kbd>RET</kbd> `copilot` to browse all available
> configuration options and their documentation.

A few commonly tweaked variables:

- **`copilot-idle-delay`** — Seconds to wait before triggering completion (default `0`). Set to `nil` to disable automatic completion entirely.
- **`copilot-lsp-server-version`** — Pin a specific [@github/copilot-language-server][] version (`nil` means latest).
- **`copilot-enable-predicates`** / **`copilot-disable-predicates`** — Control when `copilot-mode` requests completions.
- **`copilot-enable-display-predicates`** / **`copilot-disable-display-predicates`** — Control when completions are shown.
- **`copilot-clear-overlay-ignore-commands`** — Commands that won't dismiss the overlay. Its counterpart, `copilot-clear-overlay-on-commands`, lists commands that dismiss it before they run, so display-based motions behave as usual (default `(beginning-of-visual-line)`).
- **`copilot-indentation-alist`** — Override indentation width per major mode. When copilot.el can't infer an offset for a mode, it falls back to `tab-width` and warns once per buffer; `copilot-indent-offset-warning-disable` turns the warning off.
- **`copilot-enable-parentheses-balancer`** — Post-process completions to balance parentheses in Lisp modes (default `t`). Set to `nil` to use raw server completions.

## Protocol Support

`copilot.el` communicates with [@github/copilot-language-server][] over JSON-RPC using the LSP protocol plus Copilot-specific extensions. The table below shows the current coverage.

### Client-to-Server Requests

| Method | Status | Notes |
|--------|--------|-------|
| `initialize` | Supported | Sends `rootUri`, `workspaceFolders`, and editor info |
| `shutdown` | Supported | Clean shutdown before exit |
| `textDocument/inlineCompletion` | Supported | Core completion mechanism |
| `workspace/executeCommand` | Supported | Runs a completion's command on accept, and reports whether a next edit suggestion was accepted, rejected or ignored |
| `signInInitiate` / `signInConfirm` / `checkStatus` / `signOut` | Supported | Authentication flow |
| `copilot/models` | Supported | Lists available completion and chat models |
| `copilot/setModelPolicy` | Supported | Enables a policy-locked chat model |
| `copilot/byok/*` | Supported | BYOK keys, models, and custom providers (`saveApiKey`, `deleteApiKey`, `saveModel`, `deleteModel`, `listModels`, `saveCustomProviderConfig`, `listCustomProviderConfigs`) |
| `getPanelCompletions` | Supported | Multiple suggestions in a panel buffer |
| `conversation/create` | Supported | Start a new chat conversation |
| `conversation/turn` | Supported | Send a follow-up chat message |
| `conversation/turnDelete` | Supported | Drop a turn before regenerating it (`copilot-chat-retry`) |
| `conversation/destroy` | Supported | End a chat conversation |
| `conversation/rating` | Supported | Good/bad feedback on a response |
| `conversation/compress` | Supported | Summarize a long conversation (`copilot-chat-compact`) |
| `conversation/templates` | Supported | Slash commands offered by `C-c /` |
| `conversation/modes` | Supported | Chat modes offered by `copilot-chat-select-mode` |
| `conversation/registerTools` | Supported | Registers copilot.el's own agent-mode tools |
| `git/commitGenerate` | Supported | Commit messages (`copilot-chat-insert-commit-message`) |
| `copilot/codeReview/reviewChanges` | Supported | Native code review of the uncommitted changes |
| `copilot/codeReview/reviewSnippets` | Supported | Native code review of a selection |
| `textDocument/copilotInlineEdit` | Supported | Next Edit Suggestions (NES) |

### Client-to-Server Notifications

| Method | Status | Notes |
|--------|--------|-------|
| `initialized` | Supported | |
| `exit` | Supported | Sent after `shutdown` |
| `textDocument/didOpen` | Supported | |
| `textDocument/didClose` | Supported | |
| `textDocument/didChange` | Supported | Incremental sync |
| `textDocument/didFocus` | Supported | |
| `textDocument/didShowCompletion` | Supported | Telemetry when overlay is displayed |
| `textDocument/didPartiallyAcceptCompletion` | Supported | Telemetry for partial acceptance |
| `textDocument/didShowInlineEdit` | Supported | Telemetry when NES overlay is displayed |
| `workspace/didChangeConfiguration` | Supported | Sent on settings change |
| `workspace/didChangeWorkspaceFolders` | Supported | Dynamic workspace roots |
| `$/cancelRequest` | Supported | Cancels stale completion requests and stopped chat replies |
| `textDocument/didSave` | Not yet | |
| `notebookDocument/*` | Not yet | |

### Server-to-Client Requests

| Method | Status | Notes |
|--------|--------|-------|
| `window/showMessageRequest` | Supported | Prompts via `completing-read` |
| `window/showDocument` | Supported | Opens URIs in browser or Emacs |
| `conversation/context` | Supported | Provides editor context for chat |
| `conversation/invokeClientToolConfirmation` | Supported | Agent-mode tool confirmation prompt |
| `conversation/invokeClientTool` | Supported | Runs copilot.el's own tools (`run_in_terminal`, `create_file`, `insert_edit_into_file`, `get_errors`, `fetch_web_page`) |
| `workspace/findFiles` / `workspace/findTextInFiles` | Supported | Agent-mode workspace search via ripgrep |
| `workspace/readFile` / `workspace/readDirectory` | Supported | Agent-mode file and directory reads |
| `copilot/watchedFiles` | Supported | Workspace file list for semantic search |
| `copilot/codingAgentMessage` | Supported | Cloud coding agent updates, logged to `*copilot-coding-agent*` |

### Server-to-Client Notifications

| Method | Status | Notes |
|--------|--------|-------|
| `window/logMessage` | Supported | Logged to `*copilot-language-server-log*` |
| `didChangeStatus` | Supported | Shown in mode-line |
| `$/progress` | Supported | Progress shown in mode-line, and streamed chat replies |
| `PanelSolution` / `PanelSolutionsDone` | Supported | Panel completion results |
| `copilot/quotaChange` | Supported | Usage quota, shown by `copilot-quota` |
| `copilot/quotaWarning` | Supported | Quota warnings, echoed as messages |
| `$/copilot/rateLimitWarning` | Supported | Chat rate limit warnings, echoed as messages |
| `copilot/ipCodeCitation` | Supported | Public code references (`copilot-list-code-references`) |
| `copilot/mcpTools` | Supported | MCP server status (`copilot-chat-list-mcp-tools`) |

Extensible via `copilot-on-request` and `copilot-on-notification` for any messages not handled above.

## Known Issues

### Wrong Position of Other Completion Popups

![](assets/company-overlay.png)

This is an example of using together with the default frontend of
`company-mode`. Because both `company-mode` and `copilot.el` use overlays to show
completions, the conflict is inevitable. The recommended solution is to use
`company-box` (only available on GUI), which is based on child frames rather than
overlays.

After using `company-box`, you get:

![](assets/company-box.png)

In other editors (e.g. `VS Code`, `PyCharm`), completions from Copilot and other sources cannot show at the same time.
In `copilot.el` they are allowed to coexist, so you can choose the better one at any time.

### Cursor Jumps to End of Line When Typing

If you are using `whitespace-mode`, make sure to remove `newline-mark` from `whitespace-style`.

## FAQ

### Do I need a paid GitHub Copilot subscription?

Not necessarily. GitHub introduced a [free tier](https://github.com/features/copilot#pricing) for Copilot in early 2025 that includes a limited number of completions per month. A paid subscription (Individual or Business) removes these limits.

### Can I use more than one GitHub account?

One at a time per Emacs session. The language server keeps its GitHub credentials in `$XDG_CONFIG_HOME/github-copilot` (by default `~/.config/github-copilot`, or `%USERPROFILE%\AppData\Local\github-copilot` on Windows), so giving it a separate directory per account keeps the sign-ins apart. `copilot-server-environment` sets extra environment variables for the server process:

```elisp
(setq copilot-server-environment
      (list (concat "XDG_CONFIG_HOME=" (expand-file-name "~/.config/copilot-work"))))
```

The path has to be absolute. Anything else the server finds through `XDG_CONFIG_HOME` moves with it, such as a git config in `~/.config/git` or the config of MCP servers it starts, so symlink those into the account's directory if you rely on them. Restart the server with `M-x copilot-diagnose` after changing it, and run `M-x copilot-login` the first time an account's directory is used. Two accounts can't be active in the same Emacs at once, since copilot.el talks to a single server.

### TAB doesn't accept the completion

This is usually caused by another package binding TAB in a way that takes
priority. Common culprits include `company-mode`, `corfu`, `yasnippet`, and Evil
mode. A few things to check:

1. **Bind both `<tab>` and `TAB`.** In GUI Emacs these are different events —
   `<tab>` is the function key and `TAB` is the `C-i` character. Some modes only
   intercept one of them. The [Quick Start](#quick-start) example binds both.
2. **Use the fish-style keybindings.** If TAB is hopelessly taken by another
   package, bind acceptance to `<right>` / `C-f` instead. See
   [Fish-style keybindings](#fish-style-keybindings).
3. **Doom Emacs users** — see the [Doom Emacs](#doom-emacs) installation section
   for a workaround using a custom Evil insert-state binding.

### Can I use `copilot-complete` without enabling `copilot-mode`?

Not really. `copilot-complete` starts the server and sends the buffer the first
time you call it, but only `copilot-mode` sends your edits after that, so later
completions are computed against stale text. For on-demand completions, enable
`copilot-mode` and turn off the automatic ones:

```elisp
(setq copilot-idle-delay nil)
(add-hook 'prog-mode-hook #'copilot-mode)
```

Then call `copilot-complete` (bound to a key of your choice) whenever you want a
suggestion.

### Completions are slow or not appearing

A few things to try:

1. **Run `M-x copilot-diagnose`** — it restarts the server and prints diagnostic
   info. Look for `NotAuthorized` (subscription issue) or connection errors.
2. **Check your network** — the language server needs to reach GitHub's API.  If
   you're behind a proxy, configure `copilot-network-proxy`.
3. **Large files** — `global-copilot-mode` doesn't turn on in buffers over
   `copilot-max-char` characters (default 1 000 000), as the server gets the
   whole buffer and sending a big one stalls Emacs for a moment. You can raise
   the limit (`-1` removes it), or run `M-x copilot-mode` in the buffer.
4. **Tune `copilot-idle-delay`** — the default is `0` (immediate). A small delay
   (e.g. `0.2`) reduces server load when typing quickly.

### How do I disable Copilot in certain modes or buffers?

Use `copilot-disable-predicates` to add functions that return `t` when Copilot
should stay quiet:

```elisp
;; Disable in org-mode
(add-to-list 'copilot-disable-predicates
             (lambda () (derived-mode-p 'org-mode)))
```

Or simply don't add `copilot-mode` to the hooks of modes you want to exclude.
If you use `global-copilot-mode`, the predicate approach is the way to go.

### Parentheses are unbalanced in Lisp completions

Copilot.el includes a parentheses balancer that post-processes completions in
Lisp modes (`emacs-lisp-mode`, `clojure-mode`, `scheme-mode`, etc.) to fix
unbalanced delimiters. It is enabled by default. If you still see issues,
make sure `copilot-enable-parentheses-balancer` is `t`, or file a bug report
with the completion text and buffer context.

If the balancer is causing problems for your workflow, you can disable it:

```elisp
(setopt copilot-enable-parentheses-balancer nil)
```

### How do I select a different completion model?

Run `M-x copilot-select-completion-model` to interactively choose from the
models available on your subscription. The selection is saved in
`copilot-completion-model`. Set it to `nil` to revert to the server default.

**Note:** Only models with a "completion" scope are available for inline
completions. Models like Claude, Gemini, and others that you may see in VS
Code's chat UI are chat/edit-only and cannot be used for inline completions.
This is a server-side limitation, not a copilot.el restriction. Currently
GitHub only offers a single completion model (`gpt-41-copilot`).

To select a chat model, run `M-x copilot-chat-select-model`. Many more models
are available for chat (Claude, Gemini, GPT-4o, etc.). The selection is saved
in `copilot-chat-model`. When that is left at `nil`, copilot.el resolves a
default from the server rather than leaving the model unset, which some
servers answer with an empty reply. That's the `auto` model, which picks a
model for each request and is billed at a discount, or the server's designated
chat default when an organization policy turns `auto` off.

The completion list flags premium models (billed against your premium-request
quota) and policy-locked ones (models whose provider terms you have not yet
accepted). Selecting a policy-locked model prompts you to accept its terms and
enables it on the server before switching, so you no longer have to leave Emacs
to unlock a model in the GitHub settings.

#### Bring Your Own Key (BYOK)

You can use your own model-provider API keys (Anthropic, OpenAI, Gemini, Groq,
OpenRouter, Azure) in chat instead of Copilot's models:

1. `copilot-chat-byok-add-key` saves a provider's API key. The key is read
   without echoing and handed to the language server, which stores it;
   copilot.el never keeps or displays it. (Azure keys are stored per model, so
   it asks for a model id.)
2. `copilot-chat-byok-add-model` registers a model for that provider (id,
   display name, and whether it supports tool calls and vision; Azure also needs
   a deployment URL).
3. The model then shows up in `copilot-chat-select-model`, tagged
   `[BYOK: PROVIDER]`. Selecting it routes your chat turns to that provider using
   your key.

`copilot-chat-byok-list` shows what you have registered, and
`copilot-chat-byok-remove-model` / `copilot-chat-byok-remove-key` remove a model
or a provider's key.

Beyond the built-in providers you can point BYOK at any OpenAI-compatible
endpoint. `copilot-chat-byok-add-custom-provider` registers one under a name of
your choice (that is not a built-in provider), along with its API type
(`chatCompletions`, `responses`, or `messages`) and key.
`copilot-chat-byok-add-model` then offers your custom providers alongside the
built-in ones; a custom provider's models each need their endpoint's deployment
URL. `copilot-chat-byok-list-custom-providers` lists the custom providers you
have configured.

Using a BYOK model requires a BYOK-eligible Copilot account; without one the
server rejects the turn with a "BYOK is disabled for this account" error.
Registering keys and models works regardless.

> [!NOTE]
>
> If you turn on protocol logging (set `copilot-log-max` to a positive value),
> the JSON-RPC request bodies, including a BYOK key you are saving, are written
> to the `*copilot events*` buffer in plaintext. Keep logging off (the default)
> when saving keys.

### Public code references

Copilot can detect when a suggestion closely matches publicly available code.
GitHub calls these matches [code
references](https://docs.github.com/en/copilot/how-tos/get-code-suggestions/find-matching-code)
(or "code referencing"), and copilot.el uses the same term throughout.

> [!NOTE]
>
> "Code references" here are GitHub's public-code matches. They have nothing to
> do with Emacs `xref` (jumping to definitions and finding references to a
> symbol). We follow GitHub's naming so the feature is easy to recognize, but
> the overlap with `xref` is purely a coincidence of vocabulary.

When `copilot-show-code-references` is non-nil (the default), such matches are
announced in the echo area and collected, with their licenses and source URLs,
in a buffer you can open with `M-x copilot-list-code-references`. Set the option
to `nil` to turn the feature off, including the underlying server traffic.

## Reporting Bugs

- Make sure you have restarted your Emacs (and rebuild the plugin if necessary) after updating the plugin.
- Async request errors (e.g. cancelled completions) are logged to `*Messages*` automatically. Check there first for clues.
- For deeper investigation, enable event logging by customizing `copilot-log-max` (to e.g. 1000) and enable debug log `(setq copilot-server-args '("--stdio" "--debug"))`, then paste related logs from the `*copilot events*`, `*copilot stderr*` and `*copilot-language-server-log*` buffers.
- If an exception is thrown, please also paste the stack trace (use `M-x toggle-debug-on-error` to enable stack trace).

## Development

See [doc/design.md](doc/design.md) for an overview of the architecture and key design decisions.

### Running Tests

Unit tests (requires [eask](https://emacs-eask.github.io/)):

```sh
eask test buttercup
```

### Linting

```sh
eask lint checkdoc
eask lint indent
```

### Integration Testing

There's a manual integration test in `dev/integration-smoke.el` that connects to the real Copilot language server and verifies the `textDocument/inlineCompletion` round-trip. It requires the server to be installed and authenticated.

```sh
emacs --batch -L . -l dev/integration-smoke.el
```

## History

copilot.el was started in March 2022. At the time there was no public Copilot
server package — the only way to get one was to extract the Node.js agent
bundled inside [copilot.vim][]. Early versions of copilot.el reverse-engineered
the agent's JSON-RPC protocol from copilot.vim and shipped a copy of that agent
in the repository, updating it whenever a new copilot.vim release appeared.

In early 2025, GitHub published the official
[@github/copilot-language-server][] on npm. copilot.el migrated to this open
server, dropping the copilot.vim dependency entirely. The switch also enabled
newer protocol features like `textDocument/inlineCompletion` (replacing the
legacy `getCompletions`), Copilot Chat, and Next Edit Suggestions.

## Thanks

These projects helped make copilot.el possible:

- [copilot.vim][] — the original reference implementation whose bundled agent powered copilot.el for its first three years
- <https://github.com/TommyX12/company-tabnine/> — inspiration for the overlay-based completion UX
- <https://github.com/cryptobadger/flight-attendant.el>
- [@github/copilot-language-server][]

## Team

Current maintainer: [@bbatsov][].

Retired maintainers: [@zerolfx][], [@emil-vdw][], [@jcs090218][], [@rakotomandimby][].

## Funding

While copilot.el is free software and will always be, the project would benefit
immensely from some funding. The Copilot language server changes all the time,
and keeping up with it (new protocol features, settings that move around, the
occasional breaking change) is steady work that's hard to fit into spare time.
Funding buys more of that time, and makes room for the bigger features that
need more than a free evening.

We welcome both individual and corporate sponsors! If you're working in a
company that's making significant use of copilot.el, we'd appreciate it if you
suggest to your company to become a sponsor.

You can support the development of copilot.el via:

- [GitHub Sponsors](https://github.com/sponsors/bbatsov) (recurring or one-time donations)
- [Patreon](https://www.patreon.com/bbatsov) (recurring donations)
- [PayPal](https://www.paypal.me/bbatsov) (one-time donations)

## License

copilot.el is distributed under the MIT license.

Copyright © 2022-2026 copilot-emacs maintainers and
[contributors](https://github.com/copilot-emacs/copilot.el/contributors).

<!-- Links -->

[@bbatsov]: https://github.com/bbatsov
[@emil-vdw]: https://github.com/emil-vdw
[@jcs090218]: https://github.com/jcs090218
[@rakotomandimby]: https://github.com/rakotomandimby
[@zerolfx]: https://github.com/zerolfx

[GitHub Copilot]: https://github.com/features/copilot
[copilot.vim]: https://github.com/github/copilot.vim
[@github/copilot-language-server]: https://www.npmjs.com/package/@github/copilot-language-server
