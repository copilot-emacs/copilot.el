# Changelog

## main (unreleased)

### New Features

- Show the language server's chat rate limit warnings, sent once a session's or week's use passes 50%, 75%, 90% and 95%, in the echo area. ([#573](https://github.com/copilot-emacs/copilot.el/pull/573))

### Changes

- Send the language server whole buffers, however large, instead of the `copilot-max-char` characters around point it got of a larger one: edits outside them went out against the wrong lines and corrupted its copy of the file, and completions and next edit suggestions there pointed at text it didn't have. ([#568](https://github.com/copilot-emacs/copilot.el/pull/568))
  - `global-copilot-mode` doesn't turn on in buffers over `copilot-max-char` characters, whose default goes up from 100,000 to 1,000,000, as sending the server a large buffer stalls Emacs for a moment.
  - Copilot Chat no longer attaches up to `copilot-max-char` characters of the buffer to each message, which the server never read: it reads its own copy.
  - `copilot-max-char-warning-disable` is obsolete, as there's no warning about a buffer's size any more.
- Tell the language server what became of each next edit suggestion, and that it's shown as an inline diff. ([#574](https://github.com/copilot-emacs/copilot.el/pull/574))
  - One dismissed with C-g or `copilot-nes-dismiss` is rejected, and the server doesn't suggest that edit again.
  - One dropped by an edit, by moving away from it or by a newer suggestion is ignored, and can be suggested again: the server took every suggestion that wasn't accepted for a rejected one at the next request.
- Resolve the chat model to the language server's `auto` model, which GitHub bills at a discount, when `copilot-chat-model` is nil, instead of the model the server designates as the chat default; that one is still used when an organization policy turns `auto` off. ([#578](https://github.com/copilot-emacs/copilot.el/pull/578))

### Bug Fixes

- Stop sending the language server an edit twice when the buffer was opened in the server before the edit was reported, as when a command edits a buffer and then shows it: the text the buffer was opened with already had the edit, so the server's copy ended up with it twice. ([#568](https://github.com/copilot-emacs/copilot.el/pull/568))
- Let C-g quit as usual while a next edit suggestion is pending, deactivating the mark and so on, where it only dismissed the suggestion; it still dismisses it too, along with one still on its way, as `copilot-nes-dismiss` now also does. ([#569](https://github.com/copilot-emacs/copilot.el/pull/569))
- Count how far point is from a next edit suggestion from the nearest line of the text it replaces, rather than from its first line, so moving well into a suggestion longer than `copilot-nes-auto-dismiss-distance` lines no longer dismisses it. ([#569](https://github.com/copilot-emacs/copilot.el/pull/569))
- Answer a request from the language server that copilot.el doesn't handle with a MethodNotFound error, as the protocol asks, instead of a null result, which the server can take for an answer: a null `copilot/readMcpSamplingConfig` reply failed with "is not iterable" rather than as a request the client can't answer. ([#569](https://github.com/copilot-emacs/copilot.el/pull/569))
- Make `copilot-network-proxy` take effect, by sending it in the language server's `http` settings instead of as the `networkProxy` the server never read, and send a new value set with `setopt` or Customize to a running server. ([#569](https://github.com/copilot-emacs/copilot.el/pull/569))
- Let `setopt` and Customize clear `copilot-completion-model`, `copilot-mcp-servers` or a GitHub Enterprise URI in `copilot-lsp-settings` in a running language server, which kept the old value (and the old MCP servers running) until it restarted. ([#572](https://github.com/copilot-emacs/copilot.el/pull/572))
- Report an accepted next edit suggestion to the language server with `github.copilot.didAcceptNextEditSuggestionItem`, instead of the command the server attaches to it, which is the one for inline completions and dropped the report: the server never learned of the accept, so it didn't widen the edit window for the suggestion after it. ([#574](https://github.com/copilot-emacs/copilot.el/pull/574))
- Give a cloned indirect buffer (as made by `org-capture`, `org-tree-to-indirect-buffer` or `clone-indirect-buffer`) its own change tracker: one sharing its base buffer's left `track-changes` in an inconsistent state once both were edited, which raised `cl-assertion-failed` errors from a timer and stopped the buffer being synchronized with the language server. ([#558](https://github.com/copilot-emacs/copilot.el/pull/558))
- Forward the language server's stderr to `*copilot events*` with jsonrpc 1.0.31, which makes a new stderr buffer for each connection: the server was spawned before jsonrpc made it, so it wrote to a buffer jsonrpc never read. ([#581](https://github.com/copilot-emacs/copilot.el/pull/581))
- Give the proxy and TLS hint again when `copilot-login` times out with jsonrpc 1.0.31, whose timeout error reads "Timed out after 30 seconds" rather than "Timed out", instead of reporting an authentication failure. ([#581](https://github.com/copilot-emacs/copilot.el/pull/581))
- Fix starting the language server on Emacs 27.2 from a buffer visiting a file in a project, which failed with `(void-function project-root)` before the server was initialized, as Emacs 27's project.el only has `project-roots`. ([#581](https://github.com/copilot-emacs/copilot.el/pull/581))
- Keep logging to `*copilot events*` after the language server restarts with jsonrpc 1.0.31, which gave each new server a buffer of its own, `*copilot events*<2>` and so on, and left the old one standing there. ([#582](https://github.com/copilot-emacs/copilot.el/pull/582))
- Stop leaving a hidden ` *copilot stderr*` buffer behind at every language server restart with jsonrpc 1.0.31, which no longer kills the last one as it makes the next. ([#582](https://github.com/copilot-emacs/copilot.el/pull/582))

## 0.10.2 (2026-12-10)

### Bug Fixes

- Resend the whole buffer to the language server when `track-changes` loses track of it (after an edit made through an indirect buffer, for instance), instead of skipping the change and leaving the server with a stale copy. ([#561](https://github.com/copilot-emacs/copilot.el/pull/561))
- Stop `global-copilot-mode` from starting the server over and over until Emacs fails with "Lisp nesting exceeds `max-lisp-eval-depth`": it enabled `copilot-mode` in the `*copilot stderr*` buffer jsonrpc sets up while connecting, and opening that buffer in the not yet connected server started another one; Copilot's own `*copilot...` buffers are now skipped, and `copilot-mode` opens a buffer in the server only once it is shown in the selected window. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Open buffers again in a language server restarted after a crash, instead of sending it changes and completion requests for documents it never saw, and stop showing progress in the mode line that a server reported before it shut down or died. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Restart the language server when it has exited with status 0, which was taken for a server still running, so every later request failed with "Process copilot server not running". ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Close and reopen a buffer in the language server when its major mode changes (as `revert-buffer` also does unless it preserves modes), instead of leaving the server with the old text and language while the buffer's changes went unreported, and remove a completion shown at that moment rather than stranding it on screen. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Reopen a buffer in the language server under its new URI after `write-file`, the first save of a buffer that visited no file, `set-visited-file-name` or `rename-buffer`, instead of sending changes and completion requests for a URI the server had never opened while the old document stayed open there. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop `copilot-diagnose` (`d` in `copilot-menu`) from turning `copilot-mode` on in a buffer `global-copilot-mode` leaves alone, such as the chat buffer, whose every streamed chunk then went to the server as a change; it sends its test request for an empty internal buffer there instead. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop showing chat turns in the `copilot-mode` lighter (as "Conversation <id> Turn <id>", stuck there for good once a turn was cancelled): only progress the server reports on work it started itself, under a token it created, is shown now. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Fix `copilot-install-server-native` (which `copilot-install-server` falls back to without npm) failing with "Native binary not found" for every language server since 1.365.0, which moved the binaries out of the main npm package into a package per platform such as `@github/copilot-language-server-darwin-arm64`. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Recognize Apple Silicon in the native installer on Emacs 27, whose `system-configuration` reads `arm-apple-darwin` rather than `aarch64-apple-darwin` and was rejected as an unsupported architecture. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Autoload `copilot-login`, `copilot-logout`, `copilot-diagnose`, `copilot-select-completion-model`, `copilot-quota`, `copilot-list-code-references` and `copilot-panel-complete`, so `M-x` finds them before anything else has loaded copilot.el. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Report accepted next edit suggestions to the server as a `workspace/executeCommand` request rather than a notification, which the server silently dropped. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Record failed next edit suggestion requests in `*copilot-language-server-log*` instead of the echo area, which got a new error after every idle pause on a server too old for NES, and warn about such a server once rather than in every buffer that turns on `copilot-nes-mode`. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Drop a next edit suggestion computed for text that changed while the request was in flight (and cancel that request), instead of drawing it over the shifted text, where accepting it mangled the wrong characters. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Drop a next edit suggestion that arrives after `copilot-nes-mode` is turned off, which left its overlays behind for good and kept hiding `copilot-mode` completions in that buffer. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Place next edit suggestions correctly in a narrowed buffer, where they counted lines from the start of the narrowing and so were drawn on, and applied to, the wrong line. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make `TAB` on a next edit suggestion jump to the highlighted change (pushing the mark) rather than to the start of the server's range, which can be several lines above it, and apply the suggestion right away when point is already on the change. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Leave a Lisp completion that ends inside a string or comment alone instead of balancing it, which stripped closing parens that were part of the text (a comment ending in `(see foo)` lost its `)`) and appended closers to an unfinished docstring or comment. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Send the current file as context when a chat conversation starts: the server asks for it in a request that is handled in a scratch buffer, where the file chat was invoked from could not be found, so every conversation went out without it. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop chat turns from resetting `copilot-mode`'s position bookkeeping in files larger than `copilot-max-char`, which made the next edit in that file reach the server at the wrong line. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop agent turns from hanging when a tool reply carries text that is not valid UTF-8, such as nearly any page from `fetch_web_page` (now decoded by its charset) or Latin-1 output from `run_in_terminal`, `workspace/readFile` and workspace search; the reply failed to serialize and was never sent, and undecodable bytes now go out as U+FFFD. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make the agent's `create_file` tool refuse to overwrite an existing file (telling the model to edit it instead) and refuse relative paths, which resolved against whatever directory the request happened to be handled in; it used to replace the file silently, without a backup and behind the back of any buffer visiting it. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make `copilot-chat-add-region-reference` send the region's lines as counted from the start of the file, rather than from the start of the narrowing (and off by `copilot-mode`'s view of large files). ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make a preset's `:agent-mode` take effect after a mode was chosen with `copilot-chat-select-mode`, which kept winning over it; `copilot-chat-apply-preset` now clears the chosen mode, as the menu's agent-mode toggle does. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Drop `InlineAgent` from the modes `copilot-chat-select-mode` offers when the server reports none, as the server only accepts `Ask` and `Agent` as a chat mode. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Autoload `copilot-chat-select-model`, `copilot-chat-compact`, `copilot-chat-list-mcp-tools` and the `copilot-chat-byok-*` commands, so they work (from `M-x`, the menu bar or `copilot-menu`) before anything else has loaded `copilot-chat`. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Send the language ids from `copilot-major-mode-alist` again (`javascript` for `js-mode`, `cpp` for `c++-mode`, `shellscript` for `sh-mode` and so on): the alist was looked up with the mode symbol instead of its name, so it never matched and customizing it did nothing. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Drop a completion that arrives after point has moved or `copilot-mode` was turned off, instead of drawing it at the new position, where accepting it inserted text meant for another line. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop `copilot-next-completion` and `copilot-previous-completion` from mangling the buffer after you type part of a suggestion or accept it by word, by fetching the alternatives again instead of placing them with ranges from before the edit, which made `TAB` delete the wrong text. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop writing `copilot-completion-model` into your own `copilot-lsp-settings` when it has a `:github` `:copilot` section, where `customize-save-variable` could persist it and resetting the model to the default still sent the old one. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Send a new `copilot-completion-model` set with `setopt` or `customize` to the running server right away, as `copilot-lsp-settings` and `copilot-mcp-servers` already do, instead of only on the next restart. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Send `copilot-mcp-servers` as the `github.copilot.mcp` setting, where the language server looks for it, rather than as a top-level `mcp` key it ignores, which kept the configured MCP servers out of agent mode. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Clear a visible completion when other code changes the text under it, e.g. `copilot-chat-insert-commit-message` or `copilot-chat-insert-code-block` inserting at point, instead of hiding the inserted text behind the suggestion until `TAB` deleted it. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop a character typed in `overwrite-mode` from erasing the rest of the line while a mid-line suggestion is shown; it now replaces one character, as it does without one. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Escape `#`, `?` and `%` in file URIs, so a file under a directory like `C#` no longer reaches the server as a URI with a fragment, and decode the UTF-8 in URIs coming back, so files with non-ASCII names open under their real name. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Find the indentation offset of modes such as `c-mode`, `js-mode`, `ruby-mode` and `sh-mode` with recent editorconfig versions (including the one built into Emacs 30), which dropped them from `editorconfig-indentation-alist`: ask editorconfig which variables it would set instead of sending `tab-width` and warning about a missing offset in every buffer. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Open the buffer in the language server before requesting a next edit suggestion for it, as a buffer is only opened once it's shown and a server restarted by another request has never seen it. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Keep chat conversations going after a reply that takes longer than 10 seconds: the server answers `conversation/create` and `conversation/turn` only once the whole turn is done, and the request timeout threw that answer away, so the next message started a new conversation and a server crash left the chat stuck streaming. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Stop `copilot-chat-retry` from deleting the previous, successful turn on the server when the turn being retried was stopped or failed before the server got to it. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make `copilot-chat-stop` cancel a chat turn the server hasn't started answering yet instead of resetting the whole conversation, and make `copilot-chat-reset` cancel the turn in flight, so its answer no longer streams into the fresh chat and its late reply no longer brings the old conversation back. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Keep a late error from a stopped turn, or from a chat buffer that was killed, from ending the turn streaming in the current chat, and cancel the turn in flight when the chat buffer is killed, so it no longer keeps running and asking for tool confirmations. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Continue the chat in a new conversation that replays the transcript after the language server restarts (`copilot-diagnose`, a crash), instead of failing every follow-up with "Conversation with id ... does not exist" until a reset, refetch the chat modes, slash commands, default model and MCP tools from the new server, and say so rather than fail when compacting or rating the old conversation. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Show the message of a failed chat request in the chat buffer instead of the raw error object. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Make `copilot-chat-send` (`C-c C-c` in the chat buffer) refuse a second message while the server has yet to start answering the first one, like `copilot-chat` does, instead of starting a second conversation whose answer streams into the first. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Answer a `window/showMessageRequest` that has no actions with a null result, instead of a value jsonrpc can't serialize, which kept the reply from ever being sent. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Escape a `#` or `?` in the name of a buffer that visits no file when building its URI, where it started a fragment or a query. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Let `copilot-lsp-settings`, `copilot-mcp-servers` and `copilot-completion-model` be set before copilot.el loads (with `setq` or use-package's `:custom`), which failed with `void-function copilot--connection-alivep`. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Register the agent's client tools before an agent turn rather than when the server answers the request that started the conversation, which it does only once the turn is over, so the first agent turn ran without `create_file`, `run_in_terminal` and the other client tools, and a conversation switched to agent mode never got them. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Send the current file with the first message of a chat, as follow-ups already did: newer servers take it from the request instead of asking for it, so the first answer couldn't see the file. ([#562](https://github.com/copilot-emacs/copilot.el/pull/562))
- Keep the underscores in words like `is_prime` in Copilot Chat with the markdown frontend, which took them for emphasis markers, hid them and set the text between them in italics. ([#563](https://github.com/copilot-emacs/copilot.el/pull/563))
- Keep a Copilot Chat window that is at the end of the chat following new output, which a newly made chat window never did and any window stopped doing after a multi-line error or code review results, so later replies streamed out of view. ([#563](https://github.com/copilot-emacs/copilot.el/pull/563))
- Offer a next edit suggestion for the first edit after the language server starts, which the server never recorded: it starts recording edits only on its first NES request, and that edit was what prompted it. ([#565](https://github.com/copilot-emacs/copilot.el/pull/565))
- Send the workspace folder of a project opened through a symlink as its files spell it, not resolved, so the language server sees the files as inside it: outside every folder, completions got no context from related files and agent tools took the project's own files for files outside the workspace. ([#566](https://github.com/copilot-emacs/copilot.el/pull/566))

## 0.10.1 (2026-12-09)

### Bug Fixes

- Fix client tools (`run_in_terminal`, `create_file` and friends) failing in agent mode with `TypeError: c is not iterable`: the server expects replies to its tool and context requests as a `[result, error]` pair. ([#555](https://github.com/copilot-emacs/copilot.el/issues/555))
- Keep agent mode (and the workspace folder) on follow-up chat messages; only the first message of a conversation sent them, so the server dropped back to Ask mode and the model claimed it had no tools. ([#555](https://github.com/copilot-emacs/copilot.el/issues/555))

## 0.10.0 (2026-10-10)

### New Features

- Add `copilot-server-environment` to pass extra environment variables to the language server, e.g. a per-account `XDG_CONFIG_HOME` to sign in with a different GitHub account without a wrapper script. ([#417](https://github.com/copilot-emacs/copilot.el/issues/417))

### Changes

- `copilot-login` waits longer for the language server to authenticate with GitHub, and when it times out it points you at proxy/TLS setup (`copilot-network-proxy`, `NODE_EXTRA_CA_CERTS`) instead of only reporting `Authentication failure: Timed out`, which reads like a credential problem when it is usually a TLS-inspecting proxy or firewall.
- `copilot-login` now stops early with a clear message when the language server returns an empty device code (a sign the request to GitHub was blocked by a proxy or firewall), rather than copying an empty code and timing out later.
- `copilot-chat-insert-commit-message` now works from a VC log buffer (`C-x v v` in VC-Dir or a file buffer): VC has no staging area, so it describes the changes to the files being checked in (or the patch, when checking in from a diff buffer) instead of complaining that nothing is staged. ([#466](https://github.com/copilot-emacs/copilot.el/issues/466))
- Next edit suggestions now highlight only the text that actually changes, line by line when the edit keeps the line count, instead of striking out the whole edited block and showing its replacement underneath. ([#479](https://github.com/copilot-emacs/copilot.el/issues/479))

### Bug Fixes

- Send the workspace folder with chat conversations, so agent mode and `@workspace` know which project you are in. The requests are issued from the chat buffer, which visits no file, so the workspace is now captured where `copilot-chat` was invoked (including Dired and Magit buffers), and agent tools such as `run_in_terminal` run in that workspace too. ([#543](https://github.com/copilot-emacs/copilot.el/issues/543))
- Describe every input property of the agent-mode client tools, as the language server now rejects the whole tool registration (`-32602 Schema validation failed`) when any is missing, leaving agent mode without `run_in_terminal`, `create_file`, `get_errors`, and `fetch_web_page`. ([#543](https://github.com/copilot-emacs/copilot.el/issues/543))
- Send an empty settings object instead of `null` to the language server when nothing is configured, which made it log a `TypeError` on every start. ([#543](https://github.com/copilot-emacs/copilot.el/issues/543))
- Stop chat from failing with "A model id is required" for the rest of the session when the default model lookup timed out on a freshly started server: a failed lookup is now retried after a short delay, and `auto` is sent in the meantime. ([#473](https://github.com/copilot-emacs/copilot.el/issues/473))
- Find and install the language server on the local machine when the current buffer visits a remote (TRAMP) file, instead of searching the remote host, which failed with "Unable to find nil" on Emacs 31, or running the local `npm` in the remote shell. ([#403](https://github.com/copilot-emacs/copilot.el/issues/403))
- Bring back `copilot-node-executable`, dropped without notice in 0.1.0, so the server and `copilot-install-server` can run under a different Node than the first one on `PATH`. ([#467](https://github.com/copilot-emacs/copilot.el/issues/467))
- Report the version of the language server actually in use, by asking `copilot-server-executable` for its `--version`, so a server installed outside `copilot-install-dir` (e.g. by a system package manager) no longer triggers spurious "tested for version X" and NES version warnings. ([#511](https://github.com/copilot-emacs/copilot.el/pull/511))
- Fontify code blocks in the chat buffer natively with the markdown frontend, instead of rendering most of them (and, once a reply finishes, sometimes all of them) as one inline-code span. ([#545](https://github.com/copilot-emacs/copilot.el/issues/545))
- Report why the server went into a warning or error state (e.g. "Completions limit reached" once the plan's quota is used up) in `*Messages*` instead of only showing `Copilot:Error` in the mode line, and stop painting informational lines in `*copilot-language-server-log*` green, which made failed requests look like successes. ([#468](https://github.com/copilot-emacs/copilot.el/issues/468))

## 0.9.0 (2026-07-06)

### New Features

- Add `copilot-chat-compose` (bound to `C-c C-e` in the chat buffer) to draft a multi-line message in a dedicated writable buffer, sending it with `C-c C-c` (as a new conversation or a follow-up, just like `copilot-chat`) or cancelling with `C-c C-k`.
- Add `copilot-chat-display` (bound to `C-c C-d` in the chat buffer) to show the existing chat buffer without sending a message.
- Add commands for acting on a chat response, bound in the `*copilot-chat*` buffer:
  - `copilot-chat-copy-response` (`C-c C-w`) copies the most recent reply to the kill ring.
  - `copilot-chat-next-turn` (`C-c C-n`) and `copilot-chat-previous-turn` (`C-c C-p`) move between exchanges.
  - `copilot-chat-retry` (`C-c C-r`) regenerates the answer to the last request, or with a prefix argument pre-fills it for editing before re-sending.
  - `copilot-chat-rate-response` (`C-c C-t`), along with `copilot-chat-thumbs-up` and `copilot-chat-thumbs-down`, sends good/bad feedback about the current response to GitHub.
- Show an animated thinking indicator under the `Copilot:` label while a reply is being prepared, so the gap before the first streamed chunk no longer looks dead; it disappears the moment the reply starts (or the turn ends, is cancelled, or errors) and is disabled with `copilot-chat-show-thinking-indicator`.
- Keep manual scrollback sticky while a reply streams: a chat window is only auto-scrolled to follow new output when it is already at the bottom, so scrolling up to re-read an earlier part of a long response no longer fights the stream.
- Add `copilot-panel-accept-completion` to insert a solution from the `*copilot-panel*` buffer back into the buffer that requested it. Move to a suggestion and press `RET` or `C-c C-c`; previously the panel could only be read, never accepted from.
- Add `copilot-chat-compact` (in the `copilot-menu` chat section) to compact the current chat conversation on demand: it asks the server to summarize the discussion so far, reclaiming token budget while the conversation continues. The visible transcript is left as-is, and it reports how many turns were compacted along with the resulting context usage.
- `copilot-chat-select-model` now flags premium and policy-locked models in the completion list, and selecting a policy-locked one prompts to accept its terms and enables it on the server (via `copilot/setModelPolicy`) before switching, instead of leaving you to hit an error on the next message.
- Add Bring Your Own Key (BYOK) support, letting you use your own model-provider API keys (Anthropic, OpenAI, Gemini, Groq, OpenRouter, Azure) in chat:
  - `copilot-chat-byok-add-key` saves a provider API key (read without echoing and held by the language server, never stored or shown by copilot.el), and `copilot-chat-byok-add-model` registers a model to use with it.
  - `copilot-chat-byok-add-custom-provider` registers a custom OpenAI-compatible endpoint (any provider name that is not built in, with its API type and key); `copilot-chat-byok-add-model` then registers models for it (each with its deployment URL), and `copilot-chat-byok-list-custom-providers` shows the ones you have configured.
  - `copilot-chat-byok-list`, `copilot-chat-byok-remove-model`, and `copilot-chat-byok-remove-key` manage what you have registered.
  - `copilot-chat-select-model` lists your registered BYOK models (tagged `[BYOK: PROVIDER]`) alongside Copilot's own, and selecting one routes chat turns to that provider using your key.
  - Using a BYOK model needs a BYOK-eligible Copilot account; otherwise the server rejects the turn.

### Changes

- `copilot-mode` now binds `TAB` (accept the suggestion), `C-TAB` (accept by word), and `M-n`/`M-p` (cycle suggestions) in `copilot-completion-map`, so inline completion works out of the box. The bindings act only while a suggestion overlay is visible; rebind or clear the map to change them.
- `copilot-chat-insert-commit-message` now uses the language server's native commit-message generator, which also sees your recent commit subjects (so the result matches your repository's style) and the repository's commit instructions. On a server too old to provide it, it falls back to the previous one-shot chat, so `copilot-chat-commit-message-prompt` still applies there.

## 0.8.0 (2026-07-04)

### New Features

- Add `copilot-chat-select-mode` to choose the chat mode reported by the server (`Ask`, `Agent`, `InlineAgent`, and any custom project modes) instead of only the agent on/off toggle. `InlineAgent` is an agent-kind mode with a restricted tool set aimed at inline editing; the tool-call confirmation, tool registration, and status header apply to it as they do to `Agent`. The selection takes effect on the next new conversation, and without one the existing `copilot-chat-use-agent-mode` toggle still decides between Agent and Ask.
- Add `copilot-chat-presets`, named bundles of chat settings (model, agent mode, auto-approved tools) that `copilot-chat-apply-preset` switches between in one step. A preset only touches the settings it lists; its model takes effect on your next message and its agent mode on the next new conversation.
- Show a status header line in the chat buffer with the chat mode (Agent or Ask), the active model, and in agent mode the number of available tools; disable it with `copilot-chat-show-status-header`. ([#509](https://github.com/copilot-emacs/copilot.el/discussions/509))
- Add one-shot chat task commands that send the active region (or the defun at point) with a canned prompt, with the answer streaming into the regular chat buffer. The prompts are customizable via `copilot-chat-task-prompts`, and `copilot-chat-task` picks a task with completion:
  - `copilot-chat-review`
  - `copilot-chat-fix`
  - `copilot-chat-doc`
  - `copilot-chat-optimize`
  - `copilot-chat-write-tests`
- Add `copilot-chat-rewrite` to rewrite the active region according to a free-form instruction, with the proposed change previewed as a diff and applied only after confirmation. The instruction preamble is customizable via `copilot-chat-rewrite-prompt`, re-indentation of the result can be disabled with `copilot-chat-rewrite-indent`, and a pending rewrite is cancellable with `copilot-chat-stop`.
- Add native Copilot Code Review support (the same reviewer behind GitHub's code review, via the language server's `copilot/codeReview` methods), with the resulting comments rendered in the chat buffer with file, line, and suggested changes:
  - `copilot-chat-review-changes` reviews the uncommitted changes (staged and unstaged)
  - `copilot-chat-review-region` reviews the selected code
- Add `copilot-chat-insert-commit-message` to generate a commit message from the staged changes and insert it at point (handy in a Magit or `git-commit` buffer), with the instruction sent to Copilot customizable via `copilot-chat-commit-message-prompt` and a pending generation cancellable with `copilot-chat-stop`.
- Optionally persist chat sessions across Emacs restarts: with `copilot-chat-save-history` enabled (off by default) the transcript is saved after each turn to a per-workspace file under `copilot-chat-history-directory`, `copilot-chat-restore` brings the saved conversation back with its full context, and `copilot-chat-clear-history` deletes the saved file.
- Handle the server's `copilot/codingAgentMessage` request, so updates from GitHub's cloud coding agent (e.g. the pull request it opens to continue delegated work) are echoed and recorded in the `*copilot-coding-agent*` buffer instead of being dropped.
- Add `copilot-menu`, a transient (magit-style) menu that gathers the most common Copilot commands (completions, chat, agent mode, account and usage info, and server management) and shows the current state of `copilot-mode`, agent mode, and the selected chat model. Requires the `transient` package (bundled with Emacs 28.1 and newer) but only when the menu itself is used.
- Add an `edit` choice at the agent-mode tool-confirmation prompt for the tools copilot.el runs itself, letting you tweak the input before it runs: the shell command of `run_in_terminal`, the content of `create_file` (in a temporary buffer), or the URLs of `fetch_web_page`. Server-executed and MCP tools keep the plain yes/no/always prompt, since the server never reads a modified input back.
- Raise a desktop notification when a chat turn finishes, if it ran at least `copilot-chat-notify-after-seconds` (10 by default; nil disables) and the chat buffer is not the one you are looking at. The backend prefers D-Bus, falls back to `osascript` on macOS and to `message` elsewhere, and is overridable via `copilot-chat-notify-function`.
- Add `copilot-chat-frontend`, letting you render the `*copilot-chat*` buffer as Org instead of the default GitHub-flavored Markdown. Set it to `org` to write each exchange as foldable Org headings (`* You` / `** Copilot`) with Org highlighting; this needs the `org` library. The choice applies to new chat buffers, and the streamed assistant body stays markdown-ish (fenced code blocks and all) in either frontend.

### Bug Fixes

- Send the selected chat model on every conversation turn, not just the first one, so follow-up messages no longer fail with "A model id is required" on recent language-server versions. The model is now sent via the modern `modelInfo` field, with the deprecated `model` field kept as a fallback for older servers. ([#508](https://github.com/copilot-emacs/copilot.el/issues/508))

### Changes

- Rename the public-code matching feature to use "references" consistently (matching GitHub's own "code references" terminology): `copilot-show-code-citations` is now `copilot-show-code-references` and `copilot-list-code-citations` is now `copilot-list-code-references`. The old names from 0.7.0 still work as obsolete aliases. ([#496](https://github.com/copilot-emacs/copilot.el/pull/496))
- Give user-facing messages a consistent `Copilot:`/`Copilot Chat:` prefix, and describe attached chat context as "context" throughout (the `copilot-chat-add-file-reference` family keeps its names, which match the server's `references` field).
- Warn when starting an agent-mode chat with a model that can't call tools, so it's clear why Copilot describes commands to run instead of running them itself. ([#509](https://github.com/copilot-emacs/copilot.el/discussions/509))

## 0.7.0 (2026-06-26)

### New Features

Agent mode tooling:

- Add MCP (Model Context Protocol) server support for agent mode via the new `copilot-mcp-servers` option. Configured servers are forwarded to the language server and their tools become available in `copilot-chat`, each prompting for confirmation like the built-in tools.
- Add `copilot-chat-list-mcp-tools` to see the connected MCP servers, their status, and their tools, and warn when an MCP server fails to start (previously silent).
- Preview file changes in a temporary buffer before confirming an agent-mode edit tool (`create_file`, `insert_edit_into_file`, `replace_string_in_file`), so you can see what will be written before approving. Controlled by `copilot-chat-preview-tool-edits` (default on).
- Offer an `always` choice at agent-mode tool confirmation prompts, alongside yes and no, to approve a tool for the rest of the conversation instead of confirming each call. The choice is remembered until a new conversation starts.
- Run the agent-mode `run_in_terminal` tool asynchronously instead of blocking Emacs for the whole command. The editor stays responsive, the language-server connection keeps flowing, `C-g` aborts a running command, and `copilot-chat-terminal-timeout` (default 30s) kills runaways. The command's exit status is now reported back to the model.
- Show a status line in the chat buffer when Copilot runs one of its own built-in or MCP tools that asks for confirmation (`read_file`, the edit tools, etc.), so those tool calls leave a trace, not just the ones copilot.el executes locally.

Workspace access for agent mode:

- Answer the server's `workspace/findFiles` and `workspace/findTextInFiles` requests so agent mode can search the project by file glob and by text/regex (via ripgrep), a step toward whole-workspace questions.
- Answer the server's `workspace/readFile` and `workspace/readDirectory` requests so agent mode can read files and list directories across the project.
- Add opt-in semantic search (`copilot-chat-enable-semantic-search`): declare the `watchedFiles` capability and answer the server's `copilot/watchedFiles` request with the project's file list, so the server can build a workspace index for whole-codebase questions.

Chat usability:

- Add `copilot-chat-slash-command` (`C-c /`) to pick and send a chat slash command (`/explain`, `/fix`, `/tests`, `/doc`, etc.) fetched from the server, with optional arguments.
- Act on chat code blocks: `copilot-chat-insert-code-block` (`C-c C-i`) inserts the block at point into the source buffer, and `copilot-chat-copy-code-block` (`C-c M-w`) copies it to the kill ring, instead of leaving chat output as read-only text.
- Attach extra context to a chat message: `copilot-chat-add-file-reference` (`C-c C-f`) and `copilot-chat-add-region-reference` send specific files or selections along with the next message, and `copilot-chat-clear-references` drops anything pending.

Account and usage:

- Track Copilot usage quota: surface the server's quota warnings and add `copilot-quota` to show how much of your chat, completion, and premium-request allowance is left.
- Announce when a suggestion matches public code, and collect the matches (with licenses and reference URLs) in a buffer shown by `copilot-list-code-citations`. Controlled by `copilot-show-code-citations` (default on). ([#471](https://github.com/copilot-emacs/copilot.el/issues/471))

### Changes

- Show readable agent-mode confirmation prompts for the server's own tools (`read_file`, `insert_edit_into_file`, `replace_string_in_file`, etc.) instead of a raw plist dump, falling back to the server-provided message, then the raw input, for any tool we don't recognize. `copilot-chat-auto-approve-tools` is matched exactly so it never auto-approves a same-named tool from a different namespace.

### Bug Fixes

- Fix agent-mode tool confirmations always failing (so Copilot Chat couldn't read files, edit, etc.) by returning the `(:result "accept")`/`(:result "dismiss")` shape the server expects instead of a bare string. ([#483](https://github.com/copilot-emacs/copilot.el/issues/483))
- Resolve a concrete default chat model from the server when `copilot-chat-model` is nil (preferring the server's designated chat default, then an `auto` model) instead of leaving the model unset, which some servers answer with an empty reply. The lookup runs once per session, only against an already-running server. ([#473](https://github.com/copilot-emacs/copilot.el/issues/473))
- Surface a turn-level error reported by the server at the end of a chat turn, instead of leaving only an empty reply. ([#473](https://github.com/copilot-emacs/copilot.el/issues/473))
- Stop the `copilot--infer-indentation-offset` warning from firing while generating chat context, so chatting from a buffer whose mode has no configured indentation offset no longer nags. ([#473](https://github.com/copilot-emacs/copilot.el/issues/473))
- Report Flycheck diagnostics for the agent-mode `get_errors` tool, not just Flymake, so Flycheck users get real diagnostics instead of "no diagnostics available".

## 0.6.0 (2026-06-22)

### New Features

- Hide regular `copilot-mode` completions while a NES suggestion is pending, so the two no longer overlap on screen. ([#477](https://github.com/copilot-emacs/copilot.el/issues/477))
- Add experimental Agent mode for Copilot Chat (`copilot-chat-use-agent-mode`). When enabled, Copilot can run client-side tools (`run_in_terminal`, `create_file`, `get_errors`, `fetch_web_page`); each invocation prompts for confirmation unless listed in `copilot-chat-auto-approve-tools`. ([#441](https://github.com/copilot-emacs/copilot.el/issues/441))
- Add native binary installation support. `copilot-install-server` now falls back to downloading precompiled binaries when npm is unavailable, removing the Node.js requirement on supported platforms. A new `copilot-install-server-native` command is also available for explicit native installation.
- Add `copilot-chat-select-model` for interactively choosing a chat model, since many more models are available for chat than for completions. ([#465](https://github.com/copilot-emacs/copilot.el/discussions/465))

### Changes

- NES now detects buffer edits via `track-changes` instead of a hardcoded list of editing commands, so it reacts to edits from any command (including `evil` and other non-listed commands). ([#477](https://github.com/copilot-emacs/copilot.el/issues/477))
- `copilot-chat` now only attaches the originating buffer as context when it is a file-visiting buffer, so invoking chat from an unrelated buffer (dired, `*scratch*`, etc.) no longer sends it as context. ([#470](https://github.com/copilot-emacs/copilot.el/issues/470))

### Bug Fixes

- Dismiss a pending NES suggestion immediately when the buffer is edited (e.g. after accepting a `copilot-mode` completion), instead of leaving a misplaced overlay behind. ([#477](https://github.com/copilot-emacs/copilot.el/issues/477))
- Clear NES overlays before applying an accepted suggestion so the ghost text no longer lingers over the edit until the next command. ([#477](https://github.com/copilot-emacs/copilot.el/issues/477))
- Tell the user to enable `copilot-mode` when `copilot-nes-mode` is turned on without it, since NES relies on `copilot-mode` to start and sync the server. ([#477](https://github.com/copilot-emacs/copilot.el/issues/477))
- Fix Emacs hanging on exit when shutting down the Copilot server (the blocking `jsonrpc-shutdown` is now skipped at `kill-emacs` time). ([#469](https://github.com/copilot-emacs/copilot.el/issues/469))
- Fix NES insertion text never rendering because its zero-width overlay was marked `evaporate` and got deleted immediately. ([#451](https://github.com/copilot-emacs/copilot.el/issues/451))
- Suppress "Request was canceled" error messages in the echo area. ([#464](https://github.com/copilot-emacs/copilot.el/pull/464))

## 0.5.0 (2026-03-16)

### New Features

- Add Copilot Chat support (`copilot-chat`, `copilot-chat-send`, `copilot-chat-send-region`, `copilot-chat-reset`) using the `conversation/*` LSP methods. ([#446](https://github.com/copilot-emacs/copilot.el/pull/446))
- Add Next Edit Suggestions (`copilot-nes-mode`) via `textDocument/copilotInlineEdit`. NES predicts edits anywhere in the file based on recent editing patterns. ([#447](https://github.com/copilot-emacs/copilot.el/pull/447))
- Add `copilot-chat-stop` command to cancel in-flight streaming.
- Show mode-line streaming status indicator for chat.
- Display follow-up suggestions after chat responses.
- Show errors inline in the chat buffer.
- Use `markdown-mode` GFM font-lock in the chat buffer when available.
- Add Chat, NES, Panel Complete, Clear Overlay, Select Completion Model, and Reinstall Server entries to the Copilot mode menu.
- Add GitHub issue templates for bug reports and feature requests.

### Changes

- Add a default error handler to `copilot--async-request` so async failures (e.g. cancelled completions) are logged to `*Messages*` instead of being silently swallowed.
- Remove unused `copilot-server-log-level` defcustom (dead code — nothing read it).
- Improve `copilot-log-max` docstring to explain the `*copilot events*` buffer.
- Convert `copilot--satisfy-predicates` from macro to function for simplicity.

### Bug Fixes

- Fix chat `conversation/create` sending `allSkills` as a string array instead of a boolean, which caused a schema validation error on `copilot-language-server` v1.436.0+. ([#452](https://github.com/copilot-emacs/copilot.el/issues/452))
- Fix `copilot-complete` being immediately cancelled when called from wrapper commands (lambdas, user-defined functions) whose name doesn't start with `copilot-`. ([#453](https://github.com/copilot-emacs/copilot.el/issues/453))
- Fix chat not displaying replies from newer server versions. ([#459](https://github.com/copilot-emacs/copilot.el/issues/459))
- Fix `:json-false` treated as truthy for `external` in `window/showDocument` handler.
- Normalize `:json-false` busy flag in `didChangeStatus` handler. ([#457](https://github.com/copilot-emacs/copilot.el/issues/457))
- Guard against `:json-null` in server responses.
- Clear `copilot--completion-initiated-p` flag in idle timer path to prevent stale state. ([#454](https://github.com/copilot-emacs/copilot.el/issues/454))
- Suppress `copilot-max-char` warning when `copilot-max-char-warning-disable` is non-nil.

## 0.4.0 (2026-02-26)

### New Features

- Send workspace folders (`rootUri` and `workspaceFolders`) during LSP initialization and dynamically notify the server when new project roots are encountered. This improves suggestion quality for multi-root workspaces.
- Add `copilot-completion-model` option and `copilot-select-completion-model` command for choosing the AI model used for completions. ([#382](https://github.com/copilot-emacs/copilot.el/issues/382))
- Add `copilot-enable-parentheses-balancer` option to control whether Lisp completions are post-processed for balanced delimiters (enabled by default).
- Add `copilot-accept-completion-by-sentence` command.
- Add `copilot-accept-completion-up-to-char` and `copilot-accept-completion-to-char` commands, similar to `zap-up-to-char` and `zap-to-char`.
- Add `copilot-clear-overlay-on-commands` user option to clear the overlay before specific commands (e.g. `beginning-of-visual-line`).
- Handle `window/showMessageRequest` server requests via `completing-read` and `window/showDocument` to open URIs in the browser or Emacs.
- Handle `didChangeStatus` server notifications to show Copilot status (Normal, Warning, Error, Inactive) in the mode-line.
- Handle `$/progress` server notifications to display progress for long-running operations (e.g. indexing) in the mode-line.
- Send `$/cancelRequest` when a new completion is requested or the overlay is dismissed, so the server stops working on stale in-flight requests.
- Perform a clean LSP shutdown sequence (`shutdown` request + `exit` notification) instead of just killing the server process.
- Add `copilot-on-request` and `copilot-on-notification` for user-defined handlers on incoming server messages.
- Add buttercup test infrastructure with comprehensive tests for core functionality.

### Changes

- `copilot--lsp-settings-changed` now sends `workspace/didChangeConfiguration` instead of restarting the server.
- Remove unnecessary `:dummy` placeholder parameters from JSON-RPC requests.
- Migrate from legacy `getCompletions` API to standard `textDocument/inlineCompletion` for compatibility with newer Copilot language server versions. Adds partial acceptance telemetry via `textDocument/didPartiallyAcceptCompletion`.
- Rename `copilot-version` to `copilot-lsp-server-version` (`copilot-version` is now an obsolete alias).
- Replace the `f` library dependency with `compat`.
- Hardcode `universal-argument`, `digit-argument`, `negative-argument`, and `universal-argument-more` as commands that should not clear the overlay.
- Honor `copilot-clear-overlay-ignore-commands` for remapped commands (e.g. `universal-argument-more`).

### Bug Fixes

- Rewrite `copilot-balancer` to use `parse-partial-sexp` so that parens inside comments and strings are handled correctly. ([#440](https://github.com/copilot-emacs/copilot.el/issues/440))
- Fix balancer dropping closing delimiters inside comments/strings when the server returns a replacement range covering them. ([#449](https://github.com/copilot-emacs/copilot.el/issues/449))
- Fix `copilot-complete` not working without `copilot-mode` until `copilot-diagnose` is run, by sending `textDocument/didOpen` automatically. ([#450](https://github.com/copilot-emacs/copilot.el/issues/450))
- Fix partial accept-by-word losing the replacement range tail, which caused suffix text to be deleted prematurely. ([#448](https://github.com/copilot-emacs/copilot.el/issues/448))
- Send an empty JSON object instead of omitting `params` in JSON-RPC requests, fixing `signInInitiate` and other calls on newer language server versions. ([#445](https://github.com/copilot-emacs/copilot.el/issues/445))
- Fix `copilot--lsp-pos` to use UTF-16 code unit offsets instead of Emacs character counts. Characters above U+FFFF (e.g. emoji) are now correctly reported as 2 UTF-16 code units.
- Fix `textDocument/didFocus` and `textDocument/didOpen` notification names to use plain symbols instead of keyword symbols (which were serialized with a leading colon).
- Fix `PanelSolution` handler to use `(goto-char (point-min))` instead of `(call-interactively #'mark-whole-buffer)`, which was activating the mark and interfering with user state.
- Fix `copilot--get-relative-path` to use `fboundp` instead of `boundp` for checking `vc-root-dir`.
- Use `tab-width` instead of `standard-indent` as the fallback indentation offset for modes not in `copilot-indentation-alist`. ([#312](https://github.com/copilot-emacs/copilot.el/issues/312))
- Set priority on the copilot completion overlay to avoid conflicts with Emacs 30's `completion-preview-mode`. ([#377](https://github.com/copilot-emacs/copilot.el/issues/377))
- Filter out minibuffers and internal buffers in `global-copilot-mode`. ([#337](https://github.com/copilot-emacs/copilot.el/issues/337))
- Don't warn about `copilot-max-char` in temporary and non-file-visiting buffers. ([#313](https://github.com/copilot-emacs/copilot.el/issues/313))
- Handle `events-buffer-scrollback-size` deprecation in newer jsonrpc versions gracefully. ([#329](https://github.com/copilot-emacs/copilot.el/issues/329))
- Remove the `company-mode` dependency that could cause `void-function company--active-p` errors. ([#243](https://github.com/copilot-emacs/copilot.el/issues/243))
- Don't start the Copilot server in `copilot--on-doc-close` when the connection is not alive. ([#265](https://github.com/copilot-emacs/copilot.el/issues/265))
- Add linting CI job and fix checkdoc and indentation lint warnings.
