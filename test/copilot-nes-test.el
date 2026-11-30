;;; copilot-nes-test.el --- Tests for copilot-nes.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Buttercup tests for copilot-nes.el.

;;; Code:

(require 'buttercup)
(require 'copilot-nes)

(defun copilot-nes-test--hunks ()
  "Describe the overlays of the pending NES suggestion in buffer order.
Each is (delete LINE TEXT) for struck-out text or (insert LINE TEXT)
for text shown after it."
  (mapcar (lambda (ov)
            (let ((after (overlay-get ov 'after-string)))
              (list (if after 'insert 'delete)
                    (line-number-at-pos (overlay-start ov))
                    (if after
                        (substring-no-properties after)
                      (buffer-substring-no-properties
                       (overlay-start ov) (overlay-end ov))))))
          (sort (copy-sequence copilot-nes--overlays)
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defun copilot-nes-test--ten-lines ()
  "Insert ten lines, \"line0\" to \"line9\", so LSP line N reads \"lineN\"."
  (dotimes (i 10) (insert (format "line%d\n" i))))

(defun copilot-nes-test--narrow-from-line (line)
  "Narrow the buffer to the text from LSP line LINE on, with point at its start."
  (goto-char (point-min))
  (forward-line line)
  (narrow-to-region (point) (point-max)))

(defun copilot-nes-test--line-edit (line text)
  "Return a NES edit replacing the first five characters of LSP line LINE by TEXT."
  (list :text text
        :range (list :start (list :line line :character 0)
                     :end (list :line line :character 5))
        :command nil))

(defun copilot-nes-test--show-suggestion ()
  "Insert two lines and show a suggestion for them, with the id \"id1\".
It turns \"world\" into \"planet\" on the first line."
  (insert "hello world\nsecond line\n")
  (goto-char (point-min))
  (copilot-nes--display
   (list :text "planet"
         :range (list :start (list :line 0 :character 6)
                      :end (list :line 0 :character 11))
         :command (list :title "Accept inline edit"
                        :command "github.copilot.didAcceptCompletionItem"
                        :arguments ["id1"]))))

(defun copilot-nes-test--reports ()
  "Return the (COMMAND ARGUMENTS) sent with `workspace/executeCommand'."
  (delq nil
        (mapcar (lambda (args)
                  (when (eq (nth 1 args) 'workspace/executeCommand)
                    (list (plist-get (nth 2 args) :command)
                          (plist-get (nth 2 args) :arguments))))
                (spy-calls-all-args 'jsonrpc--async-request-1))))

(describe "copilot-nes"
  (describe "loading"
    (it "provides the copilot-nes feature"
      (expect (featurep 'copilot-nes) :to-be-truthy))

    (it "starts recording edits on servers started later"
      (expect (memq #'copilot-nes--on-server-start copilot--server-started-hook)
              :to-be-truthy)))

  ;;
  ;; Range conversion
  ;;

  (describe "copilot-nes--range-to-region"
    (it "converts a single-line range"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((region (copilot-nes--range-to-region
                       (list :start (list :line 0 :character 6)
                             :end (list :line 0 :character 11)))))
          (expect (buffer-substring-no-properties (car region) (cdr region))
                  :to-equal "world"))))

    (it "converts a multi-line range"
      (with-temp-buffer
        (insert "line one\nline two\nline three\n")
        (let ((region (copilot-nes--range-to-region
                       (list :start (list :line 0 :character 5)
                             :end (list :line 1 :character 8)))))
          (expect (buffer-substring-no-properties (car region) (cdr region))
                  :to-equal "one\nline two"))))

    (it "handles a zero-width range (pure insertion point)"
      (with-temp-buffer
        (insert "hello\n")
        (let ((region (copilot-nes--range-to-region
                       (list :start (list :line 0 :character 5)
                             :end (list :line 0 :character 5)))))
          (expect (car region) :to-equal (cdr region))))))

  ;;
  ;; Display
  ;;

  (describe "copilot-nes--display"
    (it "creates overlays for a replacement edit"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((edit (list :text "planet"
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          ;; Should have 2 overlays: deletion + insertion
          (expect (length copilot-nes--overlays) :to-equal 2)
          (expect copilot-nes--edit :to-equal edit))))

    (it "creates only a deletion overlay when text is empty"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((edit (list :text ""
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (expect (length copilot-nes--overlays) :to-equal 1)
          ;; The overlay should cover the deletion range
          (let ((ov (car copilot-nes--overlays)))
            (expect (overlay-get ov 'face) :to-equal 'copilot-nes-deletion-face)))))

    (it "creates only an insertion overlay for a pure insertion"
      (with-temp-buffer
        (insert "hello\n")
        (let ((edit (list :text " world"
                          :range (list :start (list :line 0 :character 5)
                                       :end (list :line 0 :character 5))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (expect (length copilot-nes--overlays) :to-equal 1)
          (let ((ov (car copilot-nes--overlays)))
            (expect (overlay-get ov 'after-string) :to-be-truthy)
            ;; The overlay must stay attached to the buffer; an empty
            ;; overlay marked `evaporate' would be detached and invisible.
            (expect (overlay-buffer ov) :to-be-truthy)))))

    (it "sends didShowInlineEdit notification when command is present"
      (with-temp-buffer
        (insert "hello\n")
        (let* ((cmd (list :title "test" :command "test-cmd" :arguments ["id1"]))
               (edit (list :text "new"
                           :range (list :start (list :line 0 :character 0)
                                        :end (list :line 0 :character 5))
                           :command cmd))
               (copilot--connection t))
          (spy-on 'copilot--connection-alivep :and-return-value t)
          (spy-on 'jsonrpc-notify)
          (copilot-nes--display edit)
          (expect 'jsonrpc-notify :to-have-been-called)))))

  (describe "copilot-nes--display hunks"
    (before-each
      (spy-on 'copilot--notify))

    (it "shows one small hunk per changed line"
      (with-temp-buffer
        (insert "    \"a_8\": \"a8\",\n"
                "    \"a_9\": \"a9\",\n"
                "    \"a_10\": \"a10\"\n")
        (copilot-nes--display
         (list :text (concat "    \"b_8\": \"a8\",\n"
                             "    \"b_9\": \"a9\",\n"
                             "    \"b_10\": \"a10\"")
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 2 :character 17))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((delete 1 "a") (insert 1 "b")
                            (delete 2 "a") (insert 2 "b")
                            (delete 3 "a") (insert 3 "b")))))

    (it "shows only the new text when the edit retypes the indentation"
      (with-temp-buffer
        (insert "def f():\n    \n")
        (copilot-nes--display
         (list :text "    return 42"
               :range (list :start (list :line 1 :character 0)
                            :end (list :line 1 :character 4))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((insert 2 "return 42")))
        ;; After the indentation, not in front of it.
        (expect (overlay-start (car copilot-nes--overlays))
                :to-equal (1- (point-max)))))

    (it "leaves unchanged lines alone"
      (with-temp-buffer
        (insert "one\ntwo\nthree\n")
        (copilot-nes--display
         (list :text "one\n2\nthree"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 2 :character 5))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((delete 2 "two") (insert 2 "2")))))

    (it "falls back to a single trimmed hunk when the line count changes"
      (with-temp-buffer
        (insert "one\nthree\n")
        (copilot-nes--display
         (list :text "one\nfour\nthree"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 1 :character 5))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((insert 2 "four\n")))))

    (it "ignores an edit that changes nothing"
      (with-temp-buffer
        (insert "hello\n")
        (spy-on 'copilot-clear-overlay)
        (copilot-nes--display
         (list :text "hello"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 0 :character 5))
               :command (list :title "test" :command "test-cmd")))
        (expect copilot-nes--overlays :to-equal nil)
        ;; Nothing pending, so TAB and completions are left alone and the
        ;; server isn't told a suggestion was shown.
        (expect copilot-nes--edit :to-be nil)
        (expect 'copilot-clear-overlay :not :to-have-been-called)
        (expect 'copilot--notify :not :to-have-been-called)))

    (it "doesn't split a character with a modifier"
      (with-temp-buffer
        (insert "ok \U0001F44D\U0001F3FB\n")
        (copilot-nes--display
         (list :text "ok \U0001F44D\U0001F3FD"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 0 :character 7))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((delete 1 "\U0001F44D\U0001F3FB")
                            (insert 1 "\U0001F44D\U0001F3FD")))))

    (it "doesn't split a character with a combining mark"
      (with-temp-buffer
        (insert "cafe\u0301\n")
        (copilot-nes--display
         (list :text "cafe\u0300"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 0 :character 5))
               :command nil))
        (expect (copilot-nes-test--hunks)
                :to-equal '((delete 1 "e\u0301") (insert 1 "e\u0300")))))

    (it "still applies the whole edit on accept"
      (with-temp-buffer
        (insert "    \"a_8\": \"a8\",\n"
                "    \"a_9\": \"a9\"\n")
        (goto-char (point-min))
        (copilot-nes--display
         (list :text (concat "    \"b_8\": \"a8\",\n"
                             "    \"b_9\": \"a9\"")
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 1 :character 15))
               :command nil))
        (expect (length copilot-nes--overlays) :to-equal 4)
        (copilot-nes-accept)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal (concat "    \"b_8\": \"a8\",\n"
                                  "    \"b_9\": \"a9\"\n"))
        (expect copilot-nes--overlays :to-equal nil))))

  ;;
  ;; Clear
  ;;

  (describe "copilot-nes--clear"
    (it "removes overlays and resets state"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((edit (list :text "planet"
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (expect copilot-nes--overlays :to-be-truthy)
          (copilot-nes--clear)
          (expect copilot-nes--overlays :to-equal nil)
          (expect copilot-nes--edit :to-equal nil)
          (expect copilot-nes--move-count :to-equal 0)))))

  ;;
  ;; Shadowing copilot-mode completions
  ;;

  (describe "copilot-nes--shadow-completion-p"
    (it "is non-nil while a suggestion is pending"
      (let ((copilot-nes--edit '(:text "x")))
        (expect (copilot-nes--shadow-completion-p) :to-be-truthy)))

    (it "is nil when no suggestion is pending"
      (let ((copilot-nes--edit nil))
        (expect (copilot-nes--shadow-completion-p) :not :to-be-truthy)))

    (it "is registered as a copilot disable-display predicate"
      (expect (memq #'copilot-nes--shadow-completion-p
                    copilot-disable-display-predicates)
              :to-be-truthy)))

  (describe "copilot-nes--display shadowing"
    (it "clears a visible copilot completion"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((edit (list :text "planet"
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (spy-on 'copilot-clear-overlay)
          (copilot-nes--display edit)
          (expect 'copilot-clear-overlay :to-have-been-called)))))

  ;;
  ;; Accept
  ;;

  (describe "copilot-nes-accept"
    (it "applies a replacement edit when near the edit"
      (with-temp-buffer
        (insert "hello world\n")
        (goto-char (point-min))
        (let ((edit (list :text "planet"
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (copilot-nes-accept)
          (expect (buffer-substring-no-properties (point-min) (point-max))
                  :to-equal "hello planet\n")
          (expect copilot-nes--edit :to-equal nil)
          ;; Overlays must be gone so no ghost text lingers over the edit.
          (expect copilot-nes--overlays :to-equal nil))))

    (it "applies a pure insertion"
      (with-temp-buffer
        (insert "hello\n")
        (goto-char (point-min))
        (let ((edit (list :text " world"
                          :range (list :start (list :line 0 :character 5)
                                       :end (list :line 0 :character 5))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (copilot-nes-accept)
          (expect (buffer-substring-no-properties (point-min) (point-max))
                  :to-equal "hello world\n"))))

    (it "applies a pure deletion"
      (with-temp-buffer
        (insert "hello world\n")
        (goto-char (point-min))
        (let ((edit (list :text ""
                          :range (list :start (list :line 0 :character 5)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (copilot-nes-accept)
          (expect (buffer-substring-no-properties (point-min) (point-max))
                  :to-equal "hello\n"))))

    (it "jumps to edit location when far away"
      (with-temp-buffer
        (insert (make-string 5 ?\n))  ; 5 blank lines
        (insert "target line\n")
        (goto-char (point-min))       ; point is far from the edit on line 5
        (let ((edit (list :text "replaced"
                          :range (list :start (list :line 5 :character 0)
                                       :end (list :line 5 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (copilot-nes-accept)
          ;; Should have jumped, not applied yet
          (expect copilot-nes--edit :to-be-truthy)
          (expect (line-number-at-pos) :to-equal 6)
          ;; Second press applies
          (copilot-nes-accept)
          (expect copilot-nes--edit :to-equal nil))))

    (it "applies the edit when point is on the change, not the range start"
      (with-temp-buffer
        (dotimes (i 8) (insert (format "line%d\n" i)))
        (goto-char (point-min))
        (forward-line 4)
        ;; The range starts at line 0, but only line 4 changes.
        (spy-on 'copilot--notify)
        (copilot-nes--display
         (list :text "line0\nline1\nline2\nline3\nLINE4\nline5"
               :range (list :start (list :line 0 :character 0)
                            :end (list :line 5 :character 5))
               :command nil))
        (copilot-nes-accept)
        (expect copilot-nes--edit :to-be nil)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "line0\nline1\nline2\nline3\nLINE4\nline5\nline6\nline7\n")))

    (it "jumps to the change, not the range start, leaving the mark behind"
      (with-temp-buffer
        (dotimes (i 20) (insert (format "line%d\n" i)))
        (goto-char (point-max))
        (let ((origin (point)))
          (spy-on 'copilot--notify)
          (copilot-nes--display
           (list :text "line0\nline1\nline2\nline3\nLINE4\nline5"
                 :range (list :start (list :line 0 :character 0)
                              :end (list :line 5 :character 5))
                 :command nil))
          (copilot-nes-accept)
          (expect copilot-nes--edit :to-be-truthy)
          (expect (line-number-at-pos) :to-equal 5)
          (expect (mark t) :to-equal origin))))

    (it "is a no-op when no suggestion is pending"
      (with-temp-buffer
        (insert "hello\n")
        (setq copilot-nes--edit nil)
        (copilot-nes-accept)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "hello\n"))))

  ;;
  ;; Dismiss
  ;;

  (describe "copilot-nes-dismiss"
    (it "clears the current suggestion"
      (with-temp-buffer
        (insert "hello world\n")
        (let ((edit (list :text "planet"
                          :range (list :start (list :line 0 :character 6)
                                       :end (list :line 0 :character 11))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (copilot-nes-dismiss)
          (expect copilot-nes--edit :to-equal nil)
          (expect copilot-nes--overlays :to-equal nil))))

    (it "is a no-op when no suggestion is pending"
      (with-temp-buffer
        (setq copilot-nes--edit nil)
        (copilot-nes-dismiss)
        (expect copilot-nes--edit :to-equal nil)))

    (it "also cancels a suggestion still on its way"
      (with-temp-buffer
        (spy-on 'copilot--cancel-request)
        (setq copilot-nes--request-id 42
              copilot-nes--timer (run-with-idle-timer 60 nil #'ignore))
        (copilot-nes-dismiss)
        (expect 'copilot--cancel-request :to-have-been-called-with 42)
        (expect copilot-nes--request-id :to-be nil)
        (expect copilot-nes--timer :to-be nil))))

  ;;
  ;; Auto-dismiss
  ;;

  (describe "copilot-nes--post-command"
    (it "dismisses the suggestion when C-g quits"
      (with-temp-buffer
        (insert "hello\n")
        (goto-char (point-min))
        (spy-on 'copilot--notify)
        (copilot-nes--display (list :text "x"
                                    :range (list :start (list :line 0 :character 0)
                                                 :end (list :line 0 :character 1))
                                    :command nil))
        (let ((this-command 'keyboard-quit))
          (copilot-nes--post-command))
        (expect copilot-nes--edit :to-be nil)
        (expect copilot-nes--overlays :to-be nil)))

    (it "cancels a suggestion still on its way when C-g quits"
      (with-temp-buffer
        (spy-on 'copilot--cancel-request)
        (setq copilot-nes--request-id 42)
        (let ((this-command 'keyboard-quit))
          (copilot-nes--post-command))
        (expect 'copilot--cancel-request :to-have-been-called-with 42)
        (expect copilot-nes--request-id :to-be nil)))

    (it "leaves C-g to `keyboard-quit' while a suggestion is pending"
      (with-temp-buffer
        (setq copilot-nes--edit (list :text "x"))
        (expect (lookup-key copilot-nes-mode-map (kbd "C-g")) :to-be nil)))

    (it "increments move count when point actually moves"
      (with-temp-buffer
        (insert "hello\nworld\n")
        (goto-char (point-min))
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          ;; Simulate a command that moves point
          (let ((this-command 'next-line))
            (forward-line 1)
            (copilot-nes--post-command))
          (expect copilot-nes--move-count :to-equal 1))))

    (it "does not increment move count when point stays put"
      (with-temp-buffer
        (insert "hello\n")
        (goto-char (point-min))
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          ;; Simulate a command that does not move point (e.g. scroll)
          (let ((this-command 'scroll-up-command))
            (copilot-nes--post-command))
          (expect copilot-nes--move-count :to-equal 0))))

    (it "auto-dismisses after enough cursor movements"
      (with-temp-buffer
        (insert "hello\nworld\nfoo\n")
        (goto-char (point-min))
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil))
              (copilot-nes-auto-dismiss-move-count 2))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit)
          (let ((this-command 'next-line))
            (forward-line 1)
            (copilot-nes--post-command)
            (forward-line 1)
            (copilot-nes--post-command))
          (expect copilot-nes--edit :to-equal nil))))

    (it "does not schedule a request on plain cursor movement"
      (with-temp-buffer
        (insert "hello\nworld\n")
        (goto-char (point-min))
        (spy-on 'copilot-nes--schedule-request)
        (let ((this-command 'next-line))
          (forward-line 1)
          (copilot-nes--post-command))
        (expect 'copilot-nes--schedule-request :not :to-have-been-called))))

  (describe "copilot-nes--on-change"
    (it "schedules a request after a buffer change"
      (with-temp-buffer
        (spy-on 'track-changes-fetch)
        (spy-on 'copilot-nes--schedule-request)
        (copilot-nes--on-change 'id)
        (expect 'copilot-nes--schedule-request :to-have-been-called)))

    (it "clears a stale suggestion before scheduling a fresh request"
      (with-temp-buffer
        (insert "hello\nworld\n")
        (goto-char (point-min))
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil)))
          (spy-on 'copilot--notify)
          (spy-on 'track-changes-fetch)
          (spy-on 'copilot-nes--schedule-request)
          (copilot-nes--display edit)
          (expect copilot-nes--edit :to-be-truthy)
          ;; Any edit (e.g. accepting an inline completion) shifts the overlay
          ;; out of place, so it should be dropped and a fresh request made.
          (copilot-nes--on-change 'id)
          (expect copilot-nes--edit :to-equal nil)
          (expect copilot-nes--overlays :to-equal nil)
          (expect 'copilot-nes--schedule-request :to-have-been-called)))))

  ;;
  ;; Timer management
  ;;

  (describe "copilot-nes--cancel-timer"
    (it "cancels an active timer"
      (with-temp-buffer
        (setq copilot-nes--timer (run-with-idle-timer 10 nil #'ignore))
        (copilot-nes--cancel-timer)
        (expect copilot-nes--timer :to-equal nil)))

    (it "handles nil timer gracefully"
      (with-temp-buffer
        (setq copilot-nes--timer nil)
        (copilot-nes--cancel-timer)
        (expect copilot-nes--timer :to-equal nil))))

  ;;
  ;; Minor mode
  ;;

  (describe "copilot-nes-mode"
    (before-each
      (spy-on 'copilot-nes--check-server-version))

    (it "can be enabled and disabled"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (expect copilot-nes-mode :to-be-truthy)
        (copilot-nes-mode -1)
        (expect copilot-nes-mode :not :to-be-truthy)))

    (it "sets up post-command-hook when enabled"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (expect (memq #'copilot-nes--post-command post-command-hook) :to-be-truthy)
        (copilot-nes-mode -1)))

    (it "removes post-command-hook when disabled"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (copilot-nes-mode -1)
        (expect (memq #'copilot-nes--post-command post-command-hook)
                :not :to-be-truthy)))

    (it "registers a track-changes tracker when enabled"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (expect copilot-nes--track-changes-id :to-be-truthy)
        (copilot-nes-mode -1)))

    (it "unregisters the track-changes tracker when disabled"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (copilot-nes-mode -1)
        (expect copilot-nes--track-changes-id :to-equal nil)))

    (it "gives a cloned indirect buffer its own trackers"
      (assume (>= emacs-major-version 29)
              "`make-indirect-buffer' runs `clone-indirect-buffer-hook' since Emacs 29")
      (with-temp-buffer
        (spy-on 'copilot--on-doc-focus)
        (spy-on 'copilot--on-doc-close)
        (copilot-mode 1)
        (copilot-nes-mode 1)
        (let ((base-ids (list copilot--track-changes-id
                              copilot-nes--track-changes-id))
              (clone (make-indirect-buffer (current-buffer)
                                           (generate-new-buffer-name "clone")
                                           t)))
          (unwind-protect
              (with-current-buffer clone
                (expect copilot--track-changes-id :to-be-truthy)
                (expect copilot-nes--track-changes-id :to-be-truthy)
                (expect (memq copilot--track-changes-id base-ids)
                        :not :to-be-truthy)
                (expect (memq copilot-nes--track-changes-id base-ids)
                        :not :to-be-truthy))
            (kill-buffer clone))
          (expect (list copilot--track-changes-id
                        copilot-nes--track-changes-id)
                  :to-equal base-ids))
        (copilot-nes-mode -1)
        (copilot-mode -1)))

    (it "clears state when disabled"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes-mode 1)
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit))
        (copilot-nes-mode -1)
        (expect copilot-nes--edit :to-equal nil)
        (expect copilot-nes--overlays :to-equal nil)))

    (it "starts recording edits on a server that is already running"
      (spy-on 'copilot-nes--start-recording)
      (with-temp-buffer
        (copilot-nes-mode 1)
        (expect 'copilot-nes--start-recording :to-have-been-called)
        (copilot-nes-mode -1)))

    (it "checks server version on activation"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (expect 'copilot-nes--check-server-version :to-have-been-called)
        (copilot-nes-mode -1))))

  ;;
  ;; copilot-mode dependency warning
  ;;

  (describe "copilot-nes--warn-without-copilot-mode"
    (it "warns when copilot-nes-mode is on but copilot-mode is off"
      (with-temp-buffer
        (setq-local copilot-nes-mode t)
        (spy-on 'message)
        (copilot-nes--warn-without-copilot-mode (current-buffer))
        (expect 'message :to-have-been-called)))

    (it "is silent when copilot-mode is also on"
      (with-temp-buffer
        (setq-local copilot-nes-mode t)
        (setq-local copilot-mode t)
        (spy-on 'message)
        (copilot-nes--warn-without-copilot-mode (current-buffer))
        (expect 'message :not :to-have-been-called)))

    (it "is silent when the buffer is dead"
      (let ((buf (generate-new-buffer "nes-dead")))
        (kill-buffer buf)
        (spy-on 'message)
        (copilot-nes--warn-without-copilot-mode buf)
        (expect 'message :not :to-have-been-called))))

  ;;
  ;; Distance check
  ;;

  (describe "copilot-nes--too-far-p"
    (it "returns nil when no edit is pending"
      (with-temp-buffer
        (setq copilot-nes--edit nil)
        (expect (copilot-nes--too-far-p) :not :to-be-truthy)))

    (it "returns nil when point is near the edit"
      (with-temp-buffer
        (insert "hello\nworld\n")
        (goto-char (point-min))
        (setq copilot-nes--edit
              (list :range (list :start (list :line 1 :character 0)
                                  :end (list :line 1 :character 5))))
        (let ((copilot-nes-auto-dismiss-distance 40))
          (expect (copilot-nes--too-far-p) :not :to-be-truthy))))

    (it "returns t when point is far from the edit"
      (with-temp-buffer
        (dotimes (_ 50) (insert "line\n"))
        (goto-char (point-max))
        (setq copilot-nes--edit
              (list :range (list :start (list :line 0 :character 0)
                                  :end (list :line 0 :character 4))))
        (let ((copilot-nes-auto-dismiss-distance 40))
          (expect (copilot-nes--too-far-p) :to-be-truthy))))

    (it "returns nil anywhere inside a long edit"
      (with-temp-buffer
        (dotimes (_ 100) (insert "line\n"))
        (goto-char (point-min))
        (forward-line 60)
        (setq copilot-nes--edit
              (list :range (list :start (list :line 0 :character 0)
                                 :end (list :line 90 :character 4))))
        (let ((copilot-nes-auto-dismiss-distance 40))
          (expect (copilot-nes--too-far-p) :not :to-be-truthy))))

    (it "counts the distance below an edit from its last line"
      (with-temp-buffer
        (dotimes (_ 100) (insert "line\n"))
        (goto-char (point-min))
        (forward-line 45)
        (setq copilot-nes--edit
              (list :range (list :start (list :line 0 :character 0)
                                 :end (list :line 10 :character 4))))
        (let ((copilot-nes-auto-dismiss-distance 40))
          (expect (copilot-nes--too-far-p) :not :to-be-truthy)
          (forward-line 10)
          (expect (copilot-nes--too-far-p) :to-be-truthy)))))

  ;;
  ;; Response handler
  ;;

  (describe "copilot-nes--handle-response"
    (it "rejects a response with mismatched version"
      (with-temp-buffer
        (insert "hello world\n")
        (spy-on 'copilot-nes--display)
        (let* ((edit (list :text "planet"
                           :range (list :start (list :line 0 :character 6)
                                        :end (list :line 0 :character 11))
                           :textDocument (list :uri "file:///test.el" :version 5)))
               (response (list :edits (vector edit))))
          (copilot-nes--handle-response response "file:///test.el" 3)
          (expect 'copilot-nes--display :not :to-have-been-called))))

    (it "rejects a response with mismatched URI"
      (with-temp-buffer
        (insert "hello world\n")
        (spy-on 'copilot-nes--display)
        (let* ((edit (list :text "planet"
                           :range (list :start (list :line 0 :character 6)
                                        :end (list :line 0 :character 11))
                           :textDocument (list :uri "file:///other.el" :version 5)))
               (response (list :edits (vector edit))))
          (copilot-nes--handle-response response "file:///test.el" 5)
          (expect 'copilot-nes--display :not :to-have-been-called))))

    (it "accepts a response with matching version and URI"
      (with-temp-buffer
        (setq-local copilot--doc-version 5)
        (insert "hello world\n")
        (spy-on 'copilot-nes--display)
        (let* ((edit (list :text "planet"
                           :range (list :start (list :line 0 :character 6)
                                        :end (list :line 0 :character 11))
                           :textDocument (list :uri "file:///test.el" :version 5)))
               (response (list :edits (vector edit))))
          (copilot-nes--handle-response response "file:///test.el" 5)
          (expect 'copilot-nes--display :to-have-been-called))))

    (it "rejects a response for a version the buffer has moved past"
      (with-temp-buffer
        (setq-local copilot--doc-version 6)
        (insert "hello world\n")
        (spy-on 'copilot-nes--display)
        (let* ((edit (list :text "planet"
                           :range (list :start (list :line 0 :character 6)
                                        :end (list :line 0 :character 11))
                           :textDocument (list :uri "file:///test.el" :version 5)))
               (response (list :edits (vector edit))))
          ;; Sent at version 5, but the text changed while it was in flight.
          (copilot-nes--handle-response response "file:///test.el" 5)
          (expect 'copilot-nes--display :not :to-have-been-called))))

    (it "handles empty edits array"
      (with-temp-buffer
        (spy-on 'copilot-nes--display)
        (copilot-nes--handle-response (list :edits []) "file:///test.el" 1)
        (expect 'copilot-nes--display :not :to-have-been-called)))

    (it "handles nil edits"
      (with-temp-buffer
        (spy-on 'copilot-nes--display)
        (copilot-nes--handle-response (list :edits nil) "file:///test.el" 1)
        (expect 'copilot-nes--display :not :to-have-been-called))))

  ;;
  ;; Request
  ;;

  (describe "copilot-nes--request"
    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1 :and-return-value '(1)))

    (it "opens the document before asking about it"
      (with-temp-buffer
        (insert "hello\n")
        (setq-local copilot-mode t)
        (let ((copilot--opened-buffers nil)
              (copilot--connection t))
          (copilot-nes--request)
          (expect (mapcar (lambda (call) (nth 1 call))
                          (spy-calls-all-args 'jsonrpc-notify))
                  :to-contain 'textDocument/didOpen)
          (expect (memq (current-buffer) copilot--opened-buffers)
                  :to-be-truthy))))

    (it "records a failed request in the server log, not the echo area"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes--request)
        (let ((error-fn (plist-get (nthcdr 3 (spy-calls-args-for
                                              'jsonrpc--async-request-1 0))
                                   :error-fn)))
          (spy-on 'message)
          (funcall error-fn '(:code -32601 :message "Unhandled method"))
          (expect 'message :not :to-have-been-called)
          (expect (with-current-buffer "*copilot-language-server-log*"
                    (buffer-string))
                  :to-match "copilotInlineEdit failed.*Unhandled method")
          (kill-buffer "*copilot-language-server-log*"))))

    (it "forgets a request once it's answered, leaving nothing to cancel"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes--request)
        (expect copilot-nes--request-id :to-equal 1)
        (funcall (plist-get (nthcdr 3 (spy-calls-args-for
                                       'jsonrpc--async-request-1 0))
                            :success-fn)
                 '(:edits []))
        (expect copilot-nes--request-id :to-be nil)))

    (it "forgets a failed request in the buffer that made it"
      (let ((buffer (generate-new-buffer " *nes-request*")))
        (unwind-protect
            (progn
              (with-current-buffer buffer
                (insert "hello\n")
                (copilot-nes--request))
              ;; jsonrpc runs the error callback in a buffer of its own.
              (with-temp-buffer
                (funcall (plist-get (nthcdr 3 (spy-calls-args-for
                                               'jsonrpc--async-request-1 0))
                                    :error-fn)
                         '(:code -32800 :message "Request canceled")))
              (expect (buffer-local-value 'copilot-nes--request-id buffer)
                      :to-be nil))
          (kill-buffer buffer))))

    (it "records a timeout in the server log, not the echo area"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes--request)
        (let ((timeout-fn (plist-get (nthcdr 3 (spy-calls-args-for
                                                'jsonrpc--async-request-1 0))
                                     :timeout-fn)))
          (spy-on 'message)
          (funcall timeout-fn)
          (expect 'message :not :to-have-been-called)
          (expect (with-current-buffer "*copilot-language-server-log*"
                    (buffer-string))
                  :to-match "timed out")
          (kill-buffer "*copilot-language-server-log*"))))

    (it "drops a response for text that changed while it was in flight"
      (with-temp-buffer
        (setq-local copilot--doc-version 5)
        (insert "foo bar\nbaz qux\n")
        (goto-char (point-min))
        (copilot-nes--request)
        (let ((success-fn (plist-get (nthcdr 3 (spy-calls-args-for
                                                'jsonrpc--async-request-1 0))
                                     :success-fn)))
          (insert "XX")
          (setq-local copilot--doc-version 6)
          (copilot-nes--request)
          ;; The first response, computed for version 5, arrives last.
          (funcall success-fn
                   (list :edits
                         (vector (list :text "BAR"
                                       :range (list :start (list :line 0 :character 4)
                                                    :end (list :line 0 :character 7))
                                       :textDocument (list :uri (copilot--get-uri)
                                                           :version 5)))))
          (expect copilot-nes--edit :to-be nil)
          (expect copilot-nes--overlays :to-be nil))))

    (it "cancels the request in flight when it sends a new one"
      (with-temp-buffer
        (copilot-nes--request)
        (expect 'jsonrpc-notify :not :to-have-been-called)
        (copilot-nes--request)
        (expect 'jsonrpc-notify :to-have-been-called-with
                copilot--connection '$/cancelRequest '(:id 1))))

    (it "doesn't log the failure of a request it cancelled"
      (with-temp-buffer
        (copilot-nes--request)
        (let ((error-fn (plist-get (nthcdr 3 (spy-calls-args-for
                                              'jsonrpc--async-request-1 0))
                                   :error-fn)))
          (when (get-buffer "*copilot-language-server-log*")
            (kill-buffer "*copilot-language-server-log*"))
          (funcall error-fn '(:code -32800 :message "Request cancelled"))
          (expect (get-buffer "*copilot-language-server-log*") :to-be nil))))

    (it "drops a response that arrives after the mode is turned off"
      (spy-on 'copilot-nes--check-server-version)
      (with-temp-buffer
        (insert "hello world\n")
        (copilot-nes-mode 1)
        (copilot-nes--request)
        (let ((success-fn (plist-get (nthcdr 3 (spy-calls-args-for
                                                'jsonrpc--async-request-1 0))
                                     :success-fn)))
          (copilot-nes-mode -1)
          (funcall success-fn
                   (list :edits
                         (vector (list :text "planet"
                                       :range (list :start (list :line 0 :character 6)
                                                    :end (list :line 0 :character 11))
                                       :textDocument (list :uri (copilot--get-uri)
                                                           :version copilot--doc-version)))))
          ;; With the mode off nothing would ever clear it, and it would
          ;; keep suppressing copilot-mode completions.
          (expect copilot-nes--edit :to-be nil)
          (expect copilot-nes--overlays :to-be nil))))

    (it "cancels the request in flight when the mode is turned off"
      (spy-on 'copilot-nes--check-server-version)
      (with-temp-buffer
        (copilot-nes-mode 1)
        (copilot-nes--request)
        (copilot-nes-mode -1)
        (expect 'jsonrpc-notify :to-have-been-called-with
                copilot--connection '$/cancelRequest '(:id 1)))))

  ;;
  ;; Recording edits from the start
  ;;

  (describe "copilot-nes--start-recording"
    ;; The server records the edits NES predicts from only after its
    ;; first NES request, which left the first edit unrecorded.
    (before-each
      (setq copilot--connection 'conn
            copilot-nes--recording-connection nil)
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc--async-request-1 :and-return-value '(1)))

    (after-each
      (setq copilot--connection nil
            copilot-nes--recording-connection nil))

    (it "asks a new server about a document no buffer has"
      (copilot-nes--start-recording)
      (let ((args (spy-calls-args-for 'jsonrpc--async-request-1 0)))
        (expect (nth 1 args) :to-equal 'textDocument/copilotInlineEdit)
        (expect (plist-get (plist-get (nth 2 args) :textDocument) :uri)
                :to-equal copilot-nes--start-recording-uri)))

    (it "asks each server only once"
      (copilot-nes--start-recording)
      (copilot-nes--start-recording)
      (expect (spy-calls-count 'jsonrpc--async-request-1) :to-equal 1))

    (it "asks again once a new server replaces it"
      (setq copilot-nes--recording-connection 'conn
            copilot--connection 'new-conn)
      (copilot-nes--start-recording)
      (expect (spy-calls-count 'jsonrpc--async-request-1) :to-equal 1))

    (it "records a failed request in the server log"
      (spy-on 'copilot-nes--log)
      (copilot-nes--start-recording)
      (funcall (plist-get (nthcdr 3 (spy-calls-args-for
                                     'jsonrpc--async-request-1 0))
                          :error-fn)
               '(:code -32603 :message "boom"))
      (expect 'copilot-nes--log :to-have-been-called))

    (it "does nothing without a running server"
      (spy-on 'copilot--connection-alivep :and-return-value nil)
      (copilot-nes--start-recording)
      (expect 'jsonrpc--async-request-1 :not :to-have-been-called)))

  (describe "copilot-nes--on-server-start"
    (before-each
      (spy-on 'copilot-nes--start-recording))

    (it "starts recording on a new server when a buffer uses NES"
      (with-temp-buffer
        (setq-local copilot-nes-mode t)
        (with-temp-buffer
          (copilot-nes--on-server-start)))
      (expect 'copilot-nes--start-recording :to-have-been-called))

    (it "leaves a server alone when no buffer uses NES"
      (copilot-nes--on-server-start)
      (expect 'copilot-nes--start-recording :not :to-have-been-called)))

  ;;
  ;; Server version check
  ;;

  (describe "copilot-nes--check-server-version"
    (before-each
      (setq copilot-nes--server-version-warned nil))

    (after-each
      (setq copilot-nes--server-version-warned nil))

    (it "warns when server version is too old"
      (spy-on 'copilot-installed-version :and-return-value "1.400.0")
      (spy-on 'display-warning)
      (copilot-nes--check-server-version)
      (expect 'display-warning :to-have-been-called))

    (it "warns about an old server only once, not in every buffer"
      (spy-on 'copilot-installed-version :and-return-value "1.400.0")
      (spy-on 'display-warning)
      (copilot-nes--check-server-version)
      (copilot-nes--check-server-version)
      (expect 'display-warning :to-have-been-called-times 1))

    (it "is silent when server version is sufficient"
      (spy-on 'copilot-installed-version :and-return-value "1.434.0")
      (spy-on 'display-warning)
      (copilot-nes--check-server-version)
      (expect 'display-warning :not :to-have-been-called))

    (it "is silent when server version is newer"
      (spy-on 'copilot-installed-version :and-return-value "1.500.0")
      (spy-on 'display-warning)
      (copilot-nes--check-server-version)
      (expect 'display-warning :not :to-have-been-called))

    (it "is silent when version is nil (undetermined)"
      (spy-on 'copilot-installed-version :and-return-value nil)
      (spy-on 'display-warning)
      (copilot-nes--check-server-version)
      (expect 'display-warning :not :to-have-been-called)))

  ;;
  ;; What became of a suggestion
  ;;

  (describe "reporting what became of a suggestion"
    :var ((copilot--connection t))

    (before-each
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc-notify)
      (spy-on 'jsonrpc--async-request-1 :and-return-value '(1)))

    (it "reports an accepted one with the NES command, as a request"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (forward-char 6)
        (copilot-nes-accept)
        (expect (buffer-substring (point-min) (line-end-position))
                :to-equal "hello planet")
        ;; The command the server attaches is the one for inline
        ;; completions, which doesn't find a next edit suggestion.  And
        ;; the server drops `workspace/executeCommand' as a notification.
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didAcceptNextEditSuggestionItem"
                             ["id1"])))
        (expect (mapcar #'cadr (spy-calls-all-args 'jsonrpc-notify))
                :to-equal '(textDocument/didShowInlineEdit))))

    (it "doesn't start a server to report an accepted one"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        ;; The server dies while the suggestion is showing.
        (spy-on 'copilot--connection-alivep :and-return-value nil)
        (spy-on 'copilot--ensure-server)
        (copilot-nes-accept)
        (expect (buffer-substring (point-min) (line-end-position))
                :to-equal "hello planet")
        (expect 'copilot--ensure-server :not :to-have-been-called)
        (expect (copilot-nes-test--reports) :to-be nil)))

    (it "reports nothing for a suggestion without a command"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes--display (copilot-nes-test--line-edit 0 "howdy"))
        (copilot-nes-accept)
        (expect (buffer-string) :to-equal "howdy\n")
        (expect 'jsonrpc-notify :not :to-have-been-called)
        (expect (copilot-nes-test--reports) :to-be nil)))

    (it "tells the server how the suggestion is shown"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (let ((args (spy-calls-args-for 'jsonrpc-notify 0)))
          (expect (nth 1 args) :to-be 'textDocument/didShowInlineEdit)
          (expect (plist-get (nth 2 args) :viewKind) :to-equal "inlineDiff"))))

    (it "reports one dismissed with `copilot-nes-dismiss' as rejected"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (copilot-nes-dismiss)
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didRejectNextEditSuggestionItem"
                             ["id1"])))))

    (it "reports one C-g dismisses as rejected"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (let ((this-command 'keyboard-quit))
          (copilot-nes--post-command))
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didRejectNextEditSuggestionItem"
                             ["id1"])))))

    (it "reports one point moves away from as ignored"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (let ((copilot-nes-auto-dismiss-distance 0)
              (this-command 'next-line))
          (forward-line 1)
          (copilot-nes--post-command))
        (expect copilot-nes--edit :to-be nil)
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didIgnoreNextEditSuggestionItem"
                             ["id1"])))))

    (it "reports one an edit leaves behind as ignored"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (spy-on 'track-changes-fetch)
        (spy-on 'copilot-nes--schedule-request)
        (copilot-nes--on-change 'tracker)
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didIgnoreNextEditSuggestionItem"
                             ["id1"])))))

    (it "reports one a newer suggestion replaces as ignored"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (copilot-nes--display (copilot-nes-test--line-edit 1 "first"))
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didIgnoreNextEditSuggestionItem"
                             ["id1"])))))

    (it "reports one left when the mode is turned off as ignored, not rejected"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (copilot-nes-mode -1)
        (expect (copilot-nes-test--reports)
                :to-equal '(("github.copilot.didIgnoreNextEditSuggestionItem"
                             ["id1"])))))

    (it "records a report the server can't take in the server log"
      (with-temp-buffer
        (copilot-nes-test--show-suggestion)
        (copilot-nes-dismiss)
        (spy-on 'copilot--server-log)
        (spy-on 'copilot--log)
        ;; An older server, without the command.
        (funcall (plist-get (nthcdr 3 (spy-calls-args-for
                                       'jsonrpc--async-request-1 0))
                            :error-fn)
                 '(:code -32601 :message "Unknown command"))
        (expect 'copilot--server-log :to-have-been-called)
        (expect 'copilot--log :not :to-have-been-called))))

  ;;
  ;; Narrowing
  ;;

  (describe "narrowed buffers"
    (before-each
      (spy-on 'copilot--notify))

    (it "converts a range counting lines from the start of the buffer"
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (copilot-nes-test--narrow-from-line 4)
        (let ((region (copilot-nes--range-to-region
                       (plist-get (copilot-nes-test--line-edit 6 "") :range))))
          (expect (buffer-substring-no-properties (car region) (cdr region))
                  :to-equal "line6"))))

    (it "requests at the position counted from the start of the buffer"
      (spy-on 'copilot--connection-alivep :and-return-value t)
      (spy-on 'jsonrpc--async-request-1 :and-return-value '(1))
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (copilot-nes-test--narrow-from-line 4)
        (forward-line 2)
        (copilot-nes--request)
        (expect (plist-get (nth 2 (spy-calls-args-for 'jsonrpc--async-request-1 0))
                           :position)
                :to-equal '(:line 6 :character 0))))

    (it "applies an edit to the line it names"
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (copilot-nes-test--narrow-from-line 4)
        (forward-line 2)
        (copilot-nes--display (copilot-nes-test--line-edit 6 "LINE6"))
        (copilot-nes-accept)
        (widen)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "line0\nline1\nline2\nline3\nline4\nline5\nLINE6\nline7\nline8\nline9\n")))

    (it "applies a suggestion shown before narrowing to the line it names"
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (goto-char (point-min))
        (copilot-nes--display (copilot-nes-test--line-edit 3 "LINE3"))
        (copilot-nes-test--narrow-from-line 2)
        (forward-line 1)
        (copilot-nes-accept)
        (widen)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "line0\nline1\nline2\nLINE3\nline4\nline5\nline6\nline7\nline8\nline9\n")))

    (it "ignores a suggestion outside the accessible region"
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (copilot-nes-test--narrow-from-line 4)
        (copilot-nes--display (copilot-nes-test--line-edit 1 "LINE1"))
        ;; It would be invisible, yet hold on to TAB.
        (expect copilot-nes--edit :to-be nil)
        (expect copilot-nes--overlays :to-be nil)))

    (it "drops rather than applies a suggestion narrowing has since hidden"
      (with-temp-buffer
        (copilot-nes-test--ten-lines)
        (goto-char (point-min))
        (copilot-nes--display (copilot-nes-test--line-edit 1 "LINE1"))
        (copilot-nes-test--narrow-from-line 4)
        (copilot-nes-accept)
        (expect copilot-nes--edit :to-be nil)
        (widen)
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal "line0\nline1\nline2\nline3\nline4\nline5\nline6\nline7\nline8\nline9\n")))

    (it "measures the distance to the edit from the start of the buffer"
      (with-temp-buffer
        (dotimes (i 60) (insert (format "line%d\n" i)))
        (copilot-nes-test--narrow-from-line 45)
        (forward-line 5)
        (setq copilot-nes--edit (copilot-nes-test--line-edit 48 "LINE48"))
        (let ((copilot-nes-auto-dismiss-distance 40))
          (expect (copilot-nes--too-far-p) :not :to-be-truthy)))))

  ;;
  ;; Mode coexistence
  ;;

  (describe "mode coexistence"
    (before-each
      (spy-on 'copilot-nes--check-server-version)
      (spy-on 'copilot--on-doc-focus))

    (it "copilot-nes-mode and copilot-mode can be enabled independently"
      (with-temp-buffer
        (copilot-nes-mode 1)
        (copilot-mode 1)
        (expect copilot-nes-mode :to-be-truthy)
        (expect copilot-mode :to-be-truthy)
        (copilot-mode -1)
        (expect copilot-nes-mode :to-be-truthy)
        (expect copilot-mode :not :to-be-truthy)
        (copilot-nes-mode -1)))

    (it "disabling copilot-mode does not affect copilot-nes-mode state"
      (with-temp-buffer
        (insert "hello\n")
        (copilot-nes-mode 1)
        (let ((edit (list :text "x"
                          :range (list :start (list :line 0 :character 0)
                                       :end (list :line 0 :character 1))
                          :command nil)))
          (spy-on 'copilot--notify)
          (copilot-nes--display edit))
        (copilot-mode 1)
        (copilot-mode -1)
        ;; NES state should be unaffected
        (expect copilot-nes-mode :to-be-truthy)
        (expect copilot-nes--edit :to-be-truthy)
        (copilot-nes-mode -1)))

    (it "disabling copilot-nes-mode does not affect copilot-mode"
      (with-temp-buffer
        (copilot-mode 1)
        (copilot-nes-mode 1)
        (copilot-nes-mode -1)
        (expect copilot-mode :to-be-truthy)
        (copilot-mode -1)))))

;;; copilot-nes-test.el ends here
