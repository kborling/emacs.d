;;; init-claude-packages.el --- Claude in Emacs: packages, keys, background -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded at startup by init.el, so it stays small: agent-shell and its
;; companions, configured to use the commands in init-claude-workflow.el,
;; init-claude.el and init-claude-print.el, which load on first use.

;;; Code:

;; agent-shell runs Claude Code over ACP using the `claude' login (Max).
;; Needs node: npm install -g @agentclientprotocol/claude-agent-acp

;; Before any use-package below: installing a :vc package compiles it,
;; which loads agent-shell and runs its :config mid-install.
(autoload 'kdb-claude-agent-shell-subdir "init-claude")
(dolist (fn '(kdb-claude--capture-permission kdb-claude--track-permissions kdb-claude--notify
              kdb-claude--start-with kdb-claude-spawn kdb-claude-message
              kdb-claude-show kdb-claude-run kdb-claude-output kdb-claude-cleanup
              kdb-claude--rename-keeps-tab kdb-claude--permission-message
              kdb-claude--link-copy-key kdb-claude--link-hint kdb-claude--link-context-menu
              kdb-claude-show-commit
              kdb-claude--mode-line-state kdb-claude--session-mode-line
              kdb-claude--permission-title
              kdb-claude--tag-client kdb-claude--render-markdown
              kdb-claude--track-artifacts kdb-claude--track-emacs-session
              kdb-claude--header-symbol-fonts kdb-claude--tab-name-waiting
              kdb-claude--redraw-tabs kdb-claude--tab-save kdb-claude--tab-restore
              kdb-claude--display-in-own-tab
              kdb-claude--close-session-window kdb-claude--trim-session kdb-claude--watch-agent
              kdb-claude--display-in-pane kdb-claude-reap-agents
              kdb-claude-check-stalls kdb-claude--keep-across-restart
              kdb-claude--open-relative-link))
  (autoload fn "init-claude-workflow"))
(dolist (spec '(("init-claude-workflow" kdb-claude kdb-claude-new
                 kdb-claude-send kdb-claude-answer kdb-claude-review
                 kdb-claude-watch-pr kdb-claude-schedule kdb-claude-run-block
                 kdb-claude-reply-to-org kdb-claude-usage kdb-claude-open-artifact
                 kdb-claude-copy-session-id kdb-claude-remote-control kdb-claude-queue-edit kdb-claude-processes kdb-claude-link-jump
                 kdb-claude-start-model kdb-claude-antigravity
                 kdb-claude-reveal-artifact kdb-reveal-in-file-manager kdb-claude-scratch kdb-claude-new-in-folder
                 kdb-claude-review-pr)
                ("init-claude-print" kdb-claude-print kdb-claude-print-from
                 kdb-claude-print-continue kdb-claude-print-new
                 kdb-claude-print-region kdb-claude-print-buffer)
                ("init-claude" kdb-claude-sync kdb-claude-sync-code-sessions
                 kdb-claude-search kdb-claude-import-export
                 kdb-claude-ask-archive kdb-claude-resume-archived kdb-claude-history kdb-claude-recent kdb-claude-transcript
                 kdb-claude-setup)))
  (dolist (fn (cdr spec))
    (autoload fn (car spec) nil t)))
;; agent-shell's queue commands, on the C-c l menu before any session runs.
(dolist (fn '(agent-shell-prompt-queue agent-shell-prompt-queue-remove agent-shell-prompt-queue-resume))
  (autoload fn "agent-shell" nil t))

(defun kdb-claude--left-to-right ()
  "Lay this session out left to right, so redisplay doesn't scan each
paragraph for its direction, which is costly in long sessions."
  (setq bidi-paragraph-direction 'left-to-right))

(defvar kdb-claude-agent-logs
  (expand-file-name "claude-agent-logs" temporary-file-directory)
  "Where the Claude agent adapter writes its log.")

;; agent-shell keeps the machine awake while an agent works, through Emacs
;; 31's system-sleep.  That has no back end in NEO Emacs (its window system
;; is neither ns nor w32, and it has no D-Bus): loading it only warns
;; "`system-sleep' could not be initialized" and nothing stays awake.  On
;; macOS, caffeinate does the same job: -i holds off idle sleep (the display
;; may still blank), -w ends it if Emacs dies mid-turn.
(defvar agent-shell-inhibit-system-sleep)

(defun kdb-claude--caffeinate (state)
  "Instead of `agent-shell--inhibit-sleep': keep the Mac awake for STATE's turn."
  (unless (process-live-p (map-elt state :sleep-token))
    (when agent-shell-inhibit-system-sleep
      (map-put! state :sleep-token
                (ignore-errors
                  (let ((process-connection-type nil))
                    (start-process "agent-shell caffeinate" nil "/usr/bin/caffeinate"
                                   "-i" "-w" (number-to-string (emacs-pid)))))))))

(defun kdb-claude--decaffeinate (state)
  "Instead of `agent-shell--uninhibit-sleep': let the Mac sleep again."
  (when-let* ((proc (map-elt state :sleep-token)))
    (when (processp proc)
      (delete-process proc))
    (map-put! state :sleep-token nil)))

(use-package agent-shell
  :ensure t
  :commands agent-shell-anthropic-start-claude-code
  :config
  ;; NEO Emacs measures text slowly; the graphical header measures its text
  ;; on every refresh, many times a second while a reply streams.
  (when kdb-neomacs-p
    (setq agent-shell-header-style 'text)
    (if (eq system-type 'darwin)
        (progn (advice-add 'agent-shell--inhibit-sleep :override #'kdb-claude--caffeinate)
               (advice-add 'agent-shell--uninhibit-sleep :override #'kdb-claude--decaffeinate))
      ;; Elsewhere there's nothing to stand in for it.
      (setq agent-shell-inhibit-system-sleep nil)))
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t)
        ;; M-x agent-shell asks which agent; C-c l starts Claude directly.
        agent-shell-preferred-agent-config nil
        ;; Claude decides what needs asking; C-c C-m switches mode
        ;; (e.g. bypass) per session.
        agent-shell-anthropic-default-session-mode-id "auto"
        ;; Code block labels: RET copies (built in), x runs the block (shell
        ;; blocks in the project's shell, others in org babel), e edits first.
        agent-shell-markdown-render-function #'kdb-claude--render-markdown
        ;; Files clicked in the chat (links, path:line, tool calls) open in
        ;; the pane beside it, not over it; a file already shown is reused.
        agent-shell-file-display-action '((display-buffer-reuse-window kdb-claude--display-in-pane))
        ;; Resume from the history list (C-c l h), not a picker on every start.
        agent-shell-session-strategy 'new
        ;; Each session in a tab of its own, named after it.
        agent-shell-display-action '((kdb-claude--display-in-own-tab display-buffer-same-window))
        ;; Keep conversation data out of projects and this repo: the private
        ;; archive already has every transcript, so agent-shell's copy is off.
        agent-shell-transcript-file-path-function nil
        ;; ...and don't offer to save one when a session is killed.
        shell-maker-prompt-before-killing-buffer nil
        agent-shell-dot-subdir-function #'kdb-claude-agent-shell-subdir
        shell-maker-root-path (kdb-claude-agent-shell-subdir "")
        ;; Queue permission requests so C-c ' can answer them from anywhere.
        agent-shell-permission-responder-function #'kdb-claude--capture-permission
        ;; The adapter logs to stderr unless given a log dir, and acp.el
        ;; reports any stderr as an error, which aborts agent-review.
        agent-shell-anthropic-claude-environment
        (agent-shell-make-environment-variables
         "CLAUDE_AGENT_LOGS" kdb-claude-agent-logs))
  ;; The default, ImageMagick's import, is often missing on Linux; maim
  ;; (-s: drag a region) where installed.  macOS/Windows keep the default.
  (when (and (eq system-type 'gnu/linux) (executable-find "maim"))
    (setq agent-shell-screenshot-command '("maim" "-s")))
  (add-hook 'agent-shell-mode-hook #'kdb-claude--track-permissions)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--track-artifacts)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--track-emacs-session)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--close-session-window)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--session-mode-line)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--trim-session)
  (add-hook 'agent-shell-mode-hook #'kdb-claude--left-to-right)
  ;; An agent that dies between turns says so, instead of the session just stopping.
  (advice-add 'acp--start-client :after #'kdb-claude--watch-agent)
  ;; A reload keeps the session's id, provider, tab and what it opened.
  (advice-add 'agent-shell-restart :around #'kdb-claude--keep-across-restart)
  ;; Links to relative or %-encoded paths open as files, not in the browser.
  (advice-add 'agent-shell-markdown--open-link :before-until #'kdb-claude--open-relative-link)
  (advice-add 'rename-buffer :around #'kdb-claude--rename-keeps-tab)
  (advice-add 'agent-shell--permission-title :around #'kdb-claude--permission-title)
  ;; Every link: w copies its address, and its hint says so.
  (with-eval-after-load 'agent-shell-markdown
    (advice-add 'agent-shell-markdown--apply-link-properties :after #'kdb-claude--link-copy-key)
    (advice-add 'agent-shell-markdown--action-hint :around #'kdb-claude--link-hint))
  ;; A commit hash in a reply opens its diff.
  (with-eval-after-load 'browse-url
    (add-to-list 'browse-url-handlers '("\\`commit:" . kdb-claude-show-commit)))
  (when (eq system-type 'windows-nt)
    (advice-add 'agent-shell--make-header-model :filter-return #'kdb-claude--header-symbol-fonts))
  ;; Each session knows its id (KDB_CLAUDE_SESSION) for kdb-claude-message.
  (advice-add 'agent-shell-anthropic-make-claude-client :around #'kdb-claude--tag-client))

;; Second-opinion review of uncommitted changes; send findings back with S.
(use-package agent-review
  :vc (:url "https://github.com/nineluj/agent-review" :rev :newest)
  :commands agent-review)

;; Antigravity (C-c l G): Gemini 4 Neon, Google's deepest reasoner and
;; cheaper per token than Opus 5.5 ($3/$15 vs $4/$20 per million, Dec 2026),
;; at high thinking.  Model first: the thinking levels on offer depend on it.
;; C-c C-v / C-c C-m change either per session.
(defvar kdb-claude-antigravity-models nil
  "Models Antigravity sessions have offered, as (ID . NAME), for C-c l G.
agy names them only once a session runs; kept across restarts.")
(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'kdb-claude-antigravity-models))
(with-eval-after-load 'agent-shell-antigravity
  (setq agent-shell-antigravity-default-config-options
        '(("model" . "gemini-4-neon")
          ("thought_level" . "high"))))

(use-package agent-shell-attention
  :vc (:url "https://github.com/ultronozm/agent-shell-attention.el" :rev :newest)
  :after agent-shell
  :demand t
  :config
  (setq agent-shell-attention-notify-function #'kdb-claude--notify)
  ;; A marker on each tab with a session waiting for you.
  (add-to-list 'tab-bar-tab-name-format-functions #'kdb-claude--tab-name-waiting t)
  (advice-add 'agent-shell-attention--update-indicator :after #'kdb-claude--redraw-tabs)
  (advice-add 'agent-shell-attention--message :around #'kdb-claude--permission-message)
  (agent-shell-attention-mode 1))

(global-set-key (kbd "C-c l") #'kdb-claude)
(global-set-key (kbd "C-c '") #'kdb-claude-answer)
;; Org and Markdown have their own C-c ': answer a waiting session first.
(defun kdb-claude-answer-or-org-edit ()
  "Answer a Claude session waiting on you, else `org-edit-special'."
  (interactive)
  (if (bound-and-true-p kdb-claude--permissions)
      (kdb-claude-answer)
    (call-interactively #'org-edit-special)))
(defun kdb-claude-answer-or-markdown-edit ()
  "Answer a Claude session waiting on you, else `markdown-edit-code-block'."
  (interactive)
  (if (bound-and-true-p kdb-claude--permissions)
      (kdb-claude-answer)
    (call-interactively #'markdown-edit-code-block)))
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c '") #'kdb-claude-answer-or-org-edit))
(with-eval-after-load 'markdown-mode
  (define-key markdown-mode-map (kbd "C-c '") #'kdb-claude-answer-or-markdown-edit))
;; A bookmarked print session opens before its module has loaded.
(autoload 'kdb-claude-print--bookmark-jump "init-claude-print")

;; Session transcripts stay out of recent files (and so out of var/recentf).
;; By name: on Windows here `file-in-directory-p' takes a parent of the
;; archive, such as ~/ opened in Dired, to be inside it.
(with-eval-after-load 'recentf
  (add-to-list 'recentf-exclude
               (lambda (f)
                 (string-prefix-p (file-name-as-directory
                                   (expand-file-name (or (bound-and-true-p kdb-claude-archive-dir)
                                                         "~/.claude-archive")))
                                  (expand-file-name f)
                                  (memq system-type '(windows-nt cygwin darwin))))))

;; Keep the archive current so search/ask/resume see recent sessions.
;; The conversion runs in a background Emacs, so idle time never freezes.
;; A defvar, so loading this file again doesn't add a second timer.
;; Agents no session owns any more (300-450 MB each) are stopped when idle.
(defvar kdb-claude--reap-timer
  (run-with-idle-timer 60 t (lambda () (when (featurep 'init-claude-workflow)
                                         (kdb-claude-reap-agents)))))
;; A session whose agent has gone quiet mid-turn says so (acp has no timeout).
(defvar kdb-claude--stall-timer
  (run-with-timer 60 60 (lambda () (when (featurep 'init-claude-workflow)
                                     (kdb-claude-check-stalls)))))

(defvar kdb-claude--archive-timer
  (run-with-idle-timer 300 t (lambda ()
                               (require 'init-claude)
                               (when (kdb-claude--archive-repo-p)
                                 (with-demoted-errors "Claude archive sync: %S"
                                   (kdb-claude-sync-code-sessions-async))))))

;; Code blocks run from Claude's replies (C-c l x), and babel's errors.
(add-to-list 'display-buffer-alist
             '("\\*\\(claude blocks\\|claude \\(bash\\|pwsh\\): .*\\|Org-Babel Error Output\\)\\*"
               (display-buffer-in-side-window)
               (side . bottom)
               (window-height . 0.3)
               (slot . 0)))

;; Claude sessions come back with their tabs after a restart.
(with-eval-after-load 'tabspaces
  (tabspaces-register-buffer-kind 'claude #'kdb-claude--tab-save #'kdb-claude--tab-restore))

(provide 'init-claude-packages)
;;; init-claude-packages.el ends here
