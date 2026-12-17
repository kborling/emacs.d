;;; init-claude.el --- Claude session management -*- lexical-binding: t; -*-

;;; Commentary:

;; Centralized Claude session log management.
;; Syncs Claude Code sessions and Desktop exports
;; into a private git repository for backup and search.
;;
;; Set `kdb-claude-archive-dir' in personal.el to the repo path.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'ring)
(declare-function org-escape-code-in-string "org-src")

(defcustom kdb-claude-archive-dir "~/.claude-archive"
  "Path to the private git repo for Claude session archives."
  :type 'directory
  :group 'claude)

(defvar kdb-claude-prompt-history nil
  "Minibuffer history for what you type to Claude; never saved to disk.")
(defvar savehist-ignored-variables)
(with-eval-after-load 'savehist
  (add-to-list 'savehist-ignored-variables 'kdb-claude-prompt-history))

(defun kdb-claude--read (prompt)
  "Read a string with PROMPT, keeping it out of saved minibuffer history."
  (read-string prompt nil 'kdb-claude-prompt-history))

(defcustom kdb-claude-export-directory nil
  "Path to extracted Claude Desktop data export directory."
  :type '(choice (const nil) directory)
  :group 'claude)

(defun kdb-claude--archive-repo-p ()
  "Return non-nil if the archive directory is already a git repo."
  (file-directory-p (expand-file-name ".git" kdb-claude-archive-dir)))

(defun kdb-claude--ensure-archive ()
  "Ensure the archive directory exists and is a git repo."
  (unless kdb-claude-archive-dir
    (user-error "Set kdb-claude-archive-dir in personal.el"))
  (let ((dir (expand-file-name kdb-claude-archive-dir)))
    (unless (kdb-claude--archive-repo-p)
      (make-directory dir t)
      (let ((default-directory dir))
        (call-process "git" nil nil nil "init")
        (with-temp-file (expand-file-name ".gitignore" dir)
          (insert "# Keep everything but half-written files\n*.tmp\n"))
        (call-process "git" nil nil nil "add" ".")
        (call-process "git" nil nil nil "commit" "-m" "Init claude archive")))
    dir))

;;; ============================================================
;;; Claude Code Session Sync
;;; ============================================================

(defun kdb-claude--config-dir ()
  "Return Claude Code's config directory.
Windows Emacs often sets HOME to AppData, but Claude uses USERPROFILE."
  (or (getenv "CLAUDE_CONFIG_DIR")
      (expand-file-name ".claude" (or (getenv "USERPROFILE") "~"))))

(defun kdb-claude--projects-dir ()
  "Return Claude Code's session directory."
  (expand-file-name "projects" (kdb-claude--config-dir)))

(defvar kdb-claude--max-path (and (eq system-type 'windows-nt) 259)
  "Longest file name Emacs can open, or nil for no limit.
Windows Emacs is limited to MAX_PATH; Claude Code isn't.")

(defun kdb-claude--path-too-long-p (file)
  "Non-nil if Emacs can't open FILE because its name is too long."
  (and kdb-claude--max-path (> (length (expand-file-name file)) kdb-claude--max-path)))

(defun kdb-claude--copy-long-files (files dir)
  "Copy FILES, too long for Emacs to open, into DIR.
Return (FILE . COPY) for each one copied; copies keep their mtime.
One PowerShell copies them all, since .NET opens \\\\?\\ paths.  Names
are passed base64-encoded, so the script is ASCII whatever the console
code page."
  (let ((pairs (seq-map-indexed
                (lambda (f i)
                  (let ((sub (expand-file-name (number-to-string i) dir)))
                    (make-directory sub)
                    (cons f (expand-file-name (file-name-nondirectory f) sub))))
                files))
        (b64 (lambda (s) (base64-encode-string (encode-coding-string s 'utf-8) t))))
    (when pairs
      (with-temp-buffer
        (insert "function d($s) { [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($s)) }\n")
        (dolist (p pairs)
          (insert (format "try { [IO.File]::Copy((d '%s'), (d '%s'), $true) } catch {}\n"
                          (funcall b64 (concat "\\\\?\\" (subst-char-in-string
                                                        ?/ ?\\ (expand-file-name (car p)))))
                          (funcall b64 (cdr p)))))
        (ignore-errors
          (call-process-region (point-min) (point-max) "powershell" nil nil nil
                               "-NoProfile" "-NonInteractive" "-Command" "-"))))
    (seq-filter (lambda (p) (file-exists-p (cdr p))) pairs)))

(declare-function org-overview "org")
(declare-function org-back-to-heading "org")
(declare-function org-fold-show-entry "org-fold")

(defun kdb-claude--session-jsonl (id)
  "Claude Code's transcript of session ID, or nil.
It is always right under a project folder: deeper ones are subagents'."
  (let ((dir (kdb-claude--projects-dir)))
    (and (file-directory-p dir)
         (seq-some (lambda (proj)
                     (let ((f (expand-file-name (concat id ".jsonl") proj)))
                       (and (file-exists-p f) f)))
                   (directory-files dir t "\\`[^.]")))))

;;;###autoload
(defun kdb-claude-transcript ()
  "Show this session's whole conversation so far beside it, as org.
Everything, from before a resume too, folded by message: TAB opens one,
and the archive keeps the copy."
  (interactive)
  (let* ((id (or (and (derived-mode-p 'agent-shell-mode) (agent-shell-session-id))
                 (user-error "Run this in a Claude session")))
         (jsonl (or (kdb-claude--session-jsonl id) (user-error "Nothing said yet")))
         (org (kdb-claude--archive-file
               (expand-file-name "code-sessions/" (kdb-claude--ensure-archive))
               (file-name-nondirectory (directory-file-name (file-name-directory jsonl)))
               id))
         (tmp (and (kdb-claude--path-too-long-p jsonl) (make-temp-file "claude-long" t))))
    (make-directory (file-name-directory org) t)
    (unwind-protect
        (kdb-claude--jsonl-to-org
         (if tmp
             (or (cdar (kdb-claude--copy-long-files (list jsonl) tmp))
                 (user-error "Can't read %s: path too long, and copying it failed" jsonl))
           jsonl)
         org jsonl t)
      (when tmp (delete-directory tmp t)))
    (let ((buf (find-file-noselect org t)))
      (with-current-buffer buf
        (revert-buffer t t t)
        (read-only-mode 1)
        (org-overview)
        (goto-char (point-max))
        (ignore-errors (org-back-to-heading) (org-fold-show-entry)))
      (pop-to-buffer buf '((display-buffer-reuse-window display-buffer-in-direction)
                           (direction . right))))))

(defun kdb-claude--archive-file (dest project-name session-id)
  "Org file for SESSION-ID of PROJECT-NAME under DEST, short enough to open.
A long project name is cut down and given a hash, so it stays unique.
Windows also limits directories to 12 characters below files."
  (let ((file (expand-file-name (format "%s/%s.org" project-name session-id) dest)))
    (if (not (and kdb-claude--max-path
                  ;; Its .tmp sibling, written first, must fit too.
                  (or (kdb-claude--path-too-long-p (concat file ".tmp"))
                      (> (length (file-name-directory file)) (- kdb-claude--max-path 12)))))
        file
      (expand-file-name (format "%s-%s/%s.org"
                                (substring project-name 0 (min 40 (length project-name)))
                                (substring (md5 project-name) 0 8)
                                session-id)
                        dest))))

(defun kdb-claude-sync-code-sessions (&optional force)
  "Sync Claude Code sessions to the archive.
Converts JSONL sessions to readable org files.  With prefix arg FORCE,
reconvert every session."
  (interactive "P")
  (let* ((archive (kdb-claude--ensure-archive))
         (dest (expand-file-name "code-sessions/" archive))
         (source (kdb-claude--projects-dir))
         (count 0)
         (skipped 0)
         ;; Orgs from before #+CLIENT get upgraded by one full check per
         ;; clone; after that, only Emacs sessions' CLIENT is read.  In .git,
         ;; so it isn't committed: each clone upgrades its own.
         (upgraded (expand-file-name ".git/kdb-claude-client-upgraded" archive))
         (upgrade (not (file-exists-p upgraded))))
    (make-directory dest t)
    (when (file-directory-p source)
      (let* ((files (seq-remove (lambda (f) (string-match-p "/subagents/" f))
                                (directory-files-recursively source "\\.jsonl$" nil t)))
             (emacs-ids (kdb-claude--emacs-session-ids))
             (long (seq-filter #'kdb-claude--path-too-long-p files))
             (tmp (and long (make-temp-file "claude-long" t)))
             (copies (and long (kdb-claude--copy-long-files long tmp))))
        (unwind-protect
            (dolist (jsonl files)
              (let* ((readable (if (kdb-claude--path-too-long-p jsonl)
                                   (cdr (assoc jsonl copies))
                                 jsonl))
                     (session-id (file-name-base jsonl))
                     (project-name (file-name-nondirectory
                                    (directory-file-name (file-name-directory jsonl))))
                     (org-file (kdb-claude--archive-file dest project-name session-id))
                     (emacs (member session-id emacs-ids)))
                (cond
                 ((null readable)
                  (cl-incf skipped)
                  (message "Skipped %s: path too long, and copying it failed" jsonl))
                 ;; Only convert if org file doesn't exist or jsonl is newer
                 ((or force
                      (let ((org-attrs (file-attributes org-file)))
                        (or (null org-attrs)
                            (time-less-p (file-attribute-modification-time org-attrs)
                                         (file-attribute-modification-time
                                          (file-attributes readable)))))
                      (and (or upgrade emacs)
                           (let ((client (kdb-claude--org-keyword org-file "CLIENT")))
                             (or (null client) (and emacs (not (equal client "emacs")))))))
                  (condition-case err
                      (progn
                        (make-directory (file-name-directory org-file) t)
                        (kdb-claude--jsonl-to-org readable org-file jsonl emacs)
                        (cl-incf count))
                    (file-error
                     (cl-incf skipped)
                     (message "Skipped %s: %s" jsonl (error-message-string err))))))))
          (when tmp (delete-directory tmp t)))
        (when (and upgrade (zerop skipped) (file-directory-p (file-name-directory upgraded)))
          (write-region "" nil upgraded nil 'silent))))
    (message "Synced %d Claude Code sessions%s" count
             (if (> skipped 0) (format " (%d unreadable, skipped)" skipped) ""))))

(defvar kdb-claude--sync-process nil
  "The background Emacs converting sessions, while one runs.")
(defvar kdb-claude--sync-next nil
  "Callbacks for the sync to run after the current one; non-nil = rerun.")
(defvar kdb-claude--sync-next-commit nil
  "Non-nil if the next sync should also commit the archive.")
(defvar kdb-claude--sync-command nil
  "How the sync starts its background Emacs, up to what it evaluates.")
(defvar kdb-claude--sync-failed nil
  "Non-nil while the callbacks of a sync that failed run.")

(defun kdb-claude-sync-code-sessions-async (&optional callback commit)
  "Sync Claude Code sessions in a background Emacs, then call CALLBACK.
With COMMIT, that Emacs also commits the archive.  Conversion reads every
changed JSONL, which can be GBs, and git is slow on Windows, so neither
runs in this Emacs.  One sync at a time: a request made while one runs
is served by a fresh run right after it."
  (if (process-live-p kdb-claude--sync-process)
      (progn (push callback kdb-claude--sync-next)
             (when commit (setq kdb-claude--sync-next-commit t)))
    (let ((callbacks (cons callback kdb-claude--sync-next))
          (commit (or commit kdb-claude--sync-next-commit)))
      (setq kdb-claude--sync-next nil
            kdb-claude--sync-next-commit nil)
      (kdb-claude--ensure-archive)
      (with-current-buffer (get-buffer-create " *claude-archive-sync*")
        (erase-buffer))
      (setq kdb-claude--sync-process
            (make-process
             :name "claude-archive-sync" :buffer " *claude-archive-sync*" :noquery t
             :command
             (append
              ;; Looked up once: both search paths, slow on Windows.
              (with-memoization kdb-claude--sync-command
                (list (let ((emacs (expand-file-name invocation-name invocation-directory)))
                        (or (executable-find emacs) emacs)) ; adds .exe on Windows
                      "--batch" "-Q" "-L" (file-name-directory (locate-library "init-claude"))
                      "-l" "init-claude"))
              ;; -Q keeps Windows' slow true file attributes and a GC sized
              ;; for small files, while transcripts can be hundreds of MB.
              (list "--eval" (format "(progn (set-language-environment \"UTF-8\") \
(setq gc-cons-threshold (* 256 1024 1024))%s \
(setq kdb-claude-archive-dir %S) (kdb-claude-sync-code-sessions)%s)"
                                     (if (eq system-type 'windows-nt)
                                         " (setq w32-get-true-file-attributes nil)"
                                       "")
                                     (expand-file-name kdb-claude-archive-dir)
                                     (if commit " (kdb-claude--commit-archive)" ""))))
             :sentinel
             (lambda (p _)
               (unless (process-live-p p)
                 (setq kdb-claude--sync-process nil)
                 (let ((kdb-claude--sync-failed (not (eql 0 (process-exit-status p)))))
                   (when kdb-claude--sync-failed
                     (message "Claude archive sync failed; see buffer \" *claude-archive-sync*\""))
                   (dolist (cb (delq nil callbacks))
                     (with-demoted-errors "Claude archive sync callback: %S" (funcall cb))))
                 (when kdb-claude--sync-next
                   (kdb-claude-sync-code-sessions-async)))))))))

(defun kdb-claude--session-title (messages)
  "Return the first line of the first real user prompt in MESSAGES."
  (let ((first (seq-find (lambda (m)
                           (and (equal (car m) "user")
                                (not (string-prefix-p "<" (cdr m)))))
                         messages)))
    (if first
        (truncate-string-to-width (car (split-string (cdr first) "\n" t))
                                  80 nil nil "…")
      "Claude Code Session")))

(defun kdb-claude--project-name (cwd)
  "The project CWD belongs to: for a git worktree, its main repository."
  (let* ((dir (directory-file-name (subst-char-in-string ?\\ ?/ cwd)))
         (git (expand-file-name ".git" dir)))
    (file-name-nondirectory
     (directory-file-name
      (or (and (file-regular-p git)
               (with-temp-buffer
                 (insert-file-contents git)
                 (when (re-search-forward "^gitdir: \\(.*\\)/\\.git/worktrees/" nil t)
                   (expand-file-name (match-string 1) dir))))
          (and (string-match "\\([^/]+\\)/\\.claude/worktrees/" dir) (match-string 1 dir))
          (and (string-match "worktrees/\\([^/]+\\)/[^/]+\\'" dir) (match-string 1 dir))
          dir)))))

(defun kdb-claude--jsonl-to-org (jsonl-file org-file &optional source emacs)
  "Convert JSONL-FILE to a readable ORG-FILE, naming SOURCE as its origin.
SOURCE defaults to JSONL-FILE; it differs when that is a copy.  With
EMACS, the session ran in Emacs, whatever client it recorded.  ORG-FILE
gets the JSONL's mtime from before it was read, so turns appended while
converting make the JSONL newer and are picked up next sync."
  (let ((mtime (file-attribute-modification-time (file-attributes jsonl-file)))
        messages cwd ai-title custom-title branch client)
    (with-temp-buffer
      (insert-file-contents jsonl-file)
      (goto-char (point-min))
      (while (not (eobp))
        (condition-case nil
            (let* ((obj (save-restriction
                          ;; In place, not copied out: lines can be MBs.
                          (narrow-to-region (point) (line-end-position))
                          (json-parse-buffer :object-type 'alist :array-type 'list
                                             :null-object nil)))
                   (msg (alist-get 'message obj))
                   (role (alist-get 'role msg))
                   ;; By entry type: api-request-blob entries repeat messages
                   (text (when (member (alist-get 'type obj) '("user" "assistant"))
                           (string-trim (kdb-claude--extract-text
                                         (alist-get 'content msg))))))
              (setq cwd (or cwd (alist-get 'cwd obj))
                    client (or client (alist-get 'entrypoint obj)))
              (pcase (alist-get 'type obj)
                ("ai-title" (setq ai-title (alist-get 'aiTitle obj)))
                ("custom-title" (setq custom-title (alist-get 'customTitle obj))))
              (let ((b (alist-get 'gitBranch obj)))
                (when (and b (not (member b '("" "HEAD")))) (setq branch b)))
              (unless (or (null text) (string-empty-p text))
                (push (cons role text) messages)))
          (error nil))
        (forward-line 1)))
    (setq messages (nreverse messages))
    ;; Written aside and renamed over it, so a sync killed mid-write
    ;; can't leave a truncated org that looks current.
    (let ((coding-system-for-write 'utf-8-unix)  ; no CRLF churn from Windows
          (tmp (concat org-file ".tmp")))
      (unwind-protect
          (progn
            (with-temp-file tmp
              (insert (format "#+TITLE: %s\n" (string-trim
                                               (replace-regexp-in-string
                                                "[\n\r]+" " " (or custom-title ai-title
                                                                   (kdb-claude--session-title messages))))))
              (insert (format "#+DATE: %s\n" (format-time-string "%Y-%m-%d %H:%M" mtime)))
              (insert (format "#+SOURCE: %s\n" (or source jsonl-file)))
              (when cwd (insert (format "#+CWD: %s\n" cwd)))
              (insert (format "#+PROJECT: %s\n" (if cwd (kdb-claude--project-name cwd) "")))
              (when branch (insert (format "#+BRANCH: %s\n" branch)))
              (insert (format "#+CLIENT: %s\n" (if emacs "emacs" (or client ""))))
              (insert (format "#+MESSAGES: %d\n" (length messages)))
              (insert "\n")
              (dolist (msg messages)
                (insert (format "* %s\n\n%s\n\n"
                                (if (equal (car msg) "user") "You" "Claude")
                                (cdr msg)))))
            (set-file-times tmp mtime)
            (rename-file tmp org-file t))
        (when (file-exists-p tmp) (delete-file tmp))))))

(defun kdb-claude--path-within-p (file dir)
  "Non-nil if FILE is DIR or inside it, by name.
Ignores case where file names do.  Not `file-equal-p' or
`file-in-directory-p': with `w32-get-true-file-attributes' off, as on
Windows here, they find any two folders equal."
  (string-prefix-p (file-name-as-directory (expand-file-name dir))
                   (file-name-as-directory (expand-file-name file))
                   (memq system-type '(windows-nt cygwin darwin))))

(defun kdb-claude--org-keyword (file keyword)
  "Return the value of #+KEYWORD in the header of org FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 1000)
    (when (re-search-forward (format "^#\\+%s: \\(.*\\)" keyword) nil t)
      (match-string 1))))

(defun kdb-claude--org-title (file)
  "Return the title of archived org FILE, or its base name."
  (or (kdb-claude--org-keyword file "TITLE") (file-name-base file)))

(defvar kdb-claude--header-cache (make-hash-table :test #'equal)
  "FILE -> ((MTIME . SIZE) . HEADER), so redraws only reread changed files.
Size too: reconverting keeps a file's mtime, and a CLIENT relabel changes
its size.")

(defvar kdb-claude--history-cache-dirty)  ; below, with the caches it saves

(defun kdb-claude--cached (table file attrs compute)
  "COMPUTE's value for FILE, kept in TABLE while FILE's mtime and size stay
as ATTRS, its `file-attributes', has them."
  (let ((key (cons (file-attribute-modification-time attrs) (file-attribute-size attrs)))
        (hit (gethash file table)))
    (if (equal (car hit) key)
        (cdr hit)
      (setq kdb-claude--history-cache-dirty t)
      (cdr (puthash file (cons key (funcall compute)) table)))))

(defun kdb-claude--org-header (file &optional attrs)
  "Return an alist of the #+KEYWORD values in the header of org FILE.
ATTRS, its `file-attributes' if the caller has them, saves a lookup."
  (kdb-claude--cached kdb-claude--header-cache file (or attrs (file-attributes file))
                      (lambda () (kdb-claude--read-org-header file))))

(defun kdb-claude--read-org-header (file)
  "Read the #+KEYWORD values in the header of org FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 2000)
    (let (kw)
      (while (re-search-forward "^#\\+\\([A-Z]+\\): \\(.*\\)" nil t)
        (push (cons (match-string 1) (match-string 2)) kw))
      kw)))

;;; ============================================================
;;; Directory picker
;;; ============================================================

(defun kdb-claude--jsonl-cwd (file)
  "Return the working directory recorded in Claude Code transcript FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 65536)
    (when (re-search-forward "\"cwd\":\\(\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\)" nil t)
      (json-parse-string (match-string 1)))))

(defvar kdb-claude--jsonl-cwd-cache (make-hash-table :test #'equal)
  "FILE -> its first recorded cwd.  By name alone: transcripts are only
appended to, so the first cwd stays, however the mtime moves.")

(defun kdb-claude--session-dirs ()
  "Return (DIR . TIME) for directories with Claude Code sessions, newest first."
  (let (dirs)
    (dolist (proj (ignore-errors (directory-files (kdb-claude--projects-dir) t "\\`[^.]")))
      (when-let* (((file-directory-p proj))
                  (newest (car (sort (directory-files-and-attributes proj t "\\.jsonl\\'" t)
                                     (lambda (a b) (time-less-p (file-attribute-modification-time (cdr b))
                                                                (file-attribute-modification-time (cdr a)))))))
                  (cwd (ignore-errors (with-memoization (gethash (car newest) kdb-claude--jsonl-cwd-cache)
                                        (kdb-claude--jsonl-cwd (car newest))))))
        (push (cons (file-name-as-directory (expand-file-name cwd))
                    (file-attribute-modification-time (cdr newest)))
              dirs)))
    (sort dirs (lambda (a b) (time-less-p (cdr b) (cdr a))))))

(defun kdb-claude-read-directory (prompt)
  "Read a directory with PROMPT, defaulting to the current project.
Directories with Claude sessions come first, most recent first, then
known projects and the repos of recent files.  Any other input is read
as a directory name."
  (let* ((tmps (list (expand-file-name temporary-file-directory)
                     (file-truename temporary-file-directory)))
         (claude (seq-remove (lambda (d) (or (seq-some (lambda (tmp) (string-prefix-p tmp (car d))) tmps)
                                             (not (file-directory-p (car d)))))
                             (kdb-claude--session-dirs)))
         (others (seq-remove
                  #'file-remote-p
                  (append (and (fboundp 'project-known-project-roots)
                               (project-known-project-roots))
                          ;; One lookup per directory, not per recent file.
                          (delq nil (mapcar (lambda (dir)
                                              (unless (file-remote-p dir)
                                                (locate-dominating-file dir ".git")))
                                            (seq-uniq (mapcar #'file-name-directory
                                                              (bound-and-true-p recentf-list))))))))
         (dirs (seq-uniq (append (mapcar #'car claude)
                                 (mapcar (lambda (d) (file-name-as-directory (expand-file-name d)))
                                         (seq-filter #'file-directory-p others)))))
         (cands (mapcar #'abbreviate-file-name dirs))
         (here (and (project-current) (abbreviate-file-name (project-root (project-current)))))
         (choice (completing-read
                  (format-prompt (string-remove-suffix ": " prompt) here)
                  (lambda (str pred action)
                    (if (eq action 'metadata)
                        `(metadata
                          (display-sort-function . identity)
                          (cycle-sort-function . identity)
                          (annotation-function
                           . ,(lambda (c)
                                (when-let* ((time (cdr (assoc (expand-file-name c) claude))))
                                  (format-time-string "  claude %Y-%m-%d %H:%M" time)))))
                      (complete-with-action action cands str pred)))
                  nil nil nil nil here)))
    (file-name-as-directory
     (expand-file-name
      (if (file-directory-p choice) choice (read-directory-name "Folder: " choice))))))

;;; ============================================================
;;; History
;;; ============================================================

(defvar-local kdb-claude--history-filter nil
  "Regexp the history list is narrowed to: title, last prompt, project,
branch or source.")

(defvar-local kdb-claude--history-search nil
  "(QUERY . FILES): the list narrowed to the sessions whose text has QUERY.")

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-session-id "agent-shell")
(declare-function kdb-claude--start-with "init-claude-workflow")

(defun kdb-claude--live-sessions ()
  "Return (SESSION-ID . BUFFER) for open agent-shell sessions."
  (when (fboundp 'agent-shell-buffers)
    (cl-loop for b in (agent-shell-buffers)
             for id = (agent-shell-session-id :shell-buffer b)
             when id collect (cons id b))))

(defconst kdb-claude--client-names
  '(("emacs" . "emacs") ("cli" . "terminal") ("sdk-cli" . "claude -p")
    ("sdk-ts" . "sdk") ("claude-desktop" . "desktop") ("claude-vscode" . "vscode"))
  "History's Source for each recorded client; others show as-is.
Emacs sessions are known from `kdb-claude--emacs-sessions-file'; sdk-ts
is any other program on Claude's SDK, such as claude -p with JSON output.")

(defun kdb-claude--history-source (file header)
  "Where archived FILE with HEADER came from, for the history list."
  (if (string-match-p "/desktop/" file)
      "chat"
    (let ((client (cdr (assoc "CLIENT" header))))
      (if (or (null client) (string-empty-p client))
          ""
        (or (cdr (assoc client kdb-claude--client-names)) client)))))

(declare-function agent-shell-attention--tab-displays-buffer-p "agent-shell-attention")

(defvar-local kdb-claude--history-from nil
  "The buffer the history replaced in its window, which is still \"here\".")

(defun kdb-claude--session-place (buf)
  "Where open session BUF is: \"● here\" in this tab (under the history
too), \"● TAB\" for the tab showing it, in any frame, else \"● no tab\"."
  (if (not (buffer-live-p buf))
      "● no tab"
    (or (and (or (get-buffer-window buf) (eq buf kdb-claude--history-from)) "● here")
        ;; Other frames' current tabs are their windows; their other tabs,
        ;; like this frame's, are saved window states.
        (seq-some (lambda (frame)
                    (or (and (not (eq frame (selected-frame)))
                             (get-buffer-window buf frame)
                             ;; An unnamed tab is named from the selected window, so select FRAME.
                             (concat "● " (with-selected-frame frame
                                            (alist-get 'name (tab-bar--current-tab-find)))))
                        (and (fboundp 'agent-shell-attention--tab-displays-buffer-p)
                             (when-let* ((tab (seq-find (lambda (tab)
                                                          (and (not (eq (car tab) 'current-tab))
                                                               (agent-shell-attention--tab-displays-buffer-p tab buf)))
                                                        (tab-bar-tabs frame))))
                               (concat "● " (alist-get 'name tab))))))
                  (seq-remove (lambda (f) (frame-parameter f 'parent-frame)) (frame-list)))
        "● no tab")))

(defun kdb-claude--history-branch (header worktrees)
  "The branch in HEADER, marked ⑂ when its directory is a worktree.
A worktree's .git is a file, not a folder.  WORKTREES caches that per
directory, so a refresh asks the disk once for each."
  (let ((branch (or (cdr (assoc "BRANCH" header)) ""))
        (cwd (cdr (assoc "CWD" header))))
    (if (and cwd (not (string-empty-p branch))
             (with-memoization (gethash cwd worktrees)
               (file-regular-p (expand-file-name ".git" cwd))))
        (concat "⑂ " branch)
      branch)))

(defun kdb-claude--archived-orgs ()
  "Every archived session's org file: code-sessions/PROJECT/ and desktop/.
Listed, where the sync puts them: walking the archive checks every
entry in it, which Windows makes slow."
  (let ((archive (kdb-claude--ensure-archive))
        (orgs (lambda (dir) (ignore-errors (directory-files dir t "\\.org\\'" t)))))
    (append (mapcan orgs (ignore-errors
                           (directory-files (expand-file-name "code-sessions" archive) t "\\`[^.]" t)))
            (funcall orgs (expand-file-name "desktop" archive)))))

(defvar kdb-claude--last-prompt-cache (make-hash-table :test #'equal)
  "FILE -> ((MTIME . SIZE) . its last prompt), as `kdb-claude--header-cache'.")

(defvar kdb-claude--worktrees (make-hash-table :test #'equal)
  "Directory -> whether it is a git worktree, for the history's Branch.")

(defvar kdb-claude-history-cache-file nil
  "Where the history's caches are kept across restarts; nil: in var/.")

(defun kdb-claude--history-cache-file ()
  "Where the history's header and last-prompt caches are kept across restarts."
  (or kdb-claude-history-cache-file
      (expand-file-name "claude-history-cache.eld"
                        (if (boundp 'user-emacs-var-directory) user-emacs-var-directory
                          (locate-user-emacs-file "var/")))))

(defvar kdb-claude--history-cache-loaded nil)
(defvar kdb-claude--history-cache-dirty nil
  "Non-nil when the caches gained entries since they were saved.")

(defun kdb-claude--history-cache-load ()
  "Fill the empty caches from the last Emacs's, once.
Each entry still holds only while its file's mtime and size match:
a fresh Emacs (Windows above all) needn't read every session again."
  (unless kdb-claude--history-cache-loaded
    (setq kdb-claude--history-cache-loaded t)
    (when-let* ((saved (ignore-errors
                         (with-temp-buffer
                           (insert-file-contents (kdb-claude--history-cache-file))
                           (read (current-buffer))))))
      (pcase-dolist (`(,table . ,entries) (list (cons kdb-claude--header-cache (car saved))
                                                (cons kdb-claude--last-prompt-cache (cdr saved))))
        (pcase-dolist (`(,file . ,value) entries)
          (unless (gethash file table) (puthash file value table)))))))

(defun kdb-claude--history-cache-save ()
  "Save the caches if they changed, for the next Emacs."
  (when kdb-claude--history-cache-dirty
    (setq kdb-claude--history-cache-dirty nil)
    (let ((alist (lambda (table) (let (l) (maphash (lambda (k v) (push (cons k v) l)) table) l)))
          (file (kdb-claude--history-cache-file))
          (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
      (with-demoted-errors "Saving the Claude history cache: %S"
        (make-directory (file-name-directory file) t)
        (with-temp-file file
          (prin1 (cons (funcall alist kdb-claude--header-cache)
                       (funcall alist kdb-claude--last-prompt-cache))
                 (current-buffer)))))))

(defun kdb-claude--last-prompt (file)
  "The last thing you asked in archived FILE that says something, or nil.
Not a short reply (\"yes\", \"push it\"), nor a message Emacs or Claude
sent in your name (<task-notification>, [Message from ...]).  Reads the
end of the file, all of it only when that has none."
  (let ((size (file-attribute-size (file-attributes file))))
    (catch 'found
      (dolist (tail (list 32768 size))
        (with-temp-buffer
          (insert-file-contents file nil (max 0 (- size tail)) size)
          (goto-char (point-max))
          (while (re-search-backward "^\\* You\n\n" nil t)
            (let* ((start (match-end 0))
                   (text (string-trim
                          (replace-regexp-in-string
                           "[ \t\n]+" " "
                           (buffer-substring-no-properties
                            start (save-excursion
                                    (goto-char start)
                                    (if (re-search-forward "^\\* \\(?:You\\|Claude\\)\n" nil t)
                                        (match-beginning 0)
                                      (point-max))))))))
              (unless (or (< (length text) 20) (string-match-p "\\`[<[]" text))
                (throw 'found text)))))
        (when (>= tail size) (throw 'found nil))))))

(defun kdb-claude--history-when (time)
  "TIME (\"2026-12-14 21:21\") as the history shows it: \"Dec 14 21:21\" this
year, else the date.  The full time stays on it, for sorting."
  (propertize
   (cond ((not (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\) \\(.*\\)" time))
          time)
         ((equal (match-string 1 time) (format-time-string "%Y"))
          (format "%s %s %s"
                  (aref ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"]
                        (1- (string-to-number (match-string 2 time))))
                  (match-string 3 time) (match-string 4 time)))
         (t (substring time 0 10)))
   'kdb-claude-time time))

(defun kdb-claude--history-sort-when (a b)
  "Non-nil if history entry A was active before B."
  (string< (get-text-property 0 'kdb-claude-time (aref (cadr a) 3))
           (get-text-property 0 'kdb-claude-time (aref (cadr b) 3))))

(defun kdb-claude--history-entries ()
  "Return `tabulated-list-entries' for every archived session."
  (kdb-claude--history-cache-load)
  (prog1 (kdb-claude--history-rows)
    (kdb-claude--history-cache-save)))

(defun kdb-claude--history-rows ()
  "The history's rows, from the caches where files haven't changed."
  (let ((live (kdb-claude--live-sessions))
        (found (cdr kdb-claude--history-search)))
    (delq nil
          (mapcar
           (lambda (f)
             (when (or (null kdb-claude--history-search) (member f found))
               (let* ((attrs (file-attributes f))  ; once, for both caches
                      (h (kdb-claude--org-header f attrs))
                      (cwd (cdr (assoc "CWD" h)))
                      (title (or (cdr (assoc "TITLE" h)) (file-name-base f)))
                      (asked (or (kdb-claude--cached kdb-claude--last-prompt-cache f attrs
                                                     (lambda () (kdb-claude--last-prompt f)))
                                 ""))
                      (project (cond ((let ((p (cdr (assoc "PROJECT" h))))
                                        (and p (not (string-empty-p p)) p)))
                                     (cwd (file-name-nondirectory (directory-file-name cwd)))
                                     (t "")))
                      (branch (kdb-claude--history-branch h kdb-claude--worktrees)))
                 (when (or (null kdb-claude--history-filter)
                           (string-match-p kdb-claude--history-filter
                                           (string-join (list title asked project branch
                                                              (kdb-claude--history-source f h))
                                                        " ")))
                   (list f (vector (if (assoc (file-name-base f) live) "●" "")
                                   title asked
                                   (kdb-claude--history-when
                                    (or (cdr (assoc "UPDATED" h)) (cdr (assoc "DATE" h)) ""))
                                   project branch))))))
           (kdb-claude--archived-orgs)))))

(defun kdb-claude--last-message (file)
  "The last message in archived FILE as \"WHO: text\" on one line, or nil.
Reads only the end of the file, unless the last message is longer."
  (let ((size (file-attribute-size (file-attributes file))))
    (catch 'found
      (dolist (tail (list 20000 size))
        (with-temp-buffer
          (insert-file-contents file nil (max 0 (- size tail)) size)
          (goto-char (point-max))
          (when (re-search-backward "^\\* \\(You\\|Claude\\)\n" nil t)
            (let ((who (match-string 1))
                  (text (buffer-substring-no-properties (match-end 0) (point-max))))
              (throw 'found
                     (truncate-string-to-width
                      (concat who ": " (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))
                      140 nil nil "…")))))))))

(defun kdb-claude--history-preview (&rest _)
  "Eldoc for the session at point: where it's open, how it ended, size,
branch, where it came from, directory."
  (when-let* ((file (tabulated-list-get-id)))
    (let ((h (kdb-claude--org-header file))
          (buf (cdr (assoc (file-name-base file) (kdb-claude--live-sessions)))))
      (string-join
       (delq nil (list (and buf (kdb-claude--session-place buf))
                       (kdb-claude--last-message file)
                       (when-let* ((n (cdr (assoc "MESSAGES" h)))) (concat n " messages"))
                       (cdr (assoc "BRANCH" h))
                       (let ((source (kdb-claude--history-source file h)))
                         (unless (string-empty-p source) source))
                       (when-let* ((cwd (cdr (assoc "CWD" h)))) (abbreviate-file-name cwd))))
       "  ·  "))))

(defvar kdb-claude-history-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'kdb-claude-history-open)
    (define-key map (kbd "u") #'kdb-claude-history-resume)
    (define-key map (kbd "k") #'kdb-claude-history-kill)
    (define-key map (kbd "w") #'kdb-claude-history-copy-id)
    (define-key map (kbd "D") #'kdb-claude-history-open-in-desktop)
    (define-key map (kbd "/") #'kdb-claude-history-filter)
    (define-key map (kbd "s") #'kdb-claude-history-search)
    (define-key map (kbd "A") #'kdb-claude-ask-archive)
    map)
  "Keymap for `kdb-claude-history-mode'.")

(defun kdb-claude--history-columns (width)
  "The history's columns for a window WIDTH wide.
Title and Last asked share what the others leave, 2/5 and 3/5; Branch
gets about 20, the rest of the line."
  (let* ((free (max 60 (- width 2 12 16 20 5)))      ; and a space after each column
         (title (round (* 0.4 free))))
    (vector '("" 2 t) (list "Title" title t) (list "Last asked" (- free title) t)
            '("When" 12 kdb-claude--history-sort-when) '("Project" 16 t) '("Branch" 0 t))))

(defvar-local kdb-claude--history-width nil
  "The window width the history's columns were last fitted to.")

(defun kdb-claude--history-header (width)
  "The column names, padded with spaces to their columns, then to WIDTH.
Spaces, not tabulated-list's :align-to, which NEO Emacs doesn't place:
the names bunched up at the left, the face short of the window's edge."
  (let ((sort (car tabulated-list-sort-key)))
    (string-pad
     (mapconcat (pcase-lambda (`(,name ,w . ,_))
                  (let ((label (if (equal name sort)
                                   (concat name (if (cdr tabulated-list-sort-key) " ▼" " ▲"))
                                 name)))
                    (if (> w 0) (truncate-string-to-width label (1+ w) nil ?\s) label)))
                tabulated-list-format "")
     width)))

(defun kdb-claude--history-init-header (&rest _)
  "In the history, the column names as `kdb-claude--history-header' draws them.
After `tabulated-list-init-header', which sorting runs again."
  (when (derived-mode-p 'kdb-claude-history-mode)
    (setq tabulated-list--header-string
          (kdb-claude--history-header (or kdb-claude--history-width 120)))))

(advice-add 'tabulated-list-init-header :after #'kdb-claude--history-init-header)

(defun kdb-claude--history-fit (&optional window)
  "Fit the history's columns to WINDOW's width, redrawing when it changed.
For `window-size-change-functions', so a resize or split refits them."
  (when-let* ((window (or window (get-buffer-window nil t))))
    (with-current-buffer (window-buffer window)
      (let ((width (window-body-width window)))
        (unless (eql width kdb-claude--history-width)
          (setq kdb-claude--history-width width
                tabulated-list-format (kdb-claude--history-columns width))
          (tabulated-list-init-header)
          (tabulated-list-print t))))))

(define-derived-mode kdb-claude-history-mode tabulated-list-mode "Claude-History"
  "Past Claude sessions, newest first, most telling columns first.
● marks an open one.  Last asked is your last prompt that says something,
which tells apart sessions in one project.  Branch is the git branch it
ran on, ⑂ when in a worktree.  Moving onto a session shows the tab it's
open in, its last message, size, where it came from (emacs, terminal,
desktop, claude -p, sdk, or chat for imported claude.ai/Desktop chats)
and its directory.  / narrows by any of those words; s to the sessions
that mention something, and RET opens one at the first mention.
\\{kdb-claude-history-mode-map}"
  (setq tabulated-list-format (kdb-claude--history-columns 120)
        tabulated-list-sort-key '("When" . t)
        ;; The column names head the list; the header line has the keys.
        tabulated-list-use-header-line nil
        tabulated-list-entries #'kdb-claude--history-entries)
  (setq-local eldoc-documentation-functions (list #'kdb-claude--history-preview))
  (eldoc-mode 1)
  (add-hook 'tabulated-list-revert-hook #'kdb-claude--history-refresh nil t)
  (add-hook 'window-size-change-functions #'kdb-claude--history-fit nil t)
  (tabulated-list-init-header)
  (setq-local header-line-format
              (substitute-command-keys
               "\\<kdb-claude-history-mode-map>\\[kdb-claude-history-open] open  \\[kdb-claude-history-resume] resume  \\[kdb-claude-history-kill] kill  \\[kdb-claude-history-copy-id] copy id  \\[kdb-claude-history-open-in-desktop] desktop  \\[kdb-claude-history-filter] filter  \\[kdb-claude-history-search] sessions mentioning  \\[kdb-claude-ask-archive] ask  \\[revert-buffer] refresh")))

;;;###autoload
(defun kdb-claude-history ()
  "List every past Claude session — Claude Code and imported Desktop chats.
Shows the archive as it is, then redraws once a background sync is done."
  (interactive)
  (let ((from (window-buffer)))
    (with-current-buffer (get-buffer-create "*Claude History*")
      (kdb-claude-history-mode)
      (setq kdb-claude--history-from from)
      ;; Drawn once, fitted to its window: each draw reads every session.
      (pop-to-buffer-same-window (current-buffer))
      (kdb-claude--history-fit (selected-window))
      (goto-char (point-min))
      (forward-line 1)                  ; the newest session, past the column names
      (kdb-claude--history-refresh))))

(defun kdb-claude--sync-changed-p ()
  "Non-nil if the last background sync archived new or changed sessions."
  (when-let* ((buf (get-buffer " *claude-archive-sync*")))
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-max))
        (and (re-search-backward "Synced \\([0-9]+\\) Claude Code sessions" nil t)
             (> (string-to-number (match-string 1)) 0))))))

(defun kdb-claude--history-refresh ()
  "Sync in the background, then redraw this history buffer if that changed
anything: each draw costs, on Windows above all."
  (let ((buf (current-buffer)))
    (kdb-claude-sync-code-sessions-async
     (lambda ()
       (when (and (buffer-live-p buf) (kdb-claude--sync-changed-p))
         (with-current-buffer buf (tabulated-list-print t)))))))

(defun kdb-claude-history-filter (regexp)
  "Narrow the history to sessions whose title, last prompt, project, branch
or source match REGEXP.  Empty input shows everything."
  (interactive (list (kdb-claude--read "Filter (title, last asked, project, branch, source; empty = all): ")))
  (setq kdb-claude--history-filter (unless (string-empty-p regexp) regexp))
  (tabulated-list-print))

(defun kdb-claude--sessions-mentioning (query)
  "The archived sessions whose text has QUERY, any case.
By ripgrep where it's installed: Emacs reading every session is slow."
  (let* ((orgs (kdb-claude--archived-orgs))
         (archive (kdb-claude--ensure-archive))
         (rg (executable-find "rg"))
         (found (and rg
                     (with-temp-buffer
                       (let ((default-directory archive)
                             (coding-system-for-read 'utf-8))
                         ;; 0: some found; 1: none.  Else, read them here.
                         (and (memq (call-process rg nil t nil "-l" "-i" "-F" "--no-messages"
                                                  "--glob" "*.org" "--" query "code-sessions" "desktop")
                                    '(0 1))
                              (cons 'rg (mapcar (lambda (line)
                                                  (expand-file-name (subst-char-in-string ?\\ ?/ line) archive))
                                                (split-string (buffer-string) "\n" t)))))))))
    (if found
        (seq-filter (lambda (file) (member file (cdr found))) orgs)
      (let ((case-fold-search t))
        (seq-filter (lambda (file)
                      (with-temp-buffer
                        (insert-file-contents file)
                        (search-forward query nil t)))
                    orgs)))))

(defun kdb-claude-history-search (query)
  "Narrow the history to the sessions that mention QUERY, any case.
Their titles show, not their ids; RET opens one at the first mention.
Empty input shows everything again."
  (interactive (list (kdb-claude--read "Sessions mentioning (empty = all): ")))
  (setq kdb-claude--history-search
        (unless (string-empty-p query) (cons query (kdb-claude--sessions-mentioning query))))
  (tabulated-list-print)
  (when kdb-claude--history-search
    (message "%d sessions mention \"%s\"; s and nothing shows all"
             (length (cdr kdb-claude--history-search)) query)))

(defun kdb-claude-history-open ()
  "View the session at point, at the first mention of a search (\\[kdb-claude-history-search])."
  (interactive)
  (let ((query (car kdb-claude--history-search)))
    (view-file (or (tabulated-list-get-id) (user-error "No session here")))
    (when query
      (let ((case-fold-search t))
        (goto-char (point-min))
        (when (search-forward query nil t)
          (goto-char (match-beginning 0))
          (recenter)))
      (highlight-phrase (regexp-quote query)))))

(defun kdb-claude-history-resume ()
  "Continue the session at point, switching to it if it is already open."
  (interactive)
  (kdb-claude--resume (or (tabulated-list-get-id) (user-error "No session here"))))

(defun kdb-claude-history-kill ()
  "Close the open session at point and stop its agent, after asking.
The conversation stays in the archive; \\[kdb-claude-history-resume] brings it back."
  (interactive)
  (let* ((file (or (tabulated-list-get-id) (user-error "No session here")))
         (buf (or (cdr (assoc (file-name-base file) (kdb-claude--live-sessions)))
                  (user-error "That session isn't open"))))
    (when (y-or-n-p (format "Kill session %s? " (buffer-name buf)))
      (kill-buffer buf)
      (tabulated-list-print t))))

(defun kdb-claude--archived-session (file)
  "(ID . DIRECTORY) of the Claude Code session archived in FILE."
  (let ((source (kdb-claude--org-keyword file "SOURCE")))
    (unless source
      (user-error "Not a Claude Code session (an imported chat has no id)"))
    (cons (file-name-base source) (kdb-claude--org-keyword file "CWD"))))

(defun kdb-claude-history-copy-id ()
  "Copy the id of the session at point, for claude --resume and the like."
  (interactive)
  (let ((id (car (kdb-claude--archived-session
                  (or (tabulated-list-get-id) (user-error "No session here"))))))
    (kill-new id)
    (message "Copied session id %s" id)))

(defun kdb-claude-history-open-in-desktop ()
  "Open the session at point in Claude Desktop, to carry on there.
Not one open in Emacs: Claude won't take a session running elsewhere;
share that one live from its buffer with C-c l D instead."
  (interactive)
  (pcase-let ((`(,id . ,dir) (kdb-claude--archived-session
                              (or (tabulated-list-get-id) (user-error "No session here")))))
    (when (assoc id (kdb-claude--live-sessions))
      (user-error "It's open in Emacs: share it live from there with C-c l D"))
    (unless (and dir (file-directory-p dir))
      (user-error "Its folder is gone: %s" (or dir "unknown")))
    (kdb-claude--open-in-desktop id (file-name-as-directory dir))
    (message "Opening in Claude Desktop…")))

(declare-function w32-shell-execute "w32fns.c")

(defun kdb-claude--open-in-desktop (id dir)
  "Run claude --desktop --resume ID in DIR, where Claude keeps the session."
  (let ((default-directory dir)
        (claude (or (executable-find "claude") (user-error "claude not found"))))
    (if (eq system-type 'windows-nt)
        ;; --desktop needs a console, and Emacs' processes have none.
        (w32-shell-execute "open" claude (format "--desktop --resume %s" id))
      (let ((out (get-buffer-create " *claude-desktop*"))
            (process-connection-type nil))
        (with-current-buffer out (erase-buffer))
        (make-process :name "claude-desktop" :buffer out :noquery t
                      :command (list claude "--desktop" "--resume" id)
                      :sentinel (lambda (proc _)
                                  (when (and (memq (process-status proc) '(exit signal))
                                             (not (zerop (process-exit-status proc))))
                                    (message "Claude Desktop didn't open: %s"
                                             (with-current-buffer out
                                               (string-trim (buffer-string)))))))))))

(defun kdb-claude--goto-session (buf)
  "Go to session BUF: its window, in whichever tab shows it, or show it."
  (if-let* ((tab (and (bound-and-true-p tab-bar-mode) (tab-bar-get-buffer-tab buf))))
      (progn (tab-bar-select-tab (1+ (alist-get 'index tab)))
             (select-window (get-buffer-window buf)))
    (pop-to-buffer buf (bound-and-true-p agent-shell-display-action))))

(defun kdb-claude--resume (file)
  "Continue archived session FILE, or go to it if it is open."
  (if-let* ((buf (cdr (assoc (file-name-base file) (kdb-claude--live-sessions)))))
      (kdb-claude--goto-session buf)
    (kdb-claude-resume-archived file)))

(defvar icomplete-vertical-mode)
(declare-function icomplete--vertical-minibuffer-setup "icomplete")

(defvar kdb-claude-recent-count 40
  "How many sessions `kdb-claude-recent' offers, besides open ones.")

(defun kdb-claude--age (time)
  "TIME as a short age: 5m, 3h, 2d."
  (let ((s (float-time (time-subtract nil time))))
    (cond ((< s 3600) (format "%dm" (max 1 (/ s 60))))
          ((< s 86400) (format "%dh" (/ s 3600)))
          (t (format "%dd" (/ s 86400))))))

(defun kdb-claude--recent-candidates ()
  "Recent sessions as (CANDIDATE . FILE), newest first, open ones on top.
A candidate is the project and title; its annotation (text property)
says when, where it ran, and the branch.  One-shot claude -p calls and
sessions in temporary folders are left out."
  (let* ((live (kdb-claude--live-sessions))
         ;; Both spellings: Windows gives the temp folder as KEVINB~1.
         (tmps (list (expand-file-name temporary-file-directory)
                     (file-truename temporary-file-directory)))
         (row (lambda (f)
                (let* ((h (kdb-claude--org-header f))
                       (cwd (cdr (assoc "CWD" h))))
                  (unless (or (equal (kdb-claude--history-source f h) "claude -p")
                              (and cwd (seq-some (lambda (tmp) (kdb-claude--path-within-p cwd tmp))
                                                 tmps)))
                    (list f h (or (cdr (assoc "UPDATED" h)) (cdr (assoc "DATE" h)) ""))))))
         (newest (lambda (rows) (sort rows (lambda (a b) (string> (nth 2 a) (nth 2 b))))))
         (files (sort (mapcar (lambda (f) (cons (file-attribute-modification-time (file-attributes f)) f))
                              (kdb-claude--archived-orgs))
                      (lambda (a b) (time-less-p (car b) (car a)))))
         (open (funcall newest (seq-keep (lambda (m) (and (assoc (file-name-base (cdr m)) live)
                                                          (funcall row (cdr m))))
                                         files)))
         (seen (make-hash-table :test #'equal))
         rows)
    ;; Headers by mtime, newest first, only as far as needed: a file's date
    ;; is never after its mtime (the sync sets one from the other), so once
    ;; the next mtime is before the oldest date kept, no file left gets in.
    (while (and files
                (not (and (>= (length rows) kdb-claude-recent-count)
                          (string< (format-time-string "%Y-%m-%d %H:%M" (caar files))
                                   (nth 2 (car (last rows)))))))
      (let ((f (cdr (pop files))))
        (unless (assoc (file-name-base f) live)
          (when-let* ((r (funcall row f)))
            (setq rows (seq-take (funcall newest (cons r rows)) kdb-claude-recent-count))))))
    (mapcar
     (lambda (r)
       (pcase-let* ((`(,f ,h ,updated) r)
                    (cwd (cdr (assoc "CWD" h)))
                    (project (cond ((let ((p (cdr (assoc "PROJECT" h))))
                                      (and p (not (string-empty-p p)) p)))
                                   (cwd (file-name-nondirectory (directory-file-name cwd)))
                                   (t "")))
                    (base (format "%-16s %s" (truncate-string-to-width project 16 nil nil "…")
                                  (or (cdr (assoc "TITLE" h)) (file-name-base f))))
                    (n (cl-incf (gethash base seen 0)))
                    (cand (if (= n 1) base (format "%s <%d>" base n))))
         (cons (propertize
                cand 'kdb-annotation
                (string-join
                 (delq nil (list (when-let* ((buf (cdr (assoc (file-name-base f) live))))
                                   (kdb-claude--session-place buf))
                                 (ignore-errors (kdb-claude--age (date-to-time updated)))
                                 (let ((src (kdb-claude--history-source f h)))
                                   (unless (string-empty-p src) src))
                                 (cdr (assoc "BRANCH" h))
                                 (and cwd (abbreviate-file-name cwd))))
                 "  "))
               f)))
     (append open rows))))

;;;###autoload
(defun kdb-claude-recent ()
  "Continue a recent session, picked by project and title, newest first.
Ones open in Emacs are on top and are gone to, not restarted.  For older
sessions, or to search what was said, see `kdb-claude-history'."
  (interactive)
  (kdb-claude-sync-code-sessions-async)
  (let* ((cands (or (kdb-claude--recent-candidates) (user-error "No sessions archived yet")))
         ;; One per line, even when the minibuffer is horizontal.
         (icomplete-vertical-mode t)
         (pick (minibuffer-with-setup-hook
                   (:append (lambda () (when (fboundp 'icomplete--vertical-minibuffer-setup)
                                         (icomplete--vertical-minibuffer-setup))))
                 (completing-read
                  "Continue session: "
                  (lambda (s p a)
                    (if (eq a 'metadata)
                        `(metadata (category . kdb-claude-session)
                                   (display-sort-function . identity)
                                   (cycle-sort-function . identity)
                                   (annotation-function
                                    . ,(lambda (c)
                                         (when-let* ((ann (get-text-property
                                                           0 'kdb-annotation (car (assoc c cands)))))
                                           (concat "   " (propertize ann 'face 'completions-annotations))))))
                      (complete-with-action a cands s p)))
                  nil t))))
    (kdb-claude--resume (cdr (assoc pick cands)))))

;;; ============================================================
;;; Claude Desktop Export
;;; ============================================================

(defun kdb-claude--find-export-dir ()
  "Find the Claude export directory, prompting if not set."
  (or kdb-claude-export-directory
      (let ((dir (read-directory-name "Claude export directory: ")))
        (setq kdb-claude-export-directory dir)
        dir)))

(defun kdb-claude--read-json (file)
  "Read JSON FILE and return parsed data."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (json-parse-buffer :object-type 'alist :array-type 'list :null-object nil)))

(defun kdb-claude--find-conversations-file (dir)
  "Find the conversations JSON file in DIR."
  (let ((direct (expand-file-name "conversations.json" dir)))
    (if (file-exists-p direct)
        direct
      (car (directory-files-recursively dir "^conversations\\.json$")))))

(defun kdb-claude--parse-conversations (dir)
  "Parse conversations from export DIR."
  (let ((file (kdb-claude--find-conversations-file dir)))
    (unless file
      (error "No conversations.json found in %s" dir))
    (kdb-claude--read-json file)))

(defun kdb-claude--format-date (date-str)
  "Format DATE-STR for display."
  (if (and date-str (not (equal date-str :null)))
      (condition-case nil
          (format-time-string "%Y-%m-%d %H:%M"
                              (encode-time (parse-time-string
                                            (replace-regexp-in-string "T" " "
                                              (replace-regexp-in-string "\\.[0-9]+Z$" "" date-str)))))
        (error (substring date-str 0 (min 16 (length date-str)))))
    "unknown"))

(defun kdb-claude--conversation-title (conv)
  "Get display title for conversation CONV."
  (let ((name (alist-get 'name conv)))
    (if (or (null name) (equal name :null) (string-empty-p name))
        "(untitled)"
      name)))

(defun kdb-claude--strings (x &optional key)
  "Return the string leaves of parsed JSON X as \"KEY: value\" lines.
Id-like keys are skipped."
  (cond ((and key (string-match-p "\\(?:\\`\\|_\\)\\(?:id\\|uuid\\)\\'" (symbol-name key))) nil)
        ((stringp x) (unless (string-empty-p x)
                       (list (if key (format "%s: %s" key x) x))))
        ((and (consp x) (consp (car x)) (symbolp (caar x)))
         (mapcan (lambda (kv) (kdb-claude--strings (cdr kv) (car kv))) x))
        ((consp x) (mapcan (lambda (e) (kdb-claude--strings e key)) x))))

(defun kdb-claude--extract-text (content)
  "Extract text from message CONTENT."
  (cond
   ((stringp content) content)
   ((and (listp content) (listp (car content)))
    (mapconcat
     (lambda (block)
       (let ((type (alist-get 'type block)))
         (cond
          ((equal type "text") (or (alist-get 'text block) ""))
          ((equal type "tool_use")
           (let ((detail (string-join (kdb-claude--strings (alist-get 'input block)) "\n")))
             (concat (format "[Tool: %s]" (or (alist-get 'name block) "unknown"))
                     (unless (string-empty-p detail)
                       (require 'org-src)
                       (format "\n#+begin_example\n%s\n#+end_example"
                               (org-escape-code-in-string detail))))))
          (t ""))))
     content "\n"))
   (t (format "%s" content))))

(defun kdb-claude-sync-desktop ()
  "Sync Claude Desktop export to the archive as org files."
  (interactive)
  (let* ((archive (kdb-claude--ensure-archive))
         (dest (expand-file-name "desktop/" archive))
         (dir (kdb-claude--find-export-dir))
         (conversations (kdb-claude--parse-conversations dir))
         (count 0))
    (make-directory dest t)
    (dolist (conv conversations)
      (let* ((uuid (alist-get 'uuid conv))
             (title (kdb-claude--conversation-title conv))
             (org-file (expand-file-name (format "%s.org" uuid) dest))
             (chat-messages (alist-get 'chat_messages conv)))
        (let ((coding-system-for-write 'utf-8-unix))
          (with-temp-file org-file
            (insert (format "#+TITLE: %s\n" title))
            (insert (format "#+DATE: %s\n" (kdb-claude--format-date (alist-get 'created_at conv))))
            (insert (format "#+UPDATED: %s\n\n" (kdb-claude--format-date (alist-get 'updated_at conv))))
            (when chat-messages
              (dolist (msg chat-messages)
                (let ((sender (or (alist-get 'sender msg) "unknown"))
                      (text (kdb-claude--extract-text
                             (or (alist-get 'content msg) (alist-get 'text msg) ""))))
                  (insert (format "* %s\n\n%s\n\n"
                                  (if (equal sender "human") "You" "Claude")
                                  text))))))
          ;; Its mtime is when it was last active, as for code sessions,
          ;; which `kdb-claude--recent-candidates' relies on.
          (when-let* ((updated (ignore-errors (encode-time (iso8601-parse (alist-get 'updated_at conv))))))
            (set-file-times org-file updated)))
        (cl-incf count)))
    (message "Synced %d Claude Desktop conversations" count)))

;;; ============================================================
;;; Unified Sync & Search
;;; ============================================================

;;;###autoload
(defun kdb-claude-sync ()
  "Sync and commit the archive in the background, then push it."
  (interactive)
  (message "Claude archive syncing...")
  ;; Not after a failure: it may not have committed, and its message stays.
  (kdb-claude-sync-code-sessions-async
   (lambda () (unless kdb-claude--sync-failed (kdb-claude--push-archive))) t))

(defun kdb-claude--commit-archive ()
  "Stage and commit everything in the archive (run in the batch Emacs)."
  (let ((default-directory (kdb-claude--ensure-archive))
        (git (lambda (&rest args) (apply #'call-process "git" nil nil nil args))))
    ;; Not a half-written org.tmp left by a killed sync.
    (unless (eql 0 (funcall git "add" "-A" "--" "." ":!*.tmp"))
      (error "git add failed in %s (a stale index.lock?)" default-directory))
    ;; Exit 1: something is staged.  Nothing staged is no failure.
    (pcase (funcall git "diff" "--cached" "--quiet")
      (0 nil)
      (1 (unless (eql 0 (funcall git "commit" "-q" "-m"
                                 (format "Sync %s" (format-time-string "%Y-%m-%d %H:%M"))))
           (error "git commit failed in %s" default-directory)))
      (s (error "git diff failed (%s) in %s" s default-directory)))))

(defun kdb-claude--archive-git (dir args then)
  "Run git ARGS in DIR in the background, then call THEN with t if it succeeded."
  (let ((default-directory dir))
    (make-process
     :name "claude-archive-git" :buffer "*claude-archive-push*" :noquery t
     :command (cons "git" args)
     :sentinel (lambda (p _)
                 (unless (process-live-p p)
                   (funcall then (zerop (process-exit-status p))))))))

(defun kdb-claude--merge-rings (a b)
  "A ring of A's elements, then B's that A lacks, newest first.
As big as the bigger of the two."
  (let* ((rings (seq-filter #'ring-p (list a b)))
         (size (apply #'max 1 (mapcar #'ring-size rings)))
         (ring (make-ring size)))
    (dolist (item (reverse (seq-take (delete-dups (mapcan #'ring-elements rings)) size)) ring)
      (ring-insert ring item))))

(defun kdb-claude--resolve-archive-merge (dir)
  "Finish a merge in DIR whose only conflicts are agent-shell prompt histories.
Each becomes both machines' prompts, this one's first.  Non-nil if it committed."
  (let* ((default-directory dir)
         (conflicts (ignore-errors (process-lines "git" "diff" "--name-only" "--diff-filter=U"))))
    (when (and conflicts
               (seq-every-p (lambda (f) (string-suffix-p "/history" f)) conflicts))
      (dolist (file conflicts)
        (cl-flet ((side (n) (with-temp-buffer
                              (let ((coding-system-for-read 'utf-8))
                                (call-process "git" nil t nil "show" (format ":%d:%s" n file)))
                              (goto-char (point-min))
                              (ignore-errors (read (current-buffer))))))
          (let ((print-length nil) (print-level nil) (coding-system-for-write 'utf-8))
            (with-temp-file (expand-file-name file dir)
              (insert (prin1-to-string (kdb-claude--merge-rings (side 2) (side 3))))))
          (call-process "git" nil nil nil "add" "--" file)))
      (eql 0 (call-process "git" nil nil nil "commit" "-q" "--no-edit")))))

(defun kdb-claude--push-archive (&optional done)
  "Bring in what other machines pushed, then push, all in the background.
Their commits are merged in: sessions are a file each, the list of Emacs
sessions merges line by line, and prompt histories are combined.  Any
other conflict stops it with the archive as it was, nothing pushed.
Then call DONE, if given, with t if it pushed."
  (let* ((dir (kdb-claude--ensure-archive))
         (finish (lambda (ok what)
                   (message "Claude archive %s%s" what (if ok "" "; see *claude-archive-push*"))
                   (when done (funcall done ok))))
         (push (lambda ()
                 (kdb-claude--archive-git dir '("push" "-q" "-u" "origin" "HEAD")
                                          (lambda (ok) (funcall finish ok (if ok "pulled and pushed" "push FAILED")))))))
    (if (not (kdb-claude--git-remote dir))
        (progn (message "Claude archive committed (no remote; add one with C-c l !)")
               (when done (funcall done nil)))
      (kdb-claude--archive-union-sessions dir)
      (message "Claude archive committed; pulling...")
      (kdb-claude--archive-git
       dir '("fetch" "-q" "origin")
       (lambda (ok)
         (let* ((default-directory dir)
                (remote (and ok (concat "origin/" (car (process-lines "git" "rev-parse" "--abbrev-ref" "HEAD"))))))
           (cond ((not ok) (funcall finish nil "pull FAILED, nothing pushed"))
                 ;; Nothing there yet: the first push.
                 ((not (eql 0 (call-process "git" nil nil nil "rev-parse" "-q" "--verify" remote)))
                  (funcall push))
                 (t (kdb-claude--archive-git
                     dir (list "merge" "-q" "--no-edit" "--autostash" remote)
                     (lambda (merged)
                       (cond ((or merged (kdb-claude--resolve-archive-merge dir)) (funcall push))
                             (t (let ((default-directory dir))
                                  (call-process "git" nil nil nil "merge" "--abort"))
                                (funcall finish nil "pull hit a conflict, nothing pushed")))))))))))))

(defun kdb-claude--archive-union-sessions (dir)
  "Have git merge DIR's list of Emacs sessions line by line, both machines' kept."
  (let ((file (expand-file-name ".gitattributes" dir))
        (line "agent-shell/emacs-sessions merge=union"))
    (unless (and (file-exists-p file)
                 (with-temp-buffer (insert-file-contents file) (search-forward line nil t)))
      (with-temp-buffer
        (insert line "\n")
        (append-to-file (point-min) (point-max) file)))))

;;;###autoload
(defun kdb-claude-search (query)
  "Search all Claude archives for QUERY, as C-x g (`kdb-rg') does a project."
  (interactive (list (kdb-claude--read "Search Claude sessions: ")))
  (kdb-claude-sync-code-sessions-async)
  (let ((dir (kdb-claude--ensure-archive)))
    (if (fboundp 'kdb-rg)
        (kdb-rg query dir)
      (grep (format "rg --no-heading --line-number %s %s"
                    (shell-quote-argument query)
                    (shell-quote-argument dir))))))

;;;###autoload
(defun kdb-claude-import-export (path)
  "Import a Claude data export from PATH and sync it to the archive.
PATH is an export directory, a zip, a conversations.json, or the
manifest-*.json that claude.ai now exports.  The manifest only links to
the data zips, which need your browser login: the first run opens them
in your browser, and running again on the same manifest imports them."
  (interactive (list (read-file-name "Claude export (manifest, zip or directory): "
                                     (expand-file-name "~/Downloads/"))))
  (let* ((path (expand-file-name path))
         (dest (expand-file-name "claude-export/" (file-name-directory
                                                   (directory-file-name path))))
         data-files)
    (cond
     ((file-directory-p path) (setq dest path))
     ((string-match-p "\\.zip\\'" path) (kdb-claude--unzip path dest))
     ((setq data-files (alist-get 'data_files (kdb-claude--read-json path)))
      (let* ((dir (file-name-directory path))
             (files (mapcar (lambda (f) (cons (expand-file-name (alist-get 'filename f) dir)
                                              (alist-get 'export_url f)))
                            data-files))
             (missing (seq-remove (lambda (f) (file-exists-p (car f))) files)))
        (when missing
          (dolist (f missing) (browse-url (cdr f)))
          (user-error "Opened %d export download(s) in your browser; save them to %s, then run this again on %s"
                      (length missing) (abbreviate-file-name dir) (file-name-nondirectory path)))
        (dolist (f files) (kdb-claude--unzip (car f) dest))))
     (t (setq dest (file-name-directory path))))
    (unless (kdb-claude--find-conversations-file dest)
      (user-error "No conversations.json in %s (found: %s)" dest
                  (mapconcat #'file-name-nondirectory
                             (seq-take (directory-files-recursively dest "") 10) ", ")))
    (setq kdb-claude-export-directory dest)
    (kdb-claude-sync-desktop)))

(defun kdb-claude--unzip (zip dest)
  "Extract ZIP into DEST, with unzip or (on Windows) the bundled tar.
Windows' own tar.exe is preferred: Git's GNU tar misreads C:/ paths."
  (make-directory dest t)
  (unless (zerop (if (executable-find "unzip")
                     (call-process "unzip" nil nil nil "-o" "-q" zip "-d" dest)
                   (call-process (let ((sys (expand-file-name "System32/tar.exe"
                                                              (or (getenv "SystemRoot") ""))))
                                   (if (file-exists-p sys) sys "tar"))
                                 nil nil nil "-xf" zip "-C" dest)))
    (user-error "Couldn't extract %s" zip)))

(defun kdb-claude-agent-shell-subdir (subdir)
  "Return agent-shell's SUBDIR (screenshots, history) inside the archive."
  (file-name-as-directory
   (expand-file-name (file-name-concat "agent-shell" subdir)
                     (expand-file-name kdb-claude-archive-dir))))

(defun kdb-claude--emacs-sessions-file ()
  "File listing the ids of sessions run in Emacs, one per line.
Transcripts can't tell: Emacs, Desktop and claude -p all record sdk-ts."
  (expand-file-name "emacs-sessions" (kdb-claude-agent-shell-subdir "")))

(defun kdb-claude--emacs-session-ids ()
  "Ids of the sessions run in Emacs."
  (let ((file (kdb-claude--emacs-sessions-file)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (split-string (buffer-string) "\n" t)))))

(defun kdb-claude--note-emacs-session (id)
  "Remember that session ID ran in Emacs."
  (unless (member id (kdb-claude--emacs-session-ids))
    (let ((file (kdb-claude--emacs-sessions-file)))
      (make-directory (file-name-directory file) t)
      (write-region (concat id "\n") nil file t 'silent))))

;;; ============================================================
;;; Machine setup
;;; ============================================================

(defconst kdb-claude--acp-package "@agentclientprotocol/claude-agent-acp")

(defconst kdb-claude--archive-note
  "Past Claude sessions are archived as org files under %s (one file per \
session, with #+TITLE and #+CWD headers).  When the user refers to earlier \
work you have no context for, search there with Grep before asking.\n")

(defun kdb-claude--git-remote (dir)
  "Return the origin URL of the git repo in DIR, or nil."
  (let ((default-directory dir))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "remote" "get-url" "origin"))
        (string-trim (buffer-string))))))

(defun kdb-claude--clone-archive (url)
  "Clone URL into the archive directory, which may already hold files."
  (let* ((dir (expand-file-name kdb-claude-archive-dir))
         (tmp (make-temp-file (expand-file-name ".claude-archive-clone"
                                                (file-name-directory (directory-file-name dir)))
                              t)))
    (unwind-protect
        (progn
          (unless (zerop (call-process "git" nil nil nil "clone" "--no-checkout" url tmp))
            (user-error "git clone %s failed" url))
          (make-directory dir t)
          (rename-file (expand-file-name ".git" tmp) (expand-file-name ".git" dir)))
      (delete-directory tmp t))
    (let ((default-directory dir))
      (call-process "git" nil nil nil "checkout" "HEAD" "--" "."))))

(defun kdb-claude--merge-settings (file archive)
  "Make Claude settings FILE keep transcripts and allow reading ARCHIVE.
Other settings are left alone.  Return non-nil if FILE changed."
  (let* ((old (when (file-exists-p file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (json-parse-buffer :object-type 'alist :null-object :null
                                     :false-object :false))))
         (new (copy-tree old))
         (perms (alist-get 'permissions new))
         (dirs (append (alist-get 'additionalDirectories perms) nil)))
    (unless (and (numberp (alist-get 'cleanupPeriodDays new))
                 (>= (alist-get 'cleanupPeriodDays new) 36500))
      (setf (alist-get 'cleanupPeriodDays new) 36500))
    (unless (member archive dirs)
      (setf (alist-get 'additionalDirectories perms) (vconcat dirs (list archive)))
      (setf (alist-get 'permissions new) perms))
    (unless (equal old new)
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert (json-serialize new :null-object :null :false-object :false))
        (json-pretty-print-buffer)
        (insert "\n"))
      t)))

;;;###autoload
(defun kdb-claude-setup ()
  "Set up this machine for the Claude workflow; safe to re-run.
Creates the archive, makes Claude keep transcripts and let every
session read the archive, and offers to install the ACP adapter (npm)
and the emacs-skills plugin.  Installs run in a compilation buffer."
  (interactive)
  (unless (executable-find "claude")
    (user-error "Install the Claude Code CLI and log in first: https://claude.com/claude-code"))
  (unless (kdb-claude--archive-repo-p)
    (let ((url (read-string "Clone an existing private archive repo (URL, RET = new): ")))
      (unless (string-empty-p url)
        (kdb-claude--clone-archive url))))
  (let* ((archive (kdb-claude--ensure-archive))
         (config (kdb-claude--config-dir))
         (settings (expand-file-name "settings.json" config))
         (memory (expand-file-name "CLAUDE.md" config))
         (note (format kdb-claude--archive-note archive))
         (done (list (format "Archive: %s" archive)))
         cmds)
    (if (kdb-claude--git-remote archive)
        (push (format "Archive remote: %s" (kdb-claude--git-remote archive)) done)
      (let ((url (read-string "Private git remote to back up the archive (URL, RET = skip): ")))
        (if (string-empty-p url)
            (push "Archive remote: none (local only)" done)
          (let ((default-directory archive))
            (call-process "git" nil nil nil "remote" "add" "origin" url))
          (push (format "Archive remote: %s (push with C-c l S)" url) done))))
    (push (if (kdb-claude--merge-settings settings archive)
              "settings.json: transcripts kept, archive readable (updated)"
            "settings.json: already set")
          done)
    (if (and (file-exists-p memory)
             (with-temp-buffer (insert-file-contents memory)
                               (or (search-forward archive nil t)
                                   (search-forward (abbreviate-file-name archive) nil t))))
        (push "CLAUDE.md: already mentions the archive" done)
      (make-directory config t)
      (write-region (concat "\n" note) nil memory t 'silent)
      (push "CLAUDE.md: archive note added" done))
    (cond ((executable-find "claude-agent-acp")
           (push "ACP adapter: installed" done))
          ((not (executable-find "npm"))
           (push (format "ACP adapter: MISSING, install node, then npm install -g %s"
                         kdb-claude--acp-package)
                 done))
          ((y-or-n-p "Install the ACP adapter with npm? ")
           (push (format "npm install -g %s" kdb-claude--acp-package) cmds)))
    (if (with-temp-buffer (insert-file-contents settings)
                          (search-forward "\"emacs-skills@" nil t))
        (push "emacs-skills: installed" done)
      (when (y-or-n-p "Install the emacs-skills plugin (lets Claude open files in Emacs)? ")
      (setq cmds (append cmds
                         '("claude plugin marketplace add xenodium/emacs-skills"
                           "claude plugin install emacs-skills@xenodium-emacs-skills")))))
    (when cmds
      ;; A pipe, not a pty: on a pty the claude CLI draws a TUI whose
      ;; cursor codes show up raw in the compilation buffer
      (let ((process-connection-type nil))
        (compile (mapconcat #'identity cmds " && "))))
    (message "Claude setup: %s" (mapconcat #'identity (nreverse done) "; "))))

;;; ============================================================
;;; Ask & Resume
;;; ============================================================

;;;###autoload
(defun kdb-claude-ask-archive (question)
  "Ask Claude QUESTION about past sessions; it searches the archive to answer."
  (interactive (list (kdb-claude--read "Ask past sessions: ")))
  (require 'init-claude-workflow)
  (kdb-claude-sync-code-sessions-async)
  (kdb-claude--start-with
   (kdb-claude--ensure-archive)
   (concat "This directory archives past Claude sessions as org files "
           "(code-sessions/, desktop/).  Search them with Grep to answer, "
           "citing the files you used.  Don't modify anything.\n\n" question)))

;;;###autoload
(defun kdb-claude-resume-archived (file)
  "Continue the session archived in org FILE.
A Claude Code session resumes in its own directory.  Anything else (an
imported claude.ai chat, or a session whose directory is gone) starts a
new session in a project you pick that reads FILE first and carries on."
  (interactive
   (list (if (and buffer-file-name
                  (kdb-claude--path-within-p buffer-file-name (kdb-claude--ensure-archive)))
             buffer-file-name
           (read-file-name "Archived session: " (kdb-claude--ensure-archive)))))
  (require 'init-claude-workflow)
  (let ((source (kdb-claude--org-keyword file "SOURCE"))
        (cwd (kdb-claude--org-keyword file "CWD")))
    (if (and source cwd (file-directory-p cwd))
        (kdb-claude--start-with (file-name-as-directory cwd) nil (file-name-base source))
      (let* ((dir (kdb-claude-read-directory "Continue in project: "))
             (ask (kdb-claude--read (format "Continue \"%s\" with (RET = recap): "
                                       (kdb-claude--org-title file)))))
        (kdb-claude--start-with
         dir
         (format "Earlier conversation, archived at %s.  Read it first, then %s"
                 (abbreviate-file-name file)
                 (if (string-empty-p ask)
                     "briefly recap where we left off and what's still open."
                   (concat "continue from it: " ask))))))))

(provide 'init-claude)
;;; init-claude.el ends here
