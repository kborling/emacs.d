;;; claude-sync-test.el --- Archive sync skips unreadable transcripts -*- lexical-binding: t -*-

;; emacs --batch -l early-init.el -l init.el -l test/claude-sync-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'init-claude)

;; The history's saved caches go to a scratch file, not var/.
(setq kdb-claude-history-cache-file (make-temp-file "claude-history-cache" nil ".eld"))

(defun test-jsonl (dir name text)
  (make-directory dir t)
  (with-temp-file (expand-file-name (concat name ".jsonl") dir)
    (insert (json-serialize `((type . "user")
                              (message . ((role . "user") (content . ,text)))
                              (cwd . "/tmp/x")))
            "\n")))

(ert-deftest sync-skips-unreadable-transcript ()
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root))
         (archive (expand-file-name "archive/" root))
         (convert (symbol-function 'kdb-claude--jsonl-to-org))
         msgs)
    (test-jsonl (expand-file-name "-proj-a/" projects) "s1" "first session")
    (test-jsonl (expand-file-name "-proj-a/" projects) "s2" "unreadable one")
    (test-jsonl (expand-file-name "-proj-b/" projects) "s3" "third session")
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--jsonl-to-org)
               (lambda (jsonl org &rest more)
                 (if (string-match-p "/s2\\.jsonl\\'" jsonl)
                     (signal 'file-missing (list "Opening input file" "No such file or directory" jsonl))
                   (apply convert jsonl org more))))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (car (push (apply #'format fmt args) msgs)))))
      (should (equal (kdb-claude-sync-code-sessions)
                     "Synced 2 Claude Code sessions (1 unreadable, skipped)"))
      (should (seq-find (lambda (m) (string-match-p "\\`Skipped .*/s2\\.jsonl: " m)) msgs))
      (should (file-exists-p (expand-file-name "code-sessions/-proj-a/s1.org" archive)))
      (should (file-exists-p (expand-file-name "code-sessions/-proj-b/s3.org" archive)))
      (should-not (file-exists-p (expand-file-name "code-sessions/-proj-a/s2.org" archive)))
      (with-temp-buffer
        (insert-file-contents (expand-file-name "code-sessions/-proj-b/s3.org" archive))
        (should (string-match-p "third session" (buffer-string))))
      ;; Converted ones are up to date; the unreadable one is retried each sync.
      (should (equal (kdb-claude-sync-code-sessions)
                     "Synced 0 Claude Code sessions (1 unreadable, skipped)"))
      ;; Nothing skipped: the plain message.
      (delete-file (expand-file-name "-proj-a/s2.jsonl" projects))
      (should (equal (kdb-claude-sync-code-sessions) "Synced 0 Claude Code sessions")))
    (delete-directory root t)))

(ert-deftest sync-skips-unlistable-project-dir ()
  (skip-unless (not (eq system-type 'windows-nt)))
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root))
         (archive (expand-file-name "archive/" root))
         (locked (expand-file-name "-proj-locked/" projects)))
    (test-jsonl (expand-file-name "-proj-a/" projects) "s1" "readable")
    (test-jsonl locked "s2" "can't even list this dir")
    (set-file-modes locked #o000)
    (unwind-protect
        (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
                  ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive)))
          (should (equal (kdb-claude-sync-code-sessions) "Synced 1 Claude Code sessions"))
          (should (file-exists-p (expand-file-name "code-sessions/-proj-a/s1.org" archive))))
      (set-file-modes locked #o755)
      (delete-directory root t))))

(ert-deftest sync-other-errors-still-surface ()
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root)))
    (test-jsonl (expand-file-name "-proj-a/" projects) "s1" "x")
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () (expand-file-name "archive/" root)))
              ((symbol-function 'kdb-claude--jsonl-to-org) (lambda (&rest _) (error "Converter bug"))))
      (should-error (kdb-claude-sync-code-sessions)))
    (delete-directory root t)))

;;; Paths too long for Windows Emacs

(defvar test-ps-sources nil "Source paths the fake PowerShell was asked to copy.")

(defun test-fake-powershell (start end program &rest _)
  "Stand-in for PowerShell: run the generated copy script with `copy-file'."
  (should (equal program "powershell"))
  (let ((script (buffer-substring-no-properties start end)))
    (should (string-match-p "\\`[[:ascii:]]*\\'" script))   ; ASCII whatever the code page
    (dolist (line (split-string script "\n" t))
      (when (string-match "Copy((d '\\([^']*\\)'), (d '\\([^']*\\)')" line)
        (let ((src (decode-coding-string (base64-decode-string (match-string 1 line)) 'utf-8))
              (dst (decode-coding-string (base64-decode-string (match-string 2 line)) 'utf-8)))
          (push src test-ps-sources)
          (should (string-prefix-p "\\\\?\\" src))
          (copy-file (subst-char-in-string ?\\ ?/ (string-remove-prefix "\\\\?\\" src)) dst t t)))))
  0)

(defmacro test-with-long-paths (&rest body)
  "Run BODY with ROOT, PROJECTS, ARCHIVE and a 100-char project name LONG,
under a path limit that makes LONG's transcripts too long to open."
  `(let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
          (projects (expand-file-name "projects/" root))
          (archive (expand-file-name "archive/" root))
          (long (concat "-C--Users-k-OneDrive---Example-Company-ñ-"
                        (make-string 59 ?x)))
          (kdb-claude--max-path (+ (length root) 100))
          (test-ps-sources nil)
          (temps-before (directory-files temporary-file-directory nil "\\`claude-long")))
     (unwind-protect
         (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
                   ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive)))
           ,@body
           (should (equal (directory-files temporary-file-directory nil "\\`claude-long")
                          temps-before)))
       (delete-directory root t))))

(ert-deftest sync-copies-long-path-transcripts ()
  (test-with-long-paths
   (test-jsonl (expand-file-name long projects) "s1" "long path session")
   (test-jsonl (expand-file-name "-a/" projects) "s2" "short path session")
   (should (kdb-claude--path-too-long-p (expand-file-name (concat long "/s1.jsonl") projects)))
   (should-not (kdb-claude--path-too-long-p (expand-file-name "-a/s2.jsonl" projects)))
   (cl-letf (((symbol-function 'call-process-region) #'test-fake-powershell))
     (should (equal (kdb-claude-sync-code-sessions) "Synced 2 Claude Code sessions"))
     ;; Only the long one went through PowerShell, by its \\?\ name.
     (should (equal (length test-ps-sources) 1))
     (should (string-suffix-p "\\s1.jsonl" (car test-ps-sources)))
     (let ((org (car (directory-files-recursively (expand-file-name "code-sessions/" archive)
                                                  "\\`s1\\.org\\'"))))
       ;; Shortened directory (40 chars + hash), same file name, so history
       ;; and resume (by session id) still work; SOURCE is the original.
       (should (string-match-p "/-C--Users-k-OneDrive---Example-Company-ñ-[0-9a-f]\\{8\\}/s1\\.org\\'" org))
       (should-not (kdb-claude--path-too-long-p org))
       (should (equal (kdb-claude--org-keyword org "SOURCE")
                      (expand-file-name (concat long "/s1.jsonl") projects)))
       (with-temp-buffer
         (insert-file-contents org)
         (should (string-match-p "long path session" (buffer-string)))))
     ;; The copy kept the mtime, so an unchanged transcript isn't reconverted.
     (should (equal (kdb-claude-sync-code-sessions) "Synced 0 Claude Code sessions")))))

(ert-deftest sync-long-path-copy-failure-is-skipped ()
  (test-with-long-paths
   (test-jsonl (expand-file-name long projects) "s1" "long")
   (test-jsonl (expand-file-name "-a/" projects) "s2" "short")
   (dolist (fail (list (lambda (&rest _) 1)                                   ; copy failed
                       (lambda (&rest _) (signal 'file-missing '("Searching for program" "powershell")))))
     (cl-letf (((symbol-function 'call-process-region) fail))
       (should (string-match-p "(1 unreadable, skipped)\\'" (kdb-claude-sync-code-sessions)))))
   (should (file-exists-p (expand-file-name "code-sessions/-a/s2.org" archive)))))

(ert-deftest sync-long-path-real-powershell ()
  "On Windows: copy a transcript whose path really is over MAX_PATH."
  (skip-unless (eq system-type 'windows-nt))
  (let* ((root (file-name-as-directory (make-temp-file "claude-long-test" t)))
         (dir (expand-file-name (make-string 240 ?d) root))
         (file (expand-file-name "s1.jsonl" dir))
         (out (file-name-as-directory (make-temp-file "claude-long-out" t)))
         (win (lambda (f) (concat "\\\\?\\" (subst-char-in-string ?/ ?\\ f)))))
    (unwind-protect
        (progn
          (should (> (length file) 260))
          (should (zerop (call-process
                          "powershell" nil nil nil "-NoProfile" "-NonInteractive" "-Command"
                          (format "[IO.Directory]::CreateDirectory('%s') | Out-Null; [IO.File]::WriteAllText('%s', 'hello ' + [char]0xF1, [Text.UTF8Encoding]::new($false)); [IO.File]::SetLastWriteTime('%s', [DateTime]'2020-01-02')"
                                  (funcall win dir) (funcall win file) (funcall win file)))))
          (let ((copy (cdr (assoc file (kdb-claude--copy-long-files (list file) out)))))
            (should copy)
            (should (equal (with-temp-buffer (insert-file-contents copy) (buffer-string)) "hello ñ"))
            (should (equal (format-time-string "%F" (file-attribute-modification-time
                                                     (file-attributes copy)))
                           "2020-01-02"))))
      (call-process "powershell" nil nil nil "-NoProfile" "-NonInteractive" "-Command"
                    (format "Remove-Item -LiteralPath '%s' -Recurse -Force" (funcall win root)))
      (delete-directory out t))))

;;; Session names and projects

(defun test-jsonl-lines (file &rest objs)
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (dolist (o objs) (insert (json-serialize o) "\n"))))

(defun test-convert (&rest objs)
  "Convert OBJS as a transcript; return the org header alist."
  (let* ((dir (file-name-as-directory (make-temp-file "conv" t)))
         (jsonl (expand-file-name "s.jsonl" dir))
         (org (expand-file-name "s.org" dir)))
    (apply #'test-jsonl-lines jsonl objs)
    (kdb-claude--jsonl-to-org jsonl org)
    (prog1 (kdb-claude--read-org-header org)
      (delete-directory dir t))))

(defun test-user (text &optional cwd branch client)
  `((type . "user") (message . ((role . "user") (content . ,text)))
    ,@(when cwd `((cwd . ,cwd))) ,@(when branch `((gitBranch . ,branch)))
    ,@(when client `((entrypoint . ,client)))))

(ert-deftest convert-uses-desktop-session-name ()
  ;; Claude Code rewrites the AI title as the session goes; the last wins.
  (let ((h (test-convert (test-user "first prompt")
                         '((type . "ai-title") (aiTitle . "Early title"))
                         '((type . "ai-title") (aiTitle . "Fix login redirect loop")))))
    (should (equal (cdr (assoc "TITLE" h)) "Fix login redirect loop")))
  ;; A name you gave it beats the AI title.
  (let ((h (test-convert (test-user "first prompt")
                         '((type . "ai-title") (aiTitle . "AI title"))
                         '((type . "custom-title") (customTitle . "My name for it")))))
    (should (equal (cdr (assoc "TITLE" h)) "My name for it")))
  ;; No title entries: the first prompt, as before.
  (should (equal (cdr (assoc "TITLE" (test-convert (test-user "just this prompt"))))
                 "just this prompt")))

(ert-deftest convert-title-is-one-line ()
  (should (equal (cdr (assoc "TITLE" (test-convert (test-user "x")
                                                   '((type . "custom-title") (customTitle . "Two\nlines\r\n")))))
                 "Two lines")))

(ert-deftest header-cache-sees-a-relabel-that-kept-the-mtime ()
  (let ((f (make-temp-file "session" nil ".org" "#+TITLE: t\n#+CLIENT: sdk-ts\n"))
        (time (time-subtract nil 3600)))
    (set-file-times f time)
    (should (equal (cdr (assoc "CLIENT" (kdb-claude--org-header f))) "sdk-ts"))
    ;; Reconverting keeps the transcript's mtime; the relabel changes the size.
    (with-temp-file f (insert "#+TITLE: t\n#+CLIENT: emacs\n"))
    (set-file-times f time)
    (should (equal (cdr (assoc "CLIENT" (kdb-claude--org-header f))) "emacs"))
    ;; A redraw after the sync keeps what it has read.
    (cl-letf (((symbol-function 'kdb-claude-sync-code-sessions-async) (lambda (cb &rest _) (funcall cb))))
      (with-temp-buffer (kdb-claude--history-refresh)))
    (should (gethash f kdb-claude--header-cache))
    (delete-file f)))

(ert-deftest convert-records-branch ()
  (let ((h (test-convert (test-user "a" "/tmp/x" "HEAD")
                         (test-user "b" "/tmp/x" "fix/login")
                         (test-user "c" "/tmp/x" "HEAD"))))
    (should (equal (cdr (assoc "BRANCH" h)) "fix/login")))
  (should-not (assoc "BRANCH" (test-convert (test-user "a" "/tmp/x" "HEAD")))))

(ert-deftest project-name-of-worktrees ()
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (repo (expand-file-name "example-repo/" root))
         (wt (expand-file-name "anywhere/brave-tesla-2a3f/" root)))
    (make-directory wt t)
    (make-directory (expand-file-name ".git/worktrees/brave-tesla-2a3f" repo) t)
    (with-temp-file (expand-file-name ".git" wt)
      (insert "gitdir: " repo ".git/worktrees/brave-tesla-2a3f\n"))
    ;; A live worktree: its main repository, wherever it lives.
    (should (equal (kdb-claude--project-name wt) "example-repo"))
    ;; Gone worktrees, by layout; Windows paths too.
    (should (equal (kdb-claude--project-name "/src/example-repo/.claude/worktrees/brave-tesla") "example-repo"))
    (should (equal (kdb-claude--project-name "C:\\Users\\k\\src\\example-repo\\.claude\\worktrees\\brave-tesla")
                   "example-repo"))
    (should (equal (kdb-claude--project-name "C:\\Users\\k\\.claude-worktrees\\example-repo\\brave-tesla")
                   "example-repo"))
    ;; Not a worktree: its own name.
    (should (equal (kdb-claude--project-name "/home/k/src/emacs.d/") "emacs.d"))
    (should (equal (cdr (assoc "PROJECT" (test-convert (test-user "x" (directory-file-name wt)))))
                   "example-repo"))
    (delete-directory root t)))

(ert-deftest sync-upgrades-old-archives-and-history-shows-project ()
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root))
         (archive (expand-file-name "archive/" root))
         (org (expand-file-name "code-sessions/-p/s1.org" archive)))
    (test-jsonl-lines (expand-file-name "-p/s1.jsonl" projects)
                      (test-user "hello" "/src/example-repo/.claude/worktrees/brave-tesla")
                      '((type . "ai-title") (aiTitle . "Fix login redirect loop")))
    ;; An archive written before #+PROJECT existed, newer than the transcript.
    (make-directory (file-name-directory org) t)
    (with-temp-file org (insert "#+TITLE: hello\n#+CWD: /src/example-repo/.claude/worktrees/brave-tesla\n\n"))
    (set-file-times org (time-add nil 3600))
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive)))
      (should (equal (kdb-claude-sync-code-sessions) "Synced 1 Claude Code sessions"))
      (should (equal (kdb-claude--org-keyword org "PROJECT") "example-repo"))
      (should (equal (kdb-claude-sync-code-sessions) "Synced 0 Claude Code sessions"))
      (let ((entry (car (kdb-claude--history-entries))))
        (should (equal (aref (cadr entry) 4) "example-repo"))
        (should (equal (aref (cadr entry) 1) "Fix login redirect loop"))))
    (delete-directory root t)))

(ert-deftest convert-killed-mid-write-keeps-old-org ()
  (let* ((dir (file-name-as-directory (make-temp-file "conv" t)))
         (jsonl (expand-file-name "s.jsonl" dir))
         (org (expand-file-name "s.org" dir))
         (write (symbol-function 'write-region)))
    (test-jsonl-lines jsonl (test-user "new prompt"))
    (with-temp-file org (insert "#+TITLE: old\n"))
    (set-file-times org (time-subtract nil 3600))
    (let ((before (file-attribute-modification-time (file-attributes org))))
      ;; Half the file reaches the disk, then the write dies.
      (cl-letf (((symbol-function 'write-region)
                 (lambda (start end file &rest more)
                   (apply write (substring (buffer-string) 0 5) end file more)
                   (signal 'file-error (list "Writing" "disk gone" file)))))
        (should-error (kdb-claude--jsonl-to-org jsonl org) :type 'file-error))
      (should (equal (with-temp-buffer (insert-file-contents org) (buffer-string)) "#+TITLE: old\n"))
      (should (time-equal-p (file-attribute-modification-time (file-attributes org)) before))
      (should-not (file-exists-p (concat org ".tmp"))))
    ;; A whole write replaces it, with the transcript's mtime.
    (kdb-claude--jsonl-to-org jsonl org)
    (should (equal (kdb-claude--org-keyword org "TITLE") "new prompt"))
    (should (time-equal-p (file-attribute-modification-time (file-attributes org))
                   (file-attribute-modification-time (file-attributes jsonl))))
    (delete-directory dir t)))

(ert-deftest archived-orgs-skip-git-and-tmp ()
  (let ((archive (file-name-as-directory (make-temp-file "archive" t))))
    (dolist (rel '("code-sessions/-p/a.org" "code-sessions/-p/b.org.tmp" ".git/x/stray.org"))
      (let ((f (expand-file-name rel archive)))
        (make-directory (file-name-directory f) t)
        (with-temp-file f (insert "#+TITLE: t\n"))))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive)))
      (should (equal (kdb-claude--archived-orgs)
                     (list (expand-file-name "code-sessions/-p/a.org" archive)))))
    (delete-directory archive t)))

(ert-deftest symbol-fonts-apply ()
  (kdb-apply-symbol-fonts))

;;; Telling sessions apart in history

(defun kdb-test--row (id)
  "Point on a tabulated-list row whose id is ID, in this buffer.
Not a stub: `tabulated-list-get-id' is inlined in compiled code."
  (let ((inhibit-read-only t)) (erase-buffer) (insert (propertize "row\n" 'tabulated-list-id id)))
  (goto-char (point-min)))

(ert-deftest history-kills-an-open-session-after-asking ()
  (with-temp-buffer
   (kdb-test--row "/archive/code-sessions/-p/abc-123.org")
  (let* ((session (generate-new-buffer "session"))
         (answer nil))
    (cl-letf (((symbol-function 'tabulated-list-print) #'ignore)
              ((symbol-function 'kdb-claude--live-sessions)
               (lambda () (when (buffer-live-p session) `(("abc-123" . ,session)))))
              ((symbol-function 'y-or-n-p) (lambda (_) answer)))
      (kdb-claude-history-kill)                         ; said no
      (should (buffer-live-p session))
      (setq answer t)
      (kdb-claude-history-kill)
      (should-not (buffer-live-p session))
      (should-error (kdb-claude-history-kill) :type 'user-error)))))  ; not open now

(ert-deftest history-shows-which-tab-and-branch ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (main (file-name-as-directory (make-temp-file "repo" t)))
         (wt (file-name-as-directory (make-temp-file "repo-feature" t)))
         (shown (generate-new-buffer "shown here"))
         (elsewhere (generate-new-buffer "in another tab"))
         (hidden (generate-new-buffer "in no tab")))
    (make-directory (expand-file-name ".git" main))                       ; a checkout
    (with-temp-file (expand-file-name ".git" wt) (insert "gitdir: x\n"))  ; a worktree
    (dolist (s `(("a" ,main "main") ("b" ,wt "feature") ("c" ,main "main") ("d" ,main "")))
      (make-directory (expand-file-name "code-sessions/-p/" archive) t)
      (with-temp-file (expand-file-name (concat "code-sessions/-p/" (car s) ".org") archive)
        (insert (format "#+TITLE: %s\n#+CWD: %s\n#+BRANCH: %s\n" (car s) (nth 1 s) (nth 2 s)))))
    (set-window-buffer (selected-window) shown)
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions)
               (lambda () `(("a" . ,shown) ("b" . ,elsewhere) ("c" . ,hidden))))
              ((symbol-function 'tab-bar-tabs)
               (lambda (&rest _) '((current-tab (name . "mine")) (tab (name . "api work")))))
              ((symbol-function 'agent-shell-attention--tab-displays-buffer-p)
               (lambda (tab buf) (and (equal (alist-get 'name tab) "api work") (eq buf elsewhere)))))
      (let ((tab-bar-mode t) (kdb-claude--history-filter nil))
        (should (seq-set-equal-p
                 (mapcar (lambda (e) (list (aref (cadr e) 0) (aref (cadr e) 5) (aref (cadr e) 1)))
                         (kdb-claude--history-entries))
                 '(("●" "main" "a") ("●" "⑂ feature" "b") ("●" "main" "c") ("" "" "d"))))
        ;; Which tab, under the list.
        (should (equal (mapcar #'kdb-claude--session-place (list shown elsewhere hidden))
                       '("● here" "● api work" "● no tab")))
        ;; The session the history opened over is still here, under it.
        (let ((kdb-claude--history-from hidden))
          (should (equal (kdb-claude--session-place hidden) "● here")))))
    (mapc #'kill-buffer (list shown elsewhere hidden))
    (dolist (d (list archive main wt)) (delete-directory d t))))

(ert-deftest convert-records-client-and-size ()
  (let ((h (test-convert (test-user "first" "/tmp/x" nil "cli")
                         (test-user "second" "/tmp/x" nil "cli"))))
    (should (equal (cdr (assoc "CLIENT" h)) "cli"))
    (should (equal (cdr (assoc "MESSAGES" h)) "2")))
  (should (equal (cdr (assoc "CLIENT" (test-convert (test-user "no client")))) "")))

(ert-deftest history-shows-where-sessions-came-from ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (write (lambda (rel text)
                  (let ((f (expand-file-name rel archive)))
                    (make-directory (file-name-directory f) t)
                    (with-temp-file f (insert text))
                    f))))
    (funcall write "code-sessions/-p/a.org" "#+TITLE: In the terminal\n#+CLIENT: cli\n#+PROJECT: app\n\n")
    (funcall write "code-sessions/-p/b.org" "#+TITLE: In Emacs\n#+CLIENT: emacs\n#+PROJECT: app\n\n")
    (funcall write "code-sessions/-p/f.org" "#+TITLE: A script\n#+CLIENT: sdk-ts\n#+PROJECT: app\n\n")
    (funcall write "code-sessions/-p/c.org" "#+TITLE: In Desktop\n#+CLIENT: claude-desktop\n#+PROJECT: app\n\n")
    (funcall write "code-sessions/-p/d.org" "#+TITLE: Something new\n#+CLIENT: future-client\n#+PROJECT: app\n\n")
    (funcall write "desktop/e.org" "#+TITLE: A chat\n#+DATE: 2026-04-19 02:32\n\n* You\n\nhi\n")
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) #'ignore))
      (let ((kdb-claude--history-filter nil)
            (rows (lambda () (mapcar (lambda (e) (list (kdb-claude--history-source (car e) (kdb-claude--org-header (car e)))
                                                       (aref (cadr e) 4) (aref (cadr e) 1)))
                                     (kdb-claude--history-entries)))))
        (should (seq-set-equal-p (funcall rows)
                                 '(("terminal" "app" "In the terminal") ("emacs" "app" "In Emacs")
                                   ("sdk" "app" "A script")
                                   ("desktop" "app" "In Desktop") ("future-client" "app" "Something new")
                                   ("chat" "" "A chat"))))
        ;; / narrows by source too, though it's no column.
        (let ((kdb-claude--history-filter "chat"))
          (should (equal (funcall rows) '(("chat" "" "A chat")))))
        (let ((kdb-claude--history-filter "desktop"))
          (should (equal (mapcar #'car (funcall rows)) '("desktop"))))))
    (delete-directory archive t)))

(ert-deftest history-preview-says-how-a-session-ended ()
  (let* ((header "#+TITLE: t\n#+CWD: /home/k/src/app\n#+BRANCH: fix/login\n#+MESSAGES: 14\n\n")
         (f (make-temp-file "session" nil ".org"
                            (concat header
                                    "* You\n\nWhy does the login page redirect forever?\n\n"
                                    "* Claude\n\nFixed it:   the reset token\nwasn't cleared.\n")))
         (asked (make-temp-file "session" nil ".org"
                                (concat header "* Claude\n\nDone.\n\n* You\n\nNow add a test for it\n")))
         (long (make-temp-file "session" nil ".org"
                               (concat "#+TITLE: t\n\n* You\n\nhi\n\n* Claude\n\n" (make-string 300 ?x) "\n")))
         ;; The last message is longer than the tail read first.
         (huge (make-temp-file "session" nil ".org"
                               (concat "#+TITLE: t\n\n* You\n\nwrite it all\n\n* Claude\n\nAll of it: "
                                       (make-string 30000 ?y) "\n"))))
    (with-temp-buffer
      (kdb-test--row f)
      (should (equal (kdb-claude--history-preview)
                     "Claude: Fixed it: the reset token wasn't cleared.  ·  14 messages  ·  fix/login  ·  /home/k/src/app")))
    ;; Ending on your prompt shows that.
    (should (equal (kdb-claude--last-message asked) "You: Now add a test for it"))
    ;; A long last message is cut to one short line.
    (should (= 140 (string-width (kdb-claude--last-message long))))
    (should (string-suffix-p "…" (kdb-claude--last-message long)))
    (should (string-prefix-p "Claude: All of it: yyy" (kdb-claude--last-message huge)))
    (mapc #'delete-file (list f asked long huge))))

(ert-deftest sync-labels-sessions-run-in-emacs ()
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root))
         (kdb-claude-archive-dir (expand-file-name "archive/" root))
         (archive kdb-claude-archive-dir)
         (org (lambda (id) (expand-file-name (format "code-sessions/-p/%s.org" id) archive))))
    (test-jsonl-lines (expand-file-name "-p/e1.jsonl" projects) (test-user "from emacs" "/tmp/x" nil "sdk-ts"))
    (test-jsonl-lines (expand-file-name "-p/s1.jsonl" projects) (test-user "a script" "/tmp/x" nil "sdk-ts"))
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive)))
      ;; Synced before Emacs noted e1: both look like any SDK program.
      (kdb-claude-sync-code-sessions)
      (should (equal (kdb-claude--org-keyword (funcall org "e1") "CLIENT") "sdk-ts"))
      ;; Noted once, however often its prompt comes back.
      (dotimes (_ 3) (kdb-claude--note-emacs-session "e1"))
      (should (equal (kdb-claude--emacs-session-ids) '("e1")))
      ;; The next sync relabels it, though its transcript didn't change.
      (should (equal (kdb-claude-sync-code-sessions) "Synced 1 Claude Code sessions"))
      (should (equal (kdb-claude--org-keyword (funcall org "e1") "CLIENT") "emacs"))
      (should (equal (kdb-claude--org-keyword (funcall org "s1") "CLIENT") "sdk-ts"))
      (should (equal (kdb-claude-sync-code-sessions) "Synced 0 Claude Code sessions")))
    (delete-directory root t)))

(ert-deftest recent-sessions-newest-first-open-on-top ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (code (expand-file-name "code-sessions/-p/" archive))  ; where sync puts them
         resumed gone)
    (make-directory code t)
    (cl-flet ((session (id title updated &optional client cwd)
                (with-temp-file (expand-file-name (concat id ".org") code)
                  (insert (format "#+TITLE: %s\n#+UPDATED: %s\n#+CWD: %s\n#+CLIENT: %s\n#+BRANCH: main\n"
                                  title updated (or cwd "/home/me/api") (or client "cli"))))))
      (session "old" "Old work" "2026-01-01 10:00")
      (session "new" "New work" "2026-03-01 10:00")
      (session "open" "Open one" "2025-12-01 10:00")
      (session "oneshot" "Reply with a title" "2026-03-02 10:00" "sdk-cli")
      (session "scratch" "Test run" "2026-03-03 10:00" "cli" temporary-file-directory)
      (session "dup" "New work" "2026-02-01 10:00"))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) (lambda () (list (cons "open" 'buf))))
              ((symbol-function 'kdb-claude-sync-code-sessions-async) #'ignore)
              ((symbol-function 'kdb-claude-resume-archived) (lambda (f) (setq resumed f)))
              ((symbol-function 'kdb-claude--goto-session) (lambda (b) (setq gone b))))
      (let ((cands (kdb-claude--recent-candidates)))
        ;; Open first, then newest; one-shots and temp-folder sessions left out;
        ;; a repeated title gets a number.
        (should (equal (mapcar (lambda (c) (file-name-base (cdr c))) cands)
                       '("open" "new" "dup" "old")))
        (should (string-match-p "\\`api +New work\\'" (car (nth 1 cands))))
        (should (string-suffix-p "<2>" (car (nth 2 cands))))
        (should (string-match-p "\\`● no tab .*terminal  main  /home/me/api\\'"
                                (get-text-property 0 'kdb-annotation (car (nth 0 cands)))))
        ;; Picking: an archived one resumes; an open one is gone to.
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (car (nth 1 cands)))))
          (kdb-claude-recent))
        (should (equal (file-name-base resumed) "new"))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (car (nth 0 cands)))))
          (kdb-claude-recent))
        (should (eq gone 'buf))))
    (delete-directory archive t)))

(ert-deftest path-within-by-name ()
  ;; By name, so it holds where `file-equal-p' finds any two folders equal.
  (should (kdb-claude--path-within-p "/home/me/api/src" "/home/me/api/"))
  (should (kdb-claude--path-within-p "/home/me/api/" "/home/me/api"))
  (should-not (kdb-claude--path-within-p "/home/me/" "/home/me/api/"))      ; a parent isn't within
  (should-not (kdb-claude--path-within-p "/home/me/apiary/" "/home/me/api/"))
  (let ((system-type 'windows-nt))
    (should (kdb-claude--path-within-p "/Home/Me/API/" "/home/me/api/")))
  (let ((system-type 'gnu/linux))
    (should-not (kdb-claude--path-within-p "/Home/Me/API/" "/home/me/api/"))))

(ert-deftest history-copy-id-and-open-in-desktop ()
  (let* ((root (file-name-as-directory (make-temp-file "hist" t)))
         (code (expand-file-name "s.org" root))
         (chat (expand-file-name "c.org" root))
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         opened live)
    (with-temp-file code
      (insert "#+TITLE: Work\n#+SOURCE: /x/projects/-p/abc-123.jsonl\n#+CWD: " root "\n"))
    (with-temp-file chat (insert "#+TITLE: A chat\n#+DATE: 2026-01-01 10:00\n"))
    (with-temp-buffer
    (cl-letf (((symbol-function 'kdb-claude--live-sessions) (lambda () live))
              ((symbol-function 'kdb-claude--open-in-desktop) (lambda (id dir) (setq opened (list id dir)))))
      (kdb-test--row code)
      (kdb-claude-history-copy-id)
      (should (equal (current-kill 0) "abc-123"))
      (kdb-claude-history-open-in-desktop)
      (should (equal opened (list "abc-123" root)))
      ;; Open in Emacs: Claude won't take it, so say how to share it instead.
      (setq live (list (cons "abc-123" (current-buffer))) opened nil)
      (should-error (kdb-claude-history-open-in-desktop) :type 'user-error)
      (should-not opened)
      ;; An imported chat has no id.
      (kdb-test--row chat)
      (setq live nil)
      (should-error (kdb-claude-history-copy-id) :type 'user-error)
      (should-error (kdb-claude-history-open-in-desktop) :type 'user-error)))
    ;; On Windows, through the shell, from the session's folder.
    (let ((system-type 'windows-nt) ran)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "C:/bin/claude.exe"))
                ((symbol-function 'w32-shell-execute)
                 (lambda (&rest args) (setq ran (cons default-directory args)))))
        (kdb-claude--open-in-desktop "abc-123" root))
      (should (equal ran (list root "open" "C:/bin/claude.exe" "--desktop --resume abc-123"))))
    (delete-directory root t)))

(ert-deftest session-title-name-and-transcript ()
  (require 'init-claude-workflow)
  (require 'agent-shell)
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (projects (expand-file-name "projects/" root))
         (archive (file-name-as-directory (expand-file-name "archive" root)))
         (api (file-name-as-directory (expand-file-name "api" root)))
         (jsonl (expand-file-name "-x-api/sess-1.jsonl" projects))
         (shell (generate-new-buffer "Claude Agent @ api")))
    (make-directory api t)
    (make-directory archive t)
    (test-jsonl-lines jsonl
                      `((type . "user") (cwd . ,api) (message . ((role . "user") (content . "Earlier question"))))
                      '((type . "assistant") (message . ((role . "assistant") (content . "Earlier answer")))))
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'agent-shell-session-id) (lambda (&rest _) "sess-1")))
      (should (equal (kdb-claude--session-jsonl "sess-1") jsonl))
      (with-current-buffer shell
        (setq default-directory api)
        (setq-local agent-shell--state (list (cons :session (list (cons :title nil))))))
      (cl-flet ((title (s) (with-current-buffer shell
                             (map-put! (map-elt agent-shell--state :session) :title s))))
        ;; No title yet: left alone.
        (kdb-claude--name-session shell)
        (should (equal (buffer-name shell) "Claude Agent @ api"))
        ;; Claude titles it; its viewport follows the new name.
        (let ((viewport (get-buffer-create (concat "Claude Agent @ api" agent-shell-viewport--suffix))))
          (title "Fix flaky parser test")
          (kdb-claude--name-session shell)
          (should (equal (buffer-name shell) "Fix flaky parser test"))
          (should (equal (buffer-name viewport) (concat "Fix flaky parser test" agent-shell-viewport--suffix)))
          (kill-buffer viewport))
        ;; Same title next turn: unchanged, no <2>.
        (kdb-claude--name-session shell)
        (should (equal (buffer-name shell) "Fix flaky parser test"))
        ;; /rename: the name follows.
        (title "Parser work")
        (kdb-claude--name-session shell)
        (should (equal (buffer-name shell) "Parser work"))
        ;; A name you chose stays, whatever the title does.
        (with-current-buffer shell (rename-buffer "my parser session"))
        (title "Something else")
        (kdb-claude--name-session shell)
        (should (equal (buffer-name shell) "my parser session")))
      ;; The whole conversation, from before a resume too, as org beside it.
      (with-current-buffer shell
        (setq major-mode 'agent-shell-mode)
        (kdb-claude-transcript))
      (let ((org (window-buffer (selected-window))))
        (with-current-buffer org
          (should (derived-mode-p 'org-mode))
          (should buffer-read-only)
          (should (string-match-p "Earlier question" (buffer-string)))
          (should (string-match-p "Earlier answer" (buffer-string))))
        (kill-buffer org)))
    (kill-buffer shell)
    (delete-directory root t)))

(ert-deftest new-session-in-any-folder ()
  (require 'init-claude-workflow)
  (let* ((root (file-name-as-directory (make-temp-file "notes" t)))
         asked started)
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (prompt &rest _) (setq asked prompt) (directory-file-name root)))
              ((symbol-function 'kdb-claude--start-on-branch) (lambda (dir) (setq started dir))))
      ;; C-c l p: Emacs's own folder prompt; a session there, project or not.
      (call-interactively #'kdb-claude-new-in-folder)
      (should (equal asked "Start Claude in: "))
      (should (equal started root)))
    (delete-directory root t)))

;;; Doing less on a big archive

(ert-deftest sync-reads-client-only-until-upgraded ()
  (let* ((root (file-name-as-directory (make-temp-file "claude-sync" t)))
         (projects (expand-file-name "projects/" root))
         (archive (expand-file-name "archive/" root))
         (old (expand-file-name "code-sessions/-p/s0.org" archive))
         (keyword (symbol-function 'kdb-claude--org-keyword))
         reads)
    (make-directory (expand-file-name ".git" archive) t)
    (test-jsonl-lines (expand-file-name "-p/s0.jsonl" projects) (test-user "old" "/tmp/x" nil "cli"))
    (test-jsonl-lines (expand-file-name "-p/s1.jsonl" projects) (test-user "a" "/tmp/x" nil "cli"))
    (test-jsonl-lines (expand-file-name "-p/e1.jsonl" projects) (test-user "b" "/tmp/x" nil "sdk-ts"))
    ;; From before #+CLIENT, and newer than its transcript.
    (make-directory (file-name-directory old) t)
    (with-temp-file old (insert "#+TITLE: old\n\n"))
    (set-file-times old (time-add nil 3600))
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects))
              ((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--emacs-session-ids) (lambda () '("e1")))
              ((symbol-function 'kdb-claude--org-keyword)
               (lambda (file kw)
                 (when (equal kw "CLIENT") (push (file-name-base file) reads))
                 (funcall keyword file kw))))
      ;; First sync in this clone: every org checked, the old one upgraded.
      (should (equal (kdb-claude-sync-code-sessions) "Synced 3 Claude Code sessions"))
      (should (equal (funcall keyword old "CLIENT") "cli"))
      ;; Then only Emacs sessions' CLIENT is read.
      (setq reads nil)
      (should (equal (kdb-claude-sync-code-sessions) "Synced 0 Claude Code sessions"))
      (should (equal reads '("e1"))))
    (delete-directory root t)))

(ert-deftest recent-reads-only-the-newest-headers ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (code (expand-file-name "code-sessions/-p/" archive))  ; where sync puts them
         (kdb-claude-recent-count 3)
         (header (symbol-function 'kdb-claude--read-org-header))
         (read 0))
    (make-directory code t)
    ;; 40 sessions a minute apart, s39 newest; s30 to s39 are one-shots.
    (dotimes (i 40)
      (let ((f (expand-file-name (format "s%02d.org" i) code))
            (time (time-subtract nil (* 60 (- 40 i)))))
        (with-temp-file f
          (insert (format "#+TITLE: t%d\n#+DATE: %s\n#+CLIENT: %s\n" i
                          (format-time-string "%Y-%m-%d %H:%M" time) (if (>= i 30) "sdk-cli" "cli"))))
        (set-file-times f time)))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) (lambda () '(("s00" . buf))))
              ((symbol-function 'kdb-claude--read-org-header)
               (lambda (f) (cl-incf read) (funcall header f))))
      ;; The open one, however old, then the newest that aren't one-shots.
      (should (equal (mapcar (lambda (c) (file-name-base (cdr c))) (kdb-claude--recent-candidates))
                     '("s00" "s29" "s28" "s27")))
      ;; Read: the open one, the 10 one-shots and the 3 kept, no more.
      (should (= read 14)))
    (delete-directory archive t)))

(ert-deftest desktop-chat-mtime-is-its-last-activity ()
  (let ((archive (file-name-as-directory (make-temp-file "archive" t))))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--find-export-dir) (lambda () archive))
              ((symbol-function 'kdb-claude--parse-conversations)
               (lambda (_) '(((uuid . "c1") (name . "A chat")
                              (created_at . "2026-04-01T10:00:00.000000Z")
                              (updated_at . "2026-04-19T02:32:10.123456Z"))))))
      (kdb-claude-sync-desktop))
    (should (< (abs (float-time
                     (time-subtract (file-attribute-modification-time
                                     (file-attributes (expand-file-name "desktop/c1.org" archive)))
                                    (encode-time (iso8601-parse "2026-04-19T02:32:10Z")))))
               1))
    (delete-directory archive t)))

(ert-deftest transcript-found-right-under-a-project-only ()
  (let ((projects (file-name-as-directory (make-temp-file "projects" t))))
    (test-jsonl (expand-file-name "-p/" projects) "top" "x")
    (test-jsonl (expand-file-name "-p/top/subagents/" projects) "deep" "x")
    (cl-letf (((symbol-function 'kdb-claude--projects-dir) (lambda () projects)))
      (should (equal (kdb-claude--session-jsonl "top") (expand-file-name "-p/top.jsonl" projects)))
      (should-not (kdb-claude--session-jsonl "deep"))
      (should-not (kdb-claude--session-jsonl "none")))
    (delete-directory projects t)))

(ert-deftest archive-file-leaves-room-for-its-tmp ()
  (let* ((dest (expand-file-name "/a/code-sessions/"))
         (project (concat "-p-" (make-string 57 ?x)))
         (id (make-string 36 ?i))
         (plain (expand-file-name (format "%s/%s.org" project id) dest))
         ;; The org fits; the .tmp written before it doesn't.
         (kdb-claude--max-path (+ (length plain) 2))
         (org (kdb-claude--archive-file dest project id)))
    (should-not (equal org plain))
    (should-not (kdb-claude--path-too-long-p (concat org ".tmp")))))

(ert-deftest archive-commit-fails-loudly-but-not-on-nothing-new ()
  (skip-unless (executable-find "git"))
  (let* ((kdb-claude-archive-dir (file-name-as-directory (make-temp-file "archive" t)))
         (cfg (make-temp-file "gitconfig"))
         ;; No signing or hooks from your own git config.
         (process-environment (append (list (concat "GIT_CONFIG_GLOBAL=" cfg) "GIT_CONFIG_NOSYSTEM=1"
                                            "GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@example.com"
                                            "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@example.com")
                                      process-environment))
         (default-directory kdb-claude-archive-dir)
         (commits (lambda ()
                    (with-temp-buffer
                      (call-process "git" nil t nil "rev-list" "--count" "HEAD")
                      (string-to-number (buffer-string))))))
    (unwind-protect
        (progn
          (kdb-claude--ensure-archive)
          (should (= 1 (funcall commits)))
          (kdb-claude--commit-archive)                    ; nothing new: fine
          (should (= 1 (funcall commits)))
          (with-temp-file (expand-file-name "a.org" kdb-claude-archive-dir) (insert "x\n"))
          (kdb-claude--commit-archive)
          (should (= 2 (funcall commits)))
          ;; A stale lock: an error, so the batch sync exits non-zero.
          (with-temp-file (expand-file-name "b.org" kdb-claude-archive-dir) (insert "y\n"))
          (with-temp-file (expand-file-name ".git/index.lock" kdb-claude-archive-dir))
          (should-error (kdb-claude--commit-archive))
          (should (= 2 (funcall commits))))
      (delete-directory kdb-claude-archive-dir t)
      (delete-file cfg))))

(ert-deftest sync-failure-isnt-reported-as-pushed ()
  (dolist (status '(255 0))
    (let (sentinel pushed msgs kdb-claude--sync-process kdb-claude--sync-next kdb-claude--sync-next-commit)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args) (setq sentinel (plist-get args :sentinel)) 'sync))
                ((symbol-function 'process-live-p) #'ignore)
                ((symbol-function 'process-exit-status) (lambda (_) status))
                ((symbol-function 'kdb-claude--ensure-archive) (lambda () temporary-file-directory))
                ((symbol-function 'kdb-claude--push-archive) (lambda () (setq pushed t)))
                ((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
        (kdb-claude-sync)
        (funcall sentinel 'sync "exited\n")
        (should (eq pushed (zerop status)))
        (should (eq (zerop status)
                    (not (seq-find (lambda (m) (string-match-p "sync failed" m)) msgs))))))))

(ert-deftest print-filter-splits-only-when-a-line-ends ()
  (require 'init-claude-print)
  (let* ((buf (generate-new-buffer " *print test*"))
         (proc (make-pipe-process :name "print-test" :buffer buf :noquery t))
         (split (symbol-function 'split-string))
         (splits 0)
         lines)
    (with-current-buffer buf (setq kdb-claude-print--process proc))
    (cl-letf (((symbol-function 'kdb-claude-print--parse-line) (lambda (l) (push l lines)))
              ((symbol-function 'split-string) (lambda (&rest args) (cl-incf splits) (apply split args))))
      (dolist (chunk '("{\"a\":" "\"long" " line\"}\n{\"b\"" ":2}\n"))
        (kdb-claude-print--filter proc chunk)))
    (should (equal (nreverse lines) '("{\"a\":\"long line\"}" "{\"b\":2}")))
    (should (= splits 2))
    (delete-process proc)
    (kill-buffer buf)))
;; Two machines share the archive's remote: a push first brings in the other's
;; sessions, the Emacs session list line by line, prompt histories combined.
;; Any other conflict leaves the archive as it was, nothing pushed.
(ert-deftest archive-pulls-before-it-pushes ()
  (skip-unless (executable-find "git"))
  (let* ((root (file-name-as-directory (make-temp-file "archive-remote" t)))
         (remote (expand-file-name "remote.git" root))
         (a (expand-file-name "a/" root))
         (b (expand-file-name "b/" root))
         (git (lambda (dir &rest args)
                (let ((default-directory dir)) (apply #'call-process "git" nil nil nil args))))
         (head (lambda (dir) (let ((default-directory dir)) (car (process-lines "git" "rev-parse" "HEAD")))))
         (ring (lambda (&rest items)
                 (let ((r (make-ring 5))) (dolist (i (reverse items) r) (ring-insert r i)))))
         (write (lambda (dir file text)
                  (let ((f (expand-file-name file dir)))
                    (make-directory (file-name-directory f) t)
                    (with-temp-file f (insert text)))))
         (commit (lambda (dir msg) (funcall git dir "add" "-A") (funcall git dir "commit" "-q" "-m" msg)))
         (sync-b (lambda ()
                   (let ((kdb-claude-archive-dir b) result)
                     (kdb-claude--push-archive (lambda (ok) (setq result (list ok))))
                     (with-timeout (60 (error "Archive push never finished"))
                       (while (not result) (accept-process-output nil 0.1)))
                     (car result)))))
    (unwind-protect
        (progn
          (funcall git root "init" "-q" "--bare" remote)
          (dolist (dir (list a b))
            (funcall git root "clone" "-q" remote dir)
            (funcall git dir "config" "user.name" "t")
            (funcall git dir "config" "user.email" "t@t"))
          (funcall write a "agent-shell/emacs-sessions" "s1\n")
          (funcall write a "agent-shell/agent/history" (prin1-to-string (funcall ring "base")))
          (funcall commit a "a1")
          (funcall git a "push" "-q" "-u" "origin" "HEAD")
          (funcall git b "pull" "-q")
          ;; Each machine syncs a session of its own and changes the shared files.
          (funcall write a "code-sessions/p/a.org" "a\n")
          (funcall write a "agent-shell/emacs-sessions" "s1\ns2\n")
          (funcall write a "agent-shell/agent/history" (prin1-to-string (funcall ring "from a" "base")))
          (funcall commit a "a2")
          (funcall git a "push" "-q")
          (funcall write b "code-sessions/p/b.org" "b\n")
          (funcall write b "agent-shell/emacs-sessions" "s1\ns3\n")
          (funcall write b "agent-shell/agent/history" (prin1-to-string (funcall ring "from b" "base")))
          (funcall commit b "b1")
          (should (funcall sync-b))
          (funcall git a "pull" "-q")
          (should (file-exists-p (expand-file-name "code-sessions/p/b.org" a)))
          (should (file-exists-p (expand-file-name "code-sessions/p/a.org" b)))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "agent-shell/emacs-sessions" a))
            (should (equal (sort (split-string (buffer-string)) #'string<) '("s1" "s2" "s3"))))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "agent-shell/agent/history" a))
            (should (equal (ring-elements (read (current-buffer))) '("from b" "base" "from a"))))
          ;; Both changed the same session: no push, B as it was.
          (funcall write a "code-sessions/p/a.org" "a, edited on a\n")
          (funcall commit a "a3")
          (funcall git a "push" "-q")
          (funcall write b "code-sessions/p/a.org" "a, edited on b\n")
          (funcall commit b "b2")
          (let ((before (funcall head b)))
            (should-not (funcall sync-b))
            (should (equal (funcall head b) before))
            (should-not (file-exists-p (expand-file-name ".git/MERGE_HEAD" b)))))
      (delete-directory root t))))

;; Sessions in one project told apart by the last thing asked that says something.
(ert-deftest history-shows-the-last-prompt-that-says-something ()
  (let ((f (make-temp-file "session" nil ".org"
                           (concat "#+TITLE: t\n\n"
                                   "* You\n\nWhy does the login page\nredirect forever?\n\n"
                                   "* Claude\n\nFixed.\n\n"
                                   "* You\n\n<task-notification>done</task-notification>\n\n"
                                   "* You\n\n[Message from Claude session x] all green\n\n"
                                   "* You\n\nyes, push it\n\n* Claude\n\nPushed.\n")))
        (none (make-temp-file "session" nil ".org" "#+TITLE: t\n\n* You\n\nok\n")))
    (should (equal (kdb-claude--last-prompt f) "Why does the login page redirect forever?"))
    (should-not (kdb-claude--last-prompt none))
    (mapc #'delete-file (list f none))))

(ert-deftest history-when-is-short-and-sorts-by-the-full-time ()
  (let* ((year (format-time-string "%Y"))
         (now (kdb-claude--history-when (concat year "-03-05 09:07")))
         (old (kdb-claude--history-when "2019-12-31 23:59")))
    (should (equal now "Mar 05 09:07"))
    (should (equal old "2019-12-31"))
    (should (kdb-claude--history-sort-when (list 'a (vector "" "" "" old)) (list 'b (vector "" "" "" now))))
    (should-not (kdb-claude--history-sort-when (list 'b (vector "" "" "" now)) (list 'a (vector "" "" "" old))))))

;; s narrows the list to the sessions mentioning something, by title; RET
;; opens one at the first mention.
(ert-deftest history-search-narrows-to-sessions-and-opens-at-the-mention ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (write (lambda (name title text)
                  (let ((f (expand-file-name (concat "code-sessions/-p/" name ".org") archive)))
                    (make-directory (file-name-directory f) t)
                    (with-temp-file f (insert "#+TITLE: " title "\n\n* You\n\n" text "\n"))
                    f)))
         (hit (funcall write "a" "Login bug" "the Redirect loop again, on login"))
         (_miss (funcall write "b" "Styling" "make the header blue please")))
    ;; By ripgrep where it's installed, else by reading the sessions here.
    (dolist (rg (delete-dups (list (executable-find "rg") nil)))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) #'ignore)
              ((symbol-function 'kdb-claude--read) (lambda (&rest _) "redirect loop"))
              ((symbol-function 'executable-find)
               (let ((real (symbol-function 'executable-find)))
                 (lambda (name &rest args) (if (equal name "rg") rg (apply real name args))))))
      (with-temp-buffer
        (kdb-claude-history-mode)
        (call-interactively #'kdb-claude-history-search)
        (should (equal (mapcar (lambda (e) (aref (cadr e) 1)) (kdb-claude--history-entries))
                       '("Login bug")))
        (goto-char (point-min))
        (forward-line 1)                                  ; past the column names
        (should (equal (tabulated-list-get-id) hit))
        (kdb-claude-history-open)
        (should (equal (buffer-file-name) hit))
        (should (looking-at "Redirect loop"))
        (kill-buffer))))
    (delete-directory archive t)))

;; The columns fill the window: title and last asked share what the others leave.
(ert-deftest history-columns-fill-the-window ()
  (dolist (width '(120 160 240))
    (let* ((cols (kdb-claude--history-columns width))
           (fixed (seq-reduce #'+ (mapcar (lambda (c) (nth 1 c)) cols) 0)))
      ;; Every column but the last (Branch, the rest of the line) with a space after it.
      (should (= (+ fixed (1- (length cols)) 20) width))
      (should (< (nth 1 (aref cols 1)) (nth 1 (aref cols 2))))))
  ;; Too narrow: the text columns keep a usable width.
  (should (>= (+ (nth 1 (aref (kdb-claude--history-columns 40) 1))
                 (nth 1 (aref (kdb-claude--history-columns 40) 2)))
              60))
  ;; The column names head the list; the keys stay in the header line.
  (let ((archive (file-name-as-directory (make-temp-file "archive" t))))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) #'ignore))
      (with-temp-buffer
        (kdb-claude-history-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (kdb-claude--history-fit (selected-window))
        (goto-char (point-min))
        (should (looking-at-p ".*Title.*Last asked.*When.*Project.*Branch"))
        (should (string-match-p "open" (format "%s" header-line-format)))))
    (delete-directory archive t)))

;; The column names are spaces, not :align-to (which NEO Emacs doesn't place):
;; each starts where its column does, and they span the window.
(ert-deftest history-heading-lines-up-with-the-rows ()
  (let ((archive (file-name-as-directory (make-temp-file "archive" t))))
    (make-directory (expand-file-name "code-sessions/-p/" archive) t)
    (with-temp-file (expand-file-name "code-sessions/-p/a.org" archive)
      (insert "#+TITLE: A title\n#+PROJECT: app\n#+DATE: 2026-12-01 10:00\n\n"
              "* You\n\nWhy does the login page redirect forever?\n"))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) #'ignore)
              ((symbol-function 'window-body-width) (lambda (&rest _) 160)))
      (with-temp-buffer
        (kdb-claude-history-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (kdb-claude--history-fit (selected-window))
        (goto-char (point-min))
        (let ((head (buffer-substring-no-properties (point) (line-end-position)))
              (row (progn (forward-line 1) (buffer-substring-no-properties (point) (line-end-position)))))
          (should (= (string-width head) 160))
          (dolist (pair '(("Last asked" . "Why does") ("Project" . "app")))
            (should (= (string-match (car pair) head) (string-match (cdr pair) row)))))))
    (delete-directory archive t)))

;; A fresh Emacs reads the sessions only if they changed since the last one saved.
(ert-deftest history-caches-outlive-the-emacs ()
  (let* ((archive (file-name-as-directory (make-temp-file "archive" t)))
         (kdb-claude-history-cache-file (make-temp-file "cache" nil ".eld"))
         (kdb-claude--header-cache (make-hash-table :test #'equal))
         (kdb-claude--last-prompt-cache (make-hash-table :test #'equal))
         (kdb-claude--history-cache-loaded nil)
         (kdb-claude--history-cache-dirty nil)
         (reads 0))
    (make-directory (expand-file-name "code-sessions/-p/" archive) t)
    (dolist (n '("a" "b"))
      (with-temp-file (expand-file-name (format "code-sessions/-p/%s.org" n) archive)
        (insert "#+TITLE: " n "\n\n* You\n\nA question that says something here\n")))
    (cl-letf (((symbol-function 'kdb-claude--ensure-archive) (lambda () archive))
              ((symbol-function 'kdb-claude--live-sessions) #'ignore))
      (should (= (length (kdb-claude--history-entries)) 2))
      ;; As if Emacs restarted: empty caches, loaded from the file.
      (clrhash kdb-claude--header-cache)
      (clrhash kdb-claude--last-prompt-cache)
      (setq kdb-claude--history-cache-loaded nil)
      (let ((real (symbol-function 'insert-file-contents)))
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (file &rest args)
                     (unless (equal file kdb-claude-history-cache-file) (cl-incf reads))
                     (apply real file args))))
          (should (equal (mapcar (lambda (e) (aref (cadr e) 2)) (kdb-claude--history-entries))
                         '("A question that says something here" "A question that says something here")))
          (should (= reads 0))
          ;; A changed session is read again.
          (with-temp-file (expand-file-name "code-sessions/-p/a.org" archive)
            (insert "#+TITLE: a\n\n* You\n\nSomething else entirely, asked later\n"))
          (kdb-claude--history-entries)
          (should (= reads 2)))))                            ; its header and its last prompt
    (delete-directory archive t)
    (delete-file kdb-claude-history-cache-file)))

;; After the background sync, the history is drawn again only if it changed something.
(ert-deftest history-redraws-after-a-sync-only-if-it-changed ()
  (with-current-buffer (get-buffer-create " *claude-archive-sync*")
    (erase-buffer)
    (insert "Synced 0 Claude Code sessions\n")
    (should-not (kdb-claude--sync-changed-p))
    (insert "Synced 3 Claude Code sessions (2 Emacs)\n")
    (should (kdb-claude--sync-changed-p))
    (kill-buffer)))

;;; claude-sync-test.el ends here
