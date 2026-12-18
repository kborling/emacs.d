;;; early-init.el --- Early Init File -*- lexical-binding: t -*-

;; Author: Kevin Borling <kborling@protonmail.com>
;; Package-Requires: ((emacs "31"))

;;; Commentary:

;; Performance and UI settings that must run before init.el.

;;; Code:

;; NEO Emacs (neomacs), a Rust and GPU Emacs, runs this config too, beside
;; GNU Emacs: with its own packages (each compiles them its own way), saved
;; state (`user-emacs-var-directory') and server, so either runs, even both.
;; Its primitive tells it apart, in batch and a daemon too.
(defconst kdb-neomacs-p (fboundp 'neomacs--effect-set)
  "Non-nil in NEO Emacs.")

(when kdb-neomacs-p
  (setq package-user-dir (locate-user-emacs-file "elpa-neomacs/")
        package-quickstart-file (expand-file-name "package-quickstart.el" package-user-dir)
        server-name "neomacs")
  ;; A source build's launcher sets Nix libraries for it (and its WebKit);
  ;; the programs it starts are this system's, so they don't get them.  A
  ;; restart runs Emacs with what they get: it gets them back, or its frames
  ;; can't open (no X11 libraries).
  (when-let* ((vars (getenv "KDB_NEOMACS_ENV")))
    (dolist (var (cons "KDB_NEOMACS_ENV" (split-string vars)))
      (setenv var nil))
    (advice-add 'kill-emacs :before
                (lambda (&optional _arg restart)
                  (when restart (setq process-environment (copy-sequence initial-environment))))
                '((name . kdb-neomacs-restart-env)))))

;; Maximize GC threshold during startup, restore after
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6
      read-process-output-max (* 1024 1024)
      ;; Read language-server and agent output as it arrives, not after
      ;; growing delays when it comes in small chunks.
      process-adaptive-read-buffering nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            ;; 0.2, not more: a percentage of a 1.5 GB heap is what may
            ;; pile up before a collection, which then pauses that much longer.
            (setq gc-cons-threshold (* 128 1024 1024)
                  gc-cons-percentage 0.2)
            ;; Collect while you pause, so long-running sessions' GC
            ;; pauses land between keystrokes instead of during them;
            ;; only once a quarter of the threshold is allocated, since
            ;; a GC costs the same however little garbage there is.
            (run-with-idle-timer 15 t #'garbage-collect-maybe 4)))

(setq large-file-warning-threshold 200000000)

(defun kdb-add-to-path (dir)
  "Put DIR first on `exec-path' and PATH, if it exists and isn't there yet.
PATH, which shell commands use, gets Windows-style backslashes on Windows."
  (when (and (file-directory-p dir) (not (member dir exec-path)))
    (add-to-list 'exec-path dir)
    (setenv "PATH" (concat (if (eq system-type 'windows-nt) (subst-char-in-string ?/ ?\\ dir) dir)
                           path-separator (getenv "PATH")))))

;; ELPA's old csharp-mode 2.0 shadows the built-in one, which has
;; csharp-ts-mode; `package-install-upgrade-built-in' keeps reinstalling it.
;; Never loaded, and pinned to an archive that doesn't exist, so upgrading
;; all packages doesn't bring it back.
(setq package-load-list '(all (csharp-mode nil))
      package-pinned-packages '((csharp-mode . "none")))

;; Windows: file and process I/O is the bottleneck there
(when (eq system-type 'windows-nt)
  (setq w32-pipe-read-delay 0
        w32-pipe-buffer-size (* 64 1024)
        ;; A read never gets more than the pipe holds; a bigger buffer is
        ;; only allocated and freed on every read of every process.
        read-process-output-max w32-pipe-buffer-size
        ;; Skip the slow security-descriptor lookup on every file stat
        w32-get-true-file-attributes nil
        ;; Don't compact font caches on GC; costly with many fonts
        inhibit-compacting-font-caches t
        ;; One pre-built autoloads file instead of one per package
        package-quickstart t)
  ;; Every `load' during startup matches against these; restore after.
  ;; jka-compr stays so libraries shipped only as .el.gz still load.
  (let ((handlers file-name-handler-alist))
    (setq file-name-handler-alist
          (delq nil (list (rassq 'jka-compr-handler handlers))))
    (add-hook 'emacs-startup-hook
              (lambda ()
                (setq file-name-handler-alist
                      (delete-dups (append file-name-handler-alist handlers))))))
  ;; Explorer keeps a stale PATH until sign-in; npm global bin may be missing.
  (kdb-add-to-path (expand-file-name "npm" (getenv "APPDATA")))
  ;; Antigravity's CLI (agy), from its install.ps1.
  (kdb-add-to-path (expand-file-name "agy/bin" (getenv "LOCALAPPDATA")))
  ;; Git's bin first, so "bash" (org babel, Claude code blocks) is Git Bash,
  ;; not WSL's System32\bash.exe.
  (when-let* ((git (executable-find "git"))
              (bin (expand-file-name "../bin" (file-name-directory git)))
              ((file-executable-p (expand-file-name "bash.exe" bin))))
    (add-to-list 'exec-path bin)))

;; UI chrome — disable before frame draws to avoid flicker
;; Keep macOS menu bar (integrates with system top bar)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(horizontal-scroll-bar-mode -1)
(unless (eq system-type 'darwin)
  (menu-bar-mode -1))

;; Frame and startup settings
(setq frame-resize-pixelwise t
      frame-inhibit-implied-resize t
      frame-title-format '("%b")
      ring-bell-function 'ignore
      use-file-dialog nil
      use-short-answers t
      initial-scratch-message nil
      inhibit-startup-screen t
      inhibit-x-resources t
      inhibit-startup-buffer-menu t)

;; inhibit-startup-echo-area-message only works as a literal setq of the
;; login name in init.el, and the login differs per machine.
(fset 'display-startup-echo-area-message #'ignore)

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; early-init.el ends here
