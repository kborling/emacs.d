;;; init.el --- My personal emacs config  -*- lexical-binding: t; -*-

;; Author: Kevin Borling <https://github.com/kborling>
;; Version: 1.6.0
;; Keywords: configuration
;; URL: https://github.com/kborling/emacs.d
;; Homepage: https://github.com/kborling/emacs.d
;; Package-Requires: ((emacs "31"))

;;; Commentary:

;; Copyright (C) 2026 Kevin Borling
;; My personal Emacs config.

;;; Code:

(require 'subr-x)

;;; ============================================================
;;;                    PERSONAL SETTINGS
;;; ============================================================

;; Load personal settings if they exist (not tracked in git)
(let ((personal-file (locate-user-emacs-file "personal.el")))
  (when (file-exists-p personal-file)
    (load personal-file)))

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file :no-error-if-file-is-missing)

;; Windows defaults to cp1252, which can't encode the quotes, ellipses and
;; emoji in Claude transcripts, so Emacs asked for a coding system on save.
(set-language-environment "UTF-8")

;;; ============================================================
;;;                  PERFORMANCE SETTINGS
;;; ============================================================

;; Native compilation settings
(setq native-comp-async-report-warnings-errors nil
      ;; One on Windows: the host's cores are shared with other sessions.
      native-comp-async-jobs-number (if (eq system-type 'windows-nt) 1 4))

;; Rendering optimizations
(setq fast-but-imprecise-scrolling t
      redisplay-skip-fontification-on-input t
      jit-lock-defer-time 0
      ;; No stealth: it fontifies every buffer in the background,
      ;; multi-MB Claude sessions included, allocating as it goes.
      jit-lock-stealth-time nil
      bidi-inhibit-bpa t)
;; No scan of each paragraph for its direction on every redisplay.
(setq-default bidi-paragraph-direction 'left-to-right)

;; Timers (auto-revert, Claude sessions finishing, theme switches, agent
;; output) that message while you type a file name or command append
;; " [their text]" to it.  Not shown then; *Messages* still has them.
(defvar kdb-in-timer nil
  "While a timer runs, the minibuffer depth it started at.")

(defun kdb--mark-timer (fn &rest args)
  "Run timer handler FN with ARGS, `kdb-in-timer' bound."
  (let ((kdb-in-timer (minibuffer-depth)))
    (apply fn args)))
(advice-add 'timer-event-handler :around #'kdb--mark-timer)

(defun kdb-quiet-timer-message (_message)
  "Non-nil, so not shown, for a timer's message over a minibuffer in use.
Only one already open when the timer started: a prompt the timer opens
itself shows messages as usual.  For `set-message-functions'."
  (and kdb-in-timer (> kdb-in-timer 0) (= kdb-in-timer (minibuffer-depth)) t))
(setq set-message-functions '(kdb-quiet-timer-message set-minibuffer-message))

;;; ============================================================
;;;                   PACKAGE MANAGEMENT
;;; ============================================================

(setq package-archives
      '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")))

(setq package-archive-priorities
      '(("gnu-elpa" . 3)
        ("melpa" . 2)
        ("nongnu" . 1)))

;; Packages are already activated after early-init; doing it again here
;; (and parsing the archive lists) doubled the startup cost.  The archive
;; lists are only read when something actually needs installing.
(unless (bound-and-true-p package--activated)
  (package-activate-all))
;; Installs rebuild the quickstart file (early-init, Windows); build it the
;; first time too.
(when (and (bound-and-true-p package-quickstart)
           (not (file-exists-p package-quickstart-file)))
  (run-with-idle-timer 2 nil (lambda ()
                               (require 'package)
                               (package-quickstart-refresh))))
;; A cached package list goes stale (MELPA drops old versions, deps move
;; on), so refresh it before the first install of the session.  Both entry
;; points: :vc dependencies go through `package-vc-install-dependencies',
;; which never calls `package-install' and only reports what's missing.
(defvar kdb--package-list-refreshed nil)
(defun kdb--refresh-package-list-once (&rest _)
  "Refresh the package list unless that already happened this session."
  (unless kdb--package-list-refreshed
    (setq kdb--package-list-refreshed t)
    (package-refresh-contents)))
(dolist (fn '(package-install package-vc-install-dependencies))
  (advice-add fn :before #'kdb--refresh-package-list-once))
;; use-package refreshes by itself when a package isn't in the (unread)
;; list; count that, or the first install downloads the list twice.
(advice-add 'package-refresh-contents :after
            (lambda (&rest _) (setq kdb--package-list-refreshed t)))

;; NEO Emacs checks TLS certificates against the Mozilla roots it carries and
;; `gnutls-trustfiles', not the system's store.  A work machine whose proxy
;; re-signs HTTPS with a company root (UnknownIssuer on every archive) needs
;; that root: the keychain's (macOS) or the root store's (Windows) go in a
;; file, made again each week.  Linux's CA bundle is in the list already.
(defun kdb-neomacs--system-roots ()
  "A PEM file of the roots the system trusts, or nil on Linux or failure."
  (when-let* ((command
               (pcase system-type
                 ('darwin
                  `("security" "find-certificate" "-a" "-p"
                    ,@(seq-filter #'file-exists-p
                                  (list "/Library/Keychains/System.keychain"
                                        (expand-file-name "~/Library/Keychains/login.keychain-db")))))
                 ('windows-nt
                  '("powershell" "-NoProfile" "-NonInteractive" "-Command"
                    "Get-ChildItem Cert:\\LocalMachine\\Root,Cert:\\CurrentUser\\Root | ForEach-Object { '-----BEGIN CERTIFICATE-----'; [Convert]::ToBase64String($_.RawData, 'InsertLineBreaks'); '-----END CERTIFICATE-----' }"))))
              (file (expand-file-name "system-roots.pem" package-user-dir)))
    (unless (and (file-exists-p file)
                 (< (float-time (time-since (file-attribute-modification-time (file-attributes file))))
                    (* 7 24 3600)))
      (make-directory package-user-dir t)
      (with-temp-file file
        (ignore-errors (apply #'call-process (car command) nil t nil (cdr command)))))
    (if (string-match-p "BEGIN CERTIFICATE"
                        (with-temp-buffer (insert-file-contents file nil 0 200) (buffer-string)))
        file
      ;; None exported: the next start tries again.
      (delete-file file)
      nil)))

(when kdb-neomacs-p
  (with-eval-after-load 'gnutls
    ;; And a company bundle the environment names for other tools.
    (dolist (file (cons (kdb-neomacs--system-roots)
                        (mapcar #'getenv '("SSL_CERT_FILE" "NODE_EXTRA_CA_CERTS"
                                           "REQUESTS_CA_BUNDLE" "CURL_CA_BUNDLE"))))
      (when (and file (file-readable-p file))
        (add-to-list 'gnutls-trustfiles file t)))))

;; NEO Emacs has its own packages: install what GNU Emacs has (custom.el
;; lists it), which the lisp/ modules need.  Their .elc can't install it,
;; since use-package installs while compiling, and GNU Emacs compiled them.
(when kdb-neomacs-p
  (require 'package-vc)        ; package too; custom.el's lists apply as they load
  ;; Before anything installed loads evil, as compiling evil-collection does.
  (setq evil-want-keybinding nil)
  (dolist (pkg package-selected-packages)
    (unless (or (package-installed-p pkg) (assq pkg package-vc-selected-packages))
      (condition-case err (package-install pkg)
        (error (message "Installing %s: %s" pkg (error-message-string err))))))
  ;; One by one: a clone that fails doesn't stop the rest.
  (pcase-dolist (`(,pkg . ,spec) package-vc-selected-packages)
    (unless (package-installed-p pkg)
      (condition-case err (package-vc-install (cons pkg spec))
        (error (message "Installing %s from git: %s" pkg (error-message-string err)))))))

;; Packages without a lexical-binding line (vc-msg's vc-msg-sdk.el): theirs
;; to fix, and harmless; this config's own files all have one.
(add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))

;;; Package Management ========================================= ;;

;; Checking installed packages loads package.el (slow on Windows); skip
;; it for anything already activated or on the load-path.
(defun kdb--package-present-p (name &rest _)
  "Non-nil if package NAME is activated or its library is found."
  (let ((name (use-package-as-symbol name)))
    (or (memq name (bound-and-true-p package-activated-list))
        (locate-library (symbol-name name)))))

(setq use-package-ensure-function
      (lambda (name args state &optional no-refresh)
        (unless (kdb--package-present-p name)
          (use-package-ensure-elpa name args state no-refresh))))
(advice-add 'use-package-vc-install :before-until
            (lambda (arg &rest _) (kdb--package-present-p (car arg))))

(setq use-package-always-ensure t
      package-native-compile t
      warning-minimum-level :warning)

(setq package-install-upgrade-built-in t
      package-vc-register-as-project nil)

;; With built-ins upgradable, Emacs 31 counts one (org, eglot, transient...)
;; out of date by its built-in version, even with a newer copy installed:
;; every upgrade then offers it again and "rejects" it, being current.
(defun kdb--package-outdated-only (names)
  "NAMES, without the packages whose installed copy is the archive's newest."
  (seq-remove (lambda (name)
                (let ((installed (package-get-descriptor name 'installed))
                      (available (package-get-descriptor name 'archive)))
                  (and installed available
                       (not (version-list-< (package-desc-version installed)
                                            (package-desc-version available))))))
              names))
(advice-add 'package--upgradeable-packages :filter-return #'kdb--package-outdated-only)

;; A new window takes its share from all those beside it, not half of one.
(setq window-combination-resize t)

;; Panes: M-o goes to the next one; then o keeps going, a digit goes to
;; the pane with that number in its mode line (shown when a tab has more
;; than one), and l arranges the tab's panes in the next layout.  Tabs:
;; M-1..M-9, or C-x t o then o.
(defun kdb-pane--windows ()
  "This tab's panes, in reading order: top left first."
  (window-list nil 'never (frame-first-window)))

(defun kdb-pane-number ()
  "This pane's number, for the mode line, when its tab has more than one."
  (let ((panes (kdb-pane--windows)))
    (when (cdr panes)
      (when-let* ((n (seq-position panes (selected-window))))
        (propertize (format " %d " (1+ n)) 'face 'mode-line-emphasis)))))

(defun kdb-pane-next ()
  "Go to the next pane; o then keeps going, a digit picks one by number."
  (interactive)
  (other-window 1))

(defun kdb-pane-select (n)
  "Go to pane number N, as its mode line shows it."
  (interactive (list (- last-command-event ?0)))
  (select-window (or (nth (1- n) (kdb-pane--windows))
                     (user-error "No pane %d" n))))

(defun kdb-pane--layout-now ()
  "The tab's current arrangement: `main', `columns', `rows', `grid' or nil."
  (cl-flet ((kids (w) (let (k (c (window-child w)))
                        (while c (push c k) (setq c (window-right c)))
                        (nreverse k))))
    (let ((main (window-main-window)))
      (unless (window-live-p main)
        (let* ((kids (kids main))
               (side-by-side (window-combined-p (car kids) t))
               (stack (cadr kids)))
          (cond ((seq-every-p #'window-live-p kids) (if side-by-side 'columns 'rows))
                ((and side-by-side (= (length kids) 2) (window-live-p (car kids))
                      (not (window-combined-p (window-child stack) t))
                      (seq-every-p #'window-live-p (kids stack)))
                 'main)
                (t 'grid)))))))

(defun kdb-pane-layout ()
  "Arrange this tab's panes in the next layout: main + stack, columns,
rows, grid.  The panes keep their buffers, in reading order, and where
they were in them; side panels stay put."
  (interactive)
  (let* ((wins (seq-remove (lambda (w) (window-parameter w 'window-side)) (kdb-pane--windows)))
         (n (length wins))
         (shown (mapcar (lambda (w) (list (window-buffer w) (window-point w) (window-start w)
                                          (window-parameters w) (window-dedicated-p w)))
                        wins))
         (here (seq-position wins (selected-window)))
         ;; Two panes: main + stack and grid would just be columns again.
         (cycle (if (< n 3) '(columns rows) '(main columns rows grid)))
         (layout (car (or (cdr (memq (kdb-pane--layout-now) cycle)) cycle))))
    (when (< n 2) (user-error "One pane: nothing to arrange"))
    (select-window (car wins))
    ;; Not `delete-other-windows': it deletes side windows too.
    (mapc #'delete-window (cdr wins))
    (let ((new
           (pcase layout
             ('columns (let ((ws (list (selected-window))))
                         (dotimes (_ (1- n)) (push (split-window (car ws) nil 'right) ws))
                         (nreverse ws)))
             ('rows (let ((ws (list (selected-window))))
                      (dotimes (_ (1- n)) (push (split-window (car ws) nil 'below) ws))
                      (nreverse ws)))
             ('main (let* ((first (selected-window))
                           (stack (split-window first (round (* 0.6 (window-total-width first))) 'right))
                           (ws (list stack)))
                      (dotimes (_ (- n 2)) (push (split-window (car ws) nil 'below) ws))
                      (cons first (nreverse ws))))
             ('grid (let* ((cols (ceiling (sqrt n))) (rows (ceiling n (float cols)))
                           (row-wins (let ((ws (list (selected-window))))
                                       (dotimes (_ (1- rows)) (push (split-window (car ws) nil 'below) ws))
                                       (nreverse ws)))
                           all)
                      (dolist (r row-wins)
                        (let ((ws (list r)))
                          (dotimes (_ (1- (min cols (- n (length all))))) (push (split-window (car ws) nil 'right) ws))
                          (setq all (append all (nreverse ws)))))
                      all)))))
      (balance-windows (window-main-window))
      (when (eq layout 'main)
        (window-resize (car new) (- (round (* 0.6 (window-total-width (window-main-window))))
                                    (window-total-width (car new)))
                       t t))
      (cl-mapc (lambda (w s) (set-window-buffer w (nth 0 s))
                 (set-window-start w (nth 2 s)) (set-window-point w (nth 1 s))
                 ;; Its parameters (a Claude session's file pane, quit-restore)
                 ;; and dedication go with it; the region overlay is the old window's.
                 (pcase-dolist (`(,k . ,v) (nth 3 s))
                   (unless (eq k 'internal-region-overlay) (set-window-parameter w k v)))
                 (set-window-dedicated-p w (nth 4 s)))
               new shown)
      (select-window (nth (or here 0) new))
      (message "Layout: %s" (pcase layout ('main "main + stack") (_ layout))))))

(defvar-keymap kdb-pane-map
  ;; A digit picks a pane and ends it, so a number typed next is typed.
  :repeat (:exit (kdb-pane-select))
  "o" #'kdb-pane-next
  "l" #'kdb-pane-layout
  "1" #'kdb-pane-select "2" #'kdb-pane-select "3" #'kdb-pane-select
  "4" #'kdb-pane-select "5" #'kdb-pane-select "6" #'kdb-pane-select
  "7" #'kdb-pane-select "8" #'kdb-pane-select "9" #'kdb-pane-select)
;; An o or a digit typed a moment after landing in a pane is text.  On
;; these commands only: other repeat maps (C-x u u ...) keep no timeout.
(dolist (cmd '(kdb-pane-next kdb-pane-layout)) (put cmd 'repeat-exit-timeout 1))
(keymap-global-set "M-o" #'kdb-pane-next)

;; A thin line between side-by-side panes; stacked ones have mode lines.
(setq window-divider-default-places 'right-only
      window-divider-default-right-width 2)
(add-hook 'after-init-hook #'window-divider-mode)

;; Popup/window management — consistent buffer placement
(setq display-buffer-alist
      '(;; Hide noise
        ("\\`\\*Compile-Log\\*\\'"
         (display-buffer-no-window)
         (allow-no-window . t))
        ;; Bottom side window (ephemeral output)
        ("\\*\\(vc-git\\|vc-diff\\|Shell Command\\|Async Shell\\|compilation\\|grep\\|Occur\\).*"
         (display-buffer-in-side-window)
         (side . bottom)
         (window-height . 0.3)
         (slot . 0))
        ;; SQL sessions and results: one area at the bottom, the latest in it
        ("\\`\\*SQL\\(: \\| results: \\| columns: \\| rows: \\)"
         (display-buffer-reuse-window display-buffer-in-side-window)
         (side . bottom)
         (window-height . 0.35)
         (slot . -1))
        ;; Help/docs on the right
        ("\\*\\(Help\\|Apropos\\|info\\|Man \\|eldoc\\).*"
         (display-buffer-in-side-window)
         (side . right)
         (window-width . 0.4)
         (slot . 0))
        ;; Completions small at bottom
        ("\\*Completions\\*"
         (display-buffer-in-side-window)
         (side . bottom)
         (window-height . 0.25)
         (slot . 1))
        ;; Flymake/diagnostics at bottom
        ("\\*Flymake.*\\|\\*xref\\*"
         (display-buffer-in-side-window)
         (side . bottom)
         (window-height . 0.25)
         (slot . 1))))

;;; ============================================================
;;;                DIRECTORIES AND FILE MANAGEMENT
;;; ============================================================

;; Create var directory for cleaner organization
(defvar user-emacs-var-directory
  (expand-file-name (if kdb-neomacs-p "var-neomacs/" "var/") user-emacs-directory)
  "Directory for storing variable data files.")

(unless (file-directory-p user-emacs-var-directory)
  (make-directory user-emacs-var-directory t))

;; Backups in their own folder (Emacs creates it): with numbered versions,
;; each buffer's first save lists the folder, and %TEMP% is huge.
;; Auto-saves stay in /tmp: writing one lists nothing.
(setq
 backup-directory-alist
 `((".*" . ,(expand-file-name "backup/" user-emacs-var-directory)))
 auto-save-file-name-transforms
 `((".*" , temporary-file-directory t))

 backup-by-copying t
 version-control t
 delete-old-versions t
 kept-new-versions 6
 create-lockfiles nil

 ;; Redirect files to var directory
 auto-save-list-file-prefix (expand-file-name "auto-save-list/.saves-" user-emacs-var-directory)
 tramp-persistency-file-name (expand-file-name "tramp" user-emacs-var-directory)
 url-cache-directory (expand-file-name "url/cache/" user-emacs-var-directory)
 url-configuration-directory (expand-file-name "url/configuration/" user-emacs-var-directory)

 bookmark-default-file (expand-file-name "bookmarks" user-emacs-var-directory)
 abbrev-file-name (expand-file-name "abbrev_defs" user-emacs-var-directory)
 nsm-settings-file (expand-file-name "network-security.data" user-emacs-var-directory))

;;; ============================================================
;;;                  EDITOR BEHAVIOR
;;; ============================================================

(setq
 sentence-end-double-space nil
 apropos-do-all t
 mouse-yank-at-point t
 require-final-newline t
 load-prefer-newer t
 set-mark-command-repeat-pop t
 global-mark-ring-max 50000
 ;; Built-in defaults
 view-read-only t
 completion-cycle-threshold 5
 delete-by-moving-to-trash t)

;; Emacs 31+ features
(when (boundp 'kill-region-dwim)
  (setq kill-region-dwim 'kill-word
        split-window-preferred-direction 'longest
        mode-line-collapse-minor-modes t))

;; Clean mode line
(setq mode-line-compact 'long
      mode-line-position-column-format nil)    ; hide column, line is enough

(defun kdb-mode-line-file-state ()
  "** for a file with unsaved changes, RO for a read-only one; else blank.
A chat or a shell isn't a file: changed all the time, and nothing to save."
  (cond ((and buffer-file-name (buffer-modified-p)) (propertize " ** " 'face 'warning))
        ((and buffer-file-name buffer-read-only) (propertize " RO " 'face 'mode-line-emphasis))
        (t "    ")))

(defun kdb-mode-line-misc ()
  "`mode-line-misc-info', without what the tab bar shows once for all panes."
  (if (and (memq 'kdb-tab-bar-status tab-bar-format)
           (< 0 (or (frame-parameter nil 'tab-bar-lines) 0)))
      (seq-remove (lambda (e) (or (eq (car-safe e) 'global-mode-string)
                                  (equal e '(:eval (agent-shell-attention--indicator)))))
                  mode-line-misc-info)
    mode-line-misc-info))

(setq-default mode-line-format
              '("%e"
                mode-line-front-space
                ;; Pane number, for M-o then a digit, when the tab has more than one
                (:eval (kdb-pane-number))
                ;; Modified / read-only indicator: a file's, not a chat's or a shell's
                (:eval (kdb-mode-line-file-state))
                ;; Buffer name
                mode-line-buffer-identification
                "  "
                ;; A Claude session: what it's at (needs you, done, working)
                (:eval (and (fboundp 'kdb-claude--mode-line-state) (kdb-claude--mode-line-state)))
                ;; Major mode
                mode-line-modes
                "  "
                ;; VC branch
                (vc-mode vc-mode)
                "  "
                ;; Flymake errors/warnings
                (:eval (when (bound-and-true-p flymake-mode)
                         flymake-mode-line-counters))
                mode-line-format-right-align
                ;; Position (line number)
                mode-line-position
                "  "
                ;; Misc (language server, ...); the time, battery and Claude
                ;; count are once, on the tab bar
                (:eval (kdb-mode-line-misc))
                mode-line-end-spaces))

;;; ============================================================
;;;                 UI AND APPEARANCE
;;; ============================================================

;; Cursor configuration - thick bar
(setq-default cursor-type '(bar . 3))  ; Bar cursor with width of 3 pixels
(setq cursor-in-non-selected-windows 'hollow)  ; Hollow cursor in inactive windows

;; Wheel scrolling leaves the cursor at its place in the text, as other
;; editors do.  Emacs keeps point in view, so once that place scrolls out,
;; point is carried along: then no cursor shows, and the next key (not a
;; click, which puts it where clicked) brings it back.
(defvar-local kdb-scroll--home nil
  "Where point was when wheel scrolling began, as a marker.")
(defvar-local kdb-scroll--home-hidden nil
  "Non-nil while point's place is scrolled out of view: its `cursor-type' then.")

(defconst kdb-scroll--commands
  '(mwheel-scroll pixel-scroll-precision pixel-scroll-start-momentum scroll-bar-toolkit-scroll))

(defun kdb-scroll--show-cursor (show)
  "Show the cursor again if SHOW, else hide it, keeping what it was."
  (cond ((and (not show) (not kdb-scroll--home-hidden))
         (setq kdb-scroll--home-hidden (list cursor-type (local-variable-p 'cursor-type)))
         (setq-local cursor-type nil))
        ((and show kdb-scroll--home-hidden)
         (pcase-let ((`(,type ,local) kdb-scroll--home-hidden))
           (if local (setq cursor-type type) (kill-local-variable 'cursor-type)))
         (setq kdb-scroll--home-hidden nil))))

(defun kdb-scroll--pre-command ()
  "Note point as wheel scrolling begins; at the next command, return to it."
  (cond ((memq this-command kdb-scroll--commands)
         (unless kdb-scroll--home
           ;; Moves with text inserted there: a chat's end stays its end.
           (setq kdb-scroll--home (copy-marker (point) t))))
        ((and kdb-scroll--home
              (not (memq this-command '(ignore handle-switch-frame handle-select-window))))
         (let ((home kdb-scroll--home))
           (setq kdb-scroll--home nil)
           (kdb-scroll--show-cursor t)
           (unless (mouse-event-p last-command-event)
             (goto-char home))
           (set-marker home nil)))))

(defun kdb-scroll--post-command ()
  "After a wheel scroll: the cursor at its place while that is in view."
  (when (and kdb-scroll--home (memq this-command kdb-scroll--commands))
    (if (pos-visible-in-window-p kdb-scroll--home)
        (progn (goto-char kdb-scroll--home)
               (kdb-scroll--show-cursor t))
      (kdb-scroll--show-cursor nil))))

(add-hook 'pre-command-hook #'kdb-scroll--pre-command)
(add-hook 'post-command-hook #'kdb-scroll--post-command)

;; Contextual menu with right mouse button
(when (or (display-graphic-p) (daemonp))
  (context-menu-mode))

;; Auto-scroll Messages buffer when displayed
(defun kdb-messages-buffer-advice (buffer &optional _action _frame)
  "Scroll *Messages* to bottom when displayed."
  (when (equal (buffer-name (get-buffer buffer)) "*Messages*")   ; BUFFER may be a name
    (with-current-buffer buffer
      (goto-char (point-max))
      (when-let* ((window (get-buffer-window buffer)))
        (set-window-point window (point-max))))))

(advice-add 'display-buffer :after #'kdb-messages-buffer-advice)

;; Frame sizing — large but not fullscreen (EXWM handles its own)
(unless (and (memq window-system '(x))
             (equal (getenv "DESKTOP_SESSION") "exwm"))
  (when (or (display-graphic-p) (daemonp))
    (add-to-list 'default-frame-alist '(width . 120))
    (add-to-list 'default-frame-alist '(height . 45))))

;;; ============================================================
;;;                   SESSION MANAGEMENT
;;; ============================================================

;; Recent Files ============================================ ;;

(use-package recentf
  :ensure nil
  :defer t
  :init
  ;; setq, not :custom: customizing loads recentf at startup.
  (setq recentf-save-file (expand-file-name "recentf" user-emacs-var-directory)
        recentf-max-saved-items 1000
        recentf-max-menu-items 20
        recentf-auto-cleanup 'never
        recentf-autosave-interval 300
        recentf-exclude '(".gz" ".xz" ".zip" "/elpa/" "/opt/" "/.rustup/" "/ssh:" "/sudo:" "/node_modules/" "/nix/"))
  (run-with-idle-timer 1 nil #'recentf-mode)
  :config
  ;; recentf-autosave-interval is new in Emacs 31; before it, a timer of our
  ;; own, in a defvar so a reload adds no second one.
  (when (< emacs-major-version 31)
    (defvar kdb-recentf-save-timer
      (run-at-time 300 300 (lambda () (let ((inhibit-message t)) (recentf-save-list)))))))

;; Save Place ============================================== ;;

(use-package saveplace
  :ensure nil
  :hook (after-init . save-place-mode)
  :custom
  (save-place-file (expand-file-name "saveplace" user-emacs-var-directory)))

;; Save History ============================================ ;;

(use-package savehist
  :ensure nil
  :hook (after-init . savehist-mode)
  :custom
  (savehist-file (expand-file-name "savehist" user-emacs-var-directory))
  (savehist-save-minibuffer-history t)
  (savehist-autosave-interval 60)
  (history-length 10000)
  (history-delete-duplicates t))

;; Undo/redo
(setq undo-limit (* 13 160000)
      undo-strong-limit (* 13 240000)
      undo-outer-limit (* 13 24000000))

(setq tab-always-indent 'complete)

(setq-default indent-tabs-mode nil
              fill-column 80
              tab-width 4
              c-basic-offset 4
              sgml-basic-offset 4
              typescript-ts-mode-indent-offset 4
              js-switch-indent-offset 4)

;; Subword Mode ============================================ ;;

(use-package subword-mode
  :ensure nil
  :hook (after-init . global-subword-mode))

;; Delete Selection ======================================== ;;

(use-package delsel
  :ensure nil
  :hook (after-init . delete-selection-mode))

;; Time and battery in mode line
(setq display-time-default-load-average nil)
(display-time-mode t)
(run-with-idle-timer 1 nil (lambda () (ignore-errors (display-battery-mode t))))

;; NEO Emacs (`kdb-neomacs-p', early-init) animates windows on the GPU.  Not
;; scrolling, nor the cursor: a chat's output moves both with every chunk,
;; and the animation trailing behind reads as stutter.
(defvar kdb-neomacs-animation-duration 0.08
  "Seconds NEO Emacs takes to fade in, resize or move a window or popup.
Its default, 0.15, makes opening things feel slow.")

(defun kdb-neomacs-effects (&rest _)
  "NEO Emacs's animations: panes and popups opening, resizing and moving,
quickly (`kdb-neomacs-animation-duration').
Set again for each frame: the renderer drops what comes before it exists."
  (when (require 'neomacs-effects nil t)
    (setopt neomacs-window-resize-enabled t
            neomacs-window-movement-enabled t
            neomacs-cursor-motion-enabled nil
            ;; A theme switch (s-t) fades over; panes not in use are dimmed.
            neomacs-effect-theme-transition '(:enabled t :duration 0.3 :easing ease-out-quad)
            neomacs-effect-inactive-dim '(:enabled t :opacity 0.15))
    (kdb-neomacs--sync-cursor-color)
    (dolist (var '(neomacs-window-open-duration neomacs-window-close-duration
                   neomacs-window-resize-duration neomacs-window-movement-duration
                   neomacs-child-frame-open-duration neomacs-child-frame-close-duration
                   neomacs-child-frame-resize-duration neomacs-child-frame-movement-duration))
      (when (boundp var)
        (customize-set-variable var kdb-neomacs-animation-duration)))))

;; NEO Emacs keeps drawing the cursor in the colour it had before a theme
;; change, until told.
(defun kdb-neomacs--sync-cursor-color (&rest _)
  "Tell NEO Emacs the cursor's colour, as a theme just set it."
  (when-let* ((color (face-background 'cursor nil t)))
    (set-cursor-color color)))

(defvar kdb-neomacs-scroll-speed 0.5
  "How far NEO Emacs scrolls per wheel or touchpad movement: 1.0 as it comes.")

(defun kdb-neomacs--scale-scroll (args)
  "ARGS of `pixel-scroll-precision': its event with the wheel events waiting
added in, scaled by `kdb-neomacs-scroll-speed', at most 90% of the window.
A touchpad sends one every 8 ms or so, and a scroll step takes NEO Emacs
about that long: one at a time, they queued while the hand moved (no
redisplay while input waits) and played out after it lifted.  Past the
window's height, `pixel-scroll-precision' would fall back to line scrolling."
  (pcase-let ((`(,event . ,rest) args))
    (if-let* ((delta (nth 4 event))
              ((consp delta)))
        (let ((dy (cdr delta)))
          (catch 'done
            (while (input-pending-p)
              (let ((next (read-event nil nil 0)))
                (if (and (memq (car-safe next) '(wheel-up wheel-down)) (consp (nth 4 next)))
                    (setq dy (+ dy (cdr (nth 4 next))) event next)
                  (when next (push next unread-command-events))
                  (throw 'done nil)))))
          (let* ((window (mwheel-event-window event))
                 (limit (* 0.9 (window-text-height (if (framep window) (frame-selected-window window) window)
                                                   t)))
                 (scaled (copy-sequence event)))
            (setf (nth 4 scaled)
                  (cons (car delta) (max (- limit) (min limit (* kdb-neomacs-scroll-speed dy)))))
            (cons scaled rest)))
      args)))

(when kdb-neomacs-p
  (add-hook 'window-setup-hook #'kdb-neomacs-effects)
  (add-hook 'server-after-make-frame-hook #'kdb-neomacs-effects)
  (add-hook 'enable-theme-functions #'kdb-neomacs--sync-cursor-color)
  (advice-add 'pixel-scroll-precision :filter-args #'kdb-neomacs--scale-scroll))

;; NEO Emacs's GPU terminal, M-x kdb-neo-term.  Not on C-c t t yet: it draws
;; white on black in xterm's colours, whatever the theme.  Alone it starts in
;; the directory Emacs started in, at 80x24 whatever its window: here, it's
;; sent a cd and kept the size of its window.
(defvar neo-term--id)
(declare-function neo-term "neo-term")
(declare-function neo-term--resize "neo-term")
(declare-function neo-term--write "neo-term")

(defun kdb-neo-term--fit (window)
  "Size WINDOW's terminal to it.
For `window-size-change-functions' and `window-buffer-change-functions'."
  (with-current-buffer (window-buffer window)
    (when (bound-and-true-p neo-term--id)
      (neo-term--resize neo-term--id (window-max-chars-per-line window)
                        (window-body-height window)))))

(defun kdb-neo-term ()
  "A neo-term in this buffer's directory, the size of its window."
  (interactive)
  (let ((dir (expand-file-name default-directory)))
    (neo-term)
    (when neo-term--id
      (kdb-neo-term--fit (selected-window))
      ;; Resized, or shown in another window.
      (add-hook 'window-size-change-functions #'kdb-neo-term--fit nil t)
      (add-hook 'window-buffer-change-functions #'kdb-neo-term--fit nil t)
      (unless (file-remote-p dir)
        (neo-term--write neo-term--id (format "cd %s && clear\r" (shell-quote-argument dir)))))))

;; neo-term draws its own cursor beside Emacs's, and sends every control key
;; to the shell but C-c, so C-x (C-x k...), C-g and C-h went too.  As vterm
;; does (`vterm-keymap-exceptions'), those stay Emacs's; C-c C-x sends C-x
;; (nano), and C-y pastes the latest kill into the shell.
(defun kdb-neo-term--one-cursor ()
  "Only the terminal's cursor in a neo-term buffer."
  (setq-local cursor-type nil))

(defun kdb-neo-term-yank ()
  "Type the latest kill into the terminal."
  (interactive)
  (neo-term--write neo-term--id (current-kill 0)))

(with-eval-after-load 'neo-term
  (dolist (key '("C-x" "C-g" "C-h"))
    (keymap-unset neo-term-mode-map key t))
  (keymap-set neo-term-mode-map "C-c C-x" #'neo-term-send-ctrl)
  (keymap-set neo-term-mode-map "C-y" #'kdb-neo-term-yank)
  (add-hook 'neo-term-mode-hook #'kdb-neo-term--one-cursor))

;; Smooth scrolling (GUI only).  NEO Emacs turns pixel scrolling on itself;
;; momentum and interpolation there made scrolling jump.
(when (or (display-graphic-p) (daemonp))
  (setq mouse-wheel-scroll-amount '(1 ((shift) . 5))
        mouse-wheel-progressive-speed nil
        scroll-preserve-screen-position t)
  (unless kdb-neomacs-p
    (setq pixel-scroll-precision-use-momentum t
          pixel-scroll-precision-momentum-tick 0.016  ; ~60fps
          pixel-scroll-precision-momentum-seconds 0.75
          pixel-scroll-precision-large-scroll-height 40.0
          pixel-scroll-precision-interpolation-factor 30.0)
    (add-hook 'after-init-hook #'pixel-scroll-precision-mode)))

;; Repeat mode — after C-x o, press o to keep switching windows, etc.
(add-hook 'after-init-hook #'repeat-mode)

;; Inline completion preview (ghost text)
;; After a pause, not every key: eglot's completion is a request that
;; blocks redisplay until the server answers.
(setq completion-preview-idle-delay 0.2)
(add-hook 'prog-mode-hook #'completion-preview-mode)

;; Spell checking — only when the checker actually works (a binary without
;; dictionaries, common on Windows, would warn in every buffer)
(defun kdb-spell-checker ()
  (when-let* ((prog (or (executable-find "aspell") (executable-find "hunspell"))))
    (with-temp-buffer
      (insert "hello\n")
      (when (zerop (call-process-region (point-min) (point-max) prog nil t nil "-a"))
        prog))))

(defun kdb-spell-setup ()
  "Enable flyspell if a working checker exists, in this and future buffers."
  (when-let* ((speller (kdb-spell-checker)))
    (setq ispell-program-name speller
          flyspell-issue-message-flag nil)
    (add-hook 'text-mode-hook #'flyspell-mode)
    (add-hook 'prog-mode-hook #'flyspell-prog-mode)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (cond ((derived-mode-p 'prog-mode) (flyspell-prog-mode))
              ((derived-mode-p 'text-mode) (flyspell-mode 1)))))))

;; Probing runs the checker (~0.3s), so do it once Emacs is idle.
(run-with-idle-timer 1.5 nil #'kdb-spell-setup)

(autoload 'zap-up-to-char "misc"
  "Kill up to, but not including ARGth occurrence of CHAR." t)

;;; ============================================================
;;;                    VISUAL APPEARANCE
;;; ============================================================

;; Fonts ================================================ ;;

(setq-default line-spacing 0.20)        ; setopt would load cus-edit (~0.1s)
(setq-default word-wrap t)              ; wrap long lines between words, not inside them
(setq truncate-partial-width-windows nil) ; wrap side-by-side windows too, don't cut lines off

(defun kdb-apply-symbol-fonts ()
  "Draw the symbols agent-shell and org-modern use with Windows' own fonts.
Coding fonts lack most of them, and Emacs's fallback can pick a font
that shows boxes.  Box drawing falls back only where the font lacks it."
  (dolist (spec '(((#x2190 . #x21FF) . "Segoe UI Symbol")
                  ((#x2300 . #x23FF) . "Segoe UI Symbol")
                  ((#x25A0 . #x27BF) . "Segoe UI Symbol")
                  ((#x2980 . #x29FF) . "Cambria Math")
                  ((#x2B00 . #x2BFF) . "Segoe UI Symbol")))
    (set-fontset-font t (car spec) (cdr spec)))
  (set-fontset-font t '(#x2500 . #x259F) "Consolas" nil 'append)
  (set-fontset-font t 'emoji "Segoe UI Emoji" nil 'prepend))

(defun kdb-apply-fonts ()
  "Set the default, fixed and variable-pitch fonts.
Needs a graphical frame: a daemon has none at startup, so fonts can't
be found until the first emacsclient frame opens."
  (when (display-graphic-p)
    (remove-hook 'server-after-make-frame-hook #'kdb-apply-fonts)
    (when (eq system-type 'windows-nt)
      (kdb-apply-symbol-fonts))
    (let* ((settings (cond
                      ((eq system-type 'windows-nt)    '(:size 110 :families ("Cascadia Code" "Rec Mono Semicasual" "Consolas" "Courier New")))
                      ((eq system-type 'darwin)        '(:size 140 :families ("Comic Code" "Monaco" "Menlo" "monospace")))
                      (t '(:size 110 :families ("Comic Code" "JetBrains Mono" "DejaVu Sans Mono" "Liberation Mono" "monospace")))))  ; Linux, BSD, etc.
           (default-font-size (plist-get settings :size))
           (font-families (plist-get settings :families))
           (default-font-family (cl-find-if (lambda (font) (find-font (font-spec :family font))) font-families)))

      ;; Set the font if we found one available
      ;; Medium where the font has it, else regular.
      (when default-font-family
        (set-face-attribute 'default nil
                            :family default-font-family
                            :weight (if (find-font (font-spec :family default-font-family :weight 'medium))
                                        'medium
                                      'normal)
                            :height default-font-size)
        (set-face-attribute 'fixed-pitch nil
                            :family default-font-family :height 1.0))

      (let ((vp-family (cl-find-if (lambda (f) (find-font (font-spec :family f)))
                                   '("FreeSans" "Helvetica Neue" "Segoe UI" "sans-serif"))))
        (when vp-family
          (set-face-attribute 'variable-pitch nil
                              :family vp-family :height 1.0 :weight 'regular))))))

(if (daemonp)
    (add-hook 'server-after-make-frame-hook #'kdb-apply-fonts)
  (kdb-apply-fonts))

(set-display-table-slot standard-display-table 'truncation (make-glyph-code ?…))
(set-display-table-slot standard-display-table 'wrap (make-glyph-code ?–))

;; Themes ================================================= ;;

(use-package uwu-theme
  :vc (:url "https://github.com/kborling/uwu-theme" :rev :newest)
  :defer t
  :init
  ;; Before the theme file loads: it reads these as it defines its faces.
  (setq
   uwu-distinct-line-numbers nil
   uwu-scale-org-headlines t
   uwu-use-variable-pitch t
   uwu-cursor-color 'red))

;; load-theme evaluates the theme file; a require first did it twice.
(use-package fleury-theme
  :vc (:url "https://github.com/kborling/fleury-theme.el" :rev :newest)
  :defer t
  :init
  (load-theme 'fleury t))

(add-hook 'prog-mode-hook #'hl-line-mode)

(use-package acme-theme
  :vc (:url "https://github.com/kborling/acme-emacs-theme" :rev :newest)
  :defer t
  :init
  ;; Accessibility fixes — keep acme character, improve readability.
  ;; Once acme is enabled: pushed while load-theme reads the file (as
  ;; :config would), they'd sit beside the theme's own and lose to them.
  (defun kdb-acme-overrides (theme)
    "Apply this config's face tweaks when THEME is acme."
    (when (eq theme 'acme)
      (custom-theme-set-faces
       'acme
       '(font-lock-comment-face ((t (:foreground "#6E6E5E" :slant italic))))
       '(font-lock-doc-face ((t (:foreground "#6E6E5E" :slant italic))))
       '(font-lock-type-face ((t (:foreground "#5C5C00"))))
       '(font-lock-constant-face ((t (:foreground "#5C5C00"))))
       '(region ((t (:background "#C8DFC8"))))
       '(secondary-selection ((t (:background "#D8ECD8")))))))
  (add-hook 'enable-theme-functions #'kdb-acme-overrides))


;;; ============================================================
;;;                  CUSTOM FUNCTIONS
;;; ============================================================

;; Doctor ================================================= ;;

(defun kdb-doctor ()
  "Check for external programs used by this Emacs config."
  (interactive)
  (let* ((tools
          '(;; Core (required)
            ("ripgrep (rg)" "rg" t "Project search (C-x g), xref")
            ("Git" "git" t "Version control")
            ("GCC" "gcc" nil "Compile treesit grammars")
            ("GnuPG (gpg)" "gpg" t "File encryption (.gpg)")
            ;; Development
            ("Node.js (npm)" "npm" nil "Angular LSP, JS tooling")
            ("eglot-booster" "emacs-lsp-booster" nil "Faster LSP")
            ("sqlcmd" "sqlcmd" nil "Azure SQL (the Go sqlcmd: winget install sqlcmd, brew install sqlcmd)")
            ("psql" "psql" nil "PostgreSQL")
            ("az" "az" nil "Azure CLI: signs in to Azure SQL and PostgreSQL")
            ;; Document conversion
            ("Pandoc" "pandoc" nil "DOCX/PDF export")
            ("ssconvert" "ssconvert" nil "Excel conversion (gnumeric)")
            ("LibreOffice" "libreoffice" nil "Excel/ODT fallback")
            ("Python 3" "python3" nil "Excel via openpyxl")
            ("multimarkdown" "multimarkdown" nil "Markdown export")
            ("unzip" "unzip" nil "Claude export import")
            ;; Terminal
            ("fd" "fd" t "Project file finder")
            ("fzf" "fzf" nil "Fuzzy finder")
            ("bat" "bat" nil "Cat with syntax highlighting")
            ;; EXWM / Desktop
            ("pactl" "pactl" nil "Volume control (EXWM)")
            ("brightnessctl" "brightnessctl" nil "Brightness (EXWM)")
            ("picom" "picom" nil "Compositor (EXWM)")
            ("feh" "feh" nil "Wallpaper (EXWM)")
            ("dunst" "dunst" nil "Notifications (EXWM)")
            ("scrot" "scrot" nil "Screenshots (EXWM)")
            ("i3lock" "i3lock" nil "Screen lock (EXWM)")
            ("redshift" "redshift" nil "Night light (EXWM)")))
         (found 0) (missing 0) (optional-missing 0))
    (with-current-buffer (get-buffer-create "*Emacs Doctor*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Emacs Config Doctor\n")
        (insert (make-string 40 ?═) "\n\n")
        (insert (format "Emacs %s on %s\n\n" emacs-version system-type))
        (dolist (tool tools)
          (let* ((name (nth 0 tool))
                 (cmd (nth 1 tool))
                 (required (nth 2 tool))
                 (purpose (nth 3 tool))
                 (available (executable-find cmd)))
            (insert (format "  %s  %-22s %s\n"
                            (if available "OK" (if required "XX" "--"))
                            name
                            (if available
                                (progn (cl-incf found) "")
                              (if required
                                  (progn (cl-incf missing) (format "(REQUIRED) %s" purpose))
                                (progn (cl-incf optional-missing) purpose)))))
            ))
        (insert (format "\n%s\n" (make-string 40 ?─)))
        (insert (format "  Found: %d  Missing (required): %d  Missing (optional): %d\n"
                        found missing optional-missing))
        ;; Check personal.el
        (insert (format "\n  personal.el: %s\n"
                        (if (file-exists-p (locate-user-emacs-file "personal.el"))
                            "OK" "-- (create for API keys, SQL connections)")))
        ;; Check treesit grammars
        (when (fboundp 'treesit-language-available-p)
          (let ((grammar-missing
                 (cl-remove-if
                  (lambda (l) (treesit-language-available-p l))
                  '(typescript tsx javascript python json css html yaml
                    toml bash c cpp rust go zig markdown markdown-inline
                    dockerfile java))))
            (insert (format "  Treesit grammars: %s\n"
                            (if grammar-missing
                                (format "MISSING %s" grammar-missing)
                              "OK (all installed)")))))
        (insert "\nLegend: OK = found, XX = required missing, -- = optional missing\n")
        (goto-char (point-min))
        (special-mode))
      (switch-to-buffer (current-buffer)))))


;; Custom Functions ======================================= ;;

(defun config-visit ()
  "Load ~/.emacs.d/init.el for editing."
  (interactive)
  (find-file (expand-file-name (locate-user-emacs-file "init.el"))))

(defun config-reload ()
  "Reload ~/.emacs.d/init.el at runtime.
Then the Claude module again: init.el resets `display-buffer-alist', and
`require' wouldn't re-add what that module put there."
  (interactive)
  (load-file (expand-file-name (locate-user-emacs-file "init.el")))
  (load "init-claude-packages" nil t))

(defun kill-buffer-other-window ()
  "Kill buffer in the other window."
  (interactive)
  (other-window 1)
  (kill-buffer (current-buffer))
  (other-window 1))

(defun format-current-buffer ()
  "Format the current buffer while maintaining cursor position."
  (interactive)
  (indent-region (point-min) (point-max))
  (whitespace-cleanup))

(defun copy-whole-buffer ()
  "Copy the entire buffer to the kill ring."
  (interactive)
  (kill-new (buffer-string))
  (message "Buffer copied"))

;; Terminal management functions (defined early for keybindings)
;; Declared special before the let below — eshell.el isn't loaded yet at
;; that point, and lexically binding it breaks eshell's own defvar.
(defvar eshell-buffer-name)
(defun kdb-eshell-new ()
  "Create a new eshell buffer named after the directory."
  (interactive)
  (let ((eshell-buffer-name (generate-new-buffer-name
                             (format "*eshell: %s*" (abbreviate-file-name default-directory)))))
    (eshell)))

(defun kdb-eshell-toggle ()
  "Toggle eshell window at bottom of frame and focus it."
  (interactive)
  (let ((eshell-window (get-buffer-window "*eshell*")))
    (if eshell-window
        (if (eq (selected-window) eshell-window)
            ;; If already in eshell, close it
            (delete-window eshell-window)
          ;; If eshell visible but not focused, focus it
          (select-window eshell-window))
      ;; If not visible, create/show and focus it
      (let ((buf (or (get-buffer "*eshell*")
                     (save-window-excursion (eshell)))))
        (select-window
         (display-buffer buf
                         '((display-buffer-at-bottom)
                           (window-height . 0.3))))))))

(defun kdb-eat-new ()
  "Create a new terminal: eat (GUI), term (terminal), or pwsh on Windows.
Names buffer after the directory for easier identification."
  (interactive)
  (let ((dir (abbreviate-file-name default-directory)))
    (cond ((eq system-type 'windows-nt)
           ;; eat launches everything through /usr/bin/env sh
           (let ((explicit-shell-file-name (or (executable-find "pwsh")
                                               (executable-find "powershell")
                                               "cmd.exe")))
             (shell (generate-new-buffer-name (format "*shell: %s*" dir)))))
          ((and (display-graphic-p) (fboundp 'eat))
           (eat nil (generate-new-buffer-name (format "*eat: %s*" dir))))
          (t (term (or (getenv "SHELL") "/bin/bash"))))))

(defun kdb-shell--drop-bash-job-warnings (output)
  "OUTPUT without the job-control warnings bash prints on a pipe."
  (replace-regexp-in-string
   "^bash: \\(cannot set terminal process group.*\\|no job control in this shell\\)\r?\n" "" output))

(defun kdb-shell--quiet-bash ()
  (add-hook 'comint-preoutput-filter-functions #'kdb-shell--drop-bash-job-warnings nil t)
  ;; pwsh on a pipe echoes each command back; drop the copy.
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (when (string-match-p "pwsh\\|powershell" (car (process-command proc)))
      (setq-local comint-process-echoes t))))
(add-hook 'shell-mode-hook #'kdb-shell--quiet-bash)


(defun toggle-theme ()
  "Toggle between available themes."
  (interactive)
  (let* ((current-theme (car custom-enabled-themes))
         (available-themes (mapcar 'symbol-name (custom-available-themes)))
         (chosen-theme (completing-read "Select a theme: " available-themes nil t nil nil current-theme)))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme (intern chosen-theme) t)))

(defun kdb-move-to-beginning-of-line ()
  "Move point to the first non-whitespace character of the line.
If point is already there, move to the true beginning of the line."
  (interactive)
  (let ((current-pos (point)))
    (back-to-indentation)
    (when (eq current-pos (point))
      (beginning-of-line))))

(defun kdb-kill-line ()
  "Kill from point to the end of the line.
If point is at the end of the line, kill the whole line including the newline."
  (interactive)
  (if (eolp)
      (kill-whole-line)
    (kill-line)))


(defun kdb-setup-keybindings ()
  "Set up all custom keybindings."
  (let ((map global-map))
    ;; Remove suspend keys
    (dolist (key '("C-z" "C-x C-z"))
      (define-key map (kbd key) nil))

    ;; General keybindings
    (dolist (binding '(("C-h C-r" . restart-emacs)
                       ("C-;" . comment-line)
                       ("C-a" . kdb-move-to-beginning-of-line)
                       ("C-k" . kdb-kill-line)
                       ("C-<return>" . electric-newline-and-maybe-indent)
                       ("M-<return>" . open-line)
                       ("C-j" . delete-indentation)
                       ("C-z" . undo)
                       ("C-c b" . copy-whole-buffer)
                       ("C-c C-d" . duplicate-dwim)
                       ("C-x C-r" . recentf)
                       ("C-x f" . project-find-file)
                       ("C-c C-r" . replace-regexp)
                       ("C-\\" . hippie-expand)
                       ("M-z" . zap-up-to-char)
                       ("C-M-s" . isearch-forward-symbol-at-point)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; TODO navigation (hl-todo)
    (dolist (binding '(("C-c h p" . hl-todo-previous)
                       ("C-c h n" . hl-todo-next)
                       ("C-c h o" . hl-todo-occur)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Buffer management
    (dolist (binding '(("C-x b" . ibuffer)
                       ("C-c C-p" . previous-buffer)
                       ("C-c C-n" . next-buffer)
                       ("C-c C-o" . other-window)
                       ("C-x C-b" . switch-to-buffer)
                       ("C-x k" . kill-current-buffer)
                       ("C-x M-k" . kill-buffer-other-window)
                       ("<backtab>" . format-current-buffer)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Window management
    (dolist (binding '(("C-x w s" . window-swap-states)
                       ("C-x 4 4" . other-window-prefix)
                       ("C-x 4 1" . same-window-prefix)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Terminal management (C-c t)
    (dolist (binding '(("C-`" . kdb-eshell-toggle)
                       ("C-~" . kdb-eat-new)
                       ("C-c t e" . kdb-eshell-new)
                       ("C-c t t" . kdb-eat-new)
                       ("C-c t s" . shell)
                       ("C-c t d" . dired-jump-other-window)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Help extensions
    (dolist (binding '(("C-h M-k" . find-function-on-key)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Configuration shortcuts
    (dolist (binding '(("C-c e v" . config-visit)
                       ("C-c e r" . config-reload)
                       ("C-c e d" . kdb-doctor)))
      (define-key map (kbd (car binding)) (cdr binding)))

    ;; Toggles (C-c t)
    (dolist (binding '(("C-c t h" . toggle-theme)
                       ("C-c t f" . toggle-frame-fullscreen)))
      (define-key map (kbd (car binding)) (cdr binding)))))

(add-hook 'after-init-hook #'kdb-setup-keybindings)

(defun kdb-keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'."
  (interactive)
  (cond
   ((region-active-p) (keyboard-quit))
   ((> (minibuffer-depth) 0) (abort-recursive-edit))
   (t (keyboard-quit))))

(define-key global-map (kbd "C-g") #'kdb-keyboard-quit-dwim)


(add-hook 'term-exec-hook
          (lambda ()
            (let ((buf (current-buffer)))
              ;; After term's own sentinel, which this used to replace.
              (add-function :after (process-sentinel (get-buffer-process buf))
                            (lambda (_proc event)
                              (when (string= event "finished\n")
                                (kill-buffer buf)))))))

;;; ============================================================
;;;                   ESSENTIAL PACKAGES
;;; ============================================================

;; Auto Revert ============================================= ;;

(use-package autorevert
  :ensure nil
  :hook (after-init . global-auto-revert-mode)
  :init
  ;; File notifications instead of stat-ing every buffer's file every 5s.
  (setq auto-revert-avoid-polling t)
  ;; Each revert refreshes the VC state: several git runs, and agents
  ;; rewrite open files all the time.  Only the file's state is dropped,
  ;; for diff-hl to ask again; the branch in the mode line can lag after a
  ;; checkout until the file is saved or visited again.
  (defun kdb-vc-refresh-unless-auto-revert ()
    "Let `vc-refresh-state' run, except when auto-revert calls it."
    (or (not auto-revert-buffer-in-progress)
        (progn (when buffer-file-name
                 (vc-file-setprop buffer-file-name 'vc-state nil))
               nil)))
  (advice-add 'vc-refresh-state :before-while #'kdb-vc-refresh-unless-auto-revert))


;; Grep ==================================================== ;;

(use-package grep
  :ensure nil
  :defer t
  :config
  (setq grep-command "rg --color=never --no-heading --line-number --smart-case "
        grep-use-null-device nil))


;; Ripgrep (C-x g) ========================================= ;;

;; rg once, then its matches narrowed in the minibuffer like any completion
;; (orderless: file names and text alike), one a line.  RET jumps there
;; (M-, back); C-c C-o puts the lines still shown in a *grep* buffer, where
;; e edits them in place and C-c C-c saves.

(defvar kdb-rg-limit 5000
  "Most matches `kdb-rg' offers; past it they're cut, and it says so.")

(defvar kdb-rg-history nil)

(defvar kdb-rg--search nil
  "(PATTERN . ROOT) of the `kdb-rg' search being narrowed.")

(defun kdb-rg--matches (pattern root)
  "PATTERN's matches under ROOT, as \"FILE:LINE:COLUMN:TEXT\" lines.
Returns (LINES . TOTAL): at most `kdb-rg-limit' lines, of TOTAL."
  (with-temp-buffer
    (let* ((default-directory root)
           (coding-system-for-read 'utf-8)
           ;; Errors (a bad pattern) on stderr, not among the matches.
           (status (call-process (or (executable-find "rg") (user-error "rg not found: install ripgrep"))
                                 nil '(t nil) nil
                                 "--no-config" "--no-heading" "--line-number" "--column"
                                 "--smart-case" "--no-messages" "--path-separator" "/"
                                 "--max-columns" "300" "--max-columns-preview"
                                 ;; A path: with none, rg reads stdin when it isn't a terminal.
                                 "-e" pattern ".")))
      (unless (memq status '(0 1))
        (user-error "rg couldn't search for %s (a bad pattern?)" pattern))
      (let ((lines (mapcar (lambda (l) (string-remove-prefix "./" l))
                           (split-string (buffer-string) "\n" t))))
        (cons (take kdb-rg-limit lines) (length lines))))))

(defun kdb-rg--visit (line root)
  "Go to the match LINE (FILE:LINE:COLUMN:TEXT) under ROOT; M-, comes back."
  (when (string-match "\\`\\(.+?\\):\\([0-9]+\\):\\([0-9]+\\):" line)
    (let ((col (string-to-number (match-string 3 line)))
          (row (string-to-number (match-string 2 line))))
      (require 'xref)
      (xref-push-marker-stack)
      (find-file (expand-file-name (match-string 1 line) root))
      (goto-char (point-min))
      (forward-line (1- row))
      (forward-char (min (1- col) (- (line-end-position) (point))))
      (pulse-momentary-highlight-one-line))))

(defun kdb-rg--shown ()
  "The matches the minibuffer shows now, as narrowed."
  (let* ((input (minibuffer-contents))
         (all (completion-all-completions input minibuffer-completion-table
                                          minibuffer-completion-predicate (length input))))
    (when-let* ((last (last all))) (setcdr last nil))   ; drop the base size
    all))

(defun kdb-rg-export ()
  "Put the matches shown now in a *grep* buffer: e edits them, C-c C-c saves."
  (interactive)
  (let ((lines (kdb-rg--shown))
        (search kdb-rg--search))
    (run-at-time 0 nil #'kdb-rg--grep-buffer lines (car search) (cdr search))
    (abort-recursive-edit)))

(defun kdb-rg--grep-buffer (lines pattern root)
  "Show match LINES of PATTERN under ROOT in a `grep-mode' buffer."
  (with-current-buffer (get-buffer-create "*kdb-rg*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (setq default-directory root)
      (insert (format "rg %s in %s: %d lines\n\n" pattern (abbreviate-file-name root) (length lines)))
      (dolist (line lines)
        ;; FILE:LINE:TEXT, as grep writes it, for grep-mode and its editing.
        (insert (replace-regexp-in-string "\\`\\(.+?:[0-9]+\\):[0-9]+:" "\\1:" line t) "\n")))
    (grep-mode)
    ;; Parsed whole now, not as it's shown: e edits only the lines parsed.
    (compilation--ensure-parse (point-max))
    (goto-char (point-min))
    (pop-to-buffer (current-buffer))))

(defvar-keymap kdb-rg-minibuffer-map
  "C-c C-o" #'kdb-rg-export)

(defun kdb-rg (pattern &optional dir)
  "Search the project for PATTERN with ripgrep, then narrow the matches.
DIR, with a prefix argument, is a folder you pick.  The matches are
offered as FILE:LINE:COLUMN:TEXT, one a line: words narrow them by
file or text.
RET goes to one (M-, comes back); C-c C-o puts those still shown in a
*grep* buffer, where e edits them in place and C-c C-c saves."
  (interactive
   (let* ((default (if (use-region-p)
                       (car (split-string (buffer-substring-no-properties (region-beginning) (region-end)) "\n"))
                     (thing-at-point 'symbol t)))
          (input (read-string (format-prompt "Ripgrep" default) nil 'kdb-rg-history default)))
     (list input (and current-prefix-arg (read-directory-name "Ripgrep in: ")))))
  (when (string-empty-p pattern) (user-error "Nothing to search for"))
  (let* ((root (file-name-as-directory
                (expand-file-name (or dir (if-let* ((p (project-current))) (project-root p) default-directory)))))
         (found (progn (message "Searching %s..." (abbreviate-file-name root))
                       (kdb-rg--matches pattern root)))
         (lines (car found))
         (kdb-rg--search (cons pattern root))
         ;; One match a line, as fido-vertical-mode shows them; files and
         ;; buffers elsewhere stay side by side.  Checked as it redraws.
         (icomplete-vertical-mode t))
    (unless lines (user-error "No matches for %s in %s" pattern (abbreviate-file-name root)))
    (kdb-rg--visit
     (minibuffer-with-setup-hook
         (:append (lambda ()
                    ;; Vertical's own setup (up/down, more rows), hooked only when it's on everywhere.
                    (unless (memq #'icomplete--vertical-minibuffer-setup icomplete-minibuffer-setup-hook)
                      (icomplete--vertical-minibuffer-setup))
                    (use-local-map (make-composed-keymap kdb-rg-minibuffer-map (current-local-map)))))
       (completing-read
        (format "%s (%d%s, C-c C-o to a buffer): " pattern (length lines)
                (if (> (cdr found) (length lines)) (format " of %d" (cdr found)) ""))
        (lambda (string pred action)
          (if (eq action 'metadata)
              '(metadata (category . kdb-rg) (display-sort-function . identity)
                         (cycle-sort-function . identity))
            (complete-with-action action lines string pred)))
        nil t))
     root)))

(keymap-global-set "C-x g" #'kdb-rg)


;; Xref ==================================================== ;;

(use-package xref
  :ensure nil
  :defer t
  :config
  (setq
   xref-show-definitions-function #'xref-show-definitions-completing-read
   xref-show-xrefs-function #'xref-show-definitions-buffer
   xref-search-program 'ripgrep))



;; Which Key =============================================== ;;

(use-package which-key
  :ensure nil
  :hook (after-init . which-key-mode))


;; EditorConfig ============================================ ;;

(use-package editorconfig
  :ensure nil
  :hook (after-init . editorconfig-mode))


;; Isearch ================================================= ;;

(use-package isearch
  :ensure nil
  :bind (:map isearch-mode-map
              ("C-g" . isearch-cancel)
              ("M-/" . isearch-complete)
              ("M-e" . isearch-edit-string)
              ("M-s M-<" . isearch-beginning-of-buffer)
              ("M-s M->" . isearch-end-of-buffer))
  :config
  (setq
   search-whitespace-regexp ".*?"
   isearch-lazy-count t
   lazy-count-prefix-format nil
   lazy-count-suffix-format " (%s/%s)"
   isearch-wrap-pause 'no
   isearch-yank-on-move 'shift
   isearch-allow-scroll 'unlimited
   isearch-allow-motion t
   isearch-motion-changes-direction t
   isearch-repeat-on-direction-change t
   isearch-regexp-lax-whitespace t
   lazy-highlight-initial-delay 0.1)

  ;; Occur integration - show all matches in a buffer
  (define-key isearch-mode-map (kbd "M-s o") 'isearch-occur)

  (defun kdb-isearch-remove-failed-part ()
    "Remove the failing part of the search string."
    (interactive)
    (while (isearch-fail-pos)
      (isearch-pop-state)))
  (define-key isearch-mode-map (kbd "C-<backspace>") 'kdb-isearch-remove-failed-part)

  (define-key minibuffer-local-isearch-map (kbd "M-/") #'isearch-complete-edit))


;; Dabbrev ================================================= ;;

(use-package dabbrev
  :ensure nil
  :commands (dabbrev-expand dabbrev-completion)
  :config
  (setq
   dabbrev-abbrev-char-regexp "\\sw\\|\\s_"
   dabbrev-abbrev-skip-leading-regexp "[$*/=~']"
   dabbrev-case-fold-search nil
   dabbrev-upcase-means-case-search t
   dabbrev-ignored-buffer-modes
   '(archive-mode image-mode docview-mode pdf-view-mode)))


;; Diff Mode =============================================== ;;

(use-package diff-mode
  :ensure nil
  :defer t
  :hook ((diff-mode . (lambda ()
                        (setq-local truncate-lines t)
                        (diff-refine-hunk)
                        (outline-minor-mode 1))))
  :config
  (setq
   diff-refine nil  ; Disable refinement
   diff-font-lock-syntax nil  ; Disable syntax highlighting in diffs
   diff-font-lock-leading-indicator nil  ; Disable special indicator formatting
   diff-default-read-only t)  ; Make diff buffers read-only by default

  (defun kdb-diff-toggle-refine ()
    "Toggle diff refinement between 'navigation and nil."
    (interactive)
    (setq diff-refine (if diff-refine nil 'navigation))
    (if diff-refine
        (diff-refine-hunk)
      (diff-unrefine-hunk))
    (message "Diff refinement: %s" (if diff-refine "enabled" "disabled")))

  (defun kdb-diff-navigate-and-refine (orig-fun &rest args)
    "Automatically refine hunk after navigation."
    (apply orig-fun args)
    (when diff-refine
      (diff-refine-hunk)))

  (advice-add 'diff-hunk-next :around #'kdb-diff-navigate-and-refine)
  (advice-add 'diff-hunk-prev :around #'kdb-diff-navigate-and-refine)

  :bind (:map diff-mode-map
              ("C-c C-r" . kdb-diff-toggle-refine)
              ("n" . diff-hunk-next)
              ("p" . diff-hunk-prev)
              ("N" . diff-file-next)
              ("P" . diff-file-prev)
              ("k" . diff-hunk-kill)
              ("K" . diff-file-kill)
              ("RET" . diff-goto-source)
              ("o" . diff-goto-source)
              ("SPC" . scroll-up-command)
              ("S-SPC" . scroll-down-command)
              ("TAB" . diff-hunk-next)
              ("<backtab>" . diff-hunk-prev)))

;; Ediff =================================================== ;;

(use-package ediff
  :ensure nil
  :defer t
  :config
  (setq
   ediff-keep-variants nil
   ediff-merge-revisions-with-ancestor t
   ediff-show-clashes-only t
   ediff-split-window-function 'split-window-horizontally
   ediff-window-setup-function 'ediff-setup-windows-plain))


;; Dired =================================================== ;;

(use-package dired
  :ensure nil
  :commands (dired)
  :hook ((dired-mode . dired-hide-details-mode)
         (dired-mode . hl-line-mode))
  :config
  (setq
   dired-recursive-copies 'always
   dired-recursive-deletes 'always
   dired-auto-revert-buffer #'dired-directory-changed-p
   dired-free-space nil
   dired-isearch-filenames 'dwim
   dired-create-destination-dirs 'ask
   dired-vc-rename-file t
   dired-do-revert-buffer (lambda (dir) (not (file-remote-p dir)))
   dired-kill-when-opening-new-dired-buffer t
   dired-dwim-target t
   dired-ls-F-marks-symlinks t
   dired-deletion-confirmer 'y-or-n-p
   dired-mouse-drag-files t)

  (when (eq system-type 'darwin)
    (setq dired-use-ls-dired nil)); macOS ls doesn't support --dired

  :bind (:map dired-mode-map
              ("E" . dired-toggle-read-only)
              ("?" . dired-summary)
              ("C-c C-e" . wdired-change-to-wdired-mode)))

;; ShellExecute's "open" verb fails ("Unspecified error") for files whose
;; default app is a Store app (Media Player for .mp4); explorer.exe hands
;; any file to its default app.  Used by dired's & and agent-shell's links.
(when (eq system-type 'windows-nt)
  (define-advice shell-command-do-open (:override (files) explorer)
    (dolist (file files)
      (w32-shell-execute "open" "explorer.exe"
                         (format "\"%s\"" (subst-char-in-string
                                           ?/ ?\\ (expand-file-name file)))))))


;; Ibuffer ================================================= ;;

(use-package ibuffer
  :ensure nil
  :hook (ibuffer-mode . hl-line-mode)
  :config
  (setq
   ibuffer-expert t
   ibuffer-display-summary nil
   ibuffer-movement-cycle nil
   ibuffer-default-sorting-mode 'filename/process
   ibuffer-use-header-line t
   ibuffer-default-shrink-to-minimum-size nil

   ibuffer-show-empty-filter-groups nil  ; Hide empty groups
   ibuffer-saved-filter-groups
   '(("Default"
      ("EXWM: Browser" (or (and (mode . exwm-mode)
                                (name . "Firefox"))
                           (and (mode . exwm-mode)
                                (name . "Librewolf"))
                           (and (mode . exwm-mode)
                                (name . "Icecat"))))
      ("EXWM: Terminal" (and (mode . exwm-mode)
                             (name . "kitty")))
      ("EXWM: Other" (mode . exwm-mode))
      ("Emacs Config" (or (filename . "\\.emacs\\.d")
                          (name . "^\\*scratch\\*")
                          (name . "^\\*Messages\\*")))
      ("VC/Git" (or (name . "^\\*vc-")
                    (name . "^\\*git-")
                    (mode . diff-mode)
                    (mode . log-view-mode)))
      ("AI/Claude" (or (name . "^\\*Claude")
                      (mode . agent-shell-mode)
                      (mode . kdb-claude-print-mode)))
      ("Terminal" (or (mode . eshell-mode)
                      (mode . shell-mode)
                      (mode . term-mode)
                      (name . "^\\*eat\\*")))
      ("Org" (or (mode . org-mode)
                 (mode . org-agenda-mode)
                 (filename . "\\.org$")))
      ("Programming" (derived-mode . prog-mode))
      ("Dired" (mode . dired-mode))
      ("Completion" (or (name . "^\\*Completions\\*")
                        (name . "^\\*Flymake")
                        (name . "^\\*corfu")))
      ("Help/Info" (or (name . "^\\*Help\\*")
                       (name . "^\\*Apropos\\*")
                       (name . "^\\*info\\*")
                       (name . "^\\*Man ")))
      ("Special" (name . "^\\*")))))

  (add-hook 'ibuffer-mode-hook
            (lambda () (ibuffer-switch-to-saved-filter-groups "Default")))

  :bind (:map ibuffer-mode-map
              ("M-o" . kdb-pane-next)
              ("/" . ibuffer-filter-by-name)))


;; Project ================================================= ;;

(use-package project
  :ensure nil
  :defer t
  :config
  (setq
   vc-directory-exclusion-list (seq-union vc-directory-exclusion-list '("node_modules" "elpa" ".sl"))
   project-vc-extra-root-markers '(".envrc" "package.json" ".project" ".sl")
   project-prune-zombie-projects '((prompt . project-prune-zombies-default)))

  ;; Use fd instead of find for project file listing (much faster)
  (when (executable-find "fd")
    (defvar kdb--project-files-cache (make-hash-table :test #'equal))
    (defvar kdb--project-files-refreshing (make-hash-table :test #'equal))

    (defun kdb--fd-args (roots)
      "fd arguments listing all files under ROOTS."
      (append '("--type" "f" "--hidden" "--follow" "--exclude" ".git")
              (mapcan (lambda (dir) (list "--search-path" (expand-file-name dir)))
                      roots)))

    (defun kdb--project-files-refresh (roots)
      "Re-list ROOTS with fd in the background and update the cache."
      (unless (gethash roots kdb--project-files-refreshing)
        (let ((buf (generate-new-buffer " *fd*")))
          (puthash roots t kdb--project-files-refreshing)
          (make-process
           :name "fd" :buffer buf :noquery t
           :command (cons "fd" (kdb--fd-args roots))
           :stderr (get-buffer-create " *fd-stderr*")
           :sentinel (lambda (proc _)
                       (unless (process-live-p proc)
                         (when (and (eq (process-status proc) 'exit)
                                    (zerop (process-exit-status proc)))
                           (puthash roots
                                    (with-current-buffer buf
                                      (split-string (buffer-string) "\n" t))
                                    kdb--project-files-cache))
                         (remhash roots kdb--project-files-refreshing)
                         (kill-buffer buf)))))))

    (defun kdb-project-files-fd (project &optional dirs)
      "Files in PROJECT (or DIRS) via fd, cached per root list.
The first call runs fd synchronously; later calls return the cache
and refresh it in the background."
      (let* ((roots (or dirs (list (project-root project))))
             (cached (gethash roots kdb--project-files-cache)))
        (if cached
            (progn (kdb--project-files-refresh roots) cached)
          (puthash roots (apply #'process-lines "fd" (kdb--fd-args roots))
                   kdb--project-files-cache))))
    (cl-defmethod project-files ((project (head vc)) &optional dirs)
      (kdb-project-files-fd project dirs))))


;; Eshell ================================================== ;;

(use-package eshell
  :ensure nil
  :commands eshell
  :config
  (setq eshell-history-size 10000
        eshell-buffer-maximum-lines 10000
        eshell-scroll-to-bottom-on-input t
        eshell-destroy-buffer-when-process-dies t)

  (defun kdb-eshell-prompt ()
    "Custom Eshell prompt."
    (concat
     (propertize (abbreviate-file-name (eshell/pwd)) 'face 'font-lock-keyword-face)
     (if (zerop (user-uid)) " # " " $ ")))

  (setq eshell-prompt-function 'kdb-eshell-prompt
        eshell-prompt-regexp "^[^#$\n]* [#$] "))


;; Orderless =============================================== ;;

(use-package orderless
  :ensure t
  :bind (:map minibuffer-local-completion-map
              ("SPC" . nil)
              ("?" . nil))
  :config
  (setq orderless-matching-styles '(orderless-initialism orderless-flex orderless-regexp)
        completion-styles '(orderless basic)
        completion-category-overrides '((file (styles basic partial-completion))))

  ;; fido-mode forces completion-styles to (flex) on every minibuffer entry,
  ;; puts flex in front of each category's styles, and turns off scrolling.
  ;; Override it after fido's setup hook runs.
  (defun kdb-orderless-override-fido ()
    "Restore orderless as the completion style in fido-mode."
    (when (and (bound-and-true-p icomplete-mode)
               (not (eq (car-safe completion-styles) 'orderless)))
      (setq-local completion-styles '(orderless basic)
                  completion-category-defaults nil
                  icomplete-scroll t)))
  (add-hook 'minibuffer-setup-hook #'kdb-orderless-override-fido 10))


;; Icomplete =============================================== ;;

(use-package icomplete
  :ensure nil
  :hook (after-init . fido-mode)
  :config
  (setq icomplete-tidy-shadowed-file-names t
        icomplete-show-matches-on-no-input t
        icomplete-compute-delay 0
        icomplete-max-delay-chars 0
        icomplete-delay-completions-threshold 0
        icomplete-hide-common-prefix nil
        icomplete-prospects-height 2
        icomplete-with-completion-tables t
        icomplete-scroll t))


;; Minibuffer ============================================== ;;

(use-package minibuffer
  :ensure nil
  :config
  (setq
   completions-format 'one-column
   completion-show-help nil
   completion-show-inline-help nil
   ;; completion-auto-help 'always
   completion-auto-help nil
   completions-detailed t
   completion-ignore-case t
   read-buffer-completion-ignore-case t
   completions-max-height 14
   completions-header-format nil
   enable-recursive-minibuffers t
   completions-sort 'historical
   read-answer-short t
   ;; Leaving a prompt keeps windows opened meanwhile (by a Claude session,
   ;; say) instead of putting back the layout it started with.
   read-minibuffer-restore-windows nil))

;;; ============================================================
;;;                   DEVELOPMENT TOOLS
;;; ============================================================

;; Eglot (LSP) ============================================= ;;

(use-package eglot
  :ensure nil
  :hook ((typescript-ts-mode tsx-ts-mode js-ts-mode css-ts-mode html-ts-mode
          c-ts-mode c++-ts-mode rust-ts-mode zig-ts-mode csharp-mode csharp-ts-mode)
         . eglot-ensure)
  :bind (:map eglot-mode-map
              ("C-c c r" . eglot-rename)
              ("C-c c f" . eglot-format-buffer)
              ("C-c c o" . eglot-code-action-organize-imports)
              ("C-c c a" . eglot-code-actions)
              ("C-." . eglot-code-actions)
              ("C-c c q" . eglot-code-action-quickfix)
              ("C-c c e" . eglot-code-action-extract)
              ("C-c c j" . eglot-code-action-inline)
              ("C-c c k" . eglot-code-action-rewrite)
              ("C-c c i" . eglot-find-implementation)
              ("C-c c d" . eglot-find-declaration)
              ("C-c c t" . eglot-find-typeDefinition)
              ("C-c c h" . eldoc))
  :init
  ;; No events buffer: logging every JSON message slows big servers.
  (setq eglot-events-buffer-config '(:size 0 :format full))
  :config
  (setq
   eglot-sync-connect 0
   ;; Changes batched per pause, not sent per key; a request such as
   ;; completion sends the pending ones first.
   eglot-send-changes-idle-time 0.3
   eglot-autoshutdown t
   eglot-extend-to-xref t
   eglot-ignored-server-capabilities '(:hoverProvider
                                       :documentHighlightProvider
                                       :semanticTokensProvider
                                       :inlayHintProvider))

  ;; Language Servers
  (add-to-list 'eglot-server-programs '((csharp-mode csharp-ts-mode) . ("csharp-ls")))
  (add-to-list 'eglot-server-programs '(typescript-ts-mode . ("typescript-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs '(html-ts-mode . ("vscode-html-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs '(css-ts-mode . ("vscode-css-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs '(json-ts-mode . ("vscode-json-language-server" "--stdio")))
  (add-to-list 'eglot-server-programs '((c++-ts-mode c-ts-mode)
                                        . ("clangd"
                                           "-j=8"
                                           "--log=error"
                                           "--malloc-trim"
                                           "--background-index"
                                           "--clang-tidy"
                                           "--cross-file-rename"
                                           "--completion-style=detailed"
                                           "--pch-storage=memory"
                                           "--header-insertion=never"
                                           "--header-insertion-decorators=0")))

  ;; Show all of the available eldoc information when we want it. This way Flymake errors
  ;; don't just get clobbered by docstrings.
  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              "Make sure Eldoc will show us all of the feedback at point."
              (setq-local eldoc-documentation-strategy
                          #'eldoc-documentation-compose))))

;; NOTE: Be sure to grab the latest release 'https://github.com/blahgeek/emacs-lsp-booster/releases'
;; and place in PATH

;; Eglot Booster =========================================== ;;

(use-package eglot-booster
  :after eglot
  :vc (:url "https://github.com/jdtsmith/eglot-booster" :rev :newest)
  :config
  (when (executable-find "emacs-lsp-booster")
    (eglot-booster-mode)))

;; Flymake ================================================= ;;

(use-package flymake
  :ensure nil
  :config
  (setq
   flymake-suppress-zero-counters t
   flymake-no-changes-timeout 0.5 ; Small delay helps performance
   flymake-wrap-around nil
   flymake-start-on-newline nil ; Don't check on every newline
   flymake-mode-line-format
   '("" flymake-mode-line-exception flymake-mode-line-counters)
   flymake-mode-line-counter-format
   '(" " flymake-mode-line-error-counter
     flymake-mode-line-warning-counter
     flymake-mode-line-note-counter ""))


  (defun kdb-flymake-quickfix ()
    "Apply quickfix at point if available."
    (interactive)
    (when-let* ((diag (get-char-property (point) 'flymake-diagnostic)))
      (when-let* ((data (flymake-diagnostic-data diag)))
        (when (plist-get data :quickfix)
          (funcall (plist-get data :quickfix))))))

  (defun kdb-flymake-goto-next-error-only ()
    "Go to next error, skipping warnings and notes."
    (interactive)
    (flymake-goto-next-error nil '(:error)))

  (defun kdb-flymake-goto-prev-error-only ()
    "Go to previous error, skipping warnings and notes."
    (interactive)
    (flymake-goto-prev-error nil '(:error)))

  (define-key ctl-x-x-map "m" #'flymake-mode)

  :bind (:map flymake-mode-map
              ("C-c f s" . flymake-start)
              ("C-c f d" . flymake-show-buffer-diagnostics)
              ("C-c f D" . flymake-show-project-diagnostics)
              ("C-c f n" . kdb-flymake-goto-next-error-only)
              ("C-c f p" . kdb-flymake-goto-prev-error-only)
              ("C-c f q" . kdb-flymake-quickfix)
              ("M-n" . flymake-goto-next-error)
              ("M-p" . flymake-goto-prev-error))
  :hook (prog-mode . kdb-flymake-maybe)
  :init
  (defun kdb-flymake-maybe ()
    "Flymake in code buffers, but not *scratch*: Emacs won't byte-compile
its untrusted text, so there it only says it's disabling the checker."
    (unless (derived-mode-p 'lisp-interaction-mode)
      (flymake-mode 1)))
  (add-hook 'flymake-mode-hook
            (lambda ()
              (setq eldoc-documentation-functions
                    (cons 'flymake-eldoc-function
                          (delq 'flymake-eldoc-function eldoc-documentation-functions))))))


;; Eldoc =================================================== ;;

(use-package eldoc
  :ensure nil
  :hook (after-init . global-eldoc-mode))

;; Exec Path From Shell ==================================== ;;

;; `when', not :if: :ensure installs the package before :if is checked.
(when (eq system-type 'darwin)
  (use-package exec-path-from-shell
    :ensure t
    :init
    ;; A login shell, not an interactive one: .zshrc's prompt and plugins
    ;; would load for nothing.
    (setq exec-path-from-shell-variables '("PATH" "SSH_AUTH_SOCK")
          exec-path-from-shell-arguments '("-l")
          exec-path-from-shell-check-startup-files nil)
    :config
    (exec-path-from-shell-initialize)))


;; Tools installed in the user profile (opencode's installer, npm's global
;; prefix: claude-agent-acp, ccusage; Antigravity's agy) aren't always on
;; PATH.  Both lists: exec-path for programs Emacs starts, PATH for shell
;; commands.
(dolist (dir '(".opencode/bin" ".npm-global/bin" ".gemini/bin"))
  (kdb-add-to-path (expand-file-name dir (or (getenv "USERPROFILE") "~"))))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
(require 'init-theme)   ; cross-platform theme switching (s-t / s-T)

;; Full path for askpass and for Claude sessions starting sibling sessions;
;; Emacs's bin dir isn't always on PATH (Windows).
(setenv "EMACSCLIENT"
        (expand-file-name (concat (if kdb-neomacs-p "neomacsclient" "emacsclient")
                                  (and (eq system-type 'windows-nt) ".exe"))
                          invocation-directory))
;; Their emacsclient reaches this Emacs: NEO Emacs serves under its own name.
;; Windows' server is a file over TCP; elsewhere a socket, which a server
;; file setting would override.
(when kdb-neomacs-p
  (setenv (if (eq system-type 'windows-nt) "EMACS_SERVER_FILE" "EMACS_SOCKET_NAME")
          server-name))

;; SSH/Git passphrase prompts via emacs-askpass (subprocesses have no TTY).
(let ((askpass (seq-find #'file-exists-p
                         (list (expand-file-name "~/.local/bin/emacs-askpass")
                               (expand-file-name "~/dotfiles/bin/.local/bin/emacs-askpass")))))
  (when askpass
    (setenv "SSH_ASKPASS" askpass)
    (setenv "GIT_ASKPASS" askpass)
    ;; macOS/Windows have no DISPLAY, so ssh won't use askpass unforced
    (when (memq system-type '(darwin windows-nt))
      (setenv "SSH_ASKPASS_REQUIRE" "force"))))

;; server-running-p trusts any live PID; on Windows a reused PID leaves a
;; stale server file that blocks server-start and --daemon.
(when (eq system-type 'windows-nt)
  (let ((file (expand-file-name (if kdb-neomacs-p "neomacs" "server")
                                (locate-user-emacs-file "server/"))))
    (when (file-exists-p file)
      (let ((pid (with-temp-buffer
                   (insert-file-contents-literally file)
                   (and (looking-at "127\\.0\\.0\\.1:[0-9]+ \\([0-9]+\\)")
                        (string-to-number (match-string 1)))))
            (case-fold-search t))
        ;; emacs.exe, or neomacs.exe / runneomacs.exe
        (unless (and pid (string-match-p
                          "\\`\\(?:run\\)?\\(?:neo\\)?emacs"
                          (or (alist-get 'comm (process-attributes pid)) "")))
          (delete-file file))))))

(add-hook 'after-init-hook
          (lambda ()
            (require 'server)
            (unless (or (daemonp) (server-running-p))
              (server-start))))

(defun kdb-load-init-vc ()
  "Load init-vc configuration once."
  (unless (featurep 'init-vc)
    (require 'init-vc)))

;; Only Git: otherwise every file visit probes 8 VC backends (slow on Windows).
(setq vc-handled-backends '(Git))
;; Shortly after startup, so diff-hl and the rest of init-vc are active.
(run-with-idle-timer 1 nil #'kdb-load-init-vc)

(autoload 'kdb-vc-transient "init-vc" "VC transient menu" t)
(global-set-key (kbd "C-c g") 'kdb-vc-transient)

(add-hook 'vc-dir-mode-hook #'kdb-load-init-vc)
(with-eval-after-load 'vc-dir (kdb-load-init-vc))
(with-eval-after-load 'log-view (kdb-load-init-vc))

(with-eval-after-load 'org
  (require 'init-org))

(global-set-key (kbd "C-c o a") #'org-agenda)
(global-set-key (kbd "C-c o c") #'org-capture)
(global-set-key (kbd "C-c o d") #'deft)
;; Autoload from org, not init-org: loading org requires init-org, so
;; loading init-org directly would run it twice.
(autoload 'kdb/pandoc-convert "org" nil t)
(autoload 'kdb/markdown-export "org" nil t)
(dolist (binding '(("M" . kdb/markdown-to-org) ("o" . kdb/note-new)
                   ("RET" . kdb/note-capture) ("n" . kdb/add-contact)
                   ("m" . kdb/add-meeting-note) ("1" . kdb/log-1on1)
                   ("w" . kdb/log-win) ("i" . kdb/log-issue)
                   ("F" . kdb/log-feedback) ("u" . kdb/log-followup)
                   ("G" . kdb/set-goals) ("v" . kdb/view-person)
                   ("V" . kdb/view-person-all-years) ("r" . kdb/review-prep)
                   ("!" . kdb/attention) ("D" . kdb/daily-notes)
                   ("W" . kdb/weekly-review) ("f" . kdb/search-all)
                   ("j" . kdb/find-contact) ("s" . kdb/search-contacts)
                   ("C" . kdb/open-contacts) ("N" . kdb/open-notes)
                   ("p" . kdb/open-people)))
  (autoload (cdr binding) "org" nil t)
  (global-set-key (kbd (concat "C-c o " (car binding))) (cdr binding)))
(with-eval-after-load 'deft (require 'org))
(global-set-key (kbd "C-c o P") #'kdb/pandoc-convert)

;; EPA — built-in GPG encryption (symmetric, password-based)
(setq epa-file-encrypt-to nil              ; Always prompt (symmetric by default)
      epa-file-select-keys nil             ; Skip public key selection → symmetric
      epa-file-cache-passphrase-for-symmetric-encryption t
      epa-armor t)                         ; ASCII armor for version control

(defun kdb-encrypt-file ()
  "Encrypt current file. Saves as .gpg and deletes the original."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "Buffer has no file")))
         (gpg-file (concat file ".gpg")))
    (when (string-suffix-p ".gpg" file)
      (user-error "File is already encrypted"))
    (when (yes-or-no-p (format "Encrypt %s and delete unencrypted copy? "
                               (file-name-nondirectory file)))
      (let ((content (buffer-string)))
        (with-temp-file gpg-file
          (insert content))
        (delete-file file)
        (kill-buffer)
        (find-file gpg-file)
        (message "Encrypted to %s" (file-name-nondirectory gpg-file))))))

(defun kdb-decrypt-file ()
  "Decrypt current .gpg file. Saves without .gpg and deletes the encrypted copy."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "Buffer has no file"))))
    (unless (string-suffix-p ".gpg" file)
      (user-error "File is not encrypted (.gpg)"))
    (let ((plain-file (string-remove-suffix ".gpg" file)))
      (when (yes-or-no-p (format "Decrypt to %s and delete encrypted copy? "
                                 (file-name-nondirectory plain-file)))
        (let ((content (buffer-string)))
          (with-temp-file plain-file
            (insert content))
          (delete-file file)
          (kill-buffer)
          (find-file plain-file)
          (message "Decrypted to %s" (file-name-nondirectory plain-file)))))))

(global-set-key (kbd "C-c s e") #'kdb-encrypt-file)
(global-set-key (kbd "C-c s d") #'kdb-decrypt-file)
(global-set-key (kbd "C-c s c") #'epa-dired-do-encrypt)

(unless (or (display-graphic-p) (daemonp))
  (require 'init-terminal))



;; Marginalia ============================================== ;;

(use-package marginalia
  :ensure t
  :hook (after-init . marginalia-mode)
  :config
  (setq marginalia-max-relative-age 0
        marginalia-align-offset 10))


;; HL Todo ================================================= ;;

(use-package hl-todo
  :ensure t
  :hook (after-init . global-hl-todo-mode))


;; Corfu (Completion) ====================================== ;;

(use-package corfu
  :ensure t
  :hook (after-init . global-corfu-mode)
  :bind (:map corfu-map ("<tab>" . corfu-complete))
  :config
  (setq corfu-preview-current nil
        corfu-min-width 20
        corfu-popupinfo-delay '(1.25 . 0.5))
  (corfu-popupinfo-mode 1) ; shows documentation after `corfu-popupinfo-delay'

  ;; Sort by input history (no need to modify `corfu-sort-function').
  (with-eval-after-load 'savehist
    (corfu-history-mode 1)
    (add-to-list 'savehist-additional-variables 'corfu-history)))


;; Cape ==================================================== ;;

(use-package cape
  :after corfu
  :config
  (dolist (func '(cape-dabbrev
                  cape-file
                  cape-keyword
                  ;; cape-elisp-symbol
                  cape-sgml))
    (add-to-list 'completion-at-point-functions func))

  ;; https://github.com/minad/corfu/wiki#continuously-update-the-candidates
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster))


;; Tempel (Templates) ====================================== ;;

(use-package tempel
  :bind (("C-<tab>" . tempel-complete)
         ("M-+" . tempel-insert))
  :config
  (define-key tempel-map (kbd "M-n") #'tempel-next)
  (define-key tempel-map (kbd "M-p") #'tempel-previous)
  (define-key tempel-map (kbd "C-g") #'tempel-abort))

;; Tempel Collection ======================================= ;;

(use-package tempel-collection
  :after tempel)

;; Tree-sitter (Built-in Emacs 31) ======================== ;;

;; Use tree-sitter modes for the languages whose grammar is installed.
;; `setq' skips the variable's :set, which is what adds the remaps; and t
;; would remap languages without a grammar too, which then ask to install
;; one on every visit.  Calling the setter directly avoids loading cus-edit.
(defun kdb-treesit-grammar-p (lang)
  "Non-nil if LANG's grammar is installed.
Looks for the file where Emacs installs grammars rather than loading it
as `treesit-language-available-p' does: on Windows that's a virus scan
of each one, and a missing one is searched for on all of PATH.
Elsewhere system-wide grammars count too."
  (or (locate-file (or (car (alist-get lang treesit-load-name-override-list))
                       (format "libtree-sitter-%s" lang))
                   (append treesit-extra-load-path
                           (list (locate-user-emacs-file "tree-sitter")))
                   (list module-file-suffix))
      (and (not (eq system-type 'windows-nt))
           (treesit-language-available-p lang))))

(when (and (require 'treesit nil t) (treesit-available-p))
  (let* ((langs '((csharp . c-sharp) (js . javascript) (c++ . cpp) (c-or-c++ . cpp)
                  (mhtml . html) (go-mod . gomod) (go-work . gowork)))
         (grammar-p (lambda (mode)
                      (let ((name (intern (string-remove-suffix "-ts-mode" (symbol-name mode)))))
                        (and (fboundp mode) (kdb-treesit-grammar-p (alist-get name langs name)))))))
    (if (boundp 'treesit-major-mode-remap-alist)
        (funcall (get 'treesit-enabled-modes 'custom-set) 'treesit-enabled-modes
                 (seq-filter grammar-p (seq-uniq (mapcar #'cdr treesit-major-mode-remap-alist))))
      ;; Before Emacs 31 there's no remap registry, and the modes with no
      ;; older mode to replace aren't in auto-mode-alist: both by hand.
      (dolist (remap '((c-mode . c-ts-mode) (c++-mode . c++-ts-mode) (c-or-c++-mode . c-or-c++-ts-mode)
                       (csharp-mode . csharp-ts-mode) (js-mode . js-ts-mode) (javascript-mode . js-ts-mode)
                       (js-json-mode . json-ts-mode) (css-mode . css-ts-mode) (python-mode . python-ts-mode)
                       (sh-mode . bash-ts-mode) (java-mode . java-ts-mode) (ruby-mode . ruby-ts-mode)
                       (conf-toml-mode . toml-ts-mode)))
        (when (funcall grammar-p (cdr remap))
          (add-to-list 'major-mode-remap-alist remap)))
      (dolist (mode '(("\\.ts\\'" . typescript-ts-mode) ("\\.tsx\\'" . tsx-ts-mode)
                      ("\\.ya?ml\\'" . yaml-ts-mode) ("\\.rs\\'" . rust-ts-mode)
                      ("\\.go\\'" . go-ts-mode) ("/go\\.mod\\'" . go-mod-ts-mode)
                      ("\\(?:Dockerfile\\|\\.dockerfile\\)\\'" . dockerfile-ts-mode)))
        (when (funcall grammar-p (cdr mode))
          (add-to-list 'auto-mode-alist mode))))))

;; Grammar sources for treesit-install-language-grammar
(with-eval-after-load 'treesit
  (dolist (source '((typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
                    (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
                    (javascript "https://github.com/tree-sitter/tree-sitter-javascript")
                    (c-sharp "https://github.com/tree-sitter/tree-sitter-c-sharp")
                    (python "https://github.com/tree-sitter/tree-sitter-python")
                    (json "https://github.com/tree-sitter/tree-sitter-json")
                    (css "https://github.com/tree-sitter/tree-sitter-css")
                    (html "https://github.com/tree-sitter/tree-sitter-html")
                    (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml")
                    (toml "https://github.com/tree-sitter/tree-sitter-toml")
                    (bash "https://github.com/tree-sitter/tree-sitter-bash")
                    (c "https://github.com/tree-sitter/tree-sitter-c")
                    (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
                    (rust "https://github.com/tree-sitter/tree-sitter-rust")
                    (go "https://github.com/tree-sitter/tree-sitter-go")
                    (zig "https://github.com/maxxnino/tree-sitter-zig")
                    (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
                    (java "https://github.com/tree-sitter/tree-sitter-java")
                    (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src")
                    (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")))
    (add-to-list 'treesit-language-source-alist source)))

;;; ============================================================
;;;                  PROGRAMMING LANGUAGES
;;; ============================================================

;; Markdown Mode =========================================== ;;

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  ;; On load, not at startup: a miss searches the whole PATH.
  :config (setq markdown-command (if (executable-find "multimarkdown") "multimarkdown" "pandoc"))
  :bind (:map markdown-mode-map
              ("C-c C-e" . markdown-do)
              ;; Export through org (C-c C-c e); the native one needs multimarkdown
              ([remap markdown-export] . kdb/markdown-export)))



;; Tree-sitter Expand ====================================== ;;

(use-package treesit-expand
  :ensure nil
  :vc (:url "https://github.com/kborling/treesit-expand" :rev :newest)
  :bind (("C-=" . treesit-expand-dwim)
         ("C--" . treesit-contract-region)
         ("C-c e e" . treesit-expand-region)
         ("C-c e q" . treesit-expand-reset)))


;; Multiple Cursors ======================================== ;;

(use-package multiple-cursors
  :bind (("C->" . mc/mark-next-like-this)
         ("C-<" . mc/mark-previous-like-this)
         ("C-'" . mc/mark-all-like-this)
         ("C-S-c C-S-c" . mc/mark-edit-lines)))


;; So Long ================================================= ;;

(use-package so-long
  :ensure nil
  :hook (after-init . global-so-long-mode))


;; Angular Mode ============================================ ;;

(use-package angular-mode
  :vc (:url "https://github.com/kborling/angular-mode" :rev :newest)
  :defer t)

;; HTML Mode =============================================== ;;

(use-package mhtml-mode
  :ensure nil
  :mode "\\.cshtml\\'"
  :bind (:map mhtml-mode-map
              ("C-c C-d" . nil)))

(with-eval-after-load 'mhtml-ts-mode
  (define-key mhtml-ts-mode-map (kbd "C-c C-d") nil))


;; Memmet Mode ============================================= ;;

(use-package memmet-mode
  :vc (:url "https://github.com/kborling/memmet-mode" :rev :newest)
  :hook ((mhtml-mode mhtml-ts-mode) . memmet-mode)
  :config
  (with-eval-after-load 'mhtml-mode
    (keymap-set mhtml-mode-map "C-<tab>" #'memmet-expand))
  (with-eval-after-load 'mhtml-ts-mode
    (keymap-set mhtml-ts-mode-map "C-<tab>" #'memmet-expand)))


;; XML Mode ================================================ ;;

(use-package nxml-mode
  :ensure nil
  :defer t
  :mode "\\.csproj\\'")


;; PowerShell ============================================== ;;

(use-package powershell
  :mode ("\\.ps[dm]?1\\'" . powershell-mode))


;; Conf Mode =============================================== ;;

(use-package conf-mode
  :ensure nil
  :defer t
  :mode "\\.sln\\'")


;; Dotnet ================================================== ;;

(defun kdb-dotnet--find-project ()
  "Find the nearest .csproj, .fsproj, or .sln file."
  (let ((root (or (locate-dominating-file default-directory
                    (lambda (d) (directory-files d nil "\\.\\(csproj\\|fsproj\\|sln\\)$")))
                  default-directory)))
    (car (directory-files root t "\\.\\(sln\\|csproj\\|fsproj\\)$"))))

(defun kdb-dotnet-run ()
  "Run the current .NET project."
  (interactive)
  (let ((proj (kdb-dotnet--find-project)))
    (compile (if proj
                 (format "dotnet run --project %s" (shell-quote-argument proj))
               "dotnet run"))))

(defun kdb-dotnet-build ()
  "Build the current .NET project."
  (interactive)
  (let ((proj (kdb-dotnet--find-project)))
    (compile (format "dotnet build -v n %s"
                     (if proj (shell-quote-argument proj) "")))))

(defun kdb-dotnet-test ()
  "Run tests for the current .NET project."
  (interactive)
  (let ((proj (kdb-dotnet--find-project)))
    (compile (format "dotnet test %s"
                     (if proj (shell-quote-argument proj) "")))))

(defun kdb-dotnet-command ()
  "Run a dotnet CLI command."
  (interactive)
  (let ((cmd (read-string "dotnet ")))
    (compile (concat "dotnet " cmd))))

(with-eval-after-load 'csharp-mode
  (dolist (binding '(("C-c n r" . kdb-dotnet-run)
                     ("C-c n b" . kdb-dotnet-build)
                     ("C-c n t" . kdb-dotnet-test)
                     ("C-c n !" . kdb-dotnet-command)))
    (define-key csharp-mode-map (kbd (car binding)) (cdr binding))
    (define-key csharp-ts-mode-map (kbd (car binding)) (cdr binding))))

;; EAT (Terminal) ========================================== ;;

(defvar eat--install-path)
(defvar eat-term-terminfo-directory)

(defun kdb-eat-local-terminfo ()
  "Point eat at terminfo compiled here by macOS's own `tic'.
eat ships it built by ncurses 6, which macOS's ncurses 5.7 can't read:
zsh says \"'eat-truecolor': unknown terminal type\".  Compiled once, and
again when eat's source changes; kept out of eat's own checkout."
  (let ((dir (locate-user-emacs-file "eat-terminfo/"))
        (src (expand-file-name "eat.ti" eat--install-path)))
    ;; Up to date unless the source is newer: equal times (same second) too.
    (unless (seq-some (lambda (f) (not (file-newer-than-file-p src f)))
                      (and (file-directory-p dir)
                           (directory-files-recursively dir "\\`eat-truecolor\\'")))
      (make-directory dir t)
      (let ((process-environment (cons (concat "TERMINFO=" dir) process-environment)))
        (call-process "/usr/bin/tic" nil nil nil "-x" src)))
    (setq eat-term-terminfo-directory dir)))

(use-package eat
  :vc (:url "https://codeberg.org/akib/emacs-eat" :rev :newest)
  :ensure t
  :commands eat
  ;; Terminal rows are sized ignoring `line-spacing'; extra spacing overflows the window.
  :hook (eat-mode . (lambda () (setq-local line-spacing nil)))
  :init
  ;; Eshell integration (not on Windows: eat runs commands via /usr/bin/env sh)
  (unless (eq system-type 'windows-nt)
    (add-hook 'eshell-load-hook #'eat-eshell-mode)
    (add-hook 'eshell-load-hook #'eat-eshell-visual-command-mode))
  :config
  (when (eq system-type 'darwin)
    (kdb-eat-local-terminfo))
  ;; Performance settings
  (setq eat-kill-buffer-on-exit t
        eat-enable-yank-to-terminal t
        eat-enable-directory-tracking t
        eat-enable-shell-command-history t)

  (setq eat-term-name "xterm-256color")

  (add-hook 'eat-mode-hook
            (lambda ()
              (define-key eat-semi-char-mode-map (kbd "C-c C-c") 'eat-self-input)
              (define-key eat-semi-char-mode-map (kbd "C-c C-e") 'eat-emacs-mode)
              (define-key eat-semi-char-mode-map (kbd "C-c C-j") 'eat-char-mode))))


;; EXWM (Window Manager) =================================== ;;

;; Only when Emacs is the window manager: init-exwm binds s-t, s-p, s-x and
;; the other launcher keys globally, which under StumpWM etc. take over
;; keys meant for Emacs (s-t's theme cycle).  `when', not :if, which
;; :ensure ignores: exwm got installed everywhere.
(when (and (memq window-system '(x))
           (equal (getenv "DESKTOP_SESSION") "exwm"))
  (use-package exwm
    :ensure t
    :defer t
    :config
    ;; Shrink fringes to 1 pixel
    (fringe-mode 1))
  (require 'init-exwm))

;; Tab Bar (Workspaces) ==================================== ;;

(defun kdb-tab-bar-status ()
  "The tab bar's right end: Claude's count, then `global-mode-string'."
  `((global menu-item
            ,(string-trim
              (concat (and (fboundp 'agent-shell-attention--indicator)
                           (format-mode-line (agent-shell-attention--indicator)))
                      " " (format-mode-line global-mode-string) " "))
            ignore)))

(defun kdb-tab--layout-panes (tab)
  "TAB's panes as (X Y W H BUFFER SELECTED) in 0..1, reading order.
The current tab's from its windows; another's from its saved layout."
  (if (eq (car tab) 'current-tab)
      (pcase-let ((`(,rx ,ry ,rx2 ,ry2) (window-pixel-edges (frame-root-window))))
        (mapcar (lambda (w)
                  (pcase-let ((`(,x ,y ,x2 ,y2) (window-pixel-edges w)))
                    (list (/ (float (- x rx)) (- rx2 rx)) (/ (float (- y ry)) (- ry2 ry))
                          (/ (float (- x2 x)) (- rx2 rx)) (/ (float (- y2 y)) (- ry2 ry))
                          (window-buffer w) (eq w (selected-window)))))
                (kdb-pane--windows)))
    (let (panes)
      (cl-labels ((walk (node x y w h)
                    (let* ((type (car node))
                           (kids (seq-filter (lambda (e) (memq (car-safe e) '(leaf hc vc)))
                                             (cdr node))))
                      (if (eq type 'leaf)
                          (let ((buffer (alist-get 'buffer (cdr node))))
                            (push (list x y w h (get-buffer (car-safe buffer))
                                        (eq (alist-get 'selected (cdr-safe buffer)) t))
                                  panes))
                        (let ((at 0.0))
                          (dolist (kid kids)
                            (let ((share (or (alist-get (if (eq type 'hc) 'normal-width 'normal-height)
                                                        (cdr kid))
                                             (/ 1.0 (length kids)))))
                              (if (eq type 'hc)
                                  (walk kid (+ x (* at w)) y (* share w) h)
                                (walk kid x (+ y (* at h)) w (* share h)))
                              (setq at (+ at share)))))))))
        (when-let* ((ws (alist-get 'ws tab)))
          (walk (cdr ws) 0.0 0.0 1.0 1.0)))
      (nreverse panes))))

(defvar kdb-tab--layout-images (make-hash-table :test #'equal)
  "Drawn tab layouts, by what was drawn: redrawing the tab bar reuses them.")

(defun kdb-tab--layout-image (panes)
  "A small drawing of PANES, each filled by its Claude session's state."
  (let* ((h (max 10 (round (* 0.8 (frame-char-height)))))
         (w (round (* 1.8 h)))
         (stroke (or (face-attribute 'tab-bar :foreground nil t) "gray60"))
         ;; The snapshot the 1 s redraw keeps, not a fresh scan per tab per redraw.
         (states (bound-and-true-p kdb-claude--waiting-drawn))
         (fill (lambda (buf)
                 (pcase (cdr (assq buf states))
                   ('input (face-foreground 'warning nil t))
                   ('done (face-foreground 'success nil t))
                   ('busy (face-foreground 'shadow nil t)))))
         (cells (mapcar (lambda (p)
                          (pcase-let ((`(,x ,y ,pw ,ph ,buf ,sel) p))
                            (list (+ 0.5 (* x (1- w))) (+ 0.5 (* y (1- h)))
                                  (max 1.5 (- (* pw (1- w)) 1.5)) (max 1.5 (- (* ph (1- h)) 1.5))
                                  (funcall fill buf) sel)))
                        panes))
         (key (list w h stroke cells)))
    (or (gethash key kdb-tab--layout-images)
        (progn
          (when (> (hash-table-count kdb-tab--layout-images) 300)
            (clrhash kdb-tab--layout-images))
          (puthash key
                   (create-image
                    (concat (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>" w h)
                            (mapconcat
                             (pcase-lambda (`(,x ,y ,cw ,ch ,fill ,sel))
                               (format "<rect x='%.1f' y='%.1f' width='%.1f' height='%.1f' rx='1.5' fill='%s' fill-opacity='%s' stroke='%s' stroke-width='%s'/>"
                                       x y cw ch (or fill "none") (if fill "0.9" "0")
                                       stroke (if sel "1.6" "0.8")))
                             cells "")
                            "</svg>")
                    'svg t :ascent 'center)
                   kdb-tab--layout-images)))))

(defun kdb-tab-name-layout (name tab _i)
  "NAME with a drawing of TAB's panes after its number.
For `tab-bar-tab-name-format-functions'; graphical frames only."
  (if-let* (((and (display-graphic-p) (image-type-available-p 'svg)))
            (panes (ignore-errors (kdb-tab--layout-panes tab))))
      (let ((at (if (string-match "\\`[0-9]+ " name) (match-end 0) 0))
            (face (get-text-property 0 'face name)))
        (concat (substring name 0 at)
                (propertize " " 'display (kdb-tab--layout-image panes) 'face face)
                (propertize " " 'face face)
                (substring name at)))
    name))

(defun kdb-tab-name-pad (tab i)
  "TAB's name, number I, with room on either side in the tab's own face.
NEO Emacs ignores a face's box width, which pads the tabs elsewhere.
For `tab-bar-tab-name-format-function': padding outside every format
function keeps the tab number first for those that look for it."
  (let* ((name (tab-bar-tab-name-format-default tab i))
         (pad (propertize " " 'display '(space :width (14))
                          'face (get-text-property 0 'face name))))
    (concat pad name pad)))

(use-package tab-bar
  :ensure nil
  :hook (after-init . tab-bar-mode)
  :config
  (setq tab-bar-close-button-show nil
        tab-bar-new-button-show nil
        tab-bar-tab-hints t            ; Show tab numbers in tab names
        ;; A narrow gap between tabs; the themes pad inside each tab.
        tab-bar-separator (propertize " " 'display '(space :width (4))))
  ;; NEO Emacs measures text slowly, and stretching tabs measures each one
  ;; on every redraw (a chat's output redraws many times a second).
  (when kdb-neomacs-p
    (setq tab-bar-auto-width nil
          tab-bar-tab-name-format-function #'kdb-tab-name-pad))
  ;; Tabs, then on the right, once: Claude's count, the time, battery.
  ;; Unless EXWM already put its workspace and clock there.
  (unless (memq 'kdb-exwm-tab-bar-workspace-name tab-bar-format)
    (setq tab-bar-format '(tab-bar-format-tabs tab-bar-separator
                           tab-bar-format-align-right kdb-tab-bar-status)))
  ;; Each tab: a drawing of its panes, coloured by what their sessions are at.
  (add-to-list 'tab-bar-tab-name-format-functions #'kdb-tab-name-layout t)
  ;; M-1..M-8 go to that tab, M-9 the last, M-0 the one you were just in.
  ;; Not in terminal Emacs, where M-digits split windows (init-terminal).
  (unless (bound-and-true-p kdb-terminal-mode)
    (customize-set-variable 'tab-bar-select-tab-modifiers '(meta))))

;; One workspace (tab) per project, each with its own windows and buffer
;; list, so C-x b only offers this project's buffers.  Nothing is written
;; into projects: no todo file, no session files.
(defvar kdb-tabs--restored nil
  "Non-nil once the saved tabs have been restored, or there were none.")

(defun kdb-tabs--own-frame-p (&optional frame)
  "Non-nil unless FRAME is a daemon's hidden startup frame, which has no tabs."
  (not (and (daemonp) (eq (or frame (selected-frame)) terminal-frame))))

(defun kdb-tabs-restore (&optional _frame)
  "Bring back last session's tabs, once, into a frame you can see.
A daemon runs this when its first client frame opens."
  (when (and (not kdb-tabs--restored) (kdb-tabs--own-frame-p))
    (setq kdb-tabs--restored t)
    (remove-hook 'server-after-make-frame-hook #'kdb-tabs-restore)
    (unless (bound-and-true-p tabspaces-mode) (tabspaces-mode 1))
    (when (file-exists-p tabspaces-session-file)
      (tabspaces-restore-session tabspaces-session-file))))

(defun kdb-tabs--may-save (&rest _)
  "Non-nil when saving the tabs won't wipe the saved session.
Not before they are restored, nor from a daemon's hidden frame."
  (and kdb-tabs--restored (kdb-tabs--own-frame-p)))

(defun kdb-tabs--save-closing-frame (frame)
  "Save the tabs when the last frame you can see closes.
A daemon keeps running, and has nothing to save from afterwards."
  (when (and (bound-and-true-p tabspaces-mode)
             (kdb-tabs--own-frame-p frame)
             (null (seq-remove (lambda (f) (or (eq f frame) (not (kdb-tabs--own-frame-p f))))
                               (frame-list))))
    (with-selected-frame frame
      (tabspaces--save-session-smart))))

(use-package tabspaces
  :defer t
  :init
  ;; Loads dired and vc; keep it out of startup.
  (run-with-idle-timer 0.5 nil (lambda ()
                                 (unless (bound-and-true-p tabspaces-mode) (tabspaces-mode 1))
                                 (unless (daemonp) (kdb-tabs-restore))))
  (when (daemonp)
    (add-hook 'server-after-make-frame-hook #'kdb-tabs-restore))
  ;; NEO Emacs keeps its own tabs.
  (when kdb-neomacs-p
    (setq tabspaces-session-file (expand-file-name "tabsession.el" user-emacs-var-directory)))
  :custom
  (tabspaces-keymap-prefix "C-c TAB")
  (tabspaces-use-filtered-buffers-as-default (not (eq window-system 'x))) ; EXWM apps stay global
  (tabspaces-default-tab "Default")
  (tabspaces-remove-to-default t)
  (tabspaces-include-buffers '("*scratch*" "*Messages*"))
  (tabspaces-initialize-project-with-todo nil)
  (tabspaces-initialize-project-with-vc nil)
  ;; Tabs and their buffers (Claude sessions included) come back after a
  ;; restart, from ~/.emacs.d/tabsession.el; saved on exit, when the last
  ;; frame closes, and every 10 idle minutes in case Emacs dies.
  (tabspaces-session t)
  (tabspaces-session-auto-save-delay 600)
  ;; All tabs in that one file: per-project files would land in projects.
  (tabspaces-session-project-session-store nil)
  :bind (:map tabspaces-command-map
              ("f" . tab-bar-switch-to-next-tab)
              ("p" . tab-bar-switch-to-prev-tab))
  :config
  (advice-add 'tabspaces--save-session-smart :before-while #'kdb-tabs--may-save)
  (add-hook 'delete-frame-functions #'kdb-tabs--save-closing-frame))


;; Evil Mode (Vim Emulation) =============================== ;;

(use-package evil
  :ensure t
  :defer t
  :init
  (setq evil-want-integration t
        evil-want-keybinding nil
        evil-want-C-u-scroll t
        evil-undo-system 'undo-redo
        evil-respect-visual-line-mode t)
  :config
  (evil-set-leader 'normal (kbd "SPC")))

(use-package evil-collection
  :ensure t
  :after evil
  :config
  (evil-collection-init)
  ;; It deletes these from `special-mode-map' itself, for every buffer, so
  ;; g stopped refreshing lists (Claude history, Dired-like modes) outside
  ;; evil too.  Evil's own state maps come first, so its buffers keep its keys.
  (define-key special-mode-map "g" #'revert-buffer)
  (define-key special-mode-map "h" #'describe-mode)
  (define-key special-mode-map "?" #'describe-mode)
  (define-key special-mode-map "0" #'digit-argument))

(defvar kdb-evil-buffer-list nil
  "List of buffer patterns where 'evil-mode' is enabled.")

(defvar kdb-evil-project-list nil
  "List of project roots where 'evil-mode' is enabled.
Set in personal.el, e.g. (setq kdb-evil-project-list \\='(\"/path/to/project\"))")

(defun kdb-evil-toggle ()
  "Toggle 'evil-mode' globally."
  (interactive)
  (if (bound-and-true-p evil-mode)
      (progn (evil-mode -1) (message "Evil mode disabled"))
    (evil-mode 1) (message "Evil mode enabled")))

(defun kdb-evil-toggle-buffer ()
  "Toggle 'evil-local-mode' in current buffer."
  (interactive)
  (if (bound-and-true-p evil-local-mode)
      (progn (evil-local-mode -1) (message "Evil disabled in buffer"))
    (unless (bound-and-true-p evil-mode) (require 'evil))
    (evil-local-mode 1) (message "Evil enabled in buffer")))

(defun kdb-evil-auto-enable ()
  "Auto-enable 'evil-local-mode' based on project or buffer patterns."
  (when (and (not (minibufferp))
             (not (bound-and-true-p evil-local-mode)))
    (let ((file (or buffer-file-name default-directory "")))
      (when (or (cl-some (lambda (pat) (string-match-p pat (buffer-name))) kdb-evil-buffer-list)
                (cl-some (lambda (root) (string-prefix-p (expand-file-name root) file)) kdb-evil-project-list))
        (unless (bound-and-true-p evil-mode) (require 'evil))
        (evil-local-mode 1)))))

(add-hook 'find-file-hook #'kdb-evil-auto-enable)

(global-set-key (kbd "C-c t v") #'kdb-evil-toggle)
(global-set-key (kbd "C-c t V") #'kdb-evil-toggle-buffer)

;; SQL ===================================================== ;;
;; Azure SQL and PostgreSQL sessions, scripts and the C-c d menu.
(require 'init-sql)

;; Local models (Ollama) =================================== ;;
;; Open coding models run locally: completion and chat (gptel, minuet).
(require 'init-local-models)

;; Claude ================================================= ;;
;; agent-shell and friends, keys, and what runs in the background.  The
;; commands themselves load on first use (lisp/init-claude*.el).
(require 'init-claude-packages)

;; Web pages from Lisp, Playwright-like, where Emacs has WebKit (NEO Emacs on
;; macOS, or built with webview on Linux): for testing sites locally, by
;; hand, by agents or in ERT (lisp/init-web.el, loaded on first use).
(dolist (fn '(kdb-web-open kdb-web-goto kdb-web-back kdb-web-forward kdb-web-reload kdb-web-close kdb-web-pages
              kdb-web-snapshot kdb-web-text kdb-web-copy kdb-web-copy-url kdb-web-find kdb-web-blur
              kdb-web-click kdb-web-dblclick kdb-web-hover kdb-web-fill kdb-web-type kdb-web-press
              kdb-web-select kdb-web-check kdb-web-uncheck kdb-web-submit kdb-web-accept-next-dialog
              kdb-web-wait kdb-web-wait-idle kdb-web-expect kdb-web-expect-gone kdb-web-expect-url kdb-web-inspect kdb-web-locator
              kdb-web-console kdb-web-errors kdb-web-dialogs kdb-web-network kdb-web-screenshot kdb-web-dark-mode kdb-web-js
              kdb-web-browse-url))
  ;; Those for M-x as well (M-x kdb-web-open asks for the URL and shows it).
  (autoload fn "init-web" nil
            (memq fn '(kdb-web-dark-mode kdb-web-open kdb-web-goto kdb-web-back kdb-web-forward kdb-web-reload
                       kdb-web-close kdb-web-pages kdb-web-copy kdb-web-copy-url kdb-web-find kdb-web-blur
                       kdb-web-accept-next-dialog kdb-web-snapshot kdb-web-inspect
                       kdb-web-console kdb-web-errors kdb-web-dialogs kdb-web-network kdb-web-screenshot))))
(autoload 'kdb-web-with "init-web" nil nil 'macro)
;; Its keys in pages, and pages opened other ways, need it loaded.
(with-eval-after-load 'xwidget (require 'init-web))
(defvar-keymap kdb-web-map
  :doc "The web browser, on C-c w."
  "w" #'kdb-web-open
  "p" #'kdb-web-pages
  "d" #'kdb-web-dark-mode)
(keymap-global-set "C-c w" kdb-web-map)
;; Local sites' links (org, agent-shell, compile output) open here.
(when (featurep 'xwidget-internal)
  (with-eval-after-load 'browse-url
    (add-to-list 'browse-url-handlers
                 '("\\`https?://\\(localhost\\|127\\.0\\.0\\.1\\|\\[::1\\]\\)\\(:\\|/\\|\\'\\)" . kdb-web-browse-url))))

;; Compiled code.  Interpreted, each lambda is macroexpanded again every
;; time it's made, and the mode line, tab bar and timers make them on
;; every redisplay: most of the garbage, and of each 0.5 s collection.
;; init.el isn't compiled, so its per-redisplay functions are, here:
(let ((byte-compile-warnings nil))
  (dolist (f '(kdb--mark-timer kdb-quiet-timer-message kdb-pane--windows kdb-pane-number
               kdb-mode-line-file-state kdb-mode-line-misc kdb-tab-bar-status
               kdb-tab--layout-panes kdb-tab--layout-image kdb-tab-name-layout))
    (byte-compile f)))

;; The modules, to .elc (then native code), in a background Emacs with
;; this config loaded: at the first idle minute (after a pull, say), and
;; after saving one.  Until then `load-prefer-newer' loads the newer source.
;; All of them after a package update: they hold its macros as they were.
(defun kdb-compile-config ()
  "Byte-compile the lisp/ modules newer than their .elc, in the background.
All of them when a package was installed or updated since.  Not from NEO
Emacs: the .elc are shared, built against GNU Emacs's packages."
  (interactive)
  (when-let* (((not kdb-neomacs-p))
              (all (directory-files (locate-user-emacs-file "lisp") t "\\`init-.*\\.el\\'"))
              (files (if (seq-some (lambda (el) (file-newer-than-file-p package-user-dir (concat el "c")))
                                   all)
                         all
                       (seq-filter (lambda (el) (file-newer-than-file-p el (concat el "c"))) all)))
              ((not (process-live-p (get-process "kdb-compile-config")))))
    (let ((default-directory user-emacs-directory)
          (log (get-buffer-create " *kdb-compile-config*")))
      (with-current-buffer log (erase-buffer))
      (make-process
       :name "kdb-compile-config" :buffer log :noquery t
       :command (list (expand-file-name invocation-name invocation-directory)
                      "--batch" "-l" "early-init.el" "-l" "init.el"
                      "--eval" "(setq kill-emacs-hook nil)"
                      "--eval" (format "(let ((byte-compile-warnings nil)) (kill-emacs (if (seq-every-p (function byte-compile-file) (quote %S)) 0 1)))"
                                       files))
       :sentinel (lambda (proc _)
                   (when (and (memq (process-status proc) '(exit signal))
                              (not (zerop (process-exit-status proc))))
                     (message "Compiling the config failed: see buffer %s" (buffer-name log))))))))

(run-with-idle-timer 60 nil #'kdb-compile-config)
(add-hook 'after-save-hook
          (lambda ()
            (when (and buffer-file-name
                       (file-in-directory-p buffer-file-name (locate-user-emacs-file "lisp"))
                       (string-suffix-p ".el" buffer-file-name))
              (kdb-compile-config))))


;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; indent-tabs-mode: nil
;; End:
;;; init.el ends here
