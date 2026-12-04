;;; claude-artifacts-test.el --- Showing files Claude writes -*- lexical-binding: t -*-

;; emacs --batch -l early-init.el -l init.el -l test/claude-artifacts-test.el \
;;   -f ert-run-tests-batch-and-exit

;; These open, close and reset tabs and windows, and kill buffers: loaded
;; into a working Emacs they wipe its tabs.
(unless noninteractive
  (user-error "Run %s in batch Emacs (emacs --batch), not in a live one"
              (file-name-nondirectory (or load-file-name buffer-file-name "these tests"))))
(require 'ert)
(require 'init-claude-workflow)

(defvar test-dir nil)

(defun test-session ()
  "A stand-in session buffer, alone in the frame, in a fresh directory."
  ;; Truename: Windows gives the temp folder as KEVINB~1, files open under the long name.
  (setq test-dir (file-name-as-directory (file-truename (make-temp-file "artifacts" t))))
  (delete-other-windows)
  (setq kdb-claude--artifact-pane nil)
  (let ((buf (generate-new-buffer "*Claude test*")))
    (with-current-buffer buf
      (setq default-directory test-dir)
      ;; Off by default (chat links instead); these tests are of it on.
      (setq-local kdb-claude-artifact-auto-show t))
    (switch-to-buffer buf)
    buf))

(defun test-write (buf id file &rest tool-call)
  "Create FILE, then report tool call ID for it to BUF, as the adapter would."
  (with-temp-file (expand-file-name file test-dir) (insert "# " file "\n"))
  (kdb-claude--note-artifact
   buf id (append tool-call
                  `((:status . "completed") (:kind . "edit")
                    (:raw-input . ((file_path . ,(expand-file-name file test-dir))
                                   (content . "...")))
                    (:locations . (((path . ,(expand-file-name file test-dir)))))))))

(defun test-shown ()
  "Files shown in windows other than the selected one."
  (delq nil (mapcar (lambda (w) (unless (eq w (selected-window))
                                  (buffer-file-name (window-buffer w))))
                    (window-list))))

(ert-deftest artifact-document-shows-in-side-pane ()
  (let ((buf (test-session)))
    (test-write buf "t1" "report.md")
    (should (equal (test-shown) (list (expand-file-name "report.md" test-dir))))
    (should (eq (selected-window) (get-buffer-window buf)))   ; typing stays in the session
    (should (equal (window-buffer (window-in-direction 'right (get-buffer-window buf)))
                   (get-file-buffer (expand-file-name "report.md" test-dir))))
    ;; The next document replaces it in the same pane.
    (let ((pane (car kdb-claude--artifact-pane)))
      (test-write buf "t2" "notes.org")
      (should (eq (car kdb-claude--artifact-pane) pane))
      (should (equal (test-shown) (list (expand-file-name "notes.org" test-dir))))
      (should (= 2 (length (window-list)))))))

(ert-deftest bare-document-paths-in-a-reply-are-links ()
  (require 'agent-shell-markdown)
  (let* ((dir (file-name-as-directory (make-temp-file "links" t)))
         (default-directory dir))
    (make-directory (expand-file-name "notes" dir))
    (with-temp-file (expand-file-name "notes/plan.org" dir) (insert "* plan\n"))
    (with-temp-file (expand-file-name "report.md" dir) (insert "# r\n"))
    (with-temp-buffer
      (insert "Wrote notes/plan.org and " (expand-file-name "report.md" dir)
              ". Not missing.md, nor plan.org in code:\n")
      (let ((code (point)))
        (insert "notes/plan.org\n")
        (put-text-property code (point) 'agent-shell-markdown-source-block-body t))
      (kdb-claude--link-documents)
      (let ((url-at (lambda (s) (goto-char (point-min)) (search-forward s)
                      (get-text-property (match-beginning 0) 'agent-shell-markdown-url))))
        (should (equal (funcall url-at "notes/plan.org") (expand-file-name "notes/plan.org" dir)))
        (should (equal (funcall url-at "/report.md") (expand-file-name "report.md" dir)))
        (should-not (funcall url-at "missing.md"))
        (goto-char (point-max))
        (insert "see https://example.com/notes/plan.org\n")
        (kdb-claude--link-documents)
        (should-not (funcall url-at "//example.com"))
        (goto-char (point-max)) (search-backward "notes/plan.org")
        (should-not (get-text-property (point) 'agent-shell-markdown-url))))))

(ert-deftest chat-links-open-in-the-pane-beside-the-session ()
  (let* ((buf (test-session))
         (session-window (selected-window))
         (file (expand-file-name "doc.md" test-dir)))
    (with-temp-file file (insert "# doc\n"))
    (let ((win (display-buffer (find-file-noselect file)
                               '((display-buffer-reuse-window kdb-claude--display-in-pane)))))
      (should (windowp win))
      (should-not (eq win session-window))               ; beside, not over the chat
      (should (eq (window-buffer session-window) buf))
      ;; A second link reuses that pane.
      (let ((other (expand-file-name "other.md" test-dir)))
        (with-temp-file other (insert "# other\n"))
        (should (eq win (display-buffer (find-file-noselect other)
                                        '((display-buffer-reuse-window kdb-claude--display-in-pane)))))))
    (kill-buffer buf)))

(ert-deftest artifact-code-is-listed-not-shown ()
  (let ((buf (test-session)))
    (test-write buf "t1" "main.el")
    (should-not (test-shown))
    (should (equal (buffer-local-value 'kdb-claude--artifacts buf)
                   (list (expand-file-name "main.el" test-dir))))))

(ert-deftest artifact-only-completed-edits-once ()
  (let ((buf (test-session)))
    (with-temp-file (expand-file-name "a.md" test-dir) (insert "x"))
    (kdb-claude--note-artifact buf "t1" `((:status . "in_progress") (:kind . "edit")
                                          (:locations . (((path . ,(expand-file-name "a.md" test-dir)))))))
    (kdb-claude--note-artifact buf "t2" `((:status . "completed") (:kind . "read")
                                          (:locations . (((path . ,(expand-file-name "a.md" test-dir)))))))
    (should-not (buffer-local-value 'kdb-claude--artifacts buf))
    (should-not (test-shown))
    ;; An Edit of a file already there isn't one Claude made.
    (kdb-claude--note-artifact buf "t3" `((:status . "completed") (:kind . "edit")
                                          (:raw-input . ((file_path . ,(expand-file-name "a.md" test-dir))
                                                         (old_string . "x") (new_string . "y")))))
    (should-not (buffer-local-value 'kdb-claude--artifacts buf))
    ;; A completed Write; a repeated update is ignored.
    (dotimes (_ 2)
      (kdb-claude--note-artifact buf "t1" `((:status . "completed") (:kind . "edit")
                                            (:raw-input . ((file_path . ,(expand-file-name "a.md" test-dir))
                                                           (content . "x"))))))
    (should (equal (buffer-local-value 'kdb-claude--artifacts buf)
                   (list (expand-file-name "a.md" test-dir))))
    (should (equal (test-shown) (list (expand-file-name "a.md" test-dir))))))

(ert-deftest artifact-rewrite-refreshes-pane ()
  (let ((buf (test-session))
        (file nil))
    (test-write buf "t1" "plan.md")
    (setq file (expand-file-name "plan.md" test-dir))
    (sleep-for 1.1)                              ; a newer mtime
    (with-temp-file file (insert "# plan v2\n"))
    (kdb-claude--note-artifact buf "t2" `((:status . "completed") (:kind . "edit")
                                          (:raw-input . ((file_path . ,file) (content . "# plan v2\n")))))
    (should (equal (with-current-buffer (get-file-buffer file) (buffer-string)) "# plan v2\n"))
    (should (equal (buffer-local-value 'kdb-claude--artifacts buf) (list file)))))

(ert-deftest artifact-auto-show-off ()
  (let ((buf (test-session))
        (kdb-claude-artifact-auto-show nil))
    (test-write buf "t1" "report.md")
    (should-not (test-shown))
    (should (buffer-local-value 'kdb-claude--artifacts buf))))

(ert-deftest artifact-open-picks-newest-first ()
  (let ((buf (test-session))
        offered)
    (let ((kdb-claude-artifact-auto-show nil))
      (test-write buf "t1" "old.md")
      (test-write buf "t2" "new.el"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (should (eq (cdr (assq 'display-sort-function
                                        (cdr (funcall table "" nil 'metadata))))
                             'identity))
                 (setq offered (all-completions "" table))
                 (car offered))))
      (with-current-buffer buf (kdb-claude-open-artifact)))
    (should (equal offered (mapcar #'abbreviate-file-name
                                   (list (expand-file-name "new.el" test-dir)
                                         (expand-file-name "old.md" test-dir)))))
    ;; Explicitly opened: shown and selected, code included.
    (should (equal (buffer-file-name (window-buffer (selected-window)))
                   (expand-file-name "new.el" test-dir)))))

(ert-deftest artifact-track-subscribes-to-tool-calls ()
  (let ((buf (test-session)) sub)
    (cl-letf (((symbol-function 'agent-shell-subscribe-to)
               (lambda (&rest args) (setq sub args) 'token)))
      (with-current-buffer buf (kdb-claude--track-artifacts)))
    (should (eq (plist-get sub :event) 'tool-call-update))
    (should (eq (plist-get sub :shell-buffer) buf))
    (with-temp-file (expand-file-name "via-event.md" test-dir) (insert "x"))
    (funcall (plist-get sub :on-event)
             `((:event . tool-call-update)
               (:data . ((:tool-call-id . "t9")
                         (:tool-call . ((:status . "completed") (:kind . "edit")
                                        (:raw-input . ((file_path . ,(expand-file-name "via-event.md" test-dir))
                                                       (content . "x")))))))))
    (should (equal (test-shown) (list (expand-file-name "via-event.md" test-dir))))))

(ert-deftest artifact-hidden-session-leaves-layout-alone ()
  ;; A session in another tab (not visible) writes a document.
  (let ((buf (test-session)) msg)
    (switch-to-buffer (get-buffer-create "*my work*"))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (test-write buf "t1" "report.md"))
    (should (= 1 (length (window-list))))
    (should (eq (window-buffer (selected-window)) (get-buffer "*my work*")))
    (should (equal msg (format "%s created report.md (C-c l a to open)" (buffer-name buf))))
    (should (buffer-local-value 'kdb-claude--artifacts buf))))

(ert-deftest artifact-reused-pane-is-not-taken-over ()
  (let ((buf (test-session)))
    (test-write buf "t1" "report.md")
    (let ((pane (car kdb-claude--artifact-pane)))
      ;; You use the pane for your own work...
      (set-window-buffer pane (get-buffer-create "*my work*"))
      (test-write buf "t2" "notes.md")
      ;; ...so the next document gets a new pane beside the session.
      (should (eq (window-buffer pane) (get-buffer "*my work*")))
      (should (member (expand-file-name "notes.md" test-dir) (test-shown)))
      (should-not (eq (car kdb-claude--artifact-pane) pane)))))

(ert-deftest artifact-pane-opens-beside-the-session ()
  ;; The session is visible, but you're in another window.
  (let* ((buf (test-session))
         (other (split-window (selected-window) nil 'below)))
    (set-window-buffer other (get-buffer-create "*my work*"))
    (select-window other)
    (test-write buf "t1" "report.md")
    (should (eq (selected-window) other))
    (should (equal (window-buffer (window-in-direction 'right (get-buffer-window buf)))
                   (get-file-buffer (expand-file-name "report.md" test-dir))))))



(ert-deftest header-gets-symbol-font-fallbacks ()
  (let* ((model (list (cons :buffer-name "x") (cons :font-family "Comic Code") (cons :width 800)))
         (out (kdb-claude--header-symbol-fonts model)))
    (should (equal (map-elt out :font-family) "Comic Code, Segoe UI Symbol, Segoe UI Emoji"))
    (should (equal (map-elt out :width) 800))
    (should (= 1 (seq-count (lambda (c) (eq (car c) :font-family)) out)))
    (should (equal (map-elt model :font-family) "Comic Code")))  ; original untouched
  (let ((model (list (cons :font-family 'unspecified))))
    (should (eq (kdb-claude--header-symbol-fonts model) model))))


(ert-deftest busy-animations ()
  (require 'agent-shell)
  ;; The bar slides out and back; every frame differs from the next, so
  ;; each tick redraws and the hopping icon never skips a step.
  (should (seq-every-p (lambda (f) (= (string-width f) 8)) kdb-claude--busy-bar))
  (should (member "░░░░░░░░" kdb-claude--busy-bar))
  (should (cl-loop for (a b) on (append kdb-claude--busy-bar (list (car kdb-claude--busy-bar)))
                   while b always (not (equal a b))))
  ;; Through agent-shell's own frame picker, as the header uses it.
  (let ((agent-shell-busy-indicator-frames #'kdb-claude--busy-frames)
        (agent-shell-show-busy-indicator t)
        (tick 8))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () `((:heartbeat . ((:status . busy) (:value . ,tick)))))))
      (let ((kdb-claude-busy-indicator 'claude))
        (should (equal (agent-shell--busy-indicator-frame) (concat " " (nth 8 kdb-claude--busy-bar)))))
      (let ((kdb-claude-busy-indicator 'wave))
        (should (equal (agent-shell--busy-indicator-frame) " ▇"))))))


(ert-deftest logo-hops ()
  (require 'agent-shell)
  (let* ((icon (make-temp-file "claude-icon" nil ".png" "PNGDATA"))
         (fetched nil))
    (cl-letf (((symbol-function 'agent-shell--fetch-agent-icon)
               (lambda (name) (setq fetched name) (and (equal name "claude-color.png") icon))))
      ;; A frame embeds the icon itself, moved for its step of the hop.
      (let ((file (kdb-claude--logo-icon "kdb-logo-4|claude-color.png")))
        (should (equal fetched "claude-color.png"))
        (should (eq (image-supported-file-p file) 'svg))
        (let ((svg (with-temp-buffer (insert-file-contents file) (buffer-string))))
          (should (string-match-p (regexp-quote (base64-encode-string "PNGDATA" t)) svg))
          (should (with-temp-buffer (insert svg) (libxml-parse-xml-region (point-min) (point-max))))))
      (let ((svg (lambda (k) (kdb-claude--logo-svg icon k))))
        ;; Squashed on the ground, a fifth of its height up at the peak,
        ;; leaning left on the first hop and right on the second.
        (should (string-match-p "translate(50 100) rotate(0) scale(0.93[0-9]* 0.68" (funcall svg 0)))
        (should (string-match-p "translate(50 79) rotate(-6) " (funcall svg 4)))
        (should (string-match-p "translate(50 79) rotate(6) " (funcall svg 16)))
        (should (string-match-p "translate(50 100) rotate(0) scale(0.82 0.82)" (funcall svg 11)))
        ;; Most steps differ, so it visibly moves every tick.
        (should (< 15 (length (seq-uniq (mapcar svg (number-sequence 0 23)))))))
      ;; Other icons are agent-shell's business.
      (should-not (kdb-claude--logo-icon "claude-color.png")))
    (delete-file icon))
  (let ((model '((:icon-name . "claude-color.png") (:busy-indicator-frame . " ░   "))))
    (cl-letf (((symbol-function 'agent-shell--state)
               (lambda () '((:heartbeat . ((:status . busy) (:value . 7)))))))
      ;; Busy: a step every tick; tick 7 is step 7.
      (let ((kdb-claude-busy-indicator 'claude))
        (should (equal (map-elt (kdb-claude--logo-header model) :icon-name)
                       "kdb-logo-7|claude-color.png")))
      ;; Busy ticks reuse the last full header, which may hold a frame
      ;; already: the hop carries on from it rather than freezing.
      (let ((kdb-claude-busy-indicator 'claude)
            (cached '((:icon-name . "kdb-logo-5|claude-color.png") (:busy-indicator-frame . " ░"))))
        (should (equal (map-elt (kdb-claude--logo-header cached) :icon-name)
                       "kdb-logo-7|claude-color.png")))
      ;; Another animation style leaves the icon alone.
      (let ((kdb-claude-busy-indicator 'wave))
        (should (eq (kdb-claude--logo-header model) model))))
    (cl-letf (((symbol-function 'agent-shell--state) (lambda () '((:heartbeat . ((:status . ended)))))))
      (let ((kdb-claude-busy-indicator 'claude))
        (should (eq (kdb-claude--logo-header model) model))
        ;; Done: a left-over frame goes back to the still icon.
        (should (equal (map-elt (kdb-claude--logo-header '((:icon-name . "kdb-logo-5|claude-color.png")))
                                :icon-name)
                       "claude-color.png"))))))

(ert-deftest busy-frame-keeps-its-width-when-idle ()
  (require 'agent-shell)
  (let ((agent-shell-busy-indicator-frames #'kdb-claude--busy-frames)
        (agent-shell-show-busy-indicator t))
    (dolist (status '(busy ended))
      (cl-letf (((symbol-function 'agent-shell--state)
                 (lambda () `((:heartbeat . ((:status . ,status) (:value . ,(and (eq status 'busy) 5))))))))
        (let ((kdb-claude-busy-indicator 'claude))
          (should (= 9 (string-width (agent-shell--busy-indicator-frame)))))))
    ;; Idle is blank.
    (cl-letf (((symbol-function 'agent-shell--state) (lambda () '((:heartbeat . ((:status . ended)))))))
      (should (string-blank-p (agent-shell--busy-indicator-frame)))))
  ;; Someone else's animation is left alone.
  (let ((agent-shell-busy-indicator-frames 'wide)
        (agent-shell-show-busy-indicator t))
    (cl-letf (((symbol-function 'agent-shell--state) (lambda () '((:heartbeat . ((:status . ended)))))))
      (should-not (agent-shell--busy-indicator-frame)))))

(ert-deftest emacs-sessions-are-noted-when-ready ()
  (let ((buf (generate-new-buffer "*claude test*")) sub noted)
    (cl-letf (((symbol-function 'agent-shell-subscribe-to) (lambda (&rest args) (setq sub args) 'token))
              ((symbol-function 'agent-shell-session-id) (lambda (&rest _) "sess-42"))
              ((symbol-function 'kdb-claude--note-emacs-session) (lambda (id) (push id noted))))
      (with-current-buffer buf (kdb-claude--track-emacs-session))
      (should (eq (plist-get sub :event) 'prompt-ready))
      (funcall (plist-get sub :on-event) '((:event . prompt-ready)))
      (should (equal noted '("sess-42"))))
    (kill-buffer buf)))

(ert-deftest tabs-mark-sessions-waiting-for-you ()
  (require 'agent-shell-attention)
  (let ((a (generate-new-buffer "*claude a*"))
        (b (generate-new-buffer "*claude b*"))
        (agent-shell-attention--pending (make-hash-table :test #'eq))
        (kdb-claude--waiting-drawn nil)
        (tab-bar-tab-hints t)
        (tabspaces-mode nil))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (delete-other-windows)
          (switch-to-buffer a)
          (tab-bar-new-tab)
          (switch-to-buffer b)                     ; tab 1 shows a, tab 2 shows b
          (cl-flet ((names () (kdb-claude--redraw-tabs)   ; marks read its snapshot
                      (mapcar (lambda (tab)
                                        (substring-no-properties
                                         (kdb-claude--tab-name-waiting
                                          "x" tab (1+ (seq-position (frame-parameter nil 'tabs) tab)))))
                                      (frame-parameter nil 'tabs))))
            (should (equal (names) '("x" "x")))     ; nobody waiting
            ;; Entries as agent-shell-attention stores them.
            (puthash a (cons "Turn complete" 1.0) agent-shell-attention--pending)
            (should (equal (names) '("✓ x" "x")))   ; the hidden tab with a: a reply
            (remhash a agent-shell-attention--pending)
            (puthash b (list :label "Permission: Bash ls" :timestamp 1.0 :request-id 7)
                     agent-shell-attention--pending)
            (should (equal (names) '("x" "● x")))   ; now the current tab: wants input
            ;; Each its own color.
            (should (eq (get-text-property 0 'face (kdb-claude--tab-name-waiting
                                                     "x" (nth 1 (frame-parameter nil 'tabs)) 2))
                        'kdb-claude-tab-input))
            ;; Input outranks a reply in the same tab.
            (puthash a (cons "Turn complete" 1.0) agent-shell-attention--pending)
            (should (equal (names) '("✓ x" "● x")))
            (split-window)
            (switch-to-buffer a)                    ; tab 2 now shows a and b
            (should (equal (names) '("✓ x" "● x")))
            ;; Marks follow what a tab shows, not what tabspaces says was
            ;; once visited there.
            (let ((tabspaces-mode t))
              (cl-letf (((symbol-function 'tabspaces--buffer-list) (lambda (&rest _) (list a b))))
                (should (equal (names) '("✓ x" "● x")))))))
      (ignore-errors (tab-bar-close-other-tabs))
      (tab-bar-mode -1)
      (kill-buffer a) (kill-buffer b))))

(ert-deftest reveal-in-file-manager-per-system ()
  (let (calls)
  ;; Paths as this system expands them: /tmp is c:/tmp on Windows.
  (let ((plan (expand-file-name "/tmp/plan.docx"))
        (tmp (file-name-as-directory (expand-file-name "/tmp/")))
        (interprogram-cut-function nil)
        (interprogram-paste-function nil))
    (cl-letf (((symbol-function 'w32-shell-execute) (lambda (&rest a) (push (cons 'w32 a) calls)))
              ((symbol-function 'call-process) (lambda (&rest a) (push a calls) 0))
              ((symbol-function 'dbus-call-method) (lambda (&rest _) (error "No file manager"))))
      (let ((system-type 'windows-nt))
        (kdb-reveal-in-file-manager "/Users/me/My Docs/plan.docx"))
      ;; Backslashes, and quoted for the space.
      (should (equal (car calls) `(w32 "open" "explorer.exe"
                                       ,(format "/select,\"%s\"" (subst-char-in-string
                                                                  ?/ ?\\ (expand-file-name "/Users/me/My Docs/plan.docx"))))))
      (should (string-match-p "\\\\me\\\\My Docs\\\\plan" (nth 3 (car calls))))
      (let ((system-type 'darwin))
        (kdb-reveal-in-file-manager "/tmp/plan.docx"))
      (should (equal (car calls) (list "open" nil 0 nil "-R" plan)))
      ;; Linux with no FileManager1 service: open the folder.
      (let ((system-type 'gnu/linux))
        (kdb-reveal-in-file-manager "/tmp/plan.docx"))
      (should (equal (car calls) (list "xdg-open" nil 0 nil tmp)))
      (should (equal (current-kill 0) plan))
      ;; A folder is opened, not selected in its parent.
      (let ((system-type 'darwin))
        (kdb-reveal-in-file-manager "/tmp/"))
      (should (equal (car calls) (list "open" nil 0 nil tmp)))
      (let ((system-type 'windows-nt))
        (kdb-reveal-in-file-manager "/tmp/"))
      (should (string-prefix-p "\"" (nth 3 (car calls))))))))

(ert-deftest artifact-reveal-offers-folders ()
  (let ((buf (test-session))
        offered opened)
    (let ((kdb-claude-artifact-auto-show nil))
      (make-directory (expand-file-name "out" test-dir))
      (test-write buf "t1" "a.md")
      (test-write buf "t2" "out/b.docx")
      (test-write buf "t3" "c.md"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq offered (all-completions "" table))
                 (cadr offered)))
              ((symbol-function 'kdb-reveal-in-file-manager) (lambda (f) (setq opened f))))
      (with-current-buffer buf (kdb-claude-reveal-artifact)))
    (should (equal offered (mapcar #'abbreviate-file-name
                                   (list test-dir (expand-file-name "out/" test-dir)))))
    (should (equal opened (expand-file-name "out/" test-dir)))))

(ert-deftest busy-header-has-few-frames ()
  ;; Bar and hop repeat together: 24 headers to draw, each frame made once.
  (should (zerop (mod (length kdb-claude--logo-hop) (length kdb-claude--busy-bar))))
  (let ((kdb-claude--logo-files (make-hash-table :test #'equal))
        (made 0))
    (cl-letf (((symbol-function 'kdb-claude--logo-file) (lambda (_) (cl-incf made) "/tmp/frame.svg")))
      (dotimes (_ 3) (kdb-claude--logo-icon "kdb-logo-3|claude"))
      (should (equal (kdb-claude--logo-icon "kdb-logo-3|claude") "/tmp/frame.svg"))
      (should-not (kdb-claude--logo-icon "claude"))           ; not a hop frame
      (should (= made 1)))))

(ert-deftest tabs-redrawn-only-when-waiting-changes ()
  (require 'agent-shell-attention)
  (let ((agent-shell-attention--pending (make-hash-table :test #'eq))
        (kdb-claude--waiting-drawn nil)
        (a (generate-new-buffer "a")) (b (generate-new-buffer "b"))
        (redraws 0))
    (cl-letf (((symbol-function 'force-mode-line-update) (lambda (&rest _) (cl-incf redraws))))
      (kdb-claude--redraw-tabs)                    ; nothing waits, nothing changed
      (should (= redraws 0))
      (puthash a t agent-shell-attention--pending)
      (dotimes (_ 3) (kdb-claude--redraw-tabs))    ; the 1 s timer, a waiting
      (should (= redraws 1))
      (remhash a agent-shell-attention--pending)   ; same count, another session
      (puthash b t agent-shell-attention--pending)
      (kdb-claude--redraw-tabs)
      (should (= redraws 2))
      ;; The same session, from a reply to wanting input: its mark changes.
      (puthash b (list :label "Permission: Edit" :timestamp 2.0 :request-id 3)
               agent-shell-attention--pending)
      (kdb-claude--redraw-tabs)
      (should (= redraws 3)))
    (kill-buffer a) (kill-buffer b)))

(ert-deftest heartbeat-rate-is-set ()
  (let ((kdb-claude-busy-beats-per-second 5))
    (should (= 5 (plist-get (kdb-claude--heartbeat-rate '(:on-heartbeat ignore)) :beats-per-second)))))

(ert-deftest artifact-temp-working-files-ignored ()
  ;; The review skill writes many files under _temp/: not listed, shown or announced.
  (let ((buf (test-session)) msgs)
    (make-directory (expand-file-name "_temp" test-dir))
    (cl-letf (((symbol-function 'message) (lambda (&rest args) (push args msgs))))
      (test-write buf "t1" "_temp/notes.md"))
    (should-not (buffer-local-value 'kdb-claude--artifacts buf))
    (should-not (test-shown))
    (should-not msgs)
    ;; A real document still is.
    (test-write buf "t2" "report.md")
    (should (equal (buffer-local-value 'kdb-claude--artifacts buf)
                   (list (expand-file-name "report.md" test-dir))))))

(ert-deftest artifact-announcement-waits-for-no-prompt ()
  ;; A session you're not looking at doesn't write over a prompt you're answering.
  (let ((buf (test-session)) msgs)
    (switch-to-buffer (get-buffer-create "*my work*"))
    (cl-letf (((symbol-function 'message) (lambda (&rest args) (push args msgs)))
              ((symbol-function 'active-minibuffer-window) (lambda () (selected-window))))
      (test-write buf "t1" "report.md"))
    (should (buffer-local-value 'kdb-claude--artifacts buf))   ; still listed
    (should-not msgs)))

(ert-deftest session-id-copied-and-shared-live ()
  (let ((buf (test-session)) queued
        (interprogram-cut-function nil)          ; the kill ring only, no clipboard
        (interprogram-paste-function nil))
    (with-current-buffer buf
      (setq major-mode 'agent-shell-mode)
      (cl-letf (((symbol-function 'agent-shell-session-id) (lambda (&rest _) "sess-42"))
                ((symbol-function 'kdb-claude--queue-prompt)
                 (lambda (b text) (setq queued (list b text)))))
        (should (equal (kdb-claude-copy-session-id) "sess-42"))
        (should (equal (current-kill 0) "sess-42"))
        ;; Shared live: queued, so a turn in progress isn't cut into.
        (kdb-claude-remote-control)
        (should (equal queued (list buf "/remote-control")))
        ;; Again: stop sharing; and again: share.
        (kdb-claude-remote-control)
        (should (equal queued (list buf "/remote-control off")))
        (kdb-claude-remote-control)
        (should (equal queued (list buf "/remote-control")))))
    (with-temp-buffer
      (should-error (kdb-claude-copy-session-id) :type 'user-error)
      (should-error (kdb-claude-remote-control) :type 'user-error))))

(ert-deftest tab-mark-only-where-the-drawing-isnt ()
  ;; On a graphic frame the tab's drawing shows the state in color.
  (let ((buf (generate-new-buffer "Claude Agent @ test mark"))
        (tab-bar-tab-name-format-functions '(kdb-tab-name-layout kdb-claude--tab-name-waiting)))
    (cl-letf (((symbol-function 'kdb-claude--tab-waiting) (lambda (&rest _) 'input)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                      ((symbol-function 'image-type-available-p) (lambda (&rest _) t)))
              (should (equal (kdb-claude--tab-name-waiting "1 x" '(current-tab) 1) "1 x")))
            (should (string-match-p "●" (kdb-claude--tab-name-waiting "1 x" '(current-tab) 1))))
        (kill-buffer buf)))))

(ert-deftest project-file-list-leaves-out-git-warnings ()
  ;; stderr goes elsewhere: a warning in the output would read as a file.
  (let ((captured nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq captured args) (make-pipe-process :name "fake-git" :noquery t))))
      (with-temp-buffer
        (setq default-directory (file-name-as-directory (file-truename temporary-file-directory)))
        (clrhash kdb-claude--project-files)
        (clrhash kdb-claude--project-files-reading)
        (kdb-claude--refresh-project-files)
        (should (processp (plist-get captured :stderr)))
        (should-not (eq (plist-get captured :stderr) (plist-get captured :buffer)))
        (delete-process (plist-get captured :stderr))
        (dolist (p (process-list))
          (when (string-prefix-p "fake-git" (process-name p)) (delete-process p)))
        (kill-buffer (plist-get captured :buffer))
        (clrhash kdb-claude--project-files-reading)))))

(ert-deftest marked-tab-mark-sits-in-its-tab ()
  ;; After the tab's number, on the tab's own face: highlighted with its tab,
  ;; and the name still starts as a tab's does, so it's sized like the rest
  ;; (Emacs 30 goes by that first face).
  (require 'agent-shell-attention)
  (let ((a (generate-new-buffer "*claude a*"))
        (agent-shell-attention--pending (make-hash-table :test #'eq))
        (agent-shell-attention--busy (make-hash-table :test #'eq))
        (kdb-claude--waiting-drawn nil))
    (switch-to-buffer a)
    (puthash a 1 agent-shell-attention--busy)
    (kdb-claude--redraw-tabs)
    (let ((name (kdb-claude--tab-name-waiting
                 (propertize "2 Fix the parser" 'face 'tab-bar-tab) '(current-tab) 2)))
      (should (equal (substring-no-properties name) "2 ◌ Fix the parser"))
      (should (eq (get-text-property 0 'face name) 'tab-bar-tab))
      (should (equal (get-text-property 2 'face name) '(kdb-claude-tab-busy tab-bar-tab)))
      (let ((tab-bar-auto-width-faces '(tab-bar-tab tab-bar-tab-inactive)))  ; face-based, as Emacs 30
        (should (tab-bar-auto-width-predicate-default (list 'current-tab 'menu-item name)))))
    (kill-buffer a)))

(ert-deftest tabs-mark-sessions-still-working ()
  (require 'agent-shell-attention)
  (let ((a (generate-new-buffer "*claude a*"))
        (b (generate-new-buffer "*claude b*"))
        (agent-shell-attention--pending (make-hash-table :test #'eq))
        (agent-shell-attention--busy (make-hash-table :test #'eq))
        (kdb-claude--waiting-drawn nil)
        (redraws 0))
    (cl-letf (((symbol-function 'force-mode-line-update) (lambda (&rest _) (cl-incf redraws))))
      (delete-other-windows)
      (switch-to-buffer a)                          ; the current tab shows a, and b for index 1
      (let ((tabspaces-mode nil))
        (cl-flet ((mark (index) (kdb-claude--redraw-tabs)
                    (when (= index 1) (split-window) (switch-to-buffer b))
                    (prog1 (substring-no-properties
                            (kdb-claude--tab-name-waiting "x" '(current-tab) (1+ index)))
                      (when (= index 1) (delete-other-windows) (switch-to-buffer a)))))
          (should (equal (mark 0) "x"))
          ;; Working: dimmed ◌, and the tab bar redraws for it.
          (puthash a 1 agent-shell-attention--busy)
          (kdb-claude--redraw-tabs)
          (should (= redraws 1))
          (should (equal (mark 0) "◌ x"))
          (should (eq (get-text-property 0 'face (kdb-claude--tab-name-waiting "x" '(current-tab) 1))
                      'kdb-claude-tab-busy))
          ;; In a tab with a finished reply too, the reply shows; input above all.
          (puthash b (cons "Turn complete" 1.0) agent-shell-attention--pending)
          (should (equal (mark 1) "✓ x"))
          (puthash a (list :label "Permission: ls" :timestamp 1.0 :request-id 3)
                   agent-shell-attention--pending)
          (should (equal (mark 1) "● x"))
          ;; Done working: the mark goes, and the bar redraws.
          (clrhash agent-shell-attention--pending)
          (remhash a agent-shell-attention--busy)
          (let ((before redraws))
            (kdb-claude--redraw-tabs)
            (should (= redraws (1+ before))))
          (should (equal (mark 0) "x")))))
    (kill-buffer a) (kill-buffer b)))

(defun test-process-tree (agent-pid t0)
  "A made-up process table under AGENT-PID; Claude Code started at T0."
  (let ((at (lambda (s) (time-add t0 s))))
    `((101 (ppid . ,agent-pid) (comm . "claude") (args . "node claude") (start . ,(funcall at 0)))
      ;; Work: a background test run and its child.
      (102 (ppid . 101) (comm . "bash") (args . "bash -c npm test") (start . ,(funcall at 60)))
      (103 (ppid . 102) (comm . "node") (args . "node jest") (start . ,(funcall at 61)))
      ;; Kept throughout: an MCP server and its child, a console host.
      (104 (ppid . 101) (comm . "npm") (args . "npm exec @playwright/mcp") (start . ,(funcall at 2)))
      (105 (ppid . 104) (comm . "node") (args . "node playwright-mcp") (start . ,(funcall at 3)))
      (106 (ppid . 102) (comm . "conhost.exe") (start . ,(funcall at 60)))
      ;; Someone else's.
      (200 (ppid . 1) (comm . "bash") (args . "bash") (start . ,(funcall at 5))))))

(defmacro test-with-processes (buf &rest body)
  "Run BODY with session BUF's agent over `test-process-tree'."
  (declare (indent 1))
  `(let* ((agent (make-process :name "agent" :command (list "sleep" "30") :noquery t))
          (tree (test-process-tree 100 (time-subtract nil 120))))
     (unwind-protect
         (cl-letf (((symbol-function 'process-id) (lambda (p) (if (eq p agent) 100 (error "Not ours"))))
                   ((symbol-function 'list-system-processes) (lambda () (mapcar #'car tree)))
                   ((symbol-function 'process-attributes) (lambda (pid) (cdr (assq pid tree))))
                   ;; Windows' PowerShell read: the same table, at once.
                   ((symbol-function 'kdb-claude--read-processes)
                    (lambda (&optional then)
                      (if then (ignore (funcall then (kdb-claude--process-table)))
                        (kdb-claude--process-table)))))
           (with-current-buffer ,buf
             (setq-local agent-shell--state (list (cons :client (list (cons :process agent))))))
           ,@body)
       (delete-process agent))))

(ert-deftest session-work-is-what-its-commands-run ()
  (require 'agent-shell)
  (let ((buf (generate-new-buffer "Run the tests")))
    (test-with-processes buf
      (should (equal (mapcar #'car (kdb-claude--session-work buf)) '(102 103))))
    (kill-buffer buf)))

(ert-deftest ready-session-with-background-work-marked-working ()
  (require 'agent-shell-attention)
  (let* ((buf (generate-new-buffer "Run the tests"))
         (agent-shell-attention--pending (make-hash-table :test #'eq))
         (agent-shell-attention--busy (make-hash-table :test #'eq))
         (kdb-claude--background nil)
         (kdb-claude--background-candidates (list buf))     ; its turn has ended
         (kdb-claude--waiting-drawn nil)
         (scans 0))
    (test-with-processes buf
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list buf)))
                ((symbol-function 'force-mode-line-update) #'ignore))
        ;; Drawing the tab bar never scans; the tab bar's timer does.
        (should-not (kdb-claude--waiting))
        (kdb-claude--redraw-tabs)
        (should (equal (kdb-claude--waiting) (list (cons buf 'busy))))
        ;; Not again within 10 seconds.
        (cl-letf (((symbol-function 'kdb-claude--process-table)
                   (lambda () (cl-incf scans) (make-hash-table))))
          (kdb-claude--redraw-tabs)
          (should (= scans 0)))))
    (kill-buffer buf)))

(ert-deftest background-scan-only-after-a-turn ()
  ;; Reading every process is slow on Windows: only a session whose turn
  ;; ended is looked at, until nothing is found running under it.
  (require 'agent-shell-attention)
  (let ((buf (generate-new-buffer "Run the tests"))
        (agent-shell-attention--busy (make-hash-table :test #'eq))
        (kdb-claude--background nil)
        (kdb-claude--background-candidates nil)
        (kdb-claude--command-lines-reading nil)
        (scans 0)
        on-turn)
    (test-with-processes buf
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list buf)))
                ((symbol-function 'kdb-claude--process-table)
                 (lambda () (cl-incf scans) (make-hash-table)))
                ((symbol-function 'agent-shell-subscribe-to)
                 (lambda (&rest args) (setq on-turn (plist-get args :on-event)))))
        ;; No turn has ended: nothing is read.
        (kdb-claude--scan-background)
        (should (= scans 0))
        ;; A turn ends: scanned once; nothing under it, so not again.
        (with-current-buffer buf (kdb-claude--trim-session))
        (funcall on-turn nil)
        (should (memq buf kdb-claude--background-candidates))
        (setq kdb-claude--background nil)
        (kdb-claude--scan-background)
        (should (= scans 1))
        (should-not kdb-claude--background-candidates)
        (setq kdb-claude--background nil)
        (kdb-claude--scan-background)
        (should (= scans 1))))
    (kill-buffer buf)))

(ert-deftest processes-view-shows-work-and-output ()
  (require 'agent-shell)
  (let* ((buf (generate-new-buffer "Run the tests"))
         (temporary-file-directory (file-name-as-directory (make-temp-file "tmp" t)))
         (out (expand-file-name "claude-1000/-proj/sess-9/tasks/abc.output" temporary-file-directory)))
    (make-directory (file-name-directory out) t)
    (with-temp-file out (insert "PASS parser\nPASS lexer\n3 tests passed\n"))
    (test-with-processes buf
      (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list buf)))
                ((symbol-function 'agent-shell-session-id) (lambda (&rest _) "sess-9")))
        (kdb-claude-processes)
        (with-current-buffer "*Claude processes*"
          (let ((text (buffer-string)))
            (should (string-match-p "^Run the tests  background" text))
            (should (string-match-p "102 .* bash -c npm test" text))
            (should-not (string-match-p "playwright-mcp" text))
            (should (string-match-p "output: abc.output" text))
            (should (string-match-p "3 tests passed" text)))
          ;; On a process line: its pid; on output: its file.
          (goto-char (point-min))
          (search-forward "bash -c npm test")
          (should (eq (get-text-property (point) 'kdb-pid) 102))
          (search-forward "3 tests passed")
          (should (equal (get-text-property (1- (point)) 'kdb-file) out)))
        (kill-buffer "*Claude processes*")))
    (kill-buffer buf)
    (delete-directory temporary-file-directory t)))

(ert-deftest session-work-real-processes ()
  ;; Real processes: agent -> "Claude Code" -> a command still running.
  (skip-unless (and (not (eq system-type 'windows-nt)) (executable-find "sh")))
  (require 'agent-shell)
  (let* ((agent (make-process :name "agent" :noquery t
                              :command (list "sh" "-c" "sh -c 'sleep 30 & wait' & wait")))
         (buf (generate-new-buffer "real")))
    (sleep-for 0.5)
    (with-current-buffer buf
      (setq-local agent-shell--state (list (cons :client (list (cons :process agent))))))
    (let ((work (kdb-claude--session-work buf)))
      (should (seq-some (lambda (w) (equal (alist-get 'comm (cdr w)) "sleep")) work)))
    (delete-process agent)
    (kill-buffer buf)))

(ert-deftest session-work-on-windows ()
  ;; Windows: cmd.exe > node.exe > claude.exe, and no command lines from
  ;; Emacs: PowerShell's, once read, decide what is work.
  (require 'agent-shell)
  (let* ((buf (generate-new-buffer "Run the tests"))
         (t0 (time-subtract nil 600))
         (at (lambda (sec) (time-add t0 sec)))
         (tree `((101 (ppid . 100) (comm . "node.exe") (start . ,(funcall at -1)))
                 (102 (ppid . 101) (comm . "claude.exe") (start . ,(funcall at 0)))
                 (103 (ppid . 102) (comm . "bash.exe") (start . ,(funcall at 90)))      ; tests
                 (109 (ppid . 103) (comm . "node.exe") (start . ,(funcall at 91)))
                 (104 (ppid . 102) (comm . "cmd.exe") (start . ,(funcall at 300)))      ; TS server
                 (105 (ppid . 104) (comm . "node.exe") (start . ,(funcall at 301)))
                 (106 (ppid . 102) (comm . "csharp-ls.exe") (start . ,(funcall at 400)))
                 (107 (ppid . 102) (comm . "node.exe") (start . ,(funcall at 3)))       ; MCP
                 (108 (ppid . 102) (comm . "node.exe") (start . ,(funcall at 500)))))   ; not read yet
         (kdb-claude--command-lines (make-hash-table))
         (agent (make-process :name "agent" :command (list "sleep" "30") :noquery t))
         asked)
    (cl-flet ((known (pid line) (puthash pid (cons (alist-get 'start (cdr (assq pid tree))) line)
                                         kdb-claude--command-lines)))
      (known 103 "bash.exe -c \"npm test\"")
      (known 104 "cmd.exe /c typescript-language-server --stdio")
      (known 106 "csharp-ls.exe")
      (known 107 nil))                                   ; unreadable: the 20 seconds decide
    (cl-letf (((symbol-function 'process-id) (lambda (_) 100))
              ((symbol-function 'list-system-processes) (lambda () (mapcar #'car tree)))
              ((symbol-function 'process-attributes) (lambda (pid) (cdr (assq pid tree))))
              ((symbol-function 'kdb-claude--read-command-lines)
               (lambda (pids &rest _) (setq asked pids))))
      (with-current-buffer buf
        (setq-local agent-shell--state (list (cons :client (list (cons :process agent))))))
      (should (equal (mapcar #'car (kdb-claude--session-work buf)) '(103 109)))
      (should (equal asked '(108))))                     ; read in the background
    (delete-process agent)
    (kill-buffer buf)))

(ert-deftest commit-hashes-link-to-their-diff ()
  (skip-unless (executable-find "git"))
  ;; Loaded first: loading them later would redefine the stubbed viewer.
  (dolist (feature '(agent-shell agent-shell-markdown browse-url init-vc vc log-view))
    (require feature))
  (let* ((processes (process-list))
         (repo (file-name-as-directory (make-temp-file "commits" t)))
         (default-directory repo)
         opened)
    (unwind-protect
        (progn
          (dolist (args '(("init" "-q") ("-c" "user.name=t" "-c" "user.email=t@t" "commit"
                                         "-q" "--allow-empty" "-m" "first")))
            (apply #'call-process "git" nil nil nil args))
          (let ((hash (car (process-lines "git" "rev-parse" "--short=7" "HEAD"))))
            (with-temp-buffer
              (insert (format "See %s, not abc1234 or 2026112 or deadbeefcafe. Last: %s" hash hash))
              (let ((resolved (make-hash-table :test #'equal)))
                ;; Streaming: the hash ending the text waits, it may go on.
                (kdb-claude--link-commits nil nil nil resolved)
                (should (equal (get-text-property 5 'agent-shell-markdown-url)
                               (concat "commit:" (expand-file-name repo) "#" hash)))
                (should-not (get-text-property (- (point-max) 2) 'agent-shell-markdown-url))
                (dolist (word '("abc1234" "2026112" "deadbeefcafe"))
                  (goto-char (point-min))
                  (search-forward word)
                  (should-not (get-text-property (match-beginning 0) 'agent-shell-markdown-url)))
                (kdb-claude--link-commits nil nil t resolved)
                (should (get-text-property (- (point-max) 2) 'agent-shell-markdown-url)))
              ;; w copies just the hash; opening shows the commit's diff.
              (kdb-claude-copy-link 5)
              (should (equal (car kill-ring) hash))
              (cl-letf (((symbol-function 'kdb-vc-commit-show-diff-in-buffer)
                         (lambda (h) (setq opened (list h default-directory)))))
                (browse-url (get-text-property 5 'agent-shell-markdown-url)))
              (should (equal opened (list hash (expand-file-name repo)))))))
      ;; Linking lists the repo's files with git in the background: Windows
      ;; won't delete a folder a process is still in.
      (dolist (p (seq-difference (process-list) processes))
        (delete-process p))
      (let ((end (+ (float-time) 3)))
        (while (and (file-directory-p repo) (< (float-time) end))
          (ignore-errors (delete-directory repo t))
          (accept-process-output nil 0.1))))))

(ert-deftest command-lines-read-and-kept ()
  (let ((kdb-claude--command-lines (make-hash-table))
        (table (make-hash-table))
        (t1 (current-time)))
    (puthash 7 (list (cons 'start t1)) table)
    (puthash 8 (list (cons 'start t1)) table)
    (kdb-claude--store-command-lines '(7 8) "7\tbash.exe -c \"npm test\"\r\n" table)
    (should (equal (kdb-claude--args 7 (gethash 7 table)) "bash.exe -c \"npm test\""))
    (should (eq (kdb-claude--args 8 (gethash 8 table)) 'unreadable))   ; not asked again
    ;; A reused PID is a different process.
    (should-not (kdb-claude--args 7 (list (cons 'start (time-add t1 5)))))))

(ert-deftest stop-process-and-what-it-started ()
  (let (ran signalled)
    (let ((system-type 'windows-nt))
      (cl-letf (((symbol-function 'call-process) (lambda (&rest args) (setq ran args) 0)))
        (kdb-claude--stop-process 42))
      (should (equal ran '("taskkill" nil nil nil "/PID" "42" "/T" "/F"))))
    (let ((system-type 'gnu/linux)
          (table (make-hash-table)))
      (puthash 42 '((ppid . 1)) table)
      (puthash 43 '((ppid . 42)) table)
      (puthash 44 '((ppid . 43)) table)
      (cl-letf (((symbol-function 'kdb-claude--process-table) (lambda () table))
                ((symbol-function 'signal-process) (lambda (pid _) (push pid signalled))))
        (kdb-claude--stop-process 42))
      (should (equal (reverse signalled) '(44 43 42))))))      ; children first

(ert-deftest stop-process-real ()
  ;; A real parent and child: stopping the parent stops the child too.
  (skip-unless (and (not (eq system-type 'windows-nt)) (executable-find "sh")))
  (let* ((parent (make-process :name "parent" :noquery t
                               :command (list "sh" "-c" "sleep 30 & wait")))
         (pid (process-id parent)))
    (sleep-for 0.3)
    (let ((child (seq-find (lambda (p) (eql (alist-get 'ppid (process-attributes p)) pid))
                           (list-system-processes))))
      (should child)
      (kdb-claude--stop-process pid)
      (let ((end (+ (float-time) 3)))
        (while (and (process-attributes child) (< (float-time) end)) (sleep-for 0.05)))
      (should-not (memq (alist-get 'state (process-attributes child)) '("R" "S" "D")))
      (should-not (process-live-p parent)))))

(defun test-project-reader (dir)
  "The git process listing DIR's project files, while it runs."
  (gethash (kdb-claude--project-dir dir) kdb-claude--project-files-reading))

(defun test-wait-for-project (dir)
  "Wait, up to 10 seconds, until DIR's project files are read."
  (let ((end (+ (float-time) 10)))
    (while (and (or (process-live-p (test-project-reader dir))
                    (not (gethash (kdb-claude--project-dir dir) kdb-claude--project-files)))
                (< (float-time) end))
      (accept-process-output nil 0.05))))

(defun test-git-repo (&rest files)
  "A new git repository with FILES added; its folder."
  (let ((root (file-name-as-directory (file-truename (make-temp-file "proj" t)))))
    (dolist (f files)
      (make-directory (file-name-directory (expand-file-name f root)) t)
      (with-temp-file (expand-file-name f root) (insert ";;")))
    (let ((default-directory root))
      (call-process "git" nil nil nil "init" "-q")
      (call-process "git" nil nil nil "add" "."))
    root))

(ert-deftest reply-files-of-any-type-are-links ()
  (require 'agent-shell)
  (require 'agent-shell-markdown)
  (let* ((processes (process-list))
         (dir (file-name-as-directory (make-temp-file "session" t)))
         (elsewhere (file-name-as-directory (make-temp-file "artifacts" t)))
         (query (expand-file-name "out/query.sql" elsewhere))
         (plan (expand-file-name "notes/plan.org" dir)))
    (make-directory (file-name-directory query) t)
    (make-directory (file-name-directory plan) t)
    (with-temp-file query (insert "select 1;"))
    (with-temp-file plan (insert "* plan"))
    (with-temp-buffer
      (setq default-directory dir)
      (setq kdb-claude--seen-files (list query))
      (insert "Wrote query.sql and out\\query.sql; see notes/plan.org. Not v1.2 or e.g. "
              "or https://example.com/a.sql or missing.sql.")
      (kdb-claude--link-documents)
      (cl-flet ((link-at (text) (goto-char (point-min)) (search-forward text)
                         (get-text-property (match-beginning 0) 'agent-shell-markdown-url)))
        ;; Any type; by name alone, from where the session's tools put it.
        (should (equal (link-at "query.sql") query))
        (should (equal (link-at "out\\query.sql") query))   ; a Windows path
        (should (equal (link-at "notes/plan.org") plan))
        (should-not (link-at "v1.2"))
        (should-not (link-at "e.g."))
        (should-not (link-at "a.sql"))                        ; a URL's tail
        (should-not (link-at "missing.sql")))
      ;; w on a link copies its address; the hint says so.
      (goto-char (point-min))
      (search-forward "query.sql")
      (let ((interprogram-cut-function nil) (interprogram-paste-function nil))
        (should (eq (lookup-key (get-text-property (match-beginning 0) 'keymap) "w")
                    #'kdb-claude-copy-link))
        (kdb-claude-copy-link (match-beginning 0))
        (should (equal (current-kill 0) query)))
      (should (string-suffix-p "(w copies it)"
                               (agent-shell-markdown--action-hint
                                :action #'agent-shell-markdown-open-link-at-point
                                :keymap (get-text-property (match-beginning 0) 'keymap)
                                :verb "open: x")))
      ;; Right-click on it: "Copy link address".
      (let ((menu (make-sparse-keymap)))
        (cl-letf (((symbol-function 'event-start) (lambda (_) 'posn))
                  ((symbol-function 'posn-point) (lambda (_) (match-beginning 0))))
          (kdb-claude--link-context-menu menu 'click))
        (should (lookup-key menu [kdb-claude-copy-link]))))
    ;; The project's file list is read in the background, in DIR: Windows
    ;; won't delete a folder a process is still in.
    (dolist (p (seq-difference (process-list) processes))
      (delete-process p))
    (let ((end (+ (float-time) 3)))
      (while (and (file-directory-p dir) (< (float-time) end))
        (ignore-errors (delete-directory dir t))
        (accept-process-output nil 0.1)))
    (delete-directory elsewhere t)))

(ert-deftest tool-call-locations-come-as-a-vector ()
  ;; agent-shell gives :locations as a JSON array: a vector, empty or not.
  (should (equal (kdb-claude--tool-call-file '((:locations . [((path . "/a/b.md"))])))
                 (expand-file-name "/a/b.md")))
  (should-not (kdb-claude--tool-call-file '((:locations . []))))
  (let ((buf (generate-new-buffer "s")))
    (unwind-protect
        (progn
          (kdb-claude--note-seen-file buf '((:locations . [])))
          (kdb-claude--note-seen-file buf '((:locations . [((path . "/a/c.sql"))])))
          (should (equal (buffer-local-value 'kdb-claude--seen-files buf)
                         (list (expand-file-name "/a/c.sql")))))
      (kill-buffer buf))))

(ert-deftest relative-encoded-links-open-as-files ()
  ;; [Call prep](Clients/Some%20One/Call%20Prep.md) went to the browser.
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "links" t))))
         (file (expand-file-name "Clients/Some One/Call Prep.md" dir))
         opened)
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert "# prep"))
    (cl-letf (((symbol-function 'agent-shell-markdown--open-local-link)
               (lambda (url) (setq opened url) t)))
      (unwind-protect
          (with-temp-buffer
            (setq default-directory dir)
            (should (kdb-claude--open-relative-link "Clients/Some%20One/Call%20Prep.md"))
            (should (equal opened file))
            (should (kdb-claude--open-relative-link "Clients/Some%20One/Call%20Prep.md#L3"))
            (should (equal opened (concat file "#L3")))
            ;; URLs are left to agent-shell; a missing file says so.
            (should-not (kdb-claude--open-relative-link "https://example.com/a.md"))
            (should-not (kdb-claude--open-relative-link "mailto:a@b.c"))
            (should-error (kdb-claude--open-relative-link "Nowhere/x%20y.md") :type 'user-error))
        (delete-directory dir t)))))

(ert-deftest seen-files-newest-first ()
  (let ((buf (generate-new-buffer "s")))
    (kdb-claude--note-seen-file buf '((:raw-input . ((file_path . "/a/x.sql")))))
    (kdb-claude--note-seen-file buf '((:raw-input . ((file_path . "/b/x.sql")))))
    (kdb-claude--note-seen-file buf '((:raw-input . ((file_path . "/a/x.sql")))))
    ;; Expanded: on Windows /a/x.sql is c:/a/x.sql.
    (should (equal (buffer-local-value 'kdb-claude--seen-files buf)
                   (mapcar #'expand-file-name '("/a/x.sql" "/b/x.sql"))))
    (kill-buffer buf)))

(ert-deftest reply-files-found-by-tool-calls-project-and-folders ()
  ;; A name alone: from the session's own tool calls, else its project.
  (require 'agent-shell)
  (require 'agent-shell-markdown)
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (edited (expand-file-name "test/init-test.el" root))
         (talked (expand-file-name "lisp/init-claude-packages.el" root)))
    (make-directory (file-name-directory edited) t)
    (make-directory (file-name-directory talked) t)
    (with-temp-file edited (insert ";;"))
    (with-temp-file talked (insert ";;"))
    (let ((default-directory root))
      (call-process "git" nil nil nil "init" "-q")
      (call-process "git" nil nil nil "add" "."))
    (with-temp-buffer
      (setq default-directory root)
      ;; As agent-shell records an Edit, in a session opened before tracking.
      (setq-local agent-shell--state
                  (list (cons :tool-calls
                              (list (cons "t1" (list (cons :raw-input (list (cons 'file_path edited)))))))))
      (with-temp-file (expand-file-name "lisp/init-claude-packages.el.template" root) (insert ";;"))
      ;; Drawing never waits for git: with no list yet, it only starts one.
      (cl-letf (((symbol-function 'process-lines) (lambda (&rest _) (error "Git run while drawing")))
                ((symbol-function 'call-process) (lambda (&rest _) (error "Git run while drawing"))))
        (insert "init-claude-packages.el")
        (kdb-claude--link-documents)
        (should-not (get-text-property 1 'agent-shell-markdown-url))
        (should (process-live-p (test-project-reader root)))
        (erase-buffer))
      (test-wait-for-project root)
      (insert "Edited init-test.el; see init-claude-packages.el, the lisp/ folder and "
              (abbreviate-file-name root) " too. Not nothere.el. "
              "Copy init-claude-packages.el.template.")
      (kdb-claude--link-documents nil t)          ; complete: it ends in a name
      (cl-flet ((link-at (text) (goto-char (point-min)) (search-forward text)
                         (get-text-property (match-beginning 0) 'agent-shell-markdown-url)))
        ;; The whole name, not the shorter one that also exists.
        (should (equal (link-at "init-claude-packages.el.template")
                       (concat talked ".template")))
        (goto-char (point-min)) (search-forward "init-claude-packages.el.template")
        (should (= (next-single-property-change (match-beginning 0) 'agent-shell-markdown-url)
                   (match-end 0)))
        (should (equal (link-at "init-test.el") edited))
        (should (equal (link-at "init-claude-packages.el") talked))
        (should (equal (file-name-as-directory (link-at "lisp/")) (file-name-directory talked)))
        (should-not (link-at "nothere.el"))
        ;; A path through a dotted folder links whole, not just the folder.
        (let ((deep (expand-file-name "lisp/init-claude-packages.el" root)))
          (erase-buffer)
          (insert "Open " deep " now.")
          (kdb-claude--link-documents)
          (should (equal (link-at deep) deep))
          (goto-char (point-min)) (search-forward deep)
          (should (= (next-single-property-change (match-beginning 0) 'agent-shell-markdown-url)
                     (match-end 0))))))
    (delete-directory root t)))

(ert-deftest link-letters-open-or-copy ()
  (require 'agent-shell-markdown)
  (with-current-buffer (get-buffer-create "*links*")
    (erase-buffer)
    (insert "one https://a.example two https://b.example end")
    (dolist (url '("https://a.example" "https://b.example"))
      (goto-char (point-min)) (search-forward url)
      (put-text-property (match-beginning 0) (match-end 0) 'agent-shell-markdown-url url))
    (switch-to-buffer (current-buffer))
    (let (opened (interprogram-cut-function nil) (interprogram-paste-function nil))
      (cl-letf (((symbol-function 'agent-shell-markdown-open-link-at-point)
                 (lambda () (setq opened (get-text-property (point) 'agent-shell-markdown-url))))
                ((symbol-function 'read-char)
                 (lambda (&rest _)
                   ;; Each link wears its letter while you choose.
                   (should (= 2 (length (seq-filter (lambda (o) (overlay-get o 'before-string))
                                                    (overlays-in (point-min) (point-max))))))
                   ?s)))
        (kdb-claude-link-jump)                ; s: the second link
        (should (equal opened "https://b.example"))
        (kdb-claude-link-jump t)              ; C-u: copy it instead
        (should (equal (current-kill 0) "https://b.example")))
      ;; Labels gone afterwards, even when you quit.
      (cl-letf (((symbol-function 'read-char) (lambda (&rest _) (signal 'quit nil))))
        (ignore-errors (condition-case nil (kdb-claude-link-jump) (quit nil))))
      (should-not (seq-filter (lambda (o) (overlay-get o 'before-string))
                              (overlays-in (point-min) (point-max)))))
    (kill-buffer)))

(ert-deftest session-mode-line-says-what-it-is-at ()
  (require 'agent-shell-attention)
  (let ((buf (generate-new-buffer "s"))
        (agent-shell-attention--pending (make-hash-table :test #'eq))
        (agent-shell-attention--busy (make-hash-table :test #'eq))
        (kdb-claude--background nil)
        (kdb-claude--waiting-drawn nil))
    (with-current-buffer buf
      (setq major-mode 'agent-shell-mode)
      (kdb-claude--session-mode-line)
      (should (null mode-line-position))
      (should (null mode-line-modes))
      (should (equal (substring-no-properties (kdb-claude--mode-line-state)) "ready"))
      (puthash buf 1 agent-shell-attention--busy)
      (kdb-claude--redraw-tabs)                 ; the mode line reads its snapshot
      (should (equal (substring-no-properties (kdb-claude--mode-line-state)) "◌ working"))
      (puthash buf (list :label "Permission: ls" :timestamp 1.0) agent-shell-attention--pending)
      (kdb-claude--redraw-tabs)
      (should (equal (substring-no-properties (kdb-claude--mode-line-state)) "● needs you")))
    (with-temp-buffer (should-not (kdb-claude--mode-line-state)))
    (kill-buffer buf)))

(defun test-reader-buffers ()
  "Buffers git's project file lists are read into."
  (seq-filter (lambda (b) (string-prefix-p " *claude project files*" (buffer-name b)))
              (buffer-list)))

(ert-deftest project-files-outside-a-repo-tried-once-a-minute ()
  ;; git fails there; drawing a reply mustn't start it on every chunk.
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "norepo" t))))
         (kdb-claude--project-files (make-hash-table :test #'equal))
         (kdb-claude--project-files-reading (make-hash-table :test #'equal))
         (make (symbol-function 'make-process))
         (started 0))
    (with-temp-buffer
      (setq default-directory dir)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args) (cl-incf started) (apply make args))))
        (kdb-claude--session-project-files)
        (test-wait-for-project dir)
        (dotimes (_ 5) (kdb-claude--session-project-files))
        (should (= started 1))
        (should-not (test-reader-buffers))
        ;; No git on PATH: no error, no buffer left, and not tried again at once.
        (clrhash kdb-claude--project-files)
        (let ((exec-path nil))
          (dotimes (_ 3) (should (hash-table-empty-p (kdb-claude--session-project-files)))))
        (should (= started 2))
        (should-not (test-reader-buffers))))
    (delete-directory dir t)))

(ert-deftest sessions-in-one-project-share-its-file-list ()
  ;; One list and one git per project, however many sessions; names as
  ;; written, not quoted (notes/r\303\251sum\303\251.md).
  (let* ((kdb-claude--project-files (make-hash-table :test #'equal))
         (kdb-claude--project-files-reading (make-hash-table :test #'equal))
         (root (test-git-repo "lisp/x.el" "notes/résumé.md"))
         (a (generate-new-buffer "a")) (b (generate-new-buffer "b"))
         (make (symbol-function 'make-process))
         (started 0))
    (dolist (s (list a b)) (with-current-buffer s (setq default-directory root)))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (cl-incf started) (apply make args))))
      (with-current-buffer a (kdb-claude--session-project-files))
      (with-current-buffer b (kdb-claude--session-project-files))   ; while a's runs
      (test-wait-for-project root)
      (with-current-buffer b (kdb-claude--session-project-files))   ; and after
      (should (= started 1)))
    (let ((index (with-current-buffer b (kdb-claude--session-project-files))))
      (should (eq index (with-current-buffer a (kdb-claude--session-project-files))))
      (should (equal (gethash "x.el" index) (list (expand-file-name "lisp/x.el" root))))
      (should (equal (gethash "résumé.md" index) (list (expand-file-name "notes/résumé.md" root)))))
    (kill-buffer a) (kill-buffer b)
    (delete-directory root t)))

(ert-deftest ambiguous-name-links-by-the-last-touched-file ()
  (let* ((root (expand-file-name "/proj/"))
         (index (make-hash-table :test #'equal))
         (top (expand-file-name "README.md" root))
         (web (expand-file-name "web/README.md" root))
         (default-directory (file-name-as-directory (make-temp-file "elsewhere" t))))
    (puthash "readme.md" (list top web) index)
    (puthash "app.ts" (list (expand-file-name "web/src/app.ts" root)) index)
    (cl-flet ((resolve (name touched) (kdb-claude--resolve-file name (list (expand-file-name touched)) index)))
      (should (equal (resolve "README.md" "/proj/web/app.ts") web))
      (should (equal (resolve "README.md" "/proj/init.el") top))    ; both there: the nearer
      (should-not (resolve "README.md" "/other/x.el"))               ; no telling which
      (should (equal (resolve "web/README.md" "/other/x.el") web))   ; the path says
      (should (equal (resolve "app.ts" "/other/x.el") (expand-file-name "web/src/app.ts" root))))
    (delete-directory default-directory t)))

(ert-deftest render-links-only-the-new-text ()
  (require 'agent-shell-markdown)
  (let ((dir (file-name-as-directory (make-temp-file "render" t)))
        asked)
    (with-temp-buffer
      (setq default-directory dir)
      (cl-letf (((symbol-function 'kdb-claude--session-project-files) #'ignore)
                ((symbol-function 'kdb-claude--resolve-file)
                 (lambda (name &rest _) (push name asked) nil)))
        (insert "Old a.el and b.el.\n")
        (kdb-claude--render-markdown)
        (setq asked nil)
        (goto-char (point-max))
        (insert "New c.el.\n")
        (kdb-claude--render-markdown)
        (should (equal asked '("c.el")))))
    (delete-directory dir t)))

(ert-deftest names-split-across-chunks-link-whole ()
  (require 'agent-shell-markdown)
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "split" t))))
         (default-directory dir))
    (make-directory (expand-file-name "lisp" dir))
    (dolist (f '("lisp/init.el" "x.el" "x.el.template" "y.el"))
      (with-temp-file (expand-file-name f dir) (insert ";;")))
    (with-temp-buffer
      (cl-letf (((symbol-function 'kdb-claude--session-project-files) #'ignore))
        (cl-flet ((link-at (text) (goto-char (point-min)) (search-forward text)
                           (get-text-property (match-beginning 0) 'agent-shell-markdown-url))
                  (whole-p (text) (goto-char (point-min)) (search-forward text)
                           (= (or (next-single-property-change (match-beginning 0) 'agent-shell-markdown-url)
                                  (point-max))
                              (match-end 0)))
                  (chunk (text &optional complete) (goto-char (point-max)) (insert text)
                         (kdb-claude--link-documents nil complete)))
          ;; Only from FROM: what's above was an earlier render's.
          (insert "y.el before.\n")
          (let ((from (point)))
            (insert "x.el after.\n")
            (kdb-claude--link-documents from))
          (should-not (link-at "y.el"))
          (should (equal (link-at "x.el") (expand-file-name "x.el" dir)))
          ;; Streamed: a name a chunk ends in waits for the rest of it.
          (erase-buffer)
          (chunk "See lisp/")
          (should-not (link-at "lisp/"))
          (chunk "init.el, then x.el")
          (should (equal (link-at "lisp/init.el") (expand-file-name "lisp/init.el" dir)))
          (should (whole-p "lisp/init.el"))
          (should-not (link-at "x.el"))
          (chunk ".")
          (should-not (link-at "x.el"))
          (chunk "template")
          (should-not (link-at "x.el"))
          (chunk "" t)                                  ; the complete render
          (should (equal (link-at "x.el.template") (expand-file-name "x.el.template" dir)))
          (should (whole-p "x.el.template"))
          ;; A reply ending in prose gets no complete render: its turn's end links it.
          (erase-buffer)
          (insert (propertize "Wrote y.el" 'agent-shell-ui-section 'body) "\n> ")
          (save-restriction                             ; as it streamed, the body alone
            (narrow-to-region (point-min) (1+ (length "Wrote y.el")))
            (kdb-claude--link-documents))
          (should-not (link-at "y.el"))
          (kdb-claude--link-reply-end)
          (should (equal (link-at "y.el") (expand-file-name "y.el" dir))))))
    (delete-directory dir t)))

(ert-deftest chat-folder-links-open-in-the-pane-too ()
  (let* ((buf (test-session))
         (session-window (selected-window))
         (action '((display-buffer-reuse-window kdb-claude--display-in-pane)))
         (file (expand-file-name "doc.md" test-dir)))
    (with-temp-file file (insert "# doc\n"))
    (make-directory (expand-file-name "sub" test-dir))
    (let ((win (display-buffer (find-file-noselect file) action)))
      ;; Dired has no file name, but goes where the document went.  (Batch's
      ;; frame is too small to split by default: the chat would be reused.)
      (let ((split-width-threshold 20) (split-height-threshold nil))
        (should (eq win (display-buffer (dired-noselect (expand-file-name "sub/" test-dir)) action))))
      (should (= 2 (length (window-list))))
      (should (eq (window-buffer session-window) buf)))
    (kill-buffer buf)))

(ert-deftest restarted-session-keeps-the-files-it-touched ()
  (let ((old (generate-new-buffer "*claude r*")) new)
    (with-current-buffer old
      (setq kdb-claude--id "r-1"
            kdb-claude--seen-files (list (expand-file-name "/a/x.sql"))))
    (cl-letf (((symbol-function 'agent-shell--current-shell) (lambda () old)))
      (kdb-claude--keep-across-restart
       (lambda ()
         ;; As agent-shell does: kill it, then start anew under its name.
         (kill-buffer old)
         (setq new (generate-new-buffer "*claude r*"))
         (with-current-buffer new (setq kdb-claude--id "r-1")))))
    (should (equal (buffer-local-value 'kdb-claude--seen-files new)
                   (list (expand-file-name "/a/x.sql"))))
    (kill-buffer new)))

(ert-deftest open-code-block-isnt-scanned-while-it-streams ()
  ;; agent-shell leaves an open block raw and its watermark at the fence:
  ;; its dotted words aren't file names, nor scanned again each chunk.
  (require 'agent-shell-markdown)
  (let (asked)
    (with-temp-buffer
      (cl-letf (((symbol-function 'kdb-claude--session-project-files) #'ignore)
                ((symbol-function 'kdb-claude--resolve-file)
                 (lambda (name &rest _) (push name asked) (and (equal name "a.el") "/x/a.el"))))
        (insert "See a.el:\n\n```js\nthis.state = config.Get();\n")
        (kdb-claude--render-markdown)
        (insert "const x = this.props;\n")
        (kdb-claude--render-markdown)
        (should (equal asked '("a.el")))
        (goto-char (point-min))
        (search-forward "this.state")
        (should-not (text-property-not-all (match-beginning 0) (match-end 0) 'agent-shell-markdown-url nil))
        ;; Closed, it's a rendered block: still not linked inside.
        (goto-char (point-max))
        (insert "```\n\nDone.\n")
        (kdb-claude--render-markdown)
        (should-not (seq-some (lambda (n) (string-match-p "this\\|config" n)) asked))))))

(ert-deftest resolved-names-kept-for-the-turn ()
  ;; Each draw rescans the last line: its names aren't looked up again
  ;; until the files touched change, or the turn ends.
  (require 'text-property-search)
  (let ((asked 0))
    (with-temp-buffer
      (cl-letf (((symbol-function 'kdb-claude--session-project-files) #'ignore)
                ((symbol-function 'kdb-claude--resolve-file) (lambda (&rest _) (cl-incf asked) nil)))
        (insert "Read a.el and b.el.\n")
        (kdb-claude--link-documents)
        (kdb-claude--link-documents)
        (should (= asked 2))
        (setq kdb-claude--seen-files (list (expand-file-name "/x/new.el")))
        (kdb-claude--link-documents)
        (should (= asked 4))
        (kdb-claude--link-reply-end)
        (should-not kdb-claude--resolved)
        (kdb-claude--link-documents)
        (should (= asked 6))))))

(ert-deftest background-scan-reads-processes-once-for-all-sessions ()
  ;; Windows: one PowerShell lists every process, command lines too, in the
  ;; background; `process-attributes' per PID takes seconds there.
  (require 'agent-shell-attention)
  (let* ((a (generate-new-buffer "a")) (b (generate-new-buffer "b"))
         (agents (list (make-process :name "agent" :command (list "sleep" "30") :noquery t)
                       (make-process :name "agent" :command (list "sleep" "30") :noquery t)))
         (start (time-subtract nil 600))
         (table (make-hash-table))
         (lines (make-hash-table))
         (system-type 'windows-nt)
         (agent-shell-attention--busy (make-hash-table :test #'eq))
         (kdb-claude--background nil)
         (kdb-claude--background-candidates (list a b))
         (kdb-claude--processes-reading nil)
         (kdb-claude--command-lines-reading nil)
         (kdb-claude--command-lines (make-hash-table))
         (reads 0) (asked 0))
    (pcase-dolist (`(,pid ,ppid ,comm ,line) '((101 100 "claude.exe" nil) (102 101 "bash.exe" "bash.exe -c \"npm test\"")
                                               (201 200 "claude.exe" nil) (202 201 "node.exe" "node.exe server.js")))
      (puthash pid `((ppid . ,ppid) (comm . ,comm) (start . ,start)) table)
      (puthash pid (cons start line) lines))
    (cl-mapc (lambda (buf agent)
               (with-current-buffer buf
                 (setq-local agent-shell--state (list (cons :client (list (cons :process agent)))))))
             (list a b) agents)
    (cl-letf (((symbol-function 'process-id) (lambda (p) (if (eq p (car agents)) 100 200)))
              ((symbol-function 'kdb-claude--process-table) (lambda () (error "Read per process")))
              ((symbol-function 'kdb-claude--read-command-lines) (lambda (&rest _) (cl-incf asked)))
              ((symbol-function 'kdb-claude--read-processes)
               (lambda (then) (cl-incf reads) (setq kdb-claude--command-lines lines)
                 (ignore (funcall then table)))))
      (kdb-claude--scan-background))
    (should (= reads 1))
    (should (= asked 0))
    (should (equal (cdr kdb-claude--background) (list a b)))
    (mapc #'delete-process agents)
    (kill-buffer a) (kill-buffer b)))

(ert-deftest processes-read-from-powershell ()
  (let* ((kdb-claude--command-lines (make-hash-table))
         (table (kdb-claude--processes-read
                 (concat "0\t0\tSystem Idle Process\t\t\r\n"
                         "1234\t100\tnode.exe\t1795621646810\t\"C:\\node.exe\" server.js\r\n"
                         "WARNING: not a process\r\n"))))
    (should (= (hash-table-count table) 2))
    (should (equal (gethash 1234 table)
                   '((ppid . 100) (comm . "node.exe") (start 1795621646810 . 1000))))
    (should (equal (kdb-claude--args 1234 (gethash 1234 table)) "\"C:\\node.exe\" server.js"))
    (should (eq (kdb-claude--args 0 (gethash 0 table)) 'unreadable))
    (should-not (kdb-claude--processes-read ""))))

(ert-deftest project-files-same-list-kept-and-dead-projects-dropped ()
  (let* ((kdb-claude--project-files (make-hash-table :test #'equal))
         (root (file-name-as-directory (make-temp-file "proj" t)))
         (gone (file-name-as-directory (make-temp-file "gone" t)))
         (session (generate-new-buffer "s")))
    (with-current-buffer session (setq default-directory root))
    (puthash gone (list (current-time) (make-hash-table :test #'equal)) kdb-claude--project-files)
    (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list session))))
      (kdb-claude--project-files-read root "x.el\0lisp/y.el\0")
      (let ((index (cadr (gethash root kdb-claude--project-files))))
        (should (equal (gethash "y.el" index) (list (expand-file-name "lisp/y.el" root))))
        (should-not (gethash gone kdb-claude--project-files))     ; no session there
        ;; The same list: the same index, not built again.
        (kdb-claude--project-files-read root "x.el\0lisp/y.el\0")
        (should (eq (cadr (gethash root kdb-claude--project-files)) index))
        ;; A failed read keeps it; a new list makes a new one.
        (kdb-claude--project-files-read root nil)
        (should (eq (cadr (gethash root kdb-claude--project-files)) index))
        (kdb-claude--project-files-read root "x.el\0")
        (should-not (eq (cadr (gethash root kdb-claude--project-files)) index))))
    (kill-buffer session)
    (delete-directory root t) (delete-directory gone t)))

(ert-deftest logo-without-its-icon-never-downloads-per-frame ()
  ;; No icon and no network: agent-shell's own fetch tries once, and a
  ;; frame's made-up name never reaches it.
  (require 'agent-shell)
  (let* ((cache (make-temp-file "cache" t))
         (process-environment (cons (concat "XDG_CACHE_HOME=" cache) process-environment))
         (kdb-claude--logo-files (make-hash-table :test #'equal))
         urls)
    (cl-letf (((symbol-function 'url-retrieve-synchronously) (lambda (url &rest _) (push url urls) nil)))
      (dolist (step '(1 2 3 1))
        (should (agent-shell--fetch-agent-icon (format "kdb-logo-%d|kdb-missing-icon.png" step)))))
    (should (= (length urls) 1))
    (should-not (seq-some (lambda (u) (string-match-p "kdb-logo" u)) urls))
    (delete-directory cache t)))

;;; claude-artifacts-test.el ends here

(ert-deftest paths-from-another-worktree-and-bare-folders-are-links ()
  ;; A session outside any repository that worked in one cites paths from
  ;; that repository's root, or from one of its other worktrees.
  (require 'agent-shell-markdown)
  (let* ((top (file-name-as-directory (make-temp-file "proj" t)))
         (main (file-name-as-directory (expand-file-name "main" top)))
         (wt (file-name-as-directory (expand-file-name "wt" top)))
         (session (file-name-as-directory (expand-file-name "notes" top)))
         (touched (expand-file-name "src/app.ts" main))
         (plan (expand-file-name "_ClaudeArtifacts/me/demo/PLAN.md" wt)))
    (make-directory (expand-file-name ".git/worktrees/wt" main) t)
    (make-directory (file-name-directory touched) t)
    (make-directory (file-name-directory plan) t)
    (make-directory session t)
    (with-temp-file touched (insert "x"))
    (with-temp-file plan (insert "# plan"))
    (with-temp-file (expand-file-name ".git" wt)
      (insert "gitdir: " (expand-file-name ".git/worktrees/wt" main) "\n"))
    (with-temp-file (expand-file-name ".git/worktrees/wt/gitdir" main)
      (insert (expand-file-name ".git" wt) "\n"))
    (should (equal (kdb-claude--worktrees-of main) (list main wt)))
    (should (equal (kdb-claude--worktrees-of wt) (list main wt)))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory session
                kdb-claude--seen-files (list touched))
          (cl-letf (((symbol-function 'kdb-claude--session-project-files) #'ignore))
            (insert "Wrote _ClaudeArtifacts/me/demo/PLAN.md in _ClaudeArtifacts/me/demo. "
                    "See src/ and src/app.ts, not and/or.\n")
            (kdb-claude--link-documents nil t)
            (cl-flet ((link-at (text) (goto-char (point-min)) (search-forward text)
                               (get-text-property (match-beginning 0) 'agent-shell-markdown-url)))
              (should (equal (link-at "_ClaudeArtifacts/me/demo/PLAN.md") plan))
              ;; A folder without its slash; the sentence's period not in the link.
              (should (equal (link-at "_ClaudeArtifacts/me/demo.")
                             (directory-file-name (file-name-directory plan))))
              (goto-char (point-min)) (search-forward "demo.")
              (should-not (get-text-property (1- (point)) 'agent-shell-markdown-url))
              (should (link-at "src/ "))
              (should (equal (link-at "src/app.ts") touched))
              (should-not (link-at "and/or")))))
      (clrhash kdb-claude--worktrees)
      (delete-directory top t))))
