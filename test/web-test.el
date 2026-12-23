;;; web-test.el --- kdb-web against a real WebKit and a local site -*- lexical-binding: t -*-

;; emacs --batch -l early-init.el -l init.el -l test/web-test.el \
;;   -f ert-run-tests-batch-and-exit
;;
;; test/web-bridge.py stands in for Emacs's xwidget WebKit: a WebKitGTK view
;; off screen, showing a site it serves on a local port.  Only the five
;; xwidget calls go to it; the rest is the real lisp/init-web.el.  Skipped
;; without WebKitGTK's Python bindings and a display (so on Windows).

(require 'ert)
(require 'init-web)

(defconst web-test--site
  '(("index.html" . "<!doctype html><html><head><title>Shop</title>
<style>body { background: rgb(255, 255, 255) }
@media (prefers-color-scheme: dark) { body { background: rgb(17, 17, 17) } }</style></head><body>
<h1>Shop</h1>
<a href=\"/two.html\">Next page</a>
<label for=\"email\">Email</label> <input id=\"email\">
<input id=\"auto\" placeholder=\"Search\"> <span id=\"keys\">0</span>
<button id=\"save\" disabled onclick=\"out('saved')\">Save</button>
<div id=\"spinner\">Loading...</div>
<select id=\"size\"><option value=\"small\">Small</option><option value=\"large\">Large</option></select>
<label><input type=\"checkbox\" id=\"sub\"> Subscribe</label>
<button onclick=\"out(confirm('Sure?') ? 'yes' : 'no')\">Ask</button>
<button onclick=\"setTimeout(() => out(confirm('Later?') ? 'later yes' : 'later no'), 100)\">Later</button>
<button onclick=\"console.log('two\\nlines')\">Lines</button>
<button onclick=\"console.log('fetching'); fetch('/data.json').then(r => r.json()).then(d => out('got ' + d.n))\">Fetch</button>
<button onclick=\"setTimeout(() => { throw new Error('boom') })\">Break</button>
<form onsubmit=\"event.preventDefault(); out('submitted:' + this.elements.namedItem('item').value)\">
  <input name=\"item\" aria-label=\"Item\"> <button type=\"submit\">Add</button></form>
<a href=\"two.html\" target=\"_blank\">New tab</a>
<svg width=\"80\" height=\"20\"><a id=\"svglink\" href=\"two.html\" target=\"_blank\"><text x=\"0\" y=\"15\">SVG tab</text></a></svg>
<div id=\"own\" oncontextmenu=\"event.preventDefault(); out('own menu')\">Own menu</div>
<p style=\"display: none\"><b>Hidden</b></p>
<p id=\"out\">nothing</p>
<script>
const out = t => document.getElementById('out').textContent = t;
let keys = 0;
document.getElementById('auto').addEventListener('keydown', () => document.getElementById('keys').textContent = ++keys);
setTimeout(() => document.getElementById('save').disabled = false, 600);
setTimeout(() => document.getElementById('spinner').remove(), 500);
setTimeout(() => { const d = document.createElement('div'); d.id = 'later'; d.textContent = 'Loaded later'; document.body.append(d); }, 800);
</script></body></html>")
    ("two.html" . "<!doctype html><html><head><title>Two</title></head><body><h1>Page two</h1></body></html>")
    ("csp.html" . "<!doctype html><html><head><title>Strict</title>
<meta http-equiv=\"Content-Security-Policy\" content=\"style-src 'self'\"></head><body><h1>Strict</h1></body></html>")
    ("data.json" . "{\"n\": 7}")))

(defconst web-test--dir (file-name-directory (or load-file-name buffer-file-name)))

(defvar web-test--process nil)
(defvar web-test--replies nil "Id -> callback, for answers still to come.")
(defvar web-test--port nil)
(defvar web-test--next 0)

(defun web-test--filter (_proc output)
  "Hand each JSON line in OUTPUT to the callback waiting for its id."
  (dolist (line (split-string output "\n" t))
    (let ((msg (ignore-errors (json-parse-string line :object-type 'alist :null-object nil :false-object nil))))
      (cond ((alist-get 'port msg) (setq web-test--port (alist-get 'port msg)))
            ((assq 'id msg)
             (let ((cb (alist-get (alist-get 'id msg) web-test--replies)))
               (setq web-test--replies (assq-delete-all (alist-get 'id msg) web-test--replies))
               (when cb (funcall cb (alist-get 'value msg)))))))))

(defun web-test--send (msg &optional callback)
  "Send MSG to the bridge; CALLBACK gets the answer to a script."
  (let ((id (cl-incf web-test--next)))
    (when callback (push (cons id callback) web-test--replies))
    (process-send-string web-test--process (concat (json-encode (cons (cons 'id id) msg)) "\n"))))

(defun web-test--available-p ()
  (and (getenv "DISPLAY") (executable-find "python3")
       (eql 0 (call-process "python3" nil nil nil "-c"
                            "import gi; gi.require_version('Gtk', '3.0'); gi.require_version('WebKit2', '4.1')"))))

;; neomacs on Linux drops a long script with non-ASCII in it: a page then
;; never got set up (no dark, no menu) and kdb-web-open timed out.  The
;; bridge below runs it fine, so this is checked here: \u escapes instead.
(ert-deftest web-setup-script-is-ascii ()
  (let ((s (kdb-web--instrument-script)))
    (should (= (length s) (string-bytes s)))))

;; Pages follow the theme as it is when they're set up, not as it was when
;; this file loaded (a daemon loads it before any frame has the theme).
(ert-deftest web-dark-follows-the-theme-now ()
  (let ((kdb-web--dark 'theme)
        (bg (face-background 'default nil t)))
    (unwind-protect
        (progn
          (set-face-background 'default "#111111")
          (should (kdb-web--dark-p))
          (should (string-match-p "(true, " (kdb-web--dark-script)))
          (set-face-background 'default "#fafafa")
          (should-not (kdb-web--dark-p))
          ;; Toggled by hand, it stays so until the theme changes.
          (setq kdb-web--dark t)
          (should (kdb-web--dark-p))
          (kdb-web--follow-theme)
          (should-not (kdb-web--dark-p)))
      (when bg (set-face-background 'default bg)))))

;; A script that throws says so at once, with its message, not as a
;; timeout; a page whose process died says that; a key's stop gets
;; through the waits' own error catching.
(ert-deftest web-errors-say-what-happened ()
  (let ((answer nil) (uri "") (title "Mail"))
    (cl-letf (((symbol-function 'kdb-web--session) (lambda () 'xw))
              ((symbol-function 'xwidget-webkit-execute-script)
               (lambda (_xw _script &optional fun) (when answer (funcall fun answer))))
              ((symbol-function 'xwidget-webkit-uri) (lambda (_xw) uri))
              ((symbol-function 'xwidget-webkit-title) (lambda (_xw) title)))
      (setq answer "\1kdb-error x is not defined")
      (should (equal (cadr (should-error (kdb-web-js "x"))) "Page script: x is not defined"))
      (setq answer nil)
      (should (string-match-p "process died" (cadr (should-error (kdb-web-js "1" 0.05)))))
      (setq uri "https://mail.proton.me/")
      (should (string-match-p "didn.t answer" (cadr (should-error (kdb-web-js "1" 0.05)))))))
  (should-not (kdb-web--ignore-errors (error "swallowed")))
  (should-error (kdb-web--ignore-errors (signal 'kdb-web-stopped nil)) :type 'kdb-web-stopped))

;; A key stops a wait (the person at Emacs comes first) and is given back.
;; Batch waits with sleep-for: read-event is taken here as Emacs would.
(ert-deftest web-a-key-stops-a-wait ()
  (let ((noninteractive nil)
        (unread-command-events (list ?a)))
    (should-error (kdb-web--poll 5 0.01 #'ignore) :type 'kdb-web-stopped)
    (should (equal unread-command-events '(?a)))))

;; Each session works its own page; its id is evaluated once.
(ert-deftest web-with-names-a-sessions-page ()
  (let ((kdb-web--owners '((page-a . "s1") (page-b . "s2")))
        (asked 0))
    (cl-letf (((symbol-function 'kdb-web--live-p) #'always))
      (should (eq (kdb-web-with (progn (cl-incf asked) "s2") kdb-web--page) 'page-b))
      (should (= asked 1))
      (should-error (kdb-web-with "s3" t) :type 'user-error))))

;; Every script reaches the page as ASCII (neomacs on Linux drops others).
(ert-deftest web-scripts-are-sent-as-ascii ()
  (let (sent)
    (cl-letf (((symbol-function 'xwidget-webkit-execute-script)
               (lambda (_xw script &optional fun) (setq sent script) (when fun (funcall fun "ok")))))
      (kdb-web--exec 'xw "'Kévin \U0001F642'")
      (should (equal sent "'K\\u00e9vin \\ud83d\\ude42'")))))

;; The watch doesn't ask a page again before it answers (or 2s go), and
;; an answer from a page closed since is let be.
(ert-deftest web-watch-waits-for-answers ()
  (let ((kdb-web--asked (make-hash-table :test #'eq))
        (kdb-web--answering nil)
        (asked nil) (live t))
    (cl-letf (((symbol-function 'kdb-web--watched) (lambda () '(xw)))
              ((symbol-function 'xwidget-buffer) (lambda (_) (current-buffer)))
              ((symbol-function 'get-buffer-window) #'always)
              ((symbol-function 'kdb-web--live-p) (lambda (_) live))
              ((symbol-function 'xwidget-webkit-execute-script)
               (lambda (_xw _script &optional fun) (push fun asked))))
      (kdb-web--watch)
      (kdb-web--watch)
      (should (= (length asked) 1))
      (setq live nil)
      (funcall (car asked) "inspect")                 ; closed: nothing done, no error
      (kdb-web--watch)
      (should (= (length asked) 2)))))

;; The URL prompt completes a bare address.
(ert-deftest web-urls-get-a-scheme ()
  (should (equal (kdb-web--complete-url "localhost:3000/a") "http://localhost:3000/a"))
  (should (equal (kdb-web--complete-url "127.0.0.1:8080") "http://127.0.0.1:8080"))
  (should (equal (kdb-web--complete-url "example.com") "https://example.com"))
  (should (equal (kdb-web--complete-url "http://example.com") "http://example.com"))
  (should (equal (kdb-web--complete-url "file:///tmp/x.html") "file:///tmp/x.html"))
  (should-error (kdb-web--complete-url "") :type 'user-error))

;; A session's loads on one outside site are spaced; local ones never.
(ert-deftest web-session-loads-are-paced ()
  (let ((kdb-web-pace 0.4) (kdb-web--paced nil) (start (float-time)))
    (kdb-web--pace "https://shop.example/a")          ; the first: at once
    (kdb-web--pace "https://other.example/")          ; another site: at once
    (dolist (local '("http://localhost:3000/" "http://127.0.0.1:8080/" "http://[::1]/" "file:///tmp/x.html"))
      (kdb-web--pace local)
      (kdb-web--pace local))
    (should (< (- (float-time) start) 0.3))
    (should (equal (sort (mapcar #'car kdb-web--paced) #'string<) '("other.example" "shop.example")))
    (kdb-web--pace "https://shop.example/b")          ; the same site again: waits
    (should (>= (- (float-time) start) 0.4))
    (let ((kdb-web-pace nil) (again (float-time)))    ; off
      (kdb-web--pace "https://shop.example/c")
      (should (< (- (float-time) again) 0.2)))))

(ert-deftest web-works-a-local-site-like-playwright ()
  (skip-unless (web-test--available-p))
  (let* ((dir (file-name-as-directory (make-temp-file "kdb-web-site" t)))
         (bridge (expand-file-name "web-bridge.py" web-test--dir))
         (web-test--replies nil) (web-test--port nil)
         (kdb-web-timeout 8)
         (kdb-web--dark nil))
    (pcase-dolist (`(,name . ,text) web-test--site)
      (with-temp-file (expand-file-name name dir) (insert text)))
    (setq web-test--process (make-process :name "web-bridge" :command (list "python3" bridge dir)
                                          :filter #'web-test--filter :noquery t
                                          ;; A pipe: a terminal cuts lines past 4095 bytes, as setup scripts are.
                                          :connection-type 'pipe :stderr (get-buffer-create " *web-bridge-err*")))
    (unwind-protect
        (cl-letf (((symbol-function 'kdb-web--session) (lambda () 'xw))
                  ((symbol-function 'xwidget-webkit-execute-script)
                   (lambda (_xw script &optional fun) (web-test--send `((js . ,script)) fun)))
                  ((symbol-function 'xwidget-webkit-goto-uri) (lambda (_xw url) (web-test--send `((goto . ,url)))))
                  ((symbol-function 'xwidget-webkit-goto-history) (lambda (_xw _n) (web-test--send '((back . t)))))
                  ((symbol-function 'xwidget-webkit-title) (lambda (_xw) "")))
          (with-timeout (20 (error "The bridge didn't start"))
            (while (not web-test--port) (accept-process-output web-test--process 0.1)))
          (let ((home (format "http://127.0.0.1:%d/" web-test--port)))
            (should (equal (kdb-web-goto home) home))
            (should (string-match-p "\\[[0-9]+\\] input:text \"Email\"" (kdb-web-snapshot)))
            (should (string-match-p "\\`Page script: .*nope" (cadr (should-error (kdb-web-js "nope.x" 2)))))
            (should (string-match-p "not a valid selector" (cadr (should-error (kdb-web-click "#a[")))))
            ;; From M-x, in a buffer.
            (save-window-excursion
              (call-interactively #'kdb-web-snapshot)
              (with-current-buffer "*kdb-web snapshot*"
                (should (string-prefix-p "Title: Shop" (buffer-string)))))
            ;; Actions wait for their element: Save is enabled after 600ms.
            (should (equal (kdb-web-click "role=button[name=\"Save\"]") "clicked"))
            (should (equal (kdb-web-text "#out") "saved"))
            ;; Checks wait too: for what appears, and for what goes.
            (should (kdb-web-expect "#later" "Loaded later"))
            (should (kdb-web-expect-gone "#spinner"))
            (kdb-web-fill "label=Email" "me@example.com")
            (should (equal (kdb-web-text "#email") "me@example.com"))
            (kdb-web-type "placeholder=Search" "abc")
            (should (equal (kdb-web-text "#keys") "3"))                  ; a keydown each
            (should (equal (kdb-web-select "#size" "Large") "selected Large"))
            (should (equal (kdb-web-check "label=Subscribe") "checked"))
            (should (equal (kdb-web-uncheck "#sub") "unchecked"))
            (should (string-match-p "(focused)\\|\"Subscribe\"" (kdb-web-snapshot)))
            ;; Dialogs answered and kept; the page's console and requests kept.
            (kdb-web-click "text=Ask")
            (should (equal (kdb-web-text "#out") "yes"))
            (should (equal (kdb-web-dialogs) '("confirm (accepted): Sure?")))
            ;; One a person sets off (not a kdb-web command) is said no to,
            ;; unless they asked to say yes to the next.
            ;; One set off a moment after the click (after an await) is the click's too.
            (kdb-web-click "text=Later")
            (should (kdb-web-expect "#out" "later yes"))
            (kdb-web-dialogs t)
            (let ((by-hand "(setTimeout(() => [...document.querySelectorAll('button')].find(b => b.textContent === 'Ask').click(), 50), 'later')"))
              (kdb-web-js "(window.__kdb.drivenUntil = 0, 'ok')")      ; a second on from the last action
              (kdb-web-js by-hand)
              (with-timeout (5 (error "No dialog"))
                (while (< (length (kdb-web-dialogs)) 1) (kdb-web--pause 0.05)))
              (should (equal (kdb-web-text "#out") "no"))
              (should (equal (car (last (kdb-web-dialogs))) "confirm (dismissed): Sure?"))
              (should (equal (kdb-web-js "window.__kdb.ask") "dialog"))
              (kdb-web-js "(window.__kdb.ask = null, 'ok')")
              (kdb-web-accept-next-dialog)
              (kdb-web-js by-hand)
              (with-timeout (5 (error "No dialog"))
                (while (< (length (kdb-web-dialogs)) 2) (kdb-web--pause 0.05)))
              (should (equal (kdb-web-text "#out") "yes")))
            ;; A link for a new window opens in this page.
            (kdb-web-click "text=New tab")
            (should (equal (kdb-web-text "h1") "Page two"))
            (kdb-web-back)
            ;; An SVG one too, and window.open gives a window (null reads as a popup blocker).
            (kdb-web-click "#svglink")
            (should (equal (kdb-web-text "h1") "Page two"))
            ;; Forward, reload and back, and back without goto-history (neomacs on Linux).
            (should (equal (kdb-web-back) home))
            (should (string-suffix-p "/two.html" (kdb-web-forward)))
            (kdb-web-js "(window.__reloaded = 'no', 'marked')")
            (should (string-suffix-p "/two.html" (kdb-web-reload)))
            (should-not (kdb-web-js "window.__reloaded"))
            (cl-letf (((symbol-function 'xwidget-webkit-goto-history) nil))
              (should (equal (kdb-web-back) home)))
            (let ((old (kdb-web--page-id)))
              (should (equal (kdb-web-js "window.open('two.html') === window ? 'window' : 'not'") "window"))
              (kdb-web--wait-load old))
            (should (equal (kdb-web-back) home))
            ;; Non-ASCII arguments reach the page whole (sent as \\u escapes).
            (kdb-web-fill "label=Email" "K\u00e9vin \U0001F642")
            (should (equal (kdb-web-text "#email") "K\u00e9vin \U0001F642"))
            ;; A console message of several lines is one.
            (kdb-web-click "text=Lines")
            (should (member "log: two\nlines" (kdb-web-console)))
            (kdb-web-click "text=Fetch")
            (should (kdb-web-wait-idle))
            (should (equal (kdb-web-text "#out") "got 7"))
            (should (member "log: fetching" (kdb-web-console)))
            (should (seq-some (lambda (r) (string-match-p "\\`GET /data.json 200 " r)) (kdb-web-network)))
            (kdb-web-click "text=Break")
            (with-timeout (5 (error "No error kept"))
              (while (not (kdb-web-errors)) (kdb-web--pause 0.1)))
            (should (string-match-p "boom" (car (kdb-web-errors))))
            ;; A click that loads nothing returns at once, not after a load's wait.
            (let ((start (float-time)))
              (kdb-web-click "text=Ask")
              (should (< (- (float-time) start) 1)))
            ;; Inspecting: by locator, hidden or not, and by clicking one.
            (let ((info (kdb-web-inspect "#email")))
              (should (string-match-p "^Path: html > body > input#email$" info))
              (should (string-match-p "^  display: " info))
              (should (string-match-p "^HTML:\n<input id=\"email\">" info)))
            (kdb-web-js kdb-web--pick-js)
            (kdb-web-js "(document.getElementById('save').click(), 'clicked')")
            (should (string-match-p "^Path: .*button#save$" (kdb-web-inspect "[data-kdb-picked]")))
            (should (equal (kdb-web-text "#out") "yes"))          ; the pick ran no handler
            ;; Right-click: our menu, kept inside the window; its choices are picked up by
            ;; the watch and done in Emacs.
            (let ((kdb-web--pages nil)
                  (page (generate-new-buffer " page"))
                  (said nil))
              (cl-flet ((right-click (sel &optional x y)
                          (kdb-web-js (format "document.querySelector(%s).dispatchEvent(new MouseEvent('contextmenu',
  {bubbles: true, cancelable: true, clientX: %d, clientY: %d})) ? 'browser menu' : 'ours'"
                                              (json-encode sel) (or x 40) (or y 40))))
                        (choose (ask)
                          (kdb-web-js (format "(document.querySelector('#kdb-menu [data-kdb-ask=%s]').dispatchEvent(
  new MouseEvent('mousedown', {bubbles: true, cancelable: true})), 'chosen')" ask)))
                        (watch-until (what test)
                          (provide 'xwidget-internal)
                          (unwind-protect (kdb-web--watch)
                            (setq features (delq 'xwidget-internal features)))
                          (with-timeout (5 (error "Not %s" what))
                            (while (not (funcall test)) (kdb-web--pause 0.05)))))
                (cl-letf (((symbol-function 'xwidget-webkit-last-session) (lambda () 'xw))
                          ((symbol-function 'xwidget-buffer) (lambda (_) page))
                          ((symbol-function 'message)
                           (lambda (fmt &rest args) (when fmt (push (apply #'format-message fmt args) said)))))
                  (save-window-excursion
                    (set-window-buffer (selected-window) page)
                    (should (equal (right-click "#email") "ours"))
                    (should (equal (kdb-web-js "[...document.querySelectorAll('#kdb-menu [data-kdb-ask]')]
  .map(e => e.textContent).join(', ')")
                                   (concat "Back, Forward, Reload, Copy page URL, Find in page…, Inspect element, Copy locator, "
                                           "Go to…, Dark pages, Say yes to its next question, Open pages…, Close page")))
                    ;; Inspect element shows it in a buffer, the mark taken off after.
                    (choose "inspect")
                    (should (equal (kdb-web-js "document.getElementById('kdb-menu') ? 'open' : 'closed'") "closed"))
                    (when (get-buffer "*kdb-web inspect*") (kill-buffer "*kdb-web inspect*"))
                    (watch-until "inspected" (lambda () (get-buffer "*kdb-web inspect*")))
                    (with-current-buffer "*kdb-web inspect*"
                      (should (string-match-p "^Path: html > body > input#email$" (buffer-string)))
                      (should (string-match-p "^Locator: label=Email$" (buffer-string))))
                    (should (equal (kdb-web-js "String(document.querySelectorAll('[data-kdb-picked]').length)") "0"))
                    ;; Copy locator puts the one a test would use on the kill ring.
                    (right-click "#save")
                    (choose "locator")
                    (let ((kill-ring nil))
                      (watch-until "copied" (lambda () kill-ring))
                      (should (equal (car kill-ring) "role=button[name=\"Save\"]")))
                    ;; The page's commands too: Copy page URL, done by Emacs.
                    (right-click "#email")
                    (choose "copy-url")
                    (let ((kill-ring nil))
                      (watch-until "URL copied" (lambda () kill-ring))
                      (should (equal (car kill-ring) home)))
                    ;; An element gone by the time it's inspected: said, not a timer error.
                    (right-click "#later")
                    (choose "inspect")
                    (kdb-web-js "(document.getElementById('later').remove(), 'removed')")
                    (setq said nil)
                    (watch-until "told" (lambda () (seq-some (lambda (m) (string-match-p "isn.t there" m)) said)))
                    ;; Kept inside the window, however near its edge.
                    (right-click "h1" 100000 100000)
                    (should (equal (kdb-web-js "(r => r.right <= innerWidth && r.bottom <= innerHeight && r.left >= 0
  ? 'inside' : 'outside')(document.getElementById('kdb-menu').getBoundingClientRect())") "inside"))
                    (kdb-web-js "(dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'})), 'closed')")
                    (should (equal (kdb-web-js "document.getElementById('kdb-menu') ? 'open' : 'closed'") "closed"))
                    ;; A page's own right-click menu, or shift, comes first.
                    ;; (Its preventDefault() makes the event say "prevented" either way:
                    ;; what counts is that ours stays closed and its own ran.)
                    (right-click "#own")
                    (should (equal (kdb-web-js "document.getElementById('kdb-menu') ? 'open' : 'closed'") "closed"))
                    (should (equal (kdb-web-text "#out") "own menu"))
                    (should (equal (kdb-web-js "document.getElementById('email').dispatchEvent(new MouseEvent('contextmenu',
  {bubbles: true, cancelable: true, shiftKey: true})) ? 'browser menu' : 'ours'") "browser menu"))
                    ;; An older menu on an open page gives way to this one, not adds to it.
                    (kdb-web-js "(window.__kdbMenu.version = 1, 'old')")
                    (kdb-web--instrument)
                    (should (equal (kdb-web-js "String(window.__kdbMenu.version)") (number-to-string kdb-web--menu-version)))
                    (right-click "h1")
                    (should (equal (kdb-web-js "String(document.querySelectorAll('#kdb-menu').length)") "1"))
                    (kdb-web-js "(dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'})), 'closed')"))))
              (kill-buffer page))
            ;; Locators: the plain ones where they work, and every element's finds it.
            (should (equal (kdb-web-locator "#email") "label=Email"))
            (should (equal (kdb-web-locator "h1") "role=heading[name=\"Shop\"]"))
            (should (equal (kdb-web-locator "placeholder=Search") "placeholder=Search"))
            (should (equal (kdb-web-locator "#own") "text=Own menu"))
            (should (equal (kdb-web-js (format "(() => { %s %s
  return [...document.querySelectorAll('body *')].filter(e => find(locate(e)) !== e)
    .map(e => e.tagName + ' ' + locate(e)).join(', ') || 'all found'; })()" kdb-web--find-js kdb-web--locator-js))
                           "all found"))
            ;; Enter in a field submits its form, as a browser's does.
            (kdb-web-fill "label=Item" "widget")
            (kdb-web-press "Enter" "label=Item")
            (should (equal (kdb-web-text "#out") "submitted:widget"))
            ;; Failures say what's wrong, so a test's error reads.
            (let ((kdb-web-timeout 1))
              (should (string-match-p "not there"
                                      (cadr (should-error (kdb-web-click "text=Nope")))))
              (should (string-match-p "shows \"submitted:widget\""
                                      (cadr (should-error (kdb-web-expect "#out" "wrong"))))))
            ;; Each page is set up as it loads, before any action: console and
            ;; requests kept, right-click menu there.
            (let ((kdb-web--pages nil))
              (xwidget-webkit-goto-uri 'xw (concat home "two.html"))
              (with-timeout (5 (error "two.html didn't load"))
                (while (not (equal (ignore-errors (kdb-web-js "location.pathname + ' ' + document.readyState" 2))
                                   "/two.html complete"))
                  (kdb-web--pause 0.05)))
              (should (equal (kdb-web-js "window.__kdb ? 'set up' : 'not yet'") "not yet"))
              (require 'xwidget)
              (let ((last-input-event '(xwidget-event load-changed xw "load-finished"))
                    (page (generate-new-buffer " page")))
                (with-current-buffer page
                  (setq-local xwidget-webkit--progress-update-timer (timer-create)))
                (cl-letf (((symbol-function 'xwidget-buffer) (lambda (_) page))
                          ((symbol-function 'xwidget-webkit-uri) (lambda (_) ""))
                          ((symbol-function 'kdb-web--watch-start) #'ignore))
                  (xwidget-webkit-callback 'xw 'load-changed))
                (kill-buffer page))
              (should (memq 'xw kdb-web--pages))
              (with-timeout (5 (error "Not set up"))
                (while (not (equal (kdb-web-js "window.__kdbMenu ? 'menu' : 'none'") "menu")) (kdb-web--pause 0.05))))
            (kdb-web-goto home)
            ;; A navigation called off after beforeunload (a download, a 204)
            ;; doesn't leave the page counted as leaving.
            (kdb-web-js "(dispatchEvent(new Event('beforeunload')), 'left')")
            (should (eq (kdb-web-js "window.__kdb.leaving") t))
            (with-timeout (8 (error "Still leaving"))
              (while (kdb-web-js "window.__kdb.leaving") (kdb-web--pause 0.2)))
            ;; Links and history.
            (kdb-web-click "text=Next page")
            (should (kdb-web-expect-url "/two\\.html\\'"))
            (should (kdb-web-expect "text=Page two"))
            (should (equal (kdb-web-back) home))
            ;; Dark mode: the site's own dark styles where it has them, and
            ;; what its scripts see; else inverted; light again with the theme.
            (let ((bg "getComputedStyle(document.body).backgroundColor"))
              (should (equal (kdb-web-dark-mode t) "site"))
              (should (equal (kdb-web-js bg) "rgb(17, 17, 17)"))
              (should (eq (kdb-web-js "matchMedia('(prefers-color-scheme: dark)').matches") t))
              ;; Light is light even where the system prefers dark (this WebKit may).
              (should (equal (kdb-web-dark-mode nil) "light"))
              (should (equal (kdb-web-js bg) "rgb(255, 255, 255)"))
              (should-not (kdb-web-js "matchMedia('(prefers-color-scheme: dark)').matches"))
              (kdb-web-dark-mode t)
              (kdb-web-goto (concat home "two.html"))           ; no dark styles of its own
              (should (string-match-p "invert" (kdb-web-js "getComputedStyle(document.documentElement).filter")))
              ;; Also where the site's policy blocks inline styles.
              (kdb-web-goto (concat home "csp.html"))
              (should (string-match-p "invert" (kdb-web-js "getComputedStyle(document.documentElement).filter")))
              (cl-letf (((symbol-function 'kdb-web--theme-dark-p) #'ignore)
                        ((symbol-function 'kdb-web--watched) (lambda () '(xw))))
                (unwind-protect
                    (progn (provide 'xwidget-internal) (kdb-web--follow-theme 'acme))
                  (setq features (delq 'xwidget-internal features))))
              (with-timeout (5 (error "Not light again"))
                (while (not (equal (kdb-web-js "document.documentElement.dataset.kdbSchemeMode") "light"))
                  (kdb-web--pause 0.05)))
              (should (equal (kdb-web-js "getComputedStyle(document.documentElement).filter") "none")))))
      (delete-process web-test--process)
      (delete-directory dir t))))

;;; web-test.el ends here
