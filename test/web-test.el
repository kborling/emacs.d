;;; web-test.el --- kdb-web against a real WebKit and a local site -*- lexical-binding: t -*-

;; emacs --batch -l early-init.el -l init.el -l test/web-test.el \
;;   -f ert-run-tests-batch-and-exit
;;
;; test/web-bridge.py stands in for Emacs's xwidget WebKit: a WebKitGTK view
;; off screen, showing a site it serves on a local port.  Only the three
;; xwidget calls go to it; the rest is the real lisp/init-web.el.  Skipped
;; without WebKitGTK's Python bindings and a display (so on Windows).

(require 'ert)
(require 'init-web)

(defconst web-test--site
  '(("index.html" . "<!doctype html><html><head><title>Shop</title></head><body>
<h1>Shop</h1>
<a href=\"/two.html\">Next page</a>
<label for=\"email\">Email</label> <input id=\"email\">
<input id=\"auto\" placeholder=\"Search\"> <span id=\"keys\">0</span>
<button id=\"save\" disabled onclick=\"out('saved')\">Save</button>
<div id=\"spinner\">Loading...</div>
<select id=\"size\"><option value=\"small\">Small</option><option value=\"large\">Large</option></select>
<label><input type=\"checkbox\" id=\"sub\"> Subscribe</label>
<button onclick=\"out(confirm('Sure?') ? 'yes' : 'no')\">Ask</button>
<button onclick=\"console.log('fetching'); fetch('/data.json').then(r => r.json()).then(d => out('got ' + d.n))\">Fetch</button>
<button onclick=\"setTimeout(() => { throw new Error('boom') })\">Break</button>
<form onsubmit=\"event.preventDefault(); out('submitted:' + this.elements.namedItem('item').value)\">
  <input name=\"item\" aria-label=\"Item\"> <button type=\"submit\">Add</button></form>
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
    ("data.json" . "{\"n\": 7}")))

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

;; The URL prompt completes a bare address.
(ert-deftest web-urls-get-a-scheme ()
  (should (equal (kdb-web--complete-url "localhost:3000/a") "http://localhost:3000/a"))
  (should (equal (kdb-web--complete-url "127.0.0.1:8080") "http://127.0.0.1:8080"))
  (should (equal (kdb-web--complete-url "example.com") "https://example.com"))
  (should (equal (kdb-web--complete-url "http://example.com") "http://example.com"))
  (should (equal (kdb-web--complete-url "file:///tmp/x.html") "file:///tmp/x.html"))
  (should-error (kdb-web--complete-url "") :type 'user-error))

(ert-deftest web-works-a-local-site-like-playwright ()
  (skip-unless (web-test--available-p))
  (let* ((dir (file-name-as-directory (make-temp-file "kdb-web-site" t)))
         (bridge (expand-file-name "web-bridge.py" (file-name-directory (or load-file-name buffer-file-name
                                                                              (locate-library "web-test")))))
         (web-test--replies nil) (web-test--port nil)
         (kdb-web-timeout 8))
    (pcase-dolist (`(,name . ,text) web-test--site)
      (with-temp-file (expand-file-name name dir) (insert text)))
    (setq web-test--process (make-process :name "web-bridge" :command (list "python3" bridge dir)
                                          :filter #'web-test--filter :noquery t :stderr (get-buffer-create " *web-bridge-err*")))
    (unwind-protect
        (cl-letf (((symbol-function 'kdb-web--session) (lambda () 'xw))
                  ((symbol-function 'xwidget-webkit-execute-script)
                   (lambda (_xw script &optional fun) (web-test--send `((js . ,script)) fun)))
                  ((symbol-function 'xwidget-webkit-goto-uri) (lambda (_xw url) (web-test--send `((goto . ,url)))))
                  ((symbol-function 'xwidget-webkit-goto-history) (lambda (_xw _n) (web-test--send '((back . t))))))
          (with-timeout (20 (error "The bridge didn't start"))
            (while (not web-test--port) (accept-process-output web-test--process 0.1)))
          (let ((home (format "http://127.0.0.1:%d/" web-test--port)))
            (should (equal (kdb-web-goto home) home))
            (should (string-match-p "\\[[0-9]+\\] input:text \"Email\"" (kdb-web-snapshot)))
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
            (kdb-web-click "text=Fetch")
            (should (kdb-web-wait-idle))
            (should (equal (kdb-web-text "#out") "got 7"))
            (should (member "log: fetching" (kdb-web-console)))
            (should (seq-some (lambda (r) (string-match-p "\\`GET /data.json 200 " r)) (kdb-web-network)))
            (kdb-web-click "text=Break")
            (with-timeout (5 (error "No error kept"))
              (while (not (kdb-web-errors)) (sit-for 0.1)))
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
;; Right-click: an Inspect element menu; choosing it shows the element.
            (kdb-web-js "(document.getElementById('email').dispatchEvent(new MouseEvent('contextmenu',
  {bubbles: true, cancelable: true, clientX: 40, clientY: 40})), 'right-clicked')")
            (should (equal (kdb-web-js "document.getElementById('kdb-menu').textContent") "Inspect element"))
            (kdb-web-js "(document.getElementById('kdb-menu').dispatchEvent(new MouseEvent('mousedown',
  {bubbles: true, cancelable: true})), 'chosen')")
            (should (equal (kdb-web-js "document.getElementById('kdb-menu') ? 'open' : 'closed'") "closed"))
            (let ((shown (generate-new-buffer " page")))
              (cl-letf (((symbol-function 'xwidget-webkit-last-session) (lambda () 'xw))
                        ((symbol-function 'xwidget-buffer) (lambda (_) shown)))
                (save-window-excursion
                  (set-window-buffer (selected-window) shown)
                  (when (get-buffer "*kdb-web inspect*") (kill-buffer "*kdb-web inspect*"))
                  (unwind-protect
                      (progn (provide 'xwidget-internal) (kdb-web--watch))
                    (setq features (delq 'xwidget-internal features)))
                  (with-timeout (5 (error "Not inspected"))
                    (while (not (get-buffer "*kdb-web inspect*")) (sit-for 0.05)))
                  (with-current-buffer "*kdb-web inspect*"
                    (should (string-match-p "^Path: html > body > input#email$" (buffer-string))))))
              (kill-buffer shown))
            ;; Shift+right-click is the browser's own menu.
            (should (equal (kdb-web-js "document.getElementById('email').dispatchEvent(new MouseEvent('contextmenu',
  {bubbles: true, cancelable: true, shiftKey: true})) ? 'browser menu' : 'ours'") "browser menu"))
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
            ;; Links and history.
            (kdb-web-click "text=Next page")
            (should (kdb-web-expect-url "/two\\.html\\'"))
            (should (kdb-web-expect "text=Page two"))
            (should (equal (kdb-web-back) home))))
      (delete-process web-test--process)
      (delete-directory dir t))))

;;; web-test.el ends here
