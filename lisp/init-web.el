;;; init-web.el --- Drive a WebKit view from Lisp, Playwright-like -*- lexical-binding: t; -*-

;;; Commentary:

;; Test the sites you work on, from Lisp or an agent (through emacsclient),
;; in an xwidget WebKit view: Playwright's ways without a driver or another
;; browser.  Where Emacs has xwidgets: NEO Emacs on macOS (WKWebView) or built
;; with webview on Linux (WPE), or a GNU Emacs built --with-xwidgets.
;;
;; Elements are found by a number from `kdb-web-snapshot', a CSS selector,
;; or text=Sign in, label=Email, placeholder=Search, role=button[name="Save"].
;; Actions wait until the element is there, visible and enabled; checks
;; (`kdb-web-expect' and the like) wait until true, else signal an error
;; saying what is there, so they serve as ERT steps:
;;
;;   (ert-deftest my-site-signs-in ()
;;     (kdb-web-open "http://localhost:3000/login")
;;     (kdb-web-fill "label=Email" "me@example.com")
;;     (kdb-web-fill "label=Password" "secret")
;;     (kdb-web-click "role=button[name=\"Sign in\"]")
;;     (kdb-web-expect-url "/dashboard")
;;     (kdb-web-expect "text=Welcome")
;;     (should-not (kdb-web-errors)))
;;
;; Console messages, page errors, fetch/XHR requests and dialogs are kept
;; from when a page has loaded (`kdb-web-console', `kdb-web-errors',
;; `kdb-web-network', `kdb-web-dialogs').  Clicks and typing are
;; JavaScript's: a page can tell them from a person's (event.isTrusted).
;; Not here: file uploads, iframes' insides, several tabs, network mocking.
;;
;; By hand: right-clicking a page offers Inspect element (as
;; `kdb-web-inspect') and Copy locator (as `kdb-web-locator': the locator
;; a test would use, onto the kill ring).  Shift+right-click is WebKit's
;; own menu, and a page with its own right-click menu keeps it.

;;; Code:

(require 'json)
(require 'format-spec)
(require 'url-parse)

(declare-function xwidget-webkit-browse-url "xwidget")
(declare-function xwidget-webkit-last-session "xwidget")
(declare-function xwidget-webkit-execute-script "xwidget.c")
(declare-function xwidget-webkit-goto-uri "xwidget.c")
(declare-function xwidget-webkit-goto-history "xwidget.c")
(declare-function xwidget-buffer "xwidget.c")
(declare-function get-buffer-xwidgets "xwidget.c")
(declare-function kill-xwidget "xwidget.c")
(declare-function xwidget-webkit-current-session "xwidget")
(declare-function xwidget-webkit-edit-mode "xwidget")
(defvar xwidget-webkit-edit-mode-map)
(defvar xwidget-webkit-mode-map)
(defvar xwidget-webkit-buffer-name-format)
(declare-function xwidget-webkit-uri "xwidget.c")
(declare-function xwidget-webkit-title "xwidget.c")
(declare-function kdb-claude-show "init-claude-workflow")
(declare-function kdb-claude--session-buffer "init-claude-workflow")
(declare-function kdb-claude--in-session-tab "init-claude-workflow")

(defvar kdb-web-timeout 15
  "Seconds a load, an action's wait for its element, or a check may take.")

;;;; The page

(defvar kdb-web--page nil
  "When non-nil, the WebKit view the commands act on, not the last one.
Bound by `kdb-web-with', and around answering a page's right-click menu.")

(defvar kdb-web--pages)

(defvar kdb-web--owners nil
  "(VIEW . SESSION-ID) for each page a Claude session opened.")

(defun kdb-web--owned (id)
  "The live page Claude session ID opened, or nil."
  (setq kdb-web--owners (seq-filter (lambda (o) (kdb-web--live-p (car o))) kdb-web--owners))
  (car (rassoc id kdb-web--owners)))

(defmacro kdb-web-with (id &rest body)
  "Run BODY on the page Claude session ID opened (with `kdb-web-open').
So sessions each work their own page, not the last one anyone opened."
  (declare (indent 1) (debug t))
  (macroexp-let2 nil id id
    `(let ((kdb-web--page (or (kdb-web--owned ,id)
                              (user-error "Session %s has no page: (kdb-web-open URL %S) first" ,id ,id))))
       ,@body)))

(defun kdb-web--require ()
  "Load xwidget, or say this Emacs has no WebKit."
  (unless (featurep 'xwidget-internal)
    (user-error "This Emacs has no WebKit (xwidgets): NEO Emacs on macOS has it, and on Linux built with webview"))
  (require 'xwidget))

(defun kdb-web--session ()
  "The WebKit view the commands act on: the one `kdb-web-with' names, else
the one in the current buffer, else the last one opened."
  (kdb-web--require)
  (or kdb-web--page
      (and (derived-mode-p 'xwidget-webkit-mode) (xwidget-webkit-current-session))
      (xwidget-webkit-last-session)
      (user-error "No web page open: (kdb-web-open URL) first")))

;;;; Waiting

(defvar kdb-web--held nil
  "Input read while waiting on a page, newest first: given back after.")

(define-error 'kdb-web-stopped "kdb-web: stopped waiting, a key was pressed (try again)" 'user-error)

(defmacro kdb-web--ignore-errors (&rest body)
  "Like `ignore-errors', but a key's stop (`kdb-web-stopped') goes through."
  (declare (indent 0) (debug t))
  `(condition-case err (progn ,@body)
     (kdb-web-stopped (signal (car err) (cdr err)))
     (error nil)))

(defun kdb-web--pause (seconds)
  "Wait up to SECONDS for the page, letting its answers and timers in.
A page's answers come as events (xwidget-event, a special event), so the
wait reads events: `read-event' handles those itself, runs timers (the
watch's) and returns anything else, which is held for after
in `kdb-web--held'.  Not `sit-for': with input waiting it returns at once,
reading nothing and running no timer, so a loop on it spun forever as
soon as a key was pressed during a wait.
A key (not the mouse: a pick waits for a click) stops the wait: the
person at Emacs comes first, and a page that doesn't answer would hold
their keys for the whole timeout.  The key is given back."
  (if noninteractive
      (sleep-for seconds)               ; in batch: process output, no input
    (let ((event (let ((input-method-function nil))
                   (read-event nil nil seconds))))
      (when event
        (push event kdb-web--held)
        (when (or (integerp event) (and (symbolp event) (not (mouse-event-p event))))
          (signal 'kdb-web-stopped nil))))))

(defun kdb-web--poll (seconds interval done)
  "Call DONE every INTERVAL seconds until it returns non-nil; its value,
or nil once SECONDS have gone.  A deadline, not `with-timeout': its timer
could fire inside another call served during the wait, and unwind that
one too, whose emacsclient then never got an answer.  Input read while
waiting is given back after, in order; it's held per wait: one nested in
it (another session's call, served while this one waits) gives back only
its own."
  (let ((deadline (+ (float-time) seconds))
        (kdb-web--held nil)
        value)
    (unwind-protect
        (while (and (not (setq value (funcall done))) (< (float-time) deadline))
          (kdb-web--pause interval))
      (setq unread-command-events (append (nreverse kdb-web--held) unread-command-events)))
    value))

(defun kdb-web--dead-p (xw)
  "Non-nil if page XW's process seems to have died: WebKit empties the
URL then, and the title stays."
  (and (member (ignore-errors (xwidget-webkit-uri xw)) '(nil ""))
       (not (member (ignore-errors (xwidget-webkit-title xw)) '(nil "")))))

(defun kdb-web--timed-out (xw fmt &rest args)
  "Signal that page XW didn't answer: FMT and ARGS, or that it died."
  (if (kdb-web--dead-p xw)
      (error "The page's process died (no URL, no answer): kdb-web-goto its URL again")
    (apply #'error fmt args)))

(defun kdb-web--ascii (script)
  "SCRIPT with each non-ASCII character as a JavaScript \\u escape:
neomacs on Linux silently drops a script with one in it."
  (replace-regexp-in-string
   "[^[:ascii:]]"
   (lambda (c)
     (let ((n (string-to-char c)))
       (if (> n #xFFFF)
           (let ((v (- n #x10000)))
             (format "\\u%04x\\u%04x" (+ #xD800 (ash v -10)) (+ #xDC00 (logand v #x3FF))))
         (format "\\u%04x" n))))
   script t t))

(defun kdb-web--exec (xw script &optional fun)
  "Run SCRIPT in page XW, FUN getting its value: `xwidget-webkit-execute-script'
with SCRIPT made ASCII (`kdb-web--ascii')."
  (xwidget-webkit-execute-script xw (kdb-web--ascii script) fun))

(defun kdb-web-js (expr &optional timeout)
  "Evaluate JavaScript EXPR in the page and return its value.
Waits for it at most TIMEOUT seconds (`kdb-web-timeout').  Strings and
numbers come back as they are; an error it throws is signalled, with its
message.  A confirm or prompt it sets off is accepted (one a person
sets off is said no to, and they're told)."
  (let ((xw (kdb-web--session))
        (timeout (or timeout kdb-web-timeout))
        (box nil))
    (kdb-web--exec
     xw (format "(function () { const k = window.__kdb; if (k) k.driven = true;
  try { return (%s); } catch (e) { return '\\u0001kdb-error ' + ((e && e.message) || e); }
  finally { if (k) k.driven = false; } })()" expr)
     (lambda (value) (setq box (list value))))
    (unless (kdb-web--poll timeout 0.01 (lambda () box))
      (kdb-web--timed-out xw "The page didn't answer within %ss" timeout))
    (let ((value (car box)))
      (if (and (stringp value) (string-prefix-p "\1kdb-error " value))
          (error "Page script: %s" (substring value 11))
        value))))

(defconst kdb-web--instrument-js "
(() => {
  if (window.__kdb) { %s; return 'watching'; }
  const k = window.__kdb = {console: [], errors: [], requests: [], dialogs: [], pending: 0};
  const keep = (list, item) => { list.push(item); if (list.length > 500) list.shift(); };
  const show = x => { try { return typeof x === 'string' ? x : JSON.stringify(x); } catch (e) { return String(x); } };
  for (const level of ['log', 'info', 'warn', 'error', 'debug']) {
    const original = console[level].bind(console);
    console[level] = (...args) => { keep(k.console, level + ': ' + args.map(show).join(' ')); original(...args); };
  }
  addEventListener('error', e => { if (e.message) keep(k.errors, e.message + (e.filename ? ' (' + e.filename + ':' + e.lineno + ')' : '')); }, true);
  addEventListener('unhandledrejection', e => keep(k.errors, 'unhandled rejection: ' + ((e.reason && e.reason.message) || e.reason)));
  const ms = t0 => Math.round(performance.now() - t0) + 'ms';
  if (window.fetch) {
    const original = window.fetch;
    window.fetch = function (input, init) {
      const url = String((input && input.url) || input), method = (init && init.method) || 'GET', t0 = performance.now();
      k.pending++;
      return original.apply(this, arguments).then(
        r => { keep(k.requests, method + ' ' + url + ' ' + r.status + ' ' + ms(t0)); return r; },
        e => { keep(k.requests, method + ' ' + url + ' failed: ' + e + ' ' + ms(t0)); throw e; })
        .finally(() => { k.pending--; });
    };
  }
  const open = XMLHttpRequest.prototype.open, send = XMLHttpRequest.prototype.send;
  XMLHttpRequest.prototype.open = function (method, url) { this.__kdb = method + ' ' + url; return open.apply(this, arguments); };
  XMLHttpRequest.prototype.send = function () {
    const x = this, t0 = performance.now();
    k.pending++;
    x.addEventListener('loadend', () => { k.pending--; keep(k.requests, x.__kdb + ' ' + (x.status || 'failed') + ' ' + ms(t0)); });
    try { return send.apply(this, arguments); } catch (e) { k.pending--; throw e; }
  };
  // A navigation can be called off after beforeunload (a download, a 204,
  // a refusal): leaving then stops counting after a while.
  addEventListener('beforeunload', () => {
    k.leaving = true; clearTimeout(k.leavingTimer);
    k.leavingTimer = setTimeout(() => { k.leaving = false; }, 5000);
  });
  addEventListener('pagehide', () => { k.leaving = true; clearTimeout(k.leavingTimer); });
  // Back to a page from the back/forward cache: here again, its state kept.
  addEventListener('pageshow', () => { k.leaving = false; });
  %s;
  // A dialog a kdb-web command set off is accepted (within a second
  // after, for one set off after an await); one a person set off is said
  // no to, unless they asked to accept the next (C-c y), and Emacs tells
  // them what it asked.
  const answer = (kind, m) => {
    const ours = k.driven || performance.now() < (k.drivenUntil || 0);
    const yes = ours || k.acceptNext;
    if (!ours) { k.acceptNext = false; if (!k.ask) k.ask = 'dialog'; }
    keep(k.dialogs, kind + (kind === 'alert' ? '' : ' (' + (yes ? 'accepted' : 'dismissed') + ')') + ': ' + m);
    return yes;
  };
  window.alert = m => { answer('alert', m); };
  window.confirm = m => answer('confirm', m);
  window.prompt = (m, d) => answer('prompt', m) ? (d || '') : null;
  // No new windows here: a link or window.open for one opens in this page.
  addEventListener('click', e => {
    // getAttribute: an SVG link's href and target aren't strings.
    const a = !e.defaultPrevented && e.target.closest && e.target.closest('a[target][href]');
    if (a && !/^_(self|top|parent)$/i.test(a.getAttribute('target'))) {
      e.preventDefault(); location.assign(new URL(a.getAttribute('href'), document.baseURI).href);
    }
  });
  // This window, not null: sign-in code takes null for a popup blocker.
  window.open = url => { if (url) location.assign(new URL(url, location.href).href); return window; };
  return 'installed';
})"
  "Keep the page's console, errors, fetch/XHR requests and dialogs, once;
each %s is where `kdb-web--menu-js' goes, put in or brought up to date.")

(defconst kdb-web--menu-js "
(() => {
  const V = %d, k = window.__kdb;
  if (window.__kdbMenu && window.__kdbMenu.version === V) return;
  if (window.__kdbMenu) window.__kdbMenu.off();
  let m = null, ac = null;
  const close = ev => {
    // The window itself is the target of blur, resize and some keys: no Node.
    if (!m || (ev && ev.target instanceof Node && m.contains(ev.target))) return;
    m.remove(); m = null; ac.abort();
  };
  // Right-click: our menu, unless shift is held (the browser's own) or the
  // page made its own: this runs after the page's handlers (bubbling, on
  // window), so their preventDefault() is seen.
  const open = e => {
    if (e.shiftKey || e.defaultPrevented || !(e.target instanceof Element)) return;
    e.preventDefault();
    if (m && m.contains(e.target)) return;
    close();
    document.querySelectorAll('[data-kdb-picked]').forEach(x => x.removeAttribute('data-kdb-picked'));
    e.target.setAttribute('data-kdb-picked', '');
    m = document.createElement('div');
    m.id = 'kdb-menu';
    m.style.cssText = 'position: fixed; z-index: 2147483647; left: 0; top: 0; padding: 4px 0; cursor: default;'
      + 'background: #fff; color: #222; font: 13px -apple-system, sans-serif; text-align: left;'
      + 'border: 1px solid #bbb; border-radius: 6px; box-shadow: 0 4px 12px rgba(0, 0, 0, .2)';
    // Back, forward and reload are done here; the rest by Emacs (k.ask).
    const here = {back: () => history.back(), forward: () => history.forward(), reload: () => location.reload()};
    const dark = (document.documentElement.dataset.kdbScheme || '').startsWith('dark');
    const items = [['back', 'Back'], ['forward', 'Forward'], ['reload', 'Reload'], null,
      ...(String(getSelection()) ? [['copy', 'Copy']] : []), ['copy-url', 'Copy page URL'], ['find', 'Find in page\\u2026'], null,
      ['inspect', 'Inspect element'], ['locator', 'Copy locator'], null,
      ['goto', 'Go to\\u2026'], ['dark', dark ? 'Light pages' : 'Dark pages'], ['accept', 'Say yes to its next question'],
      ['pages', 'Open pages\\u2026'], ['close', 'Close page']];
    for (const it of items) {
      const item = document.createElement('div');
      if (!it) { item.style.cssText = 'margin: 4px 0; border-top: 1px solid #ddd'; m.append(item); continue; }
      const [ask, label] = it;
      item.textContent = label;
      item.dataset.kdbAsk = ask;
      item.style.cssText = 'padding: 4px 14px; white-space: nowrap';
      item.onmouseenter = () => { item.style.background = '#e7aa4d'; };
      item.onmouseleave = () => { item.style.background = ''; };
      item.addEventListener('mousedown', ev => {
        ev.preventDefault(); ev.stopPropagation(); close();
        if (here[ask]) here[ask](); else k.ask = ask;
      });
      m.append(item);
    }
    document.documentElement.append(m);
    // Where it was clicked, kept inside the window.
    const r = m.getBoundingClientRect();
    m.style.left = Math.max(0, Math.min(e.clientX, innerWidth - r.width - 4)) + 'px';
    m.style.top = Math.max(0, Math.min(e.clientY, innerHeight - r.height - 4)) + 'px';
    ac = new AbortController();
    setTimeout(() => {
      for (const t of ['mousedown', 'keydown', 'scroll', 'resize', 'blur'])
        addEventListener(t, close, {capture: true, signal: ac.signal});
    });
  };
  addEventListener('contextmenu', open);
  window.__kdbMenu = {version: V, off: () => { close(); removeEventListener('contextmenu', open); }};
})()"
  "The page's right-click menu: back, forward, reload; copy, copy the URL,
find; inspect, copy a locator; go to, dark or light, say yes to the next
question, the open pages, close.  Choosing one Emacs does sets __kdb.ask,
which `kdb-web--watch' picks up.")

(defconst kdb-web--menu-version (logand (sxhash-equal kdb-web--menu-js) #xffffffff)
  "Changes with `kdb-web--menu-js', so open pages take a new one.  32 bits:
JavaScript numbers are exact only to 2^53.")

(defun kdb-web--instrument-script ()
  "JavaScript putting in `kdb-web--instrument-js', with the menu, and the
page in the current mode, dark or light (`kdb-web-dark-mode')."
  (let ((menu (format kdb-web--menu-js kdb-web--menu-version)))
    (format "((%s)(), %s)" (format kdb-web--instrument-js menu menu)
            (kdb-web--dark-script))))

(defun kdb-web--instrument ()
  "Start keeping the page's console, errors, requests and dialogs, once."
  (kdb-web-js (kdb-web--instrument-script)))

(defun kdb-web--page-id ()
  "This document's id, its time origin: loading a page changes it."
  (kdb-web--ignore-errors (kdb-web-js "String(performance.timeOrigin)" 2)))

(defun kdb-web--wait-load (old)
  "Wait until a page other than OLD (a `kdb-web--page-id', or nil) has loaded.
A move within the page (history.pushState, a #hash) keeps its id: if
the page isn't being left, a second on it is taken as that."
  (let ((start (float-time)))
    (unless (kdb-web--poll
             kdb-web-timeout 0.03
             (lambda ()
               (let ((id (kdb-web--page-id))
                     (state (kdb-web--ignore-errors
                              (kdb-web-js "location.href === 'about:blank' ? 'blank'
  : (window.__kdb && window.__kdb.leaving ? 'leaving ' : '') + document.readyState" 2))))
                 (and id (equal state "complete")
                      (or (not (equal id old)) (> (- (float-time) start) 1))))))
      (kdb-web--timed-out (kdb-web--session) "The page didn't load within %ss" kdb-web-timeout)))
  (kdb-web--instrument)
  (kdb-web--name (kdb-web--session)))

(defmacro kdb-web--navigating (&rest body)
  "Run BODY, which leaves the page; wait for the next and return its URL."
  (declare (indent 0) (debug t))
  `(progn (let ((old (kdb-web--page-id))) ,@body (kdb-web--wait-load old))
          (kdb-web-js "location.href")))

(defmacro kdb-web--settling (&rest body)
  "BODY's value, after waiting for any page it set off loading.
As Playwright's actions do; one that loads nothing returns at once."
  (declare (indent 0) (debug t))
  `(let ((old (kdb-web--page-id)))
     (prog1 (progn ,@body)
       (when (kdb-web--poll
              0.25 0.03
              (lambda ()
                (or (not (equal (kdb-web--page-id) old))
                    (equal (kdb-web--ignore-errors (kdb-web-js "window.__kdb && window.__kdb.leaving ? 'yes' : 'no'" 2))
                           "yes"))))
         (kdb-web--wait-load old)))))

(defun kdb-web-wait-idle (&optional timeout)
  "Wait until the page's fetch and XHR requests have been done for half a
second, Playwright's networkidle: for a page that fills itself in after
it loads.  Requests from before it loaded aren't seen.  A page keeping
one open (an event stream, long polling) never settles: wait for what it
shows instead (`kdb-web-wait')."
  (kdb-web--instrument)
  (let ((quiet-since nil)
        (timeout (or timeout kdb-web-timeout)))
    (unless (kdb-web--poll
             timeout 0.05
             (lambda ()
               (setq quiet-since (and (equal (kdb-web-js "String(window.__kdb.pending)" 2) "0")
                                      (or quiet-since (float-time))))
               (and quiet-since (> (- (float-time) quiet-since) 0.5))))
      (error "Requests still going after %ss" timeout)))
  t)

(defvar kdb-web-history nil "URLs given to `kdb-web-open' and `kdb-web-goto'.")

(defvar kdb-web-pace 5
  "Seconds a Claude session leaves between its page loads on one outside site.
Nil or 0 for none.  A site asked for page after page within seconds
answers with a human check, which the person at Emacs then has to do.
Local addresses (localhost, IPs, files) are never paced, nor is what you
open yourself.")

(defvar kdb-web--paced nil
  "(HOST . TIME) for the last page load a session made on each outside site.")

(defun kdb-web--pace (url)
  "Wait until `kdb-web-pace' seconds after a session's last load on URL's site.
A key stops the wait, as it does any other (`kdb-web--pause'): tried
again, only what is left of it is waited."
  (let ((host (url-host (url-generic-parse-url url))))
    (when (and kdb-web-pace (> kdb-web-pace 0) host (not (string-empty-p host))
               (not (string-match-p "\\`\\(localhost\\|\\[?::1\\]?\\|[0-9.]+\\)\\'" host)))
      (let ((last (alist-get host kdb-web--paced nil nil #'equal)))
        (when last
          (kdb-web--poll kdb-web-pace 0.2 (lambda () (>= (- (float-time) last) kdb-web-pace)))))
      (setf (alist-get host kdb-web--paced nil nil #'equal) (float-time)))))

(defun kdb-web--read-url ()
  "A URL from the minibuffer; RET takes the one at point, or the last one.
A bare address is completed: localhost or an IP with http://, else https://."
  (let* ((default (or (thing-at-point 'url t) (car kdb-web-history)))
         (url (string-trim (read-string (format-prompt "URL" default) nil 'kdb-web-history default))))
    (kdb-web--complete-url url)))

(defun kdb-web--complete-url (url)
  "URL with a scheme: http:// for localhost and IPs, else https://."
  (cond ((string-empty-p url) (user-error "No URL"))
        ((string-match-p "\\`\\([a-z][a-z0-9+.-]*://\\|\\(about\\|data\\|file\\|mailto\\|javascript\\):\\)" url) url)
        ((string-match-p "\\`\\(localhost\\|\\[::1\\]\\|[0-9]+\\.[0-9]+\\.[0-9]+\\.[0-9]+\\)\\(:\\|/\\|\\'\\)" url)
         (concat "http://" url))
        (t (concat "https://" url))))

(defun kdb-web--shown (name show value)
  "VALUE, shown in buffer *kdb-web NAME* too if SHOW (from M-x): a string
or a list of them."
  (when show
    (with-current-buffer (get-buffer-create (format "*kdb-web %s*" name))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if (listp value) (if value (string-join value "\n") "(none)") value) "\n"))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer))))
  value)

(defun kdb-web-open (url &optional session show)
  "Open URL in a WebKit view, wait for it, and return its buffer's name.
From Lisp you stay where you are, and it waits for the page; with
SESSION, a Claude session's id, it shows beside that session and is
that session's page (see `kdb-web-with'): opened again, it goes to URL
there rather than opening another.  With
SHOW, as from M-x, it shows here and doesn't wait.  Right-clicking in
the page offers Inspect element and Copy locator (shift+right-click, or
a page's own right-click menu, comes first)."
  (interactive (list (kdb-web--read-url) nil t))
  (kdb-web--require)
  (let ((own (and session (kdb-web--owned session))))
    (if own                             ; a session keeps one page
        (let ((kdb-web--page own))
          (kdb-claude-show session (xwidget-buffer own))
          (kdb-web-goto url))
      (setq url (kdb-web--complete-url url))
      (when session (kdb-web--pace url))
      (save-window-excursion (xwidget-webkit-browse-url url t))
      (setq own (xwidget-webkit-last-session))
      (when session (push (cons own session) kdb-web--owners))
      (kdb-web--watch-start)
      (let ((kdb-web--page own))
        (if show
            (pop-to-buffer-same-window (xwidget-buffer own)) ; it loads as you watch
          (when session
            (condition-case err (kdb-claude-show session (xwidget-buffer own))
              (error (let ((kill-buffer-query-functions nil)) (kill-buffer (xwidget-buffer own)))
                     (signal (car err) (cdr err)))))
          (kdb-web--wait-load nil))))
    (buffer-name (xwidget-buffer own))))

(defun kdb-web-goto (url)
  "Go to URL in the open page, wait for it, and return where it ended up."
  (interactive (list (kdb-web--read-url)))
  (setq url (kdb-web--complete-url url))
  ;; A session's load (`kdb-web-with'), not yours: M-x, g, or the page's menu.
  (when (and kdb-web--page (not (called-interactively-p 'any))) (kdb-web--pace url))
  (kdb-web--navigating (xwidget-webkit-goto-uri (kdb-web--session) url)))

(defun kdb-web-back ()
  "Go back a page, wait for it, and return where it is."
  (interactive)
  (kdb-web--navigating
    (if (fboundp 'xwidget-webkit-goto-history)
        (xwidget-webkit-goto-history (kdb-web--session) -1)
      (kdb-web-js "history.back()"))))    ; neomacs on Linux lacks it

(defun kdb-web-reload ()
  "Reload the page and wait for it."
  (interactive)
  (kdb-web--navigating (kdb-web-js "(location.reload(), 'reloading')")))

(defun kdb-web-forward ()
  "Go forward a page, wait for it, and return where it is."
  (interactive)
  (kdb-web--navigating (kdb-web-js "(history.forward(), 'going')")))

(defun kdb-web-close ()
  "Close the page, without asking."
  (interactive)
  (let ((kill-buffer-query-functions nil))
    (kill-buffer (xwidget-buffer (kdb-web--session)))))

(defun kdb-web--kill-buffer-xwidgets ()
  "As a page's buffer is killed, close its session's split, then the page.
The split is the window beside the session that `kdb-claude-show' made,
closed while it shows this page.  Killing the xwidgets ends their web
processes: GNU Emacs does this in `kill-buffer' (kill_buffer_xwidgets);
neomacs doesn't yet, so a closed page's WebKit process kept running."
  (when (fboundp 'get-buffer-xwidgets)
    (let* ((page (current-buffer))
           (xws (get-buffer-xwidgets page))
           (id (seq-some (lambda (xw) (cdr (assq xw kdb-web--owners))) xws)))
      (when (and id (kdb-claude--session-buffer id))
        (kdb-claude--in-session-tab
         id (lambda (_)
              (dolist (w (get-buffer-window-list page nil))
                (when (equal (window-parameter w 'kdb-claude-session) id)
                  (ignore-errors (delete-window w)))))
         t))
      (mapc #'kill-xwidget xws))))

(defun kdb-web-pages ()
  "The open pages, a line each: buffer, URL, and the session that opened it.
From M-x, choose one to show."
  (interactive)
  (require 'xwidget)
  (let* ((pages (seq-filter #'kdb-web--live-p
                            (seq-uniq (append (mapcar #'car kdb-web--owners) (kdb-web--watched)))))
         (lines (mapcar (lambda (xw)
                          (format "%s  %s%s" (buffer-name (xwidget-buffer xw)) (xwidget-webkit-uri xw)
                                  (if-let* ((id (cdr (assq xw kdb-web--owners)))) (format "  (session %s)" id) "")))
                        pages)))
    (if (not (called-interactively-p 'any))
        (if lines (string-join lines "\n") "(none)")
      (unless pages (user-error "No web page open"))
      (let ((line (completing-read "Page: " lines nil t)))
        (pop-to-buffer (xwidget-buffer (nth (seq-position lines line) pages)))))))

(defun kdb-web-copy-url ()
  "Copy the page's URL and return it."
  (interactive)
  (let ((url (kdb-web-js "location.href")))
    (kill-new url)
    (when (called-interactively-p 'any) (message "Copied %s" url))
    url))

(defun kdb-web-copy ()
  "Copy the text selected in the page and return it."
  (interactive)
  (let ((text (kdb-web-js "String(window.getSelection())")))
    (if (string-empty-p text)
        (when (called-interactively-p 'any) (message "Nothing selected in the page"))
      (kill-new text)
      (when (called-interactively-p 'any) (message "Copied %d characters" (length text))))
    text))

(defvar kdb-web--find-last nil "The last text `kdb-web-find' looked for.")

(defun kdb-web-find (text &optional backward)
  "Find TEXT in the page, after the last match (with BACKWARD, before it),
select it and scroll to it.  Non-nil if found.  From M-x, RET again
finds the next; with C-u, the one before."
  (interactive (list (read-string (format-prompt "Find in page" kdb-web--find-last)
                                  nil nil kdb-web--find-last)
                     current-prefix-arg))
  (setq kdb-web--find-last text)
  (let ((found (eq t (kdb-web-js (format "window.find(%s, false, %s, true)"
                                         (json-encode text) (if backward "true" "false"))))))
    (when (and (called-interactively-p 'any) (not found)) (message "Not found: %s" text))
    found))

(defun kdb-web-blur ()
  "Leave the field being typed in: keys stop going into it."
  (interactive)
  (kdb-web-js "(document.activeElement && document.activeElement.blur && document.activeElement.blur(), 'ok')"))

(defun kdb-web-accept-next-dialog ()
  "Say yes to the page's next confirm or prompt (a person's are said no to).
Then do again what asked it."
  (interactive)
  (kdb-web-js "(window.__kdb ? (window.__kdb.acceptNext = true, 'ok') : 'not set up')")
  (when (called-interactively-p 'any) (message "The page's next question gets a yes: do it again")))

;;;; Reading it

(defconst kdb-web--find-js "
const shown = e => { const r = e.getBoundingClientRect(), s = getComputedStyle(e);
  return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; };
const plain = s => (s || '').replace(/\\s+/g, ' ').trim();
const words = s => plain(s).toLowerCase();
const roleOf = e => e.getAttribute('role') || ({A: e.hasAttribute('href') ? 'link' : '', BUTTON: 'button',
  SELECT: 'combobox', TEXTAREA: 'textbox', H1: 'heading', H2: 'heading', H3: 'heading', H4: 'heading',
  IMG: 'img', LI: 'listitem', NAV: 'navigation', MAIN: 'main', FORM: 'form', DIALOG: 'dialog'})[e.tagName]
  || (e.tagName === 'INPUT' ? ({checkbox: 'checkbox', radio: 'radio', submit: 'button', button: 'button',
       reset: 'button', range: 'slider', search: 'searchbox'})[e.type] || 'textbox' : '');
const nameText = e => plain(e.getAttribute('aria-label') || (e.labels && e.labels[0] && e.labels[0].innerText)
  || e.innerText || e.alt || e.title || (/^(submit|button|reset)$/.test(e.type) ? e.value : '') || e.placeholder);
const nameOf = e => nameText(e).toLowerCase();
const isField = e => /^(INPUT|TEXTAREA|SELECT)$/.test(e.tagName) || e.isContentEditable;
const click = e => e.click ? e.click() : e.dispatchEvent(new MouseEvent('click', {bubbles: true, cancelable: true, view: window}));
const changed = e => { e.dispatchEvent(new Event('input', {bubbles: true})); e.dispatchEvent(new Event('change', {bubbles: true})); };
const labelText = e => plain(e.getAttribute('aria-label')
  || (e.labels && [...e.labels].map(l => l.innerText).join(' ')) || e.placeholder || e.title);
const find = loc => {
  if (typeof loc === 'number') return document.querySelector('[data-kdb-ref=\"' + loc + '\"]');
  const m = /^(text|label|placeholder|role)=([\\s\\S]*)$/.exec(loc);
  if (!m) return document.querySelector(loc);
  const how = m[1], want = words(m[2].replace(/^\"(.*)\"$/, '$1'));
  const all = [...document.querySelectorAll('body *')].filter(shown);
  if (how === 'label' || how === 'placeholder') {
    const fields = all.filter(isField);
    const has = e => how === 'placeholder' ? words(e.placeholder) : labelText(e).toLowerCase();
    return fields.find(e => has(e) === want) || fields.find(e => has(e).includes(want));
  }
  if (how === 'role') {
    const r = /^([a-z]+)(?:\\[name=\"?([^\"\\]]*)\"?\\])?$/.exec(want);
    if (!r) return null;
    const match = all.filter(e => roleOf(e) === r[1]);
    return r[2] === undefined ? match[0]
      : match.find(e => nameOf(e) === words(r[2])) || match.find(e => nameOf(e).includes(words(r[2])));
  }
  // text=: the innermost element saying it, exactly if one does.
  const says = all.filter(e => words(e.innerText).includes(want));
  const inner = says.filter(e => !says.some(o => o !== e && e.contains(o)));
  return inner.find(e => words(e.innerText) === want) || inner[0];
};"
  "find(LOC): the element a snapshot number, CSS selector or text=, label=,
placeholder=, role= locator names.")

(defconst kdb-web--snapshot-js "
(() => { %s
  const label = e => plain(e.getAttribute('aria-label') || (e.labels && e.labels[0] && e.labels[0].innerText)
    || e.innerText || e.placeholder || e.title || e.alt || e.name || (e.tagName === 'INPUT' ? '' : e.value)).slice(0, 80);
  document.querySelectorAll('[data-kdb-ref]').forEach(e => e.removeAttribute('data-kdb-ref'));
  const out = ['Title: ' + document.title, 'URL: ' + location.href, ''];
  let n = 0;
  for (const e of document.querySelectorAll(
      'h1,h2,h3,a[href],button,input:not([type=hidden]),select,textarea,summary,iframe,'
      + '[role=button],[role=link],[role=checkbox],[role=tab],[role=menuitem],[contenteditable=true]')) {
    if (!shown(e)) continue;
    if (/^H[1-3]$/.test(e.tagName)) { out.push('  '.repeat(+e.tagName[1] - 1) + '# ' + label(e)); continue; }
    if (e.tagName === 'IFRAME') { out.push('(frame ' + (e.src || 'inline') + ': its insides not listed)'); continue; }
    if (n >= 300) { out.push('... more not listed'); break; }
    e.setAttribute('data-kdb-ref', ++n);
    const kind = e.tagName === 'A' ? 'link' : e.tagName === 'INPUT' ? 'input:' + (e.type || 'text')
      : (e.getAttribute('role') || e.tagName.toLowerCase());
    let line = '[' + n + '] ' + kind + ' \"' + label(e) + '\"';
    if (e.tagName === 'A') line += ' -> ' + e.getAttribute('href');
    else if (e.tagName === 'SELECT') line += ' = \"' + plain(e.selectedOptions[0] && e.selectedOptions[0].text) + '\"';
    else if ('value' in e && e.value && !/^(BUTTON|LI)$/.test(e.tagName) && !/^(password|checkbox|radio|submit|button)$/.test(e.type))
      line += ' = \"' + String(e.value).slice(0, 40) + '\"';
    const states = [];
    if (e.disabled || e.getAttribute('aria-disabled') === 'true') states.push('disabled');
    if (e.checked || e.getAttribute('aria-checked') === 'true') states.push('checked');
    if (e.required) states.push('required');
    if (e.getAttribute('aria-expanded')) states.push(e.getAttribute('aria-expanded') === 'true' ? 'expanded' : 'collapsed');
    if (document.activeElement === e) states.push('focused');
    if (states.length) line += ' (' + states.join(', ') + ')';
    out.push(line);
  }
  return out.join('\\n');
})()"
  "The page as an outline: headings, and the links, buttons and fields
numbered.  %s is where `kdb-web--find-js' goes.")

(defun kdb-web-snapshot ()
  "The page as text: title, URL, headings, and each link, button and field
numbered, with its state (disabled, checked, value...), for the actions.
From M-x, in a buffer."
  (interactive)
  (kdb-web--shown "snapshot" (called-interactively-p 'any) (kdb-web-js (format kdb-web--snapshot-js kdb-web--find-js))))

;;;; Finding and acting on elements

(defconst kdb-web--locator-js "
const locate = e => {
  const ok = s => s && s.length <= 60 && !/[\"\\]]/.test(s);
  const q = s => '\"' + s.replace(/[\"\\\\]/g, '\\\\$&') + '\"';
  const unique = id => document.querySelectorAll('#' + CSS.escape(id)).length === 1;
  const tries = [];
  for (const a of ['data-testid', 'data-test-id', 'data-test', 'data-cy'])
    if (e.hasAttribute(a)) tries.push('[' + a + '=' + q(e.getAttribute(a)) + ']');
  if (isField(e)) {
    // label= only for a label of its own, not the placeholder label= also matches.
    const own = plain(e.getAttribute('aria-label') || (e.labels && [...e.labels].map(l => l.innerText).join(' ')));
    if (ok(own)) tries.push('label=' + own);
    if (ok(plain(e.placeholder))) tries.push('placeholder=' + plain(e.placeholder));
  }
  const role = roleOf(e), name = nameText(e);
  if (role && ok(name)) tries.push('role=' + role + '[name=\"' + name + '\"]');
  if (!isField(e) && ok(plain(e.innerText))) tries.push('text=' + plain(e.innerText));
  if (e.id && unique(e.id)) tries.push('#' + CSS.escape(e.id));
  const hit = tries.find(t => { try { return find(t) === e; } catch (x) { return false; } });
  if (hit) return hit;
  // Else a CSS path by position, from the nearest unique id or from body.
  const steps = [];
  for (let x = e; x && x.nodeType === 1; x = x.parentElement) {
    if (x.id && unique(x.id)) { steps.unshift('#' + CSS.escape(x.id)); break; }
    if (x === document.body || !x.parentElement) { steps.unshift(x.tagName.toLowerCase()); break; }
    const same = [...x.parentElement.children].filter(c => c.tagName === x.tagName);
    steps.unshift(x.tagName.toLowerCase() + (same.length > 1 ? ':nth-of-type(' + (same.indexOf(x) + 1) + ')' : ''));
  }
  return steps.join(' > ');
};"
  "locate(E): the plainest locator that finds element E, as a test would
write it: a test id, label=, placeholder=, role=, text=, #id, else a CSS
path.  Needs `kdb-web--find-js' before it.")

(defun kdb-web--describe (loc)
  "LOC as a message names it."
  (if (numberp loc) (format "[%d]" loc) loc))

(defun kdb-web--act (loc action &optional args usable)
  "Run JavaScript function ACTION on the element LOC, with ARGS after it.
Waits until the element is there and visible (and with USABLE, enabled)
for `kdb-web-timeout' seconds, as do ACTION's own results that start with
!, which say what it's still waiting for.  Returns ACTION's result.
A USABLE action's dialogs are its own for a second after (one set off
after an await)."
  (let ((script (format "(() => { %s
  const usable = %s, e = find(%s); if (!e) return '!not there'; if (!shown(e)) return '!not visible';
  if (usable && (e.disabled || e.getAttribute('aria-disabled') === 'true')) return '!disabled';
  const r = e.getBoundingClientRect(), mark = document.createElement('div');
  mark.style.cssText = 'position:fixed;pointer-events:none;z-index:2147483647;border:2px solid #e8a33d;border-radius:3px;'
    + 'left:' + (r.left - 3) + 'px;top:' + (r.top - 3) + 'px;width:' + (r.width + 2) + 'px;height:' + (r.height + 2) + 'px';
  document.documentElement.appendChild(mark); setTimeout(() => mark.remove(), 800);
  if (usable && window.__kdb) window.__kdb.drivenUntil = performance.now() + 1000;
  return (%s)(e%s); })()"
                        kdb-web--find-js (if usable "true" "false") (json-encode loc) action
                        (mapconcat (lambda (a) (concat ", " (json-encode a))) args "")))
        result)
    (car (or (kdb-web--poll kdb-web-timeout 0.1
                            (lambda ()
                              (setq result (kdb-web-js script 5))
                              (unless (and (stringp result) (string-prefix-p "!" result)) (list result))))
             (error "%s: %s after %ss" (kdb-web--describe loc) (substring result 1) kdb-web-timeout)))))

(defconst kdb-web--press-js "
(e, keys) => {
  const t = e || document.activeElement || document.body;
  if (t.focus) t.focus();
  const mods = keys.split('+'), key = mods.pop();
  const opts = {key, bubbles: true, cancelable: true, ctrlKey: mods.includes('Control'),
                shiftKey: mods.includes('Shift'), altKey: mods.includes('Alt'), metaKey: mods.includes('Meta')};
  const go = t.dispatchEvent(new KeyboardEvent('keydown', opts));
  if (go && key.length === 1) t.dispatchEvent(new KeyboardEvent('keypress', opts));
  // A browser's own response to a key isn't run for scripted ones: do it.
  if (go && key === 'Enter' && t.form && /^(INPUT)$/.test(t.tagName)) {
    if (t.form.requestSubmit) t.form.requestSubmit(); else t.form.submit();
  } else if (go && key === 'Enter' && /^(A|BUTTON)$/.test(t.tagName)) t.click();
  else if (go && key === 'Tab') {
    const all = [...document.querySelectorAll('a[href],button,input,select,textarea,[tabindex]')]
      .filter(x => !x.disabled && x.tabIndex >= 0 && x.getClientRects().length);
    const next = all[(all.indexOf(t) + (opts.shiftKey ? -1 : 1) + all.length) % all.length];
    if (next) next.focus();
  }
  t.dispatchEvent(new KeyboardEvent('keyup', opts));
  return 'pressed';
}"
  "Press KEYS (Enter, Tab, Escape, a letter, Control+a...) on an element.")

(defun kdb-web-click (loc)
  "Click the element LOC, once it's there, visible and enabled.
The full sequence: pointer and mouse down and up, then click.  If that
loads a page, wait for it; else return at once."
  (kdb-web--settling
    (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  for (const t of ['pointerdown', 'mousedown', 'pointerup', 'mouseup'])
    e.dispatchEvent(new MouseEvent(t, {bubbles: true, cancelable: true, view: window}));
  if (e.focus) e.focus();
  click(e);
  return 'clicked'; }" nil t)))

(defun kdb-web-dblclick (loc)
  "Double-click the element LOC."
  (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  click(e); click(e);
  e.dispatchEvent(new MouseEvent('dblclick', {bubbles: true, cancelable: true, view: window}));
  return 'double-clicked'; }" nil t))

(defun kdb-web-hover (loc)
  "Move the pointer onto the element LOC (menus, tooltips)."
  (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  for (const t of ['pointerover', 'pointerenter', 'mouseover', 'mouseenter', 'pointermove', 'mousemove'])
    e.dispatchEvent(new MouseEvent(t, {bubbles: !/enter/.test(t), view: window}));
  return 'hovering'; }"))

(defun kdb-web-fill (loc text)
  "Replace the value of the field LOC with TEXT, at once.
Set the way frameworks such as React notice, with input and change events.
For one keystroke at a time (autocomplete), `kdb-web-type'."
  (kdb-web--act loc "(e, v) => {
  if (!/^(INPUT|TEXTAREA|SELECT)$/.test(e.tagName) && !e.isContentEditable) return '!not a field';
  e.focus();
  if (e.isContentEditable) e.textContent = v;
  else {
    const d = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(e), 'value');
    if (d && d.set) d.set.call(e, v); else e.value = v;
  }
  changed(e);
  return 'filled'; }" (list text) t))

(defun kdb-web-type (loc text)
  "Type TEXT into the field LOC a key at a time, after what's there:
keydown, keypress, input and keyup for each, as a person typing makes."
  (kdb-web--act loc "(e, v) => {
  e.focus();
  const d = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(e), 'value');
  for (const key of v) {
    const opts = {key, bubbles: true, cancelable: true};
    e.dispatchEvent(new KeyboardEvent('keydown', opts));
    e.dispatchEvent(new KeyboardEvent('keypress', opts));
    if (e.isContentEditable) e.textContent += key;
    else if (d && d.set) d.set.call(e, e.value + key); else e.value += key;
    e.dispatchEvent(new InputEvent('input', {bubbles: true, data: key, inputType: 'insertText'}));
    e.dispatchEvent(new KeyboardEvent('keyup', opts));
  }
  e.dispatchEvent(new Event('change', {bubbles: true}));
  return 'typed'; }" (list text) t))

(defun kdb-web-press (keys &optional loc)
  "Press KEYS on the element LOC, or on the one with focus.
KEYS is a key name (Enter, Tab, Escape, ArrowDown, a letter) with any of
Control+, Shift+, Alt+, Meta+ before it.  Enter submits a field's form,
or follows a link or button; Tab moves focus, as a browser does."
  (kdb-web--settling
    (if loc
        (kdb-web--act loc kdb-web--press-js (list keys))
      (kdb-web-js (format "(%s)(null, %s)" kdb-web--press-js (json-encode keys))))))

(defun kdb-web-select (loc option)
  "Choose OPTION, by its value or its text, in the select LOC."
  (kdb-web--act loc "(e, o) => {
  if (e.tagName !== 'SELECT') return '!not a select';
  const want = o.trim().toLowerCase();
  const opt = [...e.options].find(x => x.value === o || x.text.trim().toLowerCase() === want);
  if (!opt) return 'no option ' + o + ' (there are: ' + [...e.options].map(x => x.text.trim()).join(', ') + ')';
  e.value = opt.value;
  changed(e);
  return 'selected ' + opt.text.trim(); }" (list option) t))

(defun kdb-web--check (loc on)
  "Make the checkbox or radio LOC checked if ON, else not, by clicking it."
  (kdb-web--act loc "(e, on) => {
  const box = /^(checkbox|radio)$/.test(e.type) ? e : e.querySelector('input[type=checkbox],input[type=radio]') || e;
  const checked = () => box.checked !== undefined ? box.checked : box.getAttribute('aria-checked') === 'true';
  if (checked() !== on) box.click();
  return checked() === on ? (on ? 'checked' : 'unchecked') : '!still ' + (on ? 'unchecked' : 'checked'); }"
                (list (if on t :json-false)) t))

(defun kdb-web-check (loc)
  "Make the checkbox or radio button LOC checked."
  (kdb-web--check loc t))

(defun kdb-web-uncheck (loc)
  "Make the checkbox LOC unchecked."
  (kdb-web--check loc nil))

(defun kdb-web-submit (loc)
  "Submit the form of the field or button LOC; if a page loads, wait for it."
  (kdb-web--settling
    (kdb-web--act loc "e => {
  const f = e.form || e.closest('form'); if (!f) return 'no form';
  if (f.requestSubmit) f.requestSubmit(); else f.submit(); return 'submitted'; }")))

(defun kdb-web-text (&optional loc)
  "The visible text of the page, or of the element LOC."
  (if loc
      (kdb-web--act loc "e => e.innerText || e.value || ''")
    (kdb-web-js "document.body.innerText")))

;;;; Inspecting

(defconst kdb-web--inspect-js "
e => {
  const r = e.getBoundingClientRect(), s = getComputedStyle(e), path = [];
  for (let x = e; x && x.nodeType === 1 && path.length < 8; x = x.parentElement)
    path.unshift(x.tagName.toLowerCase() + (x.id ? '#' + x.id : '')
                 + (x.classList.length ? '.' + [...x.classList].slice(0, 3).join('.') : ''));
  const attrs = [...e.attributes].filter(a => !a.name.startsWith('data-kdb'))
    .map(a => a.name + '=\"' + a.value.slice(0, 100) + '\"');
  const styles = ['display', 'position', 'box-sizing', 'width', 'height', 'margin', 'padding', 'border',
    'color', 'background-color', 'font', 'line-height', 'z-index', 'opacity', 'visibility', 'overflow',
    'flex', 'grid-template-columns', 'transform'].map(p => p + ': ' + s.getPropertyValue(p));
  const html = e.outerHTML.replace(/ data-kdb-[a-z]+(=\"[^\"]*\")?/g, '');
  return ['Path: ' + path.join(' > '),
          'Locator: ' + locate(e),
          'Box: ' + Math.round(r.x) + ',' + Math.round(r.y) + '  ' + Math.round(r.width) + 'x' + Math.round(r.height)
            + (r.width && r.height ? '' : ' (not shown)'),
          'Attributes: ' + (attrs.join(' ') || 'none'),
          'Text: ' + plain(e.innerText).slice(0, 200),
          'Styles:', ...styles.map(x => '  ' + x),
          'HTML:', html.length > 3000 ? html.slice(0, 3000) + '\\n... (' + html.length + ' characters)' : html].join('\\n');
}"
  "Describe an element: where it is in the page, a locator for it, its box,
attributes, text, computed styles and HTML.  Needs `kdb-web--find-js' and
`kdb-web--locator-js'.")

(defconst kdb-web--pick-js "
(() => {
  if (window.__kdbPickCancel) window.__kdbPickCancel();
  document.querySelectorAll('[data-kdb-picked]').forEach(e => e.removeAttribute('data-kdb-picked'));
  window.__kdbPicked = false;
  // A made stylesheet, not a <style>: a site's policy may block those.
  const style = new CSSStyleSheet();
  style.replaceSync('[data-kdb-hover] { outline: 2px solid #e7aa4d !important; outline-offset: 1px; }');
  document.adoptedStyleSheets = [...document.adoptedStyleSheets, style];
  const unhover = () => document.querySelectorAll('[data-kdb-hover]').forEach(x => x.removeAttribute('data-kdb-hover'));
  const over = e => { unhover(); e.target.setAttribute('data-kdb-hover', ''); };
  const stop = e => { e.preventDefault(); e.stopPropagation(); };
  const quiet = ['mousedown', 'mouseup', 'pointerdown', 'pointerup'];
  const pick = e => { stop(e); window.__kdbPickCancel(); e.target.setAttribute('data-kdb-picked', ''); window.__kdbPicked = true; };
  window.__kdbPickCancel = () => {
    document.removeEventListener('mouseover', over, true);
    document.removeEventListener('click', pick, true);
    for (const t of quiet) document.removeEventListener(t, stop, true);
    unhover(); document.adoptedStyleSheets = document.adoptedStyleSheets.filter(x => x !== style);
    window.__kdbPickCancel = null;
  };
  document.addEventListener('mouseover', over, true);
  for (const t of quiet) document.addEventListener(t, stop, true);
  document.addEventListener('click', pick, true);
  return 'picking';
})()"
  "Outline what the pointer is over; the next click picks it, doing nothing else.")

(defun kdb-web--pick ()
  "Let the next click in the page choose an element; its locator."
  (kdb-web-js kdb-web--pick-js)
  (message "Click an element in the page (C-g to stop)")
  (let ((picked nil))
    (unwind-protect
        (unless (setq picked (kdb-web--poll 120 0.1 (lambda () (equal (kdb-web-js "window.__kdbPicked ? 'yes' : 'no'" 2) "yes"))))
          (user-error "Nothing picked"))
      (unless picked
        (ignore-errors (kdb-web-js "(window.__kdbPickCancel && window.__kdbPickCancel(), 'stopped')" 2)))))
  (message nil)
  "[data-kdb-picked]")

(defun kdb-web-inspect (&optional loc)
  "Inspect the element LOC: where it is in the page, its size and place,
attributes, text, computed styles and HTML.  Hidden elements too.
Without LOC, pick it: hovered elements are outlined, and the next click
picks one (only that).  From M-x, empty input picks; shown in a buffer."
  (interactive (list (let ((s (string-trim (read-string "Inspect (number, selector, text=...; RET to click one): "))))
                       (cond ((string-empty-p s) nil)
                             ((string-match-p "\\`[0-9]+\\'" s) (string-to-number s))
                             (t s)))))
  (kdb-web--shown "inspect" (called-interactively-p 'any)
                  (kdb-web--on-element (or loc (kdb-web--pick)) kdb-web--inspect-js)))

(defun kdb-web-locator (loc)
  "A locator for the element LOC as a test would write it, one that keeps
working: a test id, label=, placeholder=, role=...[name=...], text=, #id,
else a CSS path.  For a snapshot number, say, or what was right-clicked."
  (kdb-web--on-element loc "locate"))

(defun kdb-web--on-element (loc fn)
  "Call JavaScript function FN on the element LOC, shown or not, and return
what it gives.  The mark a pick or right-click left (data-kdb-picked) is
taken off after."
  (let ((value (kdb-web-js (format "(() => { %s %s const e = find(%s); return e ? (%s)(e) : '!not there'; })()"
                                   kdb-web--find-js kdb-web--locator-js (json-encode loc) fn))))
    (when (equal loc "[data-kdb-picked]")
      (kdb-web-js "(document.querySelectorAll('[data-kdb-picked]').forEach(e => e.removeAttribute('data-kdb-picked')), 'ok')"))
    (when (equal value "!not there") (user-error "%s isn't there" (kdb-web--describe loc)))
    value))

;;;; Pages set up as they load, and their right-click menu

(defvar kdb-web--pages nil
  "WebKit views seen loading a page: those `kdb-web--watch' asks.")

(defun kdb-web--live-p (xw)
  "Non-nil if WebKit view XW's buffer is still there."
  (ignore-errors (buffer-live-p (xwidget-buffer xw))))

(defun kdb-web--on-load (xw type &rest _)
  "Set up the page WebKit view XW has loaded (TYPE load-changed, finished).
After `xwidget-webkit-callback', so for every view, shown or not, opened
from here or not: its console and requests are kept, and right-clicking
it gives our menu, without waiting for a kdb-web command or the watch.
\(Setting up as the load commits is no earlier: WKWebView runs the
page's own scripts first.)"
  (when (and (eq type 'load-changed)
             (equal (nth 3 last-input-event) "load-finished")
             (kdb-web--live-p xw))
    (unless (memq xw kdb-web--pages) (push xw kdb-web--pages))
    (kdb-web--exec
     xw (format "location.href === 'about:blank' ? 'blank' : %s" (kdb-web--instrument-script)))
    (kdb-web--watch-start)))

(with-eval-after-load 'xwidget
  (advice-add 'xwidget-webkit-callback :after #'kdb-web--on-load))

;;;; Pages as buffers: their keys

(defun kdb-web-yank ()
  "Paste the last kill into the page's focused field."
  (interactive)
  (kdb-web-js (format "document.execCommand('insertText', false, %s)"
                      (json-encode (current-kill 0)))))

(defun kdb-web-browse-url (url &rest _)
  "Show URL in a page here (a `browse-url' handler)."
  (kdb-web-open url nil t))

(defvar-keymap kdb-web-page-map
  :doc "A page's commands, on C-c in its buffer."
  "g" #'kdb-web-goto
  "r" #'kdb-web-reload
  "b" #'kdb-web-back
  "f" #'kdb-web-forward
  "w" #'kdb-web-copy-url
  "s" #'kdb-web-find
  "i" #'kdb-web-inspect
  "d" #'kdb-web-dark-mode
  "y" #'kdb-web-accept-next-dialog
  "p" #'kdb-web-pages
  "k" #'kdb-web-close)

(with-eval-after-load 'xwidget
  (setq xwidget-webkit-buffer-name-format "*web: %T*")
  (keymap-set xwidget-webkit-mode-map "C-c" kdb-web-page-map)
  (keymap-set xwidget-webkit-mode-map "M-w" #'kdb-web-copy)
  (keymap-set xwidget-webkit-mode-map "<escape>" #'kdb-web-blur)
  ;; Closing a page doesn't ask (through emacsclient the question held up Emacs).
  (advice-add 'xwidget-kill-buffer-query-function :before-until
              (lambda () (derived-mode-p 'xwidget-webkit-mode))
              '((name . kdb-web-close-without-asking)))
  (add-hook 'kill-buffer-hook #'kdb-web--kill-buffer-xwidgets)
  ;; neomacs on Linux gives a clicked page its keys itself, and Emacs gets
  ;; them too: in `xwidget-webkit-mode' letters are commands (r reloads,
  ;; g asks a URL), and edit mode's way of passing them on isn't there.
  (unless (fboundp 'xwidget-perform-lispy-event)
    (defalias 'xwidget-perform-lispy-event #'ignore))
  (when (and (featurep 'neomacs) (eq system-type 'gnu/linux))
    (keymap-set xwidget-webkit-edit-mode-map "C-y" #'kdb-web-yank)
    (add-hook 'xwidget-webkit-mode-hook #'xwidget-webkit-edit-mode)))

(defconst kdb-web--watch-js
  "(function () { return (!window.__kdb ? (document.readyState !== 'loading' && location.href !== 'about:blank' ? 'install' : 'wait')
  : window.__kdb.ask ? (a => (window.__kdb.ask = null, a))(window.__kdb.ask)
  : (e => e && (e.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(e.tagName)) ? 'typing' : 'ok')(document.activeElement)); })()"
  "What the watch asks a page: was its menu used (inspect, locator) or did
it ask a question (dialog); is it still to be set up: a page from before
this file was loaded, or one still loading, set up (dark, say) once its
HTML is in, not its images; else is a field focused (typing) or not (ok).")

(defvar kdb-web--watch-timer nil
  "Ten times a second while a page is open: `kdb-web--watch'.")

(defvar kdb-web--answering nil
  "Non-nil while a menu's choice is being answered: the watch waits.")

(defun kdb-web--watched ()
  "The open pages to ask: those seen loading, and the last one opened."
  (setq kdb-web--pages (seq-filter #'kdb-web--live-p kdb-web--pages))
  (let ((last (and (featurep 'xwidget-internal) (ignore-errors (xwidget-webkit-last-session)))))
    (if (and last (kdb-web--live-p last) (not (memq last kdb-web--pages)))
        (cons last kdb-web--pages)
      kdb-web--pages)))

(defvar kdb-web--asked (make-hash-table :test #'eq :weakness 'key)
  "Page -> when the watch asked it, until it answers.")

(defun kdb-web--watch ()
  "Ask each page showing whether its right-click menu was used.
A page can't call Emacs: Emacs asks it, without waiting for the answer.
A page isn't asked again until it has answered, or 2s have gone (a
stalled page would pile up questions).  Stops once no page is left."
  (let ((pages (kdb-web--watched)))
    (cond ((null pages)
           (when (timerp kdb-web--watch-timer) (cancel-timer kdb-web--watch-timer))
           (setq kdb-web--watch-timer nil))
          (kdb-web--answering nil)
          (t (dolist (xw pages)
               (when (and (get-buffer-window (xwidget-buffer xw) t)
                          (< (gethash xw kdb-web--asked 0) (- (float-time) 2)))
                 (puthash xw (float-time) kdb-web--asked)
                 (kdb-web--exec
                  xw kdb-web--watch-js
                  (lambda (answer) (kdb-web--answer xw answer)))))))))

(defun kdb-web--answer (xw answer)
  "Act on page XW's ANSWER to `kdb-web--watch-js', if it's still open."
  (remhash xw kdb-web--asked)
  (pcase (and (kdb-web--live-p xw) answer)
    ("install" (kdb-web--exec xw (kdb-web--instrument-script)))
    ((or "typing" "ok") (kdb-web--typing xw (equal answer "typing")) (kdb-web--name xw))
    ;; Not from inside the page's callback: what's done waits on the page.
    ((or "wait" 'nil) nil)
    ((pred stringp) (run-at-time 0 nil #'kdb-web--menu-chosen xw answer))))

(defun kdb-web--name (xw)
  "Name page XW's buffer for its title, once it has one (on a first load
the title can come after the load's end, when xwidget.el names it)."
  (let ((title (xwidget-webkit-title xw)))
    (unless (string-empty-p title)
      (with-current-buffer (xwidget-buffer xw)
        (let ((name (format-spec xwidget-webkit-buffer-name-format
                                 `((?T . ,title) (?U . ,(xwidget-webkit-uri xw))))))
          (unless (string-prefix-p name (buffer-name))
            (rename-buffer name t)))))))

(defun kdb-web--typing (xw on)
  "Show in page XW's mode line whether a field in it has focus (ON)."
  (with-current-buffer (xwidget-buffer xw)
    (unless (eq (and mode-line-process t) on)
      (setq mode-line-process (and on (propertize " typing" 'face 'warning
                                                  'help-echo "Keys go into the page's field: Esc leaves it")))
      (force-mode-line-update))))

(defun kdb-web--menu-chosen (xw ask)
  "Do what page XW asked: ASK is a choice from its right-click menu, or
dialog, to say what the page asked and how it was answered.  Inspect
shows the element in a buffer, locator copies one for it; the others
are the commands of the same names."
  (let ((kdb-web--page xw)
        (kdb-web--answering t))
    (condition-case err
        (pcase ask
          ("locator"
           (let ((loc (kdb-web-locator "[data-kdb-picked]")))
             (kill-new loc)
             (message "Copied %s" loc)))
          ("dialog"
           (let ((last (car (last (kdb-web-dialogs)))))
             (message "Page: %s%s" last
                      (if (string-match-p "dismissed" last)
                          (substitute-command-keys "  (\\<xwidget-webkit-mode-map>\\[kdb-web-accept-next-dialog] to say yes next time, then do it again)")
                        ""))))
          ("inspect" (kdb-web--shown "inspect" t (kdb-web-inspect "[data-kdb-picked]")))
          (_ (when-let* ((cmd (alist-get ask '(("copy" . kdb-web-copy) ("copy-url" . kdb-web-copy-url)
                                               ("find" . kdb-web-find) ("goto" . kdb-web-goto)
                                               ("dark" . kdb-web-dark-mode) ("accept" . kdb-web-accept-next-dialog)
                                               ("pages" . kdb-web-pages) ("close" . kdb-web-close))
                                         nil nil #'equal)))
               (call-interactively cmd))))
      (error (message "kdb-web: %s" (error-message-string err))))))

(defun kdb-web--watch-start ()
  "Start `kdb-web--watch', once."
  (unless (timerp kdb-web--watch-timer)
    (setq kdb-web--watch-timer (run-with-timer 0.1 0.1 #'kdb-web--watch))))

;;;; Dark mode, following the Emacs theme

(defvar kdb-web-dark-style 'auto
  "How a page goes dark: `site' uses its own dark styles (prefers-color-scheme,
as Playwright's colorScheme emulates), `invert' inverts its colors, images
kept; `auto' the first where the page has them, else the second.")

(defconst kdb-web--dark-js "
((dark, how) => {
  const root = document.documentElement, scheme = dark ? 'dark' : 'light', want = scheme + ' ' + how;
  if (root.dataset.kdbScheme === want) return root.dataset.kdbSchemeMode;
  // Undo the last mode.
  if (window.__kdbDark) document.adoptedStyleSheets = document.adoptedStyleSheets.filter(x => x !== window.__kdbDark);
  for (const [list, text] of window.__kdbMedia || []) { try { list.mediaText = text; } catch (e) {} }
  window.__kdbMedia = [];
  if (window.__kdbMatchMedia) { window.matchMedia = window.__kdbMatchMedia; delete window.__kdbMatchMedia; }
  root.style.removeProperty('color-scheme');
  // The site's own prefers-color-scheme rules, in the stylesheets this page
  // may read (its own site's, not a CDN's): SCHEME's made to match, the
  // other's not, whatever the system prefers.  Restored at the next change.
  let found = false;
  const yes = '(min-width: 0px)', no = '(max-width: 0.001px)';
  const force = list => {
    if (!list || !/prefers-color-scheme/.test(list.mediaText)) return;
    found = true;
    window.__kdbMedia.push([list, list.mediaText]);
    list.mediaText = list.mediaText.replace(/\\(\\s*prefers-color-scheme:\\s*(dark|light)\\s*\\)/g,
                                            (_, s) => s === scheme ? yes : no);
  };
  const walk = rules => { for (const r of rules) {
    force(r.media);
    try { if (r.styleSheet) { force(r.styleSheet.media); walk(r.styleSheet.cssRules); } } catch (e) {}
    if (r.cssRules) walk(r.cssRules); } };
  for (const sheet of document.styleSheets) { try { force(sheet.media); walk(sheet.cssRules); } catch (e) {} }
  // No dark design of its own: inverted, images kept.
  const mode = dark && (how === 'invert' || (how === 'auto' && !found)) ? 'invert' : dark ? 'site' : 'light';
  if (mode === 'invert') {
    // A made stylesheet, not a <style>: a site's policy may block those.
    const style = window.__kdbDark = new CSSStyleSheet();
    style.replaceSync('html { filter: invert(1) hue-rotate(180deg) !important; background: #fff; }'
      + ' img, video, picture, canvas, iframe, embed, object { filter: invert(1) hue-rotate(180deg) !important; }');
    document.adoptedStyleSheets = [...document.adoptedStyleSheets, style];
  } else {
    root.style.setProperty('color-scheme', scheme);
    // A script asking sees the same.
    const original = window.__kdbMatchMedia = window.matchMedia;
    window.matchMedia = q => {
      const m = /prefers-color-scheme:\\s*(dark|light)/.exec(q);
      return original.call(window, !m ? q : m[1] === scheme ? yes : no);
    };
  }
  root.dataset.kdbScheme = want;
  root.dataset.kdbSchemeMode = mode;
  return mode;
})"
  "Make the page dark or light whatever the system prefers: its own
prefers-color-scheme styles forced (or inverted, for dark, where it has
none).  Returns how: site, invert or light.")

(defun kdb-web--theme-dark-p ()
  "Non-nil if the Emacs theme has a dark background.
Read from a graphical frame: a daemon's own frame has none of the theme's."
  (require 'color)
  (let* ((frame (if (display-graphic-p) (selected-frame)
                  (or (seq-find #'display-graphic-p (frame-list)) (selected-frame))))
         (rgb (ignore-errors (color-name-to-rgb (face-background 'default frame t) frame))))
    (if rgb (color-dark-p rgb) (eq (frame-parameter frame 'background-mode) 'dark))))

(defvar kdb-web--dark 'theme
  "Whether pages are dark: `theme', as the Emacs theme is, until
`kdb-web-dark-mode' sets t or nil.")

(defun kdb-web--dark-p ()
  "Non-nil if pages are to be dark now."
  (if (eq kdb-web--dark 'theme) (kdb-web--theme-dark-p) kdb-web--dark))

(defun kdb-web--dark-script ()
  "JavaScript putting the page in the current mode."
  (format "%s(%s, %s)" kdb-web--dark-js (if (kdb-web--dark-p) "true" "false")
          (json-encode (symbol-name kdb-web-dark-style))))

(defun kdb-web--dark-all (&optional except)
  "Put the open pages but EXCEPT in the current mode."
  (dolist (xw (kdb-web--watched))
    (unless (eq xw except)
      (kdb-web--exec xw (kdb-web--dark-script)))))

(defun kdb-web--follow-theme (&rest _)
  "Pages dark with a dark Emacs theme, light with a light one, all of them.
For `enable-theme-functions': S-t, s-T, `load-theme'."
  (setq kdb-web--dark 'theme)
  (when (featurep 'xwidget-internal)
    (kdb-web--dark-all)))

(add-hook 'enable-theme-functions #'kdb-web--follow-theme)

(defun kdb-web-dark-mode (&optional dark)
  "Toggle the pages between dark and light, until the Emacs theme changes.
From Lisp, DARK says which: non-nil dark, nil light; `site', `invert' or
`auto' also set `kdb-web-dark-style'.  Pages load in the same mode.
Returns how this page went: site, invert or light."
  (interactive (list (not (kdb-web--dark-p))))
  (when (memq dark '(site invert auto)) (setq kdb-web-dark-style dark))
  (setq kdb-web--dark (and dark t))
  (kdb-web--dark-all (kdb-web--session))
  (let ((how (kdb-web-js (kdb-web--dark-script))))
    (when (called-interactively-p 'any) (message "Pages: %s" how))
    how))

;;;; Waiting and checking

(defun kdb-web-wait (what &optional timeout)
  "Wait until WHAT is on the page and visible: a locator, or plain text.
Text unless it's a number, a locator (text= and the like) or starts with
#, . or [.  Return t, or signal an error after TIMEOUT seconds."
  (let ((kdb-web-timeout (or timeout kdb-web-timeout)))
    (kdb-web--act (if (or (numberp what) (string-match-p "\\`\\([#.[]\\|\\(text\\|label\\|placeholder\\|role\\)=\\)" what))
                      what
                    (concat "text=" what))
                  "e => 'ok'")
    t))

(defun kdb-web-expect (loc &optional text)
  "Check that the element LOC is visible, and that it shows TEXT if given.
Waits until it does; else signals an error saying what's there.  For ERT."
  (kdb-web--act loc "(e, t) => {
  const has = plain(e.innerText || e.value);
  return !t || has.toLowerCase().includes(words(t))
    ? 'ok' : '!shows \"' + has.slice(0, 120) + '\"'; }" (list (or text "")))
  t)

(defun kdb-web-expect-gone (loc)
  "Check that the element LOC isn't there or isn't visible (a spinner gone)."
  (let ((script (format "(() => { %s const e = find(%s); return e && shown(e) ? 'there' : 'gone'; })()"
                        kdb-web--find-js (json-encode loc))))
    (unless (kdb-web--poll kdb-web-timeout 0.1 (lambda () (equal (kdb-web-js script 5) "gone")))
      (error "%s is still there after %ss" (kdb-web--describe loc) kdb-web-timeout))
    t))

(defun kdb-web-expect-url (regexp)
  "Check that the page's URL matches REGEXP, waiting until it does."
  (let (url)
    (unless (kdb-web--poll kdb-web-timeout 0.1
                           (lambda () (string-match-p regexp (setq url (kdb-web-js "location.href" 5)))))
      (error "URL is %s, not matching %s" url regexp))
    t))

;;;; What the page did

(defun kdb-web--kept (list &optional clear)
  "The page's kept LIST (console, errors, requests or dialogs), oldest
first; with CLEAR, emptied after."
  (kdb-web--instrument)
  (append (json-parse-string
           (kdb-web-js (format "(() => { const k = window.__kdb, l = k.%s.slice(); %s return JSON.stringify(l); })()"
                               list (if clear (format "k.%s.length = 0;" list) ""))))
          nil))

(defun kdb-web-console (&optional clear)
  "The page's console messages since it loaded, as \"level: text\".
With CLEAR, forget them after."
  (interactive "P")
  (kdb-web--shown "console" (called-interactively-p 'any) (kdb-web--kept "console" clear)))

(defun kdb-web-errors (&optional clear)
  "The page's uncaught errors and rejected promises since it loaded.
Empty is good: (should-not (kdb-web-errors)) in a test."
  (interactive "P")
  (kdb-web--shown "errors" (called-interactively-p 'any) (kdb-web--kept "errors" clear)))

(defun kdb-web-dialogs (&optional clear)
  "The alerts, confirms and prompts the page showed, and the answers."
  (interactive "P")
  (kdb-web--shown "dialogs" (called-interactively-p 'any) (kdb-web--kept "dialogs" clear)))

(defun kdb-web-network (&optional clear)
  "The page's fetch and XHR requests since it loaded (method, URL, status,
time), then everything it loaded, scripts and images too (kind, URL, time)."
  (interactive "P")
  (kdb-web--shown "network" (called-interactively-p 'any)
                  (append (kdb-web--kept "requests" clear)
                          (split-string
                           (kdb-web-js "performance.getEntriesByType('resource').map(r => 'loaded ' + r.initiatorType + ' '
  + r.name + (r.responseStatus ? ' ' + r.responseStatus : '') + ' ' + Math.round(r.duration) + 'ms').join('\\n')")
                           "\n" t))))

(defun kdb-web-screenshot (&optional file)
  "Save the part of the screen showing the page to FILE (a temporary PNG)
and return its name.  The page must be showing: open it with a session
id.  macOS (screencapture; it asks once to let Emacs record the screen)
or X11 with maim."
  (interactive)
  (let* ((buf (xwidget-buffer (kdb-web--session)))
         (win (or (get-buffer-window buf t) (user-error "The page isn't showing: open it with your session id")))
         (file (expand-file-name (or file (make-temp-file "kdb-web-" nil ".png")))))
    (pcase-let ((`(,left ,top ,right ,bottom) (window-inside-absolute-pixel-edges win)))
      (unless (eql 0 (cond ((eq system-type 'darwin)
                            (call-process "screencapture" nil nil nil "-x" "-R"
                                          (format "%d,%d,%d,%d" left top (- right left) (- bottom top)) file))
                           ((executable-find "maim")
                            (call-process "maim" nil nil nil "-g"
                                          (format "%dx%d+%d+%d" (- right left) (- bottom top) left top) file))
                           (t (user-error "No screenshot tool: macOS's screencapture, or maim on X11"))))
        (error "Screenshot failed")))
    (when (called-interactively-p 'any) (message "Saved %s" file))
    file))

(provide 'init-web)
;;; init-web.el ends here
