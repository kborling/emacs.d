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

(declare-function xwidget-webkit-browse-url "xwidget")
(declare-function xwidget-webkit-last-session "xwidget")
(declare-function xwidget-webkit-execute-script "xwidget.c")
(declare-function xwidget-webkit-goto-uri "xwidget.c")
(declare-function xwidget-webkit-goto-history "xwidget.c")
(declare-function xwidget-buffer "xwidget.c")
(declare-function xwidget-webkit-current-session "xwidget")
(declare-function xwidget-webkit-edit-mode "xwidget")
(defvar xwidget-webkit-edit-mode-map)
(declare-function kdb-claude-show "init-claude-workflow")

(defvar kdb-web-timeout 15
  "Seconds a load, an action's wait for its element, or a check may take.")

(defvar kdb-web-accept-dialogs t
  "Non-nil: confirm() and prompt() are accepted; nil: dismissed.
Playwright dismisses them.  Either way they're kept for
`kdb-web-dialogs', and alert() never blocks.")

;;;; The page

(defvar kdb-web--page nil
  "When non-nil, the WebKit view the commands act on, not the last one.
Bound around answering a page's right-click menu.")

(defun kdb-web--session ()
  "The WebKit view the commands act on: the last one opened."
  (unless (featurep 'xwidget-internal)
    (user-error "This Emacs has no WebKit (xwidgets): NEO Emacs on macOS has it, and on Linux built with webview"))
  (require 'xwidget)
  (or kdb-web--page
      (xwidget-webkit-last-session)
      (user-error "No web page open: (kdb-web-open URL) first")))

;;;; Waiting

(defvar kdb-web--held nil
  "Input read while waiting on a page, newest first: given back after.")

(defun kdb-web--pause (seconds)
  "Wait up to SECONDS for the page, letting its answers and timers in.
A page's answers come as events (xwidget-event, a special event), so the
wait reads events: `read-event' handles those itself, runs timers (so
`with-timeout' works) and returns anything else, which is held for after
in `kdb-web--held'.  Not `sit-for': with input waiting it returns at once,
reading nothing and running no timer, so a loop on it spun forever as
soon as a key was pressed during a wait."
  (if noninteractive
      (sleep-for seconds)               ; in batch: process output, no input
    (let ((event (let ((input-method-function nil))
                   (read-event nil nil seconds))))
      (when event (push event kdb-web--held)))))

(defun kdb-web--give-back ()
  "Give back the input held while waiting, in order, to be read next."
  (when kdb-web--held
    (setq unread-command-events (append (nreverse kdb-web--held) unread-command-events)
          kdb-web--held nil)))

(defmacro kdb-web--waiting (&rest body)
  "Run BODY, which waits with `kdb-web--pause'; give back held input after."
  (declare (indent 0) (debug t))
  `(unwind-protect (progn ,@body) (kdb-web--give-back)))

(defun kdb-web-js (expr &optional timeout)
  "Evaluate JavaScript EXPR in the page and return its value.
Waits for it at most TIMEOUT seconds (`kdb-web-timeout').  Strings and
numbers come back as they are."
  (let ((xw (kdb-web--session))
        (box nil))
    (xwidget-webkit-execute-script
     xw (format "(function () { return (%s); })()" expr)
     (lambda (value) (setq box (list value))))
    (kdb-web--waiting
      (with-timeout ((or timeout kdb-web-timeout)
                     (error "The page didn't answer within %ss" (or timeout kdb-web-timeout)))
        (while (not box) (kdb-web--pause 0.01))))
    (car box)))

(defconst kdb-web--instrument-js "
(accept => {
  if (window.__kdb) { window.__kdb.accept = accept; %s; return 'watching'; }
  const k = window.__kdb = {console: [], errors: [], requests: [], dialogs: [], pending: 0, accept};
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
    return send.apply(this, arguments);
  };
  addEventListener('beforeunload', () => { k.leaving = true; });
  addEventListener('pagehide', () => { k.leaving = true; });
  // Back to a page from the back/forward cache: here again, its state kept.
  addEventListener('pageshow', () => { k.leaving = false; });
  %s;
  window.alert = m => { keep(k.dialogs, 'alert: ' + m); };
  window.confirm = m => { keep(k.dialogs, 'confirm (' + (k.accept ? 'accepted' : 'dismissed') + '): ' + m); return k.accept; };
  window.prompt = (m, d) => { keep(k.dialogs, 'prompt (' + (k.accept ? 'accepted' : 'dismissed') + '): ' + m); return k.accept ? (d || '') : null; };
  return 'installed';
})"
  "Keep the page's console, errors, fetch/XHR requests and dialogs, once;
each %s is where `kdb-web--menu-js' goes, put in or brought up to date.")

(defconst kdb-web--menu-version 2
  "Raise it when `kdb-web--menu-js' changes: open pages then take the new one.")

(defconst kdb-web--menu-js "
(() => {
  const V = %d, k = window.__kdb;
  if (window.__kdbMenu && window.__kdbMenu.version === V) return;
  if (window.__kdbMenu) window.__kdbMenu.off();
  let m = null;
  const close = ev => {
    // The window itself is the target of blur, resize and some keys: no Node.
    if (!m || (ev && ev.target instanceof Node && m.contains(ev.target))) return;
    m.remove(); m = null;
    for (const t of ['mousedown', 'keydown', 'scroll']) removeEventListener(t, close, true);
    removeEventListener('resize', close); removeEventListener('blur', close);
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
    for (const [ask, label] of [['inspect', 'Inspect element'], ['locator', 'Copy locator']]) {
      const item = document.createElement('div');
      item.textContent = label;
      item.dataset.kdbAsk = ask;
      item.style.cssText = 'padding: 4px 14px; white-space: nowrap';
      item.onmouseenter = () => { item.style.background = '#e7aa4d'; };
      item.onmouseleave = () => { item.style.background = ''; };
      item.addEventListener('mousedown', ev => { ev.preventDefault(); ev.stopPropagation(); k.ask = ask; close(); });
      m.append(item);
    }
    document.documentElement.append(m);
    // Where it was clicked, kept inside the window.
    const r = m.getBoundingClientRect();
    m.style.left = Math.max(0, Math.min(e.clientX, innerWidth - r.width - 4)) + 'px';
    m.style.top = Math.max(0, Math.min(e.clientY, innerHeight - r.height - 4)) + 'px';
    setTimeout(() => {
      for (const t of ['mousedown', 'keydown', 'scroll']) addEventListener(t, close, true);
      addEventListener('resize', close); addEventListener('blur', close);
    });
  };
  addEventListener('contextmenu', open);
  window.__kdbMenu = {version: V, off: () => { close(); removeEventListener('contextmenu', open); }};
})()"
  "The page's right-click menu: Inspect element and Copy locator.
Choosing one sets __kdb.ask, which `kdb-web--watch' picks up.")

(defun kdb-web--instrument-script ()
  "JavaScript putting in `kdb-web--instrument-js', with the menu, and the
page in the current mode, dark or light (`kdb-web-dark-mode')."
  (let ((menu (format kdb-web--menu-js kdb-web--menu-version)))
    (format "((%s)(%s), %s)" (format kdb-web--instrument-js menu menu)
            (if kdb-web-accept-dialogs "true" "false")
            (kdb-web--dark-script))))

(defun kdb-web--instrument ()
  "Start keeping the page's console, errors, requests and dialogs, once."
  (kdb-web-js (kdb-web--instrument-script)))

(defun kdb-web--page-id ()
  "This document's id, its time origin: loading a page changes it."
  (ignore-errors (kdb-web-js "String(performance.timeOrigin)" 2)))

(defun kdb-web--wait-load (old)
  "Wait until a page other than OLD (a `kdb-web--page-id', or nil) has loaded.
A move within the page (history.pushState, a #hash) keeps its id: if
the page isn't being left, a second on it is taken as that."
  (let ((start (float-time)))
    (kdb-web--waiting
      (with-timeout (kdb-web-timeout (error "The page didn't load within %ss" kdb-web-timeout))
        (while (not (let ((id (kdb-web--page-id))
                          (state (ignore-errors
                                   (kdb-web-js "location.href === 'about:blank' ? 'blank'
  : (window.__kdb && window.__kdb.leaving ? 'leaving ' : '') + document.readyState" 2))))
                      (and id (equal state "complete")
                           (or (not (equal id old)) (> (- (float-time) start) 1)))))
          (kdb-web--pause 0.03)))))
  (kdb-web--instrument))

(defun kdb-web--settle (old)
  "After an action on page OLD: if it set off loading another, wait for that.
As Playwright's actions do; one that loads nothing returns at once."
  (when (kdb-web--waiting
          (with-timeout (0.25 nil)
            (while (and (equal (kdb-web--page-id) old)
                        (not (equal (ignore-errors (kdb-web-js "window.__kdb && window.__kdb.leaving ? 'yes' : 'no'" 2))
                                    "yes")))
              (kdb-web--pause 0.03))
            t))
    (kdb-web--wait-load old)))

;;;###autoload
(defun kdb-web-wait-idle (&optional timeout)
  "Wait until the page's fetch and XHR requests have been done for half a
second, Playwright's networkidle: for a page that fills itself in after
it loads.  Requests from before it loaded aren't seen."
  (kdb-web--instrument)
  (let ((quiet-since nil)
        (timeout (or timeout kdb-web-timeout)))
    (kdb-web--waiting
      (with-timeout (timeout (error "Requests still going after %ss" timeout))
        (while (not (and quiet-since (> (- (float-time) quiet-since) 0.5)))
          (if (equal (kdb-web-js "String(window.__kdb.pending)" 2) "0")
              (setq quiet-since (or quiet-since (float-time)))
            (setq quiet-since nil))
          (kdb-web--pause 0.05)))))
  t)

(defvar kdb-web-history nil "URLs given to `kdb-web-open' and `kdb-web-goto'.")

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

(defun kdb-web--show (name lines)
  "Show LINES (a string or a list of them) in a buffer called NAME."
  (with-current-buffer (get-buffer-create name)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (if (listp lines) (if lines (string-join lines "\n") "(none)") lines) "\n"))
    (goto-char (point-min))
    (special-mode)
    (display-buffer (current-buffer))))

(defun kdb-web-open (url &optional session show)
  "Open URL in a WebKit view, wait for it, and return its buffer's name.
From Lisp you stay where you are, and it waits for the page; with
SESSION, a Claude session's id, it shows beside that session.  With
SHOW, as from M-x, it shows here and doesn't wait.  Right-clicking in
the page offers Inspect element and Copy locator (shift+right-click, or
a page's own right-click menu, comes first)."
  (interactive (list (kdb-web--read-url) nil t))
  (unless (featurep 'xwidget-internal)
    (user-error "This Emacs has no WebKit (xwidgets): NEO Emacs on macOS has it, and on Linux built with webview"))
  (require 'xwidget)
  (save-window-excursion (xwidget-webkit-browse-url url t))
  (kdb-web--watch-start)
  (let ((buf (xwidget-buffer (xwidget-webkit-last-session))))
    (if show
        (pop-to-buffer-same-window buf) ; it loads as you watch; Emacs is yours
      (when session (kdb-claude-show session buf))
      (kdb-web--wait-load nil))
    (buffer-name buf)))

;;;###autoload
(defun kdb-web-goto (url)
  "Go to URL in the open page, wait for it, and return where it ended up."
  (interactive (list (kdb-web--read-url)))
  (let ((old (kdb-web--page-id)))
    (xwidget-webkit-goto-uri (kdb-web--session) (kdb-web--complete-url url))
    (kdb-web--wait-load old))
  (kdb-web-js "location.href"))

;;;###autoload
(defun kdb-web-back ()
  "Go back a page, wait for it, and return where it is."
  (interactive)
  (let ((old (kdb-web--page-id)))
    (if (fboundp 'xwidget-webkit-goto-history)
        (xwidget-webkit-goto-history (kdb-web--session) -1)
      (kdb-web-js "history.back()"))      ; neomacs on Linux lacks it
    (kdb-web--wait-load old))
  (kdb-web-js "location.href"))

;;;###autoload
(defun kdb-web-reload ()
  "Reload the page and wait for it."
  (interactive)
  (let ((old (kdb-web--page-id)))
    (kdb-web-js "(location.reload(), 'reloading')")
    (kdb-web--wait-load old))
  (kdb-web-js "location.href"))

;;;; Reading it

(defconst kdb-web--snapshot-js "
(() => {
  const shown = e => { const r = e.getBoundingClientRect(), s = getComputedStyle(e);
    return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; };
  const words = s => (s || '').replace(/\\s+/g, ' ').trim();
  const label = e => words(e.getAttribute('aria-label') || (e.labels && e.labels[0] && e.labels[0].innerText)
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
    else if (e.tagName === 'SELECT') line += ' = \"' + words(e.selectedOptions[0] && e.selectedOptions[0].text) + '\"';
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
  "The page as an outline: headings, and the links, buttons and fields numbered.")

;;;###autoload
(defun kdb-web-snapshot ()
  "The page as text: title, URL, headings, and each link, button and field
numbered, with its state (disabled, checked, value...), for the actions.
From M-x, in a buffer."
  (interactive)
  (let ((snapshot (kdb-web-js kdb-web--snapshot-js)))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web snapshot*" snapshot))
    snapshot))

;;;; Finding and acting on elements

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
!, which say what it's still waiting for.  Returns ACTION's result."
  (let ((script (format "(() => { %s
  const e = find(%s); if (!e) return '!not there'; if (!shown(e)) return '!not visible';
  if (%s && (e.disabled || e.getAttribute('aria-disabled') === 'true')) return '!disabled';
  return (%s)(e%s); })()"
                        kdb-web--find-js (json-encode loc) (if usable "true" "false") action
                        (mapconcat (lambda (a) (concat ", " (json-encode a))) args "")))
        (deadline (+ (float-time) kdb-web-timeout))
        result)
    (kdb-web--waiting
      (while (progn (setq result (kdb-web-js script 5))
                    (and (stringp result) (string-prefix-p "!" result)))
        (when (> (float-time) deadline)
          (error "%s: %s after %ss" (kdb-web--describe loc) (substring result 1) kdb-web-timeout))
        (kdb-web--pause 0.1)))
    result))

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

;;;###autoload
(defun kdb-web-click (loc)
  "Click the element LOC, once it's there, visible and enabled.
The full sequence: pointer and mouse down and up, then click.  If that
loads a page, wait for it; else return at once."
  (let ((old (kdb-web--page-id)))
   (prog1 (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  for (const t of ['pointerdown', 'mousedown', 'pointerup', 'mouseup'])
    e.dispatchEvent(new MouseEvent(t, {bubbles: true, cancelable: true, view: window}));
  if (e.focus) e.focus();
  e.click();
  return 'clicked'; }" nil t)
     (kdb-web--settle old))))

;;;###autoload
(defun kdb-web-dblclick (loc)
  "Double-click the element LOC."
  (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  e.click(); e.click();
  e.dispatchEvent(new MouseEvent('dblclick', {bubbles: true, cancelable: true, view: window}));
  return 'double-clicked'; }" nil t))

;;;###autoload
(defun kdb-web-hover (loc)
  "Move the pointer onto the element LOC (menus, tooltips)."
  (kdb-web--act loc "e => {
  e.scrollIntoView({block: 'center'});
  for (const t of ['pointerover', 'pointerenter', 'mouseover', 'mouseenter', 'pointermove', 'mousemove'])
    e.dispatchEvent(new MouseEvent(t, {bubbles: !/enter/.test(t), view: window}));
  return 'hovering'; }"))

;;;###autoload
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
  e.dispatchEvent(new Event('input', {bubbles: true}));
  e.dispatchEvent(new Event('change', {bubbles: true}));
  return 'filled'; }" (list text) t))

;;;###autoload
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

;;;###autoload
(defun kdb-web-press (keys &optional loc)
  "Press KEYS on the element LOC, or on the one with focus.
KEYS is a key name (Enter, Tab, Escape, ArrowDown, a letter) with any of
Control+, Shift+, Alt+, Meta+ before it.  Enter submits a field's form,
or follows a link or button; Tab moves focus, as a browser does."
  (let ((old (kdb-web--page-id)))
    (prog1 (if loc
               (kdb-web--act loc kdb-web--press-js (list keys))
             (kdb-web-js (format "(%s)(null, %s)" kdb-web--press-js (json-encode keys))))
      (kdb-web--settle old))))

;;;###autoload
(defun kdb-web-select (loc option)
  "Choose OPTION, by its value or its text, in the select LOC."
  (kdb-web--act loc "(e, o) => {
  if (e.tagName !== 'SELECT') return '!not a select';
  const want = o.trim().toLowerCase();
  const opt = [...e.options].find(x => x.value === o || x.text.trim().toLowerCase() === want);
  if (!opt) return 'no option ' + o + ' (there are: ' + [...e.options].map(x => x.text.trim()).join(', ') + ')';
  e.value = opt.value;
  e.dispatchEvent(new Event('input', {bubbles: true}));
  e.dispatchEvent(new Event('change', {bubbles: true}));
  return 'selected ' + opt.text.trim(); }" (list option) t))

(defun kdb-web--check (loc on)
  "Make the checkbox or radio LOC checked if ON, else not, by clicking it."
  (kdb-web--act loc "(e, on) => {
  const box = /^(checkbox|radio)$/.test(e.type) ? e : e.querySelector('input[type=checkbox],input[type=radio]') || e;
  const checked = () => box.checked !== undefined ? box.checked : box.getAttribute('aria-checked') === 'true';
  if (checked() !== on) box.click();
  return checked() === on ? (on ? 'checked' : 'unchecked') : '!still ' + (on ? 'unchecked' : 'checked'); }"
                (list (if on t :json-false)) t))

;;;###autoload
(defun kdb-web-check (loc)
  "Make the checkbox or radio button LOC checked."
  (kdb-web--check loc t))

;;;###autoload
(defun kdb-web-uncheck (loc)
  "Make the checkbox LOC unchecked."
  (kdb-web--check loc nil))

;;;###autoload
(defun kdb-web-submit (loc)
  "Submit the form of the field or button LOC; if a page loads, wait for it."
  (let ((old (kdb-web--page-id)))
    (prog1 (kdb-web--act loc "e => {
  const f = e.form || e.closest('form'); if (!f) return 'no form';
  if (f.requestSubmit) f.requestSubmit(); else f.submit(); return 'submitted'; }")
      (kdb-web--settle old))))

;;;###autoload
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
          'Text: ' + (e.innerText || '').replace(/\\s+/g, ' ').trim().slice(0, 200),
          'Styles:', ...styles.map(x => '  ' + x),
          'HTML:', html.length > 3000 ? html.slice(0, 3000) + '\\n... (' + html.length + ' characters)' : html].join('\\n');
}"
  "Describe an element: where it is in the page, a locator for it, its box,
attributes, text, computed styles and HTML.  Needs `kdb-web--locator-js'.")

(defconst kdb-web--pick-js "
(() => {
  if (window.__kdbPickCancel) window.__kdbPickCancel();
  document.querySelectorAll('[data-kdb-picked]').forEach(e => e.removeAttribute('data-kdb-picked'));
  window.__kdbPicked = false;
  const style = document.createElement('style');
  style.textContent = '[data-kdb-hover] { outline: 2px solid #e7aa4d !important; outline-offset: 1px; }';
  document.documentElement.append(style);
  const unhover = () => document.querySelectorAll('[data-kdb-hover]').forEach(x => x.removeAttribute('data-kdb-hover'));
  const over = e => { unhover(); e.target.setAttribute('data-kdb-hover', ''); };
  const stop = e => { e.preventDefault(); e.stopPropagation(); };
  const quiet = ['mousedown', 'mouseup', 'pointerdown', 'pointerup'];
  const pick = e => { stop(e); window.__kdbPickCancel(); e.target.setAttribute('data-kdb-picked', ''); window.__kdbPicked = true; };
  window.__kdbPickCancel = () => {
    document.removeEventListener('mouseover', over, true);
    document.removeEventListener('click', pick, true);
    for (const t of quiet) document.removeEventListener(t, stop, true);
    unhover(); style.remove(); window.__kdbPickCancel = null;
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
        (kdb-web--waiting
          (with-timeout (120 (user-error "Nothing picked"))
            (while (not (setq picked (equal (kdb-web-js "window.__kdbPicked ? 'yes' : 'no'" 2) "yes")))
              (kdb-web--pause 0.1))))
      (unless picked
        (ignore-errors (kdb-web-js "(window.__kdbPickCancel && window.__kdbPickCancel(), 'stopped')" 2)))))
  (message nil)
  "[data-kdb-picked]")

;;;###autoload
(defun kdb-web-inspect (&optional loc)
  "Inspect the element LOC: where it is in the page, its size and place,
attributes, text, computed styles and HTML.  Hidden elements too.
Without LOC, pick it: hovered elements are outlined, and the next click
picks one (only that).  From M-x, empty input picks; shown in a buffer."
  (interactive (list (let ((s (string-trim (read-string "Inspect (number, selector, text=...; RET to click one): "))))
                       (cond ((string-empty-p s) nil)
                             ((string-match-p "\\`[0-9]+\\'" s) (string-to-number s))
                             (t s)))))
  (let* ((target (or loc (kdb-web--pick)))
         (info (kdb-web--on-element target kdb-web--inspect-js)))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web inspect*" info))
    info))

;;;###autoload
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
    (xwidget-webkit-execute-script
     xw (format "location.href === 'about:blank' ? 'blank' : %s" (kdb-web--instrument-script)))
    (kdb-web--watch-start)))

(with-eval-after-load 'xwidget
  (advice-add 'xwidget-webkit-callback :after #'kdb-web--on-load))

;;;; Typing in a page where neomacs hands it the keys (Linux)

(defun kdb-web-yank ()
  "Paste the last kill into the page's focused field."
  (interactive)
  (let ((kdb-web--page (xwidget-webkit-current-session)))
    (kdb-web-js (format "document.execCommand('insertText', false, %s)"
                        (json-encode (current-kill 0))))))

;; neomacs on Linux gives a clicked page its keys itself, and Emacs gets
;; them too: in `xwidget-webkit-mode' letters are commands (r reloads,
;; g asks a URL), and edit mode's way of passing them on isn't there.
(with-eval-after-load 'xwidget
  (unless (fboundp 'xwidget-perform-lispy-event)
    (defalias 'xwidget-perform-lispy-event #'ignore)
    (define-key xwidget-webkit-edit-mode-map (kbd "C-y") #'kdb-web-yank)
    (add-hook 'xwidget-webkit-mode-hook #'xwidget-webkit-edit-mode)))

(defconst kdb-web--watch-js
  "!window.__kdb ? (document.readyState !== 'loading' && location.href !== 'about:blank' ? 'install' : 'wait')
  : window.__kdb.ask ? (a => (window.__kdb.ask = null, a))(window.__kdb.ask) : 'ok'"
  "What the watch asks a page: was its menu used (inspect, locator), or is
it still to be set up: a page from before this file was loaded, or one
still loading, set up (dark, say) once its HTML is in, not its images.")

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

(defun kdb-web--watch ()
  "Ask each page showing whether its right-click menu was used.
A page can't call Emacs: Emacs asks it, without waiting for the answer.
Stops once no page is left."
  (let ((pages (kdb-web--watched)))
    (cond ((null pages)
           (when (timerp kdb-web--watch-timer) (cancel-timer kdb-web--watch-timer))
           (setq kdb-web--watch-timer nil))
          (kdb-web--answering nil)
          (t (dolist (xw pages)
               (when (get-buffer-window (xwidget-buffer xw) t)
                 (xwidget-webkit-execute-script
                  xw (format "(function () { return (%s); })()" kdb-web--watch-js)
                  (lambda (answer) (kdb-web--answer xw answer)))))))))

(defun kdb-web--answer (xw answer)
  "Act on page XW's ANSWER to `kdb-web--watch-js'."
  (pcase answer
    ("install" (xwidget-webkit-execute-script xw (kdb-web--instrument-script)))
    ;; Not from inside the page's callback: what's done waits on the page.
    ((or "inspect" "locator") (run-at-time 0 nil #'kdb-web--menu-chosen xw answer))))

(defun kdb-web--menu-chosen (xw ask)
  "Do what page XW's right-click menu asked: ASK is inspect or locator.
Inspect shows the element in a buffer; locator copies one for it."
  (let ((kdb-web--page xw)
        (kdb-web--answering t))
    (condition-case err
        (if (equal ask "locator")
            (let ((loc (kdb-web-locator "[data-kdb-picked]")))
              (kill-new loc)
              (message "Copied %s" loc))
          (kdb-web--show "*kdb-web inspect*" (kdb-web-inspect "[data-kdb-picked]")))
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
  const old = document.getElementById('kdb-dark'); if (old) old.remove();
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
    const style = document.createElement('style');
    style.id = 'kdb-dark';
    style.textContent = 'html { filter: invert(1) hue-rotate(180deg) !important; background: #fff; }'
      + ' img, video, picture, canvas, iframe, embed, object { filter: invert(1) hue-rotate(180deg) !important; }';
    root.append(style);
  } else {
    root.style.setProperty('color-scheme', scheme);
    // A script asking sees the same.
    const original = window.__kdbMatchMedia = window.matchMedia;
    window.matchMedia = q => {
      const m = /prefers-color-scheme:\\s*(dark|light)/.exec(q);
      if (!m) return original.call(window, q);
      return {matches: m[1] === scheme, media: q, onchange: null, addListener() {}, removeListener() {},
              addEventListener() {}, removeEventListener() {}, dispatchEvent() { return false; }};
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
  "Non-nil if the Emacs theme has a dark background."
  (require 'color)
  (let ((rgb (ignore-errors (color-name-to-rgb (face-background 'default nil t)))))
    (if rgb (color-dark-p rgb) (eq (frame-parameter nil 'background-mode) 'dark))))

(defvar kdb-web--dark (kdb-web--theme-dark-p)
  "Whether pages are dark: as the Emacs theme is, until `kdb-web-dark-mode'.")

(defun kdb-web--dark-script ()
  "JavaScript putting the page in the current mode."
  (format "%s(%s, %s)" kdb-web--dark-js (if kdb-web--dark "true" "false")
          (json-encode (symbol-name kdb-web-dark-style))))

(defun kdb-web--follow-theme (&rest _)
  "Pages dark with a dark Emacs theme, light with a light one, all of them.
For `enable-theme-functions': S-t, s-T, `load-theme'."
  (setq kdb-web--dark (kdb-web--theme-dark-p))
  (when (featurep 'xwidget-internal)
    (dolist (xw (kdb-web--watched))
      (xwidget-webkit-execute-script xw (kdb-web--dark-script)))))

(add-hook 'enable-theme-functions #'kdb-web--follow-theme)

;;;###autoload
(defun kdb-web-dark-mode (&optional dark)
  "Toggle the pages between dark and light, until the Emacs theme changes.
From Lisp, DARK says which: non-nil dark, nil light; `site', `invert' or
`auto' also set `kdb-web-dark-style'.  Pages load in the same mode.
Returns how this page went: site, invert or light."
  (interactive (list (not kdb-web--dark)))
  (when (memq dark '(site invert auto)) (setq kdb-web-dark-style dark))
  (setq kdb-web--dark (and dark t))
  (dolist (xw (kdb-web--watched))
    (unless (eq xw (kdb-web--session))
      (xwidget-webkit-execute-script xw (kdb-web--dark-script))))
  (let ((how (kdb-web-js (kdb-web--dark-script))))
    (when (called-interactively-p 'any) (message "Pages: %s" how))
    how))

;;;; Waiting and checking

;;;###autoload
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

;;;###autoload
(defun kdb-web-expect (loc &optional text)
  "Check that the element LOC is visible, and that it shows TEXT if given.
Waits until it does; else signals an error saying what's there.  For ERT."
  (kdb-web--act loc "(e, t) => {
  const has = (e.innerText || e.value || '').replace(/\\s+/g, ' ').trim();
  return !t || has.toLowerCase().includes(t.replace(/\\s+/g, ' ').trim().toLowerCase())
    ? 'ok' : '!shows \"' + has.slice(0, 120) + '\"'; }" (list (or text "")))
  t)

;;;###autoload
(defun kdb-web-expect-gone (loc)
  "Check that the element LOC isn't there or isn't visible (a spinner gone)."
  (let ((script (format "(() => { %s const e = find(%s); return e && shown(e) ? 'there' : 'gone'; })()"
                        kdb-web--find-js (json-encode loc))))
    (kdb-web--waiting
      (with-timeout (kdb-web-timeout (error "%s is still there after %ss" (kdb-web--describe loc) kdb-web-timeout))
        (while (not (equal (kdb-web-js script 5) "gone")) (kdb-web--pause 0.1))))
    t))

;;;###autoload
(defun kdb-web-expect-url (regexp)
  "Check that the page's URL matches REGEXP, waiting until it does."
  (let (url)
    (kdb-web--waiting
      (with-timeout (kdb-web-timeout (error "URL is %s, not matching %s" url regexp))
        (while (not (string-match-p regexp (setq url (kdb-web-js "location.href" 5))))
          (kdb-web--pause 0.1))))
    t))

;;;; What the page did

(defun kdb-web--kept (list &optional clear)
  "The page's kept LIST (console, errors, requests or dialogs), oldest
first; with CLEAR, emptied after."
  (kdb-web--instrument)
  (split-string (kdb-web-js (format "(() => { const k = window.__kdb, l = k.%s.slice(); %s return l.join('\\n'); })()"
                                    list (if clear (format "k.%s.length = 0;" list) "")))
                "\n" t))

;;;###autoload
(defun kdb-web-console (&optional clear)
  "The page's console messages since it loaded, as \"level: text\".
With CLEAR, forget them after."
  (interactive "P")
  (let ((kept (kdb-web--kept "console" clear)))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web console*" kept))
    kept))

;;;###autoload
(defun kdb-web-errors (&optional clear)
  "The page's uncaught errors and rejected promises since it loaded.
Empty is good: (should-not (kdb-web-errors)) in a test."
  (interactive "P")
  (let ((kept (kdb-web--kept "errors" clear)))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web errors*" kept))
    kept))

;;;###autoload
(defun kdb-web-dialogs (&optional clear)
  "The alerts, confirms and prompts the page showed, and the answers."
  (interactive "P")
  (let ((kept (kdb-web--kept "dialogs" clear)))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web dialogs*" kept))
    kept))

;;;###autoload
(defun kdb-web-network (&optional clear)
  "The page's fetch and XHR requests since it loaded (method, URL, status,
time), then everything it loaded, scripts and images too (kind, URL, time)."
  (interactive "P")
  (let ((kept (append (kdb-web--kept "requests" clear)
          (split-string
           (kdb-web-js "performance.getEntriesByType('resource').map(r => 'loaded ' + r.initiatorType + ' '
  + r.name + (r.responseStatus ? ' ' + r.responseStatus : '') + ' ' + Math.round(r.duration) + 'ms').join('\\n')")
           "\n" t))))
    (when (called-interactively-p 'any) (kdb-web--show "*kdb-web network*" kept))
    kept))

;;;###autoload
(defun kdb-web-screenshot (&optional file)
  "Save the part of the screen showing the page to FILE (a temporary PNG)
and return its name.  macOS only, with the page showing: open it with a
session id.  macOS asks once to let Emacs record the screen."
  (interactive)
  (unless (eq system-type 'darwin) (user-error "Screenshots are macOS only (screencapture)"))
  (let* ((buf (xwidget-buffer (kdb-web--session)))
         (win (or (get-buffer-window buf t) (user-error "The page isn't showing: open it with your session id")))
         (edges (window-absolute-pixel-edges win))
         (file (expand-file-name (or file (make-temp-file "kdb-web-" nil ".png")))))
    (pcase-let ((`(,left ,top ,right ,bottom) edges))
      (unless (eql 0 (call-process "screencapture" nil nil nil "-x" "-R"
                                   (format "%d,%d,%d,%d" left top (- right left) (- bottom top)) file))
        (error "screencapture failed")))
    (when (called-interactively-p 'any) (message "Saved %s" file))
    file))

(provide 'init-web)
;;; init-web.el ends here
