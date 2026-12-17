;;; init-web.el --- Drive a WebKit view from Lisp, Playwright-like -*- lexical-binding: t; -*-

;;; Commentary:

;; For agents (through emacsclient) and for you: open a page in an xwidget
;; WebKit view, read an outline of it with its links, buttons and fields
;; numbered, then click, fill and submit those by number or CSS selector.
;; Your own browser view, visible, signed in as you are: no driver, no
;; separate browser.  Where Emacs has xwidgets: NEO Emacs on macOS (the
;; system's WKWebView), or a GNU Emacs built --with-xwidgets.
;;
;;   (kdb-web-open "https://example.com")  then  (kdb-web-snapshot)
;;   (kdb-web-click 3)  (kdb-web-fill 5 "text")  (kdb-web-submit 5)
;;   (kdb-web-text)  (kdb-web-wait "Welcome")  (kdb-web-js "document.title")
;;
;; Clicks and typing are JavaScript's: a page can tell them from a person's
;; (event.isTrusted is false), and some refuse them.

;;; Code:

(require 'json)

(declare-function xwidget-webkit-browse-url "xwidget")
(declare-function xwidget-webkit-last-session "xwidget")
(declare-function xwidget-webkit-execute-script "xwidget.c")
(declare-function xwidget-webkit-goto-uri "xwidget.c")
(declare-function xwidget-webkit-goto-history "xwidget.c")
(declare-function xwidget-buffer "xwidget.c")
(declare-function kdb-claude-show "init-claude-workflow")

(defvar kdb-web-timeout 15
  "Seconds a page load, a script or a wait may take.")

(defun kdb-web--session ()
  "The WebKit view the commands act on: the last one opened."
  (unless (featurep 'xwidget-internal)
    (user-error "This Emacs has no WebKit (xwidgets): NEO Emacs on macOS has it"))
  (require 'xwidget)
  (or (xwidget-webkit-last-session)
      (user-error "No web page open: (kdb-web-open URL) first")))

(defun kdb-web-js (expr &optional timeout)
  "Evaluate JavaScript EXPR in the page and return its value.
Waits for it at most TIMEOUT seconds (`kdb-web-timeout').  Strings,
numbers and booleans come back as they are."
  (let ((xw (kdb-web--session))
        (box nil))
    (xwidget-webkit-execute-script
     xw (format "(function () { return (%s); })()" expr)
     (lambda (value) (setq box (list value))))
    ;; The result arrives as an event: reading input lets it in.
    (with-timeout ((or timeout kdb-web-timeout)
                   (error "The page didn't answer within %ss" (or timeout kdb-web-timeout)))
      (while (not box) (sit-for 0.05)))
    (car box)))

(defun kdb-web--target (ref)
  "A JavaScript expression for the element REF: a number from the
snapshot, or a CSS selector."
  (format "document.querySelector(%s)"
          (json-encode (if (numberp ref) (format "[data-kdb-ref=\"%d\"]" ref) ref))))

(defun kdb-web--wait-ready ()
  "Wait until the page has loaded."
  (with-timeout (kdb-web-timeout (error "The page didn't load within %ss" kdb-web-timeout))
    (sit-for 0.3)                       ; the old page may still say complete
    (while (not (equal (ignore-errors (kdb-web-js "document.readyState" 2)) "complete"))
      (sit-for 0.2))))

;;;###autoload
(defun kdb-web-open (url &optional session)
  "Open URL in a WebKit view, wait for it, and return its buffer's name.
You stay where you are; with SESSION, a Claude session's id, it shows
beside that session."
  (unless (featurep 'xwidget-internal)
    (user-error "This Emacs has no WebKit (xwidgets): NEO Emacs on macOS has it"))
  (require 'xwidget)
  (save-window-excursion (xwidget-webkit-browse-url url t))
  (let ((buf (xwidget-buffer (xwidget-webkit-last-session))))
    (when session (kdb-claude-show session buf))
    (kdb-web--wait-ready)
    (buffer-name buf)))

;;;###autoload
(defun kdb-web-goto (url)
  "Go to URL in the open page and wait for it."
  (xwidget-webkit-goto-uri (kdb-web--session) url)
  (kdb-web--wait-ready)
  (kdb-web-js "location.href"))

;;;###autoload
(defun kdb-web-back ()
  "Go back a page and wait for it."
  (xwidget-webkit-goto-history (kdb-web--session) -1)
  (kdb-web--wait-ready)
  (kdb-web-js "location.href"))

(defconst kdb-web--snapshot-js "
(() => {
  const shown = e => { const r = e.getBoundingClientRect(), s = getComputedStyle(e);
    return r.width > 0 && r.height > 0 && s.visibility !== 'hidden' && s.display !== 'none'; };
  const words = s => (s || '').replace(/\\s+/g, ' ').trim();
  const label = e => words(e.getAttribute('aria-label') || e.innerText || e.value
    || e.placeholder || e.title || e.alt || e.name || (e.labels && e.labels[0] && e.labels[0].innerText)).slice(0, 80);
  document.querySelectorAll('[data-kdb-ref]').forEach(e => e.removeAttribute('data-kdb-ref'));
  const out = ['Title: ' + document.title, 'URL: ' + location.href, ''];
  let n = 0;
  for (const e of document.querySelectorAll(
      'h1,h2,h3,a[href],button,input:not([type=hidden]),select,textarea,[role=button],[role=link],[contenteditable=true]')) {
    if (!shown(e)) continue;
    if (/^H[1-3]$/.test(e.tagName)) { out.push('  '.repeat(+e.tagName[1] - 1) + '# ' + label(e)); continue; }
    if (n >= 300) { out.push('... more not listed'); break; }
    e.setAttribute('data-kdb-ref', ++n);
    const kind = e.tagName === 'A' ? 'link' : e.tagName === 'INPUT' ? 'input:' + (e.type || 'text')
      : (e.getAttribute('role') || e.tagName.toLowerCase());
    let line = '[' + n + '] ' + kind + ' \"' + label(e) + '\"';
    if (e.tagName === 'A') line += ' -> ' + e.getAttribute('href');
    else if ('value' in e && e.value && e.tagName !== 'BUTTON' && e.type !== 'password')
      line += ' = \"' + String(e.value).slice(0, 40) + '\"';
    out.push(line);
  }
  return out.join('\\n');
})()"
  "The page as an outline: headings, and links, buttons and fields numbered.")

;;;###autoload
(defun kdb-web-snapshot ()
  "The page as text: title, URL, headings, and each link, button and field
numbered, for `kdb-web-click', `kdb-web-fill' and `kdb-web-submit'."
  (kdb-web-js kdb-web--snapshot-js))

;;;###autoload
(defun kdb-web-text (&optional selector)
  "The visible text of the page, or of the element SELECTOR (or number)."
  (kdb-web-js (format "(function (e) { return e ? e.innerText : 'not found'; })(%s)"
                      (if selector (kdb-web--target selector) "document.body"))))

;;;###autoload
(defun kdb-web-click (ref)
  "Click the element REF (a snapshot number or CSS selector).
If that loads a page, wait for it."
  (prog1 (kdb-web-js
          (format "(function (e) { if (!e) return 'not found';
  e.scrollIntoView({block: 'center'}); e.click(); return 'clicked'; })(%s)"
                  (kdb-web--target ref)))
    (kdb-web--wait-ready)))

;;;###autoload
(defun kdb-web-fill (ref text)
  "Type TEXT into the field REF (a snapshot number or CSS selector).
Set the way frameworks such as React notice, with input and change events."
  (kdb-web-js
   (format "(function (e, v) { if (!e) return 'not found'; e.focus();
  const d = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(e), 'value');
  if (d && d.set) d.set.call(e, v); else e.value = v;
  e.dispatchEvent(new Event('input', {bubbles: true}));
  e.dispatchEvent(new Event('change', {bubbles: true}));
  return 'filled'; })(%s, %s)"
           (kdb-web--target ref) (json-encode text))))

;;;###autoload
(defun kdb-web-submit (ref)
  "Submit the form of the field or button REF, and wait for the page."
  (prog1 (kdb-web-js
          (format "(function (e) { if (!e) return 'not found';
  const f = e.form || e.closest('form'); if (!f) return 'no form';
  if (f.requestSubmit) f.requestSubmit(); else f.submit(); return 'submitted'; })(%s)"
                  (kdb-web--target ref)))
    (kdb-web--wait-ready)))

;;;###autoload
(defun kdb-web-wait (what &optional timeout)
  "Wait until WHAT is on the page: text, or a CSS selector starting with
#, . or [.  Return t, or signal an error after TIMEOUT seconds."
  (let ((test (if (string-match-p "\\`[#.[]" what)
                  (format "document.querySelector(%s) ? 'yes' : 'no'" (json-encode what))
                (format "document.body.innerText.includes(%s) ? 'yes' : 'no'" (json-encode what)))))
    (with-timeout ((or timeout kdb-web-timeout) (error "%s didn't appear" what))
      ;; Strings, not booleans: how those convert may vary.
      (while (not (equal (kdb-web-js test 2) "yes"))
        (sit-for 0.25))
      t)))

(provide 'init-web)
;;; init-web.el ends here
