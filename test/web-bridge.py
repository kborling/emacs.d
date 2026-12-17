"""Stand-in for Emacs's xwidget WebKit, for test/web-test.el.

Serves DIR over HTTP on a free local port (printed as PORT n), shows its
pages in an off-screen WebKitGTK view, and answers JSON commands, one a
line on stdin: {"id": N, "js": SRC} -> {"id": N, "value": V}, and
{"goto": URL} / {"back": true}, which have no answer.
"""
import functools, http.server, json, os, sys, threading

import gi
gi.require_version('Gtk', '3.0')
gi.require_version('WebKit2', '4.1')
from gi.repository import GLib, Gtk, WebKit2

root = sys.argv[1]
handler = functools.partial(http.server.SimpleHTTPRequestHandler, directory=root)
handler.log_message = lambda *a: None
server = http.server.ThreadingHTTPServer(('127.0.0.1', 0), handler)
threading.Thread(target=server.serve_forever, daemon=True).start()

window = Gtk.OffscreenWindow()
view = WebKit2.WebView()
window.add(view)
window.set_default_size(1024, 768)
window.show_all()


def reply(msg):
    sys.stdout.write(json.dumps(msg) + '\n')
    sys.stdout.flush()


def value_of(v):
    if v.is_string():
        return v.to_string()
    if v.is_number():
        n = v.to_double()
        return int(n) if n == int(n) else n
    if v.is_boolean():
        return v.to_boolean()
    if v.is_null() or v.is_undefined():
        return None
    return v.to_string()


def run(msg):
    if 'goto' in msg:
        view.load_uri(msg['goto'])
    elif 'back' in msg:
        view.go_back()
    elif 'js' in msg:
        def done(v, res):
            try:
                value = value_of(v.evaluate_javascript_finish(res))
            except Exception as e:
                value = 'JS error: ' + str(e)
            reply({'id': msg['id'], 'value': value})
        view.evaluate_javascript(msg['js'], -1, None, None, None, done)


pending = b''


def on_input(fd, condition):
    global pending
    data = os.read(fd, 65536)
    if not data:
        Gtk.main_quit()
        return False
    pending += data
    while b'\n' in pending:
        line, pending = pending.split(b'\n', 1)
        if line.strip():
            run(json.loads(line))
    return True


try:
    gi.require_version('GLibUnix', '2.0')
    from gi.repository import GLibUnix
    fd_add = GLibUnix.fd_add_full
except (ValueError, ImportError):
    fd_add = GLib.unix_fd_add_full
fd_add(GLib.PRIORITY_DEFAULT, sys.stdin.fileno(), GLib.IOCondition.IN | GLib.IOCondition.HUP, on_input)
view.load_uri('about:blank')
reply({'port': server.server_address[1]})
Gtk.main()
