;;; init-test.el --- init.el's own helpers do what they say -*- lexical-binding: t -*-

;; emacs --batch -l early-init.el -l init.el -l test/init-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)

(defvar kdb-claude--waiting-drawn)       ; init-claude-workflow's

(ert-deftest messages-window-goes-to-its-own-end ()
  ;; Shown from a short buffer: *Messages*' end, not the caller's.
  (with-current-buffer (messages-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (make-string 500 ?x) "\n")))
  (let ((win (display-buffer "*Messages*")))
    (set-window-point win (point-min))
    (with-temp-buffer
      (kdb-messages-buffer-advice "*Messages*"))
    (should (= (window-point win)
               (with-current-buffer "*Messages*" (point-max))))))

(ert-deftest sql-connect-builds-exact-command-lines ()
  (require 'sql)
  (let (seen)
    (cl-letf (((symbol-function 'sql-ms)
               (lambda (buffer) (push (list 'ms buffer kdb-sql--args
                                            (getenv "SQLCMDPASSWORD"))
                                      seen)))
              ((symbol-function 'sql-postgres)
               (lambda (buffer) (push (list 'pg buffer kdb-sql--args
                                            (getenv "PGPASSWORD")
                                            (getenv "PGSSLMODE")
                                            (getenv "PGCONNECT_TIMEOUT"))
                                      seen)))
              ((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--az-token) (lambda () "tok"))
              ((symbol-function 'read-passwd) (lambda (&rest _) "pw"))
              ;; No database saved and none listed: asked, RET keeps the default.
              ((symbol-function 'kdb-sql--databases) #'ignore)
              ((symbol-function 'read-string) (lambda (&rest _) "")))
      (let ((kdb-sql-connections
             '(("ms" :product ms :server "s" :database "d")
               ("ms-nodb" :product ms :server "s" :database "")
               ("ms-login" :product ms :server "s" :database "d" :user "u")
               ("pg" :product postgres :server "h" :database "postgres" :user "admins"))))
        (dolist (c kdb-sql-connections) (kdb-sql-connect (car c))))
      ;; Entra ID through az, long options only: never -E, -G or -d, which
      ;; sql.el's own builder adds and the Go sqlcmd then signs in with.
      (should (member '(ms "*SQL: ms*" ("--server=s" "--authentication-method=ActiveDirectoryAzCli"
                                        "--database-name=d" "--login-timeOut=10" "-W")
                           nil)
                      seen))
      (should (member '(ms "*SQL: ms-nodb*" ("--server=s" "--authentication-method=ActiveDirectoryAzCli"
                                             "--login-timeOut=10" "-W")
                           nil)
                      seen))
      ;; A SQL login: password through the environment, not the command line.
      (should (member '(ms "*SQL: ms-login*" ("--server=s" "--user-name=u" "--database-name=d"
                                              "--login-timeOut=10" "-W")
                           "pw")
                      seen))
      (should (member '(pg "*SQL: pg*" ("-X" "-P" "pager=off" "-h" "h" "-p" "5432" "-U" "admins"
                                        "-d" "postgres")
                           "tok" "require" "10")
                      seen)))))

(ert-deftest sql-connect-replaces-a-live-session ()
  ;; sql.el only shows a live session of the same name, so reconnecting
  ;; (an expired token, another database) would keep the old one.
  (require 'sql)
  (let* ((kdb-sql-connections '(("ms" :product ms :server "s" :database "d")))
         (buf (get-buffer-create "*SQL: ms*"))
         (old (make-pipe-process :name "old-sqlcmd" :buffer buf :noquery t)))
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--pick-database) (lambda (&rest _) "d"))
              ((symbol-function 'sql-ms) #'ignore))
      (unwind-protect
          (progn (kdb-sql-connect "ms")
                 (should-not (process-live-p old)))
        (when (process-live-p old) (delete-process old))
        (kill-buffer buf)))))

(ert-deftest sql-connect-rejects-an-entry-without-product-before-asking ()
  (require 'sql)
  (let ((kdb-sql-connections '(("old" :server "s" :database "")))
        asked)
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--pick-database) (lambda (&rest _) (setq asked t) "d")))
      (should-error (kdb-sql-connect "old") :type 'user-error)
      (should-not asked))))

(ert-deftest sql-connect-from-a-script-stays-in-the-script ()
  (require 'sql)
  (let ((kdb-sql-connections '(("ms" :product ms :server "s" :database "d")))
        (script (generate-new-buffer "script.sql")))
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--pick-database) (lambda (&rest _) "d"))
              ((symbol-function 'sql-ms)
               ;; As sql-product-interactive does: the SQLi buffer popped and current.
               (lambda (name) (pop-to-buffer (get-buffer-create name)))))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer script)
            (sql-mode)
            (kdb-sql-connect "ms")
            (should (eq (window-buffer (selected-window)) script))
            (should (eq (buffer-local-value 'sql-product script) 'ms))
            (should (get-buffer-window "*SQL: ms*")))
        (kill-buffer script)
        (when (get-buffer "*SQL: ms*") (kill-buffer "*SQL: ms*"))))))

(ert-deftest sql-connect-asks-the-database-unless-the-script-names-it ()
  ;; A saved database (postgres, master) is only the default: asked every
  ;; time, unless the script has a "-- database:" line.
  (require 'sql)
  (let ((kdb-sql-connections '(("pg" :product postgres :server "h" :database "postgres" :user "u")))
        asked)
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--az-token) (lambda () "tok"))
              ((symbol-function 'kdb-sql--databases) (lambda (&rest _) '("postgres" "app")))
              ((symbol-function 'completing-read)
               (lambda (_p _c _pr _rm _i _h def) (push def asked) "app"))
              ((symbol-function 'sql-postgres)
               (lambda (name) (set-buffer (get-buffer-create name)) (sql-interactive-mode)
                 (make-pipe-process :name name :buffer (current-buffer) :noquery t))))
      (unwind-protect
          (with-temp-buffer
            ;; Connecting leaves the SQLi buffer current, as sql.el does.
            (save-current-buffer (kdb-sql-connect "pg"))
            (should (equal asked '("postgres")))
            (should (equal (plist-get (buffer-local-value 'kdb-sql--conn (get-buffer "*SQL: pg*"))
                                      :database)
                           "app"))
            (should (buffer-local-value 'header-line-format (get-buffer "*SQL: pg*")))
            (insert "-- database: named\nSELECT 1;\n")
            (save-current-buffer (kdb-sql-connect "pg"))
            (should (equal asked '("postgres")))
            (should (equal (plist-get (buffer-local-value 'kdb-sql--conn (get-buffer "*SQL: pg*"))
                                      :database)
                           "named")))
        (when (get-buffer "*SQL: pg*") (kill-buffer "*SQL: pg*"))))))

(ert-deftest sql-database-picked-from-the-server-and-switched ()
  (require 'sql)
  (let ((kdb-sql-connections '(("ms" :product ms :server "s" :database "")
                               ("pg" :product postgres :server "h" :database "postgres" :user "u")))
        listed sent)
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--az-token) (lambda () "tok"))
              ((symbol-function 'kdb-sql--databases)
               (lambda (product server user) (push (list product server user) listed) '("A" "B]x")))
              ((symbol-function 'completing-read) (lambda (_prompt coll &rest _) (car (last coll))))
              ;; The switch goes to the process as is; sql-send-string would add
              ;; psql's \g, which runs the previous query again on the new database.
              ((symbol-function 'sql-send-string) (lambda (s) (push (list 'via-sql-send s) sent)))
              ((symbol-function 'comint-send-string) (lambda (_proc s) (push s sent)))
              ((symbol-function 'sql-ms) (lambda (name) (set-buffer (get-buffer-create name)) (sql-interactive-mode)
                                           (make-pipe-process :name name :buffer (current-buffer) :noquery t)))
              ((symbol-function 'sql-postgres) (lambda (name) (set-buffer (get-buffer-create name)) (sql-interactive-mode)
                                           (make-pipe-process :name name :buffer (current-buffer) :noquery t))))
      (unwind-protect
          (progn
            ;; No database saved: picked from the server's list.
            (kdb-sql-connect "ms")
            (should (equal listed '((ms "s" nil))))
            (with-current-buffer "*SQL: ms*"
              (should (equal (plist-get kdb-sql--conn :database) "B]x"))
              (call-interactively #'kdb-sql-use-database)
              (should (equal (car sent) "USE [B]]x];\ngo\n")))
            (kdb-sql-connect "pg")
            (with-current-buffer "*SQL: pg*"
              (kdb-sql-use-database "my \"db\"")
              (should (equal (car sent) (concat "\\connect \"host='h' port='5432' user='u'"
                                                " dbname='my \"\"db\"\"' sslmode='require' password='tok'\"\n")))
              (should (equal (plist-get kdb-sql--conn :database) "my \"db\"")))
            (should-not (assq 'via-sql-send sent)))
        (dolist (b '("*SQL: ms*" "*SQL: pg*")) (when (get-buffer b) (kill-buffer b)))))))

(ert-deftest sql-run-sends-the-region-or-the-whole-script ()
  (require 'sql)
  (let (sent)
    (cl-letf (((symbol-function 'sql-send-region) (lambda (beg end) (setq sent (cons beg end))))
              ((symbol-function 'kdb-sql--session) #'ignore))
      (with-temp-buffer
        (sql-mode)
        (insert "DECLARE @x INT = 1;\n\nSELECT @x;\n")
        (goto-char (point-min))
        ;; No selection: all of it, past the blank line.
        (kdb-sql-send-dwim)
        (should (equal sent (cons (point-min) (point-max))))
        (transient-mark-mode 1)
        (set-mark 1) (goto-char 20) (activate-mark)
        (kdb-sql-send-dwim)
        (should (equal sent '(1 . 20)))))))

(ert-deftest sql-comint-uses-the-exact-arguments ()
  (require 'sql)
  (let (args)
    (cl-letf (((symbol-function 'sql-comint) (lambda (_product params &rest _) (setq args params))))
      ;; Left over from an earlier connection: sql-comint-ms would make these
      ;; -U/-S and add -E, so the Go sqlcmd signs in with Windows.
      (let ((kdb-sql--args '("--server=s")) (sql-user "") (sql-password "") (sql-server "old"))
        (kdb-sql--comint 'ms '("-w" "300") "*SQL*"))
      (should (equal args '("--server=s")))
      (let ((kdb-sql--args nil))
        (should-error (kdb-sql--comint 'ms nil "*SQL*") :type 'user-error)))))

(ert-deftest sql-lines-leave-out-stderr ()
  ;; az prints update notices and warnings on stderr; they aren't the token.
  (let ((emacs (expand-file-name invocation-name invocation-directory)))
    (should (equal (kdb-sql--lines emacs "-Q" "--batch" "--eval"
                                   "(progn (message \"WARNING: newer az\") (princ \"tok\\n\"))")
                   '("tok")))
    (should-error (kdb-sql--lines emacs "-Q" "--batch" "--eval" "(kill-emacs 3)"))
    (should-error (kdb-sql--lines "no-such-program-here") :type 'user-error)))

(ert-deftest vscode-connections-read-despite-comments ()
  (let* ((dir (make-temp-file "vscode" t))
         (file (expand-file-name "Code/User/settings.json" dir)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file
            (insert "{\n  // a comment\n  \"editor.fontSize\": 14, // inline\n"
                    "  /* a block\n     comment */\n"
                    "  \"http.proxy\": \"http://proxy/x\", \"odd\": \"a,]b\",\n"
                    "  \"mssql.connections\": [\n"
                    "    {\"profileName\": \"Dev\", \"server\": \"s\", \"database\": \"d\","
                    " \"authenticationType\": \"AzureMFA\"},\n"
                    "    {\"server\": \"t\", \"database\": null, \"authenticationType\": \"SqlLogin\","
                    " \"user\": \"u\"},\n  ],\n}\n"))
          (cl-letf (((symbol-function 'getenv) (lambda (v &rest _) (and (equal v "APPDATA") dir)))
                    ;; Pretending to be Windows sends file names through
                    ;; this, which only Windows Emacs has.
                    ((symbol-function 'w32-convert-standard-filename)
                     (if (fboundp 'w32-convert-standard-filename)
                         (symbol-function 'w32-convert-standard-filename)
                       #'identity)))
            (let ((system-type 'windows-nt))
              (should (equal (kdb-sql--vscode-connections)
                             '(("Dev" :product ms :server "s" :database "d" :user nil)
                               ("t" :product ms :server "t" :database nil :user "u")))))))
      (delete-directory dir t))))

(ert-deftest sql-results-parsed-from-sqlcmd-and-psql ()
  (let ((us (string #x1f)) (rs (string #x1e)))
    ;; sqlcmd -s US -W: blocks between blank lines, a table's second line dashes.
    (should (equal (kdb-sql--parse
                    'ms (concat "name" us "n\n----" us "-\nab" us "NULL\nc" us "\n\n"
                                "hello\nMsg 208, Level 16\n"))
                   `((table ("name" "n") (("ab" "NULL") ("c" "")))
                     (text "hello\nMsg 208, Level 16"))))
    ;; psql -A -F US -R RS: header RS rows RS (N rows), one set after another;
    ;; a value may hold a newline, and an empty set is a header alone.
    (should (equal (kdb-sql--parse
                    'postgres (concat "a" us "b" rs "1" us "x,y" rs "(1 row)\n"
                                      "multi" rs "l1\nl2" rs "(1 row)\n"
                                      "none" rs "(0 rows)\n"))
                   '((table ("a" "b") (("1" "x,y")))
                     (table ("multi") (("l1\nl2")))
                     (table ("none") nil))))))

(ert-deftest sql-results-shown-as-org-tables ()
  (let ((buf (kdb-sql--show-results
              " *test sql results*"
              '((table ("a" "b|c") (("1" "two\nlines")))
                (text "Msg 1"))
              "test")))
    (unwind-protect
        (with-current-buffer buf
          (should (derived-mode-p 'org-mode))
          (should (string-match-p "^\\* Result 1 (1 row)$" (buffer-string)))
          ;; | and newlines in values don't break the table.
          (goto-char (point-min))
          (re-search-forward "^| a")
          (should (org-at-table-p))
          (should (equal (org-table-to-lisp) '(("a" "b¦c") hline ("1" "two lines"))))
          (should (string-match-p "#\\+begin_example\nMsg 1\n#\\+end_example" (buffer-string))))
      (kill-buffer buf))))

(ert-deftest sql-names-quoted-for-each-product ()
  (should (equal (kdb-sql--qualified 'ms '("dbo" . "a]b")) "[dbo].[a]]b]"))
  (should (equal (kdb-sql--qualified 'postgres '("public" . "a\"b")) "\"public\".\"a\"\"b\""))
  (should (equal (kdb-sql--literal "O'Brien") "'O''Brien'")))

(ert-deftest sql-results-parsed-edge-cases ()
  (let ((us (string #x1f)) (rs (string #x1e)))
    ;; SELECT COUNT(*): a blank header, which the block trimming takes.
    (should (equal (kdb-sql--parse 'ms "  \n-\n11484\n")
                   '((table ("") (("11484"))))))
    ;; SELECT COUNT(*), 7: two unnamed columns keep a header, as sqlcmd
    ;; prints it (with spaces) and without; the dashes aren't a row.
    (should (equal (kdb-sql--parse 'ms (concat " " us " \n-" us "-\n11484" us "7\n"))
                   '((table ("" " ") (("11484" "7"))))))
    (should (equal (kdb-sql--parse 'ms (concat us "\n-" us "-\n1" us "2\n"))
                   '((table ("" "") (("1" "2"))))))
    ;; CRLF, as sqlcmd writes on Windows.
    (should (equal (kdb-sql--parse 'ms (concat "a" us "b\r\n-" us "-\r\n1" us "2\r\n"))
                   '((table ("a" "b") (("1" "2"))))))
    ;; psql: a value that looks like the footer doesn't end the table.
    (should (equal (kdb-sql--parse 'postgres (concat "v" rs "(1 row) x" rs "(1 row)" rs "(2 rows)\n"))
                   '((table ("v") (("(1 row) x") ("(1 row)"))))))))

(defun test-sql-dead-process ()
  (let ((p (make-pipe-process :name "test-dead" :noquery t)))
    (delete-process p)
    p))

(ert-deftest sql-query-command-lines-and-cleanup ()
  (let ((us (string #x1f)) plist got)
    (cl-letf (((symbol-function 'make-process) (lambda (&rest args) (setq plist args) 'started))
              ((symbol-function 'kdb-sql--pg-environment) (lambda () process-environment)))
      ;; sqlcmd: a batch of its own for NOCOUNT, whole values, messages on
      ;; stderr, no $(name) substitution.
      (let ((conn '(:product ms :server "s" :database "d")))
        (kdb-sql--query conn "CREATE VIEW v AS SELECT 1 AS a;" (lambda (r) (setq got r)))
        (let* ((cmd (plist-get plist :command))
               (file (car (last cmd)))
               (err-pipe (plist-get plist :stderr)))
          (should (equal (cdr cmd) (append (kdb-sql--ms-args conn)
                                           (list "-s" us "-W" "-y" "8000" "-r" "1" "-x" "-i" file))))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         "SET NOCOUNT ON;\nGO\nCREATE VIEW v AS SELECT 1 AS a;\n"))
          ;; It finishes: the results, stderr last, nothing left behind.
          (with-current-buffer (plist-get plist :buffer) (insert "a\n-\n1\n"))
          (with-current-buffer (process-buffer err-pipe) (insert "Msg 1\n"))
          (funcall (plist-get plist :sentinel) (test-sql-dead-process) "finished\n")
          (should (equal got '((table ("a") (("1"))) (text "Msg 1"))))
          (should-not (file-exists-p file))
          (should-not (buffer-live-p (plist-get plist :buffer)))
          (should-not (buffer-live-p (process-buffer err-pipe)))
          (should-not (process-live-p err-pipe))))
      ;; psql: the script as is.
      (kdb-sql--query '(:product postgres :server "h" :database "db" :user "u") "SELECT 1;" #'ignore)
      (let* ((cmd (plist-get plist :command))
             (file (car (last cmd))))
        (should (equal (car cmd) "psql"))
        (should (equal (car (last cmd 2)) "-f"))
        (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "SELECT 1;\n"))
        (funcall (plist-get plist :sentinel) (test-sql-dead-process) "finished\n")))))

(ert-deftest sql-query-quit-at-the-password-leaves-nothing ()
  (let ((buffers (buffer-list))
        (processes (process-list))
        (files (directory-files temporary-file-directory nil "\\`kdb-sql.*\\.sql\\'")))
    (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (signal 'quit nil))))
      ;; C-g isn't an error, so not should-error.
      (should (eq (condition-case nil
                      (kdb-sql--query '(:product ms :server "s" :database "d" :user "u")
                                      "SELECT 1;" #'ignore)
                    (quit 'quit))
                  'quit)))
    (should-not (seq-difference (buffer-list) buffers))
    (should-not (seq-difference (process-list) processes))
    (should (equal (directory-files temporary-file-directory nil "\\`kdb-sql.*\\.sql\\'") files))))

(ert-deftest sql-session-conn-is-a-copy ()
  ;; C-c C-u changes the session's own in place; a table list keeps its database.
  (with-temp-buffer
    (sql-interactive-mode)
    (make-pipe-process :name "test-copy" :buffer (current-buffer) :noquery t)
    (setq kdb-sql--conn (list :product 'ms :server "s" :database "a"))
    (let ((conn (kdb-sql--session-conn)))
      (should (equal conn kdb-sql--conn))
      (plist-put kdb-sql--conn :database "b")
      (should (equal (plist-get conn :database) "a")))))

(ert-deftest sql-table-list-and-its-commands ()
  (let (listed ran
        (case-fold-search nil))         ; upper case is the point
    (cl-letf (((symbol-function 'kdb-sql--session-conn) (lambda () (list :product 'ms :server "s" :database "d")))
              ((symbol-function 'kdb-sql--query)
               (lambda (_conn sql callback)
                 (setq listed sql)
                 (funcall callback '((table ("TABLE_SCHEMA" "TABLE_NAME" "TABLE_TYPE")
                                            (("dbo" "a" "BASE TABLE") ("x y" "it's" "VIEW")))))))
              ((symbol-function 'kdb-sql--run-and-show) (lambda (_conn sql &rest _) (push sql ran)))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (with-temp-buffer (kdb-sql-tables))
            (should (string-match-p "FROM INFORMATION_SCHEMA\\.TABLES" listed))
            (with-current-buffer "*SQL tables: d*"
              (should (equal (mapcar #'car tabulated-list-entries) '(("dbo" . "a") ("x y" . "it's"))))
              (should (equal (aref (cadr (car tabulated-list-entries)) 2) "TABLE"))
              ;; Odd names, quoted in the SQL that RET and s build.
              (goto-char (point-min))
              (forward-line 1)
              (kdb-sql-tables-columns)
              (kdb-sql-tables-select)
              (should (member "SELECT TOP 100 * FROM [x y].[it's];" ran))
              (should (seq-find (lambda (q) (string-match-p
                                             "FROM INFORMATION_SCHEMA\\.COLUMNS WHERE TABLE_SCHEMA = 'x y' AND TABLE_NAME = 'it''s'"
                                             q))
                                ran))
              ;; i and g once the script is gone.
              (setq kdb-sql--script (generate-new-buffer "gone.sql"))
              (kill-buffer kdb-sql--script)
              (should-error (kdb-sql-tables-insert) :type 'user-error)
              (should-error (kdb-sql-tables-refresh) :type 'user-error)))
        (when (get-buffer "*SQL tables: d*") (kill-buffer "*SQL tables: d*"))))))

(ert-deftest vscode-connections-survive-a-broken-settings-file ()
  (let* ((dir (make-temp-file "vscode" t))
         (file (expand-file-name "Code/User/settings.json" dir)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          ;; A long string, and a file that isn't JSON at all.
          (with-temp-file file
            (insert "{\"x\": \"" (make-string 200000 ?a) "\", /* " (make-string 50000 ?b) " */\n"
                    "\"mssql.connections\": [{\"server\": \"s\"}]}"))
          (cl-letf (((symbol-function 'getenv) (lambda (v &rest _) (and (equal v "APPDATA") dir)))
                    ;; Pretending to be Windows sends file names through
                    ;; this, which only Windows Emacs has.
                    ((symbol-function 'w32-convert-standard-filename)
                     (if (fboundp 'w32-convert-standard-filename)
                         (symbol-function 'w32-convert-standard-filename)
                       #'identity)))
            (let ((system-type 'windows-nt))
              (should (equal (kdb-sql--vscode-connections)
                             '(("s" :product ms :server "s" :database nil :user nil))))
              (with-temp-file file (insert "{ not json"))
              (should-not (kdb-sql--vscode-connections)))))
      (delete-directory dir t))))

(ert-deftest sql-menu-from-any-buffer ()
  (require 'transient)
  (should (eq (key-binding (kbd "C-c d")) #'kdb-sql))
  (should (commandp 'kdb-sql-menu))
  ;; Every command the menu offers exists.
  (dolist (cmd '(kdb-sql-connect kdb-sql-new-script kdb-sql-open-script kdb-sql-send-dwim
                 kdb-sql-send-statement kdb-sql-run-to-org kdb-sql-use-session
                 kdb/export-deliverable kdb-sql-tables kdb-sql-use-database
                 kdb-sql-switch-session kdb-sql-disconnect))
    (should (commandp cmd)))
  (with-temp-buffer
    (should (string-match-p "\\`SQL: not connected" (kdb-sql--menu-status)))))

(ert-deftest sql-run-from-any-buffer-links-a-session ()
  ;; A note or a plain file runs too: linked to the only session, or the one
  ;; picked from several, or a new connection when none is open.
  (let* ((a (get-buffer-create "*SQL: a*"))
         (pa (make-pipe-process :name "test-a" :buffer a :noquery t))
         (b (get-buffer-create "*SQL: b*"))
         (pb nil)
         sent asked connected)
    (dolist (s (list a b))
      (with-current-buffer s
        (sql-interactive-mode)
        (setq kdb-sql--conn (list :product 'ms :server "s" :database (buffer-name s)))))
    (cl-letf (((symbol-function 'sql-send-region)
               (lambda (&rest _) (push (list (if (eq this-command 'statement) 'statement 'buffer) sql-buffer)
                                       sent)))
              ((symbol-function 'completing-read)
               (lambda (_prompt coll &rest _) (setq asked coll) "*SQL: b*"))
              ((symbol-function 'kdb-sql-connect)
               (lambda (name) (interactive (list "x")) (setq connected name)
                 (setq-local sql-buffer "*SQL: a*"))))
      (unwind-protect
          (progn
            ;; One session open: used, and the buffer linked to it.
            (with-temp-buffer
              (text-mode)
              (should (string-match-p "uses the open session" (kdb-sql--menu-status)))
              (kdb-sql-send-dwim)
              (should (equal (car sent) '(buffer "*SQL: a*")))
              (should (string-match-p "runs on \\*SQL: a\\*" (kdb-sql--menu-status)))
              (let ((this-command 'statement)) (kdb-sql-send-statement))
              (should (equal (car sent) '(statement "*SQL: a*")))
              (should-not asked))
            ;; Two open: asked, once.
            (setq pb (make-pipe-process :name "test-b" :buffer b :noquery t))
            (with-temp-buffer
              (kdb-sql-send-dwim)
              (should (equal (car sent) '(buffer "*SQL: b*")))
              (should (equal (sort (copy-sequence asked) #'string<) '("*SQL: a*" "*SQL: b*")))
              (setq asked nil)
              (kdb-sql-send-dwim)
              (should-not asked))
            ;; None open: connects first.
            (delete-process pa)
            (delete-process pb)
            (with-temp-buffer
              (setq pa (make-pipe-process :name "test-a2" :buffer a :noquery t))
              (delete-process pa)
              (cl-letf (((symbol-function 'kdb-sql--linked)
                         (let ((calls 0)) (lambda () (when (> (setq calls (1+ calls)) 1) a)))))
                (kdb-sql-send-dwim))
              (should (equal connected "x"))))
        (dolist (p (list pa pb)) (when (and p (process-live-p p)) (delete-process p)))
        (kill-buffer a)
        (kill-buffer b)))))

(ert-deftest sql-new-script-opens-a-connected-buffer ()
  (let (connected-from)
    (cl-letf (((symbol-function 'kdb-sql-connect)
               (lambda (name) (setq connected-from (list name (current-buffer) major-mode)))))
      (save-window-excursion
        (kdb-sql-new-script "dev x")
        (unwind-protect
            (progn
              (should (equal (car connected-from) "dev x"))
              (should (eq (nth 2 connected-from) 'sql-mode))
              (should (equal (buffer-name (nth 1 connected-from)) "dev x.sql")))
          (kill-buffer (nth 1 connected-from)))))))

(ert-deftest sql-sessions-listed-switched-and-closed ()
  (let* ((a (get-buffer-create "*SQL: a*"))
         (pa (make-pipe-process :name "test-a" :buffer a :noquery t))
         (dead (get-buffer-create "*SQL: dead*")))
    (unwind-protect
        (progn
          (with-current-buffer a (sql-interactive-mode)
                               (setq kdb-sql--conn (list :product 'ms :server "s" :database "A")))
          (with-current-buffer dead (sql-interactive-mode)
                               (setq kdb-sql--conn (list :product 'ms :server "s" :database "D")))
          ;; Only live sessions, and one with no process isn't one.
          (should (equal (kdb-sql--sessions) (list a)))
          (with-current-buffer a
            (should (string-match-p "\\`SQL: this buffer runs on \\*SQL: a\\*, A\\'" (kdb-sql--menu-status))))
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "*SQL: a*")))
            (save-window-excursion
              (kdb-sql-switch-session)
              (should (eq (window-buffer) a)))
            (with-temp-buffer (kdb-sql-disconnect)))
          (should-not (process-live-p pa))
          (should-not (kdb-sql--sessions))
          (should-error (kdb-sql-switch-session) :type 'user-error))
      (when (process-live-p pa) (delete-process pa))
      (kill-buffer a)
      (kill-buffer dead))))

(ert-deftest sql-new-script-cancelled-leaves-nothing ()
  (let ((buffers (buffer-list)))
    (cl-letf (((symbol-function 'kdb-sql-connect) (lambda (_) (user-error "No token"))))
      (save-window-excursion
        (should-error (kdb-sql-new-script "dev y") :type 'user-error)))
    (should-not (seq-difference (buffer-list) buffers))))

(ert-deftest sql-menu-has-no-autoloaded-entries ()
  ;; transient loads autoloaded suffixes as the menu opens: an autoload
  ;; from org there would load org on the first C-c d.
  (require 'transient)
  (let (cmds)
    (cl-labels ((walk (x) (cond ((and (symbolp x) (commandp x)) (push x cmds))
                                ((consp x) (walk (car x)) (walk (cdr x)))
                                ((vectorp x) (mapc #'walk x)))))
      (walk (get 'kdb-sql-menu 'transient--layout)))
    (should (memq 'kdb-sql-connect cmds))
    (should-not (seq-filter (lambda (c) (autoloadp (symbol-function c))) cmds))))

(ert-deftest sql-script-menu-status-and-closing-its-own-session ()
  (let* ((sqli (get-buffer-create "*SQL: b*"))
         (proc (make-pipe-process :name "test-b" :buffer sqli :noquery t))
         (script (generate-new-buffer "b.sql")))
    (unwind-protect
        (progn
          (with-current-buffer sqli
            (sql-interactive-mode)
            (setq kdb-sql--conn (list :product 'ms :server "s" :database "B")))
          (with-current-buffer script
            (sql-mode)
            (setq-local sql-buffer (buffer-name sqli))
            (should (string-match-p "\\`SQL: this buffer runs on \\*SQL: b\\*, B\\'" (kdb-sql--menu-status)))
            ;; From the script: its own session, no asking.
            (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
              (kdb-sql-disconnect)))
          (should-not (process-live-p proc)))
      (when (process-live-p proc) (delete-process proc))
      (kill-buffer script)
      (kill-buffer sqli))))

(ert-deftest sql-connect-from-any-buffer-links-it ()
  ;; sql.el links only sql-mode buffers to the session they start.
  (require 'sql)
  (let ((kdb-sql-connections '(("ms" :product ms :server "s" :database "d")))
        (note (generate-new-buffer "notes.md")))
    (cl-letf (((symbol-function 'kdb-sql--vscode-connections) #'ignore)
              ((symbol-function 'kdb-sql--pick-database) (lambda (&rest _) "d"))
              ((symbol-function 'sql-ms) (lambda (name) (pop-to-buffer (get-buffer-create name)))))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer note)
            (text-mode)
            (kdb-sql-connect "ms")
            (should (eq (window-buffer (selected-window)) note))
            (should (local-variable-p 'sql-buffer note))
            (should (equal (buffer-local-value 'sql-buffer note) "*SQL: ms*"))
            (should (eq (buffer-local-value 'major-mode note) 'text-mode)))
        (kill-buffer note)
        (when (get-buffer "*SQL: ms*") (kill-buffer "*SQL: ms*"))))))

(ert-deftest sql-run-on-an-ended-session-says-why ()
  ;; An expired az sign-in ends sqlcmd at once: say that, don't reconnect.
  (let ((gone (get-buffer-create "*SQL: gone*"))
        connected)
    (with-current-buffer gone (insert "AADSTS50078: Presented multi-factor authentication has expired\n"))
    (cl-letf (((symbol-function 'kdb-sql-connect) (lambda (&rest _) (interactive) (setq connected t))))
      (unwind-protect
          (with-temp-buffer
            (setq-local sql-buffer "*SQL: gone*")
            (let ((err (should-error (kdb-sql-send-dwim) :type 'user-error)))
              (should (string-match-p "\\*SQL: gone\\* has ended: AADSTS50078" (cadr err))))
            (should-not connected))
        (kill-buffer gone)))))

(ert-deftest sql-fresh-script-links-the-open-session ()
  ;; sql-mode makes `sql-buffer' local, nil until a first session: that's
  ;; not an ended one, and Run links the open session.
  (let* ((a (get-buffer-create "*SQL: a*"))
         (pa (make-pipe-process :name "test-a" :buffer a :noquery t))
         sent)
    (with-current-buffer a
      (sql-interactive-mode)
      (setq kdb-sql--conn (list :product 'ms :server "s" :database "A")))
    (cl-letf (((symbol-function 'sql-send-region) (lambda (&rest _) (push sql-buffer sent))))
      (unwind-protect
          (with-temp-buffer
            (sql-mode)
            (setq sql-buffer nil)
            (kdb-sql-send-dwim)
            (should (equal sent '("*SQL: a*"))))
        (delete-process pa)
        (kill-buffer a)))))

(ert-deftest sql-other-buffers-dont-take-the-last-session ()
  ;; sql.el sets the default `sql-buffer' to the last session; only a
  ;; buffer's own link counts.
  (let ((a (get-buffer-create "*SQL: a*"))
        (old (default-value 'sql-buffer)))
    (let ((pa (make-pipe-process :name "test-a" :buffer a :noquery t)))
      (unwind-protect
          (progn
            (with-current-buffer a (sql-interactive-mode))
            (setq-default sql-buffer "*SQL: a*")
            (with-temp-buffer
              (text-mode)
              (should-not (kdb-sql--linked))))
        (setq-default sql-buffer old)
        (delete-process pa)
        (kill-buffer a)))))

(ert-deftest sql-ended-results-buffer-says-so ()
  ;; Its own session ended (an expired sign-in): not a live link.
  (let ((gone (get-buffer-create "*SQL: gone*")))
    (unwind-protect
        (with-current-buffer gone
          (sql-interactive-mode)
          (setq-local sql-buffer "*SQL: gone*")
          (insert "AADSTS50078: expired\n")
          (should-not (kdb-sql--linked))
          (should-not (string-match-p "runs on" (kdb-sql--menu-status)))
          (should-error (kdb-sql-send-dwim) :type 'user-error))
      (kill-buffer gone))))

(ert-deftest sql-named-database-read-from-the-text-or-the-buffer ()
  (with-temp-buffer
    (insert "-- Database: TopDb\n-- what this does\n\nSELECT 1;\n")
    (should (equal (kdb-sql--named-database "-- database: Other\nSELECT 2;") "Other"))
    ;; A selection without one: the buffer's, near the top.
    (should (equal (kdb-sql--named-database "SELECT 2;") "TopDb"))
    (erase-buffer)
    (should-not (kdb-sql--named-database "SELECT 2; -- no database here"))))

(ert-deftest sql-run-switches-to-the-named-database-first ()
  (let* ((a (get-buffer-create "*SQL: a*"))
         (pa (make-pipe-process :name "test-a" :buffer a :noquery t))
         switched sent shown)
    (with-current-buffer a
      (sql-interactive-mode)
      (setq kdb-sql--conn (list :product 'postgres :server "h" :database "postgres" :user "u")))
    (cl-letf (((symbol-function 'kdb-sql-use-database)
               (lambda (db) (push db switched)
                 (with-current-buffer a (setq kdb-sql--conn (plist-put kdb-sql--conn :database db)))))
              ((symbol-function 'sql-send-region)
               (lambda (beg end) (push (buffer-substring-no-properties beg end) sent)))
              ((symbol-function 'kdb-sql--run-and-show)
               (lambda (conn &rest _) (setq shown conn))))
      (unwind-protect
          (with-temp-buffer
            (setq-local sql-buffer "*SQL: a*")
            (insert "-- database: inventory\nSELECT count(*) FROM t;\n")
            (kdb-sql-send-dwim)
            (should (equal switched '("inventory")))
            (should (string-prefix-p "-- database: inventory" (car sent)))
            ;; Already there: no switch.
            (kdb-sql-send-dwim)
            (should (equal switched '("inventory")))
            ;; The statement at point, with the buffer's line at the top.
            (goto-char (point-max))
            (insert "\n-- database: other\n\nSELECT 2;\n")
            (backward-char 2)
            (kdb-sql-send-statement)
            (should (equal (car switched) "inventory"))   ; top of buffer still names inventory
            ;; Org results: their own connection on the named one; the session stays.
            (with-current-buffer a (setq kdb-sql--conn (plist-put kdb-sql--conn :database "postgres")))
            (kdb-sql-run-to-org)
            (should (equal (plist-get shown :database) "inventory"))
            (should (equal (plist-get (buffer-local-value 'kdb-sql--conn a) :database) "postgres")))
        (delete-process pa)
        (kill-buffer a)))))

(ert-deftest sql-postgres-switch-uses-a-fresh-token ()
  (cl-letf (((symbol-function 'kdb-sql--az-token) (lambda () "eyJ.tok")))
    (should (equal (kdb-sql--use-command '(:product postgres :server "h" :user "db admins") "it's")
                   (concat "\\connect \"host='h' port='5432' user='db admins' dbname='it\\'s'"
                           " sslmode='require' password='eyJ.tok'\"\n")))
    (should (equal (kdb-sql--use-command '(:product ms :server "s") "a]b") "USE [a]]b];\ngo\n"))))

(ert-deftest fido-keeps-orderless-and-scrolling ()
  (require 'icomplete)
  (require 'orderless)
  (with-temp-buffer
    (let ((icomplete-mode t))
      ;; As fido's setup leaves the minibuffer.
      (setq-local completion-styles '(flex)
                  completion-category-defaults '((buffer (styles flex basic)))
                  icomplete-scroll nil)
      (kdb-orderless-override-fido)
      (should (equal completion-styles '(orderless basic)))
      (should-not completion-category-defaults)
      (should icomplete-scroll))))

(ert-deftest pane-keys-m-o-then-o-or-a-digit ()
  (should (eq (keymap-lookup nil "M-o") #'kdb-pane-next))
  ;; After M-o, o keeps going; a digit picks a pane and ends it.
  (should (eq (get 'kdb-pane-next 'repeat-map) 'kdb-pane-map))
  (should-not (get 'kdb-pane-select 'repeat-map))
  (should (eq (keymap-lookup kdb-pane-map "o") #'kdb-pane-next))
  (should (eq (keymap-lookup kdb-pane-map "3") #'kdb-pane-select))
  ;; Emacs's own commands keep their behaviour.
  (dolist (cmd '(windmove-up split-window-below delete-window))
    (should-not (get cmd 'repeat-map)))
  ;; C-c w, the old pane grid, is the web browser's now.
  (should (eq (keymap-lookup nil "C-c w w") #'kdb-web-open)))

(ert-deftest panes-are-numbered-and-chosen-by-number ()
  (delete-other-windows)
  (should-not (kdb-pane-number))                    ; one pane: no number
  (split-window-right)
  (split-window-below)
  (let ((panes (kdb-pane--windows)))
    (should (= 3 (length panes)))
    (with-selected-window (nth 1 panes)
      (should (equal (substring-no-properties (kdb-pane-number)) " 2 ")))
    ;; M-o 3: the third pane.
    (let ((last-command-event ?3))
      (call-interactively #'kdb-pane-select))
    (should (eq (selected-window) (nth 2 panes)))
    (should-error (kdb-pane-select 9) :type 'user-error))
  (delete-other-windows))

(ert-deftest tab-layout-read-from-windows-and-saved-tabs ()
  (tab-bar-mode 1)
  (delete-other-windows)
  (let ((a (get-buffer-create "*lay a*")) (b (get-buffer-create "*lay b*")))
    (switch-to-buffer a)
    (split-window-right)
    (other-window 1)
    (switch-to-buffer b)
    ;; This tab, from its windows: two halves side by side, b selected.
    (let ((panes (kdb-tab--layout-panes (tab-bar--current-tab))))
      (should (= 2 (length panes)))
      (should (< (nth 0 (car panes)) 0.01))
      (should (> (nth 0 (cadr panes)) 0.4))
      (should (eq (nth 4 (cadr panes)) b))
      (should (nth 5 (cadr panes))))
    ;; Another tab: from its saved layout, the same.
    (tab-bar-new-tab)
    (let* ((saved (seq-find (lambda (tb) (not (eq (car tb) 'current-tab))) (tab-bar-tabs)))
           (panes (kdb-tab--layout-panes saved)))
      (should (= 2 (length panes)))
      (should (eq (nth 4 (car panes)) a))
      (should (> (nth 0 (cadr panes)) 0.4))
      (should (< (abs (- (nth 2 (car panes)) 0.5)) 0.05)))
    ;; Drawn, each pane filled by its session's state; reused when unchanged.
    (when (image-type-available-p 'svg)
      (let* ((kdb-claude--waiting-drawn (list (cons b 'input)))
             (panes (list (list 0 0 0.5 1 a nil) (list 0.5 0 0.5 1 b t)))
             (img (kdb-tab--layout-image panes))
             (svg (plist-get (cdr img) :data)))
        (should (eq (car img) 'image))
        (should (string-match-p (regexp-quote (face-foreground 'warning nil t)) svg))
        (should (eq img (kdb-tab--layout-image panes)))))
    (tab-bar-close-other-tabs)
    (tab-bar-mode -1)
    (delete-other-windows)
    (kill-buffer a) (kill-buffer b)))

(ert-deftest tab-layout-image-reads-the-redraw-snapshot ()
  ;; What the 1 s redraw last saw, not a fresh scan for each tab.
  (skip-unless (image-type-available-p 'svg))
  (let* ((b (get-buffer-create "*lay snap*"))
         (panes (list (list 0 0 1 1 b t)))
         (warn (regexp-quote (face-foreground 'warning nil t)))
         (had (boundp 'kdb-claude--waiting-drawn))
         (old (bound-and-true-p kdb-claude--waiting-drawn)))
    (cl-letf (((symbol-function 'kdb-claude--waiting) (lambda () (list (cons b 'input)))))
      (unwind-protect
          (progn
            ;; init-claude-workflow not loaded yet: nothing filled.
            (makunbound 'kdb-claude--waiting-drawn)
            (should-not (string-match-p warn (plist-get (cdr (kdb-tab--layout-image panes)) :data)))
            (setq kdb-claude--waiting-drawn nil)
            (should-not (string-match-p warn (plist-get (cdr (kdb-tab--layout-image panes)) :data)))
            (setq kdb-claude--waiting-drawn (list (cons b 'input)))
            (should (string-match-p warn (plist-get (cdr (kdb-tab--layout-image panes)) :data))))
        (if had (setq kdb-claude--waiting-drawn old) (makunbound 'kdb-claude--waiting-drawn))
        (kill-buffer b)))))

(ert-deftest pane-layouts-cycle-keeping-buffers ()
  (delete-other-windows)
  (let ((bufs (mapcar (lambda (n) (get-buffer-create (format "*pane %d*" n))) '(1 2 3 4))))
    (switch-to-buffer (nth 0 bufs))
    (dolist (b (cdr bufs)) (select-window (split-window-right)) (switch-to-buffer b))
    (select-window (nth 2 (kdb-pane--windows)))            ; the third pane
    (should (eq (kdb-pane--layout-now) 'columns))
    (dolist (expected '(rows grid main columns))
      (kdb-pane-layout)
      (should (eq (kdb-pane--layout-now) expected))
      ;; Same buffers, same order, same pane selected.
      (should (equal (mapcar #'window-buffer (kdb-pane--windows)) bufs))
      (should (eq (window-buffer) (nth 2 bufs))))
    (should (eq (keymap-lookup kdb-pane-map "l") #'kdb-pane-layout))
    ;; Two panes: just columns and rows, each press changing something.
    (delete-other-windows)
    (switch-to-buffer (nth 0 bufs))
    (set-window-buffer (split-window-right) (nth 1 bufs))
    (dolist (expected '(rows columns rows))
      (kdb-pane-layout)
      (should (eq (kdb-pane--layout-now) expected)))
    ;; A side panel stays; a pane keeps its parameters and dedication.
    (let* ((side-buf (get-buffer-create "*pane side*"))
           (side (display-buffer-in-side-window side-buf '((side . bottom)))))
      (set-window-parameter (get-buffer-window (nth 1 bufs)) 'kdb-claude-session "s1")
      (set-window-dedicated-p (get-buffer-window (nth 1 bufs)) t)
      (kdb-pane-layout)
      (should (window-live-p side))
      (should (eq (window-buffer side) side-buf))
      (should (eq (kdb-pane--layout-now) 'columns))
      (let ((w (get-buffer-window (nth 1 bufs))))
        (should (equal (window-parameter w 'kdb-claude-session) "s1"))
        (should (window-dedicated-p w)))
      (should-not (window-parameter (get-buffer-window (nth 0 bufs)) 'kdb-claude-session))
      (set-window-dedicated-p (get-buffer-window (nth 1 bufs)) nil)
      (delete-window side)
      (kill-buffer side-buf))
    (delete-other-windows)
    (mapc #'kill-buffer bufs)))

(ert-deftest pane-map-ends-a-moment-after-landing ()
  ;; o or a digit typed after a pause is text, not another pane command.
  (should (eql (get 'kdb-pane-next 'repeat-exit-timeout) 1))
  (should (eql (get 'kdb-pane-layout 'repeat-exit-timeout) 1)))

(ert-deftest mode-line-chats-and-global-info ()
  ;; A file's ** shows; a chat or shell isn't a file, so none.
  (with-temp-buffer
    (insert "x")
    (should (equal (kdb-mode-line-file-state) "    ")))
  (let ((file (make-temp-file "ml")))
    (with-current-buffer (find-file-noselect file)
      (insert "x")
      (should (equal (substring-no-properties (kdb-mode-line-file-state)) " ** "))
      (set-buffer-modified-p nil)
      (kill-buffer))
    (delete-file file))
  ;; The time, battery and Claude count are on the tab bar, not each pane;
  ;; with no tab bar, or one without them, each pane has them.
  (let ((global-mode-string '("" "12:00")) seen)
    (tab-bar-mode 1)
    (unwind-protect
        (progn
          (should-not (assq 'global-mode-string (kdb-mode-line-misc)))
          (let ((tab-bar-format '(tab-bar-format-tabs)))
            (should (assq 'global-mode-string (kdb-mode-line-misc)))))
      (tab-bar-mode -1))
    (should (assq 'global-mode-string (kdb-mode-line-misc)))
    ;; Batch format-mode-line renders nothing, so check what it's given.
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (f &rest _) (push f seen) "")))
      (kdb-tab-bar-status)
      (should (member global-mode-string seen))))
  (should (memq 'kdb-tab-bar-status tab-bar-format)))

(ert-deftest completion-preview-waits-for-a-pause ()
  (should (numberp completion-preview-idle-delay)))

(ert-deftest vc-state-not-refreshed-by-auto-revert ()
  ;; No git runs from a revert; only the file's state is forgotten, for
  ;; diff-hl to ask again.  Any other caller still refreshes.
  (let (asked)
    (cl-letf (((symbol-function 'vc-backend) (lambda (f) (push f asked) nil)))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "kdb-vc-test.el" temporary-file-directory))
        (vc-file-setprop buffer-file-name 'vc-state 'up-to-date)
        (let ((auto-revert-buffer-in-progress t))
          (vc-refresh-state))
        (should-not asked)
        (should-not (vc-file-getprop buffer-file-name 'vc-state))
        (vc-refresh-state)
        (should asked)
        (setq buffer-file-name nil)))))

(ert-deftest eglot-without-semantic-tokens-or-inlay-hints ()
  (require 'eglot)
  (should (memq :semanticTokensProvider eglot-ignored-server-capabilities))
  (should (memq :inlayHintProvider eglot-ignored-server-capabilities))
  (should (> eglot-send-changes-idle-time 0)))

(ert-deftest treesit-grammar-found-by-its-file ()
  (let* ((dir (make-temp-file "kdb-ts" t))
         (treesit-extra-load-path (list dir))
         loaded)
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _) (push lang loaded) nil)))
      (unwind-protect
          (progn
            (write-region "" nil (expand-file-name (concat "libtree-sitter-kdbfake" module-file-suffix) dir))
            (should (kdb-treesit-grammar-p 'kdbfake))
            (should-not (kdb-treesit-grammar-p 'kdbnone))
            (should-not (memq 'kdbfake loaded))
            (when (eq system-type 'windows-nt)
              (should-not loaded)))
        (delete-directory dir t)))))

(ert-deftest backups-in-their-own-folder ()
  (should (equal backup-directory-alist
                 `((".*" . ,(expand-file-name "backup/" user-emacs-var-directory))))))

(ert-deftest project-exclusions-added-once ()
  ;; The project settings run again on a reload of init.el.
  (require 'project)
  (let ((vc-directory-exclusion-list (copy-sequence vc-directory-exclusion-list))
        (form (with-temp-buffer
                (insert-file-contents (symbol-file 'kdb-spell-setup 'defun))
                (let (f)
                  (while (not (and (eq (car-safe f) 'use-package) (eq (cadr f) 'project)))
                    (setq f (read (current-buffer))))
                  f))))
    (eval form t)
    (let ((once (copy-sequence vc-directory-exclusion-list)))
      (eval form t)
      (should (equal vc-directory-exclusion-list once)))))

;; Wheel scrolling leaves the cursor at its place; a key goes back, a click doesn't.
(ert-deftest wheel-scroll-keeps-the-cursor-place ()
  (with-temp-buffer
    (insert (make-string 100 ?x))
    (set-window-buffer (selected-window) (current-buffer))
    (goto-char 10)
    (cl-letf (((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) nil)))
      (let ((this-command 'pixel-scroll-precision))
        (kdb-scroll--pre-command)
        (goto-char 80)                                      ; carried along
        (kdb-scroll--post-command))
      (should-not cursor-type)                              ; its place is out of view
      (let ((this-command 'forward-char) (last-command-event ?f))
        (kdb-scroll--pre-command))
      (should (= (point) 10))
      (should (equal cursor-type (default-value 'cursor-type)))
      (should-not kdb-scroll--home)
      (let ((this-command 'mwheel-scroll))
        (kdb-scroll--pre-command)
        (goto-char 80)
        (kdb-scroll--post-command))
      (let ((this-command 'mouse-set-point)
            (last-command-event '(mouse-1 (nil 50))))
        (kdb-scroll--pre-command))
      (should (= (point) 80))
      (should (equal cursor-type (default-value 'cursor-type))))))

;; NEO Emacs trusts the system's roots (a company proxy's) from a file made weekly.
(ert-deftest neomacs-system-roots-exported-and-reused ()
  (let* ((package-user-dir (make-temp-file "roots" t))
         (system-type 'darwin)
         (calls 0)
         (output "-----BEGIN CERTIFICATE-----\nMIIB\n-----END CERTIFICATE-----\n"))
    (unwind-protect
        (cl-letf (((symbol-function 'call-process)
                   (lambda (program &rest _) (should (equal program "security"))
                     (cl-incf calls) (insert output) 0)))
          (let ((file (kdb-neomacs--system-roots)))
            (should (equal file (expand-file-name "system-roots.pem" package-user-dir)))
            (should (equal (kdb-neomacs--system-roots) file))
            (should (= calls 1)))                       ; this week's is reused
          ;; Nothing exported: no file to trust, and the next start tries again.
          (delete-file (expand-file-name "system-roots.pem" package-user-dir))
          (setq output "")
          (should-not (kdb-neomacs--system-roots))
          (should-not (file-exists-p (expand-file-name "system-roots.pem" package-user-dir)))
          (should-not (kdb-neomacs--system-roots))
          (should (= calls 3))
          (let ((system-type 'gnu/linux))                ; its CA bundle is listed already
            (should-not (kdb-neomacs--system-roots))))
      (delete-directory package-user-dir t))))

;; NEO Emacs: its GPU terminal kept the size of its window.
(ert-deftest neomacs-terminal-fits-its-window ()
  (let (sized)
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (setq-local neo-term--id 7)
      (cl-letf (((symbol-function 'neo-term--resize) (lambda (&rest args) (setq sized args))))
        (kdb-neo-term--fit (selected-window)))
      (should (equal sized (list 7 (window-max-chars-per-line) (window-body-height)))))))

;; NEO Emacs's terminal: one cursor, and C-x, C-g and C-h stay Emacs's.
(ert-deftest neo-term-leaves-emacs-its-keys ()
  (let ((file (expand-file-name "~/.local/share/neomacs/current/share/neomacs/lisp/neo-term.el")))
    (skip-unless (file-exists-p file))
    (load file nil t)
    (dolist (key '("C-x" "C-g" "C-h"))
      (should-not (keymap-lookup neo-term-mode-map key)))
    (should (eq (keymap-lookup neo-term-mode-map "C-a") #'neo-term-send-ctrl))
    (should (eq (keymap-lookup neo-term-mode-map "C-c C-x") #'neo-term-send-ctrl))
    (should (eq (keymap-lookup neo-term-mode-map "C-y") #'kdb-neo-term-yank))
    (with-temp-buffer
      (neo-term-mode)
      (should-not cursor-type))
    (let (sent)
      (cl-letf (((symbol-function 'neo-term--write) (lambda (_id text) (setq sent text))))
        (with-temp-buffer
          (setq-local neo-term--id 3)
          (let ((interprogram-paste-function nil))   ; not the desktop clipboard
            (kill-new "make test")
            (kdb-neo-term-yank))))
      (should (equal sent "make test")))))

(ert-deftest kdb-init-cursor-pulse-waits-for-pages ()
  "The cursor's color holds still while a web page is showing: each change made the page jump."
  (let ((steps 0) (buf (generate-new-buffer " *page-test*")))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'kdb-neomacs--cursor-step) (lambda () (setq steps (1+ steps)))))
            (kdb-neomacs--cursor-pulse)
            (should (= steps 1))
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf (setq major-mode 'xwidget-webkit-mode))
            (kdb-neomacs--cursor-pulse)
            (should (= steps 1))))
      (kill-buffer buf))))

;; NEO Emacs: the wheel events already waiting scroll as one, scaled and capped.
(ert-deftest neomacs-scroll-events-waiting-add-up ()
  (let* ((posn (posn-at-point))
         (wheel (lambda (dy) (list 'wheel-up posn 1 nil (cons 0.0 dy))))
         (queue (list (funcall wheel 20.0) (funcall wheel 30.0) ?x))
         (kdb-neomacs-scroll-speed 0.5)
         (unread-command-events nil))
    (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) (and queue t)))
              ((symbol-function 'read-event) (lambda (&rest _) (pop queue)))
              ((symbol-function 'window-text-height) (lambda (&rest _) 1000)))
      (let ((args (kdb-neomacs--scale-scroll (list (funcall wheel 10.0)))))
        (should (= (cdr (nth 4 (car args))) 30.0))          ; (10 + 20 + 30) / 2
        (should (equal unread-command-events '(?x)))))       ; the key waits its turn
    ;; One step never passes 90% of the window.
    (cl-letf (((symbol-function 'input-pending-p) #'ignore)
              ((symbol-function 'window-text-height) (lambda (&rest _) 100)))
      (should (= (cdr (nth 4 (car (kdb-neomacs--scale-scroll (list (funcall wheel 400.0)))))) 90.0))
      (should (= (cdr (nth 4 (car (kdb-neomacs--scale-scroll (list (funcall wheel -400.0)))))) -90.0)))))

;; C-x g: rg once, matches narrowed in the minibuffer; RET jumps; the shown
;; ones go to a *grep* buffer that edits them in place.
(ert-deftest rg-finds-jumps-and-edits-in-place ()
  (skip-unless (executable-find "rg"))
  (let* ((root (file-name-as-directory (make-temp-file "rg" t)))
         (a (expand-file-name "src/a.el" root))
         (b (expand-file-name "b.txt" root)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory a) t)
          (with-temp-file a (insert "(defun alpha ()\n  'needle)\n"))
          (with-temp-file b (insert "needle in b\nnothing\n"))
          (let ((found (kdb-rg--matches "needle" root)))
            (should (= (cdr found) 2))
            (should (member "src/a.el:2:4:  'needle)" (car found)))
            (should (member "b.txt:1:1:needle in b" (car found))))
          (let ((kdb-rg-limit 1))                               ; cut, and says of how many
            (should (equal (mapcar #'length (list (car (kdb-rg--matches "needle" root)))) '(1)))
            (should (= (cdr (kdb-rg--matches "needle" root)) 2)))
          (should-error (kdb-rg--matches "(" root) :type 'user-error)
          ;; RET: the file, line and column.
          (save-window-excursion
            (kdb-rg--visit "src/a.el:2:4:  'needle)" root)
            (should (equal (buffer-file-name) a))
            (should (looking-at "needle")))
          ;; C-c C-o's buffer: grep's, where e edits and C-c C-c writes it back.
          (save-window-excursion
            (kdb-rg--grep-buffer '("src/a.el:2:4:  'needle)") "needle" root)
            (with-current-buffer "*kdb-rg*"
              (should (derived-mode-p 'grep-mode))
              (should (search-forward "src/a.el:2:  'needle)" nil t))
              (grep-change-to-grep-edit-mode)
              (goto-char (point-min))
              (search-forward "needle)")
              (replace-match "thread)")
              (grep-edit-save-changes))
            (with-current-buffer (get-file-buffer a)
              (should (string-match-p "'thread)" (buffer-string))))))
      (dolist (f (list a b))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (when (get-buffer "*kdb-rg*") (kill-buffer "*kdb-rg*"))
      (delete-directory root t))))

;; C-x g lists its matches one a line; other prompts stay as they were.
(ert-deftest rg-matches-are-listed-vertically-there-only ()
  (require 'icomplete)
  (let ((icomplete-vertical-mode nil) seen visited)
    (cl-letf (((symbol-function 'kdb-rg--matches) (lambda (&rest _) '(("a.el:1:1:x") . 1)))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (setq seen icomplete-vertical-mode) "a.el:1:1:x"))
              ((symbol-function 'kdb-rg--visit) (lambda (line _) (setq visited line))))
      (kdb-rg "x" temporary-file-directory))
    (should (eq seen t))
    (should-not icomplete-vertical-mode)
    (should (equal visited "a.el:1:1:x"))))

;; Upgrading all offers a built-in only while its installed copy is behind
;; the archive, not forever by its built-in version.
(ert-deftest package-upgrades-leave-out-current-copies ()
  (require 'package)
  (let ((versions '((org (9 8 13) (9 8 13))            ; built-in, newer copy installed
                    (eglot (1 26) (1 27))              ; installed, but behind
                    (cperl-mode nil (33 0 0)))))       ; built-in only
    (cl-letf (((symbol-function 'package-get-descriptor)
               (lambda (name source)
                 (when-let* ((v (funcall (if (eq source 'installed) #'cadr #'caddr)
                                         (assq name versions))))
                   (package-desc-create :name name :version v)))))
      (should (equal (kdb--package-outdated-only '(org eglot cperl-mode))
                     '(eglot cperl-mode))))))

;;; init-test.el ends here

(ert-deftest config-compiles-only-stale-modules-in-the-background ()
  (let* ((dir (file-name-as-directory (make-temp-file "emacsd" t)))
         (user-emacs-directory dir)
         (package-user-dir (expand-file-name "elpa" dir))
         started)
    (make-directory (expand-file-name "lisp" dir))
    (make-directory package-user-dir)
    (set-file-times package-user-dir (time-subtract nil 600))
    (dolist (f '("init-a.el" "init-b.el" "init-b.elc" "other.el"))
      (write-region "" nil (expand-file-name (concat "lisp/" f) dir)))
    ;; init-b's .elc is newer than its source; init-a has none.
    (set-file-times (expand-file-name "lisp/init-b.el" dir) (time-subtract nil 60))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq started (plist-get args :command)) nil)))
      (unwind-protect
          (progn
            (kdb-compile-config)
            (should (member "init.el" started))
            (should (string-match-p "init-a\.el" (car (last started))))
            (should-not (string-match-p "init-b\.el\|other\.el" (car (last started))))
            ;; Nothing stale: nothing started.
            (write-region "" nil (expand-file-name "lisp/init-a.elc" dir))
            (setq started nil)
            (kdb-compile-config)
            (should-not started)
            ;; A package updated since: all of them, for its new macros.
            (set-file-times package-user-dir (time-add nil 60))
            (kdb-compile-config)
            (should (string-match-p "init-a\\.el.*init-b\\.el" (car (last started)))))
        (delete-directory dir t)))))
