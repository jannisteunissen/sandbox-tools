;;; sandbox-tools-tests.el --- Tests for sandbox-tools -*- lexical-binding: t; -*-

;; Author: Jannis Teunissen <jannis.teunissen@cwi.nl>
;; Assisted-by: Claude:opus-5.5
;; Assisted-by: OpenAI:gpt-6-luna

;;; Commentary:

;; Basic ERT tests for the pure parts of sandbox-tools.el.  They do not
;; run bwrap.  Loading `sandbox-tools' also loads the review and tools
;; files, so gptel must be on `load-path'.  Run with:
;;
;;   emacs -Q --batch -L . -L /path/to/gptel \
;;     -l test/sandbox-tools-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'sandbox-tools)
(require 'gptel)

(defmacro sandbox-tools-tests--with-project (&rest body)
  "Run BODY with a temporary project and scratch dir.
Binds `root' to the project root (a truename, with trailing slash)."
  (declare (indent 0) (debug t))
  `(let* ((base (file-name-as-directory
                 (file-truename (make-temp-file "sandbox-test" t))))
          (root (file-name-as-directory (expand-file-name "proj" base)))
          (sandbox-tools-scratch-dir (expand-file-name "scratch/" base))
          (sandbox-tools-cache-binds nil)
          (default-directory root))
     (unwind-protect
         (progn
           (make-directory (expand-file-name ".git" root) t)
           (make-directory sandbox-tools-scratch-dir t)
           ,@body)
       ;; overlayfs may leave unreadable dirs in "work".
       (call-process "chmod" nil nil nil "-R" "u+rwX" "--" base)
       (delete-directory base t))))

(ert-deftest sandbox-tools-test-format-result ()
  (let ((sandbox-tools-timeout 5))
    (should (equal (sandbox-tools--format-result 0 "hi") "exit 0\nhi"))
    (should (equal (sandbox-tools--format-result 124 "")
                   "exit 124 (timed out after 5s)\n"))
    (should (equal (sandbox-tools--format-result 137 "x")
                   "exit 137 (signal 9)\nx"))))

(ert-deftest sandbox-tools-test-overlap ()
  (let* ((base (file-name-as-directory (make-temp-file "sandbox-test" t)))
         (b (expand-file-name "b/" base))
         (c (expand-file-name "b/c/" base))
         (d (expand-file-name "d/" base))
         (missing (expand-file-name "missing/" base)))
    (unwind-protect
        (progn
          (make-directory c t)
          (make-directory d t)
          (should (sandbox-tools--overlap-p b c))
          (should (sandbox-tools--overlap-p c b))
          (should (sandbox-tools--overlap-p b b))
          (should (sandbox-tools--overlap-p b (expand-file-name "new/" b)))
          (should-not (sandbox-tools--overlap-p b d))
          (should-not (sandbox-tools--overlap-p b missing)))
      (delete-directory base t))))

(ert-deftest sandbox-tools-test-root ()
  (sandbox-tools-tests--with-project
    (should (equal (sandbox-tools-root) root))
    ;; Subdirectories resolve to the dominating .git directory.
    (let ((default-directory (expand-file-name "sub/" root)))
      (make-directory default-directory)
      (should (equal (sandbox-tools-root) root)))
    ;; A scratch dir inside the project is refused.
    (let ((sandbox-tools-scratch-dir (expand-file-name "scratch/" root)))
      (make-directory sandbox-tools-scratch-dir)
      (should-error (sandbox-tools-root) :type 'user-error))))

(ert-deftest sandbox-tools-test-check-path ()
  (sandbox-tools-tests--with-project
    (should-not (sandbox-tools--check-path "foo.txt"))
    (should-not (sandbox-tools--check-path "a/b/c.el"))
    (should-error (sandbox-tools--check-path "") :type 'user-error)
    (should-error (sandbox-tools--check-path nil) :type 'user-error)
    (should-error (sandbox-tools--check-path "../x") :type 'user-error)
    (should-error (sandbox-tools--check-path "/etc/passwd") :type 'user-error)))

(ert-deftest sandbox-tools-test-path ()
  (sandbox-tools-tests--with-project
    (let ((upper (sandbox-tools--path root "upper")))
      (should (file-in-directory-p upper (sandbox-tools--scratch-root)))
      (should (string-match-p "/proj-[0-9a-f]\\{12\\}/upper\\'" upper))
      (should-not (file-exists-p upper))
      (should (equal (sandbox-tools--dir root "upper") upper))
      (should (file-directory-p upper)))))

(ert-deftest sandbox-tools-test-env-args ()
  (let ((sandbox-tools--env '(("FOO" . "bar")))
        (sandbox-tools-preserve-env '("EMACS_SANDBOX_TEST_SET"
                                      "EMACS_SANDBOX_TEST_UNSET"))
        (process-environment (cons "EMACS_SANDBOX_TEST_SET=1"
                                   process-environment)))
    (setenv "EMACS_SANDBOX_TEST_UNSET" nil)
    (should (equal (sandbox-tools--env-args)
                   '("--setenv" "FOO" "bar"
                     "--setenv" "EMACS_SANDBOX_TEST_SET" "1")))))

(ert-deftest sandbox-tools-test-bind-args ()
  (sandbox-tools-tests--with-project
    (let ((args (sandbox-tools--bind-args root nil)))
      (should (member "--unshare-all" args))
      (should-not (member "--share-net" args))
      (should (equal (cadr (member "--overlay-src" args))
                     (directory-file-name root)))
      (should (equal (cadr (member "--chdir" args)) sandbox-tools--workdir)))
    ;; Network access mounts a proxy socket and sets proxy variables; it
    ;; never shares the host network namespace.
    (let ((args (sandbox-tools--bind-args
                 root '(:socket "/tmp/proxy.sock"
                        :helper "/tmp/netproxy.py"))))
      (should-not (member "--share-net" args))
      (should (member "--bind" args))
      (should (member "http://127.0.0.1:3128" args))
      (should (member "HTTPS_PROXY" args))
      (should (member "no_proxy" args)))
    ;; Cache binds overlapping the project are refused.
    (let ((sandbox-tools-cache-binds `((,root . "/cache"))))
      (should-error (sandbox-tools--bind-args root nil) :type 'user-error))))

(ert-deftest sandbox-tools-test-network-check ()
  "Declared domains are normalized and checked by the Python helper."
  (skip-unless (executable-find "python3"))
  (sandbox-tools-tests--with-project
    (let ((sandbox-tools-network-whitelist nil))
      (with-temp-file (expand-file-name ".sandbox-whitelist" root)
        (insert "# comment\n*.example.com\ngitlab.com:443\n"))
      (should (equal (sandbox-tools--network-check
                      root '("Example.COM."
                             "https://pypi.org/simple/"
                             "a.b.example.com"
                             "gitlab.com:443"))
                     '(("missing" . "example.com")
                       ("missing" . "pypi.org")
                       ("allowed" . "a.b.example.com")
                       ("allowed" . "gitlab.com:443"))))
      ;; Local hosts, IP literals, wildcards and malformed entries fail.
      (dolist (entry '("localhost" "10.0.0.1" "*.example.com"
                       "example.com:0" "foo bar"))
        (should-error (sandbox-tools--network-check root (list entry))
                      :type 'user-error))
      ;; Global whitelist entries are honored and passed to the helper.
      (let ((sandbox-tools-network-whitelist '("pypi.org")))
        (should (equal (sandbox-tools--network-rule-args root)
                       (list "--rules"
                             (expand-file-name ".sandbox-whitelist" root)
                             "--allow=pypi.org")))
        (should (equal (sandbox-tools--network-check root '("pypi.org"))
                       '(("allowed" . "pypi.org"))))))))

(ert-deftest sandbox-tools-test-netproxy-policy ()
  "The Python helper's rule parsing and private-address checks agree."
  (skip-unless (executable-find "python3"))
  (let* ((helper (sandbox-tools--netproxy-file))
         (script (concat
                  "import importlib.util, sys\n"
                  "spec = importlib.util.spec_from_file_location('np', sys.argv[1])\n"
                  "np = importlib.util.module_from_spec(spec); spec.loader.exec_module(np)\n"
                  "assert np.normalize_rule('https://pypi.org/simple/') == ('pypi.org', False, None)\n"
                  "assert np.normalize_rule('*.example.com:8443') == ('example.com', True, 8443)\n"
                  "rule = np.normalize_rule('*.example.com')\n"
                  "assert np.rule_matches(rule, 'a.example.com', 443)\n"
                  "assert not np.rule_matches(rule, 'example.com', 443)\n"
                  "assert not np.rule_matches(rule, 'badexample.com', 443)\n"
                  "assert np.blocked_ip_reason('127.0.0.1')\n"
                  "assert np.blocked_ip_reason('10.0.0.1')\n"
                  "assert np.blocked_ip_reason('169.254.169.254')\n"
                  "assert np.blocked_ip_reason('::1')\n"
                  "assert np.blocked_ip_reason('100.64.0.1')\n"
                  "assert not np.blocked_ip_reason('8.8.8.8')\n"
                  "assert np.blocked_name_reason('localhost')\n"
                  "assert np.blocked_name_reason('127.0.0.1')\n"
                  "assert not np.blocked_name_reason('pypi.org')\n"
                  "try:\n"
                  "    np.normalize_rule('*.example.com', allow_wildcard=False)\n"
                  "    raise AssertionError('wildcard accepted when disallowed')\n"
                  "except ValueError:\n"
                  "    pass\n"
                  "import os, tempfile\n"
                  "with tempfile.TemporaryDirectory() as d:\n"
                  "    p = os.path.join(d, 'rules')\n"
                  "    with open(p, 'w') as f: f.write('pypi.org\\n')\n"
                  "    assert np.load_rules([p], ['example.com:443']) == [\n"
                  "        ('pypi.org', False, None), ('example.com', False, 443)]\n"
                  "    link = p + '.link'\n"
                  "    os.symlink(p, link)\n"
                  "    try:\n"
                  "        np.load_rules([link], [])\n"
                  "        raise AssertionError('symlinked rules accepted')\n"
                  "    except ValueError:\n"
                  "        pass\n"
                  "try:\n"
                  "    np.parse_proxy_request('http://example.com:0/', [])\n"
                  "    raise AssertionError('port 0 accepted')\n"
                  "except np.ProxyError as exc:\n"
                  "    assert exc.status == 400\n"
                  "try:\n"
                  "    np.parse_proxy_request('http://example.com/', [('Host', 'bad:port')])\n"
                  "    raise AssertionError('bad Host header accepted')\n"
                  "except np.ProxyError as exc:\n"
                  "    assert exc.status == 400\n"
                  "try:\n"
                  "    np.normalize_rule('\\uff11.\\uff12.\\uff13.\\uff14')\n"
                  "    raise AssertionError('unicode IP rule accepted')\n"
                  "except ValueError:\n"
                  "    pass\n"
                  "try:\n"
                  "    np.normalize_rule('example.com..')\n"
                  "    raise AssertionError('multiple trailing dots accepted')\n"
                  "except ValueError:\n"
                  "    pass\n"
                  "np.resolve_vetted = lambda host, port: []\n"
                  "policy = np.Policy([('bar.local', True, None)])\n"
                  "try:\n"
                  "    policy.authorize('x.bar\\u3002local', 443)\n"
                  "    raise AssertionError('IDNA local hostname accepted')\n"
                  "except np.ProxyError as exc:\n"
                  "    assert exc.status == 403 and 'local hostname' in exc.detail\n"))
         (process-environment
          (cons "PYTHONDONTWRITEBYTECODE=1" process-environment)))
    (should (file-exists-p helper))
    (should (eq 0 (call-process "python3" nil nil nil "-c" script helper)))))

(ert-deftest sandbox-tools-test-network-prepare ()
  (skip-unless (executable-find "python3"))
  (sandbox-tools-tests--with-project
    (let* ((sandbox-tools-network-whitelist nil)
           (file (expand-file-name ".sandbox-whitelist" root)))
      (should-not (sandbox-tools--network-prepare root nil))
      (should (eq (sandbox-tools--network-prepare root t) t))
      ;; Approval creates the project whitelist if it does not exist.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (should (eq (sandbox-tools--network-prepare root '("First.Example.")) t)))
      (should (equal (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string))
                     "first.example\n"))
      ;; A project whitelist entry covers standard web ports.
      (with-temp-file file
        (insert "# comment\nexample.com\n"))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "should not prompt"))))
        (should (eq (sandbox-tools--network-prepare root '("example.com")) t)))
      ;; Approved domains are appended to the project whitelist, preserving
      ;; existing entries and comments.
      (let ((prompts 0))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt)
                     (setq prompts (1+ prompts))
                     (should (string-match-p "pypi.org" prompt))
                     (should (string-match-p "project's whitelist" prompt))
                     t)))
          (should (eq (sandbox-tools--network-prepare
                       root '("pypi.org:443" "pypi.org:443"))
                      t))
          (should (= prompts 1))))
      (should (equal (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string))
                     "# comment\nexample.com\npypi.org:443\n"))
      ;; Saved entries cover later requests without prompting.
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "should not prompt"))))
        (should (eq (sandbox-tools--network-prepare root '("pypi.org:443")) t)))
      ;; A denial stops the command and leaves the whitelist unchanged.
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-error (sandbox-tools--network-prepare root '("other.org"))
                      :type 'user-error))
      (should-not (string-match-p
                   "other.org"
                   (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string))))
      ;; Local hostnames, IP literals and malformed requests are refused.
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "should not prompt"))))
        (should-error (sandbox-tools--network-prepare root '("localhost"))
                      :type 'user-error)
        (should-error (sandbox-tools--network-prepare root '("10.0.0.1"))
                      :type 'user-error)
        (should-error (sandbox-tools--network-prepare root 42)
                      :type 'user-error)
        (should-error (sandbox-tools--network-prepare root "pypi.org")
                      :type 'user-error)))))

(ert-deftest sandbox-tools-test-network-whitelist-safety ()
  "Symlinked and unsaved whitelist files are never modified."
  (skip-unless (executable-find "python3"))
  (sandbox-tools-tests--with-project
    (let* ((sandbox-tools-network-whitelist nil)
           (file (expand-file-name ".sandbox-whitelist" root))
           (real (expand-file-name "real-whitelist" root)))
      ;; A symlinked whitelist file is refused.
      (with-temp-file real
        (insert "example.com\n"))
      (make-symbolic-link real file)
      (should-error (sandbox-tools--network-check root '("example.com"))
                    :type 'user-error)
      (should-error (sandbox-tools--network-prepare root '("pypi.org"))
                    :type 'user-error)
      (delete-file file)
      ;; Unsaved edits in a visiting buffer are never overwritten.
      (with-temp-file file
        (insert "example.com\n"))
      (let ((buf (find-file-noselect file)))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (goto-char (point-max))
                (insert "# unsaved\n")
                (set-buffer-modified-p t))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (should-error (sandbox-tools--network-prepare
                               root '("pypi.org"))
                              :type 'user-error))
              (should (equal (with-temp-buffer
                               (insert-file-contents file)
                               (buffer-string))
                             "example.com\n")))
          (with-current-buffer buf
            (set-buffer-modified-p nil))
          (kill-buffer buf))))))

;;;; Tests that run bwrap
;;
;; These start real sandboxes.  They are skipped when bwrap is missing
;; or cannot create a sandbox with an overlay (e.g. old kernel, or user
;; namespaces disabled).

(defun sandbox-tools-tests--run (command &optional network stdin wait)
  "Run COMMAND with `sandbox-tools--run' and return its result text.
Waits at most WAIT seconds (default 30); returns nil on timeout."
  (let* ((result nil)
         (done nil)
         (proc (sandbox-tools--run (lambda (text) (setq result text done t))
                                   command network stdin))
         (deadline (+ (float-time) (or wait 30))))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output proc 0.1))
    result))

(defvar sandbox-tools-tests--bwrap-works 'unknown
  "Cached result of `sandbox-tools-tests--bwrap-works-p'.")

(defun sandbox-tools-tests--bwrap-works-p ()
  "Non-nil if bwrap is installed and can run a sandbox command here."
  (when (eq sandbox-tools-tests--bwrap-works 'unknown)
    (setq sandbox-tools-tests--bwrap-works
          (and (executable-find "bwrap")
               (sandbox-tools-tests--with-project
                 (equal (sandbox-tools-tests--run "echo ok")
                        "exit 0\nok\n"))
               t)))
  sandbox-tools-tests--bwrap-works)

(defmacro sandbox-tools-tests--with-bwrap (&rest body)
  "Skip unless bwrap works, then run BODY in a temporary project."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (sandbox-tools-tests--bwrap-works-p))
     (sandbox-tools-tests--with-project ,@body)))

(ert-deftest sandbox-tools-test-run-echo ()
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run "echo hello; echo err >&2")
                   "exit 0\nhello\nerr\n"))
    (should (equal (sandbox-tools-tests--run "exit 3") "exit 3\n"))))

(ert-deftest sandbox-tools-test-run-workdir-and-env ()
  (sandbox-tools-tests--with-bwrap
    (let ((process-environment (cons "EMACS_SANDBOX_TEST_SECRET=leak"
                                     process-environment)))
      (should (equal (sandbox-tools-tests--run
                      "pwd; echo $HOME; cat /proc/sys/kernel/hostname; echo ${EMACS_SANDBOX_TEST_SECRET:-none}")
                     "exit 0\n/workspace\n/home/sandbox\nsandbox\nnone\n")))))

(ert-deftest sandbox-tools-test-run-stdin ()
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run "cat" nil "from stdin\n")
                   "exit 0\nfrom stdin\n"))
    ;; Without STDIN the command reads /dev/null and does not hang.
    (should (equal (sandbox-tools-tests--run "cat") "exit 0\n"))))

(ert-deftest sandbox-tools-test-run-overlay ()
  "Project files are visible, but writes go to the scratch overlay."
  (sandbox-tools-tests--with-bwrap
    (with-temp-file (expand-file-name "a.txt" root) (insert "orig\n"))
    (should (equal (sandbox-tools-tests--run
                    "cat a.txt; echo changed > a.txt; echo new > b.txt")
                   "exit 0\norig\n"))
    ;; The host project is untouched.
    (should (equal (with-temp-buffer
                     (insert-file-contents (expand-file-name "a.txt" root))
                     (buffer-string))
                   "orig\n"))
    (should-not (file-exists-p (expand-file-name "b.txt" root)))
    ;; The changes are in "upper" and persist across commands.
    (let ((upper (sandbox-tools--path root "upper")))
      (should (file-exists-p (expand-file-name "b.txt" upper)))
      (should (file-exists-p (expand-file-name "a.txt" upper))))
    (should (equal (sandbox-tools-tests--run "cat a.txt b.txt")
                   "exit 0\nchanged\nnew\n"))))

(ert-deftest sandbox-tools-test-run-read-only-host ()
  (sandbox-tools-tests--with-bwrap
    (let ((result (sandbox-tools-tests--run "touch /usr/sandbox-test")))
      (should result)
      (should-not (string-prefix-p "exit 0" result)))
    (should-not (file-exists-p "/usr/sandbox-test"))))

(ert-deftest sandbox-tools-test-run-no-network ()
  "Without NETWORK only the loopback interface exists."
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run "ls /proc/sys/net/ipv4/conf")
                   "exit 0\nall\ndefault\nlo\n"))))

(ert-deftest sandbox-tools-test-run-timeout ()
  (sandbox-tools-tests--with-bwrap
    (let ((sandbox-tools-timeout 1))
      (should (string-prefix-p "exit 124 (timed out after 1s)"
                               (sandbox-tools-tests--run "sleep 30" nil nil 10))))))

(ert-deftest sandbox-tools-test-run-truncates-output ()
  (sandbox-tools-tests--with-bwrap
    (let* ((sandbox-tools-max-output 100)
           (result (sandbox-tools-tests--run "head -c 5000 /dev/zero | tr '\\0' x")))
      (should (string-prefix-p "exit 0\n" result))
      (should (string-match-p "4900 bytes elided" result))
      (should (< (length result) 400)))))

(ert-deftest sandbox-tools-test-run-queue ()
  "Commands for the same project are queued and run in order."
  (sandbox-tools-tests--with-bwrap
   (let ((root (sandbox-tools-root))
         (results nil))
     (let ((collect (lambda (out) (push out results))))
       (sandbox-tools--run collect "sleep 1; echo first")
       ;; These must be queued behind the running command.
       (sandbox-tools--run collect "echo second")
       (sandbox-tools--run collect "echo third")
       (should-not results)
       (with-timeout (15 (ert-fail "Timed out waiting for queued commands"))
         (while (< (length results) 3)
           (accept-process-output nil 0.1)))
       (setq results (nreverse results))
       (should (= (length results) 3))
       (should (string-match-p "first" (nth 0 results)))
       (should (string-match-p "second" (nth 1 results)))
       (should (string-match-p "third" (nth 2 results)))))))

(ert-deftest sandbox-tools-test-spill-cleanup ()
  "Truncated outputs are spilled to /tmp and only the newest are kept."
  (sandbox-tools-tests--with-bwrap
    (let* ((sandbox-tools-max-output 20)
           (sandbox-tools--keep-spills 3)
           (tmp (sandbox-tools--dir root "tmp"))
           (spills (lambda () (directory-files tmp nil "\\`out\\.")))
           last spill)
      ;; Short output: the spill file is removed right away.
      (sandbox-tools-tests--run "echo hi")
      (should (null (funcall spills)))
      ;; Long outputs: spills pile up, but only `keep-spills' survive.
      (dotimes (_ 5)
        (setq last (sandbox-tools-tests--run "seq 1 100")))
      (should (string-match "full output at /tmp/\\(out\\.[0-9]+\\)" last))
      (setq spill (match-string 1 last))
      (let ((files (funcall spills)))
        (should (= (length files) sandbox-tools--keep-spills))
        ;; The newest spill, referenced in the last result, is kept intact.
        (should (member spill files))
        (should (equal (with-temp-buffer
                         (insert-file-contents (expand-file-name spill tmp))
                         (buffer-string))
                       (concat (mapconcat #'number-to-string
                                  (number-sequence 1 100) "\n" )
                               "\n")))))))

;;;; edit_file tool

(defun sandbox-tools-tests--write (file contents)
  "Write CONTENTS to FILE (relative to `default-directory') verbatim."
  (let ((coding-system-for-write 'binary))
    (with-temp-file (expand-file-name file)
      (set-buffer-multibyte nil)
      (insert contents))))

(defun sandbox-tools-tests--call-tool (name args &optional wait)
  "Call the sandbox tool NAME with ARGS; return the callback's result.
Waits at most WAIT seconds (default 30); returns nil on timeout."
  (let* ((result nil)
         (done nil)
         (fn (gptel-tool-function (gptel-get-tool (list "sandbox" name))))
         (deadline (+ (float-time) (or wait 30))))
    (apply fn (lambda (text) (setq result text done t)) args)
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    result))

(defun sandbox-tools-tests--edit (path old new &optional replace-all)
  "Call edit_file with PATH, OLD, NEW and REPLACE-ALL; return its result."
  (sandbox-tools-tests--call-tool "edit_file" (list path old new replace-all)))

(defun sandbox-tools-tests--upper (file)
  "Return the raw bytes of FILE in the current project's overlay upper dir."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally
     (expand-file-name file (sandbox-tools--path (sandbox-tools-root) "upper")))
    (buffer-string)))

(defmacro sandbox-tools-tests--with-edit-file (&rest body)
  "Like `sandbox-tools-tests--with-bwrap', but also require python3."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (executable-find "python3"))
     (sandbox-tools-tests--with-bwrap ,@body)))

(ert-deftest sandbox-tools-test-edit-file-exact ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.txt" "a\nb\nc\n")
    (should (equal (sandbox-tools-tests--edit "f.txt" "b\n" "B\n")
                   "exit 0\nedit_file OK: f.txt, 1 replacement(s) [exact]\n"))
    (should (equal (sandbox-tools-tests--upper "f.txt") "a\nB\nc\n"))
    ;; The host file is untouched.
    (should (equal (with-temp-buffer
                     (insert-file-contents (expand-file-name "f.txt" root))
                     (buffer-string))
                   "a\nb\nc\n"))))

(ert-deftest sandbox-tools-test-edit-file-delete ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.txt" "a\nb\nc\n")
    (should (string-prefix-p "exit 0\nedit_file OK"
                             (sandbox-tools-tests--edit "f.txt" "b\n" "")))
    (should (equal (sandbox-tools-tests--upper "f.txt") "a\nc\n"))))

(ert-deftest sandbox-tools-test-edit-file-ambiguous ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.txt" "x\ny\nx\n")
    (should (string-match-p
             "exit 1\nedit_file FAILED: `old' matches 2 times in f.txt (lines 1, 3)"
             (sandbox-tools-tests--edit "f.txt" "x" "z")))
    ;; An explicit JSON false behaves like omitting the flag.
    (should (string-match-p "matches 2 times"
                            (sandbox-tools-tests--edit "f.txt" "x" "z" :json-false)))
    (should (string-prefix-p
             "exit 0\nedit_file OK: f.txt, 2 replacement(s) [exact]"
             (sandbox-tools-tests--edit "f.txt" "x" "z" t)))
    (should (equal (sandbox-tools-tests--upper "f.txt") "z\ny\nz\n"))))

(ert-deftest sandbox-tools-test-edit-file-trailing-whitespace ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.py" "def f():\n    x = 1   \n    y = 2\n")
    (should (string-match-p
             "edit_file OK: f.py, 1 replacement(s) \\[ignoring trailing whitespace, at line 2\\]"
             (sandbox-tools-tests--edit "f.py" "    x = 1\n    y = 2\n"
                                        "    x = 10\n    y = 2\n")))
    (should (equal (sandbox-tools-tests--upper "f.py")
                   "def f():\n    x = 10\n    y = 2\n"))))

(ert-deftest sandbox-tools-test-edit-file-reindent ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.py" "if a:\n        foo()\n        bar()\n")
    (should (string-match-p
             "\\[ignoring indentation, at line 2\\]"
             (sandbox-tools-tests--edit "f.py" "foo()\nbar()" "foo()\n    baz()")))
    ;; The file's base indent is applied; relative indent is kept.
    (should (equal (sandbox-tools-tests--upper "f.py")
                   "if a:\n        foo()\n            baz()\n"))
    ;; Several fuzzy matches are ambiguous.
    (sandbox-tools-tests--write "g.txt" "  x \n  x \n")
    (should (string-match-p
             "FAILED: `old' matches 2 places ignoring indentation (lines 1, 2)"
             (sandbox-tools-tests--edit "g.txt" "x\n" "y\n")))))

(ert-deftest sandbox-tools-test-edit-file-crlf ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.txt" "a\r\nb\r\nc\r\n")
    (should (string-prefix-p "exit 0\nedit_file OK"
                             (sandbox-tools-tests--edit "f.txt" "a\nb" "x\ny")))
    (should (equal (sandbox-tools-tests--upper "f.txt") "x\r\ny\r\nc\r\n"))))

(ert-deftest sandbox-tools-test-edit-file-special-chars ()
  "OLD and NEW may contain shell and non-ASCII characters."
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write
     "f.txt" (encode-coding-string "say \"héllo\" $HOME `x` \\n\n" 'utf-8))
    (should (string-prefix-p
             "exit 0\nedit_file OK"
             (sandbox-tools-tests--edit "f.txt" "\"héllo\" $HOME `x` \\n"
                                        "'wörld' $(id) ✓")))
    (should (equal (sandbox-tools-tests--upper "f.txt")
                   (encode-coding-string "say 'wörld' $(id) ✓\n" 'utf-8)))))

(ert-deftest sandbox-tools-test-edit-file-errors ()
  (sandbox-tools-tests--with-edit-file
    (sandbox-tools-tests--write "f.txt" "hello world\nsecond line\n")
    (should (string-match-p
             "exit 1\nedit_file FAILED: nope.txt does not exist; create it with run_command"
             (sandbox-tools-tests--edit "nope.txt" "a" "b")))
    (should (string-match-p
             "nothing to do"
             (sandbox-tools-tests--edit "f.txt" "hello" "hello")))
    (let ((result (sandbox-tools-tests--edit "f.txt" "hello wrld" "hi")))
      (should (string-prefix-p
               "exit 1\nedit_file FAILED: `old' not found in f.txt" result))
      (should (string-match-p "Closest lines" result))
      (should (string-match-p "1: hello world" result)))
    ;; Failures leave nothing in the overlay.
    (should-not (file-exists-p
                 (expand-file-name "f.txt" (sandbox-tools--path root "upper"))))
    ;; An empty `old' and bad paths are rejected, via the callback.
    (dolist (args '(("f.txt" "" "x") ("../x" "a" "b")
                    ("/etc/passwd" "a" "b") ("" "a" "b")))
      (let ((result (apply #'sandbox-tools-tests--edit args)))
        (should (stringp result))
        (should-not (string-prefix-p "exit 0" result))))))

(ert-deftest sandbox-tools-test-edit-file-sees-overlay ()
  "edit_file edits files written by earlier sandbox commands."
  (sandbox-tools-tests--with-edit-file
    (should (equal (sandbox-tools-tests--run "echo made > new.txt") "exit 0\n"))
    (should (string-prefix-p "exit 0\nedit_file OK"
                             (sandbox-tools-tests--edit "new.txt" "made" "edited")))
    (should (equal (sandbox-tools-tests--run "cat new.txt")
                   "exit 0\nedited\n"))
    (should-not (file-exists-p (expand-file-name "new.txt" root)))))

;;;; Review and apply

;;;; run_command tool

(require 'cl-lib)

(defun sandbox-tools-tests--run-command (&rest args)
  "Call the run_command tool with ARGS; return the callback's result."
  (sandbox-tools-tests--call-tool "run_command" args))

(defmacro sandbox-tools-tests--with-mock-run (&rest body)
  "Run BODY with `sandbox-tools--run' mocked.
Binds `calls' to a list of (COMMAND NETWORK) for each run, oldest first."
  (declare (indent 0) (debug t))
  `(let ((calls nil))
     (cl-letf (((symbol-function 'sandbox-tools--run)
                (lambda (cb command &optional network _stdin)
                  (setq calls (append calls (list (list command network))))
                  (funcall cb "mock result")
                  nil)))
       ,@body)))

(ert-deftest sandbox-tools-test-run-command-network-arg ()
  "The tool passes network and declared domains through unchanged."
  (sandbox-tools-tests--with-project
    (sandbox-tools-tests--with-mock-run
      (should (equal (sandbox-tools-tests--run-command "ls") "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" :json-false)
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" nil) "mock result"))
      (should (equal (sandbox-tools-tests--run-command "curl x" t)
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command
                      "curl x" nil '("pypi.org" "files.pythonhosted.org:443"))
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command
                      "curl x" t '("pypi.org"))
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" nil :json-false)
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" t :json-false)
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" nil :null)
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command "ls" nil [])
                     "mock result"))
      (should (equal (sandbox-tools-tests--run-command
                      "curl x" nil ["pypi.org" "files.pythonhosted.org:443"])
                     "mock result"))
      (should (equal calls
                     '(("ls" nil)
                       ("ls" nil)
                       ("ls" nil)
                       ("curl x" t)
                       ("curl x" ("pypi.org" "files.pythonhosted.org:443"))
                       ("curl x" ("pypi.org"))
                       ("ls" nil)
                       ("ls" t)
                       ("ls" nil)
                       ("ls" nil)
                       ("curl x" ("pypi.org" "files.pythonhosted.org:443"))))))))

(ert-deftest sandbox-tools-test-run-command-bad-args ()
  "Bad arguments are reported through the callback."
  (sandbox-tools-tests--with-project
    (sandbox-tools-tests--with-mock-run
      (dolist (command '(nil 42 ["ls"]))
        (let ((result (sandbox-tools-tests--run-command command)))
          (should (stringp result))
          (should-not (equal result "mock result"))))
      (dolist (args '(("ls" nil "pypi.org") ("ls" nil 42)
                      ("ls" nil t) ("ls" nil [1])))
        (let ((result (apply #'sandbox-tools-tests--run-command args)))
          (should (stringp result))
          (should-not (equal result "mock result"))))
      (should-not calls))))

(ert-deftest sandbox-tools-test-run-command-basic ()
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run-command "echo hi; echo err >&2")
                   "exit 0\nhi\nerr\n"))
    (should (equal (sandbox-tools-tests--run-command "exit 2" :json-false)
                   "exit 2\n"))
    ;; Extra arguments from the model are ignored.
    (should (equal (sandbox-tools-tests--run-command "pwd" nil nil "extra")
                   "exit 0\n/workspace\n"))))

(ert-deftest sandbox-tools-test-run-command-no-network-by-default ()
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run-command
                    "ls /proc/sys/net/ipv4/conf")
                   "exit 0\nall\ndefault\nlo\n"))))

(ert-deftest sandbox-tools-test-run-command-network-filtered ()
  "Network commands get a proxy environment but no host interfaces."
  (sandbox-tools-tests--with-bwrap
    (should (equal (sandbox-tools-tests--run-command
                    "echo $HTTP_PROXY; echo $NO_PROXY; ls /proc/sys/net/ipv4/conf"
                    t)
                   "exit 0\nhttp://127.0.0.1:3128\n\nall\ndefault\nlo\n"))))

(ert-deftest sandbox-tools-test-run-command-network-blocks-local ()
  "The proxy refuses literal IPs and local hostnames even with network on."
  (sandbox-tools-tests--with-bwrap
    (with-temp-file (expand-file-name "probe.py" root)
      (insert "import socket\n"
              "def ask(target):\n"
              "    s = socket.create_connection(('127.0.0.1', 3128), 5)\n"
              "    req = f'CONNECT {target} HTTP/1.1\\r\\nHost: {target}\\r\\n\\r\\n'\n"
              "    s.sendall(req.encode())\n"
              "    print(s.recv(200).decode().splitlines()[0])\n"
              "    s.close()\n"
              "ask('127.0.0.1:80')\n"
              "ask('localhost:80')\n"))
    (should (equal (sandbox-tools-tests--run-command "python3 probe.py" t)
                   "exit 0\nHTTP/1.1 403 Forbidden\nHTTP/1.1 403 Forbidden\n"))))

(ert-deftest sandbox-tools-test-run-command-persistence ()
  "/tmp and overlay writes persist across calls; cwd and env do not."
  (sandbox-tools-tests--with-bwrap
    (make-directory (expand-file-name "sub" root))
    (should (equal (sandbox-tools-tests--run-command
                    "echo t > /tmp/keep; echo w > w.txt; export X=1; cd sub")
                   "exit 0\n"))
    (should (equal (sandbox-tools-tests--run-command
                    "cat /tmp/keep w.txt; pwd; echo ${X:-unset}")
                   "exit 0\nt\nw\n/workspace\nunset\n"))
    (should (equal (sandbox-tools-tests--run-command "cd sub && pwd")
                   "exit 0\n/workspace/sub\n"))))

(ert-deftest sandbox-tools-test-item-parsing ()
  "Itemized lines keep spaces, including trailing ones, in file names."
  (pcase-dolist (`(,line ,path ,kind)
                 '(("*deleting   old name " "old name " delete)
                   (">f+++++++++ new name " "new name " change)
                   ("cL+++++++++ rel-link" "rel-link" change)
                   (".f...p..... script" "script" change)))
    (let ((item (sandbox-tools--parse-item line)))
      (should (equal (sandbox-tools-item-line item) line))
      (should (equal (sandbox-tools-item-path item) path))
      (should (eq (sandbox-tools-item-kind item) kind))))
  (should-not (sandbox-tools--parse-item "sending incremental file list")))

(ert-deftest sandbox-tools-test-summary-symlinks-and-metadata ()
  "Summary keeps symlink changes and metadata-only changes."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "keep.txt" "keep\n")
    (set-file-modes (expand-file-name "keep.txt" root) #o644)
    (sandbox-tools-tests--write "target.txt" "target\n")
    (should (equal (sandbox-tools-tests--run
                    (concat "chmod 755 keep.txt; mkdir empty-dir; "
                            "ln -s target.txt rel-link; "
                            "ln -s /etc/passwd abs-link; "
                            "echo x > 'space file'; echo y > 'trail '"))
                   "exit 0\n"))
    (let* ((items (sandbox-tools--summary-items root))
           (lines (mapcar #'sandbox-tools-item-line items)))
      (should (member "cL+++++++++ rel-link" lines))
      (should (member "cL+++++++++ abs-link" lines))
      (should (member ">f+++++++++ space file" lines))
      (should (member ">f+++++++++ trail " lines))
      (should (member "cd+++++++++ empty-dir/" lines))
      (should (seq-some (lambda (line)
                          (and (string-prefix-p ".f" line)
                               (string-suffix-p " keep.txt" line)))
                        lines))
      (should-not (sandbox-tools-item-selected
                   (seq-find (lambda (item)
                               (equal (sandbox-tools-item-path item) "abs-link"))
                             items)))
      (should (sandbox-tools-item-selected
               (seq-find (lambda (item)
                           (equal (sandbox-tools-item-path item) "rel-link"))
                         items)))
      ;; The diff shows symlink target changes instead of failing.
      (sandbox-tools--diff root items)
      (with-current-buffer "*sandbox diff*"
        (should (string-match-p "\\+symlink -> target.txt" (buffer-string)))
        (should-not (string-match-p "diff failed" (buffer-string)))))))

(ert-deftest sandbox-tools-test-unsafe-symlink-targets ()
  "Symlinks escaping the project, directly or via host links, are unsafe."
  (sandbox-tools-tests--with-bwrap
    (let ((outside (file-name-as-directory (make-temp-file "sandbox-outside" t))))
      (unwind-protect
          (progn
            (sandbox-tools-tests--write "target.txt" "ok\n")
            (make-directory (expand-file-name "sub" root))
            (with-temp-file (expand-file-name "file" outside) (insert "x\n"))
            (make-symbolic-link outside (expand-file-name "host-link" root))
            (should (equal (sandbox-tools-tests--run
                            (concat "ln -s host-link/file escape-link; "
                                    "ln -s ../target.txt top-link; "
                                    "ln -s ../target.txt sub/up-link"))
                           "exit 0\n"))
            (let* ((items (sandbox-tools--summary-items root))
                   (selected-p
                    (lambda (path)
                      (sandbox-tools-item-selected
                       (seq-find (lambda (item)
                                   (equal (sandbox-tools-item-path item) path))
                                 items)))))
              (should-not (funcall selected-p "escape-link"))
              (should-not (funcall selected-p "top-link"))
              (should (funcall selected-p "sub/up-link"))
              ;; Selecting an unsafe link blocks the whole apply.
              (dolist (item items)
                (setf (sandbox-tools-item-selected item) t))
              (should-error (sandbox-tools--apply-plan root items)
                            :type 'user-error)))
        (delete-directory outside t)))))

(ert-deftest sandbox-tools-test-diff-skips-special-files ()
  "Diffing a FIFO does not block and reports it as not a regular file."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "a.txt" "a\n")
    (should (equal (sandbox-tools-tests--run "mkfifo pipe; echo b > b.txt")
                   "exit 0\n"))
    (let* ((items (sandbox-tools--summary-items root))
           (lines (mapcar #'sandbox-tools-item-line items)))
      (should (member "cS+++++++++ pipe" lines))
      (sandbox-tools--diff root items)
      (with-current-buffer "*sandbox diff*"
        (should (string-match-p "pipe: not diffed (not a regular file)"
                                (buffer-string)))
        (should (string-match-p "\\+b" (buffer-string)))))))

(ert-deftest sandbox-tools-test-diff-type-change-to-symlink ()
  "A directory replaced by a symlink is diffed as a symlink change."
  (sandbox-tools-tests--with-bwrap
    (make-directory (expand-file-name "d" root))
    (sandbox-tools-tests--write "d/f" "x\n")
    (should (equal (sandbox-tools-tests--run "rm -r d; ln -s target d")
                   "exit 0\n"))
    (let* ((items (sandbox-tools--summary-items root))
           (lines (mapcar #'sandbox-tools-item-line items)))
      (should (member "cL+++++++++ d" lines))
      (sandbox-tools--diff root items)
      (with-current-buffer "*sandbox diff*"
        (should (string-match-p "\\+symlink -> target" (buffer-string)))))))

(ert-deftest sandbox-tools-test-apply-type-changes ()
  "Apply can replace a file with a directory and vice versa."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "file-to-dir" "old\n")
    (make-directory (expand-file-name "dir-to-file" root))
    (sandbox-tools-tests--write "dir-to-file/f" "old\n")
    (should (equal (sandbox-tools-tests--run
                    (concat "rm file-to-dir; mkdir file-to-dir; "
                            "echo new > file-to-dir/z; "
                            "rm -r dir-to-file; echo new > dir-to-file"))
                   "exit 0\n"))
    (let ((items (sandbox-tools--summary-items root)))
      (cl-letf (((symbol-function 'sandbox-tools--confirm-deletions)
                 (lambda (_deletions) t)))
        (sandbox-tools--apply-plan root items))
      (should (file-directory-p (expand-file-name "file-to-dir" root)))
      (should (equal (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "file-to-dir/z" root))
                       (buffer-string))
                     "new\n"))
      (should-not (file-directory-p (expand-file-name "dir-to-file" root)))
      (should (equal (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "dir-to-file" root))
                       (buffer-string))
                     "new\n")))))

(ert-deftest sandbox-tools-test-apply-symlinks-metadata-dirs ()
  "Apply copies safe symlinks, modes and empty directories."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "keep.txt" "keep\n")
    (set-file-modes (expand-file-name "keep.txt" root) #o644)
    (sandbox-tools-tests--write "target.txt" "target\n")
    (make-directory (expand-file-name "dir" root))
    (sandbox-tools-tests--write "dir/a.txt" "a\n")
    (set-file-modes (expand-file-name "dir" root) #o755)
    (sandbox-tools-tests--run
     (concat "chmod 755 keep.txt; chmod 700 dir; echo z >> dir/a.txt; "
             "mkdir empty-dir; "
             "ln -s target.txt rel-link; ln -s /etc/passwd abs-link; "
             "echo x > 'space file'; echo y > 'trail '"))
    (let ((items (sandbox-tools--summary-items root)))
      (sandbox-tools--apply-plan root items)
      (should (= (file-modes (expand-file-name "keep.txt" root)) #o755))
      (should (= (file-modes (expand-file-name "dir" root)) #o700))
      (should (equal (with-temp-buffer
                       (insert-file-contents (expand-file-name "dir/a.txt" root))
                       (buffer-string))
                     "a\nz\n"))
      (should (file-directory-p (expand-file-name "empty-dir" root)))
      (should (equal (file-symlink-p (expand-file-name "rel-link" root))
                     "target.txt"))
      (should-not (file-exists-p (expand-file-name "abs-link" root)))
      (should (equal (with-temp-buffer
                       (insert-file-contents (expand-file-name "space file" root))
                       (buffer-string))
                     "x\n"))
      (should (equal (with-temp-buffer
                       (insert-file-contents (expand-file-name "trail " root))
                       (buffer-string))
                     "y\n"))
      ;; Selecting an unsafe symlink is refused before anything is applied.
      (dolist (item items)
        (setf (sandbox-tools-item-selected item) t))
      (should-error (sandbox-tools--apply-plan root items)
                    :type 'user-error))))

(ert-deftest sandbox-tools-test-apply-restores-directory-metadata ()
  "Applying files does not leave stale directory mtimes in the overlay."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "keep.txt" "keep\n")
    (sandbox-tools-tests--write ".hidden" "hidden\n")
    (make-directory (expand-file-name "dir" root))
    (sandbox-tools-tests--write "dir/file.txt" "file\n")
    ;; Leave a hidden change unselected, so the overlay is retained and
    ;; the summary can be checked again after applying the visible items.
    (sandbox-tools-tests--run
     (concat "touch -d '2001-01-01 00:00:00' dir; "
             "echo more >> dir/file.txt; echo hidden >> .hidden"))
    (let* ((items (sandbox-tools--summary-items root))
           (lines (mapcar #'sandbox-tools-item-line items)))
      (should (member ".d..t...... dir/" lines))
      (sandbox-tools--apply-plan root items)
      (let ((remaining (mapcar #'sandbox-tools-item-line
                               (sandbox-tools--summary-items root))))
        (should (seq-some (lambda (line)
                            (string-suffix-p " .hidden" line))
                          remaining))
        (should-not (seq-some (lambda (line)
                                (string-suffix-p " dir/" line))
                              remaining))))))

(ert-deftest sandbox-tools-test-apply-deletions ()
  "Apply deletes files, empty directories and symlinks with odd names."
  (sandbox-tools-tests--with-bwrap
    (sandbox-tools-tests--write "gone.txt" "gone\n")
    (sandbox-tools-tests--write "trail gone " "gone\n")
    (sandbox-tools-tests--write "target.txt" "target\n")
    (make-directory (expand-file-name "gone-dir" root))
    (make-symbolic-link "target.txt" (expand-file-name "gone-link" root))
    (sandbox-tools-tests--run
     "rm gone.txt 'trail gone ' gone-link; rmdir gone-dir")
    (let ((items (sandbox-tools--summary-items root)))
      (should (member "*deleting   trail gone "
                      (mapcar #'sandbox-tools-item-line items)))
      (cl-letf (((symbol-function 'sandbox-tools--confirm-deletions)
                 (lambda (_deletions) t)))
        (sandbox-tools--apply-plan root items))
      (dolist (file '("gone.txt" "trail gone " "gone-dir" "gone-link"))
        (should-not (file-exists-p (expand-file-name file root)))))))

(ert-deftest sandbox-tools-test-apply-directory-metadata-only ()
  "Applying only a directory item restores its mode and timestamp."
  (sandbox-tools-tests--with-bwrap
    (make-directory (expand-file-name "dir" root))
    (sandbox-tools-tests--write "dir/file.txt" "old\n")
    (set-file-modes (expand-file-name "dir" root) #o755)
    (should (equal (sandbox-tools-tests--run
                    (concat "chmod 700 dir; echo new > dir/file.txt; "
                            "touch -d '2001-01-01' dir"))
                   "exit 0\n"))
    (let ((items (sandbox-tools--summary-items root)))
      (should (seq-some (lambda (item)
                          (equal (sandbox-tools-item-path item)
                                 "dir/file.txt"))
                        items))
      (dolist (item items)
        (setf (sandbox-tools-item-selected item)
              (string-suffix-p "/" (sandbox-tools-item-path item))))
      (sandbox-tools--apply-plan root items)
      (should (= (file-modes (expand-file-name "dir" root)) #o700))
      (should (equal (format-time-string
                      "%Y-%m-%d"
                      (file-attribute-modification-time
                       (file-attributes (expand-file-name "dir" root))))
                     "2001-01-01"))
      (should (equal (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "dir/file.txt" root))
                       (buffer-string))
                     "old\n")))))

(ert-deftest sandbox-tools-test-apply-replaces-symlink-with-directory ()
  "A selected directory replaces a host symlink without following it."
  (sandbox-tools-tests--with-bwrap
    (let ((outside (file-name-as-directory (make-temp-file "sandbox-outside" t))))
      (unwind-protect
          (progn
            (make-symbolic-link outside (expand-file-name "link" root))
            (should (equal (sandbox-tools-tests--run
                            "rm link; mkdir link; echo new > link/f")
                           "exit 0\n"))
            (let ((items (sandbox-tools--summary-items root)))
              (sandbox-tools--apply-plan root items)
              (should (file-directory-p (expand-file-name "link" root)))
              (should-not (file-symlink-p (expand-file-name "link" root)))
              (should (equal (with-temp-buffer
                               (insert-file-contents
                                (expand-file-name "link/f" root))
                               (buffer-string))
                             "new\n"))
              (should (directory-empty-p outside))))
        (delete-directory outside t)))))

(ert-deftest sandbox-tools-test-apply-refuses-paths-outside-project ()
  "Selected deletions cannot follow a host symlink outside the project."
  (sandbox-tools-tests--with-project
    (let* ((outside (file-name-as-directory (make-temp-file "sandbox-outside" t)))
           (victim (expand-file-name "victim" outside)))
      (unwind-protect
          (progn
            (with-temp-file victim (insert "keep\n"))
            (make-symbolic-link outside (expand-file-name "escape" root))
            (let ((items (list (sandbox-tools-item--make
                                :path "escape/victim" :kind 'delete
                                :selected t))))
              (should-error (sandbox-tools--apply-plan root items)
                            :type 'user-error))
            (should (file-exists-p victim)))
        (delete-directory outside t)))))

(provide 'sandbox-tools-tests)
;;; sandbox-tools-tests.el ends here
