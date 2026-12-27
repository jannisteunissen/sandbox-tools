;;; sandbox-tools.el --- Run tools in a sandbox -*- lexical-binding: t; -*-

;; Author: Jannis Teunissen <jannis.teunissen@cwi.nl>
;; Assisted-by: Claude:opus-5.5
;; Assisted-by: OpenAI:gpt-6-luna
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))

;; URL: https://github.com/jannisteunissen/sandbox-tools

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Run shell commands for an LLM (e.g. gptel) inside a bubblewrap sandbox.
;; The project is mounted as an overlay, so every write lands in a scratch
;; directory until you review and apply it (see `sandbox-tools-menu').
;;
;; Host requirements: Linux >= 5.11 (unprivileged overlayfs in user
;; namespaces), bubblewrap >= 0.9 and rsync.  python3 is needed for the
;; network proxy, and inside the sandbox by `edit_file'.
;;
;; This file holds the options, path handling and the command runner.
;; `sandbox-tools-review' has the diff/apply commands and
;; `sandbox-tools-tools' the gptel tool definitions.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'project)

;;;; Options

(defgroup sandbox-tools nil "Sandboxed LLM tools." :group 'tools)

(defcustom sandbox-tools-ro-binds
  '("/usr" "/bin" "/sbin" "/lib" "/lib32" "/lib64"
    "/etc/resolv.conf" "/etc/hosts" "/etc/ssl" "/etc/ca-certificates"
    "/etc/nsswitch.conf" "/etc/localtime" "/etc/passwd" "/etc/group"
    "/etc/alternatives")
  "Host paths bound read-only into the sandbox at the same path.
Missing paths are skipped.  /etc/passwd and /etc/group are needed by
programs that look up the current user (git, python, ssh)."
  :type '(repeat string))

(defcustom sandbox-tools-cache-binds nil
  "Writable host cache mounts as (HOST-SRC . SANDBOX-DST) pairs.
For example:
  ((\"~/.cargo/registry\" . \"/home/sandbox/.cargo/registry\"))
WARNING: HOST-SRC is directly writable on the host and bypasses the overlay."
  :type '(alist :key-type directory :value-type string))

(defcustom sandbox-tools-preserve-env '("LANG" "LC_ALL" "LC_CTYPE")
  "Host environment variables copied into the otherwise empty environment."
  :type '(repeat string))

(defconst sandbox-tools--env
  '(("HOME"     . "/home/sandbox")
    ("TMPDIR"   . "/tmp")
    ("TERM"     . "dumb")
    ("PAGER"    . "cat")
    ("NO_COLOR" . "1")
    ("GIT_OPTIONAL_LOCKS"   . "0")
    ("GIT_CONFIG_GLOBAL"    . "/dev/null")
    ("GIT_CONFIG_NOSYSTEM"  . "1")
    ("GIT_TERMINAL_PROMPT"  . "0")
    ("GIT_AUTHOR_NAME"      . "sandbox")
    ("GIT_AUTHOR_EMAIL"     . "sandbox@localhost")
    ("GIT_COMMITTER_NAME"   . "sandbox")
    ("GIT_COMMITTER_EMAIL"  . "sandbox@localhost"))
  "Environment variables set inside the sandbox (PATH is set separately).")

(defcustom sandbox-tools-path
  "/usr/local/bin:/usr/bin:/bin:/usr/local/sbin:/usr/sbin:/sbin"
  "PATH inside the sandbox."
  :type 'string)

(defcustom sandbox-tools-max-output 6000
  "Bytes of command output (head + tail) handed back to the model."
  :type 'integer)

(defconst sandbox-tools--hard-output-limit (* 8 1024 1024)
  "Truncate captured command output after this many bytes.")

(defcustom sandbox-tools-timeout 120
  "Seconds before a command is killed."
  :type 'integer)

(defconst sandbox-tools--ulimits "ulimit -u 512 -c 0"
  "Shell code run before each command to set resource limits.
Avoid -v (breaks JVM, Go and rustc) and -f (breaks compilers); output
size is capped by `sandbox-tools--hard-output-limit' instead.")

(defcustom sandbox-tools-cancel-on-abort t
  "Non-nil means `gptel-abort' also cancels sandbox commands for the project."
  :type 'boolean)

(defvar sandbox-tools--keep-spills 20
  "Number of truncated command outputs kept in the sandbox's /tmp.")

(defcustom sandbox-tools-scratch-dir (locate-user-emacs-file "sandbox/")
  "Directory holding each project's overlay, /tmp and HOME.
It must be on a filesystem that supports user.* xattrs (ext4, xfs,
btrfs); overlayfs fails on tmpfs and some network filesystems."
  :type 'directory)

(defcustom sandbox-tools-network-whitelist nil
  "Domains allowed through the sandbox's filtering network proxy.
Each entry is HOST, HOST:PORT or *.HOST (optionally with :PORT).  An
entry without a port allows the standard web ports 80 and 443.  Wildcards
match subdomains at DNS label boundaries, never the domain itself.
Private, loopback and link-local addresses are always blocked, even when
listed here."
  :type '(repeat string))

(defcustom sandbox-tools-network-whitelist-file ".sandbox-whitelist"
  "Project-level network whitelist file name, relative to the project root.
It has the same format as `sandbox-tools-network-whitelist': one entry
per line, with `#' comments.  The file is read from the host, never from
inside the sandbox."
  :type 'string)

(defconst sandbox-tools--workdir "/workspace" "Project path inside the sandbox.")
(defconst sandbox-tools--homedir "/home/sandbox" "HOME inside the sandbox.")
(defconst sandbox-tools--allowed-dirs
  (list sandbox-tools--workdir "/tmp" sandbox-tools--homedir)
  "Sandbox directories the file tool may access.")

(defun sandbox-tools--check-programs (&rest programs)
  "Signal a `user-error' unless all host PROGRAMS are on `exec-path'."
  (when-let* ((missing (seq-remove #'executable-find programs)))
    (user-error "Sandbox needs these programs on PATH: %s"
                (string-join missing ", "))))

;;;; Project and scratch paths

(defun sandbox-tools--overlap-p (a b)
  "Non-nil if directory A contains B or B contains A."
  (let ((a (file-name-as-directory (file-truename a)))
        (b (file-name-as-directory (file-truename b))))
    (or (string-prefix-p a b) (string-prefix-p b a))))

(defun sandbox-tools--scratch-root ()
  "The scratch directory, with symlinks resolved."
  (file-name-as-directory
   (file-truename (expand-file-name sandbox-tools-scratch-dir))))

(defun sandbox-tools-root ()
  "Return the root of the current project, with symlinks resolved.
This is the nearest parent containing .git, else the project.el root,
else `default-directory'.  Refuses broad roots such as / or HOME."
  (let ((root (file-name-as-directory
               (file-truename
                (or (locate-dominating-file default-directory ".git")
                    (when-let* ((project (project-current)))
                      (project-root project))
                    default-directory)))))
    (when (member (directory-file-name root)
                  (list "/" "/home" "/tmp" "/root"
                        (directory-file-name (file-truename "~/"))))
      (user-error "Refusing to sandbox %s" root))
    (when (sandbox-tools--overlap-p (sandbox-tools--scratch-root) root)
      (user-error "Scratch dir and project must not contain each other"))
    root))

(defun sandbox-tools--check-cache-binds (root)
  "Refuse cache binds that overlap project ROOT or the scratch directory."
  (pcase-dolist (`(,src . ,_) sandbox-tools-cache-binds)
    (let ((src (file-truename (expand-file-name src))))
      (when (or (sandbox-tools--overlap-p src root)
                (sandbox-tools--overlap-p src (sandbox-tools--scratch-root)))
        (user-error "Cache bind %s overlaps project/scratch; refusing" src)))))

;;;; Network whitelist

(defvar sandbox-tools--install-dir
  (file-name-directory
   (or load-file-name buffer-file-name
       (locate-library "sandbox-tools")))
  "Directory containing the sandbox-tools files.")

(defconst sandbox-tools--hostname-regexp
  "\\`[a-z0-9]\\(?:[a-z0-9-]\\{0,61\\}[a-z0-9]\\)?\\(?:\\.[a-z0-9]\\(?:[a-z0-9-]\\{0,61\\}[a-z0-9]\\)?\\)*\\'"
  "Regexp matching one lowercase DNS hostname.")

(defconst sandbox-tools--ipv4-regexp
  "\\`[0-9]\\{1,3\\}\\.[0-9]\\{1,3\\}\\.[0-9]\\{1,3\\}\\.[0-9]\\{1,3\\}\\'"
  "Regexp matching an IPv4 address literal.")

(defun sandbox-tools--netproxy-file ()
  "Return the path of the Python network proxy helper."
  (and sandbox-tools--install-dir
       (expand-file-name "sandbox-tools-netproxy.py"
                         sandbox-tools--install-dir)))

(defun sandbox-tools--parse-domain-entry (entry &optional allow-wildcard)
  "Parse whitelist ENTRY and return (HOST WILDCARD PORT).
ENTRY may be HOST, HOST:PORT or *.HOST, optionally copied from a URL.
Signal a `user-error' if ENTRY is malformed or wildcards are not allowed."
  (let ((text (downcase (string-trim entry))))
    (when (string-match "\\`[a-z][a-z0-9+.-]*://" text)
      (setq text (substring text (match-end 0))))
    (when (string-match "[/?#]" text)
      (setq text (substring text 0 (match-beginning 0))))
    (let ((wildcard nil))
      (cond ((string-prefix-p "*." text)
             (unless allow-wildcard
               (user-error "Wildcards are not allowed here: %s" entry))
             (setq wildcard t
                   text (substring text 2)))
            ((string-match-p "\\*" text)
             (user-error "Wildcard must be written *.domain: %s" entry)))
      (when (string-empty-p text)
        (user-error "Empty domain"))
      (when (or (string-prefix-p "[" text)
                (> (cl-count ?: text) 1))
        (user-error "IP addresses cannot be whitelisted: %s" entry))
      (let ((host text)
            (port nil))
        (when (string-match "\\`\\(.+\\):\\([^:]*\\)\\'" text)
          (setq host (match-string 1 text)
                port (match-string 2 text))
          (unless (string-match-p "\\`[0-9]+\\'" port)
            (user-error "Invalid port in %s" entry))
          (setq port (string-to-number port))
          (unless (and (>= port 1) (<= port 65535))
            (user-error "Port out of range in %s" entry)))
        (when (string-suffix-p "." host)
          (setq host (substring host 0 -1)))
        (unless (and (<= (length host) 253)
                     (string-match-p sandbox-tools--hostname-regexp host))
          (user-error "Invalid domain %s" entry))
        (when (string-match-p sandbox-tools--ipv4-regexp host)
          (user-error "IP addresses cannot be whitelisted: %s" entry))
        (when (and wildcard (not (string-match-p "\\." host)))
          (user-error "Wildcard domain needs at least two labels: %s" entry))
        (list host wildcard port)))))

(defun sandbox-tools--format-domain-rule (rule)
  "Return canonical whitelist string for parsed RULE (HOST WILDCARD PORT)."
  (pcase-let ((`(,host ,wildcard ,port) rule))
    (concat (if wildcard "*." "") host
            (if port (format ":%d" port) ""))))

(defun sandbox-tools--normalize-domain-entry (entry &optional allow-wildcard)
  "Return ENTRY in canonical form, or signal a `user-error'."
  (sandbox-tools--format-domain-rule
   (sandbox-tools--parse-domain-entry entry allow-wildcard)))

(defun sandbox-tools--domain-rule-matches-p (host port rule)
  "Non-nil if parsed whitelist RULE matches HOST on PORT."
  (pcase-let ((`(,rule-host ,wildcard ,rule-port) rule))
    (and (if rule-port
             (= port rule-port)
           (memq port '(80 443)))
         (if wildcard
             (string-suffix-p (concat "." rule-host) host)
           (string= host rule-host)))))

(defun sandbox-tools--network-domain-match-p (host port entry)
  "Non-nil if normalized ENTRY matches HOST on PORT."
  (sandbox-tools--domain-rule-matches-p
   host port (sandbox-tools--parse-domain-entry entry t)))

(defun sandbox-tools--network-allowed-p (host port rules)
  "Non-nil if HOST on PORT is allowed by parsed whitelist RULES."
  (seq-some (lambda (rule)
              (sandbox-tools--domain-rule-matches-p host port rule))
            rules))

(defun sandbox-tools--network-local-host-p (host)
  "Non-nil if HOST is an IP literal or an obviously local hostname."
  (let ((host (downcase (string-trim host))))
    (when (string-suffix-p "." host)
      (setq host (substring host 0 -1)))
    (or (string-match-p sandbox-tools--ipv4-regexp host)
        (string-match-p ":" host)
        (member host '("localhost" "home.arpa"))
        (string-suffix-p ".localhost" host)
        (string-suffix-p ".local" host)
        (string-suffix-p ".internal" host)
        (string-suffix-p ".home.arpa" host)
        (not (string-match-p "\\." host)))))

(defun sandbox-tools--network-project-file (root)
  "Return the network whitelist file path for project ROOT."
  (let ((name sandbox-tools-network-whitelist-file))
    (when (or (not (stringp name))
              (string-empty-p name)
              (file-name-absolute-p name)
              (member ".." (split-string name "/" t)))
      (user-error "Invalid `sandbox-tools-network-whitelist-file': %S" name))
    (expand-file-name name root)))

(defun sandbox-tools--network-global-rules ()
  "Return the parsed entries of `sandbox-tools-network-whitelist'."
  (mapcar (lambda (entry)
            (condition-case err
                (sandbox-tools--parse-domain-entry entry t)
              (user-error
               (user-error "Invalid `sandbox-tools-network-whitelist' entry %S: %s"
                           entry (error-message-string err)))))
          sandbox-tools-network-whitelist))

(defun sandbox-tools--network-read-project-rules (root)
  "Return the parsed whitelist rules of project ROOT's file."
  (let ((file (sandbox-tools--network-project-file root)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((line-no 0)
              (rules nil))
          (while (not (eobp))
            (setq line-no (1+ line-no))
            (let* ((line (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position)))
                   (clean (string-trim (car (split-string line "#")))))
              (when (and clean (not (string-empty-p clean)))
                (condition-case err
                    (push (sandbox-tools--parse-domain-entry clean t) rules)
                  (user-error
                   (user-error "%s:%d: %s" file line-no
                               (error-message-string err))))))
            (forward-line 1))
          (nreverse rules))))))

(defun sandbox-tools--network-read-project-whitelist (root)
  "Return the normalized whitelist entries of project ROOT's file."
  (mapcar #'sandbox-tools--format-domain-rule
          (sandbox-tools--network-read-project-rules root)))

(defun sandbox-tools--approve-domain (host port command)
  "Ask whether HOST on PORT may be used by COMMAND."
  (let* ((target (if port
                     (format "%s:%d" host port)
                   (format "%s (ports 80/443)" host)))
         (cmd (truncate-string-to-width
               (replace-regexp-in-string "[ \t\n]+" " " command)
               80 nil nil "…")))
    (y-or-n-p (format "Sandbox network: allow %s for `%s'? " target cmd))))

(defun sandbox-tools--network-prepare (root command network)
  "Validate NETWORK for COMMAND in ROOT and approve declared domains.
NETWORK nil means no network; t enables the proxy with whitelist-only
access; a list declares the host[:port] entries the command needs.
Return nil, t, or a list of extra entries approved for this run."
  (when network
    (let* ((declared
            (cond ((eq network t) nil)
                  ((and (listp network) (seq-every-p #'stringp network))
                   (mapcar (lambda (entry)
                             (pcase-let ((`(,host ,_wildcard ,port)
                                          (sandbox-tools--parse-domain-entry
                                           entry nil)))
                               (cons host port)))
                           network))
                  (t (user-error "Invalid network request: %S" network))))
           (existing (append
                      (sandbox-tools--network-global-rules)
                      (sandbox-tools--network-read-project-rules root)))
           (extra nil))
      (dolist (domain declared)
        (let* ((host (car domain))
               (port (cdr domain))
               (rule (list host nil port))
               (entry (sandbox-tools--format-domain-rule rule)))
          (when (sandbox-tools--network-local-host-p host)
            (user-error "Refusing network access to local/private host %s" host))
          (unless (if port
                      (sandbox-tools--network-allowed-p host port existing)
                    (and (sandbox-tools--network-allowed-p host 80 existing)
                         (sandbox-tools--network-allowed-p host 443 existing)))
            (unless (sandbox-tools--approve-domain host port command)
              (user-error "Network access to %s denied" entry))
            (push entry extra)
            (push rule existing))))
      (or (delete-dups extra) t))))

(defun sandbox-tools-edit-network-whitelist ()
  "Open the current project's network whitelist file."
  (interactive)
  (let* ((root (sandbox-tools-root))
         (file (sandbox-tools--network-project-file root)))
    (unless (file-exists-p file)
      (with-temp-file file
        (insert "# Network whitelist for sandbox-tools.\n"
                "# One entry per line: host, host:port or *.host.\n"
                "# Entries without a port allow the standard ports 80 and 443.\n")))
    (find-file file)))

(defun sandbox-tools--path (root sub)
  "Return the scratch directory SUB for project ROOT, without creating it.
Projects are told apart by basename plus a hash of the full path."
  (let ((project (format "%s-%s"
                         (file-name-nondirectory (directory-file-name root))
                         (substring (md5 root) 0 12))))
    (expand-file-name (concat project "/" sub) (sandbox-tools--scratch-root))))

(defun sandbox-tools--dir (root sub)
  "Return the scratch directory SUB for project ROOT, creating it if needed."
  (let ((dir (sandbox-tools--path root sub)))
    (make-directory dir t)
    dir))

(defun sandbox-tools--check-path (path)
  "Signal a `user-error' unless PATH is inside an allowed sandbox directory.
Relative paths are taken relative to `sandbox-tools--workdir'."
  (unless (and (stringp path) (not (string-empty-p path)))
    (user-error "Path argument is missing or empty; supply a file name"))
  (sandbox-tools-root)                  ; still validate the project
  ;; Normalize lexically (resolves ".." and "~").  Don't use
  ;; `file-in-directory-p', which would consult the host filesystem.
  (let ((abs (file-name-as-directory
              (expand-file-name path sandbox-tools--workdir))))
    (unless (seq-some (lambda (dir)
                        (string-prefix-p (file-name-as-directory dir) abs))
                      sandbox-tools--allowed-dirs)
      (user-error "Refusing path %s (allowed: %s)"
                  path (string-join sandbox-tools--allowed-dirs ", ")))))

;;;; Network proxy

(defun sandbox-tools--network-start (root network)
  "Start a per-command network proxy for ROOT and return runtime info.
NETWORK is t or a list of extra whitelist entries for this run."
  (sandbox-tools--check-programs "python3")
  (let ((helper (sandbox-tools--netproxy-file)))
    (unless (and helper (file-exists-p helper))
      (user-error "Network proxy helper not found: %s" helper))
    (let* ((dir (file-name-as-directory
                 (make-temp-file "sandbox-tools-net-" t)))
           (rules-file (expand-file-name "rules.txt" dir))
           (ready (expand-file-name "proxy.ready" dir))
           (socket (expand-file-name "proxy.sock" dir))
           (proxy-proc nil)
           (proxy-buf nil)
           (net (list :dir dir :socket socket :helper helper
                      :proxy-proc nil :proxy-buf nil))
           (rules
            (delete-dups
             (append
              (sandbox-tools--network-global-rules)
              (sandbox-tools--network-read-project-rules root)
              (when (listp network)
                (mapcar (lambda (entry)
                          (sandbox-tools--parse-domain-entry entry t))
                        network))))))
      (condition-case err
          (progn
            (with-temp-file rules-file
              (dolist (rule rules)
                (insert (sandbox-tools--format-domain-rule rule) "\n")))
            (setq proxy-buf (generate-new-buffer " *sandbox-netproxy*"))
            (setq net (plist-put net :proxy-buf proxy-buf))
            (setq proxy-proc
                  (make-process
                   :name "sandbox-netproxy"
                   :buffer proxy-buf
                   :stderr proxy-buf
                   :noquery t
                   :connection-type 'pipe
                   :coding 'utf-8-unix
                   :command
                   (list "python3" helper "proxy"
                         "--socket" socket
                         "--rules" rules-file
                         "--ready-file" ready)))
            (setq net (plist-put net :proxy-proc proxy-proc))
            (ignore-errors (process-send-eof proxy-proc))
            (let ((deadline (+ (float-time) 3.0)))
              (while (and (not (file-exists-p ready))
                          (process-live-p proxy-proc)
                          (< (float-time) deadline))
                (accept-process-output nil 0.02))
              (unless (file-exists-p ready)
                (let ((msg (with-current-buffer proxy-buf
                             (string-trim (buffer-string)))))
                  (user-error "Could not start network proxy%s"
                              (if (string-empty-p msg)
                                  ""
                                (concat ": " msg))))))
            net)
        (error
         (sandbox-tools--network-stop net)
         (signal (car err) (cdr err)))))))

(defun sandbox-tools--network-stop (net)
  "Stop the network proxy in runtime info NET and remove its scratch dir."
  (when net
    (let ((dir (plist-get net :dir))
          (proxy (plist-get net :proxy-proc))
          (buf (plist-get net :proxy-buf)))
      (when (process-live-p proxy)
        (ignore-errors (delete-process proxy)))
      (when (and buf (buffer-live-p buf))
        (ignore-errors (kill-buffer buf)))
      (ignore-errors (delete-directory dir t)))))

(defconst sandbox-tools--network-proxy-host "127.0.0.1"
  "Loopback address the in-sandbox network relay listens on.")

(defconst sandbox-tools--network-proxy-port 3128
  "Port the in-sandbox network relay listens on.")

(defconst sandbox-tools--network-proxy-url
  (format "http://%s:%d" sandbox-tools--network-proxy-host
          sandbox-tools--network-proxy-port)
  "Proxy URL exported to programs inside the sandbox.")

(defun sandbox-tools--network-args (net)
  "bwrap arguments for network runtime info NET, or nil."
  (when net
    (append
     (list "--tmpfs" "/run"
           "--dir" "/run/sandbox-tools"
           "--ro-bind" (plist-get net :helper) "/run/sandbox-tools/netproxy.py"
           "--bind" (plist-get net :socket) "/run/sandbox-tools/proxy.sock")
     (mapcan (lambda (var)
               (list "--setenv" var sandbox-tools--network-proxy-url))
             '("HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY"
               "http_proxy" "https_proxy" "all_proxy"))
     (list "--setenv" "NO_PROXY" "" "--setenv" "no_proxy" ""))))

;;;; bwrap arguments

(defun sandbox-tools--base-args ()
  "bwrap arguments shared by command and review sandboxes."
  `("--unshare-all" "--die-with-parent" "--new-session"
    "--cap-drop" "ALL" "--clearenv"
    "--proc" "/proc" "--dev" "/dev" "--tmpfs" "/dev/shm"
    ,@(mapcan (lambda (dir) (list "--ro-bind-try" dir dir))
              sandbox-tools-ro-binds)
    "--setenv" "PATH" ,sandbox-tools-path))

(defun sandbox-tools--env-args ()
  "bwrap --setenv arguments for the sandbox environment and preserved variables."
  (append
   (mapcan (pcase-lambda (`(,name . ,value)) (list "--setenv" name value))
           sandbox-tools--env)
   (mapcan (lambda (name)
             (let ((value (getenv name)))
               (when (and value (not (string-empty-p value)))
                 (list "--setenv" name value))))
           sandbox-tools-preserve-env)))

(defun sandbox-tools--bind-args (root &optional net)
  "bwrap arguments for running a command in project ROOT.
NET, when non-nil, is network runtime info from
`sandbox-tools--network-start'; it mounts the proxy socket and sets the
proxy environment variables."
  (sandbox-tools--check-cache-binds root)
  `(,@(sandbox-tools--base-args)
    "--dir" "/home"
    "--bind" ,(sandbox-tools--dir root "tmp") "/tmp"
    "--bind" ,(sandbox-tools--dir root "home") ,sandbox-tools--homedir
    ;; Cache binds must come after the HOME bind, which would hide them.
    ,@(mapcan (pcase-lambda (`(,src . ,dst))
                (list "--bind-try" (expand-file-name src) dst))
              sandbox-tools-cache-binds)
    ;; The project looks writable, but all writes land in "upper".
    "--overlay-src" ,(directory-file-name root)
    "--overlay" ,(sandbox-tools--dir root "upper") ,(sandbox-tools--dir root "work")
    ,sandbox-tools--workdir
    "--chdir" ,sandbox-tools--workdir
    "--hostname" "sandbox"
    ,@(sandbox-tools--env-args)
    ,@(sandbox-tools--network-args net)))

;;;; Running commands

(defvar sandbox-tools--queue (make-hash-table :test #'equal)
  "Pending jobs (CALLBACK COMMAND NETWORK STDIN MAX-OUTPUT) per project
root, oldest first.")

(defvar sandbox-tools--running (make-hash-table :test #'equal)
  "The sandbox process per project root.
The entry is set when the process starts and cleared by its sentinel.
It stays set while a dead process's sentinel is still pending, so two
overlay mounts never share the same upper/work directories.")

(defun sandbox-tools--check-idle (root)
  "Signal a `user-error' if a sandbox command is running or queued for ROOT."
  (when (or (gethash root sandbox-tools--running)
            (gethash root sandbox-tools--queue))
    (user-error "A sandbox command is still running for %s" root)))

(defun sandbox-tools--safe-call (callback result)
  "Call CALLBACK with RESULT.  Report its errors instead of signaling them."
  (condition-case err
      (funcall callback result)
    (error (message "sandbox-tools: callback failed: %s"
                    (error-message-string err)))))

(defun sandbox-tools--next (root)
  "Start queued commands for ROOT while none is running.
A job that fails to start gets an error result, and the next job is tried."
  (while (and (not (gethash root sandbox-tools--running))
              (gethash root sandbox-tools--queue))
    (let ((job (pop (gethash root sandbox-tools--queue))))
      (condition-case err
          (apply #'sandbox-tools--start root job)
        (error (sandbox-tools--safe-call (car job)
                                         (error-message-string err)))))))

(defconst sandbox-tools--emit-template "\
n=$(wc -c < %1$s)
h=$(( %2$d / 2 ))
if [ \"$n\" -le %2$d ]; then
  cat %1$s
  rm -f %1$s
else
  head -c \"$h\" %1$s
  printf '\\n\\n…[%%d bytes elided — full output at %1$s, use grep/sed -n on it]…\\n\\n' \"$(( n - 2 * h ))\"
  tail -c \"$h\" %1$s
fi"
  "Shell code printing the head and tail of an output file.
Format arguments: %1$s is the file, %2$d the maximum bytes to print.")

(defconst sandbox-tools--network-relay-setup
  (format "\
if ! command -v python3 >/dev/null 2>&1; then
  echo 'sandbox-tools: network requested but python3 is not available in the sandbox'
  exit 125
fi
rm -f /tmp/.sandbox-tools-relay.ready
python3 /run/sandbox-tools/netproxy.py relay --listen %s:%d --unix /run/sandbox-tools/proxy.sock --ready-file /tmp/.sandbox-tools-relay.ready >/dev/null 2>&1 &
sandbox_relay_pid=$!
cleanup_sandbox_relay() {
  kill \"$sandbox_relay_pid\" 2>/dev/null
  wait \"$sandbox_relay_pid\" 2>/dev/null
  rm -f /tmp/.sandbox-tools-relay.ready
}
trap cleanup_sandbox_relay EXIT
i=0
while [ ! -e /tmp/.sandbox-tools-relay.ready ] && kill -0 \"$sandbox_relay_pid\" 2>/dev/null; do
  i=$((i + 1))
  if [ \"$i\" -ge 150 ]; then break; fi
  sleep 0.02
done
if [ ! -e /tmp/.sandbox-tools-relay.ready ]; then
  echo 'sandbox-tools: failed to start the network relay'
  exit 125
fi
"
          sandbox-tools--network-proxy-host
          sandbox-tools--network-proxy-port)
  "Shell code starting the relay that exposes the host proxy inside the sandbox.")

(defun sandbox-tools--wrapper-script (command stdin spill max-output &optional network)
  "Return a shell script that runs COMMAND and prints output.
COMMAND runs under `timeout'. If its output length exceeds
MAX_OUTPUT, its full output is saved to the file SPILL,
capped at `sandbox-tools--hard-output-limit' bytes. Then only the head
and tail of SPILL are printed. If STDIN is nil, COMMAND's standard
input is /dev/null.  When NETWORK is non-nil, start the local proxy
relay before running COMMAND."
  (format "%s 2>/dev/null
%s
ls -1t /tmp/out.* 2>/dev/null | tail -n +%d | xargs -r rm -f --
timeout -k 2 %d bash --norc --noprofile -c %s %s >%s 2>&1
status=$?
truncate -s '<%d' %s 2>/dev/null
%s
exit $status"
          sandbox-tools--ulimits
          (if network sandbox-tools--network-relay-setup "")
          sandbox-tools--keep-spills
          sandbox-tools-timeout (shell-quote-argument command)
          (if stdin "" "</dev/null") spill
          sandbox-tools--hard-output-limit spill
          (format sandbox-tools--emit-template spill max-output)))

(defun sandbox-tools--format-result (code output)
  "Describe exit CODE, then OUTPUT, as the text returned to the caller."
  (format "exit %d%s\n%s"
          code
          (cond ((= code 124) (format " (timed out after %ds)" sandbox-tools-timeout))
                ((> code 128) (format " (signal %d)" (- code 128)))
                (t ""))
          output))

(defun sandbox-tools--on-exit (proc callback)
  "Once PROC has finished, call CALLBACK with its result text."
  (let* ((buf (process-buffer proc))
         (output (if (buffer-live-p buf)
                     (prog1 (with-current-buffer buf (buffer-string))
                       (kill-buffer buf))
                   ""))
         (code (process-exit-status proc)))
    (sandbox-tools--safe-call
     callback
     (cond ((process-get proc 'sandbox-cancelled)
            (concat "cancelled by user\n" output))
           ((eq (process-status proc) 'signal)
            (format "killed by signal %d\n%s" code output))
           (t (sandbox-tools--format-result code output))))))

(defun sandbox-tools--start (root callback command network stdin max-output)
  "Start COMMAND for ROOT now.  Only `sandbox-tools--next' calls this.
NETWORK is nil, t or a list of extra allowed whitelist entries.
MAX-OUTPUT, if non-nil, overrides `sandbox-tools-max-output'."
  (let ((net nil))
    (condition-case err
        (progn
          (when network
            (setq net (sandbox-tools--network-start root network)))
          (let* ((spill (format "/tmp/out.%s" (format-time-string "%s%N")))
                 (script (sandbox-tools--wrapper-script
                          command stdin spill
                          (or max-output sandbox-tools-max-output)
                          (and net t)))
                 (args (sandbox-tools--bind-args root net))
                 (proc (make-process
                        :name "gptel-sandbox"
                        :buffer (generate-new-buffer " *sandbox*")
                        :noquery t
                        :connection-type 'pipe
                        :coding 'utf-8-unix
                        :command `("bwrap" ,@args
                                   "--" "bash" "--norc" "--noprofile" "-c" ,script)
                        :sentinel
                        (lambda (proc _event)
                          (when (memq (process-status proc) '(exit signal))
                            (unwind-protect
                                (sandbox-tools--on-exit proc callback)
                              (sandbox-tools--network-stop
                               (process-get proc 'sandbox-net))
                              (when (eq (gethash root sandbox-tools--running) proc)
                                (remhash root sandbox-tools--running))
                              (sandbox-tools--next root)))))))
            ;; Sentinels only run while Emacs waits, so nothing can run between
            ;; `make-process' and these lines.
            (puthash root proc sandbox-tools--running)
            (process-put proc 'sandbox-net net)
            (when stdin (ignore-errors (process-send-string proc stdin)))
            (ignore-errors (process-send-eof proc))
            proc))
      (error
       (when net
         (ignore-errors (sandbox-tools--network-stop net)))
       (signal (car err) (cdr err))))))

(defun sandbox-tools--run (callback command &optional network stdin max-output)
  "Run COMMAND in a fresh sandbox and call CALLBACK with the result text.
NETWORK nil disables network access.  t enables the filtering proxy;
a list enables it and declares those host[:port] domains for confirmation.
STDIN, if non-nil, is a string sent to the command's standard input.
MAX-OUTPUT, if non-nil, overrides `sandbox-tools-max-output' for this
command.  Commands for the same project are queued and run one at a
time, in order.  CALLBACK is called exactly once."
  (condition-case err
      (let* ((root (sandbox-tools-root))
             (network-request network))
        (sandbox-tools--check-programs "bwrap")
        (when network-request
          (sandbox-tools--check-programs "python3")
          (let ((helper (sandbox-tools--netproxy-file)))
            (unless (and helper (file-exists-p helper))
              (user-error "Network proxy helper not found: %s" helper))))
        (let ((network (sandbox-tools--network-prepare
                        root command network-request)))
          (setf (gethash root sandbox-tools--queue)
                (nconc (gethash root sandbox-tools--queue)
                       (list (list callback command network stdin max-output))))
          (sandbox-tools--next root)))
    (error (sandbox-tools--safe-call callback (error-message-string err)))))

;;;; Cancellation

(defun sandbox-tools-cancel (&optional root)
  "Cancel queued and running sandbox commands for project ROOT.
Queued jobs get a \"cancelled\" result right away.  The running process
is killed, and its sentinel reports the cancellation.  Its slot is kept
until then, so no new sandbox can mount the overlay too early."
  (interactive)
  (let* ((root (or root (sandbox-tools-root)))
         (jobs (gethash root sandbox-tools--queue))
         (proc (gethash root sandbox-tools--running))
         (live (and proc (process-live-p proc))))
    (remhash root sandbox-tools--queue)
    (dolist (job jobs)
      (sandbox-tools--safe-call (car job) "cancelled by user: command was not run"))
    (when live
      (process-put proc 'sandbox-cancelled t)
      (kill-process proc))
    (when (called-interactively-p 'any)
      (message "Sandbox: cancelled %d queued%s"
               (length jobs) (if live " + 1 running" "")))))

(defun sandbox-tools--on-gptel-abort (&optional buf &rest _)
  "Cancel sandbox commands for the project of BUF after `gptel-abort'."
  (when sandbox-tools-cancel-on-abort
    (ignore-errors
      (with-current-buffer (or buf (current-buffer))
        (sandbox-tools-cancel)))))

(with-eval-after-load 'gptel
  (advice-add 'gptel-abort :after #'sandbox-tools--on-gptel-abort))

(provide 'sandbox-tools)

;; Load the rest of the package
(cl-eval-when (load eval)
  (require 'sandbox-tools-review)

  ;; If gptel is available, load the tools
  (when (require 'gptel nil t)
    (require 'sandbox-tools-tools)))

;;; sandbox-tools.el ends here
