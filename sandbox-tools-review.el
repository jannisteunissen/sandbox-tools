;;; sandbox-tools-review.el --- Review and apply sandbox changes -*- lexical-binding: t; -*-

;; Author: Jannis Teunissen <jannis.teunissen@cwi.nl>
;; Assisted-by: Claude:opus-5.5
;; Assisted-by: OpenAI:gpt-6-luna

;;; Commentary:

;; Commands to show, apply and discard what sandboxed commands wrote to
;; the project overlay, plus status and a menu.

;;; Code:

(require 'sandbox-tools)
(require 'tabulated-list)

(defvar sandbox-tools--review-exclude '(".git")
  "Directory names left out of the diff and the apply plan.")

(defvar sandbox-tools--diff-max-file-size (* 1024 1024)
  "Files larger than this many bytes are listed but not diffed.")

(defvar sandbox-tools--diff-max-output (* 20 1024 1024)
  "Truncate the *sandbox diff* patch text after this many bytes.")

(defvar sandbox-tools--diff-font-lock-size (* 2 1024 1024)
  "Disable `diff-mode' font-lock and refinement above this buffer size.")

;;;; Helpers

(defmacro sandbox-tools--capture (&rest body)
  "Run BODY in a temporary buffer; return (VALUE . BUFFER-TEXT)."
  (declare (indent 0))
  `(with-temp-buffer (cons (progn ,@body) (buffer-string))))

(defun sandbox-tools--review-args (root command)
  "Return the `bwrap' arguments that run COMMAND against project ROOT.
ROOT is bound read-only at /real, and with the overlay's changes on
top at /merged."
  (let ((real (directory-file-name root)))
    `(,@(sandbox-tools--base-args)
      "--ro-bind" ,real "/real"
      ;; The last --overlay-src is the top layer.
      "--overlay-src" ,real
      "--overlay-src" ,(sandbox-tools--dir root "upper")
      "--ro-overlay" "/merged"
      "--" ,@command)))

(defun sandbox-tools--review (root command &optional infile)
  "Run COMMAND, a list, in a sandbox that shows project ROOT twice, read-only.
/real is the project as it is on the host; /merged is the project with
the sandbox's changes on top.  If INFILE is non-nil, feed that file to
COMMAND's stdin.  Output goes to the current buffer.  Return the exit
status."
  (sandbox-tools--check-idle root)
  (let ((default-directory (file-name-as-directory root)))
    (apply #'call-process "bwrap" infile t nil
           (sandbox-tools--review-args root command))))

(defun sandbox-tools--exit-ok-p (status &optional max)
  "Non-nil if `call-process' STATUS is an exit code no greater than MAX.
MAX defaults to 0.  A string STATUS (killed by a signal) is a failure."
  (and (integerp status) (<= status (or max 0))))

(defun sandbox-tools--result-ok-p (result)
  "Non-nil if RESULT, a (STATUS . OUTPUT) pair, has success status."
  (sandbox-tools--exit-ok-p (car result)))

(defun sandbox-tools--status-desc (status)
  "Describe `call-process' STATUS for an error message."
  (if (integerp status)
      (format "exit %d" status)
    (format "aborted: %s" status)))

(defun sandbox-tools--step (label result)
  "Return the output of RESULT, a (STATUS . OUTPUT) pair.
If STATUS is a failure, show OUTPUT and signal an error naming LABEL."
  (pcase-let ((`(,status . ,output) result))
    (unless (sandbox-tools--exit-ok-p status)
      (sandbox-tools--display "*sandbox apply error*" output)
      (user-error "%s failed (%s); overlay retained"
                  label (sandbox-tools--status-desc status)))
    output))

(defun sandbox-tools--display (name text)
  "Show TEXT in a read-only buffer called NAME."
  (with-current-buffer (get-buffer-create name)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert text)
      (special-mode))
    (pop-to-buffer (current-buffer))))

(defun sandbox-tools--project-buffers (root &optional modified)
  "Buffers visiting files under ROOT.
Return only modified buffers if MODIFIED is non-nil, else only unmodified."
  (seq-filter
   (lambda (buf)
     (with-current-buffer buf
       (and buffer-file-name
            (file-in-directory-p buffer-file-name root)
            (if modified (buffer-modified-p) (not (buffer-modified-p))))))
   (buffer-list)))

(defun sandbox-tools--revert-project-buffers (root)
  "Revert unmodified buffers visiting files under ROOT and refresh VC."
  (dolist (buf (sandbox-tools--project-buffers root))
    (with-current-buffer buf
      (when (file-exists-p buffer-file-name)
        (ignore-errors (revert-buffer :ignore-auto :noconfirm)))))
  (ignore-errors (vc-refresh-state)))

;;;; Parsing rsync --itemize-changes output

(defun sandbox-tools--item (line)
  "Parse an rsync itemized LINE into (PATH . KIND).
KIND is `change' or `delete'.  Return nil if LINE names no path.
File names may contain spaces (including trailing ones), so only the
fixed rsync prefix is stripped.  Callers should pass
`--out-format=%i %n' to rsync, which avoids appending \" -> TARGET\"
to symlink paths."
  (cond
   ((string-prefix-p "*deleting   " line)
    (cons (substring line (length "*deleting   ")) 'delete))
   ((string-match "\\`[<>ch.*][fdLDS][^ ]* \\(.+\\)\\'" line)
    (cons (match-string 1 line) 'change))))

(defun sandbox-tools--excluded-p (path)
  "Non-nil if relative PATH has a component in `sandbox-tools--review-exclude'."
  (seq-some (lambda (part) (member part sandbox-tools--review-exclude))
            (split-string path "/" t)))

(defun sandbox-tools--hidden-p (path)
  "Non-nil if some component of relative PATH starts with a dot."
  (seq-some (lambda (part) (string-prefix-p "." part))
            (split-string path "/" t)))

(cl-defstruct (sandbox-tools--entry (:constructor sandbox-tools--entry-make))
  "One parsed rsync summary line."
  line path kind hidden)

(defun sandbox-tools--parse-entry (line)
  "Parse rsync summary LINE into a `sandbox-tools--entry', or nil."
  (when-let* ((item (sandbox-tools--item line)))
    (let ((path (car item)))
      (sandbox-tools--entry-make :line line :path path
                                 :kind (cdr item)
                                 :hidden (sandbox-tools--hidden-p path)))))

(defun sandbox-tools--as-entries (summary)
  "Return SUMMARY as a list of `sandbox-tools--entry' objects.
SUMMARY may already contain entries or rsync summary lines."
  (delq nil
        (mapcar (lambda (item)
                  (if (sandbox-tools--entry-p item)
                      item
                    (sandbox-tools--parse-entry item)))
                summary)))

(defun sandbox-tools--symlink-target-safe-p (path target)
  "Non-nil if symlink TARGET at relative PATH stays inside the project.
This matches rsync's --safe-links rules: a leading run of \"..\"
components may climb to the project root, but any other \"..\" is
rejected, as is climbing above the root."
  (let ((depth (length (seq-remove
                        (lambda (part) (equal part "."))
                        (split-string (or (file-name-directory path) "")
                                      "/" t))))
        (leading t)
        (safe t))
    (dolist (part (split-string target "/" t))
      (if (equal part "..")
          (if leading
              (progn
                (setq depth (1- depth))
                (when (< depth 0)
                  (setq safe nil)))
            (setq safe nil))
        (setq leading nil)))
    safe))

(defun sandbox-tools--unsafe-symlink-target (root path)
  "Return PATH's target if ROOT's overlay has PATH as an unsafe symlink.
A symlink is unsafe when it is absolute or resolves outside ROOT, either
lexically or through a symlink that already exists on the host.  Such
links are not copied to the host."
  (let* ((upper (file-name-as-directory (sandbox-tools--path root "upper")))
         (link (expand-file-name path upper))
         (target (file-symlink-p link)))
    (when target
      (let* ((root-dir (file-name-as-directory (file-truename root)))
             (resolved (expand-file-name
                        target (file-name-directory
                                (expand-file-name path root)))))
        (unless (and (not (file-name-absolute-p target))
                     (sandbox-tools--symlink-target-safe-p path target)
                     (string-prefix-p root-dir (file-name-as-directory resolved))
                     (condition-case nil
                         (string-prefix-p
                          root-dir
                          (file-name-as-directory (file-truename resolved)))
                       (error nil)))
          target)))))

;;;; Diff

(defun sandbox-tools--summary-entries (root)
  "Return parsed entries for ROOT's sandbox changes, hidden paths last.
This shows changes `diff' cannot, such as empty files, modes,
symlinks and deletions.  Excluded paths are omitted."
  (pcase-let ((`(,status . ,output)
               (sandbox-tools--capture
                 (sandbox-tools--review
                  root
                  '("rsync" "-ni" "-aH" "--delete"
                    "--out-format=%i %n"
                    "/merged/" "/real/")))))
    (unless (sandbox-tools--exit-ok-p status)
      (error "Failed to summarize sandbox changes: %s"
             (sandbox-tools--status-desc status)))
    (let ((entries
           (seq-filter
            (lambda (entry)
              (let ((path (sandbox-tools--entry-path entry)))
                (and (not (string-empty-p path))
                     (not (equal path "./"))
                     (not (sandbox-tools--excluded-p path)))))
            ;; Do not trim spaces: they can be part of a file name.
            ;; Each item is exactly one line.
            (sandbox-tools--as-entries
             (split-string output "\n" t)))))
      (append (seq-remove #'sandbox-tools--entry-hidden entries)
              (seq-filter #'sandbox-tools--entry-hidden entries)))))

(defun sandbox-tools--summary (root)
  "Return rsync's list of changes for ROOT as itemized line strings."
  (mapcar #'sandbox-tools--entry-line
          (sandbox-tools--summary-entries root)))

(defconst sandbox-tools--diff-script "
max=$1; limit=$2
while IFS= read -r f; do
  r=/real/$f; m=/merged/$f
  case \"$f\" in */) continue ;; esac
  if [ -d \"$m\" ] && [ ! -L \"$m\" ] && \
     [ -d \"$r\" ] && [ ! -L \"$r\" ]; then
    continue
  fi
  if [ -L \"$m\" ] || [ -L \"$r\" ]; then
    if [ -L \"$m\" ]; then mt=$(readlink -- \"$m\"); else mt='(not a symlink)'; fi
    if [ -L \"$r\" ]; then rt=$(readlink -- \"$r\"); else rt='(not a symlink)'; fi
    if [ \"$mt\" != \"$rt\" ]; then
      printf '%s\\n' \"--- a/$f\" \"+++ b/$f\" \"-symlink -> $rt\" \"+symlink -> $mt\"
    else
      printf '# %s: symlink metadata-only change\\n' \"$f\"
    fi
    continue
  fi
  if [ -e \"$m\" ] && [ ! -f \"$m\" ]; then
    printf '# %s: not diffed (not a regular file)\\n' \"$f\"; continue
  fi
  if [ -e \"$r\" ] && [ ! -f \"$r\" ]; then
    printf '# %s: not diffed (not a regular file)\\n' \"$f\"; continue
  fi
  s=$(stat -c %s -- \"$m\" 2>/dev/null || echo 0)
  t=$(stat -c %s -- \"$r\" 2>/dev/null || echo 0)
  if [ \"$s\" -gt \"$max\" ] || [ \"$t\" -gt \"$max\" ]; then
    printf '# %s: not diffed (%s -> %s bytes)\\n' \"$f\" \"$t\" \"$s\"; continue
  fi
  diff -uN --no-dereference --label \"a/$f\" --label \"b/$f\" -- \"$r\" \"$m\"
  status=$?
  if [ \"$status\" -eq 0 ]; then
    printf '# %s: no textual difference (empty file or metadata-only change)\\n' \"$f\"
  elif [ \"$status\" -gt 1 ]; then
    printf '# %s: diff failed\\n' \"$f\"
  fi
done | head -c \"$limit\"
"
  "Shell script that diffs each path read from stdin, one per line.
Its two arguments are the per-file and total size limits.  Directories
and non-regular files are skipped; symlinks are described without
following them.")

(defun sandbox-tools--diff-paths (entries)
  "Relative paths in parsed ENTRIES, minus excluded paths."
  (seq-remove #'sandbox-tools--excluded-p
              (mapcar #'sandbox-tools--entry-path entries)))

(defun sandbox-tools--insert-diff (root entries)
  "Insert a size-limited unified diff of the files in ENTRIES at point."
  (let ((paths (sandbox-tools--diff-paths entries)))
    (when paths
      ;; Pass PATHS on stdin: a few thousand paths would exceed ARG_MAX.
      (let ((list-file (make-temp-file "sandbox-tools-diff")))
        (unwind-protect
            (progn
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file list-file
                  (insert (string-join paths "\n") "\n")))
              (let ((status (sandbox-tools--review
                             root
                             (list "sh" "-c" sandbox-tools--diff-script "sh"
                                   (number-to-string
                                    sandbox-tools--diff-max-file-size)
                                   (number-to-string
                                    sandbox-tools--diff-max-output))
                             list-file)))
                (unless (sandbox-tools--exit-ok-p status)
                  (insert (format "\n# diff command failed (%s)\n"
                                  (sandbox-tools--status-desc status))))))
          (delete-file list-file)))
      (when (>= (buffer-size) sandbox-tools--diff-max-output)
        (insert "\n# ... diff truncated\n")))))

(defvar-keymap sandbox-tools-diff-mode-map
  :doc "Extra bindings in *sandbox diff*, on top of `diff-mode'."
  "q" #'quit-window)

(defun sandbox-tools--diff (root summary)
  "Fill the *sandbox diff* buffer for ROOT from SUMMARY.
SUMMARY may be parsed entries or rsync summary lines.  Return non-nil
if there are changes."
  (let* ((entries (sandbox-tools--as-entries summary))
         (lines (mapcar #'sandbox-tools--entry-line entries)))
    (with-current-buffer (get-buffer-create "*sandbox diff*")
      ;; The buffer can outlive the project it was created in; call-process
      ;; needs a valid working directory.
      (setq default-directory (file-name-as-directory root))
      (let ((inhibit-read-only t)
            changed)
        (remove-overlays)
        (erase-buffer)
        (sandbox-tools--insert-diff root entries)
        (setq changed (and lines t))
        (goto-char (point-min))
        ;; diff-mode ignores lines starting with "#".
        (when lines
          (insert "# staged changes (rsync preview)\n"
                  (mapconcat (lambda (line) (concat "#   " line)) lines "\n")
                  "\n\n"))
        (unless changed
          (insert "No sandbox changes.\n"))
        (diff-mode)
        (when (> (buffer-size) sandbox-tools--diff-font-lock-size)
          (setq-local diff-refine nil
                      diff-font-lock-syntax nil)
          (font-lock-mode -1))
        (use-local-map (make-composed-keymap sandbox-tools-diff-mode-map
                                             (current-local-map)))
        (setq header-line-format
              (substitute-command-keys
               (if lines
                   (format "%d change%s  \\[quit-window] quit"
                           (length lines)
                           (if (= (length lines) 1) "" "s"))
                 "No changes  \\[quit-window] quit")))
        (setq buffer-read-only t)
        (goto-char (point-min))
        changed))))

;;;###autoload
(defun sandbox-tools-diff ()
  "Show what the sandbox changed.  Return non-nil if anything changed."
  (interactive)
  (sandbox-tools--check-programs "bwrap" "rsync")
  (let ((root (sandbox-tools-root)))
    (prog1 (sandbox-tools--diff root (sandbox-tools--summary-entries root))
      (pop-to-buffer "*sandbox diff*"))))

;;;; Apply

(cl-defstruct (sandbox-tools-item (:constructor sandbox-tools-item--make))
  "One change that can be applied."
  path       ; relative path, ending in "/" for directories
  kind       ; `change' or `delete'
  hidden     ; non-nil for paths like .git/...
  selected)  ; non-nil if the user chose to apply it

(defun sandbox-tools--build-plan (summary &optional root)
  "Turn SUMMARY, parsed entries or rsync -i lines, into `sandbox-tools-item's.
Changed directories are included so their modes and timestamps can be
applied.  Hidden paths and, if ROOT is given, unsafe symlinks start
out unselected."
  (let (items)
    (dolist (entry (sandbox-tools--as-entries summary))
      (let* ((path (sandbox-tools--entry-path entry))
             (hidden (or (sandbox-tools--entry-hidden entry)
                         (and root
                              (sandbox-tools--unsafe-symlink-target root path)
                              t))))
        (push (sandbox-tools-item--make :path path
                                        :kind (sandbox-tools--entry-kind entry)
                                        :hidden hidden :selected (not hidden))
              items)))
    (nreverse items)))

(defun sandbox-tools--selected-paths (items kind)
  "Paths of the selected ITEMS of type KIND."
  (cl-loop for item in items
           when (and (sandbox-tools-item-selected item)
                     (eq (sandbox-tools-item-kind item) kind))
           collect (sandbox-tools-item-path item)))

(defun sandbox-tools--safe-host-path-p (root path)
  "Non-nil if relative PATH resolves inside ROOT on the host."
  (let* ((root (file-name-as-directory (file-truename root)))
         (abs (expand-file-name path root)))
    (string-prefix-p root
                     (file-name-as-directory (file-truename abs)))))

(defun sandbox-tools--copy-directory-metadata (root path)
  "Copy mode and timestamp of directory PATH under ROOT from the overlay.
PATH must end in a slash and the directory must already exist in ROOT."
  (let* ((rel (directory-file-name path))
         (src (expand-file-name rel (sandbox-tools--path root "upper")))
         (dst (expand-file-name rel root)))
    (unless (sandbox-tools--safe-host-path-p root rel)
      (error "Refusing to update directory %s: resolves outside the project"
             path))
    (when (file-directory-p src)
      (set-file-modes dst (file-modes src))
      (set-file-times dst (file-attribute-modification-time
                           (file-attributes src))))))

(defun sandbox-tools--copy-directory (root path)
  "Create directory PATH under ROOT from the overlay, copying metadata.
PATH must end in a slash."
  (let* ((rel (directory-file-name path))
         (dst (expand-file-name rel root)))
    (unless (sandbox-tools--safe-host-path-p root rel)
      (error "Refusing to create directory %s: resolves outside the project"
             path))
    ;; A directory item means the host should have a real directory here,
    ;; replacing an existing file or symlink if necessary.
    (when (or (file-symlink-p dst)
              (and (file-exists-p dst) (not (file-directory-p dst))))
      (delete-file dst))
    (unless (file-directory-p dst)
      (make-directory dst t))
    (sandbox-tools--copy-directory-metadata root path)))

(defun sandbox-tools--directory-op (root dirs fn label)
  "Apply FN to each of DIRS under ROOT, parents first.
LABEL describes the operation in error messages.  Return (STATUS . OUTPUT)
like `sandbox-tools--copy-files'."
  (let ((status 0)
        output)
    (dolist (dir (sort (copy-sequence dirs)
                       (lambda (a b) (< (length a) (length b)))))
      (condition-case err
          (progn
            (funcall fn root dir)
            (push (concat "cd+++++++++ " dir "\n") output))
        (error
         (setq status 1)
         (push (format "Failed to %s %s: %s\n"
                       label dir (error-message-string err))
               output))))
    (cons status (apply #'concat (nreverse output)))))

(defun sandbox-tools--copy-directories (root dirs)
  "Create selected DIRS under ROOT, parents first.
Return (STATUS . OUTPUT) like `sandbox-tools--copy-files'."
  (sandbox-tools--directory-op root dirs #'sandbox-tools--copy-directory
                               "create directory"))

(defun sandbox-tools--update-directory-metadata (root dirs)
  "Copy metadata of selected DIRS under ROOT, parents first.
The directories must already exist.  Return (STATUS . OUTPUT) like
`sandbox-tools--copy-files'."
  (sandbox-tools--directory-op root dirs
                               #'sandbox-tools--copy-directory-metadata
                               "update directory"))

(defun sandbox-tools--copy-files (root files)
  "Copy FILES, relative paths, from ROOT's overlay upper dir to ROOT.
Directories are created separately, without recursing into them.
Return (STATUS . OUTPUT)."
  (let* ((dirs (seq-filter (lambda (file) (string-suffix-p "/" file)) files))
         (files (seq-remove (lambda (file) (string-suffix-p "/" file)) files))
         (dir-result (sandbox-tools--copy-directories root dirs)))
    (if (or (not (sandbox-tools--result-ok-p dir-result))
            (null files))
        dir-result
      (let ((list-file (make-temp-file "sandbox-tools-files")))
        (unwind-protect
            (let ((file-result
                   (progn
                     (with-temp-file list-file
                       (set-buffer-multibyte nil)
                       (dolist (file files) (insert file "\0")))
                     (let ((default-directory (file-name-as-directory root)))
                       (sandbox-tools--capture
                         (call-process "rsync" nil t nil
                                       "-aHi" "--no-r" "--no-implied-dirs"
                                       "--safe-links" "--from0"
                                       (concat "--files-from=" list-file)
                                       (file-name-as-directory
                                        (sandbox-tools--dir root "upper"))
                                       (file-name-as-directory root)))))))
              ;; Writing files updates their parent directories' mtimes, so
              ;; restore the selected directory metadata afterwards.
              (if (sandbox-tools--result-ok-p file-result)
                  (let ((metadata-result
                         (sandbox-tools--update-directory-metadata root dirs)))
                    (if (sandbox-tools--result-ok-p metadata-result)
                        file-result
                      metadata-result))
                file-result))
          (delete-file list-file))))))

(defun sandbox-tools--delete-files (root files)
  "Delete selected FILES under ROOT without recursively deleting directories.
Process children before parents.  Return directories retained because
they are nonempty.  Symlinks are deleted without following them."
  (let (retained)
    (dolist (file (sort (copy-sequence files)
                        (lambda (a b) (> (length a) (length b)))))
      ;; Remove trailing slashes so directory symlinks are not followed.
      (let ((abs (directory-file-name (expand-file-name file root))))
        (cond
         ((file-symlink-p abs) (delete-file abs))
         ((file-directory-p abs)
          (if (directory-empty-p abs)
              (delete-directory abs)    ; Deliberately non-recursive.
            (push file retained)))
         ((file-exists-p abs) (delete-file abs)))))
    (nreverse retained)))

(defun sandbox-tools--modified-buffers-visiting (root files)
  "Modified buffers visiting selected FILES or their directory descendants."
  (let (exact dirs)
    (dolist (file files)
      (let* ((abs (directory-file-name (expand-file-name file root)))
             (true (file-truename abs)))
        (push true exact)
        (when (and (not (file-symlink-p abs)) (file-directory-p abs))
          (push (file-name-as-directory true) dirs))))
    (seq-filter
     (lambda (buf)
       (let ((name (file-truename (buffer-file-name buf))))
         (or (member name exact)
             (seq-some (lambda (dir) (string-prefix-p dir name)) dirs))))
     (sandbox-tools--project-buffers root t))))

(defun sandbox-tools--confirm-deletions (deletions)
  "Ask whether to delete DELETIONS on the host."
  (yes-or-no-p (format "Delete %d selected host file(s) (%s%s)? "
                       (length deletions)
                       (string-join (seq-take deletions 5) ", ")
                       (if (> (length deletions) 5) ", …" ""))))

(defun sandbox-tools--stale-p (root summary)
  "Non-nil if the sandbox changes of ROOT differ from SUMMARY."
  (not (equal (sandbox-tools--as-entries summary)
              (sandbox-tools--summary-entries root))))

(defun sandbox-tools--apply-plan (root summary items)
  "Apply selected ITEMS of ROOT, whose plan was built from SUMMARY.
Preserve nonempty directories and retain the overlay unless every item
was selected and all selected deletions completed."
  (sandbox-tools--check-idle root)
  (let* ((changes   (sandbox-tools--selected-paths items 'change))
         (deletions (sandbox-tools--selected-paths items 'delete))
         (unsafe    (cl-loop for path in changes
                             for target = (sandbox-tools--unsafe-symlink-target
                                           root path)
                             when target
                             collect (format "%s -> %s" path target)))
         ;; Directory items only change metadata; they do not overwrite
         ;; the contents of a modified buffer.
         (conflicts (sandbox-tools--modified-buffers-visiting
                     root (seq-remove (lambda (path)
                                        (string-suffix-p "/" path))
                                      (append changes deletions)))))
    (when unsafe
      (user-error
       "Refusing to apply symlink(s) that point outside the project: %s"
       (mapconcat #'identity unsafe ", ")))
    (when conflicts
      (user-error
       "Refusing to apply: modified buffers visit selected files or directories: %s"
       (mapconcat #'buffer-name conflicts ", ")))
    (when (and deletions (not (sandbox-tools--confirm-deletions deletions)))
      (user-error "Aborted; overlay retained"))
    ;; Confirmation can wait for input; check again afterwards.
    (sandbox-tools--check-idle root)
    (when (sandbox-tools--stale-p root summary)
      (user-error "Sandbox changed since the review; run apply again"))
    (let ((retained (sandbox-tools--delete-files root deletions)))
      (when changes
        (sandbox-tools--step "Apply"
                             (sandbox-tools--copy-files root changes)))
      (sandbox-tools--revert-project-buffers root)
      (cond
       (retained
        (message "Applied selected changes; retained %d nonempty director%s; overlay retained"
                 (length retained) (if (= (length retained) 1) "y" "ies")))
       ((cl-every #'sandbox-tools-item-selected items)
        (sandbox-tools--discard root)
        (message "Applied all sandbox changes to %s" root))
       (t
        (message "Applied %d change(s) to %s; overlay retained"
                 (+ (length changes) (length deletions)) root))))))

;;;###autoload
(defun sandbox-tools-apply ()
  "Choose sandbox changes and copy them to the real project.
Refuses if a modified buffer visits a selected file.  If every change
is applied the overlay is discarded; otherwise it is kept."
  (interactive)
  (sandbox-tools--check-programs "bwrap" "rsync")
  (let ((root (sandbox-tools-root)))
    (let ((summary (sandbox-tools--summary-entries root)))
      (unless (sandbox-tools--diff root summary)
        (user-error "No sandbox changes to apply"))
      (pop-to-buffer "*sandbox diff*")
      (let ((items (sandbox-tools--build-plan summary root)))
        (unless items
          (sandbox-tools--discard root)
          (user-error "Nothing to apply"))
        (sandbox-tools--select root summary items)))))

;;;; Selection buffer

(defvar-local sandbox-tools--sel-items nil "Items shown in *sandbox apply*.")
(defvar-local sandbox-tools--sel-root nil "Project root for *sandbox apply*.")
(defvar-local sandbox-tools--sel-summary nil "Summary for *sandbox apply*.")

(defconst sandbox-tools-select-keys
  '(("SPC"     sandbox-tools-select-toggle  "toggle")
    ("a"       sandbox-tools-select-all     "all")
    ("N"       sandbox-tools-select-none    "none")
    ("C-c C-c" sandbox-tools-select-confirm "apply")
    ("q"       sandbox-tools-select-abort   "abort"))
  "Keys of *sandbox apply* as (KEY COMMAND HINT).")

(defvar sandbox-tools-select-mode-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist (`(,key ,command ,_) sandbox-tools-select-keys)
      (keymap-set map key command))
    map)
  "Keymap for `sandbox-tools-select-mode'.")

(defun sandbox-tools--sel-hints ()
  "Return a header-line string describing the selection keys."
  (mapconcat (pcase-lambda (`(,key ,_ ,hint))
               (concat (propertize key 'face 'help-key-binding) " " hint))
             sandbox-tools-select-keys "  "))

(define-derived-mode sandbox-tools-select-mode tabulated-list-mode "SandboxSelect"
  "Choose which sandbox changes to apply."
  (setq tabulated-list-format [("" 3 nil) ("Kind" 8 nil) ("Path" 0 nil)]
        tabulated-list-padding 1)
  (add-hook 'tabulated-list-revert-hook #'sandbox-tools--sel-refresh nil t)
  (tabulated-list-init-header)
  (setq header-line-format
        (append header-line-format (list "   " (sandbox-tools--sel-hints)))))

(defun sandbox-tools--sel-item-row (item)
  "Table row for ITEM.  Its id is ITEM itself."
  (list item
        (vector (if (sandbox-tools-item-selected item) "[x]" "[ ]")
                (symbol-name (sandbox-tools-item-kind item))
                (sandbox-tools-item-path item))))

(defun sandbox-tools--sel-refresh ()
  "Redraw *sandbox apply*."
  (setq tabulated-list-entries
        (mapcar #'sandbox-tools--sel-item-row sandbox-tools--sel-items))
  (tabulated-list-print t))

(defun sandbox-tools--sel-set (items value)
  "Set the `selected' flag of ITEMS to VALUE and redraw."
  (dolist (item items)
    (setf (sandbox-tools-item-selected item) value))
  (sandbox-tools--sel-refresh))

(defun sandbox-tools-select-toggle ()
  "Toggle the item at point, or every item in the active region."
  (interactive)
  (if (use-region-p)
      (sandbox-tools--sel-region-update #'not)
    (let ((id (tabulated-list-get-id)))
      (unless (sandbox-tools-item-p id)
        (user-error "Not on a change row"))
      (sandbox-tools--sel-set (list id) (not (sandbox-tools-item-selected id))))))

(defun sandbox-tools-select-all ()
  "Select every item."
  (interactive)
  (sandbox-tools--sel-set sandbox-tools--sel-items t))

(defun sandbox-tools-select-none ()
  "Deselect every item."
  (interactive)
  (sandbox-tools--sel-set sandbox-tools--sel-items nil))

(defun sandbox-tools--sel-region-items ()
  "Return items on rows intersecting the active region."
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((end (region-end))
        items)
    (save-excursion
      (goto-char (region-beginning))
      (beginning-of-line)
      (while (< (point) end)
        (let ((id (tabulated-list-get-id)))
          (when (sandbox-tools-item-p id)
            (push id items)))
        (forward-line 1)))
    (nreverse items)))

(defun sandbox-tools--sel-region-update (update)
  "Apply UPDATE to selected items on the active region's rows."
  (let ((items (sandbox-tools--sel-region-items)))
    (unless items
      (user-error "No change rows in region"))
    (dolist (item items)
      (setf (sandbox-tools-item-selected item)
            (funcall update (sandbox-tools-item-selected item))))
    (deactivate-mark)
    (sandbox-tools--sel-refresh)))

(defun sandbox-tools-select-confirm ()
  "Apply the selected items."
  (interactive)
  (let ((root sandbox-tools--sel-root)
        (summary sandbox-tools--sel-summary)
        (items sandbox-tools--sel-items))
    (unless (seq-some #'sandbox-tools-item-selected items)
      (user-error "Nothing selected"))
    (quit-window t)
    (sandbox-tools--apply-plan root summary items)))

(defun sandbox-tools-select-abort ()
  "Close the selection without applying anything."
  (interactive)
  (quit-window t)
  (message "Aborted; overlay retained"))

(defun sandbox-tools--select (root summary items)
  "Let the user choose which ITEMS from SUMMARY to apply to ROOT."
  (pop-to-buffer (get-buffer-create "*sandbox apply*"))
  (sandbox-tools-select-mode)
  (setq default-directory (file-name-as-directory root)
        sandbox-tools--sel-root root
        sandbox-tools--sel-summary summary
        sandbox-tools--sel-items items)
  (sandbox-tools--sel-refresh))

;;;; Reset, status, command

(defun sandbox-tools--delete-tree (dir)
  "Delete DIR recursively, even the unreadable dirs overlayfs creates."
  (when (file-exists-p dir)
    (call-process "chmod" nil nil nil "-R" "u+rwX" "--" dir)
    (delete-directory dir t)))

(defun sandbox-tools--discard (root &optional remove-runtime)
  "Discard workspace changes for ROOT.
If REMOVE-RUNTIME is non-nil, also remove the sandbox's HOME and /tmp.
Remove the project's scratch directory if it becomes empty."
  (sandbox-tools--check-idle root)
  (let ((default-directory (file-name-as-directory root)))
    (dolist (sub (append '("upper" "work")
                        (when remove-runtime '("tmp" "home"))))
      (sandbox-tools--delete-tree (sandbox-tools--path root sub)))
    (let ((path (sandbox-tools--path root "")))
      (when (and (file-directory-p path)
                 (directory-empty-p path))
        (ignore-errors (sandbox-tools--delete-tree path))))))

;;;###autoload
(defun sandbox-tools-reset ()
  "Discard workspace changes for the current project.
Ask separately whether to remove the sandbox's HOME and /tmp, which
can contain installed software, caches and command output."
  (interactive)
  (let ((root (sandbox-tools-root)))
    (sandbox-tools--check-idle root)
    (when (yes-or-no-p "Discard all sandbox workspace changes? ")
      (let ((remove-runtime
             (yes-or-no-p
              "Also remove sandbox HOME and /tmp (installed software, caches, output)? ")))
        (sandbox-tools--discard root remove-runtime)
        (sandbox-tools--revert-project-buffers root)
        (message "Discarded sandbox workspace changes; HOME and /tmp %s"
                 (if remove-runtime "removed" "preserved"))))))

;;;###autoload
(defun sandbox-tools-status ()
  "Say whether the current project has sandbox changes or a running command."
  (interactive)
  (let* ((root (sandbox-tools-root))
         (upper (sandbox-tools--path root "upper"))
         (changed (and (file-directory-p upper) (not (directory-empty-p upper)))))
    (message "Sandbox %s: %s%s"
             (abbreviate-file-name root)
             (if changed "staged data present" "empty")
             (if (or (gethash root sandbox-tools--running)
                     (gethash root sandbox-tools--queue))
                 ", command running" ""))))

;;;###autoload
(defun sandbox-tools-command (command &optional network)
  "Run shell COMMAND in the current project's sandbox and show its output.
With a prefix argument, enable the filtering network proxy."
  (interactive "sSandbox command: \nP")
  (sandbox-tools--run (lambda (result)
                        (sandbox-tools--display "*sandbox command*" result))
                      command (and network t)))

(defvar-keymap sandbox-tools-menu
  :doc "Keymap for sandbox-tools commands."
  "d" #'sandbox-tools-diff
  "a" #'sandbox-tools-apply
  "r" #'sandbox-tools-reset
  "!" #'sandbox-tools-command
  "w" #'sandbox-tools-edit-network-whitelist)

;;;###autoload
(defun sandbox-tools-menu ()
  "Show the sandbox-tools command menu.
The next key selects a command from `sandbox-tools-menu'."
  (interactive)
  (set-transient-map sandbox-tools-menu nil nil
                     "Sandbox: d diff, a apply, r reset, ! command, w whitelist"))

(provide 'sandbox-tools-review)
;;; sandbox-tools-review.el ends here
