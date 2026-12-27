;;; sandbox-tools-tools.el --- gptel tools for sandbox-tools -*- lexical-binding: t; -*-

;; Author: Jannis Teunissen <jannis.teunissen@cwi.nl>
;; Assisted-by: Claude:opus-5.5
;; Assisted-by: OpenAI:gpt-6-luna

;;; Commentary:

;; Register the run_command and edit_file tools with gptel. Loading this
;; file registers the tools.

;;; Code:

(require 'gptel)
(require 'sandbox-tools)

;;;; Argument helpers

(defun sandbox-tools--true-p (value)
  "Non-nil if VALUE is JSON true."
  (memq value '(t :json-true)))

(defun sandbox-tools--string-arg (name value &optional allow-empty)
  "Return tool argument NAME's VALUE, checking that it is a string.
If ALLOW-EMPTY is non-nil, \"\" is accepted and nil or :null become \"\"."
  (cond ((and (stringp value) (or allow-empty (not (string-empty-p value))))
         value)
        ((and allow-empty (memq value '(nil :null)))
         "")
        (t (user-error "Invalid argument `%s': expected a %sstring, got %S"
                       name (if allow-empty "" "non-empty ") value))))

(defmacro sandbox-tools--with-cb (callback &rest body)
  "Run BODY, reporting any error or quit to CALLBACK.
An async gptel tool must always call its callback, or the request hangs."
  (declare (indent 1) (debug (form body)))
  (let ((cb (make-symbol "cb")))
    `(let ((,cb ,callback))
       (condition-case err
           (progn ,@body)
         (quit  (funcall ,cb "Cancelled by user."))
         (error (funcall ,cb (format "Tool error: %s"
                                     (error-message-string err))))))))

;;;; run_command

(defun sandbox-tools--domain-arg (domains)
  "Normalize the DOMAINS tool argument.
Return nil for an absent, JSON null or JSON false value, a list for an
array, and any other value unchanged so the caller can reject it."
  (cond ((memq domains '(nil :null :json-false)) nil)
        ((vectorp domains) (append domains nil))
        (t domains)))

(gptel-make-tool
 :name "run_command" :category "sandbox" :async t :include t :confirm nil
 :description "Run a bash command in the sandbox (cwd: /workspace).

- Use `edit_file' for targeted edits; use shell redirects for new files.
- cwd and env reset each call; /tmp persists.
- No network unless `network' is true or `domains' is given.
- With network, only whitelisted domains are reachable. Declare needed
  `domains' so they can be confirmed before the command runs.
- stderr is merged into stdout; long output is truncated (head+tail).
- Batch independent calls in one response; they run in order."
 :args '((:name "command" :type string
                :description "Bash command line.")
         (:name "network" :type boolean :optional t
                :description "true to enable filtered network access.")
         (:name "domains" :type array :items (:type string) :optional t
                :description "Hostnames (or host:port) the command needs, \
for example [\"pypi.org\"]. Implies network=true."))
 :function
 (lambda (cb command &optional network domains &rest _)
   (sandbox-tools--with-cb cb
     (let* ((command (sandbox-tools--string-arg "command" command))
            (domains (sandbox-tools--domain-arg domains))
            (network (cond ((null domains)
                            (and (sandbox-tools--true-p network) t))
                           ((and (listp domains)
                                 (seq-every-p #'stringp domains))
                            domains)
                           (t (user-error
                               "Invalid argument `domains': expected an array of strings, got %S"
                               domains)))))
       (sandbox-tools--run cb command network)))))

;;;; edit_file

(defun sandbox-tools--script-source (file)
  "Return the contents of FILE, found next to this library."
  (let ((path (and sandbox-tools--install-dir
                   (expand-file-name file sandbox-tools--install-dir))))
    (unless (and path (file-readable-p path))
      (error "sandbox-tools: missing helper script %s" file))
    (with-temp-buffer
      (insert-file-contents path)
      (buffer-string))))

(defun sandbox-tools--python-command (script &rest args)
  "Shell command running Python SCRIPT (source text) with ARGS."
  (format "command -v python3 >/dev/null 2>&1 || \
{ echo 'FAILED: python3 is not available in the sandbox'; exit 127; }
exec python3 -c %s %s"
          (shell-quote-argument script)
          (mapconcat #'shell-quote-argument args " ")))

(defconst sandbox-tools--edit-script
  (sandbox-tools--script-source "edit_file.py")
  "Source of edit_file.py, which runs inside the sandbox for `edit_file'.")

(defun sandbox-tools--edit-input (old new)
  "Standard input for edit_file.py: byte counts of OLD and NEW, then both."
  (let ((bytes (lambda (s) (length (encode-coding-string s 'utf-8-unix)))))
    (format "%d %d\n%s%s" (funcall bytes old) (funcall bytes new) old new)))

(gptel-make-tool
 :name "edit_file" :category "sandbox" :async t :include t :confirm nil
 :description "Replace a literal block in an existing file.

- `old' is copied verbatim from the file and must match uniquely.
- `new' is the replacement (\"\" deletes).
- Whitespace and indentation differences are tolerated.
- On failure nothing changes; the closest lines are returned for retry."
 :args '((:name "path" :type string
                :description "Path relative to project root.")
         (:name "old" :type string
                :description "Verbatim text to replace.")
         (:name "new" :type string
                :description "Replacement text; \"\" deletes.")
         (:name "replace_all" :type boolean :optional t
                :description "true to replace every occurrence."))
 :function
 (lambda (cb path old new &optional replace_all &rest _)
   (sandbox-tools--with-cb cb
     (let ((path (sandbox-tools--string-arg "path" path))
           (old  (sandbox-tools--string-arg "old" old))
           (new  (sandbox-tools--string-arg "new" new t))
           (mode (if (sandbox-tools--true-p replace_all) "all" "one")))
       (sandbox-tools--check-path path)
       (sandbox-tools--run
        cb
        (sandbox-tools--python-command sandbox-tools--edit-script path mode)
        nil
        (sandbox-tools--edit-input old new))))))

(provide 'sandbox-tools-tools)
;;; sandbox-tools-tools.el ends here
