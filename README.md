# sandbox-tools

Run commands (such as [gptel](https://github.com/karthink/gptel/) tool calls)
in a [bubblewrap](https://github.com/containers/bubblewrap) (`bwrap`) sandbox.
Changes are captured in an [overlay](https://en.wikipedia.org/wiki/OverlayFS)
and can be reviewed before they are written to the host.

## Requirements

- Emacs 29 or later
- `bubblewrap` 0.9 or later, with overlayfs support
- `rsync`
- `python3` for `edit_file` and filtered network access

Optional: [gptel](https://github.com/karthink/gptel/).

## Installation

Place this directory on `load-path` and load it:

```elisp
(add-to-list 'load-path "~/.emacs.d/lisp/sandbox-tools")
(require 'sandbox-tools)
```

When gptel is available, loading the package registers `run_command` and
`edit_file` under the `sandbox` category. Bind the command menu with:

```elisp
(keymap-global-set "C-c s" sandbox-tools-menu)
```

## Functionality

### Directories

The project root is found from the current `default-directory`: the nearest
parent with `.git`, otherwise the `project.el` root, otherwise
`default-directory` itself.

Each project gets a directory under `sandbox-tools-scratch-dir`
(default `~/.emacs.d/sandbox/`), named `<basename>-<hash>`:

- `upper/`: pending changes, mounted at `/workspace` in the sandbox
- `home/` and `tmp/`: sandbox `/home/sandbox` and `/tmp`
- `work/`: overlayfs scratch space

`sandbox-tools-reset` removes `upper/` and `work/`; it can also remove
`home/` and `tmp/`.

### Sandbox

Each command runs in a fresh bubblewrap sandbox:

- Isolated namespaces
- Minimal environment (see `sandbox-tools-preserve-env`)
- Minimal `/dev` and `/proc`
- Read-only host paths from `sandbox-tools-ro-binds`
- No host network access by default

Writable host caches can be mounted with `sandbox-tools-cache-binds`, as
`(HOST-SRC . SANDBOX-DST)` pairs. Such mounts bypass the overlay.

### Network

Network access is off by default. When enabled, the sandbox uses a host-side
filtering HTTP proxy over a Unix socket. Only hosts on the whitelist are
reachable; private, loopback, link-local and reserved addresses are always
blocked.

Whitelist entries come from `sandbox-tools-network-whitelist` and the
project's `.sandbox-whitelist` file:

```
# One entry per line
pypi.org
*.files.pythonhosted.org
gitlab.com:443
```

An entry without a port allows ports 80 and 443. `*.host` matches subdomains
at DNS label boundaries. Domains declared by `run_command` that are not
whitelisted are confirmed and appended to the project's `.sandbox-whitelist`
file. Other unlisted domains receive HTTP 403.

## gptel tools

- **`run_command`** runs a Bash command from `/workspace`. Each call starts a
  fresh shell; cwd and environment reset, `/tmp` persists. Output is capped;
  long output is stored in a temporary file and its head and tail are
  returned. Pass `network: true` for filtered network access, optionally with
  `domains: ["pypi.org", ...]`.
- **`edit_file`** replaces a literal block in an existing file. It tolerates
  whitespace and indentation differences, reports ambiguous matches, and
  returns a short success message. Requires `python3`.

## Reviewing changes

Bind `sandbox-tools-menu` to a key as shown above. The menu provides:

- `d` show diff
- `s` show status
- `a` apply selected changes
- `r` discard sandbox changes
- `!` run a command in the sandbox (prefix argument enables network)
- `k` cancel queued and running commands
- `w` edit the project network whitelist

`sandbox-tools-status` reports whether the sandbox has changes or a running
command. `sandbox-tools-cancel` cancels queued and running commands.

In `*sandbox diff*`, `q` quits. In `*sandbox apply*`, `SPC` toggles the
change at point or in the active region, `a` selects all, `N` selects none,
`C-c C-c` applies, and `q` aborts. Applying refuses to overwrite files with
modified buffers. Files under `.git` are ignored.

Changes are detected with `rsync`, so content edits, new or empty
directories, file modes and symlinks are all listed.  Safe relative
symlinks can be applied; absolute symlinks and symlinks that resolve
outside the project are shown but are refused on apply.

## Configuration

Options are in the `sandbox-tools` customization group. Common settings:

- `sandbox-tools-scratch-dir`
- `sandbox-tools-ro-binds`
- `sandbox-tools-cache-binds`
- `sandbox-tools-preserve-env`
- `sandbox-tools-path`
- `sandbox-tools-max-output`
- `sandbox-tools-timeout`
- `sandbox-tools-cancel-on-abort`
- `sandbox-tools-network-whitelist`
- `sandbox-tools-network-whitelist-file`
