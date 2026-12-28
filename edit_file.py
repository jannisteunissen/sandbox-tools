"""Backend for the `edit_file' tool; runs inside the sandbox.

Usage: python3 edit_file.py PATH MODE    (MODE is "one" or "all")
Stdin: "NOLD NNEW\\n" followed by OLD and NEW, NOLD/NNEW being byte counts.
"""

import difflib
import os
import sys


def out(text):
    """Write TEXT as one UTF-8 line to stdout."""
    sys.stdout.buffer.write((text + "\n").encode("utf-8", "surrogateescape"))


def die(message):
    """Report MESSAGE and exit unsuccessfully."""
    out(message)
    sys.exit(1)


def decode(data):
    """Decode DATA, preserving bytes that are not valid UTF-8."""
    return data.decode("utf-8", "surrogateescape")


def read_request():
    """Return (PATH, MODE, OLD, NEW) from the command line and stdin."""
    path, mode = sys.argv[1], sys.argv[2]
    blob = sys.stdin.buffer.read()
    head, rest = blob.split(b"\n", 1)
    n_old, n_new = (int(field) for field in head.split())
    old = decode(rest[:n_old])
    new = decode(rest[n_old:n_old + n_new])
    return path, mode, old, new


def indent(line):
    """Return the leading whitespace of LINE."""
    return line[:len(line) - len(line.lstrip())]


def common_indent(lines):
    """Return the longest indentation shared by all non-blank LINES."""
    return os.path.commonprefix([indent(line) for line in lines if line.strip()])


def reindent(line, old_indent, new_indent):
    """Replace OLD_INDENT with NEW_INDENT, keeping relative indentation."""
    if not line.strip():
        return line
    prefix = os.path.commonprefix([indent(line), old_indent])
    return new_indent + line[len(prefix):]


def find_windows(lines, pattern, key):
    """Return start indices of non-overlapping PATTERN matches in LINES.
KEY maps each line to the text used for comparison."""
    pattern_keys = [key(line) for line in pattern]
    line_keys = [key(line) for line in lines]
    width = len(pattern)
    starts = []
    index = 0
    while index <= len(line_keys) - width:
        if line_keys[index:index + width] == pattern_keys:
            starts.append(index)
            index += width              # Skip past the match: no overlaps.
        else:
            index += 1
    return starts


def strip_trailing(line):
    """Comparison key that ignores trailing whitespace."""
    return line.rstrip()


def strip_indentation(line):
    """Comparison key that ignores all surrounding whitespace."""
    return line.strip()


def finish(path, source, result, count, how, crlf):
    """Write RESULT to PATH and report success."""
    if result == source:
        die("edit_file: nothing to do — `new' is identical to `old'.")
    with open(path, "w", encoding="utf-8", errors="surrogateescape",
              newline="") as handle:
        handle.write(result.replace("\n", "\r\n") if crlf else result)
    out("edit_file OK: %s, %d replacement(s) [%s]" % (path, count, how))
    sys.exit(0)


def main():
    path, mode, old, new = read_request()
    if not old:
        die("edit_file FAILED: `old' is empty; create the file with run_command.")
    if not os.path.isfile(path):
        die("edit_file FAILED: %s does not exist; create it with run_command." % path)
    with open(path, "r", encoding="utf-8", errors="surrogateescape",
              newline="") as handle:
        source = handle.read()

    # Work in LF internally.  A consistently-CRLF file is converted back on
    # write; a mixed-ending file is never normalised (the fuzzy passes still
    # match it, since rstrip()/strip() ignore a trailing \r).
    crlf = "\r\n" in source and source.count("\r\n") == source.count("\n")
    if crlf:
        source = source.replace("\r\n", "\n")
    old = old.replace("\r\n", "\n")
    new = new.replace("\r\n", "\n")
    source_lines = source.split("\n")

    # --- 1. Exact substring match --------------------------------------------
    count = source.count(old)
    if count and (count == 1 or mode == "all"):
        result = source.replace(old, new, -1 if mode == "all" else 1)
        finish(path, source, result, count, "exact", crlf)
    if count > 1:
        # Ambiguous: report where each (non-overlapping, like str.count) match is.
        match_lines = []
        index = source.find(old)
        while index >= 0:
            match_lines.append(source.count("\n", 0, index) + 1)
            index = source.find(old, index + len(old))
        die("edit_file FAILED: `old' matches %d times in %s (lines %s). Include more "
            "surrounding context so it is unique, or pass replace_all=true."
            % (count, path, ", ".join(map(str, match_lines))))

    # --- 2. Whitespace-tolerant, line-based fallbacks ------------------------
    # A trailing newline in `old' yields a final empty element; drop it (and the
    # one in `new') so the match does not demand an extra blank line.  An empty
    # `new' becomes no lines at all, so the matched lines are deleted outright.
    old_lines = old.split("\n")
    new_lines = new.split("\n") if new else []
    if len(old_lines) > 1 and old_lines[-1] == "":
        old_lines.pop()
        if new_lines and new_lines[-1] == "":
            new_lines.pop()

    for how, key in (("ignoring trailing whitespace", strip_trailing),
                     ("ignoring indentation", strip_indentation)):
        starts = find_windows(source_lines, old_lines, key)
        if len(starts) == 1 or (starts and mode == "all"):
            result_lines = list(source_lines)
            old_indent = common_indent(old_lines)
            for index in reversed(starts):  # Back to front keeps indices valid.
                new_indent = common_indent(source_lines[index:index + len(old_lines)])
                replacement = [reindent(line, old_indent, new_indent)
                               for line in new_lines]
                result_lines[index:index + len(old_lines)] = replacement
            finish(path, source, "\n".join(result_lines), len(starts),
                   "%s, at line %d" % (how, starts[0] + 1), crlf)
        if len(starts) > 1:
            die("edit_file FAILED: `old' matches %d places %s (lines %s); add more "
                "context or pass replace_all=true."
                % (len(starts), how, ", ".join(str(i + 1) for i in starts)))

    # --- 3. Not found: point the model at the most similar lines -------------
    probe = next((line for line in old_lines if line.strip()), "").strip()
    candidates = sorted(
        ((difflib.SequenceMatcher(None, line.strip(), probe).ratio(), i + 1, line)
         for i, line in enumerate(source_lines)),
        reverse=True)[:3]
    message = ["edit_file FAILED: `old' not found in %s (%d lines)."
               % (path, len(source_lines)),
               "Copy the text VERBATIM from the file (re-read it first); do not retype it."]
    hits = ["  %5d: %s" % (i, line.rstrip("\r")[:200])
            for ratio, i, line in candidates if ratio > 0.5]
    if hits:
        message.append("Closest lines to the first line of `old':")
        message += hits
    message.append("Re-read with: sed -n 'START,ENDp' %s" % path)
    die("\n".join(message))


if __name__ == "__main__":
    main()
