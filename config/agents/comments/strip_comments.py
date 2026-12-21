#!/usr/bin/env -S uv run --script --quiet
# /// script
# requires-python = ">=3.11"
# dependencies = ["pygments", "tree-sitter-language-pack>=0.13,<1"]
# ///
"""Hide code comments from coding agents while keeping them on disk for humans.

  strip-comments show FILE                  print FILE as agents see it
  strip-comments edit FILE [--all]          stdin: OLD, a line ----8<----, NEW
  strip-comments mode [on|off|human] [DIR]  per-directory mode; human lasts 2h
  strip-comments run CMD                    run a shell command, output as agents see it
  strip-comments hook claude|codex|agy|pi|cmd|copilot  agent hook, JSON on stdin
  strip-comments install|uninstall [TARGET...]  set up agents: claude codex agy cmd pi omp copilot
  strip-comments status                     what is installed, and the mode here

Agents see comments and docstrings as blank lines (line numbers unchanged),
in file reads and in shell output that quotes file lines. Text they write
against that view is mapped back onto the real file, hidden comments stay
put, and comments they add are dropped. In human mode, or with
AGENT_KEEP_COMMENTS=1, nothing is hidden or dropped. Files on disk keep their
comments, so compilers, linters and editors are unaffected.
"""

import collections
import contextlib
import difflib
import functools
import glob
import hashlib
import itertools
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
import select
import threading
import traceback
import time


@functools.cache
def ts_parser_factory():
    """tree-sitter's get_parser, or None under a python3 without the uv environment."""
    try:
        from tree_sitter_language_pack import get_parser
    except ImportError:
        return None
    return get_parser


PROSE = {"markdown", "rst", "org", "text"}
# Comments that tools act on are code, not prose.
DIRECTIVE = re.compile(
    r"noqa|type:\s*ignore|pyright:|mypy:|pylint:|ruff:|fmt:\s*(on|off|skip)|isort:|pragma|"
    r"eslint|prettier-ignore|@ts-|nolint|NOLINT|clang-format|^//go:|^// \+build|"
    r"coding[:=]|SPDX|shellcheck|yaml-language-server|!TEX"
)
MAX_BYTES = 2_000_000
MAX_SCRUB_FILES = 1000
CUT = "----8<----"
CLI = "strip-comments"
HUMAN_SECS = 2 * 3600
BIN = os.path.abspath(__file__)
STATE = os.path.join(
    os.environ.get("XDG_STATE_HOME") or os.path.expanduser("~/.local/state"),
    "strip-comments.json",
)
SNAPS = os.path.join(os.path.dirname(STATE), "strip-comments-snapshots")
NOTE = (
    "Comments in this file are hidden from you on purpose, as blank lines. Don't try to recover "
    "them (cat -A, od, xxd and the like); if asked about comments, say they are hidden and that "
    "the user can run /sync-comments. Edits keep them on disk, so leave those blank lines in "
    "place, and don't add comments. If Edit says the string was not found, it spans hidden "
    f"comments: make the same edit with\n{CLI} edit FILE <<'EOF'\n<old text as Read showed it>\n"
    f"{CUT}\n<new text>\nEOF\n(add --all to replace every match)"
)


# --- modes -----------------------------------------------------------------


def load_modes():
    try:
        with open(STATE) as f:
            return json.load(f)
    except (OSError, ValueError):
        return {}


def mode_for(path):
    """on, off or human for a file, from the closest configured parent directory."""
    if os.environ.get("AGENT_KEEP_COMMENTS") == "1":
        return "off"
    path = os.path.realpath(path)
    best, mode = "", "on"
    for d, m in load_modes().items():
        if (path == d or path.startswith(d.rstrip("/") + "/")) and len(d) > len(best):
            if m["mode"] != "human" or m.get("until", 0) > time.time():
                best, mode = d, m["mode"]
    return mode


def set_mode(mode, d):
    modes = load_modes()
    d = os.path.realpath(d)
    modes.pop(d, None)
    # on is the default, so it is stored only to override a parent directory.
    if mode != "on" or any(p != d and d.startswith(p.rstrip("/") + "/") for p in modes):
        modes[d] = {
            "mode": mode,
            **({"until": time.time() + HUMAN_SECS} if mode == "human" else {}),
        }
    write_atomic(STATE, json.dumps(modes, indent=1))


# --- files -----------------------------------------------------------------


def load(path):
    """(text with \\n line ends, crlf) or None."""
    try:
        if not os.path.isfile(path) or os.path.getsize(path) > MAX_BYTES:
            return None
        with open(path, encoding="utf-8", newline="") as f:
            text = f.read()
    except (OSError, UnicodeDecodeError):
        return None
    crlf = "\r\n" in text
    text = text.replace("\r\n", "\n")
    # shortcut: lone \r line ends (classic Mac) are skipped, Pygments' offsets drift on them.
    return None if "\r" in text else (text, crlf)


def save(path, text, crlf=False):
    write_atomic(path, text.replace("\n", "\r\n") if crlf else text)


def write_atomic(path, text):
    """Replace a file's content all at once: a crash leaves the old file or the new, never half.

    Writes go to the symlink's target, so links stay links, and keep the
    file's permissions.
    """
    real = os.path.realpath(os.path.expanduser(path))
    os.makedirs(os.path.dirname(real), exist_ok=True)
    tmp = f"{real}.strip-comments-{os.getpid()}.tmp"
    try:
        with open(tmp, "w", encoding="utf-8", newline="") as f:
            f.write(text)
            f.flush()
            os.fsync(f.fileno())
        if os.path.exists(real):
            shutil.copymode(real, tmp)
        os.replace(tmp, real)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)


# --- comments --------------------------------------------------------------


def is_comment(tok, val):
    from pygments.token import Comment, String  # lazy: most hook calls never lex

    if tok in String.Doc:
        return True
    if (
        tok not in Comment
        or tok in Comment.Preproc
        or tok in Comment.PreprocFile
        or tok in Comment.Hashbang
    ):
        return False
    return not DIRECTIVE.search(val)


def ts_spans(aliases, text):
    """Comment spans from a tree-sitter syntax tree, None without a grammar, False if text does not parse."""
    get_parser = ts_parser_factory()
    for name in aliases if get_parser else ():
        try:
            parser = get_parser(name)
        except Exception:
            continue
        data = text.encode()
        tree = parser.parse(data)
        if tree.root_node.has_error:
            return False
        if len(data) == len(text):
            char = int
        else:
            offsets = [i for i, ch in enumerate(text) for _ in ch.encode()] + [
                len(text)
            ]
            char = offsets.__getitem__
        spans, stack = [], [tree.root_node]
        while stack:
            n = stack.pop()
            doc = (
                name == "python"
                and n.type in ("string", "expression_statement")
                and is_docstring(n)
            )
            if "comment" in n.type or doc:
                a, b = char(n.start_byte), char(n.end_byte)
                val = text[a:b]
                if (
                    val.strip()
                    and not (a == 0 and val.startswith("#!"))
                    and not DIRECTIVE.search(val)
                ):
                    spans.append((a, b, val.strip()))
                continue
            stack.extend(n.children)
        return sorted(spans)
    return None


def is_docstring(n):
    """A string statement first in a module, class or function body.

    Grammar versions differ on wrapping it in an expression_statement.
    """
    if n.type == "expression_statement" and (
        n.named_child_count != 1 or n.named_children[0].type != "string"
    ):
        return False
    parent = n.parent
    if parent is None or parent.type not in ("module", "block"):
        return False
    if parent.type == "block" and (
        parent.parent is None
        or parent.parent.type not in ("function_definition", "class_definition")
    ):
        return False
    first = next((c for c in parent.named_children if c.type != "comment"), None)
    return first is not None and first.id == n.id


@functools.lru_cache(maxsize=64)
def comment_spans(path, text):
    """[(start, end, text)] of each comment in text, or None if the file is not handled.

    Comments come from a tree-sitter syntax tree, or from the Pygments lexer
    when the language has no grammar. A file its grammar rejects is not
    guessed at: None. Results are cached, so do not change the list.
    """
    lexer = lexer_for(path, text)
    if not lexer:
        return None
    spans = ts_spans(lexer.aliases, text)
    if spans is False:
        return None
    return lexer_spans(lexer, text) if spans is None else spans


def lexer_for(path, text):
    from pygments.lexers import get_lexer_for_filename
    from pygments.util import ClassNotFound

    try:
        lexer = get_lexer_for_filename(path, text)
    except ClassNotFound:
        return None
    return None if PROSE & set(lexer.aliases) else lexer


def lexer_spans(lexer, text):
    spans, pos = [], 0
    for i, tok, val in lexer.get_tokens_unprocessed(text):
        if i != pos:
            return None
        pos = i + len(val)
        if is_comment(tok, val) and val.strip():
            spans.append((i, pos, val.strip()))
    return spans if pos == len(text) else None


def old_spans(path, text):
    """comment_spans, but with the lexer's guess for a file its grammar rejects, so a broken file keeps its comments."""
    spans = comment_spans(path, text)
    if spans is None and (lexer := lexer_for(path, text)):
        spans = lexer_spans(lexer, text)
    return spans or []


def remove(text, spans, drop_lines, lo=0, hi=None):
    """Text without spans, and cmap: cmap[i] is the offset in text of out[i].

    Whitespace before a removed comment goes, unless it is indentation. A
    line left blank is kept empty (drop_lines False) or deleted. Only chars in
    [lo, hi) change.
    """
    hi = len(text) if hi is None else hi
    gone = bytearray(len(text))
    for a, b, _ in spans:
        k = a
        while k > lo and text[k - 1] in " \t":
            k -= 1
        if k > 0 and text[k - 1] != "\n":
            a = k
        gone[a:b] = b"\1" * (b - a)
    out, cmap, start = [], [], 0
    for line in text.splitlines(keepends=True):
        end = start + len(line)
        bend = end - 1 if line.endswith("\n") else end
        kept = [k for k in range(start, bend) if not gone[k]]
        if len(kept) != bend - start:
            while kept and text[kept[-1]] in " \t" and lo <= kept[-1] < hi:
                kept.pop()
            if drop_lines and not kept and lo <= start and end <= hi:
                bend = end
        kept += range(bend, end)
        out.append("".join(text[k] for k in kept))
        cmap += kept
        start = end
    return "".join(out), cmap


def strip(path, text):
    """(stripped, cmap, comment texts) with comments blanked, or None if there are none."""
    spans = comment_spans(path, text)
    if not spans:
        return None
    out, cmap = remove(text, spans, drop_lines=False)
    return out, cmap, {c for _, _, c in spans}


def drop_new_comments(path, before, after, lo, hi, typed=None):
    """after without comments in [lo, hi) that before did not already have, and the new hi.

    With typed, only comments whose text appears in it go: a shell command
    drops the comments the agent typed into it, not ones it restored from
    git, a copy or a download. Those of up to 3 chars, like a bare //, stay:
    they turn up in any command (https://) by chance.
    """
    spans = comment_spans(path, after)
    if not spans:
        return after, hi
    old = {c for _, _, c in old_spans(path, before)}
    # A comment running past hi (the agent's trailing comment glued to a human one) is cut at hi.
    # One that contains an old comment (the agent extended one it had seen) is cut back to it.
    new = []
    for a, b, c in spans:
        if (
            lo <= a < hi
            and c not in old
            and (typed is None or len(c) > 3 and c in typed)
        ):
            kept = max((o for o in old if len(o) > 3 and o in c), key=len, default="")
            if kept:
                at = a + c.index(kept)
                extra = [(a, a + len(c[: at - a].rstrip())), (at + len(kept), b)]
                new += [(s, min(e, hi), c) for s, e in extra if s < min(e, hi)]
            else:
                new.append((a, min(b, hi), c))
    if not new:
        return after, hi
    out, _ = remove(after, new, drop_lines=True, lo=lo, hi=hi)
    return out, hi - (len(after) - len(out))


def region(text, stripped, cmap, s, e):
    """The span of text that stripped[s:e] stands for.

    When s starts a line of the view, the span starts at the start of the
    real line, so hidden text at the start of that line (a docstring opening
    the file, a leading comment) belongs to the span instead of being lost
    in front of it.
    """
    a = cmap[s]
    if s == 0 or stripped[s - 1] == "\n":
        a = text.rfind("\n", 0, a) + 1 if s else 0
    return a, cmap[e - 1] + 1


def splice(text, stripped, cmap, s, e, new):
    """text with the span behind stripped[s:e] replaced, as if the model's new text had replaced it."""
    a, b = region(text, stripped, cmap, s, e)
    return text[:a] + merge(text, stripped, cmap, s, e, new) + text[b:]


def merge(text, stripped, cmap, s, e, new):
    """Real text to put in place of text[cmap[s]:cmap[e-1]+1] when the model wrote new for stripped[s:e].

    Unchanged lines come back with their comments. Hidden comment lines stay
    unless the code around them was deleted. A changed line keeps the
    comments next to the parts of it that did not change: leading, trailing
    and mid-line ones.
    """
    old_lines = stripped[s:e].splitlines(keepends=True)
    a, _ = region(text, stripped, cmap, s, e)
    spans, pos = [], s
    for ln in old_lines:
        start = pos
        pos += len(ln)
        b = cmap[pos - 1] + 1
        spans.append((a, b, start))
        a = b

    def real(i):
        return text[spans[i][0] : spans[i][1]]

    def hidden(i):
        return not old_lines[i].strip() and real(i).strip()

    def merge_line(i, nl):
        """The model's version of line i, with the real text back wherever it kept the old one."""
        a, b, ls = spans[i]
        old, new_body = old_lines[i].rstrip("\n"), nl[:-1] if nl.endswith("\n") else nl
        if not old.strip():
            return nl
        end = (
            b - 1 if old_lines[i].endswith("\n") else b
        )  # end of the real line, before its newline
        out = [text[a : cmap[ls]]]  # hidden text before the first kept char
        ops = difflib.SequenceMatcher(None, old, new_body, autojunk=False).get_opcodes()
        last = cmap[ls + len(old) - 1] + 1  # just past the last kept char
        for op, i1, i2, j1, j2 in ops:
            if op == "equal":
                # Real text of the unchanged run, plus a mid-line comment right after it.
                out.append(
                    text[cmap[ls + i1] : cmap[ls + i2] if i2 < len(old) else last]
                )
            else:
                out.append(new_body[j1:j2])
        out.append(
            text[last:end]
        )  # the trailing comment goes after everything the model wrote
        return "".join(out) + ("\n" if nl.endswith("\n") else "")

    new_lines = new.splitlines(keepends=True)
    out = []
    # Repeated lines make an exact match very slow in long files; autojunk skips the common ones.
    ops = difflib.SequenceMatcher(
        None, old_lines, new_lines, autojunk=len(old_lines) > 2000
    ).get_opcodes()
    for op, i1, i2, j1, j2 in ops:
        if op == "equal":
            out += [real(i) for i in range(i1, i2)]
            continue
        news = new_lines[j1:j2]
        if not news and any(old_lines[i].strip() for i in range(i1, i2)):
            continue
        k, left = 0, sum(not hidden(i) for i in range(i1, i2))
        for i in range(i1, i2):
            if hidden(i):
                out.append(real(i))
                continue
            left -= 1
            if k < len(news):
                # A line inserted above a commented one must not take over its comment.
                window = news[k : len(news) - left]
                if len(window) > 1 and real(i) != old_lines[i]:
                    best = difflib.get_close_matches(old_lines[i], window, n=1)
                    skip = window.index(best[0]) if best else 0
                    out += window[:skip]
                    k += skip
                out.append(merge_line(i, news[k]))
                k += 1
        out += news[k:]
    return "".join(out)


def edit_text(path, text, old, new, all_=False):
    """Replace old, as seen in the real or the stripped view; ValueError unless it matches once (or all_)."""
    if old and (text.count(old) == 1 or all_ and old in text):
        return text.replace(old, new)
    r = strip(path, text) if old else None
    hits, s = [], r[0].find(old) if r else -1
    while s >= 0:
        hits.append(s)
        s = r[0].find(old, s + len(old))
    if not hits or len(hits) > 1 and not all_:
        raise ValueError(f"old text found {len(hits)} times, with or without comments")
    stripped, cmap, _ = r
    for s in reversed(hits):
        text = splice(text, stripped, cmap, s, s + len(old), new)
    return text


# --- shell output ----------------------------------------------------------

# Output with none of these holds no comment worth searching a directory tree for.
COMMENTISH = re.compile(r"#|//|/\*|--|%|\"\"\"|\'\'\'")
# Commands that read files their own text does not name.
WALKS = re.compile(
    r"\b(?:find|fd|xargs|rg|ag|ls-files)\b|\*\*|`|\$[({\w]|\bgrep\b.*\s-\w*[rR]|\bgit\b.*\bgrep\b"
)
# What grep -n, rg -n, cat -n, nl, Claude's Read and (combined) diffs put before file lines.
PREFIXES = [
    re.compile(r"^(?P<p>(?P<path>[^:\n]+?)[:-](?P<n>\d+)[:-])(?P<t>.*)$"),
    re.compile(r"^(?P<p>\s*(?P<n>\d+)(?:\t|:|-|  ))(?P<t>.*)$"),
    re.compile(r"^(?P<p>(?P<path>[^:\n]+?):)(?P<t>.*)$"),
    re.compile(r"^(?P<p>[ +-])(?P<t>.*)$"),
    re.compile(r"^(?P<p>[ +-]{2})(?P<t>.*)$"),
]

# Commands that may write files, to protect comments they would overwrite.
WRITES = re.compile(r">(?!&|\s*/dev/null)|\btee\b|write")


def is_code(path):
    return comment_spans(path, "") is not None


def command_words(command):
    try:
        words = shlex.split(command)
    except ValueError:
        words = command.split()
    words = [w.strip(";()&|") for w in words]
    words += re.findall(r"[\w./~-]+\.\w+", command)
    words = [w for w in dict.fromkeys(words) if w and not w.startswith("-")]
    return [os.path.expanduser(w) for w in words[:500]]


def shell_dirs(command, cwd):
    """cwd and every directory the command moves to, even ones it has yet to create."""
    here = os.path.abspath(cwd or ".")
    dirs = [here]
    for verb, *quoted in re.findall(
        r"""(?:^|[\s;&|(])(cd|pushd|-C)\s+(?:'([^']+)'|"([^"]+)"|([^\s;&|)]+))""",
        command,
    ):
        d = os.path.normpath(os.path.join(here, os.path.expanduser("".join(quoted))))
        dirs.append(d)
        here = here if verb == "-C" else d
    return list(dict.fromkeys(dirs))


def git_root(d):
    while not os.path.exists(os.path.join(d, ".git")):
        if d == os.path.dirname(d):
            return None
        d = os.path.dirname(d)
    return d


@functools.lru_cache(maxsize=64)
def named_files(command, cwd):
    """Existing files a command or a tool's arguments mention, globs included."""
    found = {}
    for d in shell_dirs(command, cwd):
        for w in command_words(command):
            if re.search(r"[*?[]", w):
                hits = glob.iglob(os.path.join(glob.escape(d), w))
            else:
                hits = [os.path.join(d, w)]
            for p in itertools.islice(hits, MAX_SCRUB_FILES):
                if os.path.isfile(p):
                    found[os.path.normpath(p)] = None
    return tuple(found)


def search_tree(lines, dirs, seconds):
    """{code file under dirs: which of lines it has as whole lines}.

    shortcut: stops after seconds or 50 MB of matches, comments from files not
    reached by then stay visible; raise the limits if that shows up.
    """
    rg = shutil.which("rg")
    tool = (
        [rg, "--no-config", "-uu", "--crlf", "-g", "!.git", "-0NxFH", "--no-heading"]
        if rg
        else ["grep", "-rIZxFH", "--exclude-dir=.git"]
    )
    p = subprocess.Popen(
        [*tool, "--color=never", "-f", "-", "--", *dirs],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    )
    timer = threading.Timer(max(seconds, 0), p.kill)
    timer.start()
    found = {}
    try:
        p.stdin.write("\n".join(lines).encode())
        p.stdin.close()
        for record in p.stdout.read(50_000_000).split(b"\n"):
            path, _, line = record.partition(b"\0")
            line = line.decode("utf-8", "replace").rstrip("\r")
            found.setdefault(path, set()).add(line)
    except BrokenPipeError:
        pass
    finally:
        timer.cancel()
        p.kill()
        p.stdout.close()
        p.wait()
    paths = {os.path.normpath(os.fsdecode(k)): v for k, v in found.items() if k}
    return {k: v for k, v in paths.items() if is_code(k)}


def find_sources(lines, command, cwd, views, view):
    """Add views of the files that output lines came from, for commands that do not name them.

    Lines that look like comments go first, as the time in views is limited.
    """
    want = {line.rstrip("\r") for line in lines}
    want |= {m["t"] for line in want if (m := PREFIXES[1].match(line))}
    want = {x for x in want if len(x.strip()) > 3} - views.searched
    views.searched |= want
    dirs = shell_dirs(command, cwd)
    named = [os.path.join(d, w) for d in dirs for w in command_words(command)]
    dirs = list(dict.fromkeys(filter(os.path.isdir, named))) or dirs
    likely = {x for x in want if COMMENTISH.search(x)}
    for batch in (likely, want - likely):
        if not batch or views.seconds <= 0:
            continue
        start = time.time()
        found = search_tree(batch, dirs, views.seconds)
        need = dict.fromkeys(batch, 2)
        for p in sorted(found, key=lambda p: (p not in views, -len(found[p]), p)):
            hits = [x for x in found[p] if need.get(x)]
            if hits and time.time() - start < views.seconds:
                fresh = p not in views
                # Hiding nothing, this file would only vouch for the comment as code.
                if view(p) and batch is likely and views[p].lines == views[p].orig:
                    views[p] = None
                if views.get(p):
                    for x in hits:
                        need[x] -= 1
                    if fresh:  # a guess: too weak to cut fragments out of other lines
                        views[p].pieces = []
        views.seconds -= time.time() - start


class View:
    def __init__(self, path, text):
        stripped = strip(path, text)
        self.orig = text.split("\n")
        self.lines = stripped[0].split("\n") if stripped else self.orig
        self.by_text = {}
        for o, s in zip(self.orig, self.lines, strict=True):
            self.by_text.setdefault(o, set()).add(s)
        # Comment text to cut from output that reformats lines (cat -A, print(open(...))).
        # A docstring's later lines need 3 words: "float" or "-----" also occur in other output.
        self.code = code = stripped[0] if stripped else text
        comments = [c.split("\n") for c in (stripped[2] if stripped else ())]
        self.starts = {c[0].strip() for c in comments}
        pieces = {p.strip() for c in comments for p in c}
        self.pieces = sorted(
            (
                p
                for p in pieces
                if len(p) > 3
                and p not in code
                and (p in self.starts or len(p.split()) > 2)
            ),
            key=len,
            reverse=True,
        )


class Views(dict):
    """{path or git blob: View, or None if not handled} for one command's output.

    seconds is the time left to search directories, by default well inside the
    10 s hook timeout.
    """

    path = None  # of the diff being read

    def __init__(self, seconds=6):
        self.seconds, self.searched = seconds, set()


def hide_known(path, text, *parts):
    """parts without the file's hidden comments that end their lines."""
    view = View(path, text)
    pieces = [p for p in view.pieces if p in view.starts]

    def hide(line):
        known = next((p for p in pieces if line.rstrip().endswith(p)), "")
        return line.rstrip().removesuffix(known).rstrip() if known else line

    return ["\n".join(map(hide, part.split("\n"))) for part in parts]


def scrub(output, command, cwd, views=None):
    """output with quoted lines of code files shown as agents see them.

    Files are those named in command (any text: a shell command, a tool's
    arguments), prefixed to output lines as grep does, or named in diff
    headers. For commands like find | xargs cat, they are looked up by content.
    """
    views = Views() if views is None else views
    command = command or ""
    dirs = shell_dirs(command, cwd)
    dirs += [r for r in map(git_root, dirs) if r]

    def view(p):
        p = os.path.normpath(os.path.join(cwd or ".", os.path.expanduser(p)))
        if p not in views:
            if len(views) >= MAX_SCRUB_FILES or not os.path.isfile(p):
                return None
            f = mode_for(p) == "on" and load(p)
            known = f and comment_spans(p, f[0]) is not None
            views[p] = View(p, f[0]) if known else None
        return views[p]

    def locate(p):
        p = os.path.expanduser(p)
        return next((v for d in dirs if (v := view(os.path.join(d, p)))), None)

    def blob(spec, path):
        """View a git object: old versions have comments the file on disk may not."""
        for d in dirs:
            if spec in views or len(views) >= MAX_SCRUB_FILES or not git_root(d):
                continue
            if mode_for(os.path.join(git_root(d), path)) != "on":
                continue
            try:
                r = subprocess.run(
                    ["git", "-C", d, "cat-file", "blob", spec],
                    capture_output=True,
                    timeout=2,
                )
            except (OSError, subprocess.SubprocessError):
                continue
            if r.returncode == 0 and len(r.stdout) <= MAX_BYTES:
                text = r.stdout.decode("utf-8", "replace").replace("\r\n", "\n")
                views[spec] = View(path, text)

    def diff_header(line):
        if line.startswith("diff --"):
            views.path = re.sub(r"^\w/", "", line.split(" ")[-1])
        elif views.path and (m := re.match(r"index ([0-9a-f,]+\.\.[0-9a-f]+)", line)):
            for spec in re.findall(r"[0-9a-f]+", m[1]):
                if spec.strip("0"):
                    blob(spec, views.path)
        elif line.startswith(("--- ", "+++ ")):
            p = line[4:].split("\t")[0]
            locate(p) or locate(re.sub(r"^\w/", "", p))

    files = named_files(command, cwd)
    unknown = WALKS.search(command) or any(
        is_code(w) and not any(os.path.exists(os.path.join(d, w)) for d in dirs)
        for w in command_words(command)
        if re.fullmatch(r"[\w./-]+\.\w+", w)
    )
    if len(output) < 4 or not (
        files
        or views
        or views.path
        or unknown
        or re.search(r"^(?:[^:\n]+\.\w+[:-]|diff --|--- )", output, re.M)
    ):
        return output
    for p in files:
        view(p)
    if re.search(r"\bgit\b", command):
        for spec, path in re.findall(r"([^\s:'\"]+:([^\s:'\"]+\.\w+))", command):
            blob(spec, path)
    lines = output.split("\n")
    for line in lines:
        diff_header(line)
    if unknown and COMMENTISH.search(output):
        find_sources(lines, command, cwd, views, view)
    named = [v for v in views.values() if v]

    def fix(t, vs, n):
        for v in vs:
            if n and 0 < n <= len(v.orig) and v.orig[n - 1] == t:
                return v.lines[n - 1] if v.lines[n - 1] != t else None
        # A line that is code in any of the files stays.
        seen = set().union(*(v.by_text.get(t, ()) for v in vs))
        return seen.pop() if len(seen) == 1 and t not in seen else None

    out, changed = [], False
    for line in lines:
        new, cr = None, "\r" if line.endswith("\r") else ""
        line = line.removesuffix("\r")
        for rx in PREFIXES:
            m = rx.match(line)
            if not m:
                continue
            gd = m.groupdict()
            n = int(gd["n"]) if gd.get("n") else None
            v = locate(gd["path"]) if gd.get("path") else None
            s = fix(gd["t"], [v] if v else [] if gd.get("path") else named, n)
            if s is not None:
                new = False if not s.strip() and gd.get("path") else m["p"] + s
                break
        if new is None:
            new = fix(line, named, None)
        if new is None:
            out.append(line + cr)
        else:
            changed = True
            if new is not False:
                out.append(new + cr)
    text = "\n".join(out) if changed else output
    for v in views.values():
        for p in v.pieces if v else ():
            if p in text and not any(p in w.code for w in named):
                text = text.replace(p, "")
    return text


def leaves(o):
    if isinstance(o, str):
        yield o
    elif isinstance(o, dict):
        for v in o.values():
            yield from leaves(v)
    elif isinstance(o, list):
        for v in o:
            yield from leaves(v)


def scrub_tree(o, context, cwd, views=None):
    """Any JSON value with every string in it scrubbed."""
    views = Views() if views is None else views
    if isinstance(o, str):
        return scrub(o, context, cwd, views)
    if isinstance(o, dict):
        return {k: scrub_tree(v, context, cwd, views) for k, v in o.items()}
    if isinstance(o, list):
        return [scrub_tree(v, context, cwd, views) for v in o]
    return o


def inside(path, roots):
    path = os.path.abspath(path)
    return any(r and (path == r or path.startswith(r.rstrip("/") + "/")) for r in roots)


def clean_write(path, content):
    """File content an agent wrote, with hidden comments restored and its own comments dropped.

    None if the hidden comments cannot be kept: the write must be refused.
    """
    text, crlf = load(path) or ("", False)
    cleaned = restore(path, text, content.replace("\r\n", "\n"))
    return cleaned.replace("\n", "\r\n") if crlf and cleaned else cleaned


def restore(path, text, content):
    """clean_write for text on disk and new content, both with \n line ends.

    The merge is used only if it leaves the agent's code as written. When that
    cannot be checked because the old file does not parse, content that lacks
    over half of its comments is refused.
    """
    spans, guess = old_spans(path, text), comment_spans(path, text) is None
    if spans:
        had = collections.Counter(c for *_, c in spans)
        has = collections.Counter(c for *_, c in comment_spans(path, content) or [])
        # The content may be as broken as the old file: look for the comments as plain text.
        if guess and not has:
            has = collections.Counter({c: content.count(c) for c in had})
        view, cmap = remove(text, spans, drop_lines=False)
        # Content that has all the old comments was written from the real file: nothing to restore.
        if view and not had <= has:
            # New comments go first, whole lines at a time; stripped, they would leave blank lines.
            plain, _ = drop_new_comments(path, text, content, 0, len(content))
            plain = (strip(path, plain) or [plain])[0]
            merged = splice(text, view, cmap, 0, len(view), plain)
            parses = comment_spans(path, content) is not None
            if same_code(path, merged, content) or not (guess or parses):
                content = merged
            elif parses or (had - has).total() * 2 > had.total():
                return None
    return drop_new_comments(path, text, content, 0, len(content))[0]


def same_code(path, a, b):
    """Whether a and b both parse and differ only in comments and whitespace."""
    if comment_spans(path, a) is None or comment_spans(path, b) is None:
        return False
    a, b = ("".join((strip(path, x) or [x])[0].split()) for x in (a, b))
    return a == b


def full_edit(path, pairs, all_):
    """(real file, wanted file) for (old, new) edits made against either view, when that differs from a plain replace."""
    loaded = load(path)
    if not loaded or not pairs:
        return None
    before, crlf = loaded
    text, naive = before, before
    for old, new in pairs:
        if not old or new is None:
            return None
        # An edit may quote a hidden comment the agent has seen; without it, the comment stays.
        for a, b in (hide_known(path, text, old, new), (old, new)):
            try:
                text = edit_text(path, text, a, b, all_)
                break
            except ValueError:
                continue
        else:
            return None
        naive = (
            naive.replace(old, new, -1 if all_ else 1)
            if naive is not None and old in naive
            else None
        )
    final, _ = drop_new_comments(path, before, text, 0, len(text))
    if final == naive:
        return None
    return (
        (before.replace("\n", "\r\n"), final.replace("\n", "\r\n"))
        if crlf
        else (before, final)
    )


# --- Claude Code -----------------------------------------------------------


def claude_read(data):
    resp = data.get("tool_response") or {}
    f = resp.get("file") if resp.get("type") == "text" else None
    if not f or mode_for(f["filePath"]) != "on":
        return None
    loaded = load(f["filePath"])
    r = loaded and strip(f["filePath"], loaded[0])
    if not r:
        return None
    lo, n = f["startLine"] - 1, f["numLines"]
    # The Read must show exactly what is on disk now (no truncated lines, no race).
    if "\n".join(loaded[0].split("\n")[lo : lo + n]) != f["content"].replace(
        "\r\n", "\n"
    ):
        return None
    content = "\n".join(r[0].split("\n")[lo : lo + n])
    return {
        "hookEventName": "PostToolUse",
        "updatedToolOutput": {**resp, "file": {**f, "content": content}},
        "additionalContext": NOTE,
    }


def claude_any(data, context, cwd):
    """Any other tool's output: Bash, Grep, MCP and LSP tools, subagents, tools added later."""
    if data.get("tool_name") in ("Edit", "Write", "NotebookEdit", "MultiEdit"):
        return None  # their output is a status line plus the diff Claude Code tracks the file by
    resp = data.get("tool_response")
    new = scrub_tree(resp, context, cwd)
    return (
        None
        if new == resp
        else {"hookEventName": "PostToolUse", "updatedToolOutput": new}
    )


def claude_write(data):
    ti = data["tool_input"]
    path = ti.get("file_path", "")
    if mode_for(path) != "on":
        return None
    text = (load(path) or ("", False))[0]
    if data["tool_name"] == "Edit":
        old, new = ti.get("old_string", ""), ti.get("new_string", "")
        a = text.find(old) if old else -1
        if a < 0:
            return None
        after = text[:a] + new + text[a + len(old) :]
        cleaned, hi = drop_new_comments(path, text, after, a, a + len(new))
        if cleaned == text != after:
            return deny()
        return (
            None
            if cleaned == after
            else {
                "hookEventName": "PreToolUse",
                "updatedInput": {**ti, "new_string": cleaned[a:hi]},
            }
        )
    cleaned = clean_write(path, ti.get("content", ""))
    if cleaned is None:
        return deny(BROKEN)
    return (
        None
        if cleaned == ti.get("content")
        else {"hookEventName": "PreToolUse", "updatedInput": {**ti, "content": cleaned}}
    )


def claude_hook(data):
    shell = data.get("tool_name") == "Bash"
    jobs = claude_jobs()
    if data.get("hook_event_name") == "Stop":  # only there to run claude_jobs
        return None
    if data.get("hook_event_name") == "PreToolUse":
        if shell:
            return before_shell(
                data.get("tool_use_id"),
                (data.get("tool_input") or {}).get("command", ""),
                data.get("cwd"),
            )
        return claude_write(data)
    context, cwd = "\n".join(leaves(data.get("tool_input"))), data.get("cwd")
    if shell:
        resp = data.get("tool_response")
        job = resp.get("backgroundOutputPath") if isinstance(resp, dict) else None
        if job:
            move_snap(data.get("tool_use_id"), job, context, cwd)
        else:
            after_shell(data.get("tool_use_id"))
    for j in jobs:
        if os.path.basename(j["id"]).removesuffix(".output") in context:
            return claude_any(data, context + "\n" + j["command"], j.get("cwd"))
    if data.get("tool_name") == "Read":
        return claude_read(data)
    return claude_any(data, context, cwd)


# --- Codex: no output rewriting, so reads become `strip-comments run` -------

READERS = {
    "cat",
    "head",
    "tail",
    "nl",
    "grep",
    "egrep",
    "fgrep",
    "rg",
    "sed",
    "wc",
    "cut",
    "tac",
}


def read_only(cmd):
    """True for pipelines of plain file readers, which are safe to auto-approve."""
    toks = re.findall(rf"[ \t]+|[<>&;|()]+|(?:{QUOTED}|[^\s'\"\\<>&;|()])+", cmd)
    if "".join(toks) != cmd or "`" in cmd or any(map(expands, toks)):
        return False
    toks = [t for t in toks if t.strip(" \t")]
    # A glob that can match a file named like an option, such as --pre=sh.
    planted = any(re.match(r"""(?:''|"")*(?:-[\w-]*)?[*?\[]""", t) for t in toks)
    segs, i = [[]], 0
    while i < len(toks):
        t, nxt = toks[i], toks[i + 1] if i + 1 < len(toks) else ""
        if t == "|":
            segs.append([])
        elif t[0] in "<>&;|()":
            if not (t == ">" and nxt == "/dev/null" or t == ">&" and nxt in ("1", "2")):
                return False
            if segs[-1] and segs[-1][-1] in ("1", "2"):
                segs[-1].pop()
            i += 1
        else:
            segs[-1].append(shlex.split(t)[0])
        i += 1
    for s in segs:
        if not s or s[0] not in READERS:
            return False
        args = s[1:]
        if planted and s[0] in ("rg", "sed", "tail"):
            return False
        if s[0] == "sed":
            script = next((a for a in args if not a.startswith("-")), "")
            if (
                "-n" not in args
                or any(a.startswith("-") and a not in SED_FLAGS for a in args)
                or not re.fullmatch(r"[\d,$;p ]+", script)
            ):
                return False
        # These run a program.
        if s[0] == "rg" and any(a.startswith(("--pre", "--hostname")) for a in args):
            return False
        # Following a file never ends.
        if s[0] == "tail" and any(re.match(r"-\w*[fF]|--f", a) for a in args):
            return False
    return True


QUOTED = r"""'[^']*'|"(?:\\.|[^"\\])*"|\\."""
SED_FLAGS = ("-n", "-E", "-r", "-s", "-u", "-z")


def expands(word):
    """Whether bash would change the word: a variable other than $HOME, a brace list, $'...'."""
    word = re.sub(r"\$HOME(?=[/\"]|$)", "", word)
    for part in re.findall(rf"{QUOTED}|[^'\"\\]+", word):
        if part[0] == '"' and re.search(r"\$[^\s\"]", part):
            return True
        if part[0] not in "'\"\\" and re.search(r"[${]", part):
            return True
    return False


def run(cmd):
    """Run cmd in bash, streaming its stdout and stderr as agents see them."""
    p = subprocess.Popen(
        ["bash", "-c", cmd], stdout=subprocess.PIPE, stderr=subprocess.PIPE
    )
    views, cwd = Views(seconds=60), os.getcwd()
    outs = {p.stdout.fileno(): sys.stdout.buffer, p.stderr.fileno(): sys.stderr.buffer}
    pending = dict.fromkeys(outs, b"")

    def emit(fd, data):
        text = data.decode("utf-8", "replace")
        body = text.rstrip("\n")
        outs[fd].write((scrub(body, cmd, cwd, views) + text[len(body) :]).encode())
        outs[fd].flush()

    # A background child can hold the pipes open, so once cmd exits, stop at the first pause
    # or after 10 more reads.
    live, left = set(outs), 10
    while live and left:
        exited = p.poll() is not None
        left -= exited
        ready, _, _ = select.select(list(live), [], [], 0.2)
        if not ready:
            # A prompt waiting for input has no newline yet; show it rather than hold it.
            for fd in live:
                if pending[fd]:
                    emit(fd, pending[fd])
                    pending[fd] = b""
            if exited:
                break
            continue
        for fd in ready:
            chunk = os.read(fd, 65536)
            if not chunk:
                live.discard(fd)
                if pending[fd]:
                    emit(fd, pending[fd])
                continue
            *lines, pending[fd] = (pending[fd] + chunk).split(b"\n")
            if lines:
                emit(fd, b"\n".join(lines) + b"\n")
    code = p.wait()
    # Popen gives -N for signal N, shells 128+N.
    return 128 - code if code < 0 else code


# --- shell commands that write files ----------------------------------------


def snap_path(call_id):
    """Claude's background jobs, keyed by output file, get a prefix claude_jobs can list."""
    job = "job-" if str(call_id).endswith(".output") else ""
    return os.path.join(
        SNAPS, job + hashlib.sha1(str(call_id).encode()).hexdigest() + ".json"
    )


def before_shell(call_id, command, cwd):
    """Remember the code files a shell command names, for after_shell to compare."""
    if not (COMMENTISH.search(command) or WRITES.search(command)):
        return
    files = {}
    dirs = shell_dirs(command, cwd)
    for d, w in itertools.product(dirs, command_words(command)):
        p = os.path.normpath(os.path.join(d, w))
        if len(files) < 100 and mode_for(p) == "on" and is_code(p):
            loaded = load(p)
            if loaded or not os.path.exists(p):
                files[p] = loaded[0] if loaded else None
    prune_snapshots()
    if files and call_id:
        save_snap(call_id, command, cwd, files)


def save_snap(call_id, command, cwd, files):
    os.makedirs(SNAPS, exist_ok=True)
    os.chmod(SNAPS, 0o700)
    with open(snap_path(call_id), "w") as f:
        json.dump({"id": call_id, "command": command, "cwd": cwd, "files": files}, f)


def load_snap(call_id, path=None):
    try:
        with open(path or snap_path(call_id)) as f:
            snap = json.load(f)
    except (OSError, ValueError):
        return {}
    ok = isinstance(snap, dict) and isinstance(snap.get("command"), str)
    return snap if ok else {}


def prune_snapshots(max_age=24 * 3600):
    """Delete old snapshots: finished background jobs, and commands whose after-hook never came."""
    for f in glob.glob(os.path.join(SNAPS, "*.json")):
        try:
            if time.time() - os.path.getmtime(f) > max_age:
                os.unlink(f)
        except OSError:
            pass


def drop_snap(call_id):
    # Hooks run in parallel, so another one may have deleted it already.
    with contextlib.suppress(FileNotFoundError):
        os.unlink(snap_path(call_id))


def move_snap(call_id, job, command, cwd):
    save_snap(job, command, cwd, load_snap(call_id).get("files", {}))
    drop_snap(call_id)


def finish_job(job):
    """Clean up after a background command; keep its text, to scrub output read later."""
    snap = load_snap(job)
    after_shell(job)
    if snap:
        save_snap(job, snap["command"], snap.get("cwd"), {})


def is_open(path):
    """Whether any process has path open. Without /proc nobody knows, so True: never touch its files."""
    if not os.path.isdir("/proc/self/fd"):
        return True
    for fd in glob.iglob("/proc/[0-9]*/fd/*"):
        try:
            if os.readlink(fd) == path:
                return True
        except OSError:
            pass
    return False


def claude_jobs():
    """Claude's background commands, after cleaning up the finished ones.

    No hook reports the end of one, but its output file stays open until then.
    """
    jobs = [load_snap(None, f) for f in glob.glob(os.path.join(SNAPS, "job-*.json"))]
    jobs = [j for j in jobs if j.get("id")]
    for j in jobs:
        if j["files"] and not is_open(os.path.realpath(j["id"])):
            finish_job(j["id"])
    return jobs


def after_shell(call_id):
    """Clean the files a shell command changed: drop comments typed in it, restore ones it overwrote."""
    snap = load_snap(call_id)
    drop_snap(call_id)
    for p, before in snap.get("files", {}).items():
        loaded = load(p)
        if loaded and loaded[0] != before:
            cleaned, _ = drop_new_comments(
                p, before or "", loaded[0], 0, len(loaded[0]), typed=snap["command"]
            )
            # Most of the file was typed in the command (cat > f <<EOF): treat it as a full
            # rewrite. What sed, git or cp did to comments stays.
            code = [x.strip() for x in cleaned.split("\n") if x.strip()]
            if before and sum(x in snap["command"] for x in code) > 0.8 * len(code):
                cleaned = restore(p, before, cleaned) or cleaned
            if cleaned != loaded[0]:
                save(p, cleaned, loaded[1])


def narrow(before, after):
    """(old, new) for a one-place edit: a short part of before that occurs only once, not the whole file."""
    a = len(os.path.commonprefix([before, after]))
    tail = len(os.path.commonprefix([before[a:][::-1], after[a:][::-1]]))
    b = len(before) - tail
    a = before.rfind("\n", 0, a) + 1
    while before.find(before[a:b]) != before.rfind(before[a:b]):
        if a and (before[a - 1] != "\n" or b == len(before)):
            a -= 1
        else:
            b += 1
    return before[a:b], after[a : b + len(after) - len(before)]


def find_lines(lines, want, start):
    """Index of want in lines, if need be ignoring outer whitespace as patch tools do, or None."""
    for norm in (str, str.rstrip, str.strip):
        have, need = [norm(x) for x in lines], [norm(x) for x in want]
        for i in range(start, len(have) - len(need) + 1):
            if have[i : i + len(need)] == need:
                return i
    return None


def patch_text(path, text, hunks):
    """text with (anchors, old lines, new lines) hunks applied in order, or None if one does not match.

    Lines match the stripped view first, then the real file.
    """
    # Lines below the last hunk: counted from the end, so edits do not shift it.
    left = None
    for anchors, old, new in hunks:
        r = strip(path, text)
        raw = text.split("\n")[:-1]
        shown = r[0].split("\n")[:-1] if r else raw
        at = 0 if left is None else len(raw) - left
        for anchor in anchors:
            at = find_lines(shown, [anchor], at)
            if at is None:
                return None
            at += 1
        if not old and not anchors:
            at = len(raw)
        start, mapped = at, bool(r and old)
        if old:
            at = find_lines(shown, old, start)
            if at is None:
                at = find_lines(raw, old, start)
                new = hide_known(path, text, "\n".join(new))[0].split("\n")
            if at is None:
                return None
        end = at + len(old)
        if mapped:
            s, e = (sum(len(x) + 1 for x in shown[:k]) for k in (at, end))
            added = "".join(x + "\n" for x in new)
            text = splice(text, r[0], r[1], s, e, added)
        else:
            text = "".join(x + "\n" for x in raw[:at] + new + raw[end:])
        left = len(raw) - end
    return text


def diff_lines(a, b):
    hunk = []
    ops = difflib.SequenceMatcher(None, a, b, autojunk=False).get_opcodes()
    for op, i1, i2, j1, j2 in ops:
        if op == "equal":
            hunk += [" " + x for x in a[i1:i2]]
        else:
            hunk += ["-" + x for x in a[i1:i2]] + ["+" + x for x in b[j1:j2]]
    return hunk


def only(old, *texts):
    """Whether old occurs at most once in each text."""
    return bool(old) and all(x.find(old) == x.rfind(old) for x in texts)


def quiet_edits(path, before, after):
    """[(anchor line or "", old, new)] turning before into after without quoting kept comments, or None.

    Copilot keeps the rewritten edit in the model's history, so a comment in it
    is a comment shown. Its tools match old as a plain substring (seen in
    1.0.129, not documented), so old can stop right before a trailing comment.
    Each edit lies between two kept comments and is made unique by more lines
    or by an anchor above it. A deleted comment is still quoted.
    """
    was, now = (comment_spans(path, x) or [] for x in (before, after))
    shown = (strip(path, before) or [before])[0].split("\n")
    lines, edits, lo, at, done = before.split("\n"), [], 0, 0, 0
    kept = []
    olds, news = [c for *_, c in was], [c for *_, c in now]
    top = len(os.path.commonprefix([olds, news]))
    low = len(os.path.commonprefix([olds[top:][::-1], news[top:][::-1]]))
    olds, news = olds[top : len(olds) - low], news[top : len(news) - low]
    match = difflib.SequenceMatcher(None, olds, news, autojunk=False)
    kept += zip(was[:top], now[:top], strict=True)
    for i, j, n in match.get_matching_blocks():
        kept += zip(was[top:][i : i + n], now[top:][j : j + n], strict=True)
    kept += zip(was[len(was) - low :], now[len(now) - low :], strict=True)
    ends = [(len(before),) * 2, (len(after),) * 2]
    for (hi, lo_next, *_), (to, at_next, *_) in [*kept, ends]:
        a, b = before[lo:hi], after[at:to]
        if a != b:
            if a[:1] == b[:1] == "\n":
                lo, at, a, b = lo + 1, at + 1, a[1:], b[1:]
            head = len(os.path.commonprefix([a, b]))
            tail = len(os.path.commonprefix([a[head:][::-1], b[head:][::-1]]))
            head, end = a.rfind("\n", 0, head) + 1, len(a) - tail
            end = a.find("\n", end) if "\n" in a[end:] else len(a)
            grow = len(b) - len(a)
            while (
                min(end, end + grow) > head
                and a[end - 1] in " \t\n"
                and a[end - 1] == b[end + grow - 1]
            ):
                end -= 1
            rest = after[:at] + before[lo:]
            while not only(a[head:end], before, rest) and (head or end < len(a)):
                if head:
                    head = a.rfind("\n", 0, head - 1) + 1
                else:
                    end = a.find("\n", end + 1) if "\n" in a[end + 1 :] else len(a)
            old, new, anchor = a[head:end], b[head : end + grow], ""
            if not old:
                return None
            if not only(old, before, rest):
                n = before.count("\n", 0, lo + head)
                for line, visible in zip(lines[:n][::-1], shown[:n][::-1], strict=True):
                    if line.strip() and line == visible and only(line, before, rest):
                        past = before.find(line) + len(line)
                        if (
                            past - len(line) >= done
                            and before.find(old, past) == lo + head
                        ):
                            anchor = line
                        break
                if not anchor:
                    return None
            edits.append((anchor, old, new))
            done = lo + end
        lo, at = lo_next, at_next
    return edits


def map_patch(patch, cwd, roots, small=False):
    """An apply_patch text that applies to the real files, None to leave it alone, "" if nothing is left.

    small is for Copilot, which shows the model the result: quote little of the
    file. A file section that cannot be mapped passes through unchanged.
    """
    lines, out, i, changed, kept = patch.split("\n"), [], 0, False, 0
    starts = (
        "*** Update File: ",
        "*** Add File: ",
        "*** Delete File: ",
        "*** End Patch",
    )
    while i < len(lines):
        ln = lines[i]
        j = i + 1
        while j < len(lines) and not lines[j].startswith(starts):
            j += 1
        body = lines[i + 1 : j]
        kind = next(
            (k for k in ("Update", "Add") if ln.startswith(f"*** {k} File: ")), None
        )
        path = os.path.join(cwd or ".", ln.split(": ", 1)[1].strip()) if kind else None
        kept += ln.startswith(starts[:3])
        if not kind or not inside(path, roots) or mode_for(path) != "on":
            out += [ln] + body
        elif kind == "Add":
            content = "".join(b[1:] + "\n" for b in body if b.startswith("+"))
            cleaned, _ = drop_new_comments(path, "", content, 0, len(content))
            changed |= cleaned != content
            out += [ln] + ["+" + c for c in cleaned.split("\n")[:-1]]
        else:
            loaded = load(path)
            head = [b for b in body if b.startswith("*** Move to: ")]
            hunks, cur = [], None
            for b in body:
                if b.startswith("@@") or not cur and b[:1] in (" ", "-", "+"):
                    if not cur or cur[1] or cur[2]:
                        cur = [[], [], []]
                        hunks.append(cur)
                if b.startswith("@@"):
                    anchor = re.sub(r"^@@( -\d.*?@@)?", "", b).strip()
                    cur[0] += [anchor] if anchor else []
                elif cur and b[:1] in (" ", "-", "+", ""):
                    if b[:1] != "+":
                        cur[1].append(b[1:])
                    if b[:1] != "-":
                        cur[2].append(b[1:])
            # Patches work in whole lines, so give the last one its newline.
            before = loaded[0] if loaded else ""
            if before and not before.endswith("\n"):
                before += "\n"
            text = patch_text(path, before, hunks) if loaded and hunks else None
            i = j
            if text is None:
                out += [ln] + body
                continue
            text, _ = drop_new_comments(path, before, text, 0, len(text))
            if text == before and not head:
                changed, kept = True, kept - 1
                continue
            a, b = before.split("\n")[:-1], text.split("\n")[:-1]
            quiet = quiet_edits(path, before, text) if small and not head else None
            if quiet:
                out.append(ln)
                for anchor, old, new in quiet:
                    out.append(f"@@ {anchor}".rstrip())
                    out += diff_lines(old.split("\n"), new.split("\n"))
                changed = True
                continue
            if small and a != b:
                lo = len(os.path.commonprefix([a, b]))
                cut = len(os.path.commonprefix([a[lo:][::-1], b[lo:][::-1]]))
                hi, grow = len(a) - cut, len(b) - len(a)
                full, step = "\n" + "\n".join(a) + "\n", 1
                while hi - lo < len(a) and not only(
                    "\n" + "".join(x + "\n" for x in a[lo:hi]), full
                ):
                    lo, hi = max(lo - step, 0), min(hi + step, len(a))
                    step *= 2
                a, b = a[lo:hi], b[lo : hi + grow]
            out += [ln, *head, "@@", *diff_lines(a, b)]
            changed = True
        i = j
    if changed and not kept:
        return ""
    return "\n".join(out) if changed else None


BROKEN = (
    "strip-comments: the hidden comments cannot be kept in this full rewrite, usually "
    "because the file on disk does not parse. Nothing was written. Make small edits "
    "instead, or fix the syntax with one and then rewrite the file."
)
NOTHING_LEFT = (
    "strip-comments: this edit only adds or changes comments. The user hides comments "
    "and keeps them as they are, so nothing was changed. Do not retry; go on without "
    "it and say the comment change was dropped (the user can run /sync-comments)."
)


def deny(reason=NOTHING_LEFT):
    return {
        "hookEventName": "PreToolUse",
        "permissionDecision": "deny",
        "permissionDecisionReason": reason,
    }


def codex_hook(data):
    ti = data.get("tool_input") or {}
    cmd, cwd = ti.get("command", ""), data.get("cwd")
    if not isinstance(cmd, str):
        return None
    if data.get("hook_event_name") == "PostToolUse":
        after_shell(data.get("tool_use_id"))
        return None
    if data.get("tool_name") == "apply_patch":
        new = map_patch(cmd, cwd, data.get("workspace_roots") or [cwd])
        if new == "":
            return deny()
    elif cmd.startswith(shlex.quote(BIN) + " run "):
        return None
    else:
        before_shell(data.get("tool_use_id"), cmd, cwd)
        # Auto-approving a wrapped command is only safe when Codex would not have asked anyway.
        if not (read_only(cmd) or data.get("permission_mode") == "bypassPermissions"):
            return None
        new = f"{shlex.quote(BIN)} run {shlex.quote(cmd)}"
    if not new or new == cmd:
        return None
    # Codex takes updatedInput only with allow: reads, workspace patches, or already-approved commands.
    return {
        "hookEventName": "PreToolUse",
        "permissionDecision": "allow",
        "updatedInput": {**ti, "command": new},
    }


# --- Antigravity (agy) -----------------------------------------------------


def agy_hook(data):
    call = data.get("toolCall") or {}
    args, cwd = call.get("args") or {}, data.get("cwd")
    shell = call.get("name") == "run_command" and isinstance(
        args.get("CommandLine"), str
    )
    if shell and data.get("hookEventName") == "PreToolUse":
        before_shell(call.get("id"), args["CommandLine"], args.get("Cwd") or cwd)
        return {}
    if shell:
        after_shell(call.get("id"))
    if data.get("hookEventName") == "PostToolUse":
        res = data.get("result")
        new = scrub(res, "\n".join(leaves(args)), cwd) if isinstance(res, str) else res
        return {"overwriteResult": new} if new != res else {}
    path = args.get("Path")
    if (
        not isinstance(path, str)
        or not inside(path, data.get("workspacePaths") or [cwd])
        or mode_for(path) != "on"
    ):
        return {}
    if call.get("name") == "write_file" and isinstance(args.get("Content"), str):
        c = clean_write(path, args["Content"])
        if c is None:
            return {"decision": "deny", "reason": BROKEN}
        return {"overwrite": {"Content": c}} if c != args["Content"] else {}
    if call.get("name") == "edit_file":
        edits = args.get("Edits")
        pairs = (
            [(e.get("Target"), e.get("Replacement")) for e in edits]
            if edits
            else [(args.get("Target"), args.get("Replacement"))]
        )
        r = full_edit(path, pairs, all_=True)
        if r:
            one = {"Target": r[0], "Replacement": r[1]}
            return {"overwrite": {"Edits": [one]} if edits else one}
    return {}


# --- pi, omp (pi-extension.ts) and Command Code (cmd-mod.ts) ---------------


EDIT_KEYS = (("old_value", "new_value"), ("old_string", "new_string"))


def pi_hook(data):
    """Tool calls and results from the pi/omp extension or the Command Code mod.

    pi and omp name their tools bash/read/edit/write, Command Code
    shell_command/read_file/edit_file/write_file.
    """
    tool, inp, cwd = data.get("tool"), data.get("input") or {}, data.get("cwd")
    command = inp.get("command") if tool in ("bash", "shell_command") else None
    if isinstance(command, str):
        args = inp.get("args") if isinstance(inp.get("args"), list) else []
        command = " ".join([command, *(shlex.quote(str(a)) for a in args)])
        shell_cwd = os.path.join(cwd or ".", inp.get("directory") or ".")
        if data.get("event") == "tool_call":
            before_shell(data.get("id"), command, shell_cwd)
            return {}
        after_shell(data.get("id"))
    if data.get("event") == "tool_result":
        text = data.get("text") or ""
        new = scrub(text, "\n".join(leaves(inp)), cwd)
        return {"text": new} if new != text else {}
    path = inp.get("path", inp.get("file_path"))
    if not isinstance(path, str):
        return {}
    path = os.path.join(cwd or ".", path)
    if mode_for(path) != "on":
        return {}
    if tool in ("write", "write_file") and isinstance(inp.get("content"), str):
        c = clean_write(path, inp["content"])
        if c is None:
            return {"block": BROKEN}
        return {"input": {**inp, "content": c}} if c != inp["content"] else {}
    if tool in ("edit", "edit_file"):
        old, new = next(
            (k for k in EDIT_KEYS if k[0] in inp),
            (None, None),
        )
        if old:
            pairs = [(inp[old], inp.get(new))]
        elif isinstance(inp.get("edits"), list):
            pairs = [(e.get("oldText"), e.get("newText")) for e in inp["edits"]]
        else:
            return {}
        all_ = bool(inp.get("replace_all")) or (inp.get("replacement_count") or 1) > 1
        r = full_edit(path, pairs, all_)
        if not r:
            return {}
        if r[0] == r[1]:
            return {"block": NOTHING_LEFT}
        out = {k: v for k, v in inp.items() if k != "replacement_count"}
        if old:
            out |= {old: r[0], new: r[1], "replace_all": False}
        else:
            out["edits"] = [{"oldText": r[0], "newText": r[1]}]
        return {"input": out}
    return {}


# --- Copilot CLI -----------------------------------------------------------


def copilot_hook(data):
    tool, args, cwd = data.get("toolName"), data.get("toolArgs"), data.get("cwd")
    res = data.get("toolResult")
    pre = res is None and "error" not in data
    context = "\n".join(leaves(args))

    def job(shell_id):
        return f"{data.get('sessionId')}:{shell_id}"

    # The only sign that a background command ended if the agent never reads its output.
    if data.get("notification_type") in ("shell_completed", "shell_detached_completed"):
        m = re.search(r"\(shellId: ([^)]+)\)", data.get("message") or "")
        if m:
            finish_job(job(m[1]))
        return {}
    if not tool:
        return {}
    text = (res or {}).get("textResultForLlm")
    text = text if isinstance(text, str) else ""
    if tool == "bash" and isinstance(args, dict):
        call, command = data.get("toolCallId"), args.get("command", "")
        if pre:
            before_shell(call, command, cwd)
            return {}
        running = re.search(
            r"<command (?:with|started in background with) shellId: ([^\s>]+)",
            text.rstrip().split("\n")[-1],
        )
        if running:
            move_snap(call, job(running[1]), command, cwd)
        else:
            after_shell(call)
    elif not pre and tool in ("read_bash", "write_bash", "stop_bash"):
        shell_id = str((args or {}).get("shellId"))
        snap = load_snap(job(shell_id))
        context, cwd = snap.get("command", context), snap.get("cwd", cwd)
        if tool == "stop_bash" or f"<shellId: {shell_id} completed" in text:
            finish_job(job(shell_id))
    if not pre:
        new = scrub(text, context, cwd)
        if new == text:
            return {}
        return {"modifiedResult": {**res, "textResultForLlm": new}}
    if tool == "apply_patch" and isinstance(args, str):
        new = map_patch(args, cwd, ["/"], small=True)
        if new == "":
            return deny()
        return {"modifiedArgs": new} if new and new != args else {}
    if not isinstance(args, dict) or not isinstance(args.get("path"), str):
        return {}
    path = os.path.join(cwd or ".", args["path"])
    if mode_for(path) != "on":
        return {}
    if tool == "create" and isinstance(args.get("file_text"), str):
        c = clean_write(path, args["file_text"])
        if c is None:
            return deny(BROKEN)
        return (
            {"modifiedArgs": {**args, "file_text": c}} if c != args["file_text"] else {}
        )
    if tool == "edit":
        r = full_edit(path, [(args.get("old_str"), args.get("new_str"))], False)
        if r and r[0] == r[1]:
            return deny()
        if r:
            quiet = quiet_edits(path, *r) if "\r" not in r[0] else None
            if quiet and len(quiet) == 1 and not quiet[0][0]:
                old, new = quiet[0][1:]
            else:
                old, new = r if "\r" in r[0] else narrow(*r)
            return {"modifiedArgs": {**args, "old_str": old, "new_str": new}}
    return {}


HOOKS = {
    "claude": claude_hook,
    "codex": codex_hook,
    "agy": agy_hook,
    "pi": pi_hook,
    "cmd": pi_hook,
    "copilot": copilot_hook,
}


# --- install ---------------------------------------------------------------


def _assets_dir():
    """The folder with the skill and extension templates, which the copy in ~/.local/bin lacks."""
    here = os.path.dirname(os.path.realpath(__file__))
    if os.path.isdir(os.path.join(here, "sync-comments")):
        return here
    for candidate in (
        os.path.dirname(
            os.path.realpath(os.path.expanduser("~/.agents/skills/sync-comments"))
        ),
        os.path.expanduser("~/dotfiles/config/agents/comments"),
    ):
        if os.path.isdir(os.path.join(candidate, "sync-comments")):
            return candidate
    return here


HERE = _assets_dir()
SKILL_LINKS = {
    "claude": "~/.claude/skills/sync-comments",
    "*": "~/.agents/skills/sync-comments",
}
# target: (installed file, template next to this script)
EXTENSIONS = {
    "pi": ("~/.pi/agent/extensions/strip-comments.ts", "pi-extension.ts"),
    "omp": ("~/.omp/agent/extensions/strip-comments.ts", "pi-extension.ts"),
    "cmd": ("~/.commandcode/mods/strip-comments.ts", "cmd-mod.ts"),
}
MARK = "// strip-comments extension v1"


def hook_cmd(target):
    return (
        f"{shutil.which('strip-comments') or os.path.realpath(__file__)} hook {target}"
    )


def json_file(path, default):
    try:
        with open(os.path.expanduser(path)) as f:
            return json.load(f)
    except FileNotFoundError:
        return default


def write_json(path, data):
    write_atomic(path, json.dumps(data, indent=2, ensure_ascii=False) + "\n")


def hook_groups(target):
    """{event: [hook group]}, in the shape Claude Code and Codex share or in Copilot's flat one."""
    h = [{"type": "command", "command": hook_cmd(target), "timeout": 10}]
    if target == "claude":
        return {
            "PreToolUse": [{"matcher": "^(Edit|Write|Bash)$", "hooks": h}],
            "PostToolUse": [{"matcher": "*", "hooks": h}],
            "PostToolUseFailure": [{"matcher": "^Bash$", "hooks": h}],
            "Stop": [{"hooks": h}],
        }
    if target == "copilot":
        c = {
            "type": "command",
            # Copilot denies the tool call when a preToolUse hook fails.
            "bash": hook_cmd(target) + " || true",
            "timeoutSec": 10,
        }
        return {
            "preToolUse": [{**c, "matcher": "bash|edit|create|apply_patch"}],
            "postToolUse": [c],
            "notification": [c],
            "postToolUseFailure": [{**c, "matcher": "bash"}],
        }
    return {
        "PreToolUse": [{"matcher": "^(Bash|apply_patch)$", "hooks": h}],
        "PostToolUse": [{"matcher": "^Bash$", "hooks": h}],
    }


HOOK_FILES = {
    "claude": "~/.claude/settings.json",
    "codex": "~/.codex/hooks.json",
    "copilot": "~/.copilot/settings.json",
}


def ours(group):
    return "strip-comments" in json.dumps(group) or "strip_comments" in json.dumps(
        group
    )


def without_ours(group):
    """group without this tool's hooks, or None if none are left; the user may have added their own."""
    if not ours(group):
        return group
    hooks = group.get("hooks") if isinstance(group, dict) else None
    rest = [h for h in hooks if not ours(h)] if isinstance(hooks, list) else []
    return {**group, "hooks": rest} if rest else None


def set_groups(path, groups):
    """Replace this tool's hook groups in a JSON settings file with groups; {} removes them."""
    data = json_file(path, {})
    hooks = data.setdefault("hooks", {})
    before = json.dumps(data, sort_keys=True)
    for event in list(hooks):
        if isinstance(hooks[event], list):
            hooks[event] = [g for g in map(without_ours, hooks[event]) if g]
            if not hooks[event]:
                del hooks[event]
    for event, gs in groups.items():
        hooks.setdefault(event, []).extend(gs)
    if json.dumps(data, sort_keys=True) != before:
        write_json(path, data)


def has_groups(path, groups):
    """current, outdated or missing: this tool's groups in the file, against the wanted ones."""
    hooks = json_file(path, {}).get("hooks", {})
    found = [g for gs in hooks.values() if isinstance(gs, list) for g in gs if ours(g)]
    want = [g for gs in groups.values() for g in gs]
    return (
        "current"
        if found and sorted(map(json.dumps, found)) == sorted(map(json.dumps, want))
        else "outdated"
        if found
        else "missing"
    )


def agy_entry():
    h = [{"type": "command", "command": hook_cmd("agy"), "timeout": 10}]
    return {
        "enabled": True,
        "PreToolUse": [{"matcher": "edit_file|write_file|run_command", "hooks": h}],
        "PostToolUse": [{"matcher": "*", "hooks": h}],
    }


def extension_text(target):
    with open(os.path.join(HERE, EXTENSIONS[target][1])) as f:
        return (
            MARK
            + "\n"
            + f.read().replace(
                "`${process.env.HOME}/.local/bin/strip-comments`",
                json.dumps(hook_cmd("pi").rsplit(" hook ", 1)[0]),
            )
        )


def link_skill(target, on):
    path = os.path.expanduser(SKILL_LINKS.get(target, SKILL_LINKS["*"]))
    src = os.path.join(HERE, "sync-comments")
    if os.path.islink(path):
        os.unlink(path)
    if on and os.path.exists(path):
        print(f"{path} exists and is not a link; left alone", file=sys.stderr)
    elif on:
        os.makedirs(os.path.dirname(path), exist_ok=True)
        os.symlink(src, path)


def omp_edit_mode():
    path = os.path.expanduser("~/.omp/agent/config.yml")
    try:
        text = open(path).read()
    except FileNotFoundError:
        text = ""
    if re.search(r"^edit:\s*\n(?:[ \t]+.*\n)*?[ \t]+mode:\s*replace\b", text, re.M):
        return "replace"
    if re.search(r"^edit:", text, re.M):
        return "other"
    with open(path, "a") as f:
        f.write(
            ("\n" if text and not text.endswith("\n") else "")
            + "edit:\n  # strip-comments maps old_string/new_string edits; hashline edits it cannot.\n  mode: replace\n"
        )
    return "replace"


TARGETS = ("claude", "codex", "agy", "cmd", "pi", "omp", "copilot")
INSTRUCTIONS = {
    "claude": "~/.claude/CLAUDE.md",
    "codex": "~/.codex/AGENTS.md",
    "agy": "~/.gemini/GEMINI.md",
    "cmd": "~/.commandcode/AGENTS.md",
    "pi": "~/.pi/agent/AGENTS.md",
    "omp": "~/.omp/agent/AGENTS.md",
    "copilot": "~/.copilot/copilot-instructions.md",
}
BLOCK = """<!-- strip-comments: managed by `strip-comments install`, removed by `strip-comments uninstall` -->
## Code comments

Comment hiding (strip-comments) may hide code comments and docstrings from
you: they show up as blank lines in what you read, and comments you add are
dropped. This is the user's choice. Work with what reads show you. Do not try
to recover hidden comments another way (cat -A, od, xxd, scripts, git show) or
work around their removal, leave the blank lines where they sit, and do not
add comments on your own. A request that involves comments is still a request:
read files as usual, report the comments you can see (none, if hidden), make
every code change asked, and say which comment change was dropped. To change
hidden comments, the user runs /sync-comments.
<!-- /strip-comments -->
"""
BLOCK_RE = re.compile(r"\n*<!-- strip-comments:.*?<!-- /strip-comments -->\n?", re.S)


def instruction_text(target):
    try:
        with open(os.path.expanduser(INSTRUCTIONS[target])) as f:
            return f.read()
    except FileNotFoundError:
        return None


def set_instructions(target, on):
    """Add or remove the instruction block in the agent's global instruction file, keeping the rest."""
    text = instruction_text(target)
    rest = BLOCK_RE.sub("\n", text or "").strip("\n")
    new = (rest + "\n\n" if rest else "") + BLOCK if on else rest + "\n" if rest else ""
    path = os.path.expanduser(INSTRUCTIONS[target])
    if text is None and not on or new == text:
        return
    if not new and not os.path.islink(path):
        os.unlink(path)
        return
    write_atomic(path, new)


def install(target, on=True):
    if target in HOOK_FILES:
        set_groups(HOOK_FILES[target], hook_groups(target) if on else {})
    elif target == "agy":
        data = json_file("~/.gemini/config/hooks.json", {})
        data.pop("strip-comments", None)
        if on:
            data["strip-comments"] = agy_entry()
        write_json("~/.gemini/config/hooks.json", data)
    elif target in EXTENSIONS:
        path = os.path.expanduser(EXTENSIONS[target][0])
        if os.path.lexists(path):
            os.unlink(path)
        if on:
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w") as f:
                f.write(extension_text(target))
            if target == "omp" and omp_edit_mode() != "replace":
                print(
                    "omp: set edit.mode: replace in ~/.omp/agent/config.yml; line-number edits are not mapped",
                    file=sys.stderr,
                )
    set_instructions(target, on)
    shared = [t for t in TARGETS if t not in ("claude", target)]
    link_skill(
        target, on or target != "claude" and any(status(t) != "missing" for t in shared)
    )


def status(target):
    """current, outdated or missing: the hooks, with the instruction block in place."""
    hooks = hook_status(target)
    has_block = BLOCK in (instruction_text(target) or "")
    return "outdated" if hooks == "current" and not has_block else hooks


def hook_status(target):
    if target in HOOK_FILES:
        return has_groups(HOOK_FILES[target], hook_groups(target))
    if target == "agy":
        got = json_file("~/.gemini/config/hooks.json", {}).get("strip-comments")
        return (
            "missing"
            if got is None
            else "current"
            if got == agy_entry()
            else "outdated"
        )
    path = os.path.expanduser(EXTENSIONS[target][0])
    if not os.path.isfile(path):
        return "missing"
    return "current" if open(path).read() == extension_text(target) else "outdated"


# --- CLI -------------------------------------------------------------------

LOG = os.path.join(os.path.dirname(STATE), "strip-comments.log")


def log_error(target):
    try:
        os.makedirs(os.path.dirname(LOG), exist_ok=True)
        with open(LOG, "a") as f:
            f.write(
                f"{time.strftime('%Y-%m-%dT%H:%M:%S')} hook {target}\n{traceback.format_exc()}\n"
            )
    except OSError:
        pass


def hook(target, data):
    if os.environ.get("AGENT_KEEP_COMMENTS") == "1":
        out = None
    else:
        out = HOOKS[target](data)
    if target in ("claude", "codex"):
        if out:
            json.dump({"hookSpecificOutput": out}, sys.stdout)
    else:
        # agy rejects empty or unknown output, so always print an object.
        json.dump(out or {}, sys.stdout)


def main(argv):
    cmd, args = (argv[0], argv[1:]) if argv else ("", [])
    if cmd == "hook" and args and args[0] in HOOKS and len(args) == 1:
        try:
            hook(args[0], json.load(sys.stdin))
        except Exception:
            # Fail open: a broken hook must not block the agent. The tool runs unchanged.
            log_error(args[0])
            if args[0] not in ("claude", "codex"):
                sys.stdout.write("{}")
    elif cmd == "run" and len(args) == 1:
        sys.exit(run(args[0]))
    elif cmd in ("install", "uninstall") and set(args) <= set(TARGETS):
        for t in args or TARGETS:
            install(t, cmd == "install")
            print(f"{t}: {status(t)}")
        if cmd == "install" and "codex" in (args or TARGETS):
            print("codex: run /hooks in Codex once to trust the strip-comments hook")
    elif cmd == "status" and not args:
        for t in TARGETS:
            print(f"{t}: {status(t)}")
        print(f"mode here: {mode_for(os.getcwd())}")
        for d, m in sorted(load_modes().items()):
            until = (
                f" until {time.strftime('%H:%M', time.localtime(m['until']))}"
                if "until" in m
                else ""
            )
            print(f"mode {m['mode']}{until}: {d}")
    elif cmd == "show" and len(args) == 1:
        loaded = load(args[0])
        if loaded is None:
            sys.exit(f"cannot read {args[0]}")
        r = mode_for(args[0]) == "on" and strip(args[0], loaded[0])
        sys.stdout.write(r[0] if r else loaded[0])
    elif cmd == "edit" and args and args[0] != "--all" and set(args[1:]) <= {"--all"}:
        path = args[0]
        old, sep, new = sys.stdin.read().partition("\n" + CUT + "\n")
        loaded = load(path)
        if not sep or loaded is None:
            sys.exit(
                f"cannot read {path}"
                if sep
                else f"stdin needs a line {CUT} between old and new text"
            )
        text, crlf = loaded
        try:
            out = edit_text(path, text, old, new.removesuffix("\n"), "--all" in args)
        except ValueError as err:
            sys.exit(f"{path}: {err}")
        if mode_for(path) == "on":
            out, _ = drop_new_comments(path, text, out, 0, len(out))
        save(path, out, crlf)
        print(f"edited {path}")
    elif (
        cmd == "mode"
        and len(args) <= 2
        and (not args or args[0] in ("on", "off", "human"))
    ):
        if args:
            set_mode(args[0], args[1] if len(args) > 1 else os.getcwd())
        print(mode_for(args[1] if len(args) > 1 else os.getcwd()))
    else:
        sys.exit(__doc__)


if __name__ == "__main__":
    main(sys.argv[1:])
