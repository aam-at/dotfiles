#!/usr/bin/env -S uv run --script --quiet
# /// script
# requires-python = ">=3.11"
# dependencies = ["pygments", "tree-sitter-language-pack>=0.13,<1"]
# ///
"""Self-check for strip_comments.py: ./test_strip_comments.py (Pygments only: python3 test_strip_comments.py)"""

import json
import os
import random
import subprocess
import sys
import tempfile
import time

TMP = tempfile.mkdtemp()
os.environ["XDG_STATE_HOME"] = TMP  # isolated mode state
os.environ.pop("AGENT_KEEP_COMMENTS", None)
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from strip_comments import (
    CUT,
    agy_hook,
    claude_hook,
    codex_hook,
    diff_lines,
    drop_new_comments,
    copilot_hook,
    edit_text,
    full_edit,
    narrow,
    pi_hook,
    quiet_edits,
    read_only,
    scrub,
    set_mode,
    strip,
)  # noqa: E402

HOOK = os.path.join(os.path.dirname(os.path.abspath(__file__)), "strip_comments.py")

# ext -> (source, comment fragments that must vanish, code fragments that must stay)
CASES = {
    "py": (
        "#!/usr/bin/env python3\n"
        '"""Module doc."""\n'
        "import os  # noqa: F401\n"
        "\n"
        "def f(x):\n"
        '    """Doc of f."""\n'
        "    # explain\n"
        '    url = "http://a#b"  # trailing\n'
        "    return x + 1\n",
        ["Module doc", "Doc of f", "explain", "trailing"],
        [
            "#!/usr/bin/env python3",
            "# noqa: F401",
            'url = "http://a#b"',
            "return x + 1",
        ],
    ),
    "c": (
        "#include <stdio.h>  /* io */\n"
        "#define N 4\n"
        "/* block\n"
        "   comment */\n"
        "int add(int a, int b) {\n"
        "    // sum\n"
        "    return a + b; // trailing\n"
        "}\n"
        'const char *s = "/* not a comment */";\n',
        ["block", "sum", "trailing"],
        ["#include <stdio.h>", "#define N 4", "return a + b;", '"/* not a comment */"'],
    ),
    "cpp": (
        "#include <vector>\n"
        "/// Doxygen doc\n"
        "template <typename T>\n"
        "T twice(T x) {\n"
        "    return x * 2; // double\n"
        "}\n"
        'auto u = "// keep me";\n',
        ["Doxygen", "double"],
        ["#include <vector>", "return x * 2;", '"// keep me"'],
    ),
    "cu": (
        "#include <cuda_runtime.h>\n"
        "// kernel doc\n"
        "__global__ void scale(float *x, int n) {\n"
        "    int i = blockIdx.x * blockDim.x + threadIdx.x; /* idx */\n"
        "    if (i < n) x[i] *= 2.0f;\n"
        "}\n",
        ["kernel doc", "idx"],
        ["__global__ void scale", "threadIdx.x;", "x[i] *= 2.0f;"],
    ),
    "yaml": (
        "# yaml-language-server: $schema=x.json\n"
        "# top comment\n"
        "name: demo  # trailing\n"
        'url: "http://a#b"\n'
        "list:\n"
        "  # item note\n"
        "  - a\n",
        ["top comment", "trailing", "item note"],
        ["yaml-language-server", "name: demo", 'url: "http://a#b"', "  - a"],
    ),
    "tex": (
        "% !TEX program = lualatex\n"
        "\\documentclass{article}\n"
        "% preamble note\n"
        "\\begin{document}\n"
        "Price is 5\\% off. % trailing\n"
        "\\end{document}\n",
        ["preamble note", "trailing"],
        ["!TEX program", "\\documentclass{article}", "Price is 5\\% off."],
    ),
}


def tmpfile(ext, text, newline=None):
    fd, path = tempfile.mkstemp(suffix="." + ext, dir=TMP)
    with os.fdopen(fd, "w", newline=newline) as f:
        f.write(text)
    return path


def read_view(path, text):
    resp = {
        "type": "text",
        "file": {
            "filePath": path,
            "content": text.rstrip("\n"),
            "numLines": text.count("\n"),
            "startLine": 1,
            "totalLines": text.count("\n") + 1,
        },
    }
    out = claude_hook(
        {"hook_event_name": "PostToolUse", "tool_name": "Read", "tool_response": resp}
    )
    return out["updatedToolOutput"]["file"]["content"]


def write_hook(path, content):
    out = claude_hook(
        {
            "hook_event_name": "PreToolUse",
            "tool_name": "Write",
            "tool_input": {"file_path": path, "content": content},
        }
    )
    return out["updatedInput"]["content"] if out else content


def edit_hook(path, old, new):
    out = claude_hook(
        {
            "hook_event_name": "PreToolUse",
            "tool_name": "Edit",
            "tool_input": {"file_path": path, "old_string": old, "new_string": new},
        }
    )
    return out["updatedInput"]["new_string"] if out else new


def cli(*args, stdin=""):
    return subprocess.run(
        [sys.executable, HOOK, *args],
        input=stdin,
        text=True,
        capture_output=True,
        env={**os.environ, "XDG_STATE_HOME": TMP},
    )


def shell_hook(cmd, stdout):
    out = claude_hook(
        {
            "hook_event_name": "PostToolUse",
            "tool_name": "Bash",
            "cwd": TMP,
            "tool_input": {"command": cmd},
            "tool_response": {"stdout": stdout, "stderr": ""},
        }
    )
    return out["updatedToolOutput"]["stdout"] if out else stdout


for ext, (src, gone, stay) in CASES.items():
    path = tmpfile(ext, src)
    view = read_view(path, src)
    vlines = view.split("\n")
    assert len(vlines) == len(src.rstrip("\n").split("\n")), (
        ext,
        "line numbers shifted",
    )
    for c in gone:
        assert c not in view, (ext, c, view)
    for c in stay:
        assert c in view, (ext, c, view)

    # Edit one stripped code line: its trailing comment and every other comment survive.
    target = next(ln for ln in vlines if stay[-1] in ln)
    edited = edit_text(path, src, target, target + " ")
    assert edited != src and all(c in edited for c in gone[:-1]), (ext, edited)

    # Edit spanning a hidden comment line.
    i = next(
        k
        for k, ln in enumerate(vlines)
        if ln == ""
        and src.split("\n")[k].strip()
        and vlines[k - 1].strip()
        and vlines[k + 1].strip()
    )
    span = "\n".join(vlines[i - 1 : i + 2])
    edited = edit_text(
        path, src, span, span.replace(vlines[i + 1], vlines[i + 1] + " ")
    )
    assert src.split("\n")[i] in edited, (ext, "hidden comment lost", edited)

    # Deleting the blank stand-in of a hidden comment keeps the comment.
    edited = edit_text(path, src, span, "\n".join([vlines[i - 1], vlines[i + 1]]))
    assert edited == src, (ext, "deleting a stand-in lost a comment", edited)

    # Write of the unchanged stripped view restores the file exactly.
    assert write_hook(path, view + "\n") == src, ext

    # Shell reads show the stripped view: cat, cat -n, and grep -n with a path.
    assert shell_hook(f"cat {path}", src.rstrip("\n")) == view, (ext, "cat leaked")
    numbered = "\n".join(
        f"{n:6}\t{ln}" for n, ln in enumerate(src.rstrip("\n").split("\n"), 1)
    )
    shown = shell_hook(f"cat -n {path}", numbered)
    assert all(c not in shown for c in gone), (ext, "cat -n leaked", shown)
    grep = "\n".join(
        f"{path}:{n}:{ln}" for n, ln in enumerate(src.split("\n"), 1) if ln
    )
    shown = shell_hook(f"grep -rn . {TMP}", grep)
    assert all(c not in shown for c in gone) and stay[-1] in shown, (
        ext,
        "grep leaked",
        shown,
    )
    # Output that reformats lines still loses the comment text.
    shown = shell_hook(f"cat -A {path}", "\n".join(ln + "$" for ln in src.split("\n")))
    assert all(c not in shown for c in gone) and stay[-1] in shown, (
        ext,
        "cat -A leaked",
        shown,
    )
    shown = shell_hook(f"python3 -c 'print(open(\"{path}\").read())'", src)
    assert all(c not in shown for c in gone), (ext, "python print leaked", shown)
    os.unlink(path)

# Comments the agent adds are dropped; existing ones and directives are kept.
p = tmpfile("py", "x = 1  # human\n")
assert edit_hook(p, "x = 1", "# agent note\nx = 2  # agent trailing") == "x = 2"
assert edit_hook(p, "x = 1", "x = 2  # type: ignore") == "x = 2  # type: ignore"
assert write_hook(p, "x = 1\n# agent\ny = 2\n") == "x = 1  # human\ny = 2\n"

# Write that already carries the real comments is taken as written, minus new comments.
p = tmpfile("py", CASES["py"][0])
assert write_hook(p, CASES["py"][0] + "x = 2\n") == CASES["py"][0] + "x = 2\n"

# The edit command, as the model runs it from a shell; replace_all; CRLF files.
p = tmpfile("c", CASES["c"][0])
old = "int add(int a, int b) {\n\n    return a + b;\n"
r = cli("edit", p, stdin=old + CUT + "\n" + old.replace("a + b", "b + a"))
assert r.returncode == 0, r.stderr
assert open(p).read() == CASES["c"][0].replace("return a + b;", "return b + a;")
r = cli("edit", p, stdin="nope\n" + CUT + "\nx\n")
assert r.returncode == 1 and "found 0 times" in r.stderr
p = tmpfile("py", "a = 1  # one\nb = 1  # two\n", newline="")
assert cli("edit", p, stdin="= 1\n" + CUT + "\n= 2\n").returncode == 1
assert cli("edit", p, "--all", stdin="1\n" + CUT + "\n2\n").returncode == 0
assert open(p).read() == "a = 2  # one\nb = 2  # two\n", open(p).read()
crlf = "x = 1  # keep\r\n# note\r\ny = 2\r\n"
p = tmpfile("py", crlf, newline="")
assert cli("show", p).stdout == "x = 1\n\ny = 2\n"
assert (
    cli("edit", p, stdin="x = 1\n\ny = 2\n" + CUT + "\nx = 1\n\ny = 3\n").returncode
    == 0
)
assert open(p, newline="").read() == crlf.replace("y = 2", "y = 3")

# Modes: off and human show comments and let the agent write them.
d = tempfile.mkdtemp(dir=TMP)
p = os.path.join(d, "m.py")
open(p, "w").write("x = 1  # c\n")
assert (
    cli("mode", "off", d).stdout.strip() == "off"
    and cli("show", p).stdout == "x = 1  # c\n"
)
set_mode("human", d)
assert edit_hook(p, "x = 1", "x = 2  # new") == "x = 2  # new"
set_mode("on", d)
assert cli("show", p).stdout == "x = 1\n"

# Any other Claude tool (MCP, LSP, subagents): every string in its output is scrubbed.
src = CASES["py"][0]
p = tmpfile("py", src)
mcp = [{"type": "text", "text": src}]
out = claude_hook(
    {
        "hook_event_name": "PostToolUse",
        "tool_name": "mcp__fs__read",
        "cwd": TMP,
        "tool_input": {"path": p},
        "tool_response": mcp,
    }
)
assert "Doc of f" not in str(out["updatedToolOutput"]) and "return x + 1" in str(
    out["updatedToolOutput"]
)

# Codex: only plain reader pipelines are rewritten (they are auto-approved).
for c in [
    "cat a.py",
    "cat -n a.py | head -5",
    "sed -n '1,20p' a.py",
    "grep -rn 'a|b' src 2>/dev/null",
    "rg -n foo . 2>&1",
]:
    assert read_only(c), c
for c in [
    "cat a.py > b.py",
    "cat a.py; rm b",
    "sed -i s/a/b/ a.py",
    "sed -n '1e rm x' a.py",
    "rg --pre sh foo",
    "tail -f log",
    "cat $(ls)",
    "python3 a.py",
    "cat a.py && rm a.py",
    "cat a.py\nrm -rf x",
    "cat a.py\r\nrm x",
    "sort -o b.py a.py",
    "sort --compress-program=sh a.py",
    "uniq a.py b.py",
]:
    assert not read_only(c), c
out = codex_hook(
    {"tool_name": "Bash", "cwd": TMP, "tool_input": {"command": f"cat {p}"}}
)
r = subprocess.run(
    out["updatedInput"]["command"],
    shell=True,
    capture_output=True,
    text=True,
    cwd=TMP,
    env={**os.environ, "XDG_STATE_HOME": TMP},
)
assert (
    out["permissionDecision"] == "allow"
    and "Doc of f" not in r.stdout
    and "return x + 1" in r.stdout
), r

# Codex apply_patch written against the stripped view applies to the real file.
real = "def f(x):\n    # why\n    y = x  # tail\n    return y\n"
p = patch_file = tmpfile("py", real)
patch = (
    f"*** Begin Patch\n*** Update File: {p}\n@@\n def f(x):\n \n-    y = x\n+    y = x + 1\n+    # agent\n"
    "     return y\n*** End Patch"
)
out = codex_hook(
    {"tool_name": "apply_patch", "cwd": TMP, "tool_input": {"command": patch}}
)
new = out["updatedInput"]["command"]
assert (
    "-    y = x  # tail\n+    y = x + 1  # tail" in new
    and "     # why" in new
    and "agent" not in new
), new
outside = codex_hook(
    {
        "tool_name": "apply_patch",
        "cwd": "/nowhere",
        "workspace_roots": ["/nowhere"],
        "tool_input": {"command": patch},
    }
)
assert outside is None, "patches outside the workspace must not be auto-approved"

# agy: read_file and run_command results are scrubbed; edit_file and write_file are mapped.
res = "Showing lines 1-4 of 4\n" + real.rstrip("\n")
out = agy_hook(
    {
        "hookEventName": "PostToolUse",
        "cwd": TMP,
        "toolCall": {"name": "read_file", "args": {"Path": p}},
        "result": res,
    }
)
assert "why" not in out["overwriteResult"] and "tail" not in out["overwriteResult"], out
call = {
    "name": "edit_file",
    "args": {
        "Path": p,
        "Target": "def f(x):\n\n    y = x",
        "Replacement": "def f(x):\n\n    y = 2",
    },
}
out = agy_hook(
    {
        "hookEventName": "PreToolUse",
        "cwd": TMP,
        "workspacePaths": [TMP],
        "toolCall": call,
    }
)
o = out["overwrite"]
assert o["Target"] == real and o["Replacement"] == real.replace("y = x", "y = 2"), out
assert (
    agy_hook(
        {
            "hookEventName": "PreToolUse",
            "cwd": TMP,
            "toolCall": {"name": "read_file", "args": {"Path": p}},
        }
    )
    == {}
)

# pi (edits[]) and omp (old_string) edits, and tool results.
out = pi_hook(
    {
        "event": "tool_call",
        "tool": "edit",
        "cwd": TMP,
        "input": {
            "path": p,
            "edits": [{"oldText": "def f(x):\n\n", "newText": "def g(x):\n\n"}],
        },
    }
)
assert out["input"]["edits"][0]["newText"] == real.replace("def f", "def g"), out
out = pi_hook(
    {
        "event": "tool_call",
        "tool": "edit",
        "cwd": TMP,
        "input": {
            "path": p,
            "old_string": "return y",
            "new_string": "return y  # agent",
        },
    }
)
assert "input" not in out and "comments" in out["block"], out
assert (
    pi_hook(
        {
            "event": "tool_call",
            "tool": "edit",
            "cwd": TMP,
            "input": {"path": p, "old_string": "return y", "new_string": "return 0"},
        }
    )
    == {}
)
out = pi_hook(
    {
        "event": "tool_result",
        "tool": "read",
        "cwd": TMP,
        "input": {"path": p + ":raw"},
        "text": real,
    }
)
assert "why" not in out["text"] and "return y" in out["text"], out

# Shell commands that write a file: comments they add are dropped afterwards.
p = tmpfile("py", "x = 1  # human\n")
cmd = f"python3 -c \"open('{p}', 'a').write('# agent\\ny = 2  # agent2\\n')\""
claude_hook(
    {
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "tool_use_id": "t1",
        "cwd": TMP,
        "tool_input": {"command": cmd},
    }
)
subprocess.run(cmd, shell=True, check=True)
claude_hook(
    {
        "hook_event_name": "PostToolUse",
        "tool_name": "Bash",
        "tool_use_id": "t1",
        "cwd": TMP,
        "tool_input": {"command": cmd},
        "tool_response": {"stdout": "", "stderr": ""},
    }
)
assert open(p).read() == "x = 1  # human\ny = 2\n", open(p).read()

# A changed line keeps its mid-line, leading and trailing comments where the code around them is unchanged.
p = tmpfile("c", "int x = /* why */ f(a, b); // tail\n/* lead */ int y = 1;\n")
assert (
    edit_text(p, open(p).read(), "int x = f(a, b);", "int x = f(a, c);")
    == "int x = /* why */ f(a, c); // tail\n/* lead */ int y = 1;\n"
)
assert edit_text(p, open(p).read(), "int y = 1;", "int y = 2;").endswith(
    "/* lead */ int y = 2;\n"
)

# A snapshot in an old format, or with no after-hook, is ignored and later pruned.
from strip_comments import SNAPS, after_shell, prune_snapshots, snap_path  # noqa: E402

os.makedirs(SNAPS, exist_ok=True)
open(snap_path("old"), "w").write('{"/x.py": "x = 1\\n"}')
after_shell("old")
assert not os.path.exists(snap_path("old"))
open(snap_path("stale"), "w").write("{}")
os.utime(snap_path("stale"), (0, 0))
prune_snapshots()
assert not os.path.exists(snap_path("stale"))

# A shell command that restores human comments (git checkout, cp) keeps them; only typed ones go.
p = tmpfile("py", "x = 1\n")
backup = tmpfile("py", "# human, from git\nx = 1  # kept\n")
cmd = f"cp {backup} {p}"
claude_hook(
    {
        "hook_event_name": "PreToolUse",
        "tool_name": "Bash",
        "tool_use_id": "t2",
        "cwd": TMP,
        "tool_input": {"command": cmd},
    }
)
subprocess.run(cmd, shell=True, check=True)
claude_hook(
    {
        "hook_event_name": "PostToolUse",
        "tool_name": "Bash",
        "tool_use_id": "t2",
        "cwd": TMP,
        "tool_input": {"command": cmd},
        "tool_response": {"stdout": "", "stderr": ""},
    }
)
assert open(p).read() == "# human, from git\nx = 1  # kept\n", open(p).read()

# A file that opens with a docstring or comment survives a Write of its view (the start-of-file case).
for src in ['"""Doc."""\nx = 1\n', "# head\nx = 1\n", "x = 1\n# tail without newline"]:
    p = tmpfile("py", src)
    view = shell_hook(f"cat {p}", src)
    assert (
        write_hook(
            p, view if view.endswith("\n") or not src.endswith("\n") else view + "\n"
        )
        == src
    ), (src, view)

# Writes are atomic, follow symlinks and keep permissions.
target = tmpfile("py", "x = 1  # c\n")
os.chmod(target, 0o751)
link = os.path.join(TMP, "link.py")
os.symlink(target, link)
assert cli("edit", link, stdin="x = 1\n" + CUT + "\nx = 2\n").returncode == 0
assert (
    os.path.islink(link)
    and open(target).read() == "x = 2  # c\n"
    and os.stat(target).st_mode & 0o777 == 0o751
)
assert not [f for f in os.listdir(TMP) if f.endswith(".tmp")], (
    "temporary file left behind"
)

# A broken hook input fails open: no output that changes the tool call, exit 0, error logged.
for target_name, expect in [
    ("claude", ""),
    ("codex", ""),
    ("agy", "{}"),
    ("cmd", "{}"),
    ("copilot", "{}"),
]:
    r = cli("hook", target_name, stdin="not json")
    assert r.returncode == 0 and r.stdout == expect, (target_name, r)
assert "hook cmd" in open(os.path.join(TMP, "strip-comments.log")).read()

# run keeps the exit code, scrubs stderr too, and shows a prompt that has no newline yet.
p = tmpfile("py", "x = 1  # secret\n")
r = cli("run", f"cat {p}; cat {p} >&2; printf 'Name? '; exit 3")
assert (
    r.returncode == 3
    and "secret" not in r.stdout + r.stderr
    and r.stdout.endswith("Name? ")
), r
r = subprocess.Popen(
    [sys.executable, HOOK, "run", "printf 'Name? '; read n; echo hi $n"],
    stdin=subprocess.PIPE,
    stdout=subprocess.PIPE,
    env={**os.environ, "XDG_STATE_HOME": TMP},
)
assert r.stdout.read(6) == b"Name? ", "prompt held back until a newline"
r.stdin.write(b"bob\n")
r.stdin.close()
assert r.stdout.read() == b"hi bob\n" and r.wait() == 0

# install, status and uninstall write each agent's own config, keeping what else is there.
home = tempfile.mkdtemp(dir=TMP)
os.makedirs(f"{home}/.codex")
open(f"{home}/.codex/hooks.json", "w").write(
    '{"hooks": {"SessionStart": [{"hooks": [{"type": "command", "command": "herdr"}]}]}}'
)
os.makedirs(f"{home}/.copilot")
copilot_settings = {
    "showReasoning": False,
    "hooks": {"SessionStart": [{"type": "command", "bash": "herdr"}]},
}
with open(f"{home}/.copilot/settings.json", "w") as f:
    json.dump(copilot_settings, f)
os.makedirs(f"{home}/.claude")
open(f"{home}/.claude/CLAUDE.md", "w").write("@RTK.md\n")
env = {**os.environ, "HOME": home, "XDG_STATE_HOME": TMP}
r = subprocess.run(
    [sys.executable, HOOK, "install"], env=env, capture_output=True, text=True
)
assert r.returncode == 0 and r.stdout.count(": current") == 7, r
assert "herdr" in open(f"{home}/.codex/hooks.json").read() and os.path.islink(
    f"{home}/.agents/skills/sync-comments"
)
claude_md = open(f"{home}/.claude/CLAUDE.md").read()
assert (
    claude_md.startswith("@RTK.md\n\n") and claude_md.count("## Code comments") == 1
), claude_md
assert "/sync-comments" in open(f"{home}/.codex/AGENTS.md").read()
r = subprocess.run(
    [sys.executable, HOOK, "install"], env=env, capture_output=True, text=True
)
assert open(f"{home}/.claude/CLAUDE.md").read() == claude_md, (
    "install twice adds the block twice"
)
r = subprocess.run(
    [sys.executable, HOOK, "uninstall", "codex"],
    env=env,
    capture_output=True,
    text=True,
)
assert (
    "codex: missing" in r.stdout and "herdr" in open(f"{home}/.codex/hooks.json").read()
), r
assert os.path.islink(f"{home}/.agents/skills/sync-comments"), (
    "skill still used by agy, cmd, pi, omp"
)
r = subprocess.run(
    [sys.executable, HOOK, "uninstall"], env=env, capture_output=True, text=True
)
assert r.stdout.count(": missing") == 7 and not os.path.lexists(
    f"{home}/.agents/skills/sync-comments"
), r
assert json.load(open(f"{home}/.copilot/settings.json")) == copilot_settings
assert not os.path.exists(f"{home}/.copilot/copilot-instructions.md")
assert open(f"{home}/.claude/CLAUDE.md").read() == "@RTK.md\n" and not os.path.exists(
    f"{home}/.codex/AGENTS.md"
)


# An agent comment next to a human one is dropped; the human one stays.
src = "def add(a, b):\n    return a + b  # tail\n"
for new in (
    "    # agent\n    return b + a\n",
    "    return b + a  # agent\n",
):
    p = tmpfile("py", src)
    _, final = full_edit(p, [("    return a + b\n", new)], False)
    assert final == src.replace("a + b", "b + a"), (new, final)


def native(patch):
    """What Copilot's own apply_patch makes of a patch: old text matched as a plain substring."""
    files, text, at = {}, None, 0
    hunks = []
    for line in patch.split("\n"):
        if line.startswith("*** Update File: "):
            with open(line.split(": ", 1)[1]) as f:
                hunks.append([line.split(": ", 1)[1], f.read(), []])
        elif line.startswith("@@"):
            hunks[-1][2].append([line[3:], [], []])
        elif not line.startswith("***") and line:
            if line[0] in " -":
                hunks[-1][2][-1][1].append(line[1:])
            if line[0] in " +":
                hunks[-1][2][-1][2].append(line[1:])
    for path, text, edits in hunks:
        at = 0
        for anchor, old, new in edits:
            old, new = "\n".join(old), "\n".join(new)
            at = text.index(anchor, at) + len(anchor) if anchor else at
            at = text.index(old, at)
            text = text[:at] + new + text[at + len(old) :]
        files[path] = text
    return files


def copilot(tool, args, **extra):
    return copilot_hook(
        {"toolName": tool, "toolArgs": args, "toolCallId": "cp", "cwd": TMP, **extra}
    )


p = tmpfile("py", real)
result = {"resultType": "success", "textResultForLlm": real}
out = copilot("view", {"path": p}, toolResult=result)["modifiedResult"]
assert out["resultType"] == "success" and "return y" in out["textResultForLlm"], out
assert not any(c in out["textResultForLlm"] for c in ("why", "tail")), out
result = {"resultType": "success", "textResultForLlm": f"{p}:3:    y = x  # tail"}
out = copilot("rg", {"pattern": "y", "paths": p}, toolResult=result)
assert out["modifiedResult"]["textResultForLlm"] == f"{p}:3:    y = x", out
out = copilot(
    "edit",
    {
        "path": p,
        "old_str": "def f(x):\n\n    y = x",
        "new_str": "def f(x):\n\n    y = 2",
    },
)
args = out["modifiedArgs"]
assert real.count(args["old_str"]) == 1 and "why" not in args["old_str"], out
assert real.replace(args["old_str"], args["new_str"]) == real.replace("y = x", "y = 2")
for before, after in [
    ("a = 1\nb = 1\na = 1\n", "a = 1\nb = 1\na = 2\n"),
    ("x\nx\n", "x\nx\nx\n"),
    ("aaa", "aa"),
    ("a = 1\n", ""),
]:
    old, new = narrow(before, after)
    assert old and before.find(old) == before.rfind(old), (before, old)
    assert before.replace(old, new) == after, (before, old, new)
assert copilot("edit", {"path": p, "old_str": "return y", "new_str": "return 0"}) == {}
out = copilot("create", {"path": f"{TMP}/cp_new.py", "file_text": "# agent\nx = 1\n"})
assert out["modifiedArgs"]["file_text"] == "x = 1\n", out
new = copilot("apply_patch", patch.replace(patch_file, p))["modifiedArgs"]
assert native(new)[p] == real.replace("y = x", "y = x + 1"), new
assert not any(c in new for c in ("why", "tail", "agent")), new
for done in ({"toolResult": {"textResultForLlm": ""}}, {"error": "boom"}):
    p = tmpfile("py", "x = 1  # human\n")
    args = {"command": f"printf 'y = 2  # agent\\n' >> {p}"}
    assert copilot("bash", args) == {}
    with open(p, "a") as f:
        f.write("y = 2  # agent\n")
    assert copilot("bash", args, **done) == {}
    assert open(p).read() == "x = 1  # human\ny = 2\n", open(p).read()


# Shell output is scrubbed however the files were reached: git, cd, globs, loops, xargs.
repo = tempfile.mkdtemp(dir=TMP)
hid = "import os\n# ZEBRA one\nx = 1  # ZEBRA two\ny = 2\n"


def put(name, text, newline=None):
    path = os.path.join(repo, name)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", newline=newline) as f:
        f.write(text)
    return path


def shell(cmd):
    return subprocess.run(
        cmd, shell=True, cwd=repo, capture_output=True, text=True, check=True
    ).stdout


def agent_sees(cmd, output=None, **data):
    output = shell(cmd) if output is None else output
    result = {"resultType": "success", "textResultForLlm": output}
    data = {"toolName": "bash", "toolArgs": {"command": cmd}, **data}
    out = copilot_hook({"toolCallId": "s", "cwd": repo, "toolResult": result, **data})
    return out.get("modifiedResult", result)["textResultForLlm"]


put("a.py", hid.replace("ZEBRA", "ZEBRA old"))
put("sub/b.py", hid)
shell(
    "git init -q . && git add -A && git -c user.name=t -c user.email=t@t commit -qm i"
)
put("a.py", hid.replace("y = 2", "y = 3"))
put("code.py", 'name = "x"\nZEB = name\n')
put("doc.py", '"""\nname = "x"\n"""\nq = 1\n')
for cmd in [
    "git --no-pager diff",
    "git log -p",
    "git -C sub show HEAD",
    "git show HEAD:a.py",
    "cd sub && cat b.py",
    "cd sub && grep -n x b.py",
    "cat *.py",
    "for f in sub/*.py; do cat $f; done",
    "grep -rh x .",
    "grep -rhn x .",
    "find . -name '*.py' | xargs cat",
]:
    got = agent_sees(cmd)
    assert "ZEBRA" not in got and "x = 1" in got, (cmd, got)
    p = subprocess.run(
        [sys.executable, HOOK, "run", cmd],
        cwd=repo,
        capture_output=True,
        text=True,
        env={**os.environ, "XDG_STATE_HOME": TMP},
    )
    assert "ZEBRA" not in p.stdout and "x = 1" in p.stdout, (cmd, p)
assert "+y = 3" in agent_sees("git --no-pager diff")
assert 'name = "x"\nZEB = name' in agent_sees("cat code.py doc.py"), (
    "code must stay visible when another file has the same text in a docstring"
)

# Copilot background commands: the file is cleaned only after the command has ended.
bg = put("bg.py", hid)
cmd = "cat bg.py; echo 'q = 1  # agent' >> bg.py"
ids = {"sessionId": "S", "toolCallId": "bg1"}
copilot_hook({"toolName": "bash", "toolArgs": {"command": cmd}, "cwd": repo, **ids})
agent_sees(cmd, "<command started in background with shellId: 7>", **ids)
with open(bg, "a") as f:
    f.write("q = 1  # agent\n")
read = {"toolName": "read_bash", "toolArgs": {"shellId": "7"}, "sessionId": "S"}
got = agent_sees(cmd, hid + "<command with shellId: 7 is still running>", **read)
assert "ZEBRA" not in got and "x = 1" in got, got
assert "agent" in open(bg).read(), "a running command's file must not be touched"
copilot_hook(
    {
        "sessionId": "S",
        "cwd": repo,
        "message": 'Shell command "x" (shellId: 7) has completed successfully.',
        "notification_type": "shell_completed",
    }
)
assert open(bg).read() == hid + "q = 1\n", open(bg).read()
got = agent_sees(cmd, hid + "<shellId: 7 completed with exit code 0>", **read)
assert "ZEBRA" not in got and "x = 1" in got, got
assert os.stat(os.path.join(TMP, "strip-comments-snapshots")).st_mode & 0o077 == 0


def patched(body, *files):
    text = "*** Begin Patch\n"
    for path in files:
        text += f"*** Update File: {path}\n{body}"
    return copilot("apply_patch", text + "*** End Patch\n")


body = "@@\n-x = 1\n+x = 5  # agent\n"
for path in [
    put("eof.py", hid[: hid.index("\ny = 2")]),
    put("crlf.py", hid, newline="\r\n"),
]:
    new = patched(body, path)["modifiedArgs"]
    with open(path) as f:
        assert native(new)[path] == f.read().replace("x = 1", "x = 5"), new
    assert "ZEBRA" not in new and "agent" not in new, new
two = put("two.py", "class A:\n    x = 1  # HA\n\n\nclass B:\n    x = 1  # HB\n")
body = "@@ class B:\n-    x = 1\n+    x = 5\n"
two_after = "class A:\n    x = 1  # HA\n\n\nclass B:\n    x = 5  # HB\n"
new = patched(body, two)["modifiedArgs"]
assert native(new)[two] == two_after and "# H" not in new, new
new = patched(body, put("none.py", hid), two)["modifiedArgs"]
assert "none.py\n@@ class B:\n-    x = 1\n" in new and "# H" not in new, new
new = patched("@@ class A:\n+    z = 0  # agent\n", two)["modifiedArgs"]
want = "class A:\n    z = 0\n    x = 1  # HA\n\n\nclass B:\n    x = 1  # HB\n"
assert native(new)[two] == want and "# H" not in new, new

# Random files and edits: a quiet patch gives the wanted file and never shows a kept comment.
rand = random.Random(1)
quiet = 0
for _ in range(400):
    pool = [
        "a = 1",
        "b = f(a, b)",
        "if a:\n    c = 2",
        "a = 1  # HID x",
        "# HID y",
        "",
        "d = 4  # HID z",
    ]
    was = [rand.choice(pool) for _ in range(rand.randint(1, 9))]
    now = []
    for part in was:
        roll = rand.random()
        if roll < 0.2:
            now.append("new = 9")
        if roll > 0.85 and "HID" not in part:
            continue
        now.append(part.replace("a = 1", "a = 7") if 0.2 < roll < 0.5 else part)
    was, now = ("\n".join(x) + "\n" for x in (was, now))
    edits = quiet_edits("r.py", was, now)
    if edits:
        quiet += 1
        rp = put("r.py", was)
        new = f"*** Begin Patch\n*** Update File: {rp}\n" + "".join(
            f"@@ {a}".rstrip()
            + "\n"
            + "\n".join(diff_lines(o.split("\n"), n.split("\n")))
            + "\n"
            for a, o, n in edits
        )
        assert native(new)[rp] == now and "HID" not in new, (was, now, new)
assert quiet > 150, quiet

# A file in a directory the command itself creates.
cmd = "mkdir made && cd made && echo 'q = 1  # agent' > n.py"
call = {
    "toolName": "bash",
    "toolArgs": {"command": cmd},
    "toolCallId": "mk",
    "cwd": repo,
}
copilot_hook(call)
made = put("made/n.py", "q = 1  # agent\n")
copilot_hook({**call, "toolResult": {"textResultForLlm": ""}})
assert open(made).read() == "q = 1\n", open(made).read()

# Claude background commands: finished once nothing holds the output file open.
job = os.path.join(repo, "tasks", "bjob1.output")
os.makedirs(os.path.dirname(job))
bg = put("cbg.py", hid)
cmd = "cat cbg.py; echo 'q = 1  # agent' >> cbg.py"
call = {"tool_name": "Bash", "cwd": repo, "tool_use_id": "cb"}
call["tool_input"] = {"command": cmd, "run_in_background": True}
claude_hook({"hook_event_name": "PreToolUse", **call})
running = open(job, "w")
running.write(hid)
running.flush()
resp = {"stdout": "", "backgroundTaskId": "bjob1", "backgroundOutputPath": job}
claude_hook({"hook_event_name": "PostToolUse", **call, "tool_response": resp})
with open(bg, "a") as f:
    f.write("q = 1  # agent\n")
assert claude_hook({"hook_event_name": "Stop"}) is None
assert "agent" in open(bg).read(), "a running task's file must not be touched"
running.close()
assert claude_hook({"hook_event_name": "Stop"}) is None
assert open(bg).read() == hid + "q = 1\n", open(bg).read()
content = {
    "type": "text",
    "file": {
        "filePath": job,
        "content": hid,
        "numLines": 4,
        "startLine": 1,
        "totalLines": 4,
    },
}
for tool, inp, resp in [
    ("Read", {"file_path": job}, content),
    ("Bash", {"command": f"tail -n 9 {job}"}, {"stdout": hid}),
    ("TaskOutput", {"task_id": "bjob1"}, {"output": hid}),
]:
    out = claude_hook(
        {
            "hook_event_name": "PostToolUse",
            "tool_name": tool,
            "tool_input": inp,
            "tool_response": resp,
            "cwd": TMP,
        }
    )
    assert out, tool
    got = json.dumps(out["updatedToolOutput"])
    assert "ZEBRA" not in got and "x = 1" in got, (tool, got)

# An agent comment glued to a human one is cut off it.
for line, kept in [
    ("x = 5  # ZEBRA two # agent", "x = 5  # ZEBRA two"),
    ("x = 5  # agent # ZEBRA two", "x = 5 # ZEBRA two"),
    ("x = 5  # agent # ZEBRA two agent", "x = 5 # ZEBRA two"),
]:
    got = drop_new_comments(
        "a.py", hid, hid.replace("x = 1  # ZEBRA two", line), 0, 999
    )
    assert got[0] == hid.replace("x = 1  # ZEBRA two", kept), (line, got)
got = drop_new_comments(
    "a.py", "x = 1  #\ny = 2\n", "x = 1  #\ny = 2  # see #\n", 0, 99
)
assert got[0] == "x = 1  #\ny = 2\n", got

# Edits that quote a comment the agent has seen still apply, without showing it again.
p = put("seen.py", hid)
want = hid.replace("x = 1", "x = 5")
for new in ("x = 5", "x = 5  # agent", "x = 5  # ZEBRA two agent"):
    out = copilot("edit", {"path": p, "old_str": "x = 1  # ZEBRA two", "new_str": new})
    args = out["modifiedArgs"]
    assert hid.replace(args["old_str"], args["new_str"]) == want, (new, out)
    new = patched(f"@@\n-x = 1  # ZEBRA two\n+{new}\n", p)["modifiedArgs"]
    assert native(new)[p] == want and "ZEBRA" not in new, new
new = patched("@@\n-# ZEBRA one\n-x = 1  # ZEBRA two\n+x = 5\n", p)["modifiedArgs"]
assert native(new)[p] == want and "ZEBRA" not in new, new

# An edit that only adds a comment is refused, so the agent does not retry it.
p = put("only.py", hid)
note = {"path": p, "old_str": "x = 1", "new_str": "x = 1  # note"}
assert copilot("edit", note)["permissionDecision"] == "deny"
patch_only = "@@\n-x = 1\n+x = 1  # note\n"
assert patched(patch_only, p)["permissionDecision"] == "deny"
new = patched(patch_only, p).get("modifiedArgs")
assert new is None
out = codex_hook(
    {
        "tool_name": "apply_patch",
        "cwd": repo,
        "tool_input": {
            "command": f"*** Begin Patch\n*** Update File: {p}\n{patch_only}*** End Patch"
        },
    }
)
assert out["permissionDecision"] == "deny", out
out = claude_hook(
    {
        "hook_event_name": "PreToolUse",
        "tool_name": "Edit",
        "tool_input": {
            "file_path": p,
            "old_string": "y = 2",
            "new_string": "y = 2  # note",
        },
    }
)
assert out["permissionDecision"] == "deny", out
for keys in ("old_value", "new_value"), ("old_string", "new_string"):
    out = pi_hook(
        {
            "event": "tool_call",
            "tool": "edit",
            "cwd": repo,
            "input": {"path": p, keys[0]: "y = 2", keys[1]: "y = 2  # note"},
        }
    )
    assert "comments" in out["block"], out


# Command Code mod: edit_file, write_file and shell_command calls.
p = tmpfile("py", real)
out = pi_hook(
    {
        "event": "tool_call",
        "tool": "edit_file",
        "cwd": TMP,
        "input": {
            "file_path": p,
            "old_value": "def f(x):\n\n",
            "new_value": "def g(x):\n\n",
            "replacement_count": 1,
        },
    }
)
assert (
    out["input"]["new_value"] == real.replace("def f", "def g")
    and "replacement_count" not in out["input"]
), out
out = pi_hook(
    {
        "event": "tool_call",
        "tool": "write_file",
        "cwd": TMP,
        "input": {
            "file_path": p,
            "content": "def f(x):\n\n    y = x\n    return y  # agent\n",
        },
    }
)
assert out["input"]["content"] == real, out
out = pi_hook(
    {
        "event": "tool_result",
        "tool": "read_file",
        "cwd": TMP,
        "input": {"absolute_path": p},
        "text": real,
    }
)
assert "why" not in out["text"] and "tail" not in out["text"], out

# Files without comments, prose and unknown types are untouched.
import strip_comments as sc  # noqa: E402

arith = "if (($# < 2)) || ((10#$2 > 5)); then\n  echo ok\nfi\n"
if sc.ts_parser_factory():
    assert strip("a.sh", arith) is None, (
        "a file its grammar rejects must not be guessed at"
    )
    p = tmpfile("sh", "x=1\n")
    assert write_hook(p, arith) == arith, (
        "code that only looks like a comment must survive"
    )
p = tmpfile("py", "x = 1  # human\n")
sc.before_shell("no-marker", f"cat {p}", TMP)
assert not os.path.exists(sc.snap_path("no-marker")), (
    "commands without comment text need no snapshot"
)
r = cli("status")
assert r.returncode == 0 and "mode here:" in r.stdout, r
assert strip("a.py", "x = 1\n") is None
assert strip("a.md", "<!-- c -->\ntext\n") is None
assert strip("a.unknownext", "# c\n") is None
assert scrub("plain output\n", "ls", TMP) == "plain output\n"

# read_only: quoted text is plain; anything bash expands into an option or a command is not.
for c in [
    "sed -n '$p' a.py",
    "rg 'a{2}$' src",
    'grep -n "x$" a.py | head -5',
    "rg '*x' $HOME/a.py",
    "cat a\\ b.py '|'",
]:
    assert read_only(c), c
for c in [
    "cat x#y; touch pwn",
    "sed -n 1p {-e1e\\ id,a.py}",
    "sed -n -e 1p -e '1e id' a.py",
    "sed -n -e1e\\ id 1p",
    "rg one {--pre=sh,a.py}",
    "rg one --p$@re=sh a.py",
    'rg one "--p$@re=sh" a.py',
    "rg one $'\\x2d-pre=sh' a.py",
    "rg one '|' cat --pre=sh a.py",
    "rg one \\| cat --pre=sh a.py",
    "rg --hostname-bin=./x one a.py",
    "rg one $HOMEx--pre=sh a.py",
    "rg one *",
    "tail -n5f a.py",
    "cat 'a.py",
]:
    assert not read_only(c), c


def claude_shell(cmd, do=None):
    call = {"tool_name": "Bash", "tool_use_id": "w", "cwd": repo}
    call["tool_input"] = {"command": cmd}
    claude_hook({"hook_event_name": "PreToolUse", **call})
    shell(do or cmd)
    claude_hook({"hook_event_name": "PostToolUse", **call, "tool_response": {}})


# Overwriting a file from the shell keeps its comments; a script that deletes them does so.
full = "import os\n\n# Imports\nx = 1  # keep one\n# keep two\ny = 2  # keep three\n"
seen = strip("a.py", full)[0]
want = full.replace("y = 2", "y = 3")
over = put("over.py", full)
claude_shell(f"cat > over.py <<'EOF'\n{seen.replace('y = 2', 'y = 3')}EOF")
assert open(over).read() == want, open(over).read()
put("over.py", full)
claude_shell("printf 'import os\\nx = 1\\ny = 3  # agent\\n' > over.py")
got = open(over).read()
assert "agent" not in got and got.count("keep") == 3 and "y = 3" in got, got
put("over.py", full)
claude_shell("sed -i '/keep/d; s/import os/import re/' over.py")
assert open(over).read() == "import re\n\n# Imports\n", "a script's own deletion stays"

# Full rewrites: comments come back, unless the content already has them all.
put("over.py", full)
for new in (
    "import os\n\n# Imports\nx = 1\n\ny = 3\n",
    "import os\n\n# Imports\nx = 1\n# agent\n\ny = 3  # keep three\n",
):
    assert write_hook(over, new) == want, write_hook(over, new)
moved = "# Imports\n# keep two\ny = 2  # keep three\nx = 1  # keep one\nimport os\n"
assert write_hook(over, moved) == moved
nan = "# NaN\nx = 'see # NaN'\ny = 1  # one\n"
assert write_hook(put("nan.py", nan), strip("a.py", nan)[0]) == nan

# A file that does not parse: fixing it keeps the comments, a rewrite that loses them is refused.
if sc.ts_parser_factory():
    broken = put("broken.py", full.replace("y = 2", "y = (2"))
    assert write_hook(broken, seen.replace("y = 2", "y = 3")) == want
    edit = ("y = (2  # keep three", "y = 2  # keep three")
    assert edit_hook(broken, *edit) == edit[1], "fixing the syntax lost a comment"
    bad = seen.replace("y = 2", "y = (3")
    write = {"tool_name": "Write", "tool_input": {"file_path": broken, "content": bad}}
    out = claude_hook({"hook_event_name": "PreToolUse", **write})
    assert "does not parse" in out["permissionDecisionReason"], out
    out = pi_hook(
        {
            "event": "tool_call",
            "tool": "write",
            "cwd": repo,
            "input": {"path": broken, "content": bad},
        }
    )
    assert "does not parse" in out["block"], out
    assert copilot("create", {"path": broken, "file_text": bad})["permissionDecision"]
    call = {"name": "write_file", "args": {"Path": broken, "Content": bad}}
    out = agy_hook({"cwd": repo, "workspacePaths": [repo], "toolCall": call})
    assert out["decision"] == "deny", out
    kept = open(broken).read() + "z = 1\n"
    assert write_hook(broken, kept) == kept

# Short docstring lines (Returns, float) are not cut from code or other output.
numpy = 'def f(a):\n    """Sum.\n\n    Returns\n    -------\n    float\n    """\n    # why\n    y = a\n    return y\n'
p = put("numpy.py", numpy)
new = "    cast = float\n    y = cast(a)"
out = copilot("edit", {"path": p, "old_str": "    y = a", "new_str": new})
assert "modifiedArgs" not in out or out["modifiedArgs"]["new_str"] == new, out
_, final = full_edit(p, [("\n\n    y = a\n", "\n\n" + new + "\n")], False)
assert final == numpy.replace("    y = a", new), final
table = "a  | b\n-------\nfloat64 ok"
assert scrub(table, "python numpy.py", repo) == table

# Repeated functions: a docstring put back in the wrong place would change the code.
twins = 'def g(x):\n    """Doc.\n\n    More."""\n    return x\n' * 3 + "a = 1\n"
seen = strip("a.py", twins)[0].split("\n")
seen[5:5] = seen[-2:-2] = ["n = 1"]
out = sc.restore("a.py", twins, "\n".join(seen))
assert out is None or sc.same_code("a.py", out, "\n".join(seen)), out

# A bare // is not taken as typed because the command has a URL.
js = put("bare.js", "var a = 0;\n")
put("bak", "//\n// Title\n//\nvar a = 1;\n")
claude_shell("cp bak bare.js; echo https://x.y")
assert open(js).read() == open(os.path.join(repo, "bak")).read()

# Long files with many repeated lines stay fast.
rows = []
for n in range(700):
    rows += [f"def f{n}(a):", f"    # note {n}", f"    x = a + {n % 7}  # t{n}"]
    rows += ["    return x", "", ""]
big = "\n".join(rows) + "\n"
p = put("big.py", big)
start = time.time()
got = write_hook(p, strip(p, big)[0].replace("x = a + 3", "x = a - 3"))
assert got == big.replace("x = a + 3", "x = a - 3")
assert time.time() - start < 4, "restoring comments in a long file is too slow"

# A mode set on a directory also holds through a symlink to it.
os.makedirs(os.path.join(repo, "real"))
os.symlink(os.path.join(repo, "real"), os.path.join(repo, "ln"))
set_mode("off", os.path.join(repo, "real"))
assert sc.mode_for(os.path.join(repo, "ln", "a.py")) == "off"

# run does not wait for background children, and loses no output.
start = time.time()
r = cli("run", "sleep 9 & echo hi")
assert r.stdout == "hi\n" and time.time() - start < 6, (r, time.time() - start)
r = cli("run", "seq 1 200000")
assert r.stdout == "".join(f"{n}\n" for n in range(1, 200001)), len(r.stdout)
assert cli("run", "kill -9 $$").returncode == 137

# Uninstalling keeps the user's own hook in a group shared with ours.
mixed = os.path.join(repo, "settings.json")
own = {"type": "command", "command": "my-own-hook"}
old = {"type": "command", "command": "strip-comments hook claude"}
with open(mixed, "w") as f:
    json.dump({"hooks": {"Stop": [{"matcher": "*", "hooks": [old, own]}]}}, f)
sc.set_groups(mixed, {})
with open(mixed) as f:
    assert json.load(f) == {"hooks": {"Stop": [{"matcher": "*", "hooks": [own]}]}}

# install leaves a real skill folder alone and copes with a config without a final newline.
home = os.path.join(repo, "home")
os.makedirs(f"{home}/.omp/agent")
os.makedirs(f"{home}/.claude/skills/sync-comments")
put("home/.omp/agent/config.yml", "theme: dark")
r = subprocess.run(
    [sys.executable, HOOK, "install", "omp", "claude"],
    env={**os.environ, "HOME": home, "XDG_STATE_HOME": TMP},
    capture_output=True,
    text=True,
)
assert r.returncode == 0 and "left alone" in r.stderr, r
with open(f"{home}/.omp/agent/config.yml") as f:
    assert f.read().startswith("theme: dark\nedit:\n")


import strip_comments  # noqa: E402

print(
    "ok:",
    ", ".join(CASES),
    "with",
    "tree-sitter" if strip_comments.ts_parser_factory() else "Pygments",
)
