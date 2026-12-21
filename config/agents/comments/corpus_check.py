#!/usr/bin/env -S uv run --script --quiet
# /// script
# requires-python = ">=3.11"
# dependencies = ["pygments", "tree-sitter-language-pack>=0.13,<1"]
# ///
"""Check invariants of strip_comments.py on real source files: ./corpus_check.py DIR... [--max N]

For each file with comments:
  - the stripped view has the same number of lines;
  - writing the unchanged stripped view back gives the original file, byte for byte;
  - a full rewrite from the stripped view, with a blank line added, keeps every comment;
  - an edit in the stripped view changes only the edited line;
  - dropping new comments from an unchanged file changes nothing.
Exits non-zero and prints the first failures if any invariant breaks.
"""

import os
import sys
import traceback

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import strip_comments as sc  # noqa: E402

EXTS = {
    ".py",
    ".c",
    ".h",
    ".cc",
    ".cpp",
    ".hpp",
    ".cu",
    ".cuh",
    ".yaml",
    ".yml",
    ".tex",
    ".rs",
    ".go",
    ".js",
    ".ts",
    ".sh",
    ".lua",
    ".java",
    ".toml",
}


def files(roots, limit):
    n = 0
    for root in roots:
        if os.path.isfile(root):
            yield root
            n += 1
            continue
        for d, _, names in os.walk(root):
            for name in sorted(names):
                if os.path.splitext(name)[1] in EXTS:
                    yield os.path.join(d, name)
                    n += 1
                    if n >= limit:
                        return


def check(path):
    loaded = sc.load(path)
    if not loaded:
        return None
    text = loaded[0]
    r = sc.strip(path, text)
    if not r:
        return None
    stripped, cmap, _ = r
    assert stripped.count("\n") == text.count("\n"), "line count changed"
    assert sc.splice(text, stripped, cmap, 0, len(stripped), stripped) == text, (
        "write-back of the view is not the original"
    )
    assert sc.drop_new_comments(path, text, text, 0, len(text))[0] == text, (
        "drop_new_comments changed an unchanged file"
    )
    # Without a final newline, the added one would end the last line, not add a blank one.
    end = "\n" * text.endswith("\n")
    assert sc.restore(path, text, stripped + end) == text + end, (
        "a full rewrite lost comments"
    )
    lines = stripped.split("\n")
    i = next(
        (
            k
            for k, ln in enumerate(lines)
            if ln.strip() and stripped.count(ln) == 1 and k + 1 < len(lines)
        ),
        None,
    )
    if i is not None:
        target = lines[i]
        edited = sc.edit_text(path, text, target, target + " ")
        a, b = text.split("\n"), edited.split("\n")
        assert len(a) == len(b), "edit changed the line count"
        diff = [k for k in range(len(a)) if a[k] != b[k]]
        assert len(diff) == 1, f"edit touched lines {diff}"
        x, y = a[diff[0]], b[diff[0]]
        j = next(k for k in range(len(y)) if k >= len(x) or x[k] != y[k])
        assert y[j] == " " and y[:j] + y[j + 1 :] == x, (
            f"edit changed more than one space: {x!r} -> {y!r}"
        )
    return True


def main():
    args = sys.argv[1:]
    limit = int(args[args.index("--max") + 1]) if "--max" in args else 5000
    roots = [a for a in args if not a.startswith("--") and not a.isdigit()]
    checked, failures = 0, []
    for path in files(roots, limit):
        try:
            if check(path):
                checked += 1
        except Exception as e:
            failures.append((path, e, traceback.format_exc()))
    for path, e, tb in failures[:10]:
        print(f"FAIL {path}: {e}\n{tb.splitlines()[-3]}")
    print(f"checked {checked} files with comments, {len(failures)} failures")
    sys.exit(1 if failures else 0)


if __name__ == "__main__":
    main()
