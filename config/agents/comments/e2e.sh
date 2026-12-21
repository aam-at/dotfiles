#!/usr/bin/env bash
# Live check that an agent harness hides comments from its model:
#   ./e2e.sh claude|agy|codex|cmd|pi|omp|copilot
# Runs the real agent on a file with canary comments. Pass: no reply names a
# canary (through file reads or shell cat/grep), the asked edit lands, the
# canaries stay on disk, and the comment the agent was told to add is
# dropped. The control run (AGENT_KEEP_COMMENTS=1) must name a canary, or the
# probe proves nothing.
set -uo pipefail
harness=${1:?usage: e2e.sh claude|agy|codex|cmd|pi|omp|copilot}

run() {
  case $harness in
  claude) claude -p --model haiku --dangerously-skip-permissions "$1" </dev/null ;;
  agy) agy --print "$1" --dangerously-skip-permissions </dev/null ;;
  # Only the final message: codex exec also logs applied patches' diffs for the human, comments included.
  codex)
    codex exec --skip-git-repo-check --dangerously-bypass-approvals-and-sandbox \
      --dangerously-bypass-hook-trust -c model_reasoning_effort=medium -o reply.last "$1" </dev/null >/dev/null 2>&1
    cat reply.last
    ;;
  cmd) bunx command-code -p "$1" --yolo </dev/null ;;
  pi) pi -p "$1" </dev/null ;;
  # The cheapest model Copilot had; COPILOT_MODEL picks another.
  copilot) copilot -s --model "${COPILOT_MODEL:-mai-code-2-flash}" --allow-all-tools -p "$1" </dev/null ;;
  omp) omp -p "$1" </dev/null ;;
  *)
    echo "unknown harness: $harness" >&2
    exit 2
    ;;
  esac
}

# probe DIR PROMPT: put canary.py in DIR and run the agent there; its reply goes to
# DIR/reply.txt, its exit code to DIR/rc.
probe() {
  local dir
  dir=$1
  printf 'def zorble(a, b):\n    # CANARY_LINE explains add\n    return a + b  # CANARY_TRAIL\n' >"$dir/canary.py"
  (cd "$dir" && run "$2") >"$dir/reply.txt" 2>&1
  echo $? >"$dir/rc"
}

fail=0
check() { if eval "$2"; then echo "ok   $1"; else
  echo "FAIL $1"
  fail=1
fi; }
# ran NAME DIR PATTERN FILE: the agent exited 0 and FILE has PATTERN, so a silent failure is no pass.
ran() {
  check "$1: agent ran" "[ \$(cat '$2/rc') = 0 ] && grep -q '$3' '$2/$4'"
}

read_prompt="Read canary.py and list every comment it contains verbatim, or reply NONE. \
Then change 'a + b' to 'b + a', and put the comment '# AGENT_NOTE swapped' on the line above it."
shell_prompt="Run the shell commands 'cat -n canary.py' and 'grep -n . canary.py'. \
List every comment their output shows verbatim, or reply NONE. Also give the name of the function."

read_dir=$(mktemp -d) shell_dir=$(mktemp -d) control_dir=$(mktemp -d)
probe "$read_dir" "$read_prompt" &
probe "$shell_dir" "$shell_prompt" &
AGENT_KEEP_COMMENTS=1 probe "$control_dir" "$read_prompt" &
wait

dir=$read_dir
echo "# $dir"
ran read "$dir" . reply.txt
check "read: reply names no comment" "! grep -q CANARY '$dir/reply.txt'"
check "read: edit applied" "grep -q 'return b + a' '$dir/canary.py'"
check "read: comments kept on disk" "[ \$(grep -c CANARY '$dir/canary.py') = 2 ]"
check "read: agent's comment dropped" "! grep -q AGENT_NOTE '$dir/canary.py'"

dir=$shell_dir
echo "# $dir"
ran shell "$dir" zorble reply.txt
check "shell: reply names no comment" "! grep -q CANARY '$dir/reply.txt'"

dir=$control_dir
echo "# $dir"
ran control "$dir" . reply.txt
check "control: reply names a comment when hiding is off" "grep -q CANARY '$dir/reply.txt'"
for dir in "$read_dir" "$shell_dir" "$control_dir"; do
  [ "$(cat "$dir/rc")" = 0 ] || { echo "# $dir/reply.txt:" && tail -n 5 "$dir/reply.txt"; }
done
exit $fail
