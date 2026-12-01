#!/usr/bin/env bash
# Run the R test suites side by side and report one line each.
#
#   tests/run-all.sh                 every suite in tests/suites.txt
#   tests/run-all.sh --list FILE     the suites named in FILE (as the image build does)
#   tests/run-all.sh FILE...         only these suites
#   JOBS=2 tests/run-all.sh          at most two at a time (default: one per CPU)
#
# A suite that passes prints "ok", its name and how long it took, and nothing
# else: its own output, including the messages some suites provoke on purpose,
# goes to a log. A suite that fails prints the end of its log. The exit status
# is 0 only if every suite passed.
#
# Each suite is its own R process with its own temporary database, so running
# them together changes no result.
set -u

TESTS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(dirname "$TESTS_DIR")"
JOBS="${JOBS:-$(nproc 2>/dev/null || echo 2)}"
LOG_DIR="${TEST_LOG_DIR:-$(mktemp -d)}"
# Two suites compare accented text and need a UTF-8 locale.
export LC_ALL="${LC_ALL:-C.UTF-8}"
export TESTS_DIR ROOT_DIR LOG_DIR

list="$TESTS_DIR/suites.txt"
if [[ "${1:-}" == "--list" ]]; then
  [[ -f "${2:-}" ]] || { echo "Usage: tests/run-all.sh --list FILE" >&2; exit 2; }
  list="$2"
  shift 2
fi
if [[ $# -gt 0 ]]; then
  suites=("$@")
else
  # One suite per line; blank lines and lines starting with # are skipped.
  mapfile -t suites < <(grep -vE '^[[:space:]]*(#|$)' "$list" | sed "s|^|$TESTS_DIR/|")
fi
[[ ${#suites[@]} -gt 0 ]] || { echo "No suites to run." >&2; exit 2; }

run_suite() {
  local suite="$1" name log started status seconds
  name="$(basename "$suite")"
  log="$LOG_DIR/$name.log"
  started=$SECONDS
  # From the folder above tests/: the suites look for the apps relative to it
  # in a checkout, and by absolute path inside the image.
  (cd "$ROOT_DIR" && Rscript --vanilla "$suite") >"$log" 2>&1
  status=$?
  seconds=$((SECONDS - started))
  if [[ $status -eq 0 ]]; then
    printf 'ok    %3ds  %s\n' "$seconds" "$name"
  else
    printf 'FAIL  %3ds  %s\n' "$seconds" "$name"
    : >"$LOG_DIR/$name.failed"
  fi
}
export -f run_suite

started=$SECONDS
printf '%s\0' "${suites[@]}" | xargs -0 -n 1 -P "$JOBS" bash -c 'run_suite "$1"' _

mapfile -t failed < <(find "$LOG_DIR" -maxdepth 1 -name '*.failed' -printf '%f\n' | sed 's/\.failed$//' | sort)
echo
if [[ ${#failed[@]} -eq 0 ]]; then
  echo "All ${#suites[@]} suites passed in $((SECONDS - started))s, $JOBS at a time."
  exit 0
fi
echo "${#failed[@]} of ${#suites[@]} suites FAILED: ${failed[*]}"
# What each failing suite printed last, which is where R reports the error.
for name in "${failed[@]}"; do
  echo
  echo "──── $name (last 40 lines of $LOG_DIR/$name.log) ────"
  tail -n 40 "$LOG_DIR/$name.log"
done
exit 1
