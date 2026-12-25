#!/usr/bin/env bash
# Run the tests split over several Emacs processes, as most of their time is
# spent waiting.  Prints the output of the processes that failed.
#
# Usage: scripts/run-tests.sh [PROCESSES]    (default 16)
# Set EMACS to use another Emacs than the one in PATH.

set -u
jobs=${1:-16}
if ! [[ $jobs =~ ^[1-9][0-9]*$ ]]; then
    echo "Usage: $0 [PROCESSES]" >&2
    exit 2
fi
cd "$(dirname "${BASH_SOURCE[0]}")/.." || exit 2
out=$(mktemp -d) || exit 2
trap 'rm -rf "$out"' EXIT
trap 'kill $(jobs -p) 2>/dev/null; wait; exit 130' INT TERM

# Process number SHARD runs every JOBS-th test, starting with that one
run_shard='
(let* ((shard (string-to-number (getenv "SHARD")))
       (jobs (string-to-number (getenv "JOBS")))
       (names (sort (mapcar (function ert-test-name) (ert-select-tests t t))
                    (function string<))))
  (message "Total: %d" (length names))
  (ert-run-tests-batch-and-exit
   (cons (quote member)
         (cl-loop for name in (nthcdr shard names) by (lambda (l) (nthcdr jobs l))
                  collect name))))'

pids=()
for ((i = 0; i < jobs; i++)); do
    # Its own directory for temporary files, also removed when interrupted
    mkdir "$out/tmp$i"
    TMPDIR=$out/tmp$i SHARD=$i JOBS=$jobs "${EMACS:-emacs}" -Q --batch \
        --eval '(setq load-prefer-newer t)' -L . -l th-tts-test.el \
        --eval "$run_shard" >"$out/$i.log" 2>&1 &
    pids+=($!)
done

failed=0 ran=0 total=
for ((i = 0; i < jobs; i++)); do
    if ! wait "${pids[i]}"; then
        failed=1
        echo "=== Process $i failed:"
        cat "$out/$i.log"
    fi
    n=$(sed -n 's/^Ran \([0-9]*\) tests.*/\1/p' "$out/$i.log")
    ran=$((ran + ${n:-0}))
    total=${total:-$(sed -n 's/^Total: //p' "$out/$i.log")}
done

grep -h '^ *SKIPPED' "$out"/*.log
echo "Ran $ran of ${total:-?} tests in $jobs processes."
# Also if a process ended early without saying so
if ((failed)) || [[ $ran != "$total" ]]; then
    echo "FAILED"
    exit 1
fi
echo "All passed or skipped."
