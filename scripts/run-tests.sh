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

# Each process deals out all tests in the same way, and runs those that go to
# number SHARD.  A test goes to the process with the least to do so far, slow
# ones first and counting as much as 20 others.
run_shard='
(let* ((shard (string-to-number (getenv "SHARD")))
       (loads (make-vector (string-to-number (getenv "JOBS")) 0))
       (slow (lambda (test) (memq :slow (ert-test-tags test))))
       (tests (sort (ert-select-tests t t)
                    :key (lambda (test)
                           (cons (if (funcall slow test) 0 1) (ert-test-name test)))))
       (names (cl-loop for test in tests
                       for to = (seq-position loads (seq-min loads))
                       do (cl-incf (aref loads to) (if (funcall slow test) 20 1))
                       when (= to shard) collect (ert-test-name test))))
  (message "Total: %d" (length tests))
  (ert-run-tests-batch-and-exit (cons (quote member) names)))'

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
