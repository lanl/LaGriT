#!/bin/sh
#
# ci_run.sh path-to-lagrit
#
# Runs the test suites on GitHub (.github/workflows/test-lagrit.yml calls
# it). Which ones:
#   a pull request whose description has a line
#       Suites: test_a, test_b
#                     these suites ("Suites: all": every one). LaGriT's
#                     go.sh scripts write this line: it is the list they
#                     ran themselves.
#   any other pull request
#                     the suites its changes can affect (run_all.sh
#                     CHANGED=, select_changed.py)
#   a push to master, or a run by hand
#                     every suite
#
# Reads EVENT (GitHub's event name), PR_BODY (the description), BASE
# (the branch the pull request goes to), and passes on JOBS and BIG.
# A name in the line that is not a suite is an error (exit 2), so that a
# slip does not pass for a test.
#
# POSIX sh.

cd "$(dirname "$0")" || exit 2
LAGRIT=${1:?usage: ci_run.sh path-to-lagrit}

if [ "${EVENT:-}" != pull_request ]; then
    echo "Not a pull request: every suite."
    exec sh run_all.sh "$LAGRIT"
fi

# the first line "Suites: ...": commas and blanks between the names
LIST=$(printf '%s\n' "${PR_BODY:-}" | tr -d '\r' |
       sed -n 's/^ *[Ss]uites: *//p' | sed -n 1p | tr ',' ' ')
if [ -z "$(printf '%s' "$LIST" | tr -d ' ')" ]; then
    echo "The description has no line \"Suites: ...\": the suites the changes"
    echo "can affect."
    CHANGED=origin/${BASE:-master}
    export CHANGED
    exec sh run_all.sh "$LAGRIT"
fi

ONLY=""
for s in $(printf '%s\n' "$LIST" | tr -cd 'A-Za-z0-9_ \n'); do
    if [ "$s" = all ]; then
        echo "The description says \"Suites: all\"."
        exec sh run_all.sh "$LAGRIT"
    fi
    if ! grep -q "^$s:" run_all.sh; then
        echo "\"Suites:\" in the description names $s, which is not a suite" >&2
        echo "of run_all.sh." >&2
        exit 2
    fi
    ONLY=$ONLY${ONLY:+,}$s
done
if [ -z "$ONLY" ]; then
    echo "\"Suites:\" in the description has no name of a suite." >&2
    exit 2
fi
echo "Suites named in the description: $ONLY"
export ONLY
exec sh run_all.sh "$LAGRIT"
