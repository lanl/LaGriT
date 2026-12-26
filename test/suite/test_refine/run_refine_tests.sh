#!/bin/sh
#
# run_refine_tests.sh [path-to-lagrit]
#
# test_refine: refine and refine2d on small meshes, against the manual.
# POSIX sh, Python 3 (standard library). WORK and LOGS may be set to
# other folders.

# Default: the lagrit built in this LaGriT checkout (build/lagrit), else
# lagrit on PATH; or pass a path as the first argument.
_root=$(cd "$(dirname "$0")/../../.." 2>/dev/null && pwd)
if [ -n "${1:-}" ]; then
    LAGRIT=$1
elif [ -n "$_root" ] && [ -x "$_root/build/lagrit" ]; then
    LAGRIT=$_root/build/lagrit
else
    LAGRIT=lagrit
fi
case $LAGRIT in
    */*) [ -f "$LAGRIT" ] &&
         LAGRIT="$(cd "$(dirname "$LAGRIT")" && pwd)/$(basename "$LAGRIT")" ;;
    *)   _p=$(command -v "$LAGRIT" 2>/dev/null) && LAGRIT=$_p ;;
esac
if [ ! -f "$LAGRIT" ] || [ ! -x "$LAGRIT" ]; then
    echo "cannot run lagrit '$LAGRIT': not an executable file," >&2
    echo "nor a command on PATH. Pass a path, e.g. ../../../build/lagrit" >&2
    exit 2
fi

# Every rm below is relative to this directory: go there, and stop if
# this is not it.
cd "$(dirname "$0")" || exit 2
if [ ! -f "./run_refine_tests.sh" ] || [ "$(pwd)" = "$HOME" ] || [ "$(pwd)" = / ]; then
    echo "$0: not in its own directory ($(pwd)); nothing deleted" >&2
    exit 2
fi
WORK=${WORK:-work}
LOGDIR=${LOGS:-logs}
mkdir -p "$WORK" "$LOGDIR"
rm -rf "${WORK:?}"/* "${LOGDIR:?}"/*
rm -f summary.html

echo "lagrit : $LAGRIT"
python3 -I refine_cases.py "$WORK" || exit 1
# one LaGriT run for each case, in its own folder
for dir in "$WORK"/*/; do
    dir=${dir%/}
    ( cd "$dir" && "$LAGRIT" < in.lgi > log 2>&1 )
    cp "$dir/log" "$LOGDIR/$(basename "$dir").stdout"
done
python3 -I check_refine.py "$WORK" "$LOGDIR"
rc=$?
echo
exit $rc
