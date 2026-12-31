#!/bin/sh
#
# run_connect_desliver_tests.sh [path-to-lagrit]
#
# test_connect_desliver: connect / exact with its default desliver pass
# (near-tie slivers flipped away) against connect / exact / desliver, 0
# on random points, jittered lattices and conforming Voronoi seeds; the
# meshes checked with exact rational arithmetic and their .stor files
# compared. See 00README.
# POSIX sh, Python 3 (standard library). WORK and LOGS may be set to
# other folders.

# On exit, put the summary page in this folder (../lift_summary.py).
_SUITE=$(cd "$(dirname "$0")" && pwd)
trap 'python3 -I "$_SUITE/../lift_summary.py" "$_SUITE"' EXIT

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
if [ ! -f "./run_connect_desliver_tests.sh" ] || [ "$(pwd)" = "$HOME" ] || [ "$(pwd)" = / ]; then
    echo "$0: not in its own directory ($(pwd)); nothing deleted" >&2
    exit 2
fi
WORK=${WORK:-work}
LOGDIR=${LOGS:-logs}
mkdir -p "$WORK" "$LOGDIR"
rm -rf "${WORK:?}"/* "${LOGDIR:?}"/*

echo "lagrit : $LAGRIT"
python3 -I make_connect_desliver.py "$WORK" || exit 1
now() { python3 -I -c 'import time; print("%.3f" % time.time())'; }
: > "$WORK/times.txt"
for path in "$WORK"/cd[0-9]*.lgi; do
    deck=$(basename "$path")
    name=${deck%.lgi}
    t0=$(now)
    # every line of the reports is checked: mode / verbose / on
    ( cd "$WORK" && { echo 'mode / verbose / on'; cat "$deck"; } |
        "$LAGRIT" > "$name.out" 2>&1 )
    t1=$(now)
    echo "$name $(python3 -I -c "print('%.3f' % ($t1 - $t0))")" >> "$WORK/times.txt"
    cp "$WORK/$name.out" "$LOGDIR/$name.stdout"
done
python3 -I check_connect_desliver.py "$WORK" "$LOGDIR"
rc=$?
echo
exit $rc
