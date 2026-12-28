#!/bin/sh
#
# run_extract_tests.sh [path-to-lagrit]
#
# test_extract: every form of extract (plane, isosurf, intrface, intrfac2,
# network) on hexes, tets, prisms, pyramids and a mixed mesh. The meshes
# are written by make_extract_inputs.py; areas, holes and normals of the
# surfaces are checked by check_extract.py. See 00README. (extract /
# surfmesh has a suite of its own.) POSIX sh, Python 3 (standard library).
# WORK and LOGS may be set to other folders.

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
if [ ! -f "./run_extract_tests.sh" ] || [ "$(pwd)" = "$HOME" ] || [ "$(pwd)" = / ]; then
    echo "$0: not in its own directory ($(pwd)); nothing deleted" >&2
    exit 2
fi
WORK=${WORK:-work}
LOGDIR=${LOGS:-logs}
mkdir -p "$WORK" "$LOGDIR"
rm -rf "${WORK:?}"/* "${LOGDIR:?}"/*

echo "lagrit : $LAGRIT"
python3 -I make_extract_inputs.py "$WORK" || exit 2
for deck in ex[0-9]*.lgi; do
    name=${deck%.lgi}
    cp "$deck" "$WORK"/
    t0=$(date +%s)
    ( cd "$WORK" && "$LAGRIT" < "$deck" > "$name.out" 2>&1 )
    echo "$(($(date +%s) - t0))" > "$WORK/$name.seconds"
    cp "$WORK/$name.out" "$LOGDIR/$name.stdout"
done
python3 -I check_extract.py "$WORK" "$LOGDIR"
rc=$?
echo
exit $rc
