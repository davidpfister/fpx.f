#!/usr/bin/env bash
# Check that the fpx library has no gfortran static temporaries.
#
# gfortran puts some variables in static memory, which threads share, so
# that preprocessing several sources at the same time (for instance in an
# OpenMP parallel loop) gives wrong results or crashes:
# - the length of a character(:), allocatable function result, at each
#   call site (GCC PR 113797);
# - every local variable of a type with a defined output binding, and of
#   its extensions.
# See the notes of src/state.f90 for the ways around them.
#
# The script compiles the sources of src/ with -fdump-tree-original and
# lists the procedure-local static variables without an initializer (a
# constant table has one), with the source line where each is first used.
# Initialized statics (threadprivate variables, constant tables) are not
# reported.
#
# Usage: tools/check-thread-safety.sh   (from any directory)
#        FC=gfortran-15 tools/check-thread-safety.sh
# Exit status: 0 if none is found, 1 if some are found, 2 on a build error.

set -u

root=$(cd "$(dirname "$0")/.." && pwd)
fc=${FC:-gfortran}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

defines=""
excluded="process_windows.f90"
case "$(uname -s)" in
    MINGW* | MSYS* | CYGWIN*)
        defines="-D_WIN32"
        excluded="process_posix.f90"
        ;;
esac

flags="-fopenmp -cpp $defines -I$root/include -J$work -fdump-tree-original-lineno"

# Compile in dependency order: retry the sources that fail until no more
# compile (a source fails while a module it uses is not built yet).
cd "$work" || exit 2
todo=""
for f in "$root"/src/*.f90; do
    [ "$(basename "$f")" = "$excluded" ] || todo="$todo $f"
done
while [ -n "$todo" ]; do
    left=""
    for f in $todo; do
        "$fc" $flags -c "$f" -o "$(basename "$f" .f90).o" 2> /dev/null || left="$left $f"
    done
    if [ "$left" = "$todo" ]; then
        for f in $left; do
            echo "Cannot compile $f:"
            "$fc" $flags -c "$f" -o /dev/null 2>&1 | head -20
        done
        exit 2
    fi
    todo=$left
done

# For each function of a dump, the statics declared without an initializer,
# and the first source location of a line that uses each of them.
found=$(
    for dump in *.original; do
        awk '
        function flush(   v) {
            for (v in loc) print fn "\t" v "\t" loc[v]
            for (v in loc) delete loc[v]
        }
        # Function header: "<type> <name> (<arguments>)"
        /^[^ {}].* \(/ { flush(); fn = $0; sub(/ \(.*/, "", fn); sub(/.* /, "", fn); next }
        /^ *static / && !/ = / && !/\); *$/ {
            v = $NF; sub(/;$/, "", v); sub(/\[.*/, "", v)
            loc[v] = "?"
            next
        }
        {
            for (v in loc) {
                if (loc[v] != "?" || index($0, v) == 0) continue
                if (match($0, /\[[^]]*\.[fF]90:[0-9]+:[0-9]+\]/)) {
                    s = substr($0, RSTART + 1, RLENGTH - 2)
                    sub(/:[0-9]+$/, "", s)       # column
                    sub(/.*\//, "", s)           # directory
                    loc[v] = s
                }
            }
        }
        END { flush() }
        ' "$dump"
    done | sort -u
)

if [ -z "$found" ]; then
    echo "No static temporaries found."
    exit 0
fi

echo "Static temporaries (shared by threads):"
echo "$found" | while IFS="$(printf '\t')" read -r fn var where; do
    line=""
    case "$where" in
        *.[fF]90:*)
            line=$(sed -n "${where##*:}p" "$root/src/${where%%:*}" | sed 's/^ *//')
            ;;
    esac
    printf '  %-28s %-24s %-26s %s\n' "$where" "$fn" "$var" "$line"
done
exit 1
