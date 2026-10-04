#!/bin/sh
# Counts the bindings of a splice's function that each dump of the
# static program of the unit shows.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime -c"
flags="$flags -dno-unique-ids"
dump () {
  "$ocamlrun" "$ocamlc_byte" $flags "$1" dump_rawstatic.ml 2>&1 \
    | grep -c -F '*splice* =' || true
}

echo "-drawstatic: $(dump -drawstatic)"
echo "-dstatic: $(dump -dstatic)"
