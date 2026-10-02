#!/bin/sh
# Compiles a unit ev, by the compiler that $1 names, whose static program
# fails, succeeds and fails with a located error in turn, and reports
# what of the runs of its static program is beside the output.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
ocamlc () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
case "$1" in
  byte) compile () { ocamlc "$@"; };;
  native) compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; };;
esac

# What of the runs of the static program is beside the output
left () {
  echo "beside the output after $1:" \
    $(ls -a | grep -F '$static' || echo nothing)
}

# An archive of which the unit's compile-time code needs one member, so
# that it is cut down for the run
printf 'let a = 1\n' > ev_a.ml
printf 'let b = 2\n' > ev_b.ml
ocamlc -c ev_a.ml ev_b.ml
ocamlc -a ev_a.cmo ev_b.cmo -o ev_lib.cma
unit () {
  printf 'let x = $(%s)\n' "$1" > ev.ml
  shift
  compile -I-static . -static-use ev_lib.cma "$@" -c ev.ml
}
failing='if Ev_a.a = 1 then exit 3 else Expr.int 0'

# The files that the report names are there
unit "$failing" > report 2>&1 || true
for file in $(grep -o -E '[^ ,]*ev\$static[^ ,]*' report); do
  if test -f "$file"; then echo "kept: $file"; else echo "missing: $file"; fi
done
left "a failure"

# The static program, and what -dstatic prints, are the same at every
# compilation
cp 'ev$static.cmo' first.cmo
unit "$failing" -dstatic > dump1 2>&1 || true
unit "$failing" -dstatic > dump2 2>&1 || true
if cmp -s first.cmo 'ev$static.cmo'; then
  echo "the static program compiled again is the same"
else
  echo "the static program compiled again differs"
fi
if cmp -s dump1 dump2; then
  echo "-dstatic prints the same"
else
  echo "-dstatic prints something else"
fi

# The files kept can be run again, from another directory
mkdir -p elsewhere
status=0
(cd elsewhere &&
 "$ocamlrun" "$ocamlsrcdir/staticrun" '../ev$static.objs' l e h) || status=$?
echo "the static program kept, run again elsewhere, exits with $status"

# A success removes the files kept, and leaves nothing of its own
unit 'Expr.int Ev_a.a'
left "a success"

# So does a located failure
unit "$failing" > /dev/null 2>&1 || true
unit 'if Ev_a.a = 1 then failwith "located" else Expr.int 0' \
  > /dev/null 2>&1 || true
left "a located failure"
