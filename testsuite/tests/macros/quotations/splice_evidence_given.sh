#!/bin/sh
# Compiles a unit eg, by the compiler that $1 names, whose static program
# exits with a failing status while it uses an object given whole and two
# archives cut down; reports what is kept, and runs the runner by hand.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
ocamlc () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
case "$1" in
  byte) compile () { ocamlc "$@"; };;
  native) compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; };;
esac
runner () { "$ocamlrun" "$ocamlsrcdir/staticrun" "$@"; }

# Two archives of which the unit's compile-time code needs one member
# each, and an object, given whole
for u in a b c d o; do printf 'let %s = 1\n' "$u" > "eg_$u.ml"; done
ocamlc -c eg_a.ml eg_b.ml eg_c.ml eg_d.ml eg_o.ml
ocamlc -a eg_a.cmo eg_b.cmo -o eg_ab.cma
ocamlc -a eg_c.cmo eg_d.cmo -o eg_cd.cma
printf 'let x = $(if Eg_a.a + Eg_c.c = 2 then exit 3 else Expr.int 0)\n' \
  > eg.ml

status=0
compile -I-static . -static-use eg_ab.cma -static-use eg_cd.cma \
  -static-use eg_o.cmo -c eg.ml > report 2>&1 || status=$?
echo "the compilation exits with $status:"
cat report
for file in $(grep -o -E '[^ ,]*eg\$static[^ ,]*' report); do
  if test -f "$file"; then echo "kept: $file"; else echo "missing: $file"; fi
done

# The files kept, among which the object given, can be run again
mkdir -p elsewhere
status=0
(cd elsewhere &&
 runner '../eg$static.objs' l e h) || status=$?
echo "the static program kept, run again elsewhere, exits with $status"

# The runner reports an object list that it cannot read to the file of
# link errors, and a call with other arguments on its standard error
status=0
runner no-such.objs link-error e h || status=$?
written="and does not write"
if test -s link-error; then written="and writes"; fi
echo "the runner given no object list exits with $status, $written a link error"
status=0
runner a b 2> usage || status=$?
echo "the runner given two arguments exits with $status: $(cat usage)"
