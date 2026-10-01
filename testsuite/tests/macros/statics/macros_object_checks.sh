#!/bin/sh
# Compiles units mc, by the compiler that $1 names, under each mode of
# -macros-object, with and without an unrelated splice, and reports the
# diagnostics of each unit once, and whether they are the same in every
# compilation; then compiles a valid unit under each mode and reports
# what is written.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
case "$1" in
  byte)
    compile () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
    objects="mc.cmo";;
  native)
    compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; }
    objects="mc.cmx mc.o";;
esac

# check name source: the diagnostics of the unit mc of the source given,
# compiled under each mode, without and then with an unrelated splice
# after it
check () {
  echo "-- $1"
  first=
  same=yes
  for splice in without with; do
    for mode in auto always none; do
      dir="$1-$splice-$mode"
      mkdir "$dir"
      printf '%s\n' "$2" > "$dir/mc.ml"
      if test "$splice" = with; then
        printf 'let unrelated = $(Expr.int 0)\n' >> "$dir/mc.ml"
      fi
      (cd "$dir" &&
       if compile -macros-object "$mode" -c mc.ml > diagnostics 2>&1
       then echo "accepted" >> diagnostics
       else echo "rejected" >> diagnostics; fi)
      if test -z "$first"; then
        first="$dir/diagnostics"
        cat "$first"
      elif ! cmp -s "$first" "$dir/diagnostics"; then
        same=no
        echo "differs $splice the unrelated splice under $mode:"
        cat "$dir/diagnostics"
      fi
    done
  done
  if test "$same" = yes; then
    echo "the same under auto, always and none," \
      "with and without the unrelated splice"
  fi
}

check "a static binding that captures a run-time name of its unit" \
'let n = 42
$let q = << n >>'

check "an object in a static binding" \
'$let o = object method m = 1 end'

check "a static binding that captures a run-time name, under an open" \
'let n = 42
open struct $let q = << n >> end'

check "an object in a generator" \
'$let[..] g () = ignore (object end); << 1 >>'

check "an object in a splice, and in a later static binding" \
'let z = $(ignore (object end); Expr.int 0)
$let o = object method m = 1 end'

check "a warning of the translation of a static binding" \
'$let v = let f = fun y -> y + 1 [@@inline] [@@inline] in f 1'

check "a warning of the simplification of a static binding" \
'$let rec f n = if n = 0 then 0 else 1 + (f [@tailcall]) (n - 1)'

echo "-- a valid unit"
for mode in auto always none; do
  mkdir "valid-$mode"
  printf '%s\n' 'let n = 42' '$let q = << Stdlib.succ 1 >>' > "valid-$mode/mc.ml"
  (cd "valid-$mode" && compile -macros-object "$mode" -c mc.ml)
  written=$(cd "valid-$mode" && ls -a | grep -F 'mc$' || true)
  echo "$mode: ${written:-no compile-time object}"
done
same=yes
for mode in always none; do
  for object in $objects; do
    cmp -s "valid-auto/$object" "valid-$mode/$object" || same=no
  done
done
if test "$same" = yes; then
  echo "the object of the unit is the same under auto, always and none"
else
  echo "the object of the unit differs between the modes"
fi
