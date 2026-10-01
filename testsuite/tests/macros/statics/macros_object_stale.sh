#!/bin/sh
# Compiles two versions of a unit mos, by the compiler that $1 names: the
# first in the default mode, which writes its compile-time object, and the
# second under -macros-object none; then a client of its compile-time
# part, there and in a directory where only the second was compiled.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
case "$1" in
  byte)
    compile () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
    run () { "$ocamlrun" "$1"; };;
  native)
    compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; }
    run () { "./$1"; };;
esac

# What a client compiled now does
client () {
  printf 'let () = Printf.printf "%%d\\n" $(Expr.int Mos.n)\n' > client.ml
  if compile client.ml -o client.exe > client.log 2>&1; then
    echo "the client prints $(run client.exe)"
  else
    echo "the client is rejected: $(grep -o -E 'Cannot find [^ ]*' client.log)"
  fi
}

echo "-- a first version, then a second under -macros-object none"
printf '$let n = 1\n' > mos.ml
compile -c mos.ml
cp 'mos$macros.cmo' earlier.cmo
printf '$let n = 42\n' > mos.ml
compile -macros-object none -c mos.ml
if cmp -s earlier.cmo 'mos$macros.cmo'; then
  echo "the object of mos is that of the first version"
else
  echo "the object of mos changed"
fi
client

echo "-- the second version alone, under -macros-object none"
mkdir alone
cp mos.ml alone
cd alone
compile -macros-object none -c mos.ml
client
