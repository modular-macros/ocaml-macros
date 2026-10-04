#!/bin/sh
# Compiles a unit mof, by the compiler that $1 names, whose compilation
# fails at one of its stages, in a directory of its own for each stage,
# and a client of its compile-time part; reports whether the compile-time
# object of mof is at its name, and what the client does.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
ocamlc () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
case "$1" in
  byte)
    compile () { ocamlc "$@"; }
    obj=cmo; run () { "$ocamlrun" "$1"; };;
  native)
    compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; }
    obj=cmx; run () { "./$1"; };;
esac

# A fresh directory for each stage, with the client
stage () {
  cd "$top"
  mkdir "$1"
  cd "$1"
  printf 'let () = Printf.printf "%%d\\n" $(Expr.int Mof.n)\n' > client.ml
}
top=$(pwd)

# The compilation of mof, which fails, with the flags given; the message
# of the system on a file that cannot be written is left out
fails () {
  if compile "$@" -c mof.ml > mof.log 2>&1; then echo "mof compiled";
  else
    echo "mof failed: $(grep -E '^Error' mof.log |
      sed -e "s|I/O error: mof[.]$obj: .*|I/O error on mof.<obj>|")"
  fi
}

# Whether the object of mof is at its name, and anything else of it
object () {
  if test -f 'mof$macros.cmo'; then echo "the object of mof is there"
  else echo "no object of mof"; fi
  others=$(ls -a | grep -F 'mof$macros' | grep -v -x -F 'mof$macros.cmo' \
           || true)
  if test -n "$others"; then echo "also: $others"; fi
}

# What a client compiled now does
client () {
  if compile client.ml -o client.exe > client.log 2>&1; then
    echo "the client prints $(run client.exe)"
  else
    echo "the client is rejected: $(grep -o -E 'Cannot find [^ ]*' client.log)"
  fi
}

echo "-- the static program fails"
stage static-program
printf '$let n = 42\nlet () = $(failwith "unfinished")\n' > mof.ml
fails
object
client

echo "-- the back end fails"
stage back-end
printf '$let n = 42\n' > mof.ml
mkdir "mof.$obj"
fails
object
client

echo "-- a warning is an error"
stage fatal-warning
printf '$let n = 42\nlet f x = let y = 1 in x\n' > mof.ml
fails -w +26 -warn-error +26
object
client

echo "-- the compilation succeeds"
stage success
printf '%s\n' '$let n = 42' \
  'let () = print_endline $(Expr.string' \
  '  (if Sys.file_exists "mof$macros.cmo" then "at its name" else "not at its name"))' \
  > mof.ml
compile -c mof.ml
echo "during the run of the static program, the object of mof is $(
  compile "mof.$obj" -o mof.exe && run mof.exe)"
object
client

echo "-- an earlier compilation of another version succeeded"
stage earlier-version
printf '$let n = 1\n' > mof.ml
compile -c mof.ml
cp 'mof$macros.cmo' earlier.cmo
printf '$let n = 42\nlet () = $(failwith "unfinished")\n' > mof.ml
fails
if cmp -s earlier.cmo 'mof$macros.cmo'; then
  echo "the object of mof is that of the earlier compilation"
else
  object
fi
client

echo "-- ocamlc compiled the unit, and then this compiler's back end fails"
stage two-compilations
printf '$let n = 42\n' > mof.ml
ocamlc -c mof.ml
cp 'mof$macros.cmo' earlier.cmo
rm -f "mof.$obj"
mkdir "mof.$obj"
fails
if cmp -s earlier.cmo 'mof$macros.cmo'; then
  echo "the object of mof is that of the earlier compilation"
else
  object
fi
client
