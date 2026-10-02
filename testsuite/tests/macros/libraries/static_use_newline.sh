#!/bin/sh
# Compiles static_use_newline.ml in a directory whose name has a newline,
# with an object of that directory given to -static-use, by the compiler
# that $1 names, runs the program, lists what of the runs of the static
# program is left in the directory, and compiles the unit again to
# compare the objects.

set -e

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
case "$1" in
  byte)
    compile () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; }
    obj=cmo; exe=byte;;
  native)
    compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; }
    obj=cmx; exe=opt;;
esac

dir=$(printf 'lib\nsecond')
mkdir -p "$dir"
cp static_use_newline.ml "$dir/"
printf 'let n = 42\n' > "$dir/static_use_newline_helper.ml"
"$ocamlrun" "$ocamlc_byte" $flags -c "$dir/static_use_newline_helper.ml"

unit () {
  compile -I-static "$dir" -static-use "$dir/static_use_newline_helper.cmo" \
    -c "$dir/static_use_newline.ml"
}

unit
compile "$dir/static_use_newline.$obj" -o "$dir/program.$exe"
if test "$1" = byte; then "$ocamlrun" "$dir/program.$exe"
else "$dir/program.$exe"; fi

left=$(ls -a "$dir" | grep -F '$static' || true)
echo "left of the runs: ${left:-nothing}"

cp "$dir/static_use_newline.$obj" first.$obj
unit
if cmp -s first.$obj "$dir/static_use_newline.$obj"; then
  echo "the object compiled again is the same"
else
  echo "the object compiled again differs"
fi
