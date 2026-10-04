#!/bin/sh
# Compiles units, by the compiler that $1 names, whose compile-time
# effects no other unit can name, and reports for each what its
# compilation prints and whether its compile-time object is written;
# then compiles the unit with one more static binding, t, and a client
# that names t, and reports what the compilation of the client prints.

set -e
export LC_ALL=C

flags="-nostdlib -I $ocamlsrcdir/stdlib -I $ocamlsrcdir/runtime"
case "$1" in
  byte) compile () { "$ocamlrun" "$ocamlc_byte" $flags "$@"; };;
  native) compile () { "$ocamlrun" "$ocamlopt_byte" $flags "$@"; };;
esac

printed () { if test -s "$1"; then cat "$1"; echo; else echo "nothing"; fi; }

cat > tmpl.ml <<'END'
module T $(X : sig end) : sig val v : int end = struct
  $let _ = print_string "[static binding of the instance]"
  let v = $(print_string "[splice of the instance]"; << 1 >>)
end
module Outer = struct module K = struct $let c = 5 end end
END
compile -c tmpl.ml

# unit name Name description source [interface]
unit () {
  echo "-- $3"
  printf '%s\n' "$4" > "$1.ml"
  printf '%s\n$let t = 5\n' "$4" > "$1_t.ml"
  if test -n "$5"; then
    printf '%s\n' "$5" > "$1.mli"
    printf '%s\n$val t : int\n' "$5" > "$1_t.mli"
    compile -c "$1.mli" "$1_t.mli"
  fi
  compile -c "$1.ml" > own.out
  echo "its compilation prints: $(printed own.out)"
  if test -f "$1\$macros.cmo"; then
    echo "its compile-time object is written"
  else
    echo "it has no compile-time object"
  fi
  compile -c "$1_t.ml" > /dev/null
  printf 'let n = $(Expr.int %s_t.t)\n' "$2" > "client_$1.ml"
  compile -c "client_$1.ml" > client.out
  echo "the compilation of a client that names t prints: $(printed client.out)"
}

unit splice Splice "a splice" \
'let r = $(print_string "[splice]"; << 1 >>)'

unit hidden Hidden "a static binding that the interface hides" \
'$let s = print_string "[static binding]"; 3
let r = 1' \
'val r : int'

unit nameless Nameless "a static binding of no name" \
'$let () = print_string "[static binding]"
let r = 1'

unit ascribed Ascribed \
"a static binding that the signature of its module hides" \
'module N : sig end = struct $let s = print_string "[static binding]"; 3 end
let r = 1'

unit opened Opened "a static binding of an opened structure" \
'open struct $let s = print_string "[static binding]"; 3 end
let r = 1'

unit instance Instance \
"an application of a template whose result has no compile-time component" \
'module E = struct end
module I = Tmpl.T$(E)
let r = I.v'

unit path Path "an open of a unit that has compile-time components" \
'open Tmpl
let r = 1'

unit copies Copies "a module that includes a module of another unit" \
'module C = struct include Tmpl.Outer end
let r = 1'

unit aliases Aliases "modules that hold only aliases of a template" \
'module A = struct module M = struct module L = Tmpl.T end end
module F (P : sig end) = struct module L = Tmpl.T end
let r = 1'
