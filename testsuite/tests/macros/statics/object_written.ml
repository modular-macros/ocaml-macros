(* TEST
 readonly_files = "object_written.sh";
 {
   setup-ocamlc.byte-build-env;
   script = "sh object_written.sh byte";
   script;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   script = "sh object_written.sh native";
   script;
   check-program-output;
 }
*)

(* A unit has a compile-time object when its compile-time part has code:
   a static binding, whether or not another unit can name what it
   binds, or an application of a template.  A unit whose only
   compile-time code is in its splices has none, and neither has one
   that opens a module of another unit, or whose modules hold only
   aliases of modules with compile-time components; a module that
   includes one stores its components, and its unit has an object.  When the object is loaded,
   for a client that names a static binding of the unit, every static
   binding of the unit is evaluated, and no splice.  The script
   object_written.sh compiles the units; this file is not compiled. *)
