module A = struct module J = Module_of_aliases_lib.G end

module B = struct
  module In = struct module J = Module_of_aliases_lib.G end
  let z = 5
end

module F (P : sig end) = struct module L = Module_of_aliases_lib.T end
