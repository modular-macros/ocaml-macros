(* No application and no splice: the unit has no static program, and the
   translation of the compile-time object reports. *)

module F $() = struct
  let f y = y + 1 [@@inline] [@@inline]
end

module G () = struct
  module F $() = struct
    let f y = y + 2 [@@inline] [@@inline]
  end
end

module T $() = struct
  module F $() = struct
    let f y = y + 3 [@@inline] [@@inline]
  end
end
