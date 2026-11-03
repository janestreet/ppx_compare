open! Base

module Localize_prevents_flag_from_raising = struct
  type t = int [@@deriving compare]
end

module Underscore_global_prevents_flag_from_raising = struct
  type t = int [@@deriving compare]
end

module Ppx_template_explicit_prevents_flag_from_raising = struct
  module Local = struct
    type t = int [@@deriving compare]
  end

  module Global = struct
    type t = int [@@deriving compare]
  end

  module Both = struct
    type t = int [@@deriving compare]
  end
end

module Extension_points_do_not_require_explicit_locality = struct
  type t = int
  type compare = [%compare: t]

  let [%compare: t] = [%compare: t]
  let [%equal: t] = [%equal: t]
  let equal_via_compare = [%compare.equal: t]
end
