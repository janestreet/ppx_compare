open! Base

(* NOTE: I tried to add the flag to an mlt but got the following error:

   {[
     Error: It is currently not possible to pass preprocessor flags to toplevel expect
     tests.
   ]}

   So I'm using this library to manually test that it works.
*)

module Localize_prevents_flag_from_raising : sig
  type t = int [@@deriving compare]
end

module Underscore_global_prevents_flag_from_raising : sig
  type t = int [@@deriving compare]
end

module Ppx_template_explicit_prevents_flag_from_raising : sig
  module Local : sig
    type t = int [@@deriving compare]
  end

  module Global : sig
    type t = int [@@deriving compare]
  end

  module Both : sig
    type t = int [@@deriving compare]
  end
end

module Extension_points_do_not_require_explicit_locality : sig
  type t = int
  type compare = [%compare: t]

  val compare : compare
  val equal : [%equal: t]
  val equal_via_compare : [%compare.equal: t]
end
