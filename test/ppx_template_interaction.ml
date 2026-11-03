open Ppx_compare_lib.Builtin

(* Demonstrate that [@@deriving compare [@mode local]] is equivalent to
   [@@deriving compare ~localize]. *)
module With_compare : sig
  type t [@@deriving_inline compare]

  include sig
    [@@@ocaml.warning "-32"]

    include Ppx_compare_lib.Comparable.S with type t := t
  end
  [@@ocaml.doc "@inline"]

  [@@@end]
end = struct
  type t = int [@@deriving_inline compare]

  let _ = fun (_ : t) -> ()
  let _ = compare
  let compare = (fun a b -> compare a b : t -> t -> int)
  let _ = compare

  [@@@end]
end

(* Check that the signatures match. *)
module _ : sig
  type t [@@deriving compare]
end =
  With_compare

module _ : module type of With_compare = struct
  type t = int [@@deriving compare]
end

(* Demonstrate that [@@deriving equal [@mode local]] is equivalent to
   [@@deriving equal ~localize]. *)
module With_equal : sig
  type t [@@deriving_inline equal]

  include sig
    [@@@ocaml.warning "-32"]

    include Ppx_compare_lib.Equal.S with type t := t
  end
  [@@ocaml.doc "@inline"]

  [@@@end]
end = struct
  type t = int [@@deriving_inline equal]

  let _ = fun (_ : t) -> ()
  let _ = equal
  let equal = (fun a b -> equal a b : t -> t -> bool)
  let _ = equal

  [@@@end]
end

(* Check that the signatures match. *)
module _ : sig
  type t [@@deriving equal]
end =
  With_equal

module _ : module type of With_equal = struct
  type t = int [@@deriving equal]
end

(* Demonstrate that the name mangling used by ppx_compare and ppx_template makes it easy
   to define implementations of signatures generated for templated types. *)

module type S1_with_compare_and_equal = sig
  type 'a t = { boxed : 'a } [@@deriving compare, equal]
end

module S1_manual : S1_with_compare_and_equal = struct
  type 'a t = { boxed : 'a }

  let compare f t1 t2 = f t1.boxed t2.boxed
  let equal f t1 t2 = f t1.boxed t2.boxed
end

module S1_via_extension : S1_with_compare_and_equal = struct
  type 'a t = 'a S1_manual.t = { boxed : 'a }

  let compare (type a) compare_a = [%compare: a S1_manual.t]
  let equal (type a) equal_a = [%equal: a S1_manual.t]
end

module S1_derived : S1_with_compare_and_equal = struct
  type 'a t = { boxed : 'a } [@@deriving compare, equal]
end

module type S2_with_compare_and_equal = sig
  type ('a, 'b) t =
    { boxed_a : 'a
    ; boxed_b : 'b
    }
  [@@deriving compare, equal]
end

module S2_manual : S2_with_compare_and_equal = struct
  type ('a, 'b) t =
    { boxed_a : 'a
    ; boxed_b : 'b
    }

  let compare f_a f_b t1 t2 =
    match f_a t1.boxed_a t2.boxed_a with
    | 0 -> f_b t1.boxed_b t2.boxed_b
    | res -> res
  ;;

  let equal f_a f_b t1 t2 = f_a t1.boxed_a t2.boxed_a && f_b t1.boxed_b t2.boxed_b
end

module S2_via_extension : S2_with_compare_and_equal = struct
  type ('a, 'b) t = ('a, 'b) S2_manual.t =
    { boxed_a : 'a
    ; boxed_b : 'b
    }

  let compare (type a b) compare_a compare_b = [%compare: (a, b) S2_manual.t]
  let equal (type a b) equal_a equal_b = [%equal: (a, b) S2_manual.t]
end

module S2_derived : S2_with_compare_and_equal = struct
  type ('a, 'b) t =
    { boxed_a : 'a
    ; boxed_b : 'b
    }
  [@@deriving compare, equal]
end

(* Demonstrate that [[%equal: _] [@mode m]] is equivalent to
   [@@deriving equal [@mode local]] for [m = (global, local)] and similary for [%compare]
   and [%compare.equal].
*)
module _ : sig
  type t [@@deriving_inline compare, equal]

  include sig
    [@@@ocaml.warning "-32"]

    include Ppx_compare_lib.Comparable.S with type t := t
    include Ppx_compare_lib.Equal.S with type t := t
  end
  [@@ocaml.doc "@inline"]

  [@@@end]

  val equal_via_compare : t -> t -> bool
end = struct
  type t = string

  let compare = [%compare: string]
  let equal = [%equal: string]
  let equal_via_compare = [%compare.equal: string]
end
