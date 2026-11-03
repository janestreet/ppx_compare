(** Runtime support for auto-generated comparators. Users are not intended to use this
    module directly. *)

open Basement.Or_null_shim.Export
open Basement.Primitives

module Definitions = struct
  type 'a compare = 'a -> 'a -> int
  type 'a equal = 'a -> 'a -> bool

  module Comparable = struct
    module type S = sig
      type t

      val compare : t compare
    end

    module type S1 = sig
      type 'a t

      val compare : 'a compare -> 'a t compare
    end

    module type S2 = sig
      type ('a, 'b) t

      val compare : 'a compare -> 'b compare -> ('a, 'b) t compare
    end

    module type S3 = sig
      type ('a, 'b, 'c) t

      val compare : 'a compare -> 'b compare -> 'c compare -> ('a, 'b, 'c) t compare
    end
  end

  module Equal = struct
    module type S = sig
      type t

      val equal : t equal
    end

    module type S1 = sig
      type 'a t

      val equal : 'a equal -> 'a t equal
    end

    module type S2 = sig
      type ('a, 'b) t

      val equal : 'a equal -> 'b equal -> ('a, 'b) t equal
    end

    module type S3 = sig
      type ('a, 'b, 'c) t

      val equal : 'a equal -> 'b equal -> 'c equal -> ('a, 'b, 'c) t equal
    end
  end
end

module type Ppx_compare_lib = sig
  include module type of struct
    include Definitions
  end

  (** Raise when fully applied *)
  val compare_abstract : type_name:string -> _ compare

  val equal_abstract : type_name:string -> _ equal

  module Builtin : sig
    val compare_bool : bool compare [@@zero_alloc arity 2]
    val compare_char : char compare [@@zero_alloc arity 2]
    val compare_float : float compare [@@zero_alloc arity 2]
    val compare_int : int compare [@@zero_alloc arity 2]
    val compare_int32 : int32 compare [@@zero_alloc arity 2]
    val compare_int64 : int64 compare [@@zero_alloc arity 2]
    val compare_nativeint : nativeint compare [@@zero_alloc arity 2]
    val compare_string : string compare [@@zero_alloc arity 2]
    val compare_bytes : bytes compare [@@zero_alloc arity 2]
    val compare_unit : unit compare [@@zero_alloc arity 2]
    val compare_array : 'a. 'a compare -> 'a array compare
    val compare_iarray : 'a. 'a compare -> 'a Basement.Stdlib_iarray_labels.t compare
    val compare_list : 'a. 'a compare -> 'a list compare
    val compare_option : 'a. 'a compare -> 'a option compare
    val compare_or_null : 'a compare -> 'a or_null compare
    val compare_ref : 'a. 'a compare -> 'a ref compare
    val equal_bool : bool equal [@@zero_alloc arity 2]
    val equal_char : char equal [@@zero_alloc arity 2]
    val equal_float : float equal [@@zero_alloc arity 2]
    val equal_int : int equal [@@zero_alloc arity 2]
    val equal_int32 : int32 equal [@@zero_alloc arity 2]
    val equal_int64 : int64 equal [@@zero_alloc arity 2]
    val equal_nativeint : nativeint equal [@@zero_alloc arity 2]
    val equal_string : string equal [@@zero_alloc arity 2]
    val equal_bytes : bytes equal [@@zero_alloc arity 2]
    val equal_unit : unit equal [@@zero_alloc arity 2]
    val equal_array : 'a. 'a equal -> 'a array equal
    val equal_iarray : 'a. 'a equal -> 'a Basement.Stdlib_iarray_labels.t equal
    val equal_list : 'a. 'a equal -> 'a list equal
    val equal_option : 'a. 'a equal -> 'a option equal
    val equal_ref : 'a. 'a equal -> 'a ref equal

    (** Unboxed numeric types *)

    val compare_float_u : float compare [@@zero_alloc arity 2]
    val compare_int32_u : Int32_u.t compare [@@zero_alloc arity 2]
    val compare_int64_u : Int64_u.t compare [@@zero_alloc arity 2]
    val compare_nativeint_u : Nativeint_u.t compare [@@zero_alloc arity 2]
    val equal_float_u : float equal [@@zero_alloc arity 2]
    val equal_int32_u : Int32_u.t equal [@@zero_alloc arity 2]
    val equal_int64_u : Int64_u.t equal [@@zero_alloc arity 2]
    val equal_nativeint_u : Nativeint_u.t equal [@@zero_alloc arity 2]
  end
end
