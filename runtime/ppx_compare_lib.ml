open Basement.Or_null_shim.Export
open! Basement.Primitives
include Ppx_compare_lib_intf.Definitions

[@@@warning "-incompatible-with-upstream"]

external ( = ) : (int[@local_opt]) -> (int[@local_opt]) -> bool @@ portable = "%equal"
external ( <> ) : (int[@local_opt]) -> (int[@local_opt]) -> bool @@ portable = "%notequal"
external compare : (int[@local_opt]) -> (int[@local_opt]) -> int @@ portable = "%compare"
external equal : (int[@local_opt]) -> (int[@local_opt]) -> bool @@ portable = "%equal"

module Poly = struct
  external compare : ('a[@local_opt]) -> ('a[@local_opt]) -> int @@ portable = "%compare"
  external equal : ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ portable = "%equal"
end

external box_float
  :  (float#[@local_opt])
  -> (float[@local_opt])
  @@ portable
  = "%box_float"

external box_int32
  :  (Int32_u.t[@local_opt])
  -> (int32[@local_opt])
  @@ portable
  = "%box_int32"

external box_int64
  :  (Int64_u.t[@local_opt])
  -> (int64[@local_opt])
  @@ portable
  = "%box_int64"

external box_nativeint
  :  Nativeint_u.t
  -> (nativeint[@local_opt])
  @@ portable
  = "%box_nativeint"

module Array = struct
  external length
    : ('a : any mod separable).
    'a array @ local -> int
    @@ portable
    = "%array_length"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    'a array @ local -> int -> 'a
    @@ portable
    = "%array_unsafe_get"
  [@@layout_poly]
end

module Iarray = struct
  type ('a : any mod separable) t = 'a Basement.Stdlib_iarray_labels.t

  external length
    : ('a : any mod separable).
    'a t @ local -> int
    @@ portable
    = "%array_length"
  [@@layout_poly]

  external unsafe_get
    : ('a : any mod separable).
    'a t @ local -> int -> 'a
    @@ portable
    = "%array_unsafe_get"
  [@@layout_poly]
end

let compare_abstract ~type_name _ _ =
  Printf.ksprintf
    failwith
    "Compare called on the type %s, which is abstract in an implementation."
    type_name
;;

let equal_abstract ~type_name _ _ =
  Printf.ksprintf
    failwith
    "Equal called on the type %s, which is abstract in an implementation."
    type_name
;;

module Builtin = struct
  [%%template
  [@@@mode.default l = (global, local)]

  let compare_bool : (bool compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_char : (char compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_float : (float compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_int : (int compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_int32 : (int32 compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_int64 : (int64 compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_nativeint : (nativeint compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_string : (string compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_bytes : (bytes compare[@mode l]) = fun x y -> Poly.compare x y
  let compare_unit : (unit compare[@mode l]) = fun x y -> Poly.compare x y

  let[@inline] [@zero_alloc] compare_float_u x y =
    Poly.compare (box_float x) (box_float y)
  ;;

  let[@inline] [@zero_alloc] compare_int32_u x y =
    Poly.compare (box_int32 x) (box_int32 y)
  ;;

  let[@inline] [@zero_alloc] compare_int64_u x y =
    Poly.compare (box_int64 x) (box_int64 y)
  ;;

  let[@inline] [@zero_alloc] compare_nativeint_u x y =
    Poly.compare (box_nativeint x) (box_nativeint y)
  ;;

  let rec compare_list compare_elt (a @ l) (b @ l) =
    match a, b with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | x :: xs, y :: ys ->
      let res = compare_elt x y in
      if res <> 0 then res else (compare_list [@mode l]) compare_elt xs ys
  ;;

  let compare_option compare_elt (a @ l) (b @ l) =
    match a, b with
    | None, None -> 0
    | None, Some _ -> -1
    | Some _, None -> 1
    | Some a, Some b -> compare_elt a b
  ;;

  let compare_or_null compare_elt (a @ l) (b @ l) =
    match a, b with
    | Null, Null -> 0
    | Null, This _ -> -1
    | This _, Null -> 1
    | This a, This b -> compare_elt a b
  ;;]

  [%%template
  [@@@kind.default k = base_or_null]

  let compare_array_internal
    (type a : k mod separable)
    compare_elt
    (a : a array @ local)
    (b : a array @ local)
    =
    if a == b
    then 0
    else (
      let len_a = Array.length a in
      let len_b = Array.length b in
      let ret = compare len_a len_b in
      if ret <> 0
      then ret
      else (
        let rec loop i =
          if i = len_a
          then 0
          else (
            let l = Array.unsafe_get a i
            and r = Array.unsafe_get b i in
            let res = compare_elt l r in
            if res <> 0 then res else loop (i + 1))
        in
        loop 0 [@nontail]))
  ;;

  let[@mode __ = (global, local)] compare_array = [%eta3 compare_array_internal [@kind k]]]

  [%%template
  [@@@kind.default k = base_or_null]

  let compare_iarray_internal
    (type a : k mod separable)
    compare_elt
    (a : a Iarray.t @ local)
    (b : a Iarray.t @ local)
    =
    if a == b
    then 0
    else (
      let len_a = Iarray.length a in
      let len_b = Iarray.length b in
      let ret = compare len_a len_b in
      if ret <> 0
      then ret
      else (
        let rec loop i =
          if i = len_a
          then 0
          else (
            let l = Iarray.unsafe_get a i
            and r = Iarray.unsafe_get b i in
            let res = compare_elt l r in
            if res <> 0 then res else loop (i + 1))
        in
        loop 0 [@nontail]))
  ;;

  let[@mode __ = (local, global)] compare_iarray =
    [%eta3 compare_iarray_internal [@kind k]]
  ;;]

  [%%template
  [@@@kind.default __ = value_or_null mod external64]
  [@@@mode.default l = (global, local)]

  let compare_array = (compare_array [@kind value_or_null] [@mode l])
  let compare_iarray = (compare_iarray [@kind value_or_null] [@mode l])]

  [%%template
  let compare_ref_internal compare_elt (a @ local) (b @ local) = compare_elt !a !b
  let[@mode __ = (global, local)] compare_ref = [%eta3 compare_ref_internal]]

  [%%template
  [@@@mode.default l = (global, local)]

  let equal_bool : (bool equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_char : (char equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_int : (int equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_int32 : (int32 equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_int64 : (int64 equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_nativeint : (nativeint equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_string : (string equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_bytes : (bytes equal[@mode l]) = fun x y -> Poly.equal x y
  let equal_unit : (unit equal[@mode l]) = fun x y -> Poly.equal x y

  (* [Poly.equal] is IEEE compliant, which is not what we want here. *)
  let equal_float x y = equal_int ((compare_float [@mode l]) x y) 0
  let[@inline] [@zero_alloc] equal_float_u x y = equal_int (compare_float_u x y) 0
  let[@inline] [@zero_alloc] equal_int32_u x y = Poly.equal (box_int32 x) (box_int32 y)
  let[@inline] [@zero_alloc] equal_int64_u x y = Poly.equal (box_int64 x) (box_int64 y)

  let[@inline] [@zero_alloc] equal_nativeint_u x y =
    Poly.equal (box_nativeint x) (box_nativeint y)
  ;;

  let rec equal_list equal_elt (a @ l) (b @ l) =
    match a, b with
    | [], [] -> true
    | [], _ | _, [] -> false
    | x :: xs, y :: ys -> equal_elt x y && (equal_list [@mode l]) equal_elt xs ys
  ;;

  let equal_option equal_elt (a @ l) (b @ l) =
    match a, b with
    | None, None -> true
    | None, Some _ | Some _, None -> false
    | Some a, Some b -> equal_elt a b
  ;;]

  [%%template
  [@@@kind.default k = base_or_null]

  let equal_array_internal
    (type a : k mod separable)
    equal_elt
    (a : a array @ local)
    (b : a array @ local)
    =
    a == b
    ||
    let len_a = Array.length a in
    let len_b = Array.length b in
    equal len_a len_b
    &&
    let rec loop i =
      i = len_a
      ||
      let l = Array.unsafe_get a i
      and r = Array.unsafe_get b i in
      equal_elt l r && loop (i + 1)
    in
    loop 0 [@nontail]
  ;;

  let[@mode __ = (local, global)] equal_array = [%eta3 equal_array_internal [@kind k]]]

  [%%template
  [@@@kind.default k = base_or_null]

  let equal_iarray_internal
    (type a : k mod separable)
    equal_elt
    (a : a Iarray.t @ local)
    (b : a Iarray.t @ local)
    =
    a == b
    ||
    let len_a = Iarray.length a in
    let len_b = Iarray.length b in
    equal len_a len_b
    &&
    let rec loop i =
      i = len_a
      ||
      let l = Iarray.unsafe_get a i
      and r = Iarray.unsafe_get b i in
      equal_elt l r && loop (i + 1)
    in
    loop 0 [@nontail]
  ;;

  let[@mode __ = (local, global)] equal_iarray = [%eta3 equal_iarray_internal [@kind k]]]

  [%%template
  [@@@kind.default __ = value_or_null mod external64]
  [@@@mode.default l = (global, local)]

  let equal_array = (equal_array [@kind value_or_null] [@mode l])
  let equal_iarray = (equal_iarray [@kind value_or_null] [@mode l])]

  [%%template
  let equal_ref_internal equal_elt (a @ local) (b @ local) = equal_elt !a !b
  let[@mode __ = (local, global)] equal_ref = [%eta3 equal_ref_internal]]
end
