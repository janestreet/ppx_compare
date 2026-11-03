open Basement.Or_null_shim.Export
open! Basement.Primitives
include Ppx_compare_lib_intf.Definitions

external ( = ) : (int[@local_opt]) -> (int[@local_opt]) -> bool = "%equal"
external ( <> ) : (int[@local_opt]) -> (int[@local_opt]) -> bool = "%notequal"
external compare : (int[@local_opt]) -> (int[@local_opt]) -> int = "%compare"
external equal : (int[@local_opt]) -> (int[@local_opt]) -> bool = "%equal"

module Poly = struct
  external compare : ('a[@local_opt]) -> ('a[@local_opt]) -> int = "%compare"
  external equal : ('a[@local_opt]) -> ('a[@local_opt]) -> bool = "%equal"
end

let box_float x = x
let box_int32 x = x
let box_int64 x = x
let box_nativeint x = x

module Array = struct
  external length : 'a. 'a array -> int = "%array_length" [@@layout_poly]
  external unsafe_get : 'a. 'a array -> int -> 'a = "%array_unsafe_get" [@@layout_poly]
end

module Iarray = struct
  type 'a t = 'a Basement.Stdlib_iarray_labels.t

  external length : 'a. 'a t -> int = "%array_length" [@@layout_poly]
  external unsafe_get : 'a. 'a t -> int -> 'a = "%array_unsafe_get" [@@layout_poly]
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
  let compare_bool : bool compare = fun x y -> Poly.compare x y
  let compare_char : char compare = fun x y -> Poly.compare x y
  let compare_float : float compare = fun x y -> Poly.compare x y
  let compare_int : int compare = fun x y -> Poly.compare x y
  let compare_int32 : int32 compare = fun x y -> Poly.compare x y
  let compare_int64 : int64 compare = fun x y -> Poly.compare x y
  let compare_nativeint : nativeint compare = fun x y -> Poly.compare x y
  let compare_string : string compare = fun x y -> Poly.compare x y
  let compare_bytes : bytes compare = fun x y -> Poly.compare x y
  let compare_unit : unit compare = fun x y -> Poly.compare x y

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

  let rec compare_list compare_elt a b =
    match a, b with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | x :: xs, y :: ys ->
      let res = compare_elt x y in
      if res <> 0 then res else compare_list compare_elt xs ys
  ;;

  let compare_option compare_elt a b =
    match a, b with
    | None, None -> 0
    | None, Some _ -> -1
    | Some _, None -> 1
    | Some a, Some b -> compare_elt a b
  ;;

  let compare_or_null compare_elt a b =
    match a, b with
    | Null, Null -> 0
    | Null, This _ -> -1
    | This _, Null -> 1
    | This a, This b -> compare_elt a b
  ;;

  let compare_array_internal (type a) compare_elt (a : a array) (b : a array) =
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

  let compare_array = [%eta3 compare_array_internal]

  let compare_iarray_internal (type a) compare_elt (a : a Iarray.t) (b : a Iarray.t) =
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

  let compare_iarray = [%eta3 compare_iarray_internal]
  let compare_ref_internal compare_elt a b = compare_elt !a !b
  let compare_ref = [%eta3 compare_ref_internal]
  let equal_bool : bool equal = fun x y -> Poly.equal x y
  let equal_char : char equal = fun x y -> Poly.equal x y
  let equal_int : int equal = fun x y -> Poly.equal x y
  let equal_int32 : int32 equal = fun x y -> Poly.equal x y
  let equal_int64 : int64 equal = fun x y -> Poly.equal x y
  let equal_nativeint : nativeint equal = fun x y -> Poly.equal x y
  let equal_string : string equal = fun x y -> Poly.equal x y
  let equal_bytes : bytes equal = fun x y -> Poly.equal x y
  let equal_unit : unit equal = fun x y -> Poly.equal x y

  (* [Poly.equal] is IEEE compliant, which is not what we want here. *)
  let equal_float x y = equal_int (compare_float x y) 0
  let[@inline] [@zero_alloc] equal_float_u x y = equal_int (compare_float_u x y) 0
  let[@inline] [@zero_alloc] equal_int32_u x y = Poly.equal (box_int32 x) (box_int32 y)
  let[@inline] [@zero_alloc] equal_int64_u x y = Poly.equal (box_int64 x) (box_int64 y)

  let[@inline] [@zero_alloc] equal_nativeint_u x y =
    Poly.equal (box_nativeint x) (box_nativeint y)
  ;;

  let rec equal_list equal_elt a b =
    match a, b with
    | [], [] -> true
    | [], _ | _, [] -> false
    | x :: xs, y :: ys -> equal_elt x y && equal_list equal_elt xs ys
  ;;

  let equal_option equal_elt a b =
    match a, b with
    | None, None -> true
    | None, Some _ | Some _, None -> false
    | Some a, Some b -> equal_elt a b
  ;;

  let equal_array_internal (type a) equal_elt (a : a array) (b : a array) =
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

  let equal_array = [%eta3 equal_array_internal]

  let equal_iarray_internal (type a) equal_elt (a : a Iarray.t) (b : a Iarray.t) =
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

  let equal_iarray = [%eta3 equal_iarray_internal]
  let equal_ref_internal equal_elt a b = equal_elt !a !b
  let equal_ref = [%eta3 equal_ref_internal]
end
