open Ppx_compare_lib.Builtin

module Variants = struct
  type t =
    | A
    | B
    | C of string
    | D
    | E
    | F of int
    | G
  [@@deriving_inline compare]

  let _ = fun (_ : t) -> ()

  let compare =
    (fun a__001_ b__002_ ->
       if Stdlib.( == ) a__001_ b__002_
       then 0
       else (
         match a__001_, b__002_ with
         | A, A -> 0
         | A, _ -> -1
         | _, A -> 1
         | B, B -> 0
         | B, _ -> -1
         | _, B -> 1
         | C _a__003_, C _b__004_ -> compare_string _a__003_ _b__004_
         | C _, _ -> -1
         | _, C _ -> 1
         | D, D -> 0
         | D, _ -> -1
         | _, D -> 1
         | E, E -> 0
         | E, _ -> -1
         | _, E -> 1
         | F _a__005_, F _b__006_ -> compare_int _a__005_ _b__006_
         | F _, _ -> -1
         | _, F _ -> 1
         | G, G -> 0)
     : t -> t -> int)
  ;;

  let _ = compare

  [@@@end]
end
