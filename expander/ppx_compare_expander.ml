(* Generated code should depend on the environment in scope as little as possible. E.g.
   rather than [foo = []] do [match foo with [] ->], to eliminate the use of [=]. It is
   especially important to not use polymorphic comparisons, since we are moving more and
   more to code that doesn't have them in scope. *)

(* Note: I am introducing a few unnecessary explicit closures, (not all of them some are
   unnecessary due to the value restriction).
*)

open Stdppx
open Ppxlib
open Ast_builder.Default
include Ppx_compare_expander_intf

(* Two-argument function, possibly with [local_] arguments *)
let ptyp_arrow2 ~loc ~local_args arg1 arg2 res =
  if local_args
  then [%type: local_ [%t arg1] -> local_ [%t arg2] -> [%t res]]
  else [%type: [%t arg1] -> [%t arg2] -> [%t res]]
;;

let make_field_expr base field_name ~loc ~unboxed =
  if unboxed
  then Ppxlib_jane.Ast_builder.Default.pexp_unboxed_field base field_name ~loc
  else pexp_field base field_name ~loc
;;

let has_global_modality ~modalities ~attrs ~mut =
  let explicit_modality () =
    (* An explicit [global] modality is present *)
    List.exists modalities ~f:(function
      | { txt = Ppxlib_jane.Modality "global"; _ } -> true
      | _ -> false)
  in
  let crosses_locality () =
    (* The user manually specified that a particular type crosses locality *)
    List.exists attrs ~f:(function
      | { attr_name = { txt = "globalized"; loc = _ }
        ; attr_payload = PStr []
        ; attr_loc = _
        } as attr ->
        Attribute.mark_as_handled_manually attr;
        true
      | _ -> false)
  in
  let mutable_implied_modality () =
    (* The field of a record is mutable *)
    match mut with
    | None | Some Immutable -> false
    | Some Mutable ->
      not
        (List.exists attrs ~f:(function
          | { attr_name = { txt = "no_mutable_implied_modalities"; loc = _ }
            ; attr_payload = PStr []
            ; attr_loc = _
            } ->
            (* This is an OxCaml compiler attribute; we do not have to "handle" it. *)
            true
          | _ -> false))
  in
  explicit_modality () || crosses_locality () || mutable_implied_modality ()
;;

type kind =
  | Compare
  | Equal

module Ordering = struct
  type t =
    | Less
    | Equal
    | Greater
end

module type Params = sig
  val name : string
  val kind : kind
  val chain : expression -> expression -> expression
  val const : loc:Location.t -> Ordering.t -> expression
  val result_type : loc:Location.t -> core_type
  val poly : loc:Location.t -> expression -> expression -> expression

  val abstract
    :  loc:Location.t
    -> type_name:string
    -> expression
    -> expression
    -> expression

  module Attrs : Attrs
end

module Make_attrs (Name : sig
    val name : string
  end) : Attrs = struct
  let ignore_label_declaration =
    Attribute.declare
      (Name.name ^ ".ignore")
      Attribute.Context.label_declaration
      Ast_pattern.(pstr nil)
      ()
  ;;

  let ignore_core_type =
    Attribute.declare
      (Name.name ^ ".ignore")
      Attribute.Context.core_type
      Ast_pattern.(pstr nil)
      ()
  ;;

  let custom_core_type =
    Attribute.declare
      ("@" ^ Name.name ^ ".custom")
      Attribute.Context.core_type
      Ast_pattern.(single_expr_payload __)
      Fn.id
  ;;
end

module Compare_params : Params = struct
  let name = "compare"
  let kind = Compare

  let chain a b =
    let loc = a.pexp_loc in
    [%expr
      match [%e a] with
      | 0 -> [%e b]
      | n -> n]
  ;;

  let const ~loc (ord : Ordering.t) =
    eint
      ~loc
      (match ord with
       | Less -> -1
       | Equal -> 0
       | Greater -> 1)
  ;;

  let result_type ~loc = [%type: int]
  let poly ~loc a b = [%expr Stdlib.compare [%e a] [%e b]]

  let abstract ~loc ~type_name a b =
    [%expr
      Ppx_compare_lib.compare_abstract
        ~type_name:[%e estring ~loc type_name]
        [%e a]
        [%e b]]
  ;;

  module Attrs = Make_attrs (struct
      let name = name
    end)
end

module Equal_params : Params = struct
  let name = "equal"
  let kind = Equal

  let chain a b =
    let loc = a.pexp_loc in
    [%expr Stdlib.( && ) [%e a] [%e b]]
  ;;

  let const ~loc (ord : Ordering.t) =
    match ord with
    | Equal -> [%expr true]
    | Less | Greater -> [%expr false]
  ;;

  let result_type ~loc = [%type: bool]
  let poly ~loc a b = [%expr Stdlib.( = ) [%e a] [%e b]]

  let abstract ~loc ~type_name a b =
    [%expr
      Ppx_compare_lib.equal_abstract ~type_name:[%e estring ~loc type_name] [%e a] [%e b]]
  ;;

  module Attrs = Make_attrs (struct
      let name = name
    end)
end

module Make (Params : Params) = struct
  open Params
  module Attrs = Attrs

  let str_attributes =
    [ Attribute.T Attrs.ignore_label_declaration
    ; Attribute.T Attrs.ignore_core_type
    ; Attribute.T Attrs.custom_core_type
    ]
  ;;

  let get_attr ~loc ~compare_attr ~equal_attr ~attr_name ast =
    let error ~present ~missing =
      Location.raise_errorf
        ~loc
        "Using [@@%s.%s] without [@@%s.%s] is likely to lead to incompatible [compare] \
         and [equal] functions."
        present
        attr_name
        missing
        attr_name
    in
    let value_compare =
      Attribute.get compare_attr ast ~mark_as_seen:(Poly.equal kind Compare)
    in
    let value_equal =
      Attribute.get equal_attr ast ~mark_as_seen:(Poly.equal kind Equal)
    in
    match kind, value_compare, value_equal with
    | Compare, Some value, _ | Equal, _, Some value -> Some value
    | _, None, None -> None
    | Compare, None, Some _ -> error ~present:"equal" ~missing:"compare"
    | Equal, Some _, None -> error ~present:"compare" ~missing:"equal"
  ;;

  let core_type_custom_implementation ty =
    get_attr
      ~loc:ty.ptyp_loc
      ~compare_attr:Compare_params.Attrs.custom_core_type
      ~equal_attr:Equal_params.Attrs.custom_core_type
      ~attr_name:"custom"
      ty
  ;;

  let core_type_is_ignored ty =
    get_attr
      ~loc:ty.ptyp_loc
      ~compare_attr:Compare_params.Attrs.ignore_core_type
      ~equal_attr:Equal_params.Attrs.ignore_core_type
      ~attr_name:"ignore"
      ty
    |> Option.is_some
  ;;

  let label_is_ignored ld =
    get_attr
      ~loc:ld.pld_loc
      ~compare_attr:Compare_params.Attrs.ignore_label_declaration
      ~equal_attr:Equal_params.Attrs.ignore_label_declaration
      ~attr_name:"ignore"
      ld
    |> Option.is_some
  ;;

  let with_tuple loc ~value ~ltys ~unboxed f =
    (* generate let id_1, id_2, id_3, ... id_n = value in expr where expr is the result of
       (f [id_1, ty_1 ; id_2, ty_2; ...])
    *)
    let names_types =
      List.map ltys ~f:(fun (lbl, t) -> gen_symbol ~prefix:"t" (), lbl, t)
    in
    let pattern =
      let l = List.map names_types ~f:(fun (n, lbl, _) -> lbl, pvar ~loc n) in
      Ppxlib_jane.Ast_builder.Default.(if unboxed then ppat_unboxed_tuple else ppat_tuple)
        ~loc
        l
        Closed
    in
    let e = f (List.map names_types ~f:(fun (n, _, t) -> evar ~loc n, t)) in
    let binding = value_binding ~loc ~pat:pattern ~expr:value in
    pexp_let ~loc Nonrecursive [ binding ] e
  ;;

  let phys_equal_first a b cmp =
    let loc = cmp.pexp_loc in
    [%expr if Stdlib.( == ) [%e a] [%e b] then [%e const ~loc Equal] else [%e cmp]]
  ;;

  let rec chain_if ~loc = function
    | [] -> const ~loc Equal
    | [ x ] -> x
    | x :: xs -> chain x (chain_if ~loc:x.pexp_loc xs)
  ;;

  let tp_name n = Printf.sprintf "_cmp__%s" n

  let type_ ~with_local ~hide ~loc ty =
    let loc = { loc with loc_ghost = true } in
    let ptyp_attributes =
      if hide
      then Merlin_helpers.hide_attribute :: ty.ptyp_attributes
      else ty.ptyp_attributes
    in
    let hty = { ty with ptyp_attributes } in
    ptyp_arrow2 ~loc ~local_args:with_local ty hty (result_type ~loc)
  ;;

  let function_name ~with_local ?functor_ typename =
    let typename, template_suffix = Ppx_helpers.demangle_template typename in
    let name =
      (match functor_, typename with
       | None, "t" -> name
       | None, "t_u" -> Printf.sprintf "%s_u" name
       | None, s -> Printf.sprintf "%s_%s" name s
       | Some path, s -> Printf.sprintf "%s_%s__%s" name path s)
      ^ template_suffix
    in
    if with_local then name ^ "__local" else name
  ;;

  let compare_ignore ~loc value1 value2 =
    [%expr
      let _ : _ = [%e value1]
      and _ : _ = [%e value2] in
      [%e const ~loc Equal]]
  ;;

  let rec compare_applied ~hide ~with_local ~constructor ~args value1 value2 =
    let args =
      List.map args ~f:(compare_of_ty_fun ~hide ~with_local ~type_constraint:false)
      @ [ value1; value2 ]
    in
    Ppx_helpers.type_constr_conv_expr
      ~loc:(Located.loc constructor)
      constructor
      args
      ~f:(function_name ~with_local)

  and compare_of_tuple ~hide ~with_local ~unboxed loc ltys value1 value2 =
    with_tuple loc ~value:value1 ~ltys ~unboxed (fun elems1 ->
      with_tuple loc ~value:value2 ~ltys ~unboxed (fun elems2 ->
        let exprs =
          List.map2 elems1 elems2 ~f:(fun (v1, t) (v2, _) ->
            compare_of_ty ~hide ~with_local t v1 v2)
        in
        chain_if ~loc exprs))

  and compare_variant ~hide ~with_local loc row_fields value1 value2 =
    let is_sum_type_with_all_constant_constructors =
      List.for_all row_fields ~f:(function
        | { prf_desc = Rtag (_, true, _); _ } (* includes constant case, or... *)
        | { prf_desc = Rtag (_, _, []); _ } (* doesn't include any non-constant cases *)
          -> true
        | _ -> false)
    in
    if is_sum_type_with_all_constant_constructors
    then poly ~loc value1 value2
    else (
      let map row =
        match row.prf_desc with
        | Rtag ({ txt = cnstr; _ }, true, _) (* includes constant case, or... *)
        | Rtag ({ txt = cnstr; _ }, _, []) (* doesn't include any non-constant cases *) ->
          case
            ~guard:None
            ~lhs:
              (ppat_tuple
                 ~loc
                 [ ppat_variant ~loc cnstr None; ppat_variant ~loc cnstr None ])
            ~rhs:(const ~loc Equal)
        | Rtag ({ txt = cnstr; _ }, false, tp :: _) ->
          let v1 = gen_symbol ~prefix:"_left" ()
          and v2 = gen_symbol ~prefix:"_right" () in
          let body = compare_of_ty ~hide ~with_local tp (evar ~loc v1) (evar ~loc v2) in
          case
            ~guard:None
            ~lhs:
              (ppat_tuple
                 ~loc
                 [ ppat_variant ~loc cnstr (Some (pvar ~loc v1))
                 ; ppat_variant ~loc cnstr (Some (pvar ~loc v2))
                 ])
            ~rhs:body
        | Rinherit { ptyp_desc = Ptyp_constr (id, args); _ } ->
          (* quite sadly, this code doesn't handle: type 'a id = 'a with compare type t =
             [ `a | [ `b ] id ] with compare because it will generate a pattern #id, when
             id is not even a polymorphic variant in the first place. The culprit is caml
             though, since it only allows #id but not #([`b] id)
          *)
          let v1 = gen_symbol ~prefix:"_left" ()
          and v2 = gen_symbol ~prefix:"_right" () in
          case
            ~guard:None
            ~lhs:
              (ppat_tuple
                 ~loc
                 [ ppat_alias ~loc (ppat_type ~loc id) (Located.mk ~loc v1)
                 ; ppat_alias ~loc (ppat_type ~loc id) (Located.mk ~loc v2)
                 ])
            ~rhs:
              (compare_applied
                 ~hide
                 ~with_local
                 ~constructor:id
                 ~args
                 (evar ~loc v1)
                 (evar ~loc v2))
        | Rinherit ty ->
          Location.raise_errorf
            ~loc:ty.ptyp_loc
            "Ppx_compare.compare_variant: unknown type"
      in
      let e =
        let matched = pexp_tuple ~loc [ value1; value2 ] in
        match List.map ~f:map row_fields with
        | [ v ] -> pexp_match ~loc matched [ v ]
        | l ->
          pexp_match
            ~loc
            matched
            (l
             @ (* Providing we didn't screw up badly we now know that the tags of the
                  variants are different. We let pervasive do its magic. *)
             [ case ~guard:None ~lhs:[%pat? x, y] ~rhs:(poly ~loc [%expr x] [%expr y]) ])
      in
      phys_equal_first value1 value2 e)

  and branches_of_sum ~hide ~with_local cds =
    let rightmost_index = List.length cds - 1 in
    List.concat
      (List.mapi cds ~f:(fun i cd ->
         let rightmost = i = rightmost_index in
         let loc = cd.pcd_loc in
         if Option.is_some cd.pcd_res
         then
           (* If we get GADTs support, fix the constant sum type optimization for them *)
           Location.raise_errorf ~loc "GADTs are not supported by comparelib";
         match cd.pcd_args with
         | Pcstr_record lds ->
           let value1 = gen_symbol ~prefix:"_a" () in
           let value2 = gen_symbol ~prefix:"_b" () in
           let res =
             case
               ~guard:None
               ~lhs:
                 (ppat_tuple
                    ~loc
                    [ pconstruct cd (Some (pvar ~loc value1))
                    ; pconstruct cd (Some (pvar ~loc value2))
                    ])
               ~rhs:
                 (compare_of_record_no_phys_equal
                    ~hide
                    ~with_local
                    ~unboxed:false
                    loc
                    lds
                    (evar ~loc value1)
                    (evar ~loc value2))
           in
           if rightmost
           then [ res ]
           else (
             let pany = ppat_any ~loc in
             let pcnstr = pconstruct cd (Some pany) in
             let case l r ord =
               case ~guard:None ~lhs:(ppat_tuple ~loc [ l; r ]) ~rhs:(const ~loc ord)
             in
             [ res; case pcnstr pany Less; case pany pcnstr Greater ])
         | Pcstr_tuple pcd_args ->
           (match pcd_args with
            | [] ->
              let pcnstr = pconstruct cd None in
              let pany = ppat_any ~loc in
              let case l r ord =
                case ~guard:None ~lhs:(ppat_tuple ~loc [ l; r ]) ~rhs:(const ~loc ord)
              in
              if rightmost
              then [ case pcnstr pcnstr Equal ]
              else
                [ case pcnstr pcnstr Equal
                ; case pcnstr pany Less
                ; case pany pcnstr Greater
                ]
            | args ->
              let ids_ty_and_has_global =
                List.map args ~f:(fun arg ->
                  let modalities, ty =
                    Ppxlib_jane.Shim.Pcstr_tuple_arg.extract_modalities arg
                  in
                  let a = gen_symbol ~prefix:"_a" () in
                  let b = gen_symbol ~prefix:"_b" () in
                  let has_global =
                    has_global_modality
                      ~modalities
                      ~attrs:
                        (Ppxlib_jane.Shim.Pcstr_tuple_arg.to_core_type arg)
                          .ptyp_attributes
                      ~mut:None
                  in
                  a, b, ty, has_global)
              in
              let lpatt =
                List.map ids_ty_and_has_global ~f:(fun (l, _r, _ty, _g) -> pvar ~loc l)
                |> ppat_tuple ~loc
              and rpatt =
                List.map ids_ty_and_has_global ~f:(fun (_l, r, _ty, _g) -> pvar ~loc r)
                |> ppat_tuple ~loc
              and body =
                List.map ids_ty_and_has_global ~f:(fun (l, r, ty, g) ->
                  compare_of_ty
                    ~hide
                    ~with_local:(with_local && not g)
                    ty
                    (evar ~loc l)
                    (evar ~loc r))
                |> chain_if ~loc
              in
              let res =
                case
                  ~guard:None
                  ~lhs:
                    (ppat_tuple
                       ~loc
                       [ pconstruct cd (Some lpatt); pconstruct cd (Some rpatt) ])
                  ~rhs:body
              in
              if rightmost
              then [ res ]
              else (
                let pany = ppat_any ~loc in
                let pcnstr = pconstruct cd (Some pany) in
                let case l r ord =
                  case ~guard:None ~lhs:(ppat_tuple ~loc [ l; r ]) ~rhs:(const ~loc ord)
                in
                [ res; case pcnstr pany Less; case pany pcnstr Greater ]))))

  and compare_sum ~hide ~with_local loc cds value1 value2 =
    let is_sum_type_with_all_constant_constructors =
      List.for_all cds ~f:(fun cd ->
        (not (Option.is_some cd.pcd_res))
        &&
        (* we could support GADTs, but the general case doesn't, so let's hold off *)
        match cd.pcd_args with
        | Pcstr_tuple l -> List.is_empty l
        | Pcstr_record l -> List.is_empty l)
    in
    if is_sum_type_with_all_constant_constructors
    then
      (* the compiler will optimize the polymorphic comparison to an integer one *)
      poly ~loc value1 value2
    else (
      let mcs = branches_of_sum ~hide ~with_local cds in
      let e = pexp_match ~loc (pexp_tuple ~loc [ value1; value2 ]) mcs in
      phys_equal_first value1 value2 e)

  and compare_of_ty ~hide ~with_local ty value1 value2 =
    let loc = ty.ptyp_loc in
    if core_type_is_ignored ty
    then compare_ignore ~loc value1 value2
    else (
      match core_type_custom_implementation ty with
      | Some custom_implementation -> eapply ~loc custom_implementation [ value1; value2 ]
      | None ->
        (match Ppxlib_jane.Shim.Core_type_desc.of_parsetree ty.ptyp_desc with
         | Ptyp_constr (constructor, args) ->
           compare_applied ~hide ~with_local ~constructor ~args value1 value2
         | Ptyp_tuple labeled_tys ->
           compare_of_tuple ~hide ~with_local ~unboxed:false loc labeled_tys value1 value2
         | Ptyp_unboxed_tuple labeled_tys ->
           compare_of_tuple ~hide ~with_local ~unboxed:true loc labeled_tys value1 value2
         | Ptyp_var (name, None) ->
           eapply ~loc (evar ~loc (tp_name name)) [ value1; value2 ]
         | Ptyp_arrow _ ->
           Location.raise_errorf ~loc "ppx_compare: Functions can not be compared."
         | Ptyp_variant (row_fields, Closed, None) ->
           compare_variant ~hide ~with_local loc row_fields value1 value2
         | Ptyp_variant (row_fields, Closed, Some _) ->
           (* We can always cast something of the form [< `A ... `Z > `A ...] to the most
              general case [`A ... `Z]

              Then the function signature is [< `A ... `Z > `A ...] ->
              [< `A ... `Z > `A ...] -> int_or_bool and the two inputs don't even have to
              be the same type.
           *)
           let v1 = gen_symbol ~prefix:"v1" ()
           and v2 = gen_symbol ~prefix:"v2" () in
           let ty_without_constraints =
             { ty with ptyp_desc = Ptyp_variant (row_fields, Closed, None) }
           in
           [%expr
             let [%p pvar ~loc v1] = ([%e value1] :> [%t ty_without_constraints])
             and [%p pvar ~loc v2] = ([%e value2] :> [%t ty_without_constraints]) in
             [%e
               compare_variant
                 ~hide
                 ~with_local
                 loc
                 row_fields
                 (evar ~loc v1)
                 (evar ~loc v2)]]
         | Ptyp_any None -> compare_ignore ~loc value1 value2
         | Ptyp_var (_, Some _) | Ptyp_any (Some _) ->
           Location.raise_errorf
             ~loc
             "Layout annotations are not currently supported with [ppx_compare]."
         | _ -> Location.raise_errorf ~loc "ppx_compare: unknown type"))

  and compare_of_ty_fun ~hide ~with_local ~type_constraint ty =
    let loc = { ty.ptyp_loc with loc_ghost = true } in
    let do_hide hide_fun x = if hide then hide_fun x else x in
    let a = gen_symbol ~prefix:"a" () in
    let b = gen_symbol ~prefix:"b" () in
    let e_a = evar ~loc a in
    let e_b = evar ~loc b in
    let mk_pat x =
      if type_constraint then ppat_constraint ~loc (pvar ~loc x) ty else pvar ~loc x
    in
    let body =
      do_hide Merlin_helpers.hide_expression (compare_of_ty ~hide ~with_local ty e_a e_b)
    in
    [%expr
      fun [%p mk_pat a] [%p do_hide Merlin_helpers.hide_pattern (mk_pat b)] -> [%e body]]

  and compare_of_record_no_phys_equal ~hide ~with_local loc lds value1 value2 ~unboxed =
    let is_evar = function
      | { pexp_desc = Pexp_ident _; _ } -> true
      | _ -> false
    in
    assert (is_evar value1);
    assert (is_evar value2);
    List.filter lds ~f:(fun ld -> not (label_is_ignored ld))
    |> List.map ~f:(fun ld ->
      let modalities, ld = Ppxlib_jane.Shim.Label_declaration.extract_modalities ld in
      let loc = ld.pld_loc in
      let label = Located.map lident ld.pld_name in
      compare_of_ty
        ~hide
        ~with_local:
          (with_local
           && not
                (has_global_modality
                   ~modalities
                   ~attrs:ld.pld_attributes
                   ~mut:(Some ld.pld_mutable)))
        ld.pld_type
        (make_field_expr ~unboxed ~loc value1 label)
        (make_field_expr ~unboxed ~loc value2 label))
    |> chain_if ~loc
  ;;

  let compare_of_record ~hide ~with_local loc lds value1 value2 =
    compare_of_record_no_phys_equal ~hide ~with_local loc lds value1 value2 ~unboxed:false
    |> phys_equal_first value1 value2
  ;;

  let compare_abstract loc type_name v_a v_b = abstract ~loc ~type_name v_a v_b

  let scheme_of_td ~hide ~with_local td =
    Ppx_helpers.combinator_type_of_type_declaration td ~f:(type_ ~hide ~with_local)
    |> Ppx_helpers.Polytype.to_core_type
  ;;

  let compare_of_td ~hide ~with_local ~portable ~zero_alloc td ~rec_flag =
    let loc = td.ptype_loc in
    let a = gen_symbol ~prefix:"a" () in
    let b = gen_symbol ~prefix:"b" () in
    let v_a = evar ~loc a in
    let v_b = evar ~loc b in
    let function_body =
      match Ppxlib_jane.Shim.Type_kind.of_parsetree td.ptype_kind with
      | Ptype_variant cds -> compare_sum ~hide ~with_local loc cds v_a v_b
      | Ptype_record lds -> compare_of_record ~hide ~with_local loc lds v_a v_b
      | Ptype_record_unboxed_product lds ->
        compare_of_record_no_phys_equal ~hide ~with_local ~unboxed:true loc lds v_a v_b
      | Ptype_open ->
        Location.raise_errorf ~loc "ppx_compare: open types are not yet supported"
      | Ptype_abstract ->
        (match td.ptype_manifest with
         | None -> compare_abstract loc td.ptype_name.txt v_a v_b
         | Some ty ->
           (match ty.ptyp_desc with
            | Ptyp_variant (_, Open, _) | Ptyp_variant (_, Closed, Some (_ :: _)) ->
              Location.raise_errorf
                ~loc:ty.ptyp_loc
                "ppx_compare: cannot compare open polymorphic variant types"
            | Ptyp_variant (row_fields, _, _) ->
              compare_variant ~hide ~with_local loc row_fields v_a v_b
            | _ -> compare_of_ty ~hide ~with_local ty v_a v_b))
    in
    let extra_names =
      List.map td.ptype_params ~f:(fun p -> tp_name (get_type_param_name p).txt)
    in
    let patts = List.map (extra_names @ [ a; b ]) ~f:(pvar ~loc)
    and bnd = pvar ~loc (function_name ~with_local td.ptype_name.txt) in
    let poly_scheme =
      match extra_names with
      | [] -> false
      | _ :: _ -> true
    in
    let body =
      let full_body = eabstract ~loc patts function_body in
      (* When zero_alloc is present, we must NOT eta-reduce, because zero_alloc
         annotations don't work on "redirects" like [let foo = bar]. We need the
         eta-expanded form [let foo a b = bar a b] for zero_alloc to work. *)
      if Option.is_some zero_alloc
      then full_body
      else eta_reduce_if_possible_and_nonrec ~rec_flag full_body
    in
    let modes =
      if portable then [ Loc.make (Ppxlib_jane.Mode "portable") ~loc ] else []
    in
    let zero_alloc_attrs =
      match zero_alloc with
      | Some payload ->
        [ attribute ~loc ~name:(Loc.make ~loc "zero_alloc") ~payload
        ; attribute ~loc ~name:(Loc.make ~loc "inline") ~payload:(PStr [])
        ]
      | None -> []
    in
    let binding =
      if poly_scheme
      then
        Ppxlib_jane.Ast_builder.Default.value_binding
          ~loc
          ~pat:bnd
          ~expr:body
          ~constraint_:
            (Some
               (Pvc_constraint
                  { locally_abstract_univars = []
                  ; typ = scheme_of_td ~hide ~with_local td
                  }))
          ~modes
      else
        Ppxlib_jane.Ast_builder.Default.value_binding
          ~loc
          ~pat:bnd
          ~expr:(pexp_constraint ~loc body (scheme_of_td ~hide ~with_local td))
          ~constraint_:None
          ~modes
    in
    { binding with pvb_attributes = zero_alloc_attrs @ binding.pvb_attributes }
  ;;

  let bindings_of_tds tds ~hide ~with_local ~portable ~zero_alloc ~rec_flag =
    List.map tds ~f:(fun td ->
      compare_of_td td ~hide ~with_local ~portable ~zero_alloc ~rec_flag)
  ;;

  let eta_expand2 ~loc f =
    eabstract
      ~loc
      [ pvar ~loc "a"; pvar ~loc "b" ]
      (eapply ~loc f [ evar ~loc "a"; evar ~loc "b" ])
  ;;

  let aliases_of_tds tds ~hide ~zero_alloc =
    (* So that ~localize doesn't double the size of the generated code, we define the non
       local_ function as an alias to the local_ function. This only works for ground
       types, as [('a -> 'a -> int) -> 'a list -> 'a list -> int] is a type that is
       neither stronger nor weaker than the same type with local_ on the 'a and 'a list.
       If the compiler supports polymorphism over locality one day, we may be able to only
       generate one version of the code, the local version. *)
    if List.for_all tds ~f:(fun td -> List.is_empty td.ptype_params)
    then
      Some
        (List.map tds ~f:(fun td ->
           let loc = td.ptype_name.loc in
           let zero_alloc_attrs =
             match zero_alloc with
             | Some payload ->
               [ attribute ~loc ~name:(Loc.make ~loc "zero_alloc") ~payload
               ; attribute ~loc ~name:(Loc.make ~loc "inline") ~payload:(PStr [])
               ]
             | None -> []
           in
           let binding =
             value_binding
               ~loc
               ~pat:(pvar ~loc (function_name ~with_local:false td.ptype_name.txt))
               ~expr:
                 (pexp_constraint
                    ~loc
                    (eta_expand2
                       ~loc
                       (evar ~loc (function_name ~with_local:true td.ptype_name.txt)))
                    (scheme_of_td ~hide ~with_local:false td))
           in
           { binding with pvb_attributes = zero_alloc_attrs @ binding.pvb_attributes }))
    else None
  ;;

  let str_type_decl ~ctxt (rec_flag, tds) ~localize ~portable ~zero_alloc =
    let loc = Expansion_context.Deriver.derived_item_loc ctxt in
    let hide = not (Expansion_context.Deriver.inline ctxt) in
    let tds = List.map tds ~f:name_type_params_in_td in
    let rec_flag =
      (object
         inherit type_is_recursive rec_flag tds as super

         method! label_declaration ld =
           if not (label_is_ignored ld) then super#label_declaration ld

         method! core_type ty = if not (core_type_is_ignored ty) then super#core_type ty
      end)
        #go
        ()
    in
    let global_bindings () =
      bindings_of_tds tds ~hide ~with_local:false ~portable ~zero_alloc ~rec_flag
    in
    if localize
    then (
      let local_bindings =
        bindings_of_tds tds ~hide ~with_local:true ~portable ~zero_alloc ~rec_flag
      in
      let global_bindings =
        match aliases_of_tds tds ~hide ~zero_alloc with
        | Some values -> values
        | None -> global_bindings ()
      in
      match rec_flag with
      | Recursive ->
        (* In a recursive type, the [@ local] comparators may depend on the [@ global]
           ones if the type refers to itself behind an [@@ global] modality. Since the
           [@ global] comparator is often defined in terms of the [@ local] one, we want
           the [@ local] and [@ global] bindings to be mutually recursive. *)
        [ pstr_value ~loc rec_flag (local_bindings @ global_bindings) ]
      | Nonrecursive ->
        (* In a nonrecursive type, only the [@ global] comparators reference the [@ local]
           ones. We define them later, in a second of two sets of non-recursive bindings. *)
        [ pstr_value ~loc rec_flag local_bindings
        ; pstr_value ~loc rec_flag global_bindings
        ])
    else [ pstr_value ~loc rec_flag (global_bindings ()) ]
  ;;

  let mk_sig ~ctxt (_rec_flag, tds) ~localize ~portable ~zero_alloc =
    let hide = not (Expansion_context.Deriver.inline ctxt) in
    let tds = List.map tds ~f:name_type_params_in_td in
    List.concat_map tds ~f:(fun td ->
      let generate ~with_local =
        let loc = td.ptype_loc in
        let compare_of =
          Ppx_helpers.combinator_type_of_type_declaration td ~f:(type_ ~hide ~with_local)
          |> Ppx_helpers.Polytype.to_core_type
        in
        let name = function_name ~with_local td.ptype_name.txt in
        let zero_alloc_attr =
          match zero_alloc with
          | Some payload -> [ attribute ~loc ~name:(Loc.make ~loc "zero_alloc") ~payload ]
          | None -> []
        in
        psig_value
          ~loc
          { (Ppxlib_jane.Ast_builder.Default.value_description
               ~loc
               ~name:{ td.ptype_name with txt = name }
               ~type_:compare_of
               ~modalities:
                 (if portable then Ppxlib_jane.Shim.Modalities.portable ~loc else [])
               ~prim:[])
            with
            pval_attributes = zero_alloc_attr
          }
      in
      if localize
      then [ generate ~with_local:false; generate ~with_local:true ]
      else [ generate ~with_local:false ])
  ;;

  let sig_type_decl ~ctxt (rec_flag, tds) ~localize ~portable ~zero_alloc =
    let localize, portable = localize, portable in
    let loc = Expansion_context.Deriver.derived_item_loc ctxt in
    let module_name =
      match kind with
      | Compare -> "Comparable"
      | Equal -> "Equal"
    in
    let mk_named_sig ~with_local =
      let sg_name = Printf.sprintf "Ppx_compare_lib.%s.S" module_name in
      mk_named_sig ~loc ~sg_name ~handle_polymorphic_variant:false tds
      |> Option.map ~f:(fun incl ->
        if with_local then Ppxlib_jane.localize_include_sig incl else incl)
    in
    let psig_include include_infos =
      Ppxlib_jane.Ast_builder.Default.psig_include
        ~loc
        ~modalities:
          (if portable then [ Loc.make ~loc (Ppxlib_jane.Modality "portable") ] else [])
        include_infos
    in
    match mk_named_sig ~with_local:localize, zero_alloc with
    | Some include_infos, (* ~zero_alloc: *) None -> [ psig_include include_infos ]
    | _ -> mk_sig ~ctxt (rec_flag, tds) ~localize ~portable ~zero_alloc
  ;;

  let compare_core_type ~with_local ty =
    compare_of_ty_fun ~hide:true ~with_local ~type_constraint:true ty
  ;;

  let core_type ~with_local = compare_core_type ~with_local

  let pattern ~with_local ty =
    let loc = { ty.ptyp_loc with loc_ghost = true } in
    match Ppxlib_jane.Shim.Core_type_desc.of_parsetree ty.ptyp_desc with
    | Ptyp_constr (id, _) ->
      Ppx_helpers.type_constr_conv_pat ~loc id ~f:(function_name ~with_local)
    | Ptyp_var (id, _) ->
      let ty = { ty with ptyp_loc = loc } in
      [%pat? ([%p pvar ~loc (tp_name id)] : [%t type_ ~with_local ~hide:true ~loc ty])]
    | _ ->
      Ast_builder.Default.ppat_extension
        ~loc
        (Location.error_extensionf
           ~loc
           "Only type variables and constructors are allowed here (e.g. ['a], [t], ['a \
            t], or [M(X).t]).")
  ;;
end

module Compare = struct
  include Make (Compare_params)

  let equal_core_type ~with_local ty =
    let loc = { ty.ptyp_loc with loc_ghost = true } in
    let arg1 = gen_symbol () in
    let arg2 = gen_symbol () in
    let body =
      Merlin_helpers.hide_expression
        [%expr
          match
            [%e compare_core_type ~with_local ty] [%e evar ~loc arg1] [%e evar ~loc arg2]
          with
          | 0 -> true
          | _ -> false]
    in
    [%expr fun ([%p pvar ~loc arg1] : [%t ty]) [%p pvar ~loc arg2] -> [%e body]]
  ;;
end

module Equal = Make (Equal_params)
