(*
    Lusmith pretty printer

    Intially based on the code of Adrien Guatto and inspired by Heptagon.
*)

open Format
open Asttypes
open Typed_ast

module Make(Config : sig
    val syntax : Profile.syntax
  end) = struct

  let syntax = Config.syntax

  (* -------------------------------------------------------------------------- *)
  (* Lists                                                                      *)
  (* -------------------------------------------------------------------------- *)

  let pp_list pp_sep pp_elt fmt items =
    let rec aux fmt = function
      | [] -> ()
      | [x] -> pp_elt fmt x
      | x :: xs -> fprintf fmt "%a%a%a" pp_elt x pp_sep () aux xs
    in
    aux fmt items

  let pp_comma fmt () = fprintf fmt ",@ "
  let pp_semicolon fmt () = fprintf fmt ";@ "
  let pp_newline fmt () = fprintf fmt "@,"
  let pp_blankline fmt () = fprintf fmt "@,@,"

  (* -------------------------------------------------------------------------- *)
  (* Literals and types                                                         *)
  (* -------------------------------------------------------------------------- *)

  let string_of_real x =
    match classify_float x with
    | FP_nan | FP_infinite ->
        invalid_arg "lusmith: NaN/infinity is not a Lustre V4 literal"
    | FP_normal | FP_subnormal | FP_zero ->
        let s = Printf.sprintf "%.17g" x in
        (* A real such as 2.0 must not turn into the integer literal 2. *)
        if String.contains s '.' || String.contains s 'e' || String.contains s 'E'
        then s
        else s ^ ".0"

  let print_const fmt = function
    | Cbool b -> pp_print_string fmt (if b then "true" else "false")
    | Cint i -> fprintf fmt "%d" i
    | Creal x ->
      let s = string_of_real x in
      if s.[0] = '-' then
        fprintf fmt "%s%s" syntax.real_neg (String.sub s 1 @@ String.length s - 1)
      else
        fprintf fmt "%s" s

  let print_base_type fmt = function
    | Tbool -> pp_print_string fmt "bool"
    | Tint -> pp_print_string fmt "int"
    | Treal -> pp_print_string fmt "real"

  let rec print_clock_steps fmt = function
    | TC_base -> ()
    | TC_on (parent, var, positive) ->
      if syntax.clock_decl_parents = "true" then
        print_clock_steps fmt parent;
(*      match syntax.clock_annotation with
      | Profile.Clock_inferred -> ()
        | Profile.Clock_onot -> *)
      fprintf fmt " %s %a"
        (if positive then syntax.clock_decl_positive else syntax.clock_decl_negative)
        Ident.print var
(*      | Profile.Clock_enum ->
        fprintf fmt " on %s(%a)"
          (if positive then "true" else "false")
          Ident.print controller *)

  let print_clock fmt = function
    | TC_base -> ()
    | clock ->
     (* match syntax.clock_annotation with
      | Profile.Clock_inferred -> ()
      | Profile.Clock_onot
        | Profile.Clock_enum -> *)
        fprintf fmt "%s%a" syntax.clock_annot print_clock_steps clock

  let print_var_dec fmt (name, ty, clk) =
    fprintf fmt "%a: %a%a"
      Ident.print name
      print_base_type ty
      print_clock clk

  let print_var_dec_list fmt vars =
    pp_list pp_semicolon print_var_dec fmt vars

  (* -------------------------------------------------------------------------- *)
  (* Expressions                                                                *)
  (* -------------------------------------------------------------------------- *)

  let print_op = function
    | Op_eq -> "="
    | Op_neq -> "<>"
    | Op_lt -> "<"
    | Op_le -> "<="
    | Op_gt -> ">"
    | Op_ge -> ">="
    | Op_lt_f -> syntax.real_lt
    | Op_le_f -> syntax.real_le
    | Op_gt_f -> syntax.real_gt
    | Op_ge_f -> syntax.real_ge
    | Op_add -> "+"
    | Op_add_f -> syntax.real_add
    | Op_sub -> "-"
    | Op_sub_f -> syntax.real_sub
    | Op_mul -> "*"
    | Op_mul_f -> syntax.real_mul
    | Op_div -> syntax.int_div
    | Op_div_f -> syntax.real_div
    | Op_mod -> "mod"
    | Op_and -> "and"
    | Op_or -> "or"
    | Op_xor -> "xor"
    | Op_impl -> "=>"
    | Op_not | Op_if | Op_neg | Op_neg_f | Op_to_int | Op_to_real | Op_excludes ->
      invalid_arg "lusmith: expected a binary operator"

  let precedence_op = function
    | Op_if -> 0
    | Op_impl -> 2
    | Op_or | Op_xor -> 3
    | Op_and -> 4
    | Op_eq | Op_neq | Op_lt | Op_le | Op_gt | Op_ge -> 5
    | Op_not -> 6
    | Op_add | Op_add_f | Op_sub | Op_sub_f -> 7
    | Op_mul | Op_mul_f | Op_div | Op_div_f | Op_mod -> 8
    | Op_neg | Op_neg_f -> 9
    | _ -> 10

  let precedence_when = 6
  let precedence e =
    match e.texpr_desc with
    | TE_op (op, _) -> precedence_op op
    | TE_arrow _ -> 1
    | TE_when _ -> precedence_when
    | TE_pre _ -> 9
    | _ -> 10

  let rec print_exp fmt e =
    print_exp_prec 0 fmt e

  and print_fby_arg fmt e =
    match e.texpr_desc with
    | TE_const _
    | TE_ident _
    | TE_app _
    | TE_prim _
    | TE_paren _ ->
      print_exp fmt e
    | _ ->
      fprintf fmt "(%a)" print_exp e

  and print_exp_prec min_prec fmt e =
    if syntax.force_paren = "true" || (precedence e < min_prec) then
      fprintf fmt "(@[%a@])" print_exp_body e
    else
      print_exp_body fmt e

  and print_exp_body fmt e = match e.texpr_desc with
    | TE_const c -> print_const fmt c
    | TE_ident x -> Ident.print fmt x
    | TE_paren e -> fprintf fmt "(@[%a@])" print_exp e

    | TE_op (Op_if, [c; e1; e2]) ->
      fprintf fmt "(@[<hov 2>if %a@ then %a@ else %a@])"
        print_exp c
        print_exp e1
        print_exp e2

    | TE_op (Op_excludes, args) ->
      fprintf fmt "#(@[<hov>%a@])" print_arg_list args

    | TE_op (op, [e1; e2]) ->
      let p = precedence_op op in
      let p1, p2 =
        match op with
        | Op_impl -> p + 1, p
        | Op_eq | Op_neq | Op_lt | Op_le | Op_gt | Op_ge -> p + 1, p + 1
        | _ -> p, p +1
      in
      fprintf fmt "@[<hov 2>%a@ %s@ %a@]"
        (print_exp_prec p1) e1
        (print_op op)
        (print_exp_prec p2) e2

    | TE_op (Op_neg, [e]) ->
      fprintf fmt "@[<hov 2>-@ %a@]"
        (print_exp_prec (precedence_op Op_neg)) e

    | TE_op (Op_neg_f, [e]) ->
      fprintf fmt "@[<hov 2>%s@ %a@]"
        syntax.real_neg
        (print_exp_prec (precedence_op Op_neg_f)) e

    | TE_op (Op_not, [e]) ->
      fprintf fmt "@[<hov 2>not@ %a@]"
        (print_exp_prec (precedence_op Op_not)) e

    | TE_op (Op_to_int, [e]) ->
      fprintf fmt "@[<hov 2>int(@ %a)@]"
        (print_exp_prec (precedence_op Op_to_int)) e

    | TE_op (Op_to_real, [e]) ->
      fprintf fmt "@[<hov 2>real(@ %a)@]"
        (print_exp_prec (precedence_op Op_to_real)) e

    | TE_arrow (l, r) ->
      fprintf fmt "@[<hov 2>%a@ -> %a@]"
        (print_exp_prec 2) l
        (print_exp_prec 2) r

    | TE_fby (e1, e2) ->
      fprintf fmt "@[<hov 2>%a@ fby %a@]"
        (print_fby_arg) e1
        (print_fby_arg) e2

    | TE_pre e ->
      fprintf fmt "@[<hov 2>pre@ %a@]"
        (print_exp_prec 9) e

    | TE_when (e, c, positive) ->
      if positive then
        fprintf fmt "(%a when %a)"
          (print_exp_prec precedence_when) e Ident.print c
      else
        fprintf fmt "(%a when not %a)"
          (print_exp_prec precedence_when) e Ident.print c

    | TE_merge (c, e1, e2) ->
      fprintf fmt
        "(merge %a (%s%a) (%s%a))"
        Ident.print c
        (if syntax.clock_merge_guards = "true" then "true -> " else "")
        print_exp e1
        (if syntax.clock_merge_guards = "true" then "false -> " else "")
        print_exp e2

    | TE_app (name, e_list) | TE_prim (name, e_list) ->
        fprintf fmt "%a(@[<hov 2>%a@])"
          Ident.print name
          print_arg_list e_list

    | TE_tuple e_list ->
        if e_list = [] then invalid_arg "lusmith: invalid printing of empty tuple";
        fprintf fmt "(@[<hov 2>%a@])" print_arg_list e_list

    | _ -> invalid_arg "lusmith: invalid printer operation"

  and print_arg_list fmt e_list =
    pp_list pp_comma print_exp fmt e_list

  (* -------------------------------------------------------------------------- *)
  (* Equations and nodes                                                        *)
  (* -------------------------------------------------------------------------- *)

  let print_eq fmt eq =
    let names = eq.teq_patt.tpatt_desc in
    match names with
    | [] -> invalid_arg "lusmith: empty equation pattern"
    | [name] ->
      fprintf fmt "@[<hov 2>%a =@ %a@]"
        Ident.print name
        print_exp eq.teq_expr
    | _ ->
      fprintf fmt "@[<hov 2>(%a) =@ %a@]"
        (pp_list pp_comma Ident.print) names
        print_exp eq.teq_expr

  let rec print_eq_list fmt eqs =
    match eqs with
    | [] -> ()
    | [eq] -> fprintf fmt "%a;" print_eq eq
    | eq::eqs -> fprintf fmt "%a;@," print_eq eq; print_eq_list fmt eqs

  let rec print_local_dec_list fmt locals =
    match locals with
    | [] -> ()
    | [var] -> fprintf fmt "%a;" print_var_dec var
    | var::vars ->
      fprintf fmt "%a;@," print_var_dec var;
      print_local_dec_list fmt vars

  let print_node fmt nd =
    match nd.tn_local with
    | [] ->
      fprintf fmt
        "@[<v 0>node %a(@[<hov>%a@])@,returns (@,@[<hov 2>  %a@]@,);@,let@,@[<v 2>  %a@]@,tel@]"
        Ident.print nd.tn_name
        print_var_dec_list nd.tn_input
        print_var_dec_list nd.tn_output
        print_eq_list nd.tn_equs
    | _ ->
      fprintf fmt
        "@[<v 0>node %a(@[<hov>%a@])@,returns (@,@[<hov 2>  %a@]@,);@,var@,@[<v 2>  %a@]@,let@,@[<v 2>  %a@]@,tel@,@]"
        Ident.print nd.tn_name
        print_var_dec_list nd.tn_input
        print_var_dec_list nd.tn_output
        print_local_dec_list nd.tn_local
        print_eq_list nd.tn_equs

  let print_function fmt nd =
    match nd.tn_local with
    | [] ->
      fprintf fmt
        "@[<v 0>%s %a(@[<hov>%a@])@,returns (@,@[<hov 2>  %a@]@,);@,let@,@[<v 2>  %a@]@,tel@]"
        syntax.function_keyword
        Ident.print nd.tn_name
        print_var_dec_list nd.tn_input
        print_var_dec_list nd.tn_output
        print_eq_list nd.tn_equs
    | _ ->
      fprintf fmt
        "@[<v 0>%s %a(@[<hov>%a@])@,returns (@,@[<hov 2>  %a@]@,);@,var@,@[<v 2>  %a@]@,let@,@[<v 2>  %a@]@,tel@,@]"
        syntax.function_keyword
        Ident.print nd.tn_name
        print_var_dec_list nd.tn_input
        print_var_dec_list nd.tn_output
        print_local_dec_list nd.tn_local
        print_eq_list nd.tn_equs

  let print_const fmt glob =
    fprintf fmt "@[<v 0>const %a: %a = %a;@,@]"
      Ident.print glob.tglob_name
      print_base_type glob.tglob_type
      print_exp glob.tglob_expr

  let print_decl fmt decl =
    match decl with
    | TD_global g -> print_const fmt g
    | TD_function f -> print_function fmt f
    | TD_node n -> print_node fmt n

  let print_node_list fmt ndl =
    List.iter (fun nd -> Format.fprintf fmt "%a@,@," print_decl nd) ndl;
    Format.fprintf fmt "@."
end
