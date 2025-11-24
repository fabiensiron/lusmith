module Ast = Typed_ast
module IdentSet = Set.Make(String)

(* TODO: typing *)

let identset = ref IdentSet.empty (* global generated identifiers *)
let rset = ref IdentSet.empty (* identifiers that could be read *)
let wset = ref IdentSet.empty (* identifiers that could be written *)

let max_depth = ref 5
let max_int = ref 255
let min_ident = ref 1
let max_ident = ref 10
let min_locals = ref 1
let max_locals = ref 10
let min_inputs = ref 1
let max_inputs = ref 10
let min_outputs = ref 1
let max_outputs = ref 10

let reset_environment () =
  identset := IdentSet.empty;
  rset := IdentSet.empty;
  wset := IdentSet.empty

let choose_identset set =
  Rnd.choose_list_elt @@ IdentSet.elements set

let choose_ident ?(id) =
  let cpt = ref 0 in
  fun min max kind ->
    incr cpt;
    Ident.{
      id = !cpt;
      name =
        (match id with
         | None -> (Rnd.choose_string
                     ~cset_first:!Rnd.CharSet.id_nodigit_cset
                     ~cset:!Rnd.CharSet.id_cset min max)
         | Some s -> s);
      kind = kind;
    }

let choose_position () =
  (* ignoring positions *)
  Lexing.dummy_pos

let choose_patt () =
  Ast.{
    tpatt_desc = [
      let id = choose_identset !wset in
      wset := IdentSet.remove id !wset;
      choose_ident ~id 1 10 Ident.Stream];
    tpatt_type = [Asttypes.Tint];
    tpatt_loc = choose_position (), choose_position ()
  }

let rec choose_expr_const _ =
  (Rnd.choose_list_elt [
    (* int *)
    (fun () -> Ast.TE_const (Asttypes.Cint (Rnd.choose_int !max_int)) )
  ]) ()

and choose_expr_ident _ =
  let id = choose_identset !rset in
  Ast.TE_ident (choose_ident ~id 1 10 Ident.Stream)

and choose_expr_op n =
  (Rnd.choose_list_elt [
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_eq, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_neq, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_lt, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_le, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_gt, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_ge, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_add, [lhs; rhs]));
      (fun n ->
         let lhs = choose_expr @@ n - 1 in
         let rhs = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_sub, [lhs; rhs]));
      (fun n ->
         let cond = choose_expr @@ n - 1 in
         let then_expr = choose_expr @@ n - 1 in
         let else_expr = choose_expr @@ n - 1 in
         Ast.TE_op (Asttypes.Op_if, [cond; then_expr; else_expr]));
  ]) n

and choose_expr_arrow n =
  Ast.TE_arrow (choose_expr @@ n - 1, choose_expr @@ n - 1)

and choose_expr_pre n =
  Ast.TE_pre (choose_expr @@ n - 1)

and choose_expr n =
  Ast.{
    texpr_desc =
      (Rnd.choose_list_elt @@
         if n <= 0 then
           [
             choose_expr_const;
             choose_expr_ident;
           ]
         else
           [
             choose_expr_const;
             choose_expr_ident;
             choose_expr_op;
             choose_expr_arrow;
             choose_expr_pre;
           ]) n;
    texpr_type = [Asttypes.Tint];
    texpr_loc = choose_position (), choose_position ();
  }

let rec choose_input () =
  (* TODO: bound recursion *)
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, Asttypes.Tint) in
  if IdentSet.mem (fst ident).name !identset then choose_input ()
  else
    (
      identset := IdentSet.add (fst ident).name !identset;
      rset := IdentSet.add (fst ident).name !rset; ident)

let rec choose_output () =
  (* TODO: bound recursion *)
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, Asttypes.Tint) in
  if IdentSet.mem (fst ident).name !identset then choose_output ()
  else
    (
      identset := IdentSet.add (fst ident).name !identset;
      rset := IdentSet.add (fst ident).name !rset;
      wset := IdentSet.add (fst ident).name !wset;
      ident)

let choose_local () =
  (* TODO: bound recursion *)
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, Asttypes.Tint) in
  if IdentSet.mem (fst ident).name !identset then choose_output ()
  else
    (
      identset := IdentSet.add (fst ident).name !identset;
      rset := IdentSet.add (fst ident).name !rset;
      wset := IdentSet.add (fst ident).name !wset;
      ident)

let choose_equation () =
  Ast.{
    teq_patt = choose_patt ();
    teq_expr = choose_expr !max_depth
  }

let rec choose_list_while cond f =
  if cond () then
    let elt = f () in
    elt :: choose_list_while cond f
  else []

let choose_node () =
  reset_environment ();
  let ident = choose_ident 1 10 Ident.Node in
  let inputs = Rnd.choose_list choose_input !min_inputs !max_inputs in
  let outputs = Rnd.choose_list choose_output !min_outputs !max_outputs in
  let locals = Rnd.choose_list choose_local !min_locals !max_locals in
  let equs = choose_list_while (fun () ->
      IdentSet.cardinal !wset > 0) choose_equation in
  Ast.{
    tn_name=ident;
    tn_input=inputs;
    tn_output=outputs;
    tn_local=locals;
    tn_equs=equs;
    tn_loc=choose_position (), choose_position ();
  }

let choose_file min max =
  Rnd.choose_list choose_node min max


