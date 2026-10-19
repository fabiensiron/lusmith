(*
   Lusmith: generation of well-typed, causal, initially-defined Lustre nodes.

   For now the generated lustre contains only a single clock, and only integer
   and boolean arithmetics. Only the kernel Lustre operators are implemented for now.
*)

module Ast = Typed_ast
module IdentSet = Set.Make(String)
module IdentMap = Map.Make(String)

(* TODO: variable typing *)
(* TODO: causality *)

let identset = ref IdentSet.empty (* global generated identifiers *)
let rset = ref IdentSet.empty (* identifiers that could be read *)
let wset = ref IdentSet.empty (* identifiers that could be written *)
let depmap = ref IdentMap.empty (* computed dependencies of each variables *)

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

type env = {
  mutable readable : IdentSet.t ;
  mutable writable : IdentSet.t ;
  mutable deps : IdentSet.t IdentMap.t ;
}

let new_environment () = {
  readable = IdentSet.empty ;
  writable = IdentSet.empty ;
  deps = IdentMap.empty ;
}

type context = {
  (* TODO: add clocks *)
  ty : Asttypes.base_ty;
  var : string;
  delayed : bool;
  initialized : bool;
}

let loc () = Lexing.dummy_pos, Lexing.dummy_pos

let reset_environment () =
  identset := IdentSet.empty;
  rset := IdentSet.empty;
  wset := IdentSet.empty;
  depmap := IdentMap.empty

let pp_deps_aux aux = 
  Format.printf "@[<v 2>{";
  IdentMap.iter
    (fun key set ->
       Format.printf "%s: @[{" key;
       IdentSet.iter (fun var -> Format.printf "%s, " var) set;
       Format.printf "}@];\n"
    ) aux;
  Format.printf "}@]\n"

let pp_deps () = pp_deps_aux !depmap

(* Add a dependency between a used variable and the flow (key) which depends on it. *)
let add_deps (key: string) (var: string) =
  (* Printf.printf "Adding variable %s as dependency to variable %s\n" var key; *)
  let rec add_deps_aux (key: string) (var: string) (map: IdentSet.t IdentMap.t) n =
    if n > 50 then (pp_deps_aux map; failwith "stack overflow");
    (* Add var to the key dependency set. *)
    let map = IdentMap.add key
      ((try IdentMap.find key map with Not_found -> IdentSet.empty)
       |> IdentSet.union @@ IdentSet.singleton var) map in
    (* Add var dependencies to the key dependency set. *)
    let map =
      IdentMap.add key
      ((try IdentMap.find var map with Not_found -> IdentSet.empty)
       |> IdentSet.union @@
       (try IdentMap.find key map with Not_found -> IdentSet.empty)) map in
    (* Add recursively the variable to each set in which key is a dependency. *)
    IdentMap.fold (fun dkey dset acc ->
        if IdentSet.mem key dset then add_deps_aux dkey var acc (n + 1)
        else acc
      ) map map in
  depmap := add_deps_aux key var !depmap 0

let get_deps name =
  try IdentMap.find name !depmap with Not_found -> IdentSet.empty

let can_read ctxt var =
  let deps = get_deps var in
  ctxt.delayed || (not (IdentSet.mem ctxt.var deps) && not (var = ctxt.var))

let var_candidates ctxt =
  List.filter
    (fun var -> (* var.ty == ctxt.ty && *) can_read ctxt var)
  @@ IdentSet.elements !rset

(* ************************************************************************** *)
(*                        Identifiers and Types                               *)
(* ************************************************************************** *)

let choose_ident ?(id) =
  let cpt = ref 0 in
  fun min max kind ->
    incr cpt;
    Ident.{
      id = !cpt;
      name =
        (match id with
         | None -> (Rnd.choose_string
                     ~cset_first:!Rnd.CharSet.id_nodigit_nocap_cset
                     ~cset:!Rnd.CharSet.id_cset min max)
         | Some s -> s);
      kind = kind;
    }

let choose_identset set =
  Rnd.choose_list_elt @@ IdentSet.elements set

(* ok *)
let choose_type _ctxt _ =
  if Rnd.choose_bool () then Asttypes.Tint else Asttypes.Tbool

(* ************************************************************************** *)
(*                               Expressions                                  *)
(* ************************************************************************** *)

(* ok *)
let rec choose_expr_const ctxt _ _ =
  match ctxt.ty with
  | Tbool ->
    Ast.TE_const (Asttypes.Cbool (Rnd.choose_bool ()))
  | Tint ->
    let n = Rnd.choose_int !max_int in
    if Rnd.choose_bool () then Ast.TE_const (Asttypes.Cint n)
    else Ast.TE_const (Asttypes.Cint (-n))
  | Treal -> failwith "Real number generation unimplemented yet."

and choose_expr_ident ctxt candidates n : Typed_ast.t_expr_desc =
  match candidates with
  | [] ->
    choose_expr_const ctxt candidates n (* fallback on const if we don't found a var *)
  | _ ->
    let var = Rnd.choose_list_elt candidates in
    if not ctxt.delayed then
      add_deps ctxt.var var;
    Ast.TE_ident (choose_ident ~id:var 1 10 Ident.Stream)

and choose_expr_op ctxt _candidates n =
  let expr_by_type =
    match ctxt.ty with
    | Tint -> [
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_add, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_sub, [lhs; rhs]));
      ]
    | Tbool -> [
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_eq, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_neq, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_lt, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_le, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_gt, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_ge, [lhs; rhs]));
      ]
    | Treal -> failwith "Real numbers is unimplemented yet." in
  (Rnd.choose_list_elt @@ expr_by_type) n

and choose_expr_if ctxt _candidates n =
  let cond = choose_expr
      { ctxt with ty = Asttypes.Tbool; var = ctxt.var  } @@ n - 1 in
  let then_expr = choose_expr ctxt @@ n - 1 in
  let else_expr = choose_expr ctxt @@ n - 1 in
  Ast.TE_op (Asttypes.Op_if, [cond; then_expr; else_expr])

and choose_expr_arrow ctxt _candidates n =
  Ast.TE_arrow (
    choose_expr ctxt @@ n - 1,
    choose_expr { ctxt with initialized = true } @@ n - 1)

and choose_expr_pre ctxt _candidates n =
  Ast.TE_pre (choose_expr { ctxt with delayed = true } @@ n - 1)

and choose_expr ctxt n =
  let candidates = var_candidates ctxt in
  Ast.{
    texpr_desc =
      (Rnd.choose_list_elt @@
         if n <= 0 then
           match ctxt.ty with
           | Asttypes.Tint -> [ choose_expr_const; choose_expr_ident; ]
           | Asttypes.Tbool -> [ choose_expr_const; ]
           | Asttypes.Treal -> failwith "Real unimplemented yet."
         else
           match ctxt.ty with
           | Asttypes.Tint ->
             if ctxt.initialized then
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_ident; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow; choose_expr_pre; ]
               else
                 [ choose_expr_const; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow; choose_expr_pre; ]
             else
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_ident; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow ]
               else
                 [ choose_expr_const; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow ]
           | Asttypes.Tbool ->
             if ctxt.initialized then
               [ choose_expr_const; choose_expr_arrow; choose_expr_if ; choose_expr_pre; ]
             else
               [ choose_expr_const; choose_expr_if ; choose_expr_arrow; ]
           | Asttypes.Treal -> failwith "Real unimplemented yet.") ctxt candidates n;
    texpr_type = [ctxt.ty];
    texpr_loc = loc ();
  }

(*
   Try to forbid:
   y = ... x ... [x] = { ... y ... }
   z = ... y ... [y] = { ... z ... } [x] = { ... y ...} u [y]
   -> append z to y
   -> on each set s that contains y append z to s
   -> ... and bubble up dependencies
   x = ... y1 ... ensures y1 \in !rvalue \ [x]
*)

(* ************************************************************************** *)
(*                               Equations                                    *)
(* ************************************************************************** *)

let choose_patt () =
  let id = choose_identset !wset in
  wset := IdentSet.remove id !wset;
  let var = choose_ident ~id 1 10 Ident.Stream in
  (Ast.{
      tpatt_desc = [ var ];
      tpatt_type = [Asttypes.Tint];
      tpatt_loc = loc ()
    }, { ty = Asttypes.Tint ; var = id ; delayed = false ; initialized = false })

let choose_equation () =
  let (patt, ctxt) = choose_patt () in
  let expr = choose_expr { ctxt with delayed = false ; initialized = false } !max_depth in
  Ast.{
    teq_patt = patt;
    teq_expr = expr;
  }

let rec choose_list_while cond f =
  if cond () then
    (* here f has a side-effect necessary to make the loop converge, is it safe ?*)
    let elt = f () in elt :: choose_list_while cond f
  else []

(* ************************************************************************** *)
(*                         Declarations and Nodes                             *)
(* ************************************************************************** *)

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

let rec choose_local () =
  (* TODO: bound recursion *)
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, Asttypes.Tint) in
  if IdentSet.mem (fst ident).name !identset then choose_local ()
  else
    (
      identset := IdentSet.add (fst ident).name !identset;
      rset := IdentSet.add (fst ident).name !rset;
      wset := IdentSet.add (fst ident).name !wset;
      ident)

let rec choose_declaration env ~writable () =
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, Asttypes.Tint) in
  (* fresh_ident "v" Ident.Stream in *)
  (* let typ = choose_type () in *)
  if IdentSet.mem (fst ident).name !identset then
    choose_declaration env ~writable ()
  else
    begin
      identset := IdentSet.add (fst ident).name !identset;
      rset := IdentSet.add (fst ident).name !rset;
      if writable then
        wset := IdentSet.add (fst ident).name !wset;

      (*env.readable <- IdentSet.add (fst ident).name env.readable;
      if writable then
        env.writable <- IdentSet.add (fst ident).name env.writable; *)
      ident
    end


let choose_node () =
  reset_environment ();
  let env = new_environment () in
  (* TODO: add node name in environment to avoid multiple nodes with same name *)
  let ident = choose_ident 1 10 Ident.Node in
(*  let inputs = Rnd.choose_list choose_input !min_inputs !max_inputs in
  let outputs = Rnd.choose_list choose_output !min_outputs !max_outputs in
    let locals = Rnd.choose_list choose_local !min_locals !max_locals in *)
  let inputs = Rnd.choose_list (choose_declaration env ~writable:false) !min_inputs !max_inputs in
  let outputs = Rnd.choose_list (choose_declaration env ~writable:true) !min_outputs !max_outputs in
  let locals = Rnd.choose_list (choose_declaration env ~writable:true) !min_locals !max_locals in
  let equations = choose_list_while
      (fun () -> IdentSet.cardinal !wset > 0) choose_equation in
  (* pp_deps (); *)
  Ast.{
    tn_name = ident;
    tn_input = inputs;
    tn_output = outputs;
    tn_local = locals;
    tn_equs = equations;
    tn_loc = loc ();
  }

let choose_file min max =
  Rnd.choose_list choose_node min max;
