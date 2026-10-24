(*
   Lusmith: generation of well-typed, causal, initially-defined Lustre nodes.

   For now the generated lustre contains only a single clock, and only integer
   and boolean arithmetics. Only the kernel Lustre operators are implemented for now.
*)

module Ast = Typed_ast
module IdentSet = Set.Make(String)
module IdentMap = Map.Make(String)
module VarSet = Set.Make(struct
    type t = Typed_ast.typed_var
    let compare (v1, _) (v2, _) =  Int.compare v1.Ident.id v2.Ident.id
  end)

(* TODO: clocks *)
(* TODO: node instanciation *)

let identset = ref IdentSet.empty (* global generated identifiers *)
let nodeidentset = ref IdentSet.empty (* globale node generated identifiers *)
let rset = ref VarSet.empty (* identifiers that could be read *)
let wset = ref VarSet.empty (* identifiers that could be written *)
let depmap = ref IdentMap.empty (* computed dependencies of each variables *)

let max_depth = ref 20
let max_int = ref 2550
let max_real = ref 2550.0
let min_ident = ref 5
let max_ident = ref 20
let min_locals = ref 5
let max_locals = ref 20
let min_inputs = ref 5
let max_inputs = ref 20
let min_outputs = ref 5
let max_outputs = ref 20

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
  rset := VarSet.empty;
  wset := VarSet.empty;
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
    (fun var -> (snd var) == ctxt.ty && can_read ctxt (fst var).Ident.name)
  @@ VarSet.elements !rset

(* ************************************************************************** *)
(*                        Identifiers and Types                               *)
(* ************************************************************************** *)

let choose_ident =
  let cpt = ref 0 in
  fun ?(id) min max kind ->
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

let choose_varset set =
  Rnd.choose_list_elt @@ VarSet.elements set

(* ok *)
let choose_type _ =
  [ Asttypes.Tint ; Asttypes.Treal ; Asttypes.Tbool ] |> Rnd.choose_list_elt

let choose_ordered_type _ =
  [ Asttypes.Tint ; Asttypes.Treal ] |> Rnd.choose_list_elt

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
  | Treal ->
    let r = Rnd.choose_real !max_real in
    if Rnd.choose_bool () then Ast.TE_const (Asttypes.Creal r)
    else Ast.TE_const (Asttypes.Creal (-. r))

and choose_expr_ident ctxt candidates n : Typed_ast.t_expr_desc =
  match candidates with
  | [] ->
    choose_expr_const ctxt candidates n (* fallback on const if we don't found a var *)
  | _ ->
    let var = Rnd.choose_list_elt candidates in
    let vname = (fst var).Ident.name in
    if not ctxt.delayed then
      add_deps ctxt.var vname;
    Ast.TE_ident (choose_ident ~id:vname 1 10 Ident.Stream)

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
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_mul, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_div, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_mod, [lhs; rhs]));
        (fun n ->
           let e = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_neg, [e]))
      ]
    | Tbool -> [
        (fun n ->
           let exp = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_not, [exp]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_and, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_or, [lhs; rhs]));
        (fun n ->
           let ty = choose_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_eq, [lhs; rhs]));
        (fun n ->
           let ty = choose_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_neq, [lhs; rhs]));
        (fun n ->
           let ty = choose_ordered_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_lt, [lhs; rhs]));
        (fun n ->
           let ty = choose_ordered_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_le, [lhs; rhs]));
        (fun n ->
           let ty = choose_ordered_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_gt, [lhs; rhs]));
        (fun n ->
           let ty = choose_ordered_type () in
           let ctxt = { ctxt with ty } in
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_ge, [lhs; rhs]));
      ]
    | Treal -> [
        (fun n ->
           let e = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_neg_f, [e])) ;
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_add_f, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_sub_f, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_mul_f, [lhs; rhs]));
        (fun n ->
           let lhs = choose_expr ctxt @@ n - 1 in
           let rhs = choose_expr ctxt @@ n - 1 in
           Ast.TE_op (Asttypes.Op_div_f, [lhs; rhs]));
      ]
  in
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

and choose_expr_paren ctxt _candidates n =
  Ast.TE_paren (choose_expr ctxt @@ n - 1)

and choose_expr ctxt n =
  let candidates = var_candidates ctxt in
  (* Printf.printf "Equation for %s\n" ctxt.var;
  List.iter (fun (ident, _) ->
      Printf.printf "%s, " ident.Ident.name
  ) candidates;
     Printf.printf "\n"; *)
  Ast.{
    texpr_desc =
      (Rnd.choose_list_elt @@
         if n <= 0 then
           match ctxt.ty with
           | Asttypes.Tint -> [ choose_expr_const; choose_expr_ident; ]
           | Asttypes.Tbool -> [ choose_expr_const; choose_expr_ident ; ]
           | Asttypes.Treal -> [ choose_expr_const; choose_expr_ident ; ]
         else
           match ctxt.ty with
           | Asttypes.Tint
           | Asttypes.Treal ->
             if ctxt.initialized then
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_ident; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow; choose_expr_pre;
                   choose_expr_paren ]
               else
                 [ choose_expr_const; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow; choose_expr_pre;
                   choose_expr_paren ]
             else
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_ident; choose_expr_op;
                   choose_expr_if ; choose_expr_arrow ; choose_expr_paren ]
               else
                 [ choose_expr_const; choose_expr_op; choose_expr_paren ;
                   choose_expr_if ; choose_expr_arrow ]
           | Asttypes.Tbool ->
             if ctxt.initialized then
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_ident ; choose_expr_arrow;
                   choose_expr_if ; choose_expr_pre; choose_expr_op ;
                   choose_expr_paren ]
               else
                 [ choose_expr_const; choose_expr_arrow; choose_expr_if ;
                   choose_expr_pre; choose_expr_op ; choose_expr_paren ]
             else
               if List.length candidates > 0 then
                 [ choose_expr_const; choose_expr_op ; choose_expr_ident ;
                   choose_expr_if ; choose_expr_arrow ; choose_expr_paren ]
               else
                 [ choose_expr_const; choose_expr_if ; choose_expr_op ;
                   choose_expr_arrow; choose_expr_paren ]
      ) ctxt candidates n;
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
  let var = choose_varset !wset in
  wset := VarSet.remove var !wset;
  let ty = (snd var) in
  let vname = (fst var).Ident.name in
  (Ast.{
      tpatt_desc = [ (fst var) ];
      tpatt_type = [ (snd var) ];
      tpatt_loc = loc ()
    }, { ty =  ty; var = vname ; delayed = false ; initialized = false })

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

let choose_equations () =
  choose_list_while
    (fun () -> VarSet.cardinal !wset > 0)
    choose_equation

(* ************************************************************************** *)
(*                         Declarations and Nodes                             *)
(* ************************************************************************** *)

let keywords = [ "or" ; "and" ; "if" ; "end" ; "of" ; "fi" ; "any" ]

let rec choose_declaration ~writable () =
  let typ = choose_type () in
  let ident = (choose_ident !min_ident !max_ident Ident.Stream, typ) in
  (* fresh_ident "v" Ident.Stream in *)
  if IdentSet.mem (fst ident).name !identset || List.mem (fst ident).name keywords then
    choose_declaration ~writable ()
  else
    begin
      identset := IdentSet.add (fst ident).name !identset;
      rset := VarSet.add ident !rset;
      if writable then
        wset := VarSet.add ident !wset;

      ident
    end

let check_range name min max =
  if min < 0 || min > max then
    invalid_arg
      (Printf.sprintf "lusmith: invalid range %s = [%d, %d]" name min max)

let check_configuration () =
  check_range "identifier length" !min_ident !max_ident;
  if !min_ident < 1 then invalid_arg "lusmith: identifier length must be positive";
  check_range "inputs" !min_inputs !max_inputs;
  check_range "outputs" !min_outputs !max_outputs;
  if !min_outputs < 1 then invalid_arg "lusmith: at least one output is required";
  check_range "locals" !min_locals !max_locals;
  if !max_depth < 0 then invalid_arg "lusmith: negative max depth";
  if !max_int <= 0 then invalid_arg "lusmith: max_int must be positive"

let rec choose_node_ident () =
  let ident = choose_ident 1 10 Ident.Node in
  if IdentSet.mem ident.name !nodeidentset || List.mem ident.name keywords then
    choose_node_ident ()
  else
    begin
      nodeidentset := IdentSet.add ident.name !nodeidentset;
      ident
    end

let choose_node () =
  reset_environment ();
  (* TODO: add node name in environment to avoid multiple nodes with same name *)
  let ident = choose_node_ident () in
  let inputs = Rnd.choose_list (choose_declaration ~writable:false) !min_inputs !max_inputs in
  let outputs = Rnd.choose_list (choose_declaration ~writable:true) !min_outputs !max_outputs in
  let locals = Rnd.choose_list (choose_declaration ~writable:true) !min_locals !max_locals in
  let equations = choose_equations () in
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
  check_range "nodes" min max;
  check_configuration ();
  nodeidentset := IdentSet.empty;
  Rnd.choose_list choose_node min max;
