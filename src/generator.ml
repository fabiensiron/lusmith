(*
   Lusmith: generation of well-typed, causal, initially-defined Lustre nodes.

   For now the generated lustre contains only a single clock, and only integer
   and boolean arithmetics. Only the kernel Lustre operators are implemented for now.
*)

module Make(Config : sig
    val profile : Profile.t
    val parameters : Parameters.t
  end) = struct

  module Ast = Typed_ast
  module IdentSet = Set.Make(String)
  module IdentMap = Map.Make(String)

  let features = Config.profile.features
  let parameters = Config.parameters

  type fkind =
    | Fkind_stateful
    | Fkind_stateless

  module VarSet = Set.Make(struct
      type t = Typed_ast.typed_var
      let compare (v1, _, c1) (v2, _, c2) =  compare (v1.Ident.id, c1) (v2.Ident.id, c2)
    end)

  module FunSet = Set.Make(struct
      type t = Ident.t * Asttypes.base_ty list * Asttypes.base_ty list * fkind
      let compare = compare
    end)

  let identset = ref IdentSet.empty     (* node generated identifiers *)
  let nodeidentset = ref IdentSet.empty (* globale node generated identifiers *)
  let globalidentset = ref VarSet.empty (* global generated identifiers *)
  let rset = ref VarSet.empty           (* identifiers that could be read *)
  let wset = ref VarSet.empty           (* identifiers that could be written *)
  let fset = ref FunSet.empty           (* previously generated nodes *)
  let depmap = ref IdentMap.empty       (* computed dependencies of each variables *)

  type context = {
    clk : Ast.t_clock ;
    ty : Asttypes.ty;
    targets : IdentSet.t;
    delayed : bool;        (* causality restriction *)
    initialized : bool;    (* initialization restriction *)
    stateless : bool;
  }

  let empty_context =
    {
      clk = Ast.TC_base ;
      ty = [] ;
      targets = IdentSet.empty ;
      delayed = false ;
      initialized = false ;
      stateless = false ;
    }

  let loc () = Lexing.dummy_pos, Lexing.dummy_pos

  let reset_environment () =
    identset :=
      VarSet.fold
        (fun (id, _, _) acc -> IdentSet.add id.Ident.name acc)
        !globalidentset IdentSet.empty;
    rset := !globalidentset;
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
    ctxt.delayed ||
    IdentSet.for_all
      (fun target -> target <> var && not @@ IdentSet.mem target deps)
      ctxt.targets

  let var_candidates ctxt =
    List.filter
      (fun (id, ty, clk) ->
         [ty] = ctxt.ty &&
         can_read ctxt id.Ident.name &&
         clk = ctxt.clk)
    @@ VarSet.elements !rset

  let fun_candidates ctxt =
    List.filter
      (fun (_, outputs_ty, _, fkind) ->
         outputs_ty = ctxt.ty && (fkind = Fkind_stateless || not ctxt.stateless))
    @@ FunSet.elements !fset

  let clock_candidates ctxt =
    List.filter
      (fun (id, ty, clk) ->
         [ty] = [Asttypes.Tbool] &&
         can_read ctxt id.Ident.name &&
         ctxt.clk = clk)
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

  let choose_base_type _ =
    [ Asttypes.Tint ; Asttypes.Treal ; Asttypes.Tbool ] |> Rnd.choose_list_elt

  let choose_type ctxt =
    [ choose_base_type ctxt ]

  let _choose_ordered_type _ =
    [ [ Asttypes.Tint ; Asttypes.Treal ] |> Rnd.choose_list_elt ]

  (* ************************************************************************** *)
  (*                               Expressions                                  *)
  (* ************************************************************************** *)

  let rec choose_expr_const ctxt _ _ =
    match ctxt.ty with
    | [Tbool] ->
      Ast.TE_const (Asttypes.Cbool (Rnd.choose_bool ()))
    | [Tint] ->
      let n = Rnd.choose_int parameters.max_int in
      if Rnd.choose_bool () then Ast.TE_const (Asttypes.Cint n)
      else Ast.TE_const (Asttypes.Cint (-n))
    | [Treal] ->
      let r = Rnd.choose_real parameters.max_real in
      if Rnd.choose_bool () then Ast.TE_const (Asttypes.Creal r)
      else Ast.TE_const (Asttypes.Creal (-. r))
    | _ -> failwith "unsupported"

  and choose_expr_ident ctxt candidates n : Typed_ast.t_expr_desc =
    match candidates with
    | [] ->
      choose_expr_const ctxt candidates n (* fallback on const if we don't found a var *)
    | _ ->
      let (var, _, _) = Rnd.choose_list_elt candidates in
      let vname = var.Ident.name in
      if not ctxt.delayed then
        IdentSet.iter (fun target -> add_deps target vname) ctxt.targets;
      Ast.TE_ident var

  and choose_expr_op ctxt _candidates n =
    let unary op ty n =
      let e = choose_expr { ctxt with ty } @@ n - 1 in
      Ast.TE_op (op, [e])
    in
    let binary op ty n =
      let ctxt = { ctxt with ty } in
      let lhs = choose_expr ctxt @@ n - 1 in
      let rhs = choose_expr ctxt @@ n - 1 in
      Ast.TE_op (op, [lhs; rhs])
    in
    let nary op ty max_arity n =
      let arity = 2 + (Rnd.choose_int @@ max_arity - 1) in
      let ctxt = { ctxt with ty } in
      let args = List.init arity (fun _ -> choose_expr ctxt @@ n - 1) in
      Ast.TE_op (op, args)
    in
    let comparison op fty n = binary op (fty ()) n in
    let operators =
      match ctxt.ty with
      | [Tint] -> [
          binary Asttypes.Op_add [Tint];
          binary Asttypes.Op_sub [Tint];
          binary Asttypes.Op_mul [Tint];
          binary Asttypes.Op_div [Tint];
          unary Asttypes.Op_neg [Tint];
        ]
      | [Tbool] -> [
          unary Asttypes.Op_not [Tbool];
          binary Asttypes.Op_and [Tbool];
          binary Asttypes.Op_or [Tbool];
          binary Asttypes.Op_xor [Tbool];
          comparison Asttypes.Op_eq choose_type;
          comparison Asttypes.Op_neq choose_type;
          comparison Asttypes.Op_lt (fun _ -> [Tint]);
          comparison Asttypes.Op_le (fun _ -> [Tint]);
          comparison Asttypes.Op_gt (fun _ -> [Tint]);
          comparison Asttypes.Op_ge (fun _ -> [Tint]);
          comparison Asttypes.Op_lt_f (fun _ -> [Treal]);
          comparison Asttypes.Op_le_f (fun _ -> [Treal]);
          comparison Asttypes.Op_gt_f (fun _ -> [Treal]);
          comparison Asttypes.Op_ge_f (fun _ -> [Treal]);
        ]
      | [Treal] -> [
          unary Asttypes.Op_neg_f [Treal];
          binary Asttypes.Op_add_f [Treal];
          binary Asttypes.Op_sub_f [Treal];
          binary Asttypes.Op_mul_f [Treal];
          binary Asttypes.Op_div_f [Treal];
        ]
      | _ -> invalid_arg "lusmith: expected scalar type in choose_expr_op"
    in
    (* n-ary exclusion *)
    let operators =
      if features.excludes && ctxt.ty = [Tbool] then
        (nary Asttypes.Op_excludes [Tbool] parameters.max_exclusion_arity)::operators
      else operators
    in
    (* implies *)
    let operators =
      if features.implies && ctxt.ty = [Tbool] then
        (binary Asttypes.Op_impl [Tbool] )::operators
      else operators
    in
    (* modulo *)
    let operators =
      if features.modulo && ctxt.ty = [Tint] then
        (binary Asttypes.Op_mod [Tint])::operators
      else operators
    in
    (* casts *)
    let operators =
      if features.casts && ctxt.ty = [Tint] then
        (unary Asttypes.Op_to_int [Treal])::operators
      else operators
    in
    let operators =
      if features.casts && ctxt.ty = [Treal] then
        (unary Asttypes.Op_to_real [Tint])::operators
      else operators
    in
    (Rnd.choose_list_elt operators) n

  and choose_expr_if ctxt _candidates n =
    let cond = choose_expr { ctxt with ty = [Asttypes.Tbool] } @@ n - 1 in
    let then_expr = choose_expr ctxt @@ n - 1 in
    let else_expr = choose_expr ctxt @@ n - 1 in
    Ast.TE_op (Asttypes.Op_if, [cond; then_expr; else_expr])

  and choose_expr_arrow ctxt _candidates n =
    Ast.TE_arrow (
      choose_expr ctxt @@ n - 1,
      choose_expr { ctxt with initialized = true } @@ n - 1)

  and choose_expr_pre ctxt _candidates n =
    Ast.TE_pre (
      choose_expr { ctxt with delayed = true; initialized = false } @@ n - 1
    )

  and choose_expr_fby ctxt _candidates n =
    Ast.TE_fby (
      choose_expr ctxt @@ n- 1,
      choose_expr { ctxt with initialized = false; delayed = true} @@ n - 1
    )

  and choose_expr_paren ctxt _candidates n =
    Ast.TE_paren (choose_expr ctxt @@ n - 1)

  and choose_expr_tuple ctxt _candidates n =
    Ast.TE_tuple
      (List.map (fun ty ->
           choose_expr { ctxt with ty = [ty] } (n - 1)
         ) ctxt.ty)

  and choose_expr_merge ctxt _candidates n =
    match clock_candidates ctxt with
    | [] -> failwith "could not find any clock candidates"
    | candidates ->
      let (var, _, _) = Rnd.choose_list_elt candidates in
      let vname = var.Ident.name in
      if not ctxt.delayed then
        IdentSet.iter (fun target -> add_deps target vname) ctxt.targets;
      Ast.TE_merge
        (var,
         choose_expr { ctxt with clk = Ast.TC_on (ctxt.clk, var, true)  } @@ n - 1,
         choose_expr { ctxt with clk = Ast.TC_on (ctxt.clk, var, false) } @@ n - 1)

  and choose_expr_when ctxt _candidates n =
    match ctxt.clk with
    | Ast.TC_base -> failwith "Could not use when for base clock"
    | Ast.TC_on (parent_clk, var, positive) ->
      let ctxt = { ctxt with clk = parent_clk } in
      Ast.TE_when (choose_expr ctxt @@ n - 1, var, positive)

  and choose_expr_app ctxt _candidates n =
    let (name, _outputs, inputs, _) =
      Rnd.choose_list_elt @@ fun_candidates ctxt
    in
    Ast.TE_app
      (name,
       List.map (fun ty ->
           choose_expr { ctxt with ty = [ty] ; initialized = false } (n - 1)
         ) inputs)

  and choose_expr ctxt n =
    let var_candidates = var_candidates ctxt in
    let fun_candidates = fun_candidates ctxt in
    let clk_candidates = clock_candidates ctxt in
    (* core generators *)
    let generators =
      if n <= 0 then
        match ctxt.ty with
        | [Asttypes.Tint] | [Asttypes.Tbool] | [Asttypes.Treal] -> [ choose_expr_const ]
        | _ :: _ -> [ choose_expr_tuple ]
        | _ -> invalid_arg "lusmith: empty type in choose_expr"
      else
        match ctxt.ty with
        | [Asttypes.Tint] | [Asttypes.Treal] | [Asttypes.Tbool] ->
          [ choose_expr_const; choose_expr_op; choose_expr_paren ; choose_expr_if ]
        | _ :: _ -> [ choose_expr_if ; choose_expr_paren ; choose_expr_tuple ]
        | _ -> invalid_arg "lusmith: empty type in choose_expr"
    in
    (* add temporal operators *)
    let generators =
      if n > 0 && features.init && not ctxt.stateless then
        (choose_expr_arrow) :: generators
      else generators
    in
    let generators =
      if n > 0 && ctxt.initialized && features.pre && not ctxt.stateless then
        choose_expr_pre :: generators
      else generators
    in
    let generators =
      if features.fby && n > 0 && not ctxt.stateless then
        (choose_expr_fby) :: generators
      else generators
    in
    (* add variable generator *)
    let generators =
      if var_candidates <> [] then (choose_expr_ident) :: generators
      else generators
    in
    (* add function call generator *)
    let generators =
      if n > 0 && fun_candidates <> [] then (choose_expr_app) :: generators
      else generators
    in
    (* add clock operators *)
    let generators =
      if features.clocks && n > 0 && clk_candidates <> [] then
        choose_expr_merge::generators
      else generators
    in
    let generators =
      if features.clocks && ctxt.clk <> Ast.TC_base then
        choose_expr_when::generators
      else generators
    in
    Ast.{
      texpr_desc = (Rnd.choose_list_elt generators) ctxt var_candidates n;
      texpr_type = ctxt.ty;
      texpr_loc = loc ();
    }

  (* ************************************************************************** *)
  (*                               Equations                                    *)
  (* ************************************************************************** *)

  let choose_vars available arity =
    let rec loop available n =
      if n = 0 then []
      else
        let var = choose_varset available in
        var :: loop (VarSet.remove var available) (n - 1)
    in
    loop available arity

  let choose_patt ctxt =
    let ((_, _, clk) as var0) = choose_varset !wset in
    let available = VarSet.filter (fun (_, _, clk1) -> clk1 = clk) !wset in
    let limit = min parameters.max_tuple_arity @@ VarSet.cardinal available in
    let arity = 1 + Rnd.choose_int limit in
    let vars = var0 :: choose_vars (VarSet.remove var0 available) (arity - 1) in
    List.iter (fun v -> wset := VarSet.remove v !wset) vars;
    let ty = List.map (fun (_,ty,_) -> ty) vars in
    let targets =
      List.fold_left
        (fun acc (id, _, _) ->
           IdentSet.add id.Ident.name acc)
        IdentSet.empty vars
    in
    let ctxt = { ctxt with ty; targets; clk } in
    (Ast.{
        tpatt_desc = List.map (fun (v,_,_) -> v) vars;
        tpatt_type = ty;
        tpatt_loc = loc ();
      }, ctxt)

  let choose_equation ctxt () =
    let (patt, ctxt) = choose_patt ctxt in
    let expr =
      choose_expr { ctxt with delayed = false ; initialized = false }
        parameters.max_depth in
    Ast.{
      teq_patt = patt;
      teq_expr = expr;
    }

  let rec choose_list_while cond f =
    if cond () then
      (* here f has a side-effect necessary to make the loop converge, is it safe ?*)
      let elt = f () in elt :: choose_list_while cond f
    else []

  let choose_equations ctxt =
    choose_list_while
      (fun () -> VarSet.cardinal !wset > 0)
      (choose_equation ctxt)

  (* ************************************************************************** *)
  (*                         Declarations and Nodes                             *)
  (* ************************************************************************** *)

  let keywords = [
    "or" ; "and" ; "if" ; "end" ; "of" ; "fi" ; "any" ; "at" ; "in" ; "_" ; "do" ;
    "on" ; "let" ; "mod" ; "assert" ; "automaton" ; "case" ; "continue" ;
    "do" ; "done" ; "double" ; "else" ; "end" ; "every" ; "external" ;
    "false" ; "true" ; "fby" ; "float" ; "float32" ; "float64" ;
    "initially" ; "int" ; "int16" ; "int32" ; "int64" ; "int8" ; "land" ;
    "last" ; "lnot" ; "lor" ; "lsl" ; "lsr" ; "lxor" ; "merge" ;
    "node" ; "not" ; "otherwise" ; "real" ; "reset" ; "restart" ; "returns" ;
    "state" ; "switch" ; "tel" ; "then" ; "type" ; "uint" ; "uint16" ;
    "uint32" ; "uint64" ; "uint8" ; "unless" ; "until" ; "var" ;
    "when" ; "whenot" ; "xor" ; "is"; "_"
  ]

  let rec clock_depth = function
    | Ast.TC_base -> 0
    | Ast.TC_on (parent, _, _) -> 1 + clock_depth parent

  let rec clock_vars = function
    | Ast.TC_base -> []
    | Ast.TC_on (parent, controller, _) -> controller :: clock_vars parent

  let add_clock_deps variable clock =
    List.iter
      (fun controller ->
         add_deps variable controller.Ident.name)
      (clock_vars clock)

  let choose_clock () =
    let candidates =
      VarSet.elements !rset
      |> List.filter (fun ((_, ty, clk) as var) ->
          ty = Asttypes.Tbool &&
          not (VarSet.mem var !globalidentset) &&
          clock_depth clk < parameters.max_clock_depth)
    in
    if not features.clocks || candidates = [] || Rnd.choose_bool () (* 3 <> 0 *) then
      Ast.TC_base
    else
      let (id, _, clk) = Rnd.choose_list_elt candidates in
      Ast.TC_on (clk, id, Rnd.choose_bool ())

  (* TODO: allow clocked declaration for node inputs and outputs *)
  let rec choose_declaration ~writable ?(clk:Ast.t_clock option) () =
    let typ = choose_base_type () in
    let clk = match clk with None -> choose_clock () | Some c -> c in
    let ident = choose_ident parameters.min_ident parameters.max_ident Ident.Stream in
    if IdentSet.mem ident.name !identset || List.mem ident.name keywords ||
       (* TODO: temporary fix for heptagon *)
       ident.name.[0] = '_' || ident.name.[(String.length ident.name) - 1] = '_' ||
       List.mem "" (String.split_on_char '_' ident.name) then
      choose_declaration ~writable ~clk ()
    else
      begin
        let var = (ident, typ, clk) in
        identset := IdentSet.add ident.name !identset;
        add_clock_deps ident.name clk;
        rset := VarSet.add var !rset;
        if writable then
          wset := VarSet.add var !wset;
        var
      end

  let check_range name min max =
    if min < 0 || min > max then
      invalid_arg
        (Printf.sprintf "lusmith: invalid range %s = [%d, %d]" name min max)

  let check_configuration () =
    check_range "identifier length" parameters.min_ident parameters.max_ident;
    if parameters.min_ident < 1 then
      invalid_arg "lusmith: identifier length must be positive";
    check_range "inputs" parameters.min_inputs parameters.max_inputs;
    check_range "outputs" parameters.min_outputs parameters.max_outputs;
    if parameters.min_outputs < 1 then
      invalid_arg "lusmith: at least one output is required";
    check_range "locals" parameters.min_locals parameters.max_locals;
    if parameters.max_depth < 0 then
      invalid_arg "lusmith: negative max depth";
    if parameters.max_tuple_arity < 1 then
      invalid_arg "lusmith: invalid max tuple arity";
    if parameters.max_int <= 0 then
      invalid_arg "lusmith: max_int must be positive"

  let rec choose_node_ident () =
    let ident = choose_ident 1 10 Ident.Node in
    if IdentSet.mem ident.name !nodeidentset || List.mem ident.name keywords ||
       ident.name.[0] = '_' || ident.name.[(String.length ident.name) - 1] = '_' ||
       List.mem "" (String.split_on_char '_' ident.name)
    then
      choose_node_ident ()
    else
      begin
        nodeidentset := IdentSet.add ident.name !nodeidentset;
        ident
      end

  let choose_node ?(stateless = false) () =
    reset_environment ();
    let ident = choose_node_ident () in
    let inputs =
      Rnd.choose_list (choose_declaration ~writable:false ~clk:Ast.TC_base)
        parameters.min_inputs parameters.max_inputs |> List.rev in
    let outputs =
      Rnd.choose_list (choose_declaration ~writable:true ~clk:Ast.TC_base)
        parameters.min_outputs parameters.max_outputs |> List.rev in
    let locals =
      Rnd.choose_list (choose_declaration ~writable:true)
        parameters.min_locals parameters.max_locals |> List.rev in
    let ctxt = { empty_context with stateless } in
    let equations = choose_equations ctxt in
    (* pp_deps (); *)
    let fkind = if stateless then Fkind_stateless else Fkind_stateful in
    fset :=
      FunSet.add
        (ident,
         List.map (fun (_,t,_) -> t) outputs,
         List.map (fun (_,t,_) -> t) inputs,
         fkind)
        !fset;
    Ast.{
      tn_name = ident;
      tn_input = inputs;
      tn_output = outputs;
      tn_local = locals;
      tn_equs = equations;
      tn_loc = loc ();
    }

  let choose_glob () =
    reset_environment ();
    let (id, ty, _clk) as var = choose_declaration ~writable:false ~clk:Ast.TC_base () in
    globalidentset := VarSet.add var !globalidentset;
    let ctxt = {
      empty_context with ty = [ty]; targets = IdentSet.singleton id.Ident.name } in
    let value = choose_expr_const ctxt [] 0 in
    Ast.{
      tglob_name = id;
      tglob_type = ty;
      tglob_expr = Ast.{
          texpr_desc = value;
          texpr_type = ctxt.ty;
          texpr_loc = loc (); };
      tglob_loc = loc ();
    }

  let choose_decl () =
    if Rnd.choose_bool () || not (features.globals || features.functions) then
      Ast.TD_node (choose_node ())
    else
      if not features.globals then
        Ast.TD_function (choose_node ~stateless:true ())
      else if not features.functions then
        Ast.TD_global (choose_glob ())
      else if Rnd.choose_bool () then
        Ast.TD_global (choose_glob ())
      else
        Ast.TD_function (choose_node ~stateless:true ())

  let choose_file min max =
    check_range "nodes" min max;
    check_configuration ();
    nodeidentset := IdentSet.empty;
    globalidentset := VarSet.empty;
    fset := FunSet.empty;
    Rnd.choose_list choose_decl min max |> List.rev;
end
