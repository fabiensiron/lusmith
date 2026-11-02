(* Arbres de syntaxe abstraite typés *)

open Asttypes

type t_clock =
  | TC_base
  | TC_on of t_clock * Ident.t * bool

type typed_var = Ident.t * base_ty * t_clock

type t_expr =
    { texpr_desc: t_expr_desc;
      texpr_type:  ty;
      texpr_loc: location; }

and t_expr_desc =
  | TE_const of const
  | TE_ident of Ident.t
  | TE_paren of t_expr
  | TE_op of op * t_expr list
  | TE_app of Ident.t * t_expr list
  | TE_prim of Ident.t * t_expr list
  | TE_arrow of t_expr * t_expr
  | TE_pre of t_expr
  | TE_fby of t_expr * t_expr
  | TE_when of t_expr * Ident.t * bool
  | TE_merge of Ident.t * t_expr * t_expr
  | TE_tuple of t_expr list

type t_patt =
    { tpatt_desc: Ident.t list;
      tpatt_type: ty;
      tpatt_loc: location; }

type t_equation =
    { teq_patt: t_patt;
      teq_expr: t_expr; }

type t_node =
    { tn_name: Ident.t;
      tn_input: typed_var list;
      tn_output: typed_var list;
      tn_local: typed_var list;
      tn_equs: t_equation list;
      tn_loc: location; }

type t_global =
  {
    tglob_name: Ident.t;
    tglob_type: base_ty;
    tglob_expr: t_expr;
    tglob_loc: location;
  }

type t_decl =
  | TD_node of t_node
  | TD_function of t_node
  | TD_global of t_global

type t_file = t_node list
