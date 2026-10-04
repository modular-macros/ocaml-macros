(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Translation from typed abstract syntax to lambda terms,
   for the core language *)

open Asttypes
open Typedtree
open Lambda
open Debuginfo.Scoped_location

type world =
  | Run_world
  | Compile_world

type macro_env =
  { me_param : Ident.t;
    me_index : (Ident.t * int) list;
    me_group : Ident.Set.t }

type template_apps_mode =
  | Tapps_inactive
  | Tapps_items
  | Tapps_plain_body
  | Tapps_template_body
  | Tapps_template_plain_body

type template_application_idents =
  { ta_mcode : Ident.t;
    ta_arg : Ident.t;
    ta_funct : Ident.t }

type template_body_app =
  { tba_m_id : Ident.t;
    tba_hole : Ident.t;
    tba_pair : Ident.t;
    tba_env_params : Ident.t list;
    tba_env : lambda;
    tba_lit_funct : Ident.t option;
    tba_lit_arg : Ident.t option }

type unit_state =
  { mutable hidden_application_binders : Ident.Set.t;
    mutable template_applications :
      template_application_idents Ident.Map.t }

type context =
  { world : world;
    single_block : bool;
    quotation_depth : int;
    macro_env : macro_env option;
    splice_source : (context -> expression -> lambda_splice) option;
    closing : Ident.t Ident.Map.t;
    quoted_variables : Ident.Set.t ref option;
    generator_environments : Ident.Set.t ref option;
    unit_globals : Ident.t -> Ident.t;
    template_apps_mode : template_apps_mode;
    application_fragments : (Location.t * Ident.t * lambda) list ref;
    template_splice_report : (Location.t -> lambda) option;
    template_body_apps : template_body_app list ref option;
    template_body_pending_chain : (lambda -> lambda) list ref option;
    unit_state : unit_state }

val initial_context: unit -> context

val in_quotation: context -> bool

val rename_unit_globals: context -> lambda -> lambda


val pure_module : module_expr -> let_kind

val transl_exp: ctx:context -> scopes:scopes -> expression -> lambda
val transl_apply: ctx:context -> scopes:scopes
                  -> ?tailcall:tailcall_attribute
                  -> ?inlined:inline_attribute
                  -> ?specialised:specialise_attribute
                  -> lambda -> (arg_label * apply_arg) list
                  -> scoped_location -> lambda
val transl_let: ctx:context -> scopes:scopes -> ?in_structure:bool -> rec_flag
                -> value_binding list -> lambda -> lambda

type captured =
  { quoted : Ident.Set.t;
    environments : Ident.Set.t
 }

val captured_variables: ctx:context -> scopes:scopes -> expression -> captured

val transl_extension_constructor: scopes:scopes ->
  Env.t -> Path.t option ->
  extension_constructor -> lambda

val transl_scoped_exp : ctx:context -> scopes:scopes -> expression -> lambda

type error =
    Free_super_var
  | Unreachable_reached
  | Objects_in_staged_code

exception Error of Location.t * error

val check_no_objects : ?anywhere:bool -> Typedtree.expression -> unit

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer

(* Forward declaration -- to be filled in by Translmod.transl_module *)
val transl_module :
      (ctx:context -> scopes:scopes -> module_coercion -> Path.t option ->
       module_expr -> lambda) ref
val transl_struct_item :
      (ctx:context -> scopes:scopes -> Ident.t list -> Path.t option ->
       structure_item -> (Ident.t list -> lambda) -> lambda) ref
val transl_object :
      (ctx:context -> scopes:scopes -> Ident.t -> string list ->
       class_expr -> lambda) ref
