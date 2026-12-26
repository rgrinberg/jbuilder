(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2020 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Dune_lang.Opam_core

(** OPAM files syntax and conversion tools *)

open OpamParserTypes.FullPos
open OpamTypes
open OpamPp

module V : sig
  val ident : (value, string) t
  val string : (value, string) t
  val string_tr : (value, string) t
  val list : (value, value list) t
  val map_list : ?depth:int -> (value, 'a) t -> (value, 'a list) t
  val list_depth : int -> (value, value) t
  val map_option : (value, 'a) t -> (value list, 'b) t -> (value, 'a * 'b) t

  val map_options_2
    :  (value, 'a) t
    -> (value list, 'b) t
    -> (value list, 'c) t
    -> (value, 'a * 'b * 'c) t

  val map_pair : (value, 'a) t -> (value, 'b) t -> (value, 'a * 'b) t
  val url : (value, url) t
  val url_with_backend : OpamUrl.backend -> (value, url) t
  val compiler_version : (value, string) t
  val filter : (value list, filter) t
  val command : (value, (simple_arg * filter option) list * filter option) t

  val constraints
    :  (value, 'a) t
    -> (value list, (OpamFormula.relop * 'a) OpamFormula.formula) t

  val filtered_constraints
    :  (value, 'version) t
    -> (value list, 'version filter_or_constraint OpamFormula.formula) t

  val ext_version : (value, filter) t
  val pkgname : (value, name) t

  val package_formula
    :  [< `Conj | `Disj ]
    -> (value list, 'a) t
    -> (value, (name * 'a) OpamFormula.formula) t

  val package_formula_items
    :  [< `Conj | `Disj ]
    -> (value list, 'a) t
    -> (value list, (name * 'a) OpamFormula.formula) t

  val env_binding : (value, env_update) t
  val os_constraint : (value, (bool * string) OpamFormula.formula) t
end

module I : sig
  val items : (opamfile_item list, (string * value) list) t
  val anonymous_section : ('a, 'b) t -> ((string option * 'a) list, 'b) t

  type ('a, 'value) fields_def = (string * ('a, 'value) field_parser) list

  val fields
    :  ?name:string
    -> empty:'a
    -> ?sections:('a, (string option * opamfile_item list) list) fields_def
    -> ?mandatory_fields:string list
    -> ('a, value) fields_def
    -> (opamfile_item list, 'a * (string * bad_format) list) t

  val on_errors
    :  ?name:string
    -> ('a -> string * bad_format -> 'a)
    -> ('a * (string * bad_format) list, 'a) t

  val partition_fields
    :  ?section:bool
    -> (string -> bool)
    -> (opamfile_item list, opamfile_item list * opamfile_item list) t

  val validate_opam_version
    :  ?optional:bool
    -> format_version:opam_version
    -> ?f:(opam_version -> bool)
    -> pos:pos
    -> opam_version option
    -> unit

  val check_opam_version
    :  ?optional:bool
    -> format_version:opam_version
    -> ?f:(opam_version -> bool)
    -> unit
    -> (opamfile_item list, opamfile_item list) t

  val opam_version
    :  ?undefined:bool
    -> format_version:opam_version
    -> unit
    -> (opamfile_item list, opamfile_item list) t
end
