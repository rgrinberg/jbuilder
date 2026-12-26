(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2018 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Dune_lang.Opam_core

(** Helper functions on the base types (from [OpamTypes]) *)

open OpamParserTypes.FullPos
open OpamTypes

val pos_null : pos
val nullify_pos : 'a -> 'a with_pos
val pos_best : pos -> pos -> pos
val pos_file : filename -> pos
val string_of_pos : pos -> string

val filter_ident_of_string
  :  string
  -> name option list * variable * (string * string) option

val string_of_filter_ident
  :  name option list * variable * (string * string) option
  -> string

val pkg_flag_of_string : string -> package_flag
val string_of_pkg_flag : package_flag -> string
