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

(** Parsing positions and error reporting helpers *)

open OpamParserTypes.FullPos

type bad_format = pos option * string

exception Bad_format of bad_format
exception Bad_format_list of bad_format list
exception Bad_version of bad_format

val bad_format : ?pos:pos -> ('a, unit, string, 'b) format4 -> 'a
val bad_version : ?pos:pos -> ('a, unit, string, 'b) format4 -> 'a
val string_of_bad_format : ?file:string -> exn -> string
