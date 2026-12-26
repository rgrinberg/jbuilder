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

(** Functions for converting parsed opam files back to strings *)

module FullPos : sig
  open OpamParserTypes.FullPos

  val relop_kind : [< relop_kind ] -> string
  val relop : relop -> string
  val env_update_op_kind : env_update_op_kind -> string
  val value : value -> string
  val opamfile : opamfile -> string
end
