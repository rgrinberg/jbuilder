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

(** Typed filename manipulation: [Base], [Dir], [SubPath], and [t] *)

module Base : sig
  include OpamStd.ABSTRACT
end

module Dir : sig
  type t
end

type t

val raw : string -> t
val to_string : t -> string

module SubPath : sig
  type t

  val of_string : string -> t
  val to_string : t -> string
  val normalised_string : t -> string
end
