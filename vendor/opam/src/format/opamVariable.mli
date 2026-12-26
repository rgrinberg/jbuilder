(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2017 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** OPAM variables with scope (global or module), used in "opam" package
    definition files in "filters" *)

include OpamStd.ABSTRACT

type variable = t

type variable_contents =
  | B of bool
  | S of string
  | L of string list

val string_of_variable_contents : variable_contents -> string

module Full : sig
  include OpamStd.ABSTRACT

  type scope =
    | Global
    | Self
    | Package of OpamPackage.Name.t

  val scope : t -> scope
  val variable : t -> variable
  val package : ?self:OpamPackage.Name.t -> t -> OpamPackage.Name.t option
  val create : OpamPackage.Name.t -> variable -> t
  val global : variable -> t
  val self : variable -> t
end
