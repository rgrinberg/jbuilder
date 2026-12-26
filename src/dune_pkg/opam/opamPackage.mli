(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2019 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** The package type, and package name type (name+version, values often called
    "nv" in the code) *)

module Version : sig
  type t

  module Set : OpamStd.SET with type elt = t
  module Map : OpamStd.MAP with type key = t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val to_string : t -> string
  val of_string : string -> t
end

module Name : sig
  include OpamStd.ABSTRACT

  val unsafe_of_string : string -> t
  val compare : t -> t -> int
  val equal : t -> t -> bool
end

type t = private
  { name : Name.t
  ; version : Version.t
  }

include OpamStd.ABSTRACT with type t := t

val name : t -> Name.t
val name_to_string : t -> string
val version : t -> Version.t
val version_to_string : t -> string
val create : Name.t -> Version.t -> t
val compare : t -> t -> int
val equal : t -> t -> bool
val hash : t -> int
