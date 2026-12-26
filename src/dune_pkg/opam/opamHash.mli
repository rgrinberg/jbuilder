(**************************************************************************)
(*                                                                        *)
(*    Copyright 2016-2017 OCamlPro                                        *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

(** Stored as hexadecimal strings *)
type kind =
  [ `MD5
  | `SHA256
  | `SHA512
  ]

type t

val unsafe_of_lowercase_hex : kind -> string -> t
val compare : t -> t -> int
val equal : t -> t -> bool
val of_string : string -> t
val to_string : t -> string
val of_string_opt : string -> t option
val to_path : t -> string list
val sort : t list -> t list
val mismatch : string -> t -> t option
val compute : ?kind:kind -> string -> t
val compute_from_string : ?kind:kind -> string -> t
