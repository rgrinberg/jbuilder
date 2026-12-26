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

(** URL parsing and printing, with support for our different backends *)

type version_control =
  [ `git
  | `darcs
  | `hg
  ]

type backend =
  [ `http
  | `rsync
  | version_control
  ]

exception Parse_error of string

type t =
  { transport : string
  ; path : string
  ; hash : string option
  ; backend : backend
  }

val parse : ?backend:backend -> ?handle_suffix:bool -> ?from_file:bool -> string -> t
val compare : t -> t -> int
val equal : t -> t -> bool
val of_string : string -> t
val to_string : t -> string
val empty : t
val base_url : t -> string
val basename : t -> string
