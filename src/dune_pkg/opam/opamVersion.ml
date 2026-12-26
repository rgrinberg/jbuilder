(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2015 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Dune_lang.Opam_core

type t = string

let to_string x = x
let of_string x = x
let compare v w = OpamVersionCompare.compare v w
let current = of_string "2.2.0"

let nopatch v =
  try
    let i = String.index v '.' in
    let i = String.index_from v (i + 1) '.' in
    String.sub v 0 i
  with
  | Not_found ->
    let rec f i =
      if i >= String.length v
      then v
      else (
        match String.get v i with
        | '0' .. '9' | '.' -> f (i + 1)
        | _ -> String.sub v 0 i)
    in
    f 0
;;
