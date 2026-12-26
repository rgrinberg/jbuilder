(**************************************************************************)
(*                                                                        *)
(*    Copyright 2019 OCamlPro                                             *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

open Dune_lang.Opam_core

type t = string

let of_string s = s
let to_string s = s
let compare = OpamStd.String.compare_case
let equal s r = compare s r = 0

module O = struct
  type tmp = t
  type t = tmp

  let compare = compare
  let to_string = to_string
end

module Set = OpamStd.Set.Make (O)
module Map = OpamStd.Map.Make (O)
