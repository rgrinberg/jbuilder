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

(** Formulas on variables, as used in opam files build scripts *)

open OpamTypes

val to_string
  :  ?custom:
       (context:[> `And | `Defined | `Not | `Or | `Relop ]
        -> paren:(?cond:bool -> string -> string)
        -> filter
        -> string option)
  -> filter
  -> string

val fold_down_left : ('a -> filter -> 'a) -> 'a -> filter -> 'a
val map_up : (filter -> filter) -> filter -> filter
val string_interp_regex : Re.re

type env = full_variable -> variable_contents option
type fident = name option list * variable * (string * string) option

val desugar_fident : fident -> fident

val expand_string
  :  ?partial:bool
  -> ?default:(string -> string)
  -> env
  -> string
  -> string

val eval_to_bool : ?default:bool -> env -> filter -> bool
val partial_eval : env -> filter -> filter
val of_formula : ('a -> filter) -> 'a generic_formula -> filter

val gen_filter_formula
  :  ('a -> [< `True | `False | `Formula of 'b OpamTypes.generic_formula ])
  -> ('c * 'a) OpamFormula.formula
  -> ('c * 'b OpamTypes.generic_formula) OpamFormula.formula

val string_of_filtered_formula : filtered_formula -> string

val filter_deps
  :  build:bool
  -> post:bool
  -> ?test:bool
  -> ?doc:bool
  -> ?dev_setup:bool
  -> ?dev:bool
  -> ?default_version:version
  -> ?default:bool
  -> filtered_formula
  -> formula

val escape_value : string -> string

val expand_string_aux
  :  ?partial:bool
  -> ?escape_value:(string -> string)
  -> ?default:(string -> string)
  -> (full_variable -> variable_contents option)
  -> string
  -> string
