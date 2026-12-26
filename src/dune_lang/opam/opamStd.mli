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

(** Generic stdlib functions (String, List, Option submodules...) *)

module type SET = sig
  include Set.S

  val of_list : elt list -> t
  val to_list_map : (elt -> 'b) -> t -> 'b list
end

module type MAP = sig
  include Map.S

  val keys : 'a t -> key list
  val values : 'a t -> 'a list
  val find_opt : key -> 'a t -> 'a option
  val of_list : (key * 'a) list -> 'a t
  val safe_add : key -> 'a -> 'a t -> 'a t
end

module type ABSTRACT = sig
  type t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val of_string : string -> t
  val to_string : t -> string

  module Set : SET with type elt = t
  module Map : MAP with type key = t
end

module AbstractString : ABSTRACT with type t = string

module type OrderedType = sig
  include Set.OrderedType

  val to_string : t -> string
end

module Set : sig
  module Make (S : OrderedType) : SET with type elt = S.t
end

module Map : sig
  module Make (S : OrderedType) : MAP with type key = S.t
end

module Option : sig
  val map : ('a -> 'b) -> 'a option -> 'b option
  val default : 'a -> 'a option -> 'a
  val compare : ('a -> 'a -> int) -> 'a option -> 'a option -> int
  val to_string : ?none:string -> ('a -> string) -> 'a option -> string
  val none : 'a -> 'b option

  module Op : sig
    val ( >>= ) : 'a option -> ('a -> 'b option) -> 'b option
    val ( >>| ) : 'a option -> ('a -> 'b) -> 'b option
  end
end

module List : sig
  val concat_map
    :  ?left:string
    -> ?right:string
    -> ?nil:string
    -> ?last_sep:string
    -> string
    -> ('a -> string)
    -> 'a list
    -> string

  val sort_nodup : ('a -> 'a -> int) -> 'a list -> 'a list
  val filter_map : ('a -> 'b option) -> 'a list -> 'b list
  val assoc : ('a -> 'a -> bool) -> 'a -> ('a * 'b) list -> 'b
  val mem_assoc : ('a -> 'a -> bool) -> 'a -> ('a * 'b) list -> bool
end

module String : sig
  module Map : MAP with type key = string
  module Set : SET with type elt = string

  val starts_with : prefix:string -> string -> bool
  val ends_with : suffix:string -> string -> bool
  val contains_char : string -> char -> bool
  val compare_case : string -> string -> int
  val strip : string -> string
  val remove_prefix : prefix:string -> string -> string
  val cut_at : string -> char -> (string * string) option
  val rcut_at : string -> char -> (string * string) option
  val split : string -> char -> string list
end

module Exn : sig
  val fatal : exn -> unit
end

module Op : sig
  val ( @@ ) : ('a -> 'b) -> 'a -> 'b
  val ( |> ) : 'a -> ('a -> 'b) -> 'b
  val ( @* ) : ('b -> 'c) -> ('a -> 'b) -> 'a -> 'c
  val ( @> ) : ('a -> 'b) -> ('b -> 'c) -> 'a -> 'c
end
