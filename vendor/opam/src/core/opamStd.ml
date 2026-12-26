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

module type OrderedType = sig
  include Set.OrderedType

  val to_string : t -> string
end

module OpamList = struct
  let concat_map ?(left = "") ?(right = "") ?nil ?last_sep sep f =
    let last_sep =
      match last_sep with
      | None -> sep
      | Some sep -> sep
    in
    function
    | [] ->
      (match nil with
       | Some s -> s
       | None -> left ^ right)
    | l ->
      let seplen = String.length sep in
      let strs, len =
        List.fold_left
          (fun (strs, len) x ->
             let s = f x in
             s :: strs, String.length s + seplen + len)
          ([], String.length left + String.length right - seplen)
          l
      in
      let len =
        match l with
        | _ :: _ :: _ -> len + String.length last_sep - seplen
        | _ -> len
      in
      let buf = Bytes.create len in
      let prepend i s =
        let slen = String.length s in
        Bytes.blit_string s 0 buf (i - slen) slen;
        i - slen
      in
      let pos = prepend len right in
      let pos = prepend pos (List.hd strs) in
      let pos =
        List.fold_left
          (fun (pos, cur_sep) s -> prepend (prepend pos cur_sep) s, sep)
          (pos, last_sep)
          (List.tl strs)
        |> fst
      in
      let pos = prepend pos left in
      assert (pos = 0);
      Bytes.to_string buf
  ;;

  let rec remove_duplicates eq = function
    | a :: (b :: _ as r) when eq a b -> remove_duplicates eq r
    | a :: r -> a :: remove_duplicates eq r
    | [] -> []
  ;;

  let sort_nodup cmp l = remove_duplicates (fun a b -> cmp a b = 0) (List.sort cmp l)

  let filter_map f l =
    let rec loop accu = function
      | [] -> List.rev accu
      | h :: t ->
        (match f h with
         | None -> loop accu t
         | Some x -> loop (x :: accu) t)
    in
    loop [] l
  ;;

  let rec assoc eq x = function
    | [] -> raise Not_found
    | (a, b) :: r -> if eq a x then b else assoc eq x r
  ;;

  let rec mem_assoc eq x = function
    | [] -> false
    | (a, _) :: r -> eq a x || mem_assoc eq x r
  ;;
end

module Set = struct
  module Make (O : OrderedType) = struct
    module S = Set.Make (O)
    include S

    let fold f set i =
      let r = ref i in
      S.iter (fun elt -> r := f elt !r) set;
      !r
    ;;

    let of_list l = List.fold_left (fun set e -> add e set) empty l
    let to_list_map f set = fold (fun x acc -> f x :: acc) set []
  end
end

module Map = struct
  module Make (O : OrderedType) = struct
    module M = Map.Make (O)
    include M

    let fold f map i =
      let r = ref i in
      M.iter (fun key value -> r := f key value !r) map;
      !r
    ;;

    let map f map = fold (fun key value map -> add key (f value) map) map empty
    let mapi f map = fold (fun key value map -> add key (f key value) map) map empty
    let values map = List.rev (M.fold (fun _ v acc -> v :: acc) map [])
    let keys map = List.rev (M.fold (fun k _ acc -> k :: acc) map [])
    let of_list l = List.fold_left (fun map (k, v) -> add k v map) empty l

    let find_opt k map =
      try Some (find k map) with
      | Not_found -> None
    ;;

    let safe_add k v map =
      if mem k map
      then failwith (Printf.sprintf "duplicate entry %s" (O.to_string k))
      else add k v map
    ;;
  end
end

module AbstractString = struct
  type t = string

  let compare = String.compare
  let equal = String.equal
  let of_string x = x
  let to_string x = x

  module O = struct
    type t = string

    let to_string = to_string
    let compare = compare
  end

  module Set = Set.Make (O)
  module Map = Map.Make (O)
end

module Option = struct
  let map f = function
    | None -> None
    | Some x -> Some (f x)
  ;;

  let default dft = function
    | None -> dft
    | Some x -> x
  ;;

  let compare cmp o1 o2 =
    match o1, o2 with
    | None, None -> 0
    | Some _, None -> 1
    | None, Some _ -> -1
    | Some x1, Some x2 -> cmp x1 x2
  ;;

  let to_string ?(none = "") f = function
    | Some x -> f x
    | None -> none
  ;;

  let none _ = None

  module Op = struct
    let ( >>= ) = function
      | None -> fun _ -> None
      | Some x -> fun f -> f x
    ;;

    let ( >>| ) opt f = map f opt
  end
end

module OpamString = struct
  module OString = struct
    type t = string

    let compare = String.compare
    let to_string x = x
  end

  module Set = Set.Make (OString)
  module Map = Map.Make (OString)

  let starts_with ~prefix s =
    let x = String.length prefix in
    let n = String.length s in
    n >= x
    &&
    let rec chk i = i >= x || (prefix.[i] = s.[i] && chk (i + 1)) in
    chk 0
  ;;

  let ends_with ~suffix s =
    let x = String.length suffix in
    let n = String.length s in
    n >= x
    &&
    let rec chk i = i >= x || (suffix.[i] = s.[i + n - x] && chk (i + 1)) in
    chk 0
  ;;

  let contains_char s c =
    try
      let _ = String.index s c in
      true
    with
    | Not_found -> false
  ;;

  let is_whitespace = function
    | ' ' | '\t' | '\r' | '\n' -> true
    | _ -> false
  ;;

  let strip str =
    let p = ref 0 in
    let l = String.length str in
    while !p < l && is_whitespace (String.unsafe_get str !p) do
      incr p
    done;
    let p = !p in
    let l = ref (l - 1) in
    while !l >= p && is_whitespace (String.unsafe_get str !l) do
      decr l
    done;
    String.sub str p (!l - p + 1)
  ;;

  let remove_prefix ~prefix s =
    if starts_with ~prefix s
    then (
      let x = String.length prefix in
      let n = String.length s in
      String.sub s x (n - x))
    else s
  ;;

  let cut_at_aux fn s sep =
    try
      let i = fn s sep in
      let name = String.sub s 0 i in
      let version = String.sub s (i + 1) (String.length s - i - 1) in
      Some (name, version)
    with
    | Invalid_argument _ | Not_found -> None
  ;;

  let cut_at = cut_at_aux String.index
  let rcut_at = cut_at_aux String.rindex

  let split s c =
    let len = String.length s in
    let rec loop acc i =
      if i >= len
      then List.rev acc
      else if String.unsafe_get s i = c
      then loop acc (i + 1)
      else (
        let j = ref (i + 1) in
        while !j < len && String.unsafe_get s !j <> c do
          incr j
        done;
        let stop = !j in
        loop (String.sub s i (stop - i) :: acc) stop)
    in
    loop [] 0
  ;;

  let compare_case s1 s2 =
    let l1 = String.length s1
    and l2 = String.length s2 in
    let len = min l1 l2 in
    let rec aux i =
      if i < len
      then (
        let c1 = s1.[i]
        and c2 = s2.[i] in
        match Char.compare (Char.lowercase_ascii c1) (Char.lowercase_ascii c2) with
        | 0 ->
          (match Char.compare c1 c2 with
           | 0 -> aux (i + 1)
           | c -> c)
        | c -> c)
      else if l1 < l2
      then -1
      else if l1 > l2
      then 1
      else 0
    in
    aux 0
  ;;
end

module Exn = struct
  let fatal e =
    match e with
    | Sys.Break ->
      prerr_newline ();
      raise e
    | Assert_failure _ | Match_failure _ -> raise e
    | _ -> ()
  ;;
end

module Op = struct
  let ( @@ ) f x = f x
  let ( |> ) x f = f x
  let ( @* ) g f x = g (f x)
  let ( @> ) f g x = g (f x)
end

module List = OpamList
module String = OpamString
