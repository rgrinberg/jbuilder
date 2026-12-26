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
open OpamParserTypes.FullPos
open OpamTypes
open OpamTypesBase
open OpamStd.Op
module OpamPrinter = OpamPrinter.FullPos

module Pp = struct
  include OpamPp
  module V = OpamFormat.V
  module I = OpamFormat.I

  let warn ?pos:_ ?exn:_ fmt = Printf.ifprintf () fmt
end

open Pp.Op

module Descr = struct
  type t = string * string

  let synopsis = fst
  let body = snd

  let full (x, y) =
    match y with
    | "" -> x ^ "\n"
    | y -> String.concat "" [ x; "\n\n"; y; "\n" ]
  ;;

  let create str =
    let head, tail =
      match OpamStd.String.cut_at str '\n' with
      | None -> str, ""
      | Some (h, t) -> h, t
    in
    OpamStd.String.strip head, OpamStd.String.strip tail
  ;;

  let make ~synopsis ~body = synopsis, body
end

module URL = struct
  let internal = "url-file"

  type t =
    { url : url
    ; mirrors : url list
    ; checksum : OpamHash.t list
    ; errors : (string * Pp.bad_format) list
    ; subpath : subpath option
    }

  let create ?(mirrors = []) ?(checksum = []) ?subpath url =
    { url; mirrors; checksum; errors = []; subpath }
  ;;

  let make ~mirrors ~checksum ~subpath url =
    { url; mirrors; checksum; errors = []; subpath }
  ;;

  let empty =
    { url = OpamUrl.empty; mirrors = []; checksum = []; errors = []; subpath = None }
  ;;

  let url t = t.url
  let mirrors t = t.mirrors
  let checksum t = t.checksum
  let subpath t = t.subpath
  let with_url url t = { t with url }
  let with_mirrors mirrors t = { t with mirrors }
  let with_checksum checksum t = { t with checksum }
  let with_subpath subpath t = { t with subpath = Some subpath }
  let with_subpath_opt subpath t = { t with subpath }

  let fields =
    let with_url url t =
      if t.url <> OpamUrl.empty then Pp.bad_format "Too many URLS" else with_url url t
    in
    [ "src", Pp.ppacc with_url url Pp.V.url
    ; "archive", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `http)
    ; "http", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `http)
    ; "git", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `git)
    ; "darcs", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `darcs)
    ; "hg", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `hg)
    ; "local", Pp.ppacc_opt with_url OpamStd.Option.none (Pp.V.url_with_backend `rsync)
    ; ( "checksum"
      , Pp.ppacc
          with_checksum
          checksum
          (Pp.V.map_list
             ~depth:1
             (Pp.V.string -| Pp.of_module "checksum" (module OpamHash))) )
    ; "mirrors", Pp.ppacc with_mirrors mirrors (Pp.V.map_list ~depth:1 Pp.V.url)
    ; ( "subpath"
      , Pp.ppacc_opt
          with_subpath
          subpath
          (Pp.V.string -| Pp.of_module "subpath" (module OpamFilename.SubPath)) )
    ]
  ;;

  let pp_contents =
    let name = internal in
    Pp.I.fields ~name ~empty fields
    -| Pp.I.on_errors ~name (fun t e -> { t with errors = e :: t.errors })
    -| Pp.pp
         ~name
         (fun ~pos t ->
            if t.url = OpamUrl.empty then OpamPp.bad_format ~pos "missing URL" else t)
         (fun x -> x)
  ;;
end

module OPAM = struct
  let format_version = OpamVersion.of_string "2.0"

  type t =
    { opam_version : opam_version
    ; (* Package ident *)
      name : OpamPackage.Name.t option
    ; version : OpamPackage.Version.t option
    ; (* Relationships; solver and availability info *)
      depends : filtered_formula
    ; depopts : filtered_formula
    ; conflicts : filtered_formula
    ; conflict_class : name list
    ; available : filter
    ; flags : package_flag list
    ; env : env_update list
    ; (* Build instructions *)
      build : command list
    ; run_test : command list
    ; install : command list
    ; remove : command list
    ; (* Auxiliary data affecting the build *)
      substs : basename list
    ; patches : (basename * filter option) list
    ; build_env : env_update list
    ; features : (OpamVariable.t * filtered_formula * string) list
    ; extra_sources : (basename * URL.t) list
    ; (* User-facing data used by opam *)
      messages : (string * filter option) list
    ; post_messages : (string * filter option) list
    ; depexts : (OpamSysPkg.Set.t * filter) list
    ; libraries : (string * filter option) list
    ; syntax : (string * filter option) list
    ; dev_repo : url option
    ; pin_depends : (package * url) list
    ; (* Package database details *)
      maintainer : string list
    ; author : string list
    ; license : string list
    ; tags : string list
    ; homepage : string list
    ; doc : string list
    ; bug_reports : string list
    ; (* Extension fields (x-foo: "bar") *)
      extensions : value OpamStd.String.Map.t
    ; (* Extra sections *)
      url : URL.t option
    ; descr : Descr.t option
    ; (* Names and hashes of the files below files/ *)
      extra_files : (OpamFilename.Base.t * OpamHash.t) list option
    ; (* Origin *)
      locked : string option
    ; (* Stores any file errors for printing them later *)
      format_errors : (string * Pp.bad_format) list
    ; (* Deprecated, for compat and proper linting *)
      ocaml_version : (OpamFormula.relop * string) OpamFormula.formula option
    ; os : (bool * string) generic_formula
    ; deprecated_build_test : command list
    ; deprecated_build_doc : command list
    }

  let empty =
    { opam_version = format_version
    ; name = None
    ; version = None
    ; depends = OpamFormula.Empty
    ; depopts = OpamFormula.Empty
    ; conflicts = OpamFormula.Empty
    ; available = FBool true
    ; flags = []
    ; conflict_class = []
    ; env = []
    ; build = []
    ; run_test = []
    ; install = []
    ; remove = []
    ; substs = []
    ; patches = []
    ; build_env = []
    ; features = []
    ; extra_sources = []
    ; messages = []
    ; post_messages = []
    ; depexts = []
    ; libraries = []
    ; syntax = []
    ; dev_repo = None
    ; pin_depends = []
    ; maintainer = []
    ; author = []
    ; license = []
    ; tags = []
    ; homepage = []
    ; doc = []
    ; bug_reports = []
    ; extensions = OpamStd.String.Map.empty
    ; url = None
    ; descr = None
    ; extra_files = None
    ; locked = None
    ; format_errors = []
    ; ocaml_version = None
    ; os = Empty
    ; deprecated_build_test = []
    ; deprecated_build_doc = []
    }
  ;;

  let create nv =
    let name = Some nv.OpamPackage.name in
    let version = Some nv.OpamPackage.version in
    { empty with name; version }
  ;;

  let check name = function
    | None -> Pp.bad_format "Field '%s:' is required" name
    | Some n -> n
  ;;

  let ext_field_prefix = "x-"
  let is_ext_field = OpamStd.String.starts_with ~prefix:ext_field_prefix

  (* Getters *)

  let opam_version t = t.opam_version
  let name (t : t) = check "name" t.name
  let name_opt (t : t) = t.name
  let version (t : t) = check "version" t.version
  let version_opt (t : t) = t.version
  let package t = OpamPackage.create (name t) (version t)
  let depends t = t.depends
  let depopts t = t.depopts
  let conflicts t = t.conflicts
  let conflict_class t = t.conflict_class
  let available t = t.available
  let flags t = t.flags
  let has_flag f t = List.mem f t.flags

  let env (t : t) =
    List.map
      (fun env ->
         match t.name, env with
         | Some name, (var, op, value, None) ->
           var, op, value, Some ("Updated by package " ^ OpamPackage.Name.to_string name)
         | _, b -> b)
      t.env
  ;;

  let build t = t.build
  let run_test t = t.deprecated_build_test @ t.run_test
  let deprecated_build_doc t = t.deprecated_build_doc
  let install t = t.install
  let remove t = t.remove
  let substs t = t.substs
  let patches t = t.patches
  let build_env t = t.build_env
  let features t = t.features
  let extra_sources t = t.extra_sources
  let messages t = t.messages
  let post_messages t = t.post_messages
  let depexts t = t.depexts
  let libraries t = t.libraries
  let syntax t = t.syntax
  let dev_repo t = t.dev_repo
  let pin_depends t = t.pin_depends
  let maintainer t = t.maintainer
  let author t = t.author
  let license t = t.license
  let tags t = t.tags
  let homepage t = t.homepage
  let doc t = t.doc
  let bug_reports t = t.bug_reports
  let extensions t = t.extensions
  let url t = t.url
  let synopsis t = OpamStd.Option.map Descr.synopsis t.descr

  let descr_body t =
    match t.descr with
    | None | Some (_, "") -> None
    | Some (_, text) -> Some text
  ;;

  let get_url t =
    match url t with
    | Some u -> Some (URL.url u)
    | None -> None
  ;;

  let format_errors t = t.format_errors
  let extra_files t = t.extra_files
  let locked t = t.locked

  (* Setters *)

  let with_opam_version opam_version t = { t with opam_version }
  let with_name name (t : t) = { t with name = Some name }
  let with_version version (t : t) = { t with version = Some version }
  let with_depends depends t = { t with depends }
  let with_depopts depopts t = { t with depopts }
  let with_conflicts conflicts t = { t with conflicts }
  let with_conflict_class conflict_class t = { t with conflict_class }
  let with_available available t = { t with available }

  let add_flags flags t =
    { t with flags = OpamStd.List.sort_nodup compare (flags @ t.flags) }
  ;;

  let with_env env t = { t with env }
  let with_build build t = { t with build }
  let with_run_test run_test t = { t with run_test }

  let with_deprecated_build_test deprecated_build_test t =
    { t with deprecated_build_test }
  ;;

  let with_deprecated_build_doc deprecated_build_doc t = { t with deprecated_build_doc }
  let with_install install t = { t with install }
  let with_remove remove t = { t with remove }
  let with_substs substs t = { t with substs }
  let with_patches patches t = { t with patches }
  let with_build_env build_env t = { t with build_env }
  let with_features features t = { t with features }
  let with_extra_sources extra_sources t = { t with extra_sources }
  let with_messages messages t = { t with messages }
  let with_post_messages post_messages t = { t with post_messages }
  let with_depexts depexts t = { t with depexts }
  let with_libraries libraries t = { t with libraries }
  let with_syntax syntax t = { t with syntax }
  let with_dev_repo dev_repo t = { t with dev_repo = Some dev_repo }
  let with_pin_depends pin_depends t = { t with pin_depends }
  let with_maintainer maintainer t = { t with maintainer }
  let with_author author t = { t with author }
  let with_license license t = { t with license }
  let with_tags tags t = { t with tags }
  let with_homepage homepage t = { t with homepage }
  let with_doc doc t = { t with doc }
  let with_bug_reports bug_reports t = { t with bug_reports }

  let with_extensions extensions t =
    if not (OpamStd.String.Map.for_all (fun k _ -> is_ext_field k) extensions)
    then invalid_arg "OpamFile.OPAM.with_extensions";
    { t with extensions }
  ;;

  let add_extension t fld syn =
    if not (is_ext_field fld) then invalid_arg "OpamFile.OPAM.add_extension";
    { t with extensions = OpamStd.String.Map.add fld syn t.extensions }
  ;;

  let remove_extension t fld =
    if not (is_ext_field fld) then invalid_arg "OpamFile.OPAM.remove_extension";
    { t with extensions = OpamStd.String.Map.remove fld t.extensions }
  ;;

  let with_url url t =
    let format_errors = List.map (fun (name, bf) -> "url." ^ name, bf) url.URL.errors in
    { t with url = Some url; format_errors = format_errors @ t.format_errors }
  ;;

  let with_descr descr t = { t with descr = Some descr }

  let with_synopsis synopsis t =
    { t with descr = Some (synopsis, OpamStd.Option.default "" (descr_body t)) }
  ;;

  let with_descr_body text t =
    { t with descr = Some (OpamStd.Option.default "" (synopsis t), text) }
  ;;

  let with_extra_files extra_files t = { t with extra_files = Some extra_files }
  let with_format_errors format_errors t = { t with format_errors }
  let with_ocaml_version ocaml_version t = { t with ocaml_version = Some ocaml_version }
  let with_os os t = { t with os }

  let pp_minimal_opam_version min_version =
    let opam_version_var = OpamVariable.of_string "opam-version" in
    let add_avail_constr t =
      if OpamVersion.compare t.opam_version min_version >= 0
      then t
      else (
        let available =
          let opam_restricted =
            OpamFilter.fold_down_left
              (fun acc filter ->
                 acc
                 ||
                 match filter with
                 | FOp (FIdent ([], var, None), (`Eq | `Geq), FString version)
                 | FOp (FString version, (`Eq | `Leq), FIdent ([], var, None)) ->
                   var = opam_version_var
                   && OpamVersion.(compare (of_string version) min_version) >= 0
                 | _ -> false)
              false
              t.available
          in
          if opam_restricted
          then t.available
          else (
            let opam_restriction =
              FOp
                ( FIdent ([], opam_version_var, None)
                , `Geq
                , FString (OpamVersion.to_string min_version) )
            in
            match t.available with
            | FBool true -> opam_restriction
            | available -> FAnd (available, opam_restriction))
        in
        { t with available })
    in
    let parse ~pos:_ t = add_avail_constr t in
    let print t =
      let available =
        OpamFilter.map_up
          (function
            | FOp (FIdent ([], var, None), (`Eq | `Geq), FString version)
            | FOp (FString version, (`Eq | `Leq), FIdent ([], var, None))
              when var = opam_version_var
                   && OpamVersion.compare (OpamVersion.of_string version) t.opam_version
                      <= 0 -> FBool true
            | FAnd (FBool true, f) | FAnd (f, FBool true) -> f
            | FOr (FBool true, _) | FOr (_, FBool true) -> FBool true
            | f -> f)
          t.available
      in
      add_avail_constr { t with available }
    in
    Pp.pp parse print
  ;;

  let flag_of_tag tag =
    let prefix = "flags:" in
    if OpamStd.String.starts_with ~prefix tag
    then Some (pkg_flag_of_string (OpamStd.String.remove_prefix ~prefix tag))
    else None
  ;;

  let v_1_2 = OpamVersion.of_string "1.2"
  let v_1_3 = OpamVersion.of_string "1.3"
  let v_2_1 = OpamVersion.of_string "2.1"

  let rec is_flat_disj = function
    | OpamFormula.Empty | OpamFormula.Atom _ -> true
    | OpamFormula.Or (a, b) -> is_flat_disj a && is_flat_disj b
    | _ -> false
  ;;

  let rec is_right_disj = function
    | OpamFormula.Empty | OpamFormula.Atom _ -> true
    | OpamFormula.Or (OpamFormula.Atom _, b) -> is_right_disj b
    | _ -> false
  ;;

  let cleanup_depopts opam_version ~pos depopts =
    if
      (opam_version != format_version && OpamVersion.compare opam_version v_1_2 < 0)
      || is_right_disj depopts
    then depopts
    else (
      let rec aux acc disjunction =
        List.fold_left
          (fun acc -> function
             | OpamFormula.Atom _ as atom -> atom :: acc
             | f ->
               Pp.warn
                 ~pos
                 "Optional dependencies must be a disjunction. Treated as such.";
               aux
                 acc
                 (OpamFormula.fold_left (fun acc a -> OpamFormula.Atom a :: acc) [] f))
          acc
          disjunction
      in
      OpamFormula.ors_to_list depopts |> aux [] |> List.rev |> OpamFormula.ors)
  ;;

  let cleanup_conflicts opam_version ~pos conflicts =
    if is_flat_disj conflicts
    then conflicts
    else (
      let force_disjunction f =
        OpamFormula.map_formula
          (function
            | And (a, b) -> Or (a, b)
            | f -> f)
          f
      in
      if opam_version == format_version || OpamVersion.compare opam_version v_1_3 >= 0
      then
        Pp.warn
          ~pos
          "Conflicts must be a disjunction, '&' is not supported (treated as '|').";
      force_disjunction conflicts)
  ;;

  let cleanup_flags _opam_version ~pos:_ flags =
    List.filter
      (function
        | Pkgflag_Unknown _ -> false
        | _ -> true)
      flags
  ;;

  let cleanup_tags opam_version ~pos tags =
    let flags = OpamStd.List.filter_map flag_of_tag tags in
    ignore (cleanup_flags opam_version ~pos flags);
    tags
  ;;

  let cleanup_dev_repo opam_version ~pos:_ dev_repo =
    if opam_version == format_version || OpamVersion.compare opam_version v_1_3 >= 0
    then dev_repo
    else OpamUrl.parse ~handle_suffix:true (OpamUrl.to_string dev_repo)
  ;;

  let pp_basename = Pp.V.string -| Pp.of_module "file" (module OpamFilename.Base)

  let fields =
    let with_cleanup cleanup (ppacc : ?cleanup:(pos:_ -> _) -> _) set get pp =
      let cleanup ~pos acc x = cleanup acc.opam_version ~pos x in
      ppacc set get ~cleanup pp
    in
    [ ( "opam-version"
      , Pp.ppacc
          with_opam_version
          opam_version
          (Pp.V.string -| Pp.of_module "opam-version" (module OpamVersion)) )
    ; "name", Pp.ppacc_opt with_name name_opt Pp.V.pkgname
    ; ( "version"
      , Pp.ppacc_opt
          with_version
          version_opt
          (Pp.V.string_tr -| Pp.of_module "version" (module OpamPackage.Version)) )
    ; "synopsis", Pp.ppacc_opt with_synopsis synopsis Pp.V.string_tr
    ; "description", Pp.ppacc_opt with_descr_body descr_body Pp.V.string_tr
    ; ( "maintainer"
      , Pp.ppacc with_maintainer maintainer (Pp.V.map_list ~depth:1 Pp.V.string) )
    ; "authors", Pp.ppacc with_author author (Pp.V.map_list ~depth:1 Pp.V.string)
    ; ( "author"
      , Pp.ppacc
          (fun a t ->
             if t.author = []
             then with_author a t
             else Pp.bad_format "multiple \"authors:\" fields" author)
          (fun _ -> [])
          (Pp.V.map_list ~depth:1 Pp.V.string) )
    ; "license", Pp.ppacc with_license license (Pp.V.map_list ~depth:1 Pp.V.string)
    ; ( "tags"
      , with_cleanup
          cleanup_tags
          Pp.ppacc
          with_tags
          tags
          (Pp.V.map_list ~depth:1 Pp.V.string) )
    ; "homepage", Pp.ppacc with_homepage homepage (Pp.V.map_list ~depth:1 Pp.V.string)
    ; "doc", Pp.ppacc with_doc doc (Pp.V.map_list ~depth:1 Pp.V.string)
    ; ( "bug-reports"
      , Pp.ppacc with_bug_reports bug_reports (Pp.V.map_list ~depth:1 Pp.V.string) )
    ; ( "depends"
      , Pp.ppacc
          with_depends
          depends
          (Pp.V.package_formula `Conj Pp.V.(filtered_constraints ext_version)) )
    ; ( "depopts"
      , with_cleanup
          cleanup_depopts
          Pp.ppacc
          with_depopts
          depopts
          (Pp.V.package_formula `Disj Pp.V.(filtered_constraints ext_version)) )
    ; ( "conflicts"
      , with_cleanup
          cleanup_conflicts
          Pp.ppacc
          with_conflicts
          conflicts
          (Pp.V.package_formula `Disj Pp.V.(filtered_constraints ext_version)) )
    ; ( "conflict-class"
      , Pp.ppacc with_conflict_class conflict_class (Pp.V.map_list ~depth:1 Pp.V.pkgname)
      )
    ; ( "available"
      , Pp.ppacc with_available available (Pp.V.list_depth 1 -| Pp.V.list -| Pp.V.filter)
      )
    ; ( "flags"
      , with_cleanup
          cleanup_flags
          Pp.ppacc
          add_flags
          flags
          (Pp.V.map_list ~depth:1
           @@ (Pp.V.ident
               -| Pp.of_pair "package-flag" (pkg_flag_of_string, string_of_pkg_flag))) )
    ; "setenv", Pp.ppacc with_env env (Pp.V.map_list ~depth:2 Pp.V.env_binding)
    ; "build", Pp.ppacc with_build build (Pp.V.map_list ~depth:2 Pp.V.command)
    ; "run-test", Pp.ppacc with_run_test run_test (Pp.V.map_list ~depth:2 Pp.V.command)
    ; "install", Pp.ppacc with_install install (Pp.V.map_list ~depth:2 Pp.V.command)
    ; "remove", Pp.ppacc with_remove remove (Pp.V.map_list ~depth:2 Pp.V.command)
    ; "substs", Pp.ppacc with_substs substs (Pp.V.map_list ~depth:1 pp_basename)
    ; ( "patches"
      , Pp.ppacc
          with_patches
          patches
          (Pp.V.map_list ~depth:1 @@ Pp.V.map_option pp_basename (Pp.opt Pp.V.filter)) )
    ; ( "build-env"
      , Pp.ppacc with_build_env build_env (Pp.V.map_list ~depth:2 Pp.V.env_binding) )
    ; ( "features"
      , Pp.ppacc
          with_features
          features
          (Pp.V.map_list ~depth:1
           @@ Pp.V.map_options_2
                (Pp.V.ident -| Pp.of_module "variable" (module OpamVariable))
                (Pp.V.package_formula_items `Conj Pp.V.(filtered_constraints ext_version))
                (Pp.singleton -| Pp.V.string)) )
    ; ( "messages"
      , Pp.ppacc
          with_messages
          messages
          (Pp.V.map_list ~depth:1 @@ Pp.V.map_option Pp.V.string_tr (Pp.opt Pp.V.filter))
      )
    ; ( "post-messages"
      , Pp.ppacc
          with_post_messages
          post_messages
          (Pp.V.map_list ~depth:1 @@ Pp.V.map_option Pp.V.string_tr (Pp.opt Pp.V.filter))
      )
    ; ( "depexts"
      , Pp.ppacc
          with_depexts
          depexts
          (let map_syspkg =
             Pp.V.map_list (Pp.V.string -| Pp.of_module "sys-package" (module OpamSysPkg))
             -| Pp.pp (fun ~pos:_ -> OpamSysPkg.Set.of_list) OpamSysPkg.Set.elements
           in
           Pp.fallback
             (Pp.V.map_list ~depth:2 @@ Pp.V.map_option map_syspkg Pp.V.filter)
             (Pp.V.map_list
                ~depth:3
                (let rec filter_of_taglist = function
                   | [] -> FBool true
                   | [ v ] -> FString v
                   | v :: r -> FAnd (FString v, filter_of_taglist r)
                 in
                 Pp.V.map_pair
                   (Pp.V.map_list Pp.V.string
                    -| Pp.of_pair "tag-list" (filter_of_taglist, fun _ -> assert false))
                   map_syspkg
                 -| Pp.pp (fun ~pos:_ (a, b) -> b, a) (fun (b, a) -> a, b)))) )
    ; ( "libraries"
      , Pp.ppacc
          with_libraries
          libraries
          (Pp.V.map_list ~depth:1 @@ Pp.V.map_option Pp.V.string (Pp.opt Pp.V.filter)) )
    ; ( "syntax"
      , Pp.ppacc
          with_syntax
          syntax
          (Pp.V.map_list ~depth:1 @@ Pp.V.map_option Pp.V.string (Pp.opt Pp.V.filter)) )
    ; ( "dev-repo"
      , with_cleanup
          cleanup_dev_repo
          Pp.ppacc_opt
          with_dev_repo
          dev_repo
          (Pp.V.string
           -| Pp.of_pair
                "vc-url"
                OpamUrl.(
                  parse ?backend:None ~handle_suffix:false ~from_file:true, to_string)) )
    ; ( "pin-depends"
      , Pp.ppacc
          with_pin_depends
          pin_depends
          (OpamFormat.V.map_list
             ~depth:2
             (OpamFormat.V.map_pair
                (OpamFormat.V.string
                 -| OpamPp.of_module "versioned package" (module OpamPackage))
                (OpamFormat.V.string -| OpamPp.of_module "URL" (module OpamUrl)))) )
    ; ( "extra-files"
      , Pp.ppacc_opt
          with_extra_files
          extra_files
          (Pp.V.map_list ~depth:2
           @@ Pp.V.map_pair
                pp_basename
                (Pp.V.string -| Pp.of_module "checksum" (module OpamHash))) )
    ; (* deprecated fields, here for compat *)
      "configure-style", Pp.ppacc_ignore
    ; ( "ocaml-version"
      , Pp.ppacc_opt
          with_ocaml_version
          OpamStd.Option.none
          (Pp.V.list_depth 1 -| Pp.V.list -| Pp.V.constraints Pp.V.compiler_version) )
    ; "os", Pp.ppacc_opt with_os OpamStd.Option.none Pp.V.os_constraint
    ; ( "descr"
      , Pp.ppacc_opt
          with_descr
          OpamStd.Option.none
          (Pp.V.string_tr -| Pp.of_pair "descr" Descr.(create, full)) )
    ; ( "extra-sources"
      , Pp.ppacc_opt
          with_extra_sources
          OpamStd.Option.none
          (Pp.V.map_list ~depth:2
           @@ (Pp.V.map_pair
                 (Pp.V.map_option Pp.V.url (Pp.opt @@ (Pp.singleton -| pp_basename)))
                 (Pp.V.string -| Pp.of_module "checksum" (module OpamHash))
               -| Pp.pp
                    (fun ~pos:_ ((u, b), md5) ->
                       ( OpamStd.Option.default
                           (OpamFilename.Base.of_string (OpamUrl.basename u))
                           b
                       , URL.create ~checksum:[ md5 ] u ))
                    (fun (f, urlf) -> URL.((url urlf, Some f), List.hd (checksum urlf))))
          ) )
    ; ( "build-test"
      , Pp.ppacc_opt
          with_deprecated_build_test
          OpamStd.Option.none
          (Pp.V.map_list ~depth:2 Pp.V.command) )
    ; ( "build-doc"
      , Pp.ppacc_opt
          with_deprecated_build_doc
          (fun x -> Some (deprecated_build_doc x))
          (Pp.V.map_list ~depth:2 Pp.V.command) )
    ]
  ;;

  let sections =
    [ "url", Pp.ppacc_opt with_url url (Pp.I.anonymous_section URL.pp_contents)
    ; ( "extra-source"
      , Pp.ppacc
          with_extra_sources
          extra_sources
          (Pp.map_list
             (Pp.map_pair
                (Pp.pp
                   (fun ~pos -> function
                      | Some o -> OpamFilename.Base.of_string o
                      | None -> Pp.bad_format ~pos "missing extra-source name")
                   (fun b -> Some (OpamFilename.Base.to_string b)))
                URL.pp_contents)) )
    ]
  ;;

  let flags_of_tags ~init tags =
    List.fold_left
      (fun flags tag ->
         match flag_of_tag tag with
         | Some flag -> flag :: flags
         | None -> flags)
      init
      tags
  ;;

  let handle_flags_in_tags =
    let parse ~pos:_ t =
      let flags = flags_of_tags ~init:t.flags t.tags in
      if flags == t.flags then t else { t with flags }
    in
    let print t =
      let flags, tags =
        List.fold_left
          (fun (flags, tags) tag ->
             match flag_of_tag tag with
             | Some flag ->
               if List.mem flag flags
               then List.filter (( <> ) flag) flags, tag :: tags
               else flags, tags
             | None -> flags, tag :: tags)
          (t.flags, [])
          (List.rev t.tags)
      in
      { t with flags; tags }
    in
    Pp.pp parse print
  ;;

  let handle_deprecated_available =
    let add_available available filter =
      match available with
      | FBool true -> filter
      | f -> FAnd (filter, f)
    in
    let parse ~pos:_ t =
      let available = t.available in
      let available =
        match t.ocaml_version with
        | None -> available
        | Some ocaml_version ->
          let var = OpamVariable.of_string "ocaml-version" in
          let mk_atom (op, v) = FOp (FIdent ([], var, None), op, FString v) in
          let filter = OpamFilter.of_formula mk_atom ocaml_version in
          add_available available filter
      in
      let available =
        match t.os with
        | Empty -> available
        | os ->
          let var = OpamVariable.of_string "os" in
          let mk_atom (eq, name) =
            FOp (FIdent ([], var, None), (if eq then `Eq else `Neq), FString name)
          in
          let filter = OpamFilter.of_formula mk_atom os in
          add_available available filter
      in
      { t with available }
    in
    Pp.pp parse (fun x -> x)
  ;;

  let handle_subpath_2_0 =
    let subpath_xfield = "x-subpath" in
    let pp_constraint = pp_minimal_opam_version v_2_1 in
    let parse ~pos t =
      if
        t.opam_version != format_version
        && OpamVersion.compare t.opam_version format_version > 0
      then t
      else (
        match OpamStd.String.Map.find_opt subpath_xfield t.extensions with
        | Some { pelem = String subpath; _ } ->
          let url =
            match t.url with
            | Some u -> Some (URL.with_subpath (OpamFilename.SubPath.of_string subpath) u)
            | None -> None
          in
          { t with url } |> Pp.parse ~pos pp_constraint
        | Some { pos; _ } -> Pp.bad_format ~pos "Field %s must be a string" subpath_xfield
        | None -> t)
    in
    let print t =
      match t.url with
      | Some ({ URL.subpath = Some sb; _ } as url) ->
        if
          t.opam_version != format_version
          && OpamVersion.compare t.opam_version format_version > 0
        then t
        else
          add_extension
            t
            subpath_xfield
            (nullify_pos @@ String (OpamFilename.SubPath.to_string sb))
          |> with_url (URL.with_subpath_opt None url)
          |> Pp.print pp_constraint
      | _ -> t
    in
    Pp.pp parse print
  ;;

  let handle_locked =
    let locked_xfield = "x-locked" in
    let pp_constraint = pp_minimal_opam_version v_2_1 in
    let parse ~pos t =
      if
        t.opam_version != format_version
        && OpamVersion.compare t.opam_version format_version > 0
      then t
      else (
        match OpamStd.String.Map.find_opt locked_xfield t.extensions with
        | Some { pelem = String locked; _ } ->
          { t with locked = Some locked } |> Pp.parse ~pos pp_constraint
        | Some { pos; _ } -> Pp.bad_format ~pos "Field %s must be a bool" locked_xfield
        | None -> if t.locked = None then t else { t with locked = None })
    in
    let print t =
      if
        t.opam_version != format_version
        && OpamVersion.compare t.opam_version format_version > 0
      then t
      else (
        match t.locked with
        | None | Some "" -> remove_extension t locked_xfield
        | Some locked ->
          add_extension t locked_xfield (nullify_pos @@ String locked)
          |> Pp.print pp_constraint)
    in
    Pp.pp parse print
  ;;

  let check_url_subpath_ok t =
    (t.opam_version != format_version
     && OpamVersion.compare t.opam_version format_version > 0)
    ||
    match t.url with
    | None -> true
    | Some u -> URL.subpath u = None
  ;;

  let url_subpath_errmsg =
    "The url.subpath field is not allowed in files with `opam-version` <= 2.0"
  ;;

  let post_parse ~filename t =
    let t =
      if t.ocaml_version = None && t.os = Empty
      then t
      else Pp.parse ~pos:pos_null handle_deprecated_available t
    in
    if not (check_url_subpath_ok t)
    then Pp.bad_format ~pos:(pos_file (OpamFilename.raw filename)) "%s" url_subpath_errmsg;
    if OpamStd.String.Map.is_empty t.extensions
    then t
    else if
      t.opam_version != format_version
      && OpamVersion.compare t.opam_version format_version > 0
    then t
    else (
      let t =
        match OpamStd.String.Map.find_opt "x-subpath" t.extensions with
        | None -> t
        | Some _ ->
          Pp.parse ~pos:(pos_file (OpamFilename.raw filename)) handle_subpath_2_0 t
      in
      match OpamStd.String.Map.find_opt "x-locked" t.extensions with
      | None -> t
      | Some _ -> Pp.parse ~pos:(pos_file (OpamFilename.raw filename)) handle_locked t)
  ;;

  let pp_raw_fields =
    Pp.I.check_opam_version ~format_version ()
    -| Pp.I.opam_version ~format_version ()
    -| Pp.I.partition_fields ~section:true (is_ext_field @> not)
    -| Pp.map_pair
         (Pp.I.fields ~name:"opam-file" ~empty ~sections fields
          -| Pp.I.on_errors (fun t e -> { t with format_errors = e :: t.format_errors })
          -| handle_flags_in_tags
          -| handle_deprecated_available)
         (Pp.I.items -| OpamStd.String.Map.(Pp.pp (fun ~pos:_ -> of_list) bindings))
    -| Pp.pp
         (fun ~pos:_ (t, extensions) -> with_extensions extensions t)
         (fun t -> t, extensions t)
    -| Pp.check check_url_subpath_ok ~errmsg:url_subpath_errmsg
    -| handle_subpath_2_0
    -| handle_locked
  ;;

  let write_to_string t =
    OpamPrinter.opamfile { file_name = ""; file_contents = Pp.print pp_raw_fields t }
  ;;

  let equal o1 o2 = o1 = o2
end
