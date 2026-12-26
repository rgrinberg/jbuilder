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

open Dune_lang.Opam_core

(** Definitions of many types used throughout *)

(** {2 Filenames} *)

type basename = OpamFilename.Base.t
type dirname = OpamFilename.Dir.t
type filename = OpamFilename.t
type subpath = OpamFilename.SubPath.t

(** {2 Packages} *)

type package = OpamPackage.t = private
  { name : OpamPackage.Name.t
  ; version : OpamPackage.Version.t
  }

type package_set = OpamPackage.Set.t
type 'a package_map = 'a OpamPackage.Map.t
type name = OpamPackage.Name.t
type name_set = OpamPackage.Name.Set.t
type 'a name_map = 'a OpamPackage.Name.Map.t
type version = OpamPackage.Version.t
type version_set = OpamPackage.Version.Set.t
type opam_version = OpamVersion.t

(** {2 Variables} *)

type variable = OpamVariable.t
type full_variable = OpamVariable.Full.t

type variable_contents = OpamVariable.variable_contents =
  | B of bool
  | S of string
  | L of string list

type package_flag =
  | Pkgflag_LightUninstall
  | Pkgflag_Verbose
  | Pkgflag_Plugin
  | Pkgflag_Compiler
  | Pkgflag_Conf
  | Pkgflag_AvoidVersion
  | Pkgflag_Deprecated
  | Pkgflag_Unknown of string

(** {2 Formulas} *)

type 'a generic_formula = 'a OpamFormula.formula =
  | Empty
  | Atom of 'a
  | Block of 'a generic_formula
  | And of 'a generic_formula * 'a generic_formula
  | Or of 'a generic_formula * 'a generic_formula

type atom = OpamFormula.atom
type formula = OpamFormula.t
type 'a conjunction = 'a OpamFormula.conjunction
type 'a disjunction = 'a OpamFormula.disjunction
type url = OpamUrl.t

(** {2 Variable-based filters} *)

type relop = OpamParserTypes.FullPos.relop_kind

type filter =
  | FBool of bool
  | FString of string
  | FIdent of (name option list * variable * (string * string) option)
  | FOp of filter * relop * filter
  | FAnd of filter * filter
  | FOr of filter * filter
  | FNot of filter
  | FDefined of filter
  | FUndef of filter

type 'a filter_or_constraint =
  | Filter of filter
  | Constraint of (relop * 'a)

type condition = filter filter_or_constraint generic_formula
type filtered_formula = (name * condition) OpamFormula.formula

(** {2 Generic command-line definitions with filters} *)

type simple_arg =
  | CString of string
  | CIdent of string

type arg = simple_arg * filter option
type command = arg list * filter option

(** {2 Misc} *)

type env_update =
  string * OpamParserTypes.FullPos.env_update_op_kind * string * string option

type sys_package = OpamSysPkg.t
