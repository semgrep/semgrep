(*
   Copyright (c) 2024 Semgrep Inc.

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public License
   version 2.1 as published by the Free Software Foundation.

   This library is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the file
   LICENSE for more details.
*)
type formula_matches = Range_with_metavars.t list * Matching_explanation.t list

module type KEY = Stdlib.Hashtbl.HashedType
(** A formula cache is indexed by a key that identifies a formula. *)

(** A formula cache indexed by [key]. *)
module type S = sig
  type key

  type t
  (** The type of a specialized formula cache. *)

  val mk_specialized_formula_cache : key list -> t
  (**
     [mk_specialized_formula_cache keys] is a cache for the formulas whose keys
     are [keys], with one key for each use of a formula (so the same key may
     appear several times). Only the formulas that are used more than once are
     worth caching.

     These formula caches are only safe to use to share results between
     runs of rules on the same target!
  *)

  val cached_find_opt :
    t -> key -> get_matches:(unit -> formula_matches) -> formula_matches
  (**
     [cached_find_opt cache key ~get_matches] is [get_matches ()], which is
     cached for the other uses of [key], when the formula is shared by several
     rules.
  *)
end

(** A formula cache indexed by the keys of [K]. *)
module Make (K : KEY) : S with type key = K.t

(** {2 The OSS cache}

    The cache that is indexed by the formula itself. *)

type t
(** The type of a specialized formula cache. *)

val mk_specialized_formula_cache : Rule.taint_rule list -> t
(**
   These formula caches are only safe to use to share results between
   runs of rules on the same target!

   Right now they are only used by [Match_taint_spec.taint_config_of_rule].
*)

val cached_find_opt :
  t -> Rule.formula -> get_matches:(unit -> formula_matches) -> formula_matches
