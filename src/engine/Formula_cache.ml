(* Brandon Wu
 *
 * Copyright (C) 2023-present Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
module Log = Log_analyzing.Log
module R = Rule
module RM = Range_with_metavars
module ME = Matching_explanation

(* A "formula cache" permits the sharing of matches resulting from common
   formulas that occur as sources, sinks, sanitizers, or propagators.

   In particular, because of hardcoded propagators, we expect to see lots of
   sharing from Semgrep Pro Engine.

   The cache is indexed by a key that identifies a formula, see [KEY].
*)

type formula_matches = RM.t list * ME.t list

module type KEY = Stdlib.Hashtbl.HashedType

module type S = sig
  type key
  type t

  val mk_specialized_formula_cache : key list -> t

  val cached_find_opt :
    t -> key -> get_matches:(unit -> formula_matches) -> formula_matches
end

module Make (K : KEY) : S with type key = K.t = struct
  module Formula_tbl = Stdlib.Hashtbl.Make (K)

  type key = K.t
  type t = (formula_matches option * int) Formula_tbl.t

  (* This function is for creating a formula cache which only caches formula
     that it knows will be shared, at least once, among the formula in a bunch
     of taint rules.

     This is because it's obviously not useful to cache a formula's matches if
     that formula never comes up again. This cache stores an option, with keys
     that are only formula that are guaranteed to appear more than once in the
     collection.
  *)
  let mk_specialized_formula_cache (keys : key list) : t =
    let count_tbl = Formula_tbl.create 100 in
    keys
    |> List.iter (fun key ->
        match Formula_tbl.find_opt count_tbl key with
        | None -> Formula_tbl.add count_tbl key (None, 1)
        | Some (_, x) -> Formula_tbl.replace count_tbl key (None, 1 + x));
    (* We return the table with pairs of (None, count) itself.
       When we try to cache a find, we will first check whether decreasing this
       counter results in 0. Then, there are no more uses, and the result is no
       longer worth caching.
       This way we don't keep around entries when we don't need to.
    *)
    count_tbl

  let cached_find_opt formula_cache key ~get_matches =
    match Formula_tbl.find_opt formula_cache key with
    | None ->
        (* it should not actually be possible for a formula to
           not be in the formula table

           just don't cache it I guess
        *)
        Log.warn (fun m ->
            m
              "Tried to compute matches for a formula not in the cache \
               (impossible?)");
        get_matches ()
    | Some (None, count) ->
        let ranges, expls = get_matches () in
        if count <= 1 then
          (* if there's only 1 more use left, there's no point
             in caching it
          *)
          (ranges, expls)
        else (
          (* otherwise, this is the first time we've seen this
             formula, and we should cache it
          *)
          Formula_tbl.replace formula_cache key (Some (ranges, expls), count - 1);
          (ranges, expls))
    | Some (Some (ranges, expls), count) ->
        if count <= 1 then Formula_tbl.remove formula_cache key;
        (ranges, expls)
end

module OSS = Make (struct
  type t = R.formula

  let equal = R.equal_formula
  let hash = R.hash_formula
end)

type t = OSS.t

let mk_specialized_formula_cache (rules : R.taint_rule list) : t =
  rules
  |> List.concat_map (fun (rule : R.taint_rule) ->
      let (`Taint spec) = rule.R.mode in
      R.formulas_of_mode (`Taint spec))
  |> OSS.mk_specialized_formula_cache

let cached_find_opt = OSS.cached_find_opt
