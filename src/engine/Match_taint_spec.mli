(*
   Copyright (c) 2024-2025 Semgrep Inc.

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public License
   version 2.1 as published by the Free Software Foundation.

   This library is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the file
   LICENSE for more details.
*)
type propagator_match = {
  id : Taint_spec_preds.var;
      (** An unique identifier for the propagator match. This is used as an
     auxiliary variable to store the taints flowing from [from] to [to]. *)
  rwm : Range_with_metavars.t;
  from : Range.t;  (** The range matched by the [from] metavariable. *)
  to_ : Range.t;  (** The range matched by the [to] metavariable. *)
  spec : Rule.taint_propagator;
}
(** Taint will flow from [from] to [to_] through the auxiliary variable [id]. *)

type raw_spec_matches = {
  raw_sources : (Range_with_metavars.t * Rule.taint_source) list;
      (** Ranges matched by [pattern-sources:] *)
  raw_propagators : propagator_match list;
      (** Ranges matched by [pattern-propagators:] *)
  raw_sanitizers : (Range_with_metavars.t * Rule.taint_sanitizer) list;
      (** Ranges matched by [pattern-sanitizers:] *)
  raw_sinks : (Range_with_metavars.t * Rule.taint_sink) list;
      (** Ranges matched by [pattern-sinks:] *)
}
(** The "raw" matches of each pattern formula that makes the taint rule. *)

type spec_matches = {
  sources : (Range_with_metavars.t * Rule.taint_source) list;
  propagation_points :
    Taint_spec_preds.propagation_point Taint_spec_match.t list;
  sanitizers : (Range_with_metavars.t * Rule.taint_sanitizer) list;
  sinks : (Range_with_metavars.t * Taint_spec_preds.sink) list;
}
(** A refined version of 'raw_spec_matches' with added
  'Taint_spec_preds.propagation_point's. *)

val hook_mk_taint_spec_match_preds :
  (Rule.rule -> spec_matches -> Taint_spec_preds.t) option Hook.t

type 'f taint_formula =
  | Formula of 'f
  | Ranges of (Fpath.t * Rule.byte_range) list
      (** What an entry of a taint spec is matched against: a formula, or
          precomputed ranges. This is [Rule.taint_formula], but generic in the
          type of the formula, which is up to the instance of [TaintRule]. It is
          generic so that the rules can be optimized (e.g. by preparing them
          once, before scanning), without changing [Rule.taint_rule]. *)

(** A kind of taint rules that can be matched, and how to match them.

    The matcher only needs the entries of the spec of a rule, each with the
    formula to match, and a way of finding the matches of a formula, possibly
    shared with other rules that have an equal formula (see [Formula_cache]).
    The type of the formulas is up to the instance. It is [Rule.formula] for
    [Rule.taint_rule]s, but it can be anything from which the formula can be
    obtained, e.g. an optimized version of it. The results are always in terms
    of the entries of [rule]. *)
module type TaintRule = sig
  type t
  type cache
  type formula

  val rule : t -> Rule.taint_rule

  (** The entries of the spec of the rule, each with its formula. *)

  val sources : t -> (Rule.taint_source * formula taint_formula) list
  val propagators : t -> (Rule.taint_propagator * formula) list
  val sanitizers : t -> (Rule.taint_sanitizer * formula taint_formula) list
  val sinks : t -> (Rule.taint_sink * formula taint_formula) list

  val find :
    cache ->
    formula ->
    match_formula:(Rule.formula -> Formula_cache.formula_matches) ->
    Formula_cache.formula_matches
  (** [find cache f ~match_formula] is [match_formula] applied to the formula of
      [f], i.e. the matches of that formula in the target being scanned. The
      matches are cached, so [match_formula] is only called if no other entry
      with an equal formula was matched already. *)
end

module Make (T : TaintRule) : sig
  val preds_of_rule :
    cache:T.cache ->
    file:Taint_rule_inst.file ->
    Match_env.xconfig ->
    AST_generic.program * Tok.location list ->
    T.t ->
    Taint_spec_preds.t
    * Taint_coverage_stats.file_rule_stats
    * raw_spec_matches
    * Matching_explanation.t list
  (** Like the toplevel [preds_of_rule], for the rules of [T]. *)

  val taint_config_of_rule :
    cache:T.cache ->
    file:Taint_rule_inst.file ->
    Match_env.xconfig ->
    AST_generic.program * Tok.location list ->
    T.t ->
    Taint_rule_inst.config * raw_spec_matches * Matching_explanation.t list
  (** Like the toplevel [taint_config_of_rule], for the rules of [T]. *)
end

(* The [per_file_formula_cache] argument is exposed here because this function is
  also a subroutine, but the cache itself should be created outside of the any
  main loop which runs over rules. This cache is only safe to share with if
  [taint_config_of_rule] is used on the same file!

  NOTE: It could be a private function, but it is also used by Deep Semgrep.
 *)
val preds_of_rule :
  per_file_formula_cache:Formula_cache.t ->
  file:Taint_rule_inst.file ->
  Match_env.xconfig ->
  AST_generic.program * Tok.location list ->
  Rule.taint_rule ->
  Taint_spec_preds.t
  * Taint_coverage_stats.file_rule_stats
  * raw_spec_matches
  * Matching_explanation.t list
(** Produce preds, stats, raw spec matches and explanations for a taint
    rule on a file.  Handles both [Formula] and [Ranges] spec entries
    internally. *)

val taint_config_of_rule :
  per_file_formula_cache:Formula_cache.t ->
  file:Taint_rule_inst.file ->
  Match_env.xconfig ->
  AST_generic.program * Tok.location list ->
  Rule.taint_rule ->
  Taint_rule_inst.config * raw_spec_matches * Matching_explanation.t list
(** Convenience: calls {!preds_of_rule} and builds a {!Taint_rule_inst.config}. *)

(* Exposed for Pro *)

val range_of_any : AST_generic.any -> Range.t option
val overlap_with : match_range:Range.t -> Range.t -> float

val spec_matches_of_raw : Rule.rule -> raw_spec_matches -> spec_matches
(** Refine raw spec matches into spec matches with propagation points. *)

val mk_taint_spec_match_preds : Rule.rule -> spec_matches -> Taint_spec_preds.t
(** Build the predicate closures from spec matches. Dispatches through
    {!hook_mk_taint_spec_match_preds} if set (e.g., by the Pro engine). *)
