(* Yoann Padioleau
 *
 * Copyright (C) 2020-2025 Semgrep Inc.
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
open Common
open Fpath_.Operators
module PM = Core_match
module E = Core_error
module ESet = Core_error.ErrorSet
module MR = Mini_rule
module R = Rule
module Out = Semgrep_output_v1_j

(*****************************************************************************)
(* Purpose *)
(*****************************************************************************)
(* A "Core" scan.
 *
 * ## pysemgrep vs semgrep-core
 *
 * When invoked by `pysemgrep`, `semgrep-core` will always be passed
 * `-rules` and `-targets`.
 * While the `rules` file is just the collection of rules, the `targets` file
 * describes the mapping of targets to rules.
 * `semgrep-core` follows the target-to-rulemappings without validation
 * or filtering.
 *
 * ## Performance
 *
 * The main components of performance can generally be broken down into:
 *
 * - rule parse time
 * - target parse time
 * - match time
 *   - pattern match time
 *   - formula evaluation time
 *
 * The `-json_time` output includes timings for the three broad components. In
 * general (at least at the time this was written), target parsing takes the
 * longest. Matching does not usually take long, though it can when there are
 * many general patterns (e.g. `$X`) that require going deep
 *(e.g. multiple `...` or `<... $X ...>`). Also, getting the range of a
 * large sub-AST can be slow because it requires collecting all the tokens in
 * that sub-AST. Most of the rules that take longest are generic rules,
 * however, because they run on every file.
 *
 * ## Memory usage
 *
 * Semgrep uses memory liberally. The main components of memory usage can
 * generally be broken down into:
 *
 * - rule parsing
 * - targets file parsing
 *   - in addition to saving the targets, we seem to keep around the
 *     buffer used to parse it
 * - running each target (this should not accumulate)
 *   - parsing the target
 *   - saving the pattern results
 *   - collecting the output for each target
 *   - other memory used while matching
 * - saving the output for each target
 * - some unknown accumulation that happens while running targets but goes
 *   away if we run `Gc.full_major` after each target
 * - creating the final output
 *
 * Of these, the memory used by rule parsing and targets file parsing has an
 * outsized impact on the memory used by multi-process runs because those two
 * structures are used by every process. (They are only read from, but they
 * end up getting copied into the process during garbage collection.) In
 * particular, the targets file is O(num_rules \* num_targets).
 *
 * If we need to reduce memory further, some options include:
 *
 * - Reduce memory used by rule parsing? (Have not investigated but from my
 *   personal profiling this seems too high)
 * - Further streamline the targets file and fix the problem with the buffer
 * - Investigate the unknown accumulation
 * - Compress non-necessary output (namely, `-json_time` is passed by default)
 * - Stream the outputs instead of collecting them and outputting them at the
 *   end
 *
 * For profiling, a useful module is `mem_usage`. See physical memory used in
 * total and by each object with:
 *
 * ```ocaml
 * let phys_mem () = Mem_usage.prettify_bytes (Mem_usage.((info ()).process_physical_memory))
 * let obj_size o = Mem_usage.prettify_bytes (Obj.reachable_words (Obj.repr o) * 8)
 * ```
 *
 * Note that `obj_size` may inadvertently prevent an object from being freed.
 *
 * Additionally, OCaml provides `Spacetime` for certain compilers.
 *It works best on Linux machines.
 *
 * We also have had stack overflows. OCaml <=4.14.0, we avoided this using
 * `List.map`, which is tail-recursive, instead of `List.map`.
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* The type of the semgrep core scan. We define it here so that
   semgrep and semgrep-proprietary use the same definition *)
type func = Core_scan_config.t -> Core_result.result_or_exn

(* Type of the iter_targets_and_get_matches_and_exn_to_errors callback.

   A target handler returns (matches, was_scanned) where was_scanned indicates
   whether at least one rule applied to the target since the target could
   be excluded by all the rules via per-rule include/exclude patterns.
   alt: baking this flag into match_result type would lead to even worse
   complexity

   Remember that a target handler runs in another process (via Parmap).
*)
type target_handler = Target.t -> Core_result.matches_single_file * bool

(*****************************************************************************)
(* Pysemgrep progress bar *)
(*****************************************************************************)
(* LATER: remove once osegmrep is fully done *)

(* Print additional target count so the Python progress bar knows *)
let print_cli_additional_targets (config : Core_scan_config.t) (n : int) : unit
    =
  match config.output_format with
  | Json true -> UConsole.print (string_of_int n)
  | _ -> ()

(* TODO: suspicious: this runs in a child process. Please explain how it's
   safe to write a dot on stdout in a child process and why it's mixed with
   JSON output.
*)
let print_cli_progress (config : Core_scan_config.t) : unit =
  (* Print when each file is done so the Python progress bar knows *)
  match config.output_format with
  | Json true -> UConsole.print "."
  | _ -> ()

(*****************************************************************************)
(* Timeout *)
(*****************************************************************************)

(* Certain patterns may be too general and match too many times on big files.
 * This does not cause a Timeout during parsing or matching, but returning
 * a huge number of matches can stress Core_json_output.
 * and anyway is probably a sign that the pattern should be rewritten.
 *)
let filter_files_with_too_many_matches_and_transform_as_timeout
    max_match_per_file matches =
  let per_files =
    matches
    |> List.map (fun ({ pm; _ } : Core_result.processed_match) ->
        (pm.path.internal_path_to_content, pm))
    |> Assoc.group_assoc_bykey_eff
  in

  let offending_file_list =
    per_files
    |> List.filter_map (fun (file, xs) ->
        if List.length xs > max_match_per_file then Some file else None)
  in
  let offending_files = Hashtbl_.Base.hashset_of_list offending_file_list in
  let new_matches =
    matches
    |> List_.exclude (fun ({ pm; _ } : Core_result.processed_match) ->
        Base.Hashtbl.mem offending_files pm.path.internal_path_to_content)
  in
  let new_errors, new_skipped =
    offending_file_list
    |> List.map (fun (file : Fpath.t) ->
        (* logging useful info for rule writers *)
        Logs.warn (fun m ->
            m "too many matches on %s, generating exn for it" !!file);
        let sorted_offending_rules =
          let matches = List.assoc file per_files in
          matches
          |> List.map (fun (m : Core_match.t) ->
              let rule_id = m.rule_id in
              ((rule_id.id, rule_id.pattern_string), m))
          |> Assoc.group_assoc_bykey_eff
          |> List.map (fun (k, xs) -> (k, List.length xs))
          |> Assoc.sort_by_val_highfirst
          (* nosemgrep *)
        in
        let offending_rules = List.length sorted_offending_rules in
        let biggest_offending_rule =
          match sorted_offending_rules with
          | x :: _ -> x
          | _ -> assert false
        in
        let (id, pat), cnt = biggest_offending_rule in
        Logs.warn (fun m ->
            m "most offending rule: id = %s, matches = %d, pattern = %s"
              (Rule_ID.to_string id) cnt pat);

        (* todo: we should maybe use a new error: TooManyMatches of int * string*)
        let loc = Loc.first_loc_of_file file in
        let error =
          E.mk_error ~rule_id:id
            ~msg:
              (spf
                 "%d rules result in too many matches, most offending rule has \
                  %d: %s"
                 offending_rules cnt pat)
            ~loc Out.TooManyMatches
        in
        let skipped =
          sorted_offending_rules
          |> List.map (fun (((rule_id : Rule_ID.t), _pat), n) ->
              let details =
                Some
                  (spf
                     "found %i matches for rule %s, which exceeds the maximum \
                      of %i matches."
                     n
                     (Rule_ID.to_string rule_id)
                     max_match_per_file)
              in
              {
                Semgrep_output_v1_t.path = file;
                reason = Too_many_matches;
                details;
                rule_id = Some rule_id;
              })
        in
        (error, skipped))
    |> List_.split
  in
  (new_matches, new_errors, List_.flatten new_skipped)
[@@profiling "Run_semgrep.filter_too_many_matches"] [@@trace]

(*****************************************************************************)
(* File targeting *)
(*****************************************************************************)

(* In some context, a target passed in might have disappeared, or have been
 * encoded in the wrong way in the semgrep_output_v1.atd code_target (e.g.,
 * filenames with special unicode bytes in it), in which case
 * Common2.filesize above would fail and crash the whole scan as the
 * raised exn is outside the iter_targets_and_get_matches_and_exn_to_errors
 * big try. This is why it's better to filter those problematic targets early on.
 *)
let filter_existing_targets (targets : Target.t list) :
    Target.t list * Out.skipped_target list =
  targets
  |> Either_.partition (fun (target : Target.t) ->
      let internal_path = Target.internal_path target in
      if Sys_.Fpath.exists internal_path then Left target
      else
        match Target.origin target with
        | Unfilterable_target_file path
        | Target_file { fpath = path; _ } ->
            Logs.warn (fun m -> m "skipping %s which does not exist" !!path);
            Right
              {
                Semgrep_output_v1_t.path;
                reason = Nonexistent_file;
                details = Some "File does not exist";
                rule_id = None;
              }
        | Git_blob { sha; _ } ->
            Right
              {
                Semgrep_output_v1_t.path = Target.internal_path target;
                reason = Nonexistent_file;
                details =
                  Some
                    (spf "Issue creating a target from git blob %s"
                       (Digestif.SHA1.to_hex sha));
                rule_id = None;
              })

let translate_targeting_conf_from_pysemgrep (par_conf : Parallelism_config.t)
    (num_jobs : int) (conf : Out.targeting_conf) : Find_targets.conf =
  {
    exclude = conf.exclude;
    include_ = conf.include_;
    max_target_bytes = conf.max_target_bytes;
    respect_gitignore = conf.respect_gitignore;
    respect_semgrepignore_files = conf.respect_semgrepignore_files;
    extra_gitignore_patterns_to_exclude_git_untracked_files =
      conf.extra_gitignore_patterns_to_exclude_git_untracked_files;
    semgrepignore_filename = conf.semgrepignore_filename;
    always_select_explicit_targets = conf.always_select_explicit_targets;
    explicit_targets =
      conf.explicit_targets |> List.map Fpath.v
      |> Find_targets.Explicit_targets.of_list;
    force_project_root =
      conf.force_project_root
      |> Option.map (fun (x : Out.project_root) ->
          match x with
          | `Filesystem str ->
              Find_targets.Filesystem (Rfpath.of_string_exn str)
          | `Git_remote str ->
              Find_targets.Git_remote { url = Uri.of_string str });
    force_novcs_project = conf.force_novcs_project;
    exclude_minified_files = conf.exclude_minified_files;
    (* coupling: the wire field is [include_binary_files] (optional, default
     * false, i.e. binaries excluded); Find_targets keeps the
     * [exclude_binary_files] spelling, so we invert here at the pysemgrep
     * boundary. *)
    exclude_binary_files = not conf.include_binary_files;
    baseline_commit = conf.baseline_commit;
    par_conf;
    num_jobs = Some num_jobs;
  }

(*
   Get target files from scanning roots obtained from pysemgrep.
*)
let targets_of_scanning_roots ~(par_conf : Parallelism_config.t)
    ~(num_jobs : int) ({ root_paths; targeting_conf } : Out.scanning_roots) :
    Fppath.t list * Core_error.t list * Out.skipped_target list =
  let scanning_roots = List.map Scanning_root.of_fpath root_paths in
  let targeting_conf =
    translate_targeting_conf_from_pysemgrep par_conf num_jobs targeting_conf
  in
  let target_paths, errors, skipped =
    Find_targets.get_targets targeting_conf scanning_roots
  in
  (target_paths, errors, skipped)

let atd_fppath_of_fppath (x : Fppath.t) : Out.fppath =
  { fpath = x.fpath; ppath = x.ppath }

let get_targets_for_pysemgrep ~(par_conf : Parallelism_config.t)
    ~(num_jobs : int) (scanning_roots : Out.scanning_roots) :
    Out.target_discovery_result =
  let target_paths, errors, skipped =
    targets_of_scanning_roots ~par_conf ~num_jobs scanning_roots
  in
  let target_paths = List.map atd_fppath_of_fppath target_paths in
  let errors = List.map Core_json_output.error_to_error errors in
  { target_paths; errors; skipped }

(* Compute the set of targets, either by reading what was passed
 * in -targets or passed by osemgrep in Targets.
 *)
let targets_of_config (config : Core_scan_config.t) (rules : Rule.t list) :
    Target.t list * Core_error.t list * Out.skipped_target list =
  let%trace span = "Core_scan.targets_of_config" in
  let no_error (targets, skipped_targets) = (targets, [], skipped_targets) in
  let targets, errors, skipped =
    match config.target_source with
    | Targets x -> x |> filter_existing_targets |> no_error
    | Target_file target_file -> (
        Logs.debug (fun m -> m "read targets from file: %s" !!target_file);
        match UFile.read_file target_file |> Out.targets_of_string with
        | `Scanning_roots { root_paths; targeting_conf } ->
            (* new: use osemgrep's target discovery *)
            let scanning_roots = List.map Scanning_root.of_fpath root_paths in
            let targeting_conf =
              translate_targeting_conf_from_pysemgrep config.par_conf
                (Core_scan_config.finalize_num_jobs config.num_jobs)
                targeting_conf
            in
            (* Ideally Core_Scan.scan would not need to do file targeting
             * because all file targeting processing would be done before and
             * just call scan() with prepared Targets. However there is
             * experimental work to move pysemgrep file targeting to OCaml
             * and pass scanning_roots to semgrep-core, but because this
             * is experimental, let's forge it for now to avoid modifying
             * all the callers.
             *)
            let targets, errors, skipped =
              Find_targets.get_targets targeting_conf scanning_roots
            in
            let targets =
              Core_targeting.targets_for_files_and_rules targets rules
            in
            (targets, errors, skipped)
        | `Targets targets ->
            (* legacy: receive discovered target paths from pysemgrep *)
            targets
            |> List.map Target.target_of_target
            |> filter_existing_targets |> no_error)
  in

  let fpaths =
    List.map Target.internal_path targets
    @ List.map (fun (t : Out.skipped_target) -> t.path) skipped
  in
  Trace_data.record_phase_data ~fpaths ~rules span;
  (targets, errors, skipped)

(*****************************************************************************)
(* Parsing *)
(*****************************************************************************)

let parse_and_resolve_name (lang : Lang.t) (fpath : Fpath.t) :
    AST_generic.program * Tok.location list =
  let { Parsing_result2.ast; skipped_tokens; _ } =
    Logs_.with_debug_trace ~__FUNCTION__ (fun () ->
        Logs.debug (fun m ->
            m "Parsing (and naming) %s (with lang %s)" !!fpath
              (Lang.to_string lang));
        Parse_target.parse_and_resolve_name lang fpath)
  in
  (ast, skipped_tokens)

(* Lang heuristic to determine if a rule is relevant or can be filtered out *)
let is_rule_used_by_targets (analyzer_set : Analyzer.Set.t) (rule : Rule.t) =
  match rule.target_analyzer with
  | Analyzer.L _ as analyzer ->
      let analyzers = Analyzer.flatten analyzer in
      List.exists (fun x -> Analyzer.Set.mem x analyzer_set) analyzers
  | LRegex
  | LSpacegrep
  | LAliengrep ->
      true

(* Opt(rules): we observed in some traces that large rulesets (e.g p/default)
 * are live in the major heap from start of parsing till program exit, which
 * increases max-RSS. We can filter some irrelevant rules with a heuristic:
 *
 *  if a rule is for a language that isn't present in any of the targets (i.e
 *  a python rule for a javascript project), then that rule won't apply and we
 *  can get rid of it!
 *
 * TODO: currently, this is being done by extracting analyzers from our targets,
 * however we should instead filter by rule_ids (i.e if a rule_id isn't mapped
 * to any of the targets, then we can filter out the rule), but currently:
 * Target.t only has analyzer info attached to each code target; we should
 * probably augment Target.t to also carry rule_ids that we map to each target
 *
 * Reasoning: Due to excludes, we can still parse a rule that doesn't apply to
 * any file, however we won't be able to filter it as we only look at analyzers
 * as a proxy to figure out what rules will be run.
 *)
let filter_rules_by_targets_analyzers rules targets =
  let analyzer_set = Target.analyzers_of_targets targets in
  let rules_filtered =
    List.filter (is_rule_used_by_targets analyzer_set) rules
  in
  rules_filtered

(* for -rules *)
let rules_of_config (config : Core_scan_config.t) : Rule_error.rules_and_invalid
    =
  let num_jobs = Core_scan_config.finalize_num_jobs config.num_jobs in
  let parse_rule_file ?par_conf ?num_jobs file =
    Logs.info (fun m -> m "Parsing rules in %s" !!file);
    match
      Parse_rule.parse_and_filter_invalid_rules ?par_conf ?num_jobs file
    with
    | Ok rules -> rules
    | Error e -> failwith ("Error in parsing: " ^ Rule_error.string_of_error e)
  in
  let parse_rule_files files =
    let combine rules_and_invalids =
      let rules, invalid_rules = List_.split rules_and_invalids in
      (List_.flatten rules, List_.flatten invalid_rules)
    in
    let file_count = List.length files in
    match config.par_conf with
    | Parallelism_config.Eio_executor conf when num_jobs > 1 && file_count > 1
      ->
        Logs.debug (fun m ->
            m "Parsing %d rule files across %d domains" file_count num_jobs);
        let indexed_files = List.mapi (fun i file -> (i, file)) files in
        let parse_one_with_exn (_i, file) =
          Exception.catch_all (fun () -> parse_rule_file file)
        in
        let unwrap_exn = function
          | Ok res -> res
          | Error exn -> Exception.reraise exn
        in
        indexed_files
        |> Concurrent.map ~conf ~domain_count:num_jobs parse_one_with_exn
        |> List.map (function
          | Ok res -> unwrap_exn res
          | Error ((_i, _file), exn) -> Exception.catch_and_reraise exn)
        |> combine
    | _ ->
        (* Single-file path: forward [par_conf]/[num_jobs] so the per-rule
           validation step inside [Parse_rule] can parallelize when the
           file is large enough. *)
        files
        |> List.map (fun file ->
            parse_rule_file ~par_conf:config.par_conf ~num_jobs file)
        |> combine
  in
  let rules, invalid_rules =
    match config.rule_source with
    | Core_scan_config.Rule_files files -> parse_rule_files files
    | Core_scan_config.Rules rules -> (rules, [])
  in
  (rules, invalid_rules)
[@@trace]

(* This is wasteful since it involves target discovery but the targets
   are discarded!
   Is this filtering necessary anyway?
*)
let applicable_rules_of_config (config : Core_scan_config.t) :
    Rule_error.rules_and_invalid =
  let rules, invalid_rules = rules_of_config config in
  let targets, _errors, _skipped = targets_of_config config rules in
  let rules = filter_rules_by_targets_analyzers rules targets in
  (rules, invalid_rules)

(*****************************************************************************)
(* logging/telemetry *)
(*****************************************************************************)

let warn_if_insufficent_cpus (num_jobs : int) =
  let cpus = (Num_jobs.get ()).available_cpus in
  if num_jobs > cpus then
    let recommended = (Num_jobs.get ()).recommended_multicore_domains in
    let msg =
      "Scheduling " ^ Int.to_string num_jobs ^ " OCaml domains on "
      ^ Int.to_string cpus ^ " CPUs may exhibit significant performance issues"
    in
    let msg2 =
      "With " ^ Int.to_string cpus ^ " available CPUs, we suggest `-j "
      ^ Int.to_string recommended ^ "` as a starting point"
    in
    Logs.warn (fun m -> m "%s. %s." msg msg2)

let handle_target_with_trace (handle_target : Target.t -> 'a) (t : Target.t) :
    'a =
  let target_name = Target.internal_path t in
  let data =
    [
      ("filename", `String !!target_name);
      ( "num_bytes",
        match UFile.filesize target_name with
        | Ok num -> `Int num
        | Error (code, _func, info) ->
            Logs.warn (fun m ->
                m
                  "handle_target_with_trace: Unexpected error when reading %s: \
                   %s (code %s)"
                  !!target_name info (Unix.error_message code));
            `None );
      ("target", `String (Target.show t));
    ]
  in
  Tracing.with_span ~level:Tracing.Debug ~__FILE__ ~__LINE__ ~data
    "scan.handle_target" (fun _sp -> handle_target t)

let log_scan_inputs (config : Core_scan_config.t) ~targets ~errors ~skipped
    ~valid_rules ~invalid_rules =
  (* Add information to the trace *)
  let num_rules = List.length valid_rules in
  let num_targets = List.length targets in
  let num_errors = List.length errors in
  let num_skipped = List.length skipped in
  (* Log the scan inputs *)
  Core_metrics.meter_scan_inputs ~valid_rules ~invalid_rules ~targets ~errors
    ~skipped;
  (* Add information to the telemetry *)
  config.telemetry
  |> Tracing.add_data
       [
         ("num_rules", `Int num_rules);
         ("num_targets", `Int num_targets);
         ("num_target_errors", `Int num_errors);
         ("num_skipped_targets", `Int num_skipped);
       ];
  Logs.info (fun m ->
      m "scan: processing %d files (skipping %d), with %d rules (skipping %d )"
        num_targets num_skipped num_rules
        (List.length invalid_rules));
  ()

let log_scan_results (config : Core_scan_config.t) (res : Core_result.t)
    ~scanned_targets ~skipped_targets =
  let num_matches = List.length res.processed_matches in
  let num_errors = List.length res.errors in
  config.telemetry
  |> Tracing.add_data
       [ ("num_matches", `Int num_matches); ("num_errors", `Int num_errors) ];
  Logs.debug (fun m ->
      m "scan: found %d matches, %d errors (scanned %d targets, skipped %d)"
        num_matches num_errors
        (List.length scanned_targets)
        (List.length skipped_targets));
  ()

(* This is used to generate warnings in the logs
 * when we exceed or are close to exceed the memory limit.
 *)
let get_context_for_memory_limit target () =
  let origin = Target.origin target in
  match Domain.DLS.get Rule.last_matched_rule with
  | None -> Origin.to_string origin
  | Some rule_id ->
      spf "%s on %s" (Rule_ID.to_string rule_id) (Origin.to_string origin)

let log_critical_exn_and_last_rule () =
  (* TODO? why we use Match_patters.last_matched_rule here
   * and below Rule.last_matched_rule?
   *)
  match Domain.DLS.get Match_patterns.last_matched_rule with
  | None -> ()
  | Some rule ->
      Logs.warn (fun m ->
          m "critical exn while matching ruleid %s" (Rule_ID.to_string rule.id));
      Logs.debug (fun m -> m "full pattern is: %s" rule.MR.pattern_string);
      ()

let errors_of_timeout_or_memory_exn (exn : exn) (target : Target.t) : ESet.t =
  let internal_path = Target.internal_path target in
  let origin = Target.origin target in
  let loc = Loc.first_loc_of_file internal_path in
  match exn with
  | Match_rules.File_timeout rule_ids ->
      Logs.warn (fun m -> m "Timeout on %s" (Origin.to_string origin));
      (* TODO what happened here is several rules
         timed out while trying to scan a file.
         Which heuristically indicates that the
         file is probably the problem. Once we get
         rid of the python wrapper we should
         improve the error message displayed to
         clearly state that someone investigating
         should assume the timeout is due to the
          file
      *)
      rule_ids
      |> List.map (fun error_rule_id ->
          E.mk_error ~rule_id:error_rule_id ~loc Out.Timeout)
      |> ESet.of_list
  | Out_of_memory ->
      Logs.warn (fun m -> m "OutOfMemory on %s" (Origin.to_string origin));
      ESet.singleton
        (E.mk_error
           ?rule_id:(Domain.DLS.get Rule.last_matched_rule)
           ~loc Out.OutOfMemory)
  | Stack_overflow ->
      Logs.warn (fun m -> m "StackOverflow on %s" (Origin.to_string origin));
      ESet.singleton
        (E.mk_error
           ?rule_id:(Domain.DLS.get Rule.last_matched_rule)
           ~loc Out.StackOverflow)
  | _ -> raise Impossible

(*****************************************************************************)
(* Iteration helpers *)
(*****************************************************************************)

(** [core_error_to_match_result target core_error] transforms a target and its
  core error to a match result; this is used by our mappers (Parmap, and soon:
  Concurrent.map)

  TODO: remove/cleanup this function once we remove parmap
  *)
let core_error_to_match_result (target : Target.t) (core_error : Core_error.t) =
  let internal_path = Target.internal_path target in
  let noprof = Core_profiling.empty_partial_profiling internal_path in
  let errors = ESet.singleton core_error in
  let match_result = Core_result.mk_match_result [] errors noprof in
  (Core_result.add_run_time internal_path None match_result, Some target)

(** [exception_to_core_error target exn] turns a target and the exception it
 triggered to a [Core_error.t]; this will be used by [Concurrent.map] to transform
 [Error exn] to a match_result

 TODO: the mistmatch of error types between parmap and domains.map makes this
 whole ordeal so awkward; we will need to revist how we do error handling once
 we completly remove parmap.
*)
let exception_to_core_error (target : Target.t) (exception_ : Exception.t) =
  let internal_path = Target.internal_path target in
  Core_error.exn_to_error ~file:internal_path exception_

(** [exception_handler] is used to postprocess the result of a core_scan
  [Concurrent.map]; this pattern of kafkaesque exception handling is mostly borrowed
  from [Parmap_targets].

 TODO: Once we rip out parmap; we won't need to support two different types of
 [('a,exn/Exception.t) Result.t] results.
*)
let exception_handler (res : ('a, Target.t * exn) Result.t) =
  match res with
  | Ok match_ -> match_
  | Error (target, exn) ->
      exception_to_core_error target (Exception.catch exn)
      |> core_error_to_match_result target

(** This functions handles & isolates the parmap logic (computation + err handeling)
  into a single function (hopefully) so that it's easier to have
  [if eio then Concurrent.map else Parmap_.map].

  NOTE: some of the error handling logic might be overkill/extraneous; however
  keeping it as is for now.

  TODO: remove this function once we remove parmap
 *)
let parmap_map ~num_jobs f xs =
  let num_jobs = Core_scan_config.finalize_num_jobs num_jobs in
  xs
  |> Parmap_targets.map_targets__run_in_forked_process_do_not_modify_globals
       ~num_jobs f
  |> List.map (fun x ->
      match x with
      | Ok res -> res
      | Error (target, core_error) ->
          core_error_to_match_result target core_error)

(* Returns a list of match results and a separate list of scanned targets *)
let iter_targets_and_get_matches_and_exn_to_errors (config : Core_scan_config.t)
    (handle_target : target_handler) (targets : Target.t list) :
    Core_result.matches_single_file_with_time list * Target.t list =
  (* The target is None when the file was not scanned *)
  let process_target (target : Target.t) =
    let internal_path = Target.internal_path target in
    let noprof = Core_profiling.empty_partial_profiling internal_path in
    Logs.debug (fun m ->
        m "Core_scan analyzing %s" (Fpath.to_string internal_path));

    (* Coupling: if you update handle_target_maybe_with_trace here
     * it's very likely you'd need to update the same in Deep_scan.ml
     *
     * Sadly we need to disable tracing when we are using more than 1
     * cores.
     *
     * The reason is that parmap forks new processes, and we occasionally
     * run into a deadlock where the scan just freezes when we use
     * tracing and multiprocesses together.
     *
     * Hopefully, Ocaml5 with multithread support will resolve this issue.
     * For now, just turn off tracing when we use more than 1 core.
     *)
    let handle_target = handle_target_with_trace handle_target in

    let (res, was_scanned), run_time =
      Common.with_time (fun () ->
          try
            Memory_limit.run_with_memory_limit
              ~get_context:(get_context_for_memory_limit target)
              ~mem_limit_mb:config.max_memory_mb (fun () ->
                (* we used to call Time_limit.set_timeout() here, but
                 * this is now done in Match_rules.check() because we
                 * now timeout per rule, not per file since pysemgrep
                 * passed all the rules to semgrep-core.
                 *)
                let res, was_scanned = handle_target target in
                (* old: This was to test -max_memory, to give a chance
                 * to Gc.create_alarm to run even if the program does
                 * not even need to run the Gc. However, this has a
                 * slow perf penality on small programs, which is why
                 * it's better to keep guarded when you're
                 * not testing -max_memory.
                 * if config.test then Gc.full_major ();
                 *)
                (res, was_scanned))
          with
          (* note that exn_to_error called further below already handles
           * Timeout and would generate a TimeoutError code for it,
           * but we intercept Timeout here to give a better diagnostic.
           *)
          | (Match_rules.File_timeout _ | Out_of_memory | Stack_overflow) as exn
            ->
              log_critical_exn_and_last_rule ();
              let errors = errors_of_timeout_or_memory_exn exn target in
              (* we got an exn on the target so definitely we tried to
               * process the target
               *)
              let scanned = true in
              (Core_result.mk_match_result [] errors noprof, scanned)
          | Time_limit.Timeout _ ->
              (* converted in Main_timeout in timeout_function() *)
              (* FIXME:
                          Actually, I managed to get this assert to trigger by
                          running semgrep -c p/default-v2 on elasticsearch with
                          -timeout 0.01 !
                     *)
              failwith "Time limit exceeded (this shouldn't happen, FIXME)"
          (* convert all other exns (e.g., a parse error in a target file)
           * in an empty match result with errors, so that one error in
           * one target file does not abort the whole scan and the
           * semgrep-core program.
           *)
          | exn ->
              let e = Exception.catch exn in
              if Hook.get Flag_semgrep.fail_fast then Exception.reraise e
              else
                (* TODO? repeat Parmap_targets.core_error_of_path_exc() *)
                Logs.err (fun m ->
                    m "exception on %s (%s)" !!internal_path
                      (Printexc.to_string exn));
              let errors =
                ESet.singleton (E.exn_to_error ~file:internal_path e)
              in
              (Core_result.mk_match_result [] errors noprof, true))
    in
    (* This goes *outside* the catch-all exception handler so that we
     * always report that a target has finished, whether or not it
     * succeeded. *)
    print_cli_progress config;
    let scanned_target = if was_scanned then Some target else None in
    (Core_result.add_run_time internal_path (Some run_time) res, scanned_target)
  in
  let xs =
    match config.par_conf with
    | Parallelism_config.Eio_executor conf ->
        let num_jobs = Core_scan_config.finalize_num_jobs config.num_jobs in
        warn_if_insufficent_cpus num_jobs;
        (* Scanning a target is cheap for most targets, but a few take a long
           time. Batching saves the cost of handing each target to a worker
           domain, and the small chunks keep a slow target from holding back
           many others. *)
        Concurrent_map_targets.map_targets ~element_cost:`Cheap_variable ~conf
          ~num_jobs process_target targets
        |> List.map exception_handler
    | Parallelism_config.Process ->
        parmap_map ~num_jobs:config.num_jobs process_target targets
  in
  (* Checkpoint for the time limit metrics, see [Process_limit_metrics]. This is
     done once per scan, not once per target, to avoid flooding the exporter. *)
  Process_limit_metrics.emit_totals ();

  let matches, opt_paths = List_.split xs in
  let scanned =
    opt_paths |> List.filter_map Fun.id
    (* old: It's necessary to remove duplicates because extracted targets are
       mapped back to their original target, and you can have multiple
       extracted targets for a single file. Might as well sort too
       TODO? still needed now that we don't have extracted targets in Core_scan?
       |> List.sort_uniq Fpath.compare
    *)
  in
  (matches, scanned)

(*****************************************************************************)
(* Rule selection *)
(*****************************************************************************)

(* This is also used by semgrep-proprietary. *)
let rules_for_analyzer ~combine_js_with_ts analyzer rules =
  rules
  |> List.filter (fun (r : Rule.t) ->
      (* Don't run a Python rule on a JavaScript target *)
      Analyzer.is_compatible ~require:analyzer ~provide:r.target_analyzer
      ||
      (* See NOTE "Combined JS/TS analysis" *)
      match (analyzer, r.target_analyzer) with
      | Analyzer.L (lang1, _), Analyzer.L (lang2, langs2)
        when combine_js_with_ts ->
          Lang.is_js lang1 && (Lang.is_js lang2 || List.exists Lang.is_js langs2)
      | _ -> false)

(*
   Path filtering applies on a ppath i.e. the path of the file from the
   project root, not from the work folder or whatever.

   Warning: Filter_target.filter_paths that we call from here uses another
   hack to identify targets as unfilterable

   Old:

   Note that filtering is applied on the basis of the target's origin, not the
   target's "file". This is because filtering should apply to the user's
   perception of the file, not whatever we may transform it to internally.

   For instance, the "file" of a target may be a tempfile which has no meaning,
   and is essentially randomly generated. `paths:` filtering shouldn't apply to
   this!

   Note also that `paths:` filters are relative to the root of a project [0],
   so if the target's file is an absolute path, we don't want to use that for
   filtering: instead, we'd want the origin to be the desired relative path and
   use that.

   [0]: <https://semgrep.dev/docs/writing-rules/rule-syntax/#paths>
 *)
let origin_satisfy_paths_filter (origin : Origin.t)
    (path_filter : Rule.path_filter) =
  (* TODO: have only one way of making a target file unfilterable *)
  match origin with
  | Target_file fppath ->
      (* this returns always true if the fppath is not filterable *)
      Filter_target.filter_paths path_filter fppath
  | Unfilterable_target_file _path ->
      (* ignore both paths.exclude and paths.include *)
      true
  | Git_blob { paths = target_paths; _ } ->
      target_paths
      |> List.exists (fun (_, (path_at_commit : Fppath.t)) ->
          Filter_target.filter_paths path_filter path_at_commit)

(* This is also used by semgrep-proprietary. *)
(* TODO: reduce memory allocation by using only one call to List.filter?
   or something even better to reduce the time spent on each target in
   case we have a high number of rules and a high fraction of irrelevant
   rules? *)
let rules_for_target ~combine_js_with_ts ~respect_rule_paths (target : Target.t)
    (rules : Rule.t list) : Rule.t list =
  let rules = rules_for_analyzer ~combine_js_with_ts target.analyzer rules in
  let rules =
    rules
    |> List.filter (fun r ->
        target.products |> List.exists (Out.equal_product r.Rule.product))
  in
  if respect_rule_paths then
    rules
    |> List.filter (fun (r : R.rule) ->
        (* Honor per-rule include/exclude.
         * Note that this also done in pysemgrep, but we need to do it
         * again here for osemgrep which use a different file targeting
         * strategy.
         *)
        match r.paths with
        | None -> true
        | Some path_filter ->
            origin_satisfy_paths_filter target.path.origin path_filter)
  else rules

(*****************************************************************************)
(* a "core" scan *)
(*****************************************************************************)

let match_rules ~matches_hook (config : Core_scan_config.t)
    (prefilter_cache_opt : Match_env.prefilter_policy) (rules : Rule.t list)
    (xtarget : Xtarget.t) : Core_result.matches_single_file =
  let xconf : Match_env.xconfig =
    {
      config = Rule_options.default;
      nested_formula = false;
      matching_explanations = config.matching_explanations;
      filter_irrelevant_rules = prefilter_cache_opt;
    }
  in
  let timeout : Match_rules.timeout_config option =
    let sigalrm_timeout =
      match config.par_conf with
      | Parallelism_config.Process -> true
      | Parallelism_config.Eio_executor _ -> false
    in
    Some
      {
        timeout = config.timeout;
        threshold = config.timeout_threshold;
        sigalrm_timeout;
      }
  in
  (* !!Calling Match_rules!! Calling the matching engine!! *)
  Match_rules.check ~matches_hook ~timeout xconf rules xtarget
[@@trace_debug]

(* build the callback for iter_targets_and_get_matches_and_exn_to_errors
 * coupling: with Pro_scan.mk_target_handler()
 *)
let mk_target_handler (config : Core_scan_config.t) (valid_rules : Rule.t list)
    (prefilter_policy : Match_env.prefilter_policy) : target_handler =
 (* Note that this function runs in another process *)
 fun (target : Target.t) ->
  let rules =
    rules_for_target ~combine_js_with_ts:false
      ~respect_rule_paths:config.respect_rule_paths target valid_rules
  in
  let was_scanned = not (List_.null rules) in

  (* TODO: can we skip all of this if there are no applicable
          rules? In particular, can we skip print_cli_progress? *)
  let xtarget = Xtarget.resolve parse_and_resolve_name target in
  let matches : Core_result.matches_single_file =
    match_rules ~matches_hook:Fun.id config prefilter_policy rules xtarget
  in
  (* So we can display matches incrementally in osemgrep!
          * Note that this is run in a child process of Parmap, so
          * the hook should not rely on shared memory.
      *)
  config.file_match_hook
  |> Option.iter (fun hook -> hook (Target.internal_path target) matches);
  (matches, was_scanned)

(* coupling: with Pro_scan.core_scan_exn() *)
let scan_exn (config : Core_scan_config.t)
    (rules : Rule_error.rules_and_invalid * float) : Core_result.t =
  Logs.debug (fun m -> m "Core_scan.scan_exn %s" (Core_scan_config.show config));
  (* the rules *)
  let (valid_rules, invalid_rules), rules_parse_time = rules in
  Logs.debug (fun m ->
      m "core scan: %i valid rules, %i invalid rules" (List.length valid_rules)
        (List.length invalid_rules));

  let (rule_errors : E.t list) =
    invalid_rules |> List.map E.error_of_invalid_rule
  in
  (* the targets *)
  let targets, target_discovery_errors, skipped =
    targets_of_config config valid_rules
  in
  let prefilter_policy =
    if config.filter_irrelevant_rules then
      let par =
        match config.par_conf with
        | Parallelism_config.Eio_executor conf ->
            Some (conf, Core_scan_config.finalize_num_jobs config.num_jobs)
        | Parallelism_config.Process -> None
      in
      Match_env.make_prefilter ~rules:valid_rules
        ~interfile_rule:(fun _ -> false)
        ?par ()
    else Match_env.NoPrefiltering
  in
  let file_results, (scanned_targets : Target.t list) =
    (* Do some trace stuff *)
    let%trace span = "Core_scan.scan_exn.OSS" in
    (let target_fpaths = List.map Target.internal_path targets in
     Trace_data.record_phase_data ~rules:valid_rules ~fpaths:target_fpaths
       ~timeout:config.timeout ~memory_limit:config.max_memory_mb
       ~jobs:(Core_scan_config.finalize_num_jobs config.num_jobs)
       span);
    log_scan_inputs config ~targets ~errors:target_discovery_errors ~skipped
      ~valid_rules ~invalid_rules;
    (* !!Let's go!! *)
    targets
    |> iter_targets_and_get_matches_and_exn_to_errors config
         (mk_target_handler config valid_rules prefilter_policy)
  in

  (* the OSS engine was invoked so no interfile langs *)
  let interfile_languages_used = [] in
  let (res : Core_result.t) =
    Core_result.mk_result file_results
      (List.map (fun r -> (r, `OSS)) valid_rules)
      invalid_rules scanned_targets interfile_languages_used ~rules_parse_time
  in
  let processed_matches, new_errors, new_skipped =
    filter_files_with_too_many_matches_and_transform_as_timeout
      config.max_match_per_file res.processed_matches
  in
  (* concatenate all errors *)
  let errors =
    target_discovery_errors @ rule_errors @ new_errors @ res.errors
  in
  (* Concatenate all the skipped targets *)
  let skipped_targets = skipped @ new_skipped @ res.skipped_targets in
  (* TODO? should probably remove ~skipped_targets and apply to latest res *)
  log_scan_results config res ~scanned_targets ~skipped_targets;
  (* TODO: returning, or not skipped_targets does not seem to have any impact
   * on our testsuite, weird. We need to add more tests. Maybe because
   * both pysemgrep and osemgrep do their own skip targets management.
   *)
  { res with processed_matches; errors; skipped_targets }

(*****************************************************************************)
(* Post processors *)
(*****************************************************************************)

type post_processor =
  Core_result.processed_match -> Core_result.processed_match * Core_error.t list

(* Helper to run a "postprocessor" callback function on the set of matches in
 * a Core_result.t.
 * history: we were using a complex Pre_post_core_scan.ml module before with
 * functors, first-class modules, globals, and hooks but better
 * to use simple explicit function calls.
 *)
let post_process_matches (f : post_processor) (res : Core_result.t) :
    Core_result.t =
  let errors = ref [] in
  let processed_matches =
    res.processed_matches
    |> List.map (fun pm ->
        let pm, errs =
          (* We don't want a bug in [f] (e.g., a nosemgrep parsing error)
           * to crash the whole scan hence the error management below.
           *)
          try f pm with
          (* The timeout should not happen because post_process_matches is
           * run outside a time_limit but we do it for consistency.
           *)
          | (Time_limit.Timeout _ | Common.UnixExit _) as e ->
              Exception.catch_and_reraise e
          | exn ->
              let e = Exception.catch exn in
              Logs.warn (fun m ->
                  m "exn in post_process_matches: %s" (Exception.to_string e));
              let file =
                match pm.pm.path.origin with
                | Unfilterable_target_file fpath
                | Target_file { fpath; _ } ->
                    Some fpath
                | Git_blob _ -> None
              in
              let error = Core_error.exn_to_error ?file e in
              (pm, [ error ])
        in
        Stack_.push errs errors;
        pm)
  in
  {
    res with
    processed_matches;
    errors = res.errors @ (List_.flatten !errors |> List.rev);
  }

(* callback to post_process_matches *)
let post_autofix pm =
  let errors = [] in
  let pm = Autofix.produce_autofix pm in
  (pm, errors)

(* callback to post_process_matches *)
let post_nosemgrep ~strict pm =
  let pm, errors = Nosemgrep.produce_ignored pm in
  let errors = if strict then errors else [] in
  (pm, errors)

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

(* This is the main function used by pysemgrep right now.
 * This is also now called from osemgrep.
 * It takes a set of rules and a set of targets and iteratively process those
 * targets.
 * coupling: with Pro_scan.scan() which is a copy paste mostly
 *)
let scan (config : Core_scan_config.t) : Core_result.result_or_exn =
  try
    let timed_rules =
      Common.with_time (fun () -> applicable_rules_of_config config)
    in
    let res : Core_result.t = scan_exn config timed_rules in
    Ok
      (res
      |> post_process_matches post_autofix
      |> post_process_matches (post_nosemgrep ~strict:config.strict))
  with
  | exn ->
      let raw_bt = Printexc.get_raw_backtrace () in
      let e = Exception.catch exn in
      if Hook.get Flag_semgrep.fail_fast then Exception.reraise e
      else Tracing.record_exn_curr_span exn raw_bt;
      Logs.err (fun m ->
          m "Uncaught exn in Core_scan.scan: %s" (Exception.to_string e));
      Error e
