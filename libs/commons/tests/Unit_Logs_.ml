(*
   Copyright (c) 2025 Semgrep Inc.

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public License
   version 2.1 as published by the Free Software Foundation.

   This library is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the file
   LICENSE for more details.
*)
(**
   Unit tests for our Logs_ module
*)

(*
   All these tests do is log to stderr which we capture and check against
   expectations.
*)
let t =
  Testo.create ~category:[ "Logs_" ] ~normalize:[ Testutil_logs.mask_time ]

let test_switch_color () =
  let level = Some Logs.Info in
  Logs_.with_setup ~highlight_setting:On ~level (fun () ->
      Logs.debug (fun m -> m "I am ignored color debug");
      Logs.info (fun m -> m "I am color info");
      Logs.warn (fun m -> m "I am color warning");
      Logs.err (fun m -> m "I am color error");
      Logs_.with_setup ~highlight_setting:Off ~level (fun () ->
          Logs.debug (fun m -> m "I am ignored nocolor debug");
          Logs.info (fun m -> m "I am nocolor info");
          Logs.warn (fun m -> m "I am nocolor warning");
          Logs.err (fun m -> m "I am nocolor error"));
      Logs.debug (fun m -> m "I am color debug again");
      Logs.info (fun m -> m "I am color info again");
      Logs.warn (fun m -> m "I am color warning again");
      Logs.err (fun m -> m "I am color error again"))

let test_switch_level () =
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Warning) (fun () ->
      Logs.debug (fun m -> m "I am ignored debug");
      Logs.info (fun m -> m "I am ignored info");
      Logs.warn (fun m -> m "I am warning");
      Logs.err (fun m -> m "I am error");
      Logs_.with_level (Some Info) (fun () ->
          Logs.debug (fun m -> m "I am ignored debug");
          Logs.info (fun m -> m "I am info");
          Logs.warn (fun m -> m "I am warning");
          Logs.err (fun m -> m "I am error"));
      Logs.debug (fun m -> m "I am ignored debug again");
      Logs.info (fun m -> m "I am ignored info again");
      Logs.warn (fun m -> m "I am warning again");
      Logs.err (fun m -> m "I am error again"))

let test_no_logs () =
  Logs_.with_setup ~level:None (fun () ->
      Logs.debug (fun m -> m "I am ignored debug");
      Logs.info (fun m -> m "I am ignored info");
      Logs.warn (fun m -> m "I am ignored warning");
      Logs.err (fun m -> m "I am ignored error"))

let src_a = Logs.Src.create "test_a"
let src_b = Logs.Src.create "test_b"

module Log_A = (val Logs.src_log src_a : Logs.LOG)
module Log_B = (val Logs.src_log src_b : Logs.LOG)

let test_change_sources () =
  (* bug: on some platforms in CI (MacOS, Nix), the test starts as if the
     highlight_setting was Off even though it is forced to On in Test.ml
     before running the tests.
     Here, we ensure we have the same setting for all platforms. *)
  Logs_.with_setup ~highlight_setting:Off ~level:None @@ fun () ->
  (* Here's the part of the test that matters *)
  Logs_.with_level ~sources:[ "application"; "test_a" ] (Some Info) (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am A");
      Log_B.info (fun m -> m "I am hidden B");
      Logs_.with_level ~sources:[ "test_b" ] (Some Info) (fun () ->
          Logs.info (fun m -> m "I am hidden application");
          Log_A.info (fun m -> m "I am hidden A");
          Log_B.info (fun m -> m "I am B"));
      Logs.info (fun m -> m "I am application again");
      Log_A.info (fun m -> m "I am A again");
      Log_B.info (fun m -> m "I am hidden B"))

(* Testo restores existing values. Originally unset variables may be left
   set to the empty string, so use dedicated test variables. *)
let with_env = Testo.with_environment_variables

let test_with_env_restores_values () =
  let src_var = "UNIT_TEST_LOG_SRCS_RESTORE" in
  let excl_var = "UNIT_TEST_LOG_SRCS_EXCLUDE_RESTORE" in
  let check = Alcotest.(check (option string)) in
  let exception Callback_failed in
  Testutil_mock.with_setenv src_var "original" @@ fun () ->
  Testutil_mock.with_setenv excl_var "original exclude" @@ fun () ->
  let overrides = [ (src_var, "test_a"); (excl_var, "test_b") ] in
  with_env overrides (fun () ->
      check "temporary include" (Some "test_a") (Sys.getenv_opt src_var);
      check "temporary exclude" (Some "test_b") (Sys.getenv_opt excl_var));
  check "include after return" (Some "original") (Sys.getenv_opt src_var);
  check "exclude after return" (Some "original exclude")
    (Sys.getenv_opt excl_var);
  Alcotest.check_raises "callback exception propagates" Callback_failed
    (fun () -> with_env overrides (fun () -> raise Callback_failed));
  check "include after exception" (Some "original") (Sys.getenv_opt src_var);
  check "exclude after exception" (Some "original exclude")
    (Sys.getenv_opt excl_var)

let test_exclude_sources () =
  let src_var = "UNIT_TEST_LOG_SRCS" in
  let excl_var = "UNIT_TEST_LOG_SRCS_EXCLUDE" in
  with_env [ (src_var, "test_a,test_b"); (excl_var, "test_b") ] @@ fun () ->
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Info)
    ~read_srcs_from_env_vars:[ src_var ]
    ~read_exclude_srcs_from_env_vars:[ excl_var ] ~quiet_log_setup:true
    (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am A");
      Log_B.info (fun m -> m "I am excluded B"))

let test_exclude_precedence () =
  let src_var = "UNIT_TEST_LOG_SRCS_2" in
  let excl_var = "UNIT_TEST_LOG_SRCS_EXCLUDE_2" in
  with_env [ (src_var, "test_a"); (excl_var, "test_a") ] @@ fun () ->
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Info)
    ~read_srcs_from_env_vars:[ src_var ]
    ~read_exclude_srcs_from_env_vars:[ excl_var ] ~quiet_log_setup:true
    (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am excluded A"))

let test_exclude_without_include () =
  let excl_var = "UNIT_TEST_LOG_SRCS_EXCLUDE_3" in
  with_env [ (excl_var, "test_b") ] @@ fun () ->
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Info)
    ~read_srcs_from_env_vars:[ "UNIT_TEST_UNSET_VAR" ]
    ~read_exclude_srcs_from_env_vars:[ excl_var ] ~quiet_log_setup:true
    (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am hidden A");
      Log_B.info (fun m -> m "I am hidden B"))

let test_empty_include_does_not_match_all () =
  let src_var = "UNIT_TEST_LOG_SRCS_5" in
  with_env [ (src_var, "") ] @@ fun () ->
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Info)
    ~read_srcs_from_env_vars:[ src_var ] ~quiet_log_setup:true (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am hidden A");
      Log_B.info (fun m -> m "I am hidden B"))

let test_exclude_never_hides_application () =
  let src_var = "UNIT_TEST_LOG_SRCS_4" in
  let excl_var = "UNIT_TEST_LOG_SRCS_EXCLUDE_4" in
  with_env [ (src_var, ".*"); (excl_var, ".*") ] @@ fun () ->
  Logs_.with_setup ~highlight_setting:Off ~level:(Some Info)
    ~read_srcs_from_env_vars:[ src_var ]
    ~read_exclude_srcs_from_env_vars:[ excl_var ] ~quiet_log_setup:true
    (fun () ->
      Logs.info (fun m -> m "I am application");
      Log_A.info (fun m -> m "I am excluded A");
      Log_B.info (fun m -> m "I am excluded B"))

(*
   Check for the absence of the following bug:
   When switching to '~highlight_setting:Off' in some environments,
   the first log message being printed is preceded by the sequence
   ESC "[0m" which is the ansiterm sequence to clear any styling (color etc.).
   This is a big deal because it makes tests that capture and check logs
   fail randomly. Of course, it would be best if ordinary tests didn't check
   the value of logs.
*)
let test_junk_output_bug () =
  let (), capture =
    Logs_.with_setup ~highlight_setting:On ~level:(Some Warning) @@ fun () ->
    Logs.warn (fun m -> m "ignore me");
    Logs_.with_setup ~highlight_setting:Off ~level:(Some Warning) @@ fun () ->
    Testo.with_capture stderr @@ fun () -> Logs.app (fun m -> m "hello")
  in
  match capture with
  | "hello\n" -> ()
  | "\027[0mhello\n" -> Alcotest.fail "the stray ESC [0m is back!"
  | other -> Alcotest.fail (Printf.sprintf "unexpected output: %S" other)

let tests =
  [
    t "switch color" ~checked_output:(Testo.stderr ()) test_switch_color;
    t "switch level" ~checked_output:(Testo.stderr ()) test_switch_level;
    t "no logs" ~checked_output:(Testo.stderr ()) test_no_logs;
    t "change sources" ~checked_output:(Testo.stderr ()) test_change_sources;
    t "with_env restores values" test_with_env_restores_values;
    t "exclude sources" ~checked_output:(Testo.stderr ()) test_exclude_sources;
    t "exclude precedence" ~checked_output:(Testo.stderr ())
      test_exclude_precedence;
    t "exclude without include" ~checked_output:(Testo.stderr ())
      test_exclude_without_include;
    t "empty include does not match all" ~checked_output:(Testo.stderr ())
      test_empty_include_does_not_match_all;
    t "exclude never hides application" ~checked_output:(Testo.stderr ())
      test_exclude_never_hides_application;
    t "junk output bug" test_junk_output_bug;
  ]
