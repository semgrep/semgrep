(* Yoann Padioleau, Martin Jambon
 *
 * Copyright (C) 1998-2023 Yoann Padioleau
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file license.txt.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * license.txt for more details.
 *)
open Common
module Log = Log_process_limits.Log

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* A timeout exception with accompanying debug information:
   - a descriptive name
   - the time limit
     The mli interface makes this type private to help prevent unsafe uses of
     the exception. The type is actually defined in the commons compilation
     unit to allow logging to not treat it a an error.
*)
type timeout_info = Exception.timeout_info
type timeout_result_info = Exception.timeout_result_info

exception Timeout = Exception.Timeout

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)
let string_of_timeout_info { Exception.name; max_duration } =
  spf "%s:%g" name max_duration

(* Only used in non multicore settings *)
(* nosemgrep: no-ref-declarations-at-top-scope *)

(* We use a per domain check since these alarms are per domain if using the gc
   based alarm *)
let current_timer = Domain.DLS.new_key (fun () -> None)
let set_timer timer = Domain.DLS.set current_timer (Some timer)
let clear_timer () = Domain.DLS.set current_timer None

(* Number of [check_timeout] calls between monotonic clock reads.
   Empirically chosen from a stride sweep over N in {16..4096} under
   ocamlopt -O3 with [Mtime_clock.elapsed_ns]:
   - N <= 128 incurs steep amortized clock overhead (+0.32 to +2.81 ns/call).
   - N = 256 sits at the knee of the curve (~1.87 ns/call total, only ~0.17 ns
     above the N=4096 asymptote of ~1.70 ns/call).
   - N >= 512 saves < 0.17 ns/call while multiplying worst-case lag 2x-16x in
     heavier loops such as [Dataflow_core.fixpoint_worker]. *)
let check_stride = 256

(* Convert a timeout duration in seconds to unsigned nanoseconds, clamping
   non-positive/NaN values to 0 and huge/infinite values to ~126 years to
   avoid int64 conversion overflow. *)
let ns_of_seconds s =
  if Float.is_nan s || Float.compare s 0. <= 0 then 0L
  else if Float.compare s 4.0e9 >= 0 then 4_000_000_000_000_000_000L
  else Int64.of_float (s *. 1e9)

(* Saturating unsigned 64-bit addition so [start_ns + duration_ns] never wraps
   around past [0xFFFF_FFFF_FFFF_FFFFL]. *)
let uadd_saturating a b =
  if Int64.unsigned_compare (Int64.sub Int64.minus_one a) b < 0 then
    Int64.minus_one
  else Int64.add a b

let elapsed_seconds start_ns now_ns =
  Int64.to_float (Int64.sub now_ns start_ns) *. 1e-9

(* Per-domain mutable deadline state, pre-allocated once so neither
   [set_timeout] nor [check_timeout] allocates on the hot path (CODE-10349).

   [remaining] counts down from [check_stride] when [active] is true, and is
   held at [max_int] when inactive so [check_timeout] stays branchless except
   for the single [r <= 0] check. Padded to 16 words (1 header + 15 fields =
   128 B) to prevent false sharing across domains on both 64 B (x86_64) and
   128 B (Apple Silicon) L1 cache lines. *)
type deadline_state = {
  mutable remaining : int;
  mutable active : bool;
  mutable deadline_ns : int64;
  mutable start_ns : int64;
  mutable guarded_stack : int;
  mutable info : timeout_info;
  _pad0 : int;
  _pad1 : int;
  _pad2 : int;
  _pad3 : int;
  _pad4 : int;
  _pad5 : int;
  _pad6 : int;
  _pad7 : int;
  _pad8 : int;
}
[@@warning "-69"]

let dummy_info : timeout_info = { Exception.name = ""; max_duration = 0.0 }

let make_deadline_state () =
  {
    remaining = max_int;
    active = false;
    deadline_ns = 0L;
    start_ns = 0L;
    guarded_stack = 0;
    info = dummy_info;
    _pad0 = 0;
    _pad1 = 0;
    _pad2 = 0;
    _pad3 = 0;
    _pad4 = 0;
    _pad5 = 0;
    _pad6 = 0;
    _pad7 = 0;
    _pad8 = 0;
  }

(* Fast path indexes a pre-allocated table by [Domain.self_index ()] to avoid
   [Domain.DLS.get]'s array-length, float-array-tag, and option checks on every
   poll, with a [Domain.DLS] fallback if more than 128 domains run at once. *)
let max_fast_domains = 128

let deadline_slots : deadline_state array =
  Array.init max_fast_domains (fun _ -> make_deadline_state ())

let fallback_deadline : deadline_state Domain.DLS.key =
  Domain.DLS.new_key make_deadline_state

let[@inline always] current_deadline_state () =
  let idx = Domain.self_index () in
  if idx < max_fast_domains then Array.unsafe_get deadline_slots idx
  else Domain.DLS.get fallback_deadline

let activate_deadline d ~info ~start_ns ~deadline_ns ~guarded_stack =
  d.info <- info;
  d.start_ns <- start_ns;
  d.deadline_ns <- deadline_ns;
  d.guarded_stack <- guarded_stack;
  d.active <- true;
  d.remaining <- check_stride

let deactivate_deadline d =
  d.active <- false;
  d.remaining <- max_int;
  d.info <- dummy_info

(* Used only in unix/signal based timeouts *)
(* it seems that the toplevel block such signals, even with this explicit
 *  command :(
 *  let _ = Unix.sigprocmask Unix.SIG_UNBLOCK [Sys.sigalrm]
 *)

(* could be in Control section *)

let clear_timer_unix () =
  clear_timer ();
  Unix.setitimer Unix.ITIMER_REAL { Unix.it_value = 0.; it_interval = 0. }
  |> ignore

let set_timer_unix max_duration () info =
  set_timer info;
  Unix.setitimer Unix.ITIMER_REAL
    { Unix.it_value = max_duration; it_interval = 0. }
  |> ignore

let set_timer_gc_based = set_timer
let clear_timer_gc_based = clear_timer

let mk_raise_timeout info start_ns now_ns =
  let actual_duration = elapsed_seconds start_ns now_ns in
  let result_info = { Exception.actual_duration; exceeded = true } in

  raise (Timeout (info, result_info))

(* [timed_computation_and_clear_timer info max_duration f] is the
   pair [(timed_f, clear_timer)], where

   - [timed_f ()] runs the computation [f], limited by a timelimit that
     is at least of [max_duration]
   - [clear_time ()] will clear the timeout

   The timeout mechanism is selected based on the platform. As of OCaml 5.3,
   support for signals is missing on Windows. Additionally, when using
   multicore, signalsa are delivered to arbitrary domains, making this approach
   unreliable. See gc_alarm_timed_computation_and_clear_timer for how we do
   timeouts when using multicore or on windows
*)
let timed_computation_and_clear_timer info max_duration f :
    (unit -> 'a option * Exception.timeout_result_info) * (unit -> unit) =
  (* We're on a posix compatible system *)
  let clear_timer () = clear_timer_unix () in
  let timed_computation () =
    let start_ns = Mtime_clock.elapsed_ns () in
    Sys.set_signal Sys.sigalrm
      (Sys.Signal_handle
         (fun _ -> mk_raise_timeout info start_ns (Mtime_clock.elapsed_ns ())));
    set_timer_unix max_duration () info;
    let x = f () in
    clear_timer ();
    let actual_duration =
      elapsed_seconds start_ns (Mtime_clock.elapsed_ns ())
    in
    let result_info = { Exception.actual_duration; exceeded = false } in
    (Some x, result_info)
  in
  (timed_computation, clear_timer)

(* Id of the stack (fiber) the current domain is running on, unique for the
   lifetime of the stack. See Time_limit_stubs.c. *)
external current_stack_id : unit -> int = "semgrep_current_stack_id" [@@noalloc]

(* If we can't use signals we set a gc alarm, since it is checked pretty
   regularly, and we can raise exceptions there.

   As with any asynchronous exception, the alarm raises at whatever point the
   domain happens to be executing, so we must make sure that this point is
   inside the [try ... with Timeout] of [set_timeout]. With eio, this is not a
   given: the guarded computation runs in a fiber that regularly suspends
   into the eio scheduler (e.g. [Lazy_safe.force] performs an effect every
   time), and the domain can also run other fibers in the meantime. A Timeout
   raised there would escape the guard and tear down the scheduler, which
   used to abort whole scans (CODE-9810).

   So the alarm only raises if the domain is currently running on the stack
   that called [set_timeout]. Otherwise it does nothing, and since GC alarms
   run at the end of every major cycle, a later run raises the Timeout once
   the guarded computation is running again. The check is exact because the
   domain can only switch stacks through effect operations, which never
   happen inside the alarm. The downside is that a computation is not
   interrupted while it runs on another stack: while it is suspended, while
   it waits for fibers it forked, or while it runs under an effect handler
   installed inside the guard (we don't install any such handlers ourselves).

   NOTE: we do NOT use the memprof profiler, since memprof profilers are
   exclusive, so if we did do that then we couldn't use it for anything else.
 *)
let gc_alarm_timed_computation_and_clear_timer info max_duration f :
    (unit -> 'a option * Exception.timeout_result_info) * (unit -> unit) =
  let start_ns = Mtime_clock.elapsed_ns () in
  let deadline_ns = uadd_saturating start_ns (ns_of_seconds max_duration) in
  let started = Atomic.make false in
  (* This is the stack [set_timeout] runs the computation on. *)
  let guarded_stack = current_stack_id () in
  let d = current_deadline_state () in
  let alarm () =
    if Atomic.get started then
      let now_ns = Mtime_clock.elapsed_ns () in
      if
        Int64.unsigned_compare now_ns deadline_ns > 0
        && Int.equal (current_stack_id ()) guarded_stack
      then mk_raise_timeout info start_ns now_ns
  in
  let gc_alarm = Gc.create_alarm alarm in
  set_timer_gc_based info;
  let clear_timer () =
    deactivate_deadline d;
    Gc.delete_alarm gc_alarm;
    clear_timer_gc_based ()
  in
  let timed_computation () =
    let f' () =
      Common.protect
        ~finally:(fun () ->
          (* SAFETY (exit ordering):
             1. [Atomic.set started false] runs first to immediately disarm
                the asynchronous [Gc.create_alarm] callback, which can fire at
                any allocation/poll point.
             2. [deactivate_deadline d] runs second. Between (1) and (2),
                [started] is already [false] (not [true]) and [d] is strictly
                domain-local; neither [Atomic.set] nor [deactivate_deadline]
                performs an Eio effect or calls [check_timeout], so nothing on
                this domain can observe the active cooperative deadline before
                it is cleared. [clear_timer] also calls [deactivate_deadline]
                as defense-in-depth. *)
          Atomic.set started false;
          deactivate_deadline d)
        (fun () ->
          (* SAFETY (enter ordering):
             Both mechanisms are armed inside [Common.protect] (which runs
             inside [set_timeout]'s [try ... with Timeout]), guaranteeing
             neither can fire before the handler is installed and both are
             always disarmed by [~finally].
             [activate_deadline d] runs before [Atomic.set started true] so
             the cooperative state is fully initialized before the async GC
             alarm can fire, and [activate_deadline] neither allocates nor
             calls [check_timeout] nor yields an Eio effect. *)
          activate_deadline d ~info ~start_ns ~deadline_ns ~guarded_stack;
          Atomic.set started true;
          f ())
    in
    let x = f' () in
    clear_timer ();
    let actual_duration =
      elapsed_seconds start_ns (Mtime_clock.elapsed_ns ())
    in
    let result_info = { Exception.actual_duration; exceeded = false } in
    (Some x, result_info)
  in
  (timed_computation, clear_timer)

let[@inline never] check_deadline_slow (d : deadline_state) =
  if not d.active then d.remaining <- max_int
  else (
    d.remaining <- check_stride;
    let now_ns = Mtime_clock.elapsed_ns () in
    if
      Int64.unsigned_compare now_ns d.deadline_ns > 0
      && Int.equal (current_stack_id ()) d.guarded_stack
    then mk_raise_timeout d.info d.start_ns now_ns)

let[@inline never] check_deadline_slow_fallback () =
  let d = Domain.DLS.get fallback_deadline in
  let r = d.remaining - 1 in
  d.remaining <- r;
  if r <= 0 then check_deadline_slow d

let[@inline always] check_timeout () =
  let idx = Domain.self_index () in
  if idx < max_fast_domains then (
    let d = Array.unsafe_get deadline_slots idx in
    let r = d.remaining - 1 in
    d.remaining <- r;
    if r <= 0 then check_deadline_slow d)
  else check_deadline_slow_fallback ()

(*
   This is tricky stuff.

   We have to make sure that timeout is not intercepted before here, so
   avoid exn handle such as try (...) with _ -> cos timeout will not bubble up
   enough. In such case, add a case before such as
   with Timeout -> raise Timeout | _ -> ...

  question: can we have a signal and so exn when in a exn handler ?
*)
let set_timeout ~name ?(sigalrm = false) max_duration f =
  let info = { Exception.name; max_duration } in

  (* Use the old SIGALRM-based timeout mechanism. *)
  (match Domain.DLS.get current_timer with
  | None -> ()
  | Some { Exception.name = running_name; max_duration = running_val } ->
      invalid_arg
        (spf
           "Time_limit.set_timeout: cannot set a timeout %S of %g seconds. A \
            timer for %S of %g seconds is still running."
           name max_duration running_name running_val));
  let timed_f, clear_timer =
    let use_gc_alarm = not sigalrm in
    let res =
      if use_gc_alarm || Sys.win32 then
        gc_alarm_timed_computation_and_clear_timer info max_duration f
      else timed_computation_and_clear_timer info max_duration f
    in
    res
  in
  try
    let res, result_info = timed_f () in
    Process_limit_metrics.record_time_limit ~info ~result_info;
    res
  with
  | Timeout (info, result_info) ->
      Process_limit_metrics.record_time_limit ~info ~result_info;
      clear_timer ();
      Log.warn (fun m -> m "%S timeout at %g s (we abort)" name max_duration);
      None
  | exn ->
      let e = Exception.catch exn in
      (* It's important to disable the alarm before relaunching the exn,
             otherwise the alarm is still running.

             robust?: and if alarm launched after the log (...) ?
             Maybe signals are disabled when process an exception handler ?
          *)
      clear_timer ();
      Log.err (fun m -> m "exn while in set_timeout");
      Exception.reraise e

let set_timeout_opt ~name ?sigalrm time_limit f =
  match time_limit with
  | None -> Some (f ())
  | Some x -> set_timeout ~name ?sigalrm x f
