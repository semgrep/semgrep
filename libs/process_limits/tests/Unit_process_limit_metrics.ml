(*
   Copyright (c) 2026 Semgrep Inc.

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public License
   version 2.1 as published by the Free Software Foundation.

   This library is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the file
   LICENSE for more details.
*)
(*
   Unit tests for Process_limit_metrics: a data point is exported right away
   only for the time limits that were exceeded, and [emit_totals] exports the
   totals of all of them.

   We install a meter provider that records the exported data points in memory.
   The totals are global, so each test uses its own time limit name and only
   looks at the points of that name.
*)

let t = Testo.create

module Proto = Opentelemetry_proto

(* (metric name, exceeded attribute if any, value) of the points exported for
   any time limit (named by the first component). *)
let captured : (string * string * bool option * int) list Atomic.t =
  Atomic.make []

let capture (metrics : Proto.Metrics.metric list) =
  metrics
  |> List.iter (fun (m : Proto.Metrics.metric) ->
      match m.data with
      | Some (Proto.Metrics.Sum { data_points; _ }) ->
          data_points
          |> List.iter (fun (dp : Proto.Metrics.number_data_point) ->
              let str k =
                dp.attributes
                |> List.find_map (fun (kv : Proto.Common.key_value) ->
                    match (kv.key = k, kv.value) with
                    | true, Some (Proto.Common.String_value s) -> Some s
                    | _ -> None)
              in
              let exceeded =
                dp.attributes
                |> List.find_map (fun (kv : Proto.Common.key_value) ->
                    match (kv.key, kv.value) with
                    | "exceeded", Some (Proto.Common.Bool_value b) -> Some b
                    | _ -> None)
              in
              let v =
                match dp.value with
                | Some (Proto.Metrics.As_int i) -> Int64.to_int i
                | Some (Proto.Metrics.As_double d) -> int_of_float d
                | None -> -1
              in
              match str "time_limit_name" with
              | Some name ->
                  Atomic.set captured
                    ((name, m.name, exceeded, v) :: Atomic.get captured)
              | None -> ())
      | _ -> ())

let with_capture f =
  Atomic.set captured [];
  let emit =
    Opentelemetry_emitter.Emitter.make ~signal_name:"metrics" ~emit:capture ()
  in
  let previous = Opentelemetry.Meter_provider.get () in
  Opentelemetry.Meter_provider.set
    { Opentelemetry.Meter.emit; clock = Opentelemetry.Clock.Main.get () };
  Common.protect
    ~finally:(fun () -> Opentelemetry.Meter_provider.set previous)
    f

(* Points exported so far for the limit [name], oldest first *)
let points name =
  Atomic.get captured |> List.rev
  |> List.filter_map (fun (n, metric, exceeded, v) ->
      if n = name then Some (metric, exceeded, v) else None)

let record ~name ~exceeded ~actual =
  Process_limit_metrics.record_time_limit
    ~info:{ Exception.name; max_duration = 1.0 }
    ~result_info:{ Exception.actual_duration = actual; exceeded }

let test_no_point_on_success () =
  with_capture (fun () ->
      record ~name:"t_ok" ~exceeded:false ~actual:0.5;
      record ~name:"t_ok" ~exceeded:false ~actual:0.5;
      Alcotest.(check int) "no points" 0 (List.length (points "t_ok")))

let test_points_on_timeout () =
  with_capture (fun () ->
      record ~name:"t_exc" ~exceeded:true ~actual:1.5;
      Alcotest.(check (list (triple string (option bool) int)))
        "count, duration (ms), overrun (ms)"
        [
          ("semgrep_scan_timeouts", Some true, 1);
          ("semgrep_scan_timeouts_duration", Some true, 1000);
          ("semgrep_scan_timeouts_overrun", None, 500);
        ]
        (points "t_exc"))

let test_emit_totals () =
  with_capture (fun () ->
      record ~name:"t_tot" ~exceeded:false ~actual:0.5;
      record ~name:"t_tot" ~exceeded:false ~actual:0.5;
      record ~name:"t_tot" ~exceeded:true ~actual:1.5;
      Atomic.set captured [];
      Process_limit_metrics.emit_totals ();
      let snapshot = points "t_tot" |> List.sort compare in
      Alcotest.(check (list (triple string (option bool) int)))
        "snapshot: counts and durations of both outcomes, overrun only for \
         exceeded"
        (List.sort compare
           [
             ("semgrep_scan_timeouts", Some false, 2);
             ("semgrep_scan_timeouts_duration", Some false, 2000);
             ("semgrep_scan_timeouts", Some true, 1);
             ("semgrep_scan_timeouts_duration", Some true, 1000);
             ("semgrep_scan_timeouts_overrun", None, 500);
           ])
        snapshot;
      (* A second snapshot gives the same values: totals are cumulative and
         [emit_totals] does not change them. *)
      Atomic.set captured [];
      Process_limit_metrics.emit_totals ();
      Alcotest.(check bool)
        "idempotent" true
        (List.sort compare (points "t_tot") = snapshot))

(* Totals are cumulative across checkpoints, and are kept per limit name. *)
let test_totals_grow_per_limit () =
  with_capture (fun () ->
      let sorted name = points name |> List.sort compare in
      let check msg name expected =
        Alcotest.(check (list (triple string (option bool) int)))
          msg
          (List.sort compare expected)
          (sorted name)
      in
      record ~name:"t_a" ~exceeded:false ~actual:0.5;
      record ~name:"t_b" ~exceeded:true ~actual:2.0;
      Atomic.set captured [];
      Process_limit_metrics.emit_totals ();
      check "first checkpoint, t_a" "t_a"
        [
          ("semgrep_scan_timeouts", Some false, 1);
          ("semgrep_scan_timeouts_duration", Some false, 1000);
        ];
      check "first checkpoint, t_b" "t_b"
        [
          ("semgrep_scan_timeouts", Some true, 1);
          ("semgrep_scan_timeouts_duration", Some true, 1000);
          ("semgrep_scan_timeouts_overrun", None, 1000);
        ];
      (* Only t_a changes between the checkpoints. *)
      record ~name:"t_a" ~exceeded:false ~actual:0.25;
      Atomic.set captured [];
      Process_limit_metrics.emit_totals ();
      check "second checkpoint, t_a grew" "t_a"
        [
          ("semgrep_scan_timeouts", Some false, 2);
          ("semgrep_scan_timeouts_duration", Some false, 2000);
        ];
      check "second checkpoint, t_b unchanged" "t_b"
        [
          ("semgrep_scan_timeouts", Some true, 1);
          ("semgrep_scan_timeouts_duration", Some true, 1000);
          ("semgrep_scan_timeouts_overrun", None, 1000);
        ])

let tests =
  Testo.categorize "process limit metrics"
    [
      t "no data point when the limit is not exceeded" test_no_point_on_success;
      t "data points when the limit is exceeded" test_points_on_timeout;
      t "emit_totals exports the totals" test_emit_totals;
      t "totals grow across checkpoints, per limit" test_totals_grow_per_limit;
    ]
