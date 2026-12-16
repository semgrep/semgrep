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
   Unit tests for the GC alarm-based timeouts of Time_limit.
*)

let t = Testo.create

(* Allocate and finish major GC cycles until the timeout fires. *)
let rec spin_until_timeout () =
  Gc.full_major ();
  spin_until_timeout ()

let test_timeout () =
  match Time_limit.set_timeout ~name:"test" 0.01 spin_until_timeout with
  | None -> ()
  | Some _ -> assert false

(*
   The deadline passes while the guarded fiber is suspended, and the GC alarm
   then runs while a sibling fiber is running. The Timeout must not be raised
   in the sibling fiber (or in the eio scheduler), where it would escape the
   guard of [set_timeout]; it must be raised once the guarded fiber runs
   again.
*)
let test_timeout_while_suspended () =
  Eio_main.run @@ fun _env ->
  let resumed, resume = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let res =
    Time_limit.set_timeout ~name:"test" 0.01 (fun () ->
        Eio.Fiber.fork ~sw (fun () ->
            (* The guarded fiber is now suspended, waiting for us. *)
            Unix.sleepf 0.05;
            (* Run the GC alarm in this fiber, past the deadline. *)
            Gc.full_major ();
            Gc.full_major ();
            Eio.Promise.resolve resume ());
        Eio.Promise.await resumed;
        spin_until_timeout ())
  in
  match res with
  | None -> ()
  | Some _ -> assert false

let elapsed_since start_ns =
  Int64.to_float (Int64.sub (Mtime_clock.elapsed_ns ()) start_ns) *. 1e-9

let test_poll_timeout_tight_loop_no_gc () =
  (* Tight non-allocating loop: verify [Time_limit.check_timeout] triggers the
     timeout promptly while zero major GC cycles occur (CODE-10349). *)
  Gc.full_major ();
  let gc_before = Gc.quick_stat () in
  let t0 = Mtime_clock.elapsed_ns () in
  let rec spin n =
    Time_limit.check_timeout ();
    spin (n + 1)
  in
  let res =
    Time_limit.set_timeout ~name:"tight_loop_poll" 0.05 (fun () -> spin 0)
  in
  let elapsed = elapsed_since t0 in
  let gc_after = Gc.quick_stat () in
  (match res with
  | None -> ()
  | Some _ -> Alcotest.fail "expected timeout");
  Alcotest.(check int)
    "no major GC cycles during non-allocating tight loop"
    gc_before.major_collections gc_after.major_collections;
  if Float.compare elapsed 0.5 > 0 then
    Alcotest.failf "expected prompt timeout (<0.5s), took %.3fs" elapsed

type scannable_node = {
  id : int;
  pair : int * int;
  next : scannable_node option;
}

let build_scannable_graph ~chains ~chain_len =
  Array.init chains (fun c ->
      let rec build i acc =
        if i = 0 then acc
        else
          let node = { id = (c * chain_len) + i; pair = (i, c); next = acc } in
          build (i - 1) (Some node)
      in
      build chain_len None)

let test_poll_timeout_scannable_heap_minor_gc () =
  (* Hold a real scannable live pointer graph (~64 MB of boxed records/tuples)
     promoted to the major heap, then rapidly allocate short-lived minor-heap
     garbage while retaining a tiny fraction in a ring buffer. This mirrors
     production scans (CODE-10349): substantial minor GC activity occurs while
     major GC cycles do not finish, yet [Time_limit.check_timeout] fires
     promptly. *)
  let live_graph = build_scannable_graph ~chains:200 ~chain_len:5_000 in
  Gc.full_major ();
  let gc_before = Gc.quick_stat () in
  let ring = Array.make 1024 None in
  let t0 = Mtime_clock.elapsed_ns () in
  let rec work i =
    Time_limit.check_timeout ();
    (* Allocate short-lived minor-heap garbage on every iteration. *)
    let tmp = (i, i + 1, (i + 2, i + 3), [ i; i + 1; i + 2 ]) in
    (* Retain a small fraction (~1/256) so some objects survive minor GC. *)
    if Int.equal (i land 0xFF) 0 then ring.((i lsr 8) land 0x3FF) <- Some tmp;
    ignore (Sys.opaque_identity tmp);
    work (i + 1)
  in
  let res =
    Time_limit.set_timeout ~name:"scannable_heap_minor_gc_poll" 0.05 (fun () ->
        work 0)
  in
  let elapsed = elapsed_since t0 in
  let gc_after = Gc.quick_stat () in
  ignore (Sys.opaque_identity live_graph);
  ignore (Sys.opaque_identity ring);
  let minor_delta = gc_after.minor_collections - gc_before.minor_collections in
  let major_delta = gc_after.major_collections - gc_before.major_collections in
  (match res with
  | None -> ()
  | Some _ -> Alcotest.fail "expected timeout");
  if minor_delta < 10 then
    Alcotest.failf "expected >= 10 minor collections, observed %d" minor_delta;
  if major_delta > 1 then
    Alcotest.failf
      "expected major GC not to advance significantly (<= 1), observed %d"
      major_delta;
  if Float.compare elapsed 0.5 > 0 then
    Alcotest.failf "expected prompt timeout (<0.5s), took %.3fs" elapsed

let test_poll_timeout_while_suspended () =
  Eio_main.run @@ fun _env ->
  let resumed, resume = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let res =
    Time_limit.set_timeout ~name:"poll_suspended" 0.01 (fun () ->
        Eio.Fiber.fork ~sw (fun () ->
            Unix.sleepf 0.05;
            (* Polling in a sibling fiber past the deadline must not raise on
               the sibling stack. *)
            for _ = 1 to 1024 do
              Time_limit.check_timeout ()
            done;
            Eio.Promise.resolve resume ());
        Eio.Promise.await resumed;
        let rec spin () =
          Time_limit.check_timeout ();
          spin ()
        in
        spin ())
  in
  match res with
  | None -> ()
  | Some _ -> assert false

let tests =
  Testo.categorize "time limits"
    [
      t "gc alarm timeout" test_timeout;
      t "gc alarm timeout while suspended" test_timeout_while_suspended;
      t "cooperative poll timeout in tight loop without major GC"
        test_poll_timeout_tight_loop_no_gc;
      t "cooperative poll timeout under scannable heap with minor GC"
        test_poll_timeout_scannable_heap_minor_gc;
      t "cooperative poll timeout while suspended"
        test_poll_timeout_while_suspended;
    ]
