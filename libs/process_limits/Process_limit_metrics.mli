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
val record_time_limit :
  info:Exception.timeout_info ->
  result_info:Exception.timeout_result_info ->
  unit
(** [record_time_limit ~info ~result_info] records metrics on if a time limit was
    exceeded, how long we spent, and which function set it. Only the calls that exceeded
    their limit emit data points right away (there can be hundreds of thousands
    of calls); see [emit_totals] for the rest. *)

val emit_totals : unit -> unit
(** [emit_totals ()] emits the current totals of all the time limits seen so
    far (exceeded or not). Call it at points of the scan where an up-to-date
    snapshot is useful, e.g. at the end of a phase, so that the totals of calls
    that did not time out are reported too.

    It only covers the current process. Totals accumulated in forked worker
    processes (parmap) are not visible to the parent, so they are not reported
    (nor are metrics exported from those workers, as telemetry is disabled in
    them). *)
