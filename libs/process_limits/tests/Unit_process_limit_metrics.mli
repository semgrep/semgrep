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
   Unit tests for [Process_limit_metrics], the timeout metrics exported over
   OpenTelemetry. They check, with an in-memory meter, that data points are
   exported right away only for exceeded time limits, and that [emit_totals]
   exports the cumulative totals of every time limit.
*)

val tests : Testo.t list
(** The tests of this module, to be registered in the test suite. *)
