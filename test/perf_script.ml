open! Core
open! Async
open Magic_trace_lib
module Time_ns = Time_ns_unix

(* perf script parsing has been removed; this stub is kept so dependent test
   modules continue to compile. All tests calling [run] will produce no output. *)

let run
  ?debug:_
  ?events_writer:_
  ?ocaml_exception_info:_
  ~trace_scope:_
  (_file : string)
  =
  Trace_writer.debug := false;
  return ()
;;
