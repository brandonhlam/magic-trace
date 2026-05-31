open! Core

(* In the raw-PT decode flow there is no perf timestamp to map back to wall clock.
   We return the Unix epoch so that the trace writer has a valid base time; the
   actual relative timestamps inside the trace are what matters for visualisation. *)
let time_ns_of_boot_in_perf_time () = Time_ns.epoch
