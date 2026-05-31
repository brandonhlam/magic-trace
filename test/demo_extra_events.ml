open! Core
open! Async

let%expect_test "C Demo with sampling including new extra events" =
  let%map () =
    Perf_script.run
      ~trace_scope:Userspace
      "demo_sampling_with_branch_misses_and_cache_misses.perf"
  in
  [%expect {| |}]
;;

let%expect_test "C Demo with sampled branch misses and cache misses" =
  let%map () =
    Perf_script.run ~trace_scope:Userspace "demo_with_branch_misses_and_cache_misses.perf"
  in
  [%expect {| |}]
;;

let%expect_test "C Demo which also traces branch misses" =
  let%map () = Perf_script.run ~trace_scope:Userspace "demo_with_branch_misses.perf" in
  [%expect {| |}]
;;
