open! Core
open! Async

let%expect_test "an mcall/gogo pair from a small go program" =
  let%map () = Perf_script.run ~trace_scope:Userspace "simple_gogo.perf" in
  [%expect {| |}]
;;
