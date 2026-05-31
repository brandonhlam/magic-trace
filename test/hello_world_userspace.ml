open! Core
open! Async

let%expect_test "C hello world, userspace only, gcc" =
  let%map () = Perf_script.run ~trace_scope:Userspace "hello_world_userspace.perf" in
  [%expect {| |}]
;;
