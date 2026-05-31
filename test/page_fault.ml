open! Core
open! Async

let%expect_test "A page fault during demo.c" =
  let%map () = Perf_script.run ~trace_scope:Userspace_and_kernel "page_fault.perf" in
  [%expect {| |}]
;;
