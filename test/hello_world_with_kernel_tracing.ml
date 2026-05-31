open! Core
open! Async

let%expect_test "C hello world with kernel tracing" =
  let%map () =
    Perf_script.run
      ~trace_scope:Userspace_and_kernel
      "hello_world_with_kernel_tracing.perf"
  in
  [%expect {| |}]
;;
