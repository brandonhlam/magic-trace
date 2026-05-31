open! Core
open! Async

let%expect_test "A raise_notrace OCaml exception" =
  let%map () = Perf_script.run ~trace_scope:Userspace "ocaml_demo_sampling.perf" in
  [%expect {| |}]
;;
