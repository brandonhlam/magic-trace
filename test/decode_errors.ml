open! Core
open! Async

let%expect_test "decode error during memmove" =
  let%map () = Perf_script.run ~trace_scope:Userspace "memmove_decode_error.perf" in
  [%expect {| |}]
;;

let%expect_test "decode error during rust B-tree rebalance" =
  let%map () =
    Perf_script.run ~trace_scope:Userspace "btree_rebalance_decode_error.perf"
  in
  [%expect {| |}]
;;
