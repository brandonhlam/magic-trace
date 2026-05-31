open! Core
open! Async

(* Generated as per this program:

   {[
     exception Test

     let[@inline never] foo () = ()

     let[@inline never] rec raise_after = function
       | 0 -> raise Test
       | n -> 1 + raise_after (n - 1)
     ;;

     let () =
       while true do
         let _ =
           try raise_after 20 with
           | Test -> 0
         in
         for i = 0 to 1000000 do
           Sys.opaque_identity ()
         done;
         ()
       done
     ;;
   ]}
*)

let%expect_test "A raise_notrace OCaml exception" =
  let ocaml_exception_info =
    Magic_trace_lib.Ocaml_exception_info.create
      ~entertraps:[| 0x411030L |]
      ~pushtraps:[| 0x41100bL |]
      ~poptraps:[| 0x411026L |]
  in
  let%map () =
    Perf_script.run ~ocaml_exception_info ~trace_scope:Userspace "ocaml_exceptions.perf"
  in
  [%expect {| |}]
;;

let%expect_test "a corner case where a call doesn't return directly into a poptrap" =
  let ocaml_exception_info =
    Magic_trace_lib.Ocaml_exception_info.create
      ~entertraps:[| 0xffffffL (* not used *) |]
      ~pushtraps:[| 0xcb457dL |]
      ~poptraps:[| 0xcb459cL |]
  in
  let%map () =
    Perf_script.run
      ~ocaml_exception_info
      ~trace_scope:Userspace
      "ocaml_exceptions_poptrap_corner_case.perf"
  in
  [%expect {| |}]
;;

let%expect_test "the same test case above, as if there was no exception block" =
  let ocaml_exception_info =
    Magic_trace_lib.Ocaml_exception_info.create
      ~entertraps:[||]
      ~pushtraps:[||]
      ~poptraps:[||]
  in
  let%map () =
    Perf_script.run
      ~ocaml_exception_info
      ~trace_scope:Userspace
      "ocaml_exceptions_poptrap_corner_case.perf"
  in
  [%expect {| |}]
;;
