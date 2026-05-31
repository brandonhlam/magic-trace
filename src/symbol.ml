open! Core

type t =
  | From_perf of string
  | Unknown
  | Untraced
  | Returned
  | Syscall
[@@deriving sexp, compare, bin_io, hash, equal]

let display_name = function
  | Unknown -> "[unknown]"
  | Untraced -> "[untraced]"
  | Returned -> "[returned]"
  | Syscall -> "[syscall]"
  | From_perf name -> name
;;
