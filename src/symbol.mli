open! Core

type t =
  | From_perf of string
  | Unknown
  | Untraced
  | Returned
  | Syscall
[@@deriving sexp, compare, equal, bin_io, hash]

val display_name : t -> string
