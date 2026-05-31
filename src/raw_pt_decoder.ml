open! Core

module Code_section = struct
  type t =
    { filename    : string
    ; file_offset : int
    ; size        : int
    ; vaddr       : int
    }
end

module Event_kind = struct
  type t =
    | Call
    | Return
    | Jump
    | Syscall
    | Sysret
    | Start
    | End
    | Error
  [@@deriving sexp_of]

  let of_int = function
    | 0 -> Call
    | 1 -> Return
    | 2 -> Jump
    | 3 -> Syscall
    | 4 -> Sysret
    | 5 -> Start
    | 6 -> End
    | 7 -> Error
    | n -> failwith [%string "Raw_pt_decoder: unknown event kind %{n#Int}"]
  ;;
end

module Decoded_event = struct
  type t =
    { kind   : Event_kind.t
    ; src_ip : int
    ; dst_ip : int
    ; tsc    : int
    }
  [@@deriving sexp_of]
end

(* The underlying C decoder state, managed by the finalizer in the C stubs. *)
type handle

type t = { handle : handle }

external create_stub
  :  string                            (* pt_filename *)
  -> (string * int * int * int) list   (* sections: (filename, offset, size, vaddr) *)
  -> int                               (* nom_freq *)
  -> handle
  = "magic_raw_pt_create"

external next_stub
  :  handle
  -> (int * int * int * int) option    (* kind, src_ip, dst_ip, tsc *)
  = "magic_raw_pt_next"

let create ~pt_filename ~sections ~nom_freq =
  Or_error.try_with (fun () ->
    let section_list =
      List.map sections ~f:(fun { Code_section.filename; file_offset; size; vaddr } ->
        filename, file_offset, size, vaddr)
    in
    let handle = create_stub pt_filename section_list nom_freq in
    { handle })
;;

let next t =
  match next_stub t.handle with
  | None -> None
  | Some (kind_int, src_ip, dst_ip, tsc) ->
    Some
      { Decoded_event.kind = Event_kind.of_int kind_int; src_ip; dst_ip; tsc }
;;

let destroy _t = ()
