open! Core

(** A code section to load into the PT image for instruction-level decoding. *)
module Code_section : sig
  type t =
    { filename    : string
    ; file_offset : int  (** Byte offset into the file *)
    ; size        : int  (** Byte size of the section *)
    ; vaddr       : int  (** Virtual address this section is mapped to *)
    }
end

module Event_kind : sig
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
end

module Decoded_event : sig
  type t =
    { kind   : Event_kind.t
    ; src_ip : int  (** Sign-extended 64-bit address of the branch instruction *)
    ; dst_ip : int  (** Sign-extended 64-bit address of the branch target *)
    ; tsc    : int  (** Raw TSC counter at time of event, 0 if unknown *)
    }
  [@@deriving sexp_of]
end

type t

(** Create a decoder from a raw PT binary file.
    [sections] describes the code regions the decoder can read instructions from;
    these are typically extracted from ELF LOAD segments.
    [nom_freq] is the max non-turbo ratio (TSC frequency / 100 MHz); pass 0
    if unknown (timestamps will be raw TSC ticks). *)
val create
  :  pt_filename:string
  -> sections:Code_section.t list
  -> nom_freq:int
  -> t Or_error.t

(** Return the next decoded branch/control-flow event, or [None] at end of trace. *)
val next : t -> Decoded_event.t option

val destroy : t -> unit
