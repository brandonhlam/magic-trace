open! Core
include module type of Elf_intf

type t

val create : Filename.t -> t option

(** Extract executable code sections suitable for loading into a raw PT image.
    Returns a list of (filename, file_offset, byte_size, virtual_address) tuples.
    Tries PT_LOAD program headers first, then falls back to section headers. *)
val pt_code_sections : t -> (string * int * int * int) list

(** Resolve a virtual address to (symbol_name, symbol_start, symbol_end).
    For use when ELF virtual addresses match the actual runtime addresses
    (e.g. a statically-linked kernel). Returns [None] if no enclosing symbol found. *)
val resolve_address : t -> int -> (string * int * int) option

val addr_table : t -> Addr_table.t
val ocaml_exception_info : t -> Ocaml_exception_info.t option

(** Find function symbols matching a regex and return a map from symbol name to symbol
    suitable for asking the user to disambiguate. *)
val matching_functions : t -> Re.re -> Owee_elf.Symbol_table.Symbol.t String.Map.t

val all_symbols
  :  ?select:[ `File | `Func | `File_or_func ] (** Default [`File_or_func]. *)
  -> t
  -> (string * Owee_elf.Symbol_table.Symbol.t) list

val all_file_selections
  :  t
  -> Owee_elf.Symbol_table.Symbol.t
  -> (string * Selection.t) list

val find_symbol : t -> string -> Owee_elf.Symbol_table.Symbol.t option
val find_selection : t -> string -> Selection.t option

module Symbol_resolver : sig
  type nonrec t =
    { elf : t
    ; file_offset : int
    ; loaded_offset : int
    }

  type resolved =
    { name : string
    ; start_addr : int
    ; end_addr : int
    }

  val resolve : t -> int -> resolved option
end
