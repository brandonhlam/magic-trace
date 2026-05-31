(** Decodes raw Intel Processor Trace data into Fuchsia Trace Format. *)

open! Core
open! Async

module Null_writer : Trace_writer_intf.S_trace = struct
  type thread = unit

  let allocate_pid ~name:_ = 0
  let allocate_thread ~pid:_ ~name:_ = ()
  let write_duration_begin ?category:_ () ~args:_ ~thread:_ ~name:_ ~time:_ : unit = ()
  let write_duration_end ?category:_ () ~args:_ ~thread:_ ~name:_ ~time:_ : unit = ()
  let write_duration_complete ~args:_ ~thread:_ ~name:_ ~time:_ ~time_end:_ : unit = ()
  let write_duration_instant ~args:_ ~thread:_ ~name:_ ~time:_ : unit = ()
  let write_counter ~args:_ ~thread:_ ~name:_ ~time:_ : unit = ()
end

let write_trace_from_events
  ?ocaml_exception_info
  ~events_writer
  ~writer
  ~print_events
  ~trace_scope
  ~debug_info
  ~events
  ~close_result
  ()
  =
  (* Normalize to earliest event = 0 to avoid Perfetto rounding issues *)
  let%bind.Deferred earliest_time =
    let events = List.hd_exn events in
    let%map.Deferred _wait_for_first = Pipe.values_available events in
    match Pipe.peek events |> Option.map ~f:Event.With_write_info.event with
    | Some (Ok earliest) -> earliest.time
    | None | Some (Error _) -> Time_ns.Span.zero
  in
  let events =
    if print_events
    then
      List.map events ~f:(fun events ->
        Pipe.map events ~f:(fun event ->
          Core.print_s ~mach:() (Event.With_write_info.event event |> Event.sexp_of_t);
          event))
    else events
  in
  let trace =
    let%map.Option writer in
    let base_time =
      Time_ns.add (Boot_time.time_ns_of_boot_in_perf_time ()) earliest_time
    in
    Tracing.Trace.Expert.create ~base_time:(Some base_time) writer
  in
  let (module Trace_writer : Trace_writer_implementation_intf.S) =
    if Env_vars.use_new_trace_writer
    then (module New_trace_writer)
    else (module Trace_writer)
  in
  let writer =
    match trace with
    | Some trace ->
      Trace_writer.create
        ~trace_scope
        ~debug_info
        ~ocaml_exception_info
        ~earliest_time
        ~annotate_inferred_start_times:Env_vars.debug
        trace
    | None ->
      Trace_writer.create_expert
        ~trace_scope
        ~debug_info
        ~ocaml_exception_info
        ~earliest_time
        ~annotate_inferred_start_times:Env_vars.debug
        (module Null_writer)
  in
  (match events_writer with
   | Some Tracing_tool_output.{ format = Sexp; writer = w; _ } ->
     Writer.write_line w "(V5 ("
   | Some Tracing_tool_output.{ format = Binio; writer = w; _ } ->
     let shape =
       Bin_prot.Shape.(
         eval_to_digest Trace_writer.Event_and_callstack.bin_shape_t
         |> Digest.to_md5
         |> Md5.to_binary)
     in
     Async.Writer.write w shape
   | _ -> ());
  let last_index = ref (-1) in
  let process_event index (ev : Event.With_write_info.t) =
    if not (index = !last_index)
    then (
      match ev.event with
      | Ok { data = Trace _; _ } | Ok { data = Stacktrace_sample _; _ } ->
        (match%optional.Time_ns_unix.Span.Option Event.time ev.event with
         | None -> Trace_writer.end_of_trace writer
         | Some to_time -> Trace_writer.end_of_trace ~to_time writer);
        last_index := index
      | Ok { data = Event_sample _; _ } | Ok { data = Power _; _ } | Error _ -> ());
    Trace_writer.write_event writer ?events_writer ev
  in
  let%bind () =
    Deferred.List.iteri events ~how:`Sequential ~f:(fun index events ->
      Pipe.iter_without_pushback events ~f:(process_event index))
  in
  (match events_writer with
   | Some Tracing_tool_output.{ format = Sexp; writer = w; _ } -> Writer.write_line w "))"
   | _ -> ());
  Trace_writer.finalize writer;
  Option.iter trace ~f:(fun trace -> Tracing.Trace.close trace);
  close_result
;;

let get_events_and_close_result ~decode_events ~range_symbols =
  let open Deferred.Or_error.Let_syntax in
  match range_symbols with
  | None ->
    let%map { Decode_result.events; close_result } = decode_events () in
    ( List.map events ~f:(fun events ->
        Pipe.map events ~f:(fun event ->
          Event.With_write_info.create ~should_write:true event))
    , close_result )
  | Some range_symbols ->
    For_range.decode_events_and_annotate ~decode_events ~range_symbols
;;

(* Convert a raw decoded PT event into a magic-trace Event.t, using the provided
   ELF symbol resolvers to look up symbol names for addresses.
   Each resolver is paired with its load offset: runtime_addr = elf_addr + load_offset. *)
let make_location ~resolvers ip =
  let ip64 = Int64.of_int ip in
  let symbol, symbol_offset =
    match
      List.find_map resolvers ~f:(fun (elf, load_offset) ->
        match Elf.resolve_address elf (ip - load_offset) with
        | None -> None
        | Some (name, elf_start, _elf_end) -> Some (name, elf_start + load_offset))
    with
    | Some (name, runtime_start) -> Symbol.From_perf name, ip - runtime_start
    | None -> Symbol.Unknown, 0
  in
  { Event.Location.instruction_pointer = ip64; symbol; symbol_offset; dso = Null }
;;

(** Convert raw TSC ticks to nanoseconds.
    If [nom_freq] > 0: ns = tsc * 10 / nom_freq  (nom_freq is in units of 100 MHz).
    If [nom_freq] = 0: treat tsc as nanoseconds directly. *)
let tsc_to_span ~nom_freq tsc =
  let ns = if nom_freq > 0 then tsc * 10 / nom_freq else tsc in
  Time_ns.Span.of_int_ns ns
;;

let decode_raw_pt_to_events ~pt_filename ~elfs ~nom_freq ~pid ~tid =
  let open Deferred.Or_error.Let_syntax in
  let sections =
    List.concat_map elfs ~f:(fun (elf, load_offset) ->
      List.map (Elf.pt_code_sections elf) ~f:(fun (filename, offset, size, vaddr) ->
        { Raw_pt_decoder.Code_section.filename
        ; file_offset = offset
        ; size
        ; vaddr = vaddr + load_offset
        }))
  in
  let%bind decoder =
    Deferred.return (Raw_pt_decoder.create ~pt_filename ~sections ~nom_freq)
  in
  let thread : Event.Thread.t = { pid = Some pid; tid = Some tid } in
  let last_tsc = ref 0 in
  let events =
    Pipe.create_reader ~close_on_exception:true (fun writer ->
      Deferred.repeat_until_finished () (fun () ->
        match Raw_pt_decoder.next decoder with
        | None ->
          Raw_pt_decoder.destroy decoder;
          Deferred.return (`Finished ())
        | Some ({ Raw_pt_decoder.Decoded_event.kind; src_ip; dst_ip; tsc } as _ev) ->
          let tsc = if tsc <> 0 then tsc else !last_tsc in
          last_tsc := tsc;
          let time = tsc_to_span ~nom_freq tsc in
          let module EK = Raw_pt_decoder.Event_kind in
          (match kind with
           | EK.Error ->
             let err : Event.Decode_error.t =
               { thread
               ; time = Time_ns_unix.Span.Option.some time
               ; instruction_pointer = Some (Int64.of_int src_ip)
               ; message = "PT decode error"
               }
             in
             Pipe.write_without_pushback writer (Result.Error err)
           | EK.Start | EK.End -> ()
           | EK.Call | EK.Return | EK.Jump | EK.Syscall | EK.Sysret ->
             let event_kind =
               match kind with
               | EK.Call -> Event.Kind.Call
               | EK.Return -> Event.Kind.Return
               | EK.Jump -> Event.Kind.Jump
               | EK.Syscall -> Event.Kind.Syscall
               | EK.Sysret -> Event.Kind.Sysret
               | _ -> assert false
             in
             let src = make_location ~resolvers:elfs src_ip in
             let dst = make_location ~resolvers:elfs dst_ip in
             let data =
               Event.Ok.Data.Trace
                 { kind = Some event_kind; src; dst; trace_state_change = None }
             in
             let ok : Event.Ok.t = { thread; time; data; in_transaction = false } in
             Pipe.write_without_pushback writer (Result.Ok ok));
          Deferred.return (`Repeat ())))
  in
  let close_result = Deferred.Or_error.return () in
  return { Decode_result.events = [ events ]; close_result }
;;

let debug_flag flag = if Env_vars.debug then flag else Command.Param.return false

let debug_print_perf_commands =
  let open Command.Param in
  flag "-z-print-perf-commands" no_arg ~doc:"Print decode commands when they're executed."
  |> debug_flag
;;

(* Parse "path[@hex_offset]".  The offset (optional) is the load-address delta:
   runtime_addr = elf_addr + offset.  Useful when a binary was linked at one base
   address but loaded at another (KASLR, custom loader, etc.).
   Examples:  vmlinux  |  vmlinux@0xfffffe0000000000  |  module.ko@0x1234000 *)
let executable_arg_type =
  Command.Arg_type.create (fun s ->
    let path, offset_str =
      match String.rsplit2 s ~on:'@' with
      | None -> s, None
      | Some (p, o) -> p, Some o
    in
    if not (Sys_unix.file_exists_exn path)
    then failwithf "Executable not found: %s" path ();
    let load_offset =
      match offset_str with
      | None -> 0
      | Some o ->
        (try Int.of_string o with
         | _ -> failwithf "Invalid load offset %S in -executable argument %S" o s ())
    in
    path, load_offset)
;;

let decode_command =
  Command.async_or_error
    ~summary:"Decode a raw Intel Processor Trace binary into Fuchsia Trace Format"
    (let%map_open.Command pt_filename =
       flag
         "-trace-file"
         (required Filename_unix.arg_type)
         ~doc:"FILE Raw PT binary file to decode."
     and executables =
       flag
         "-executable"
         (listed executable_arg_type)
         ~doc:
           "FILE[@OFFSET] ELF file for symbols and code sections. OFFSET (hex, e.g. \
            0xffff000000000000) is added to all ELF virtual addresses to obtain runtime \
            addresses; omit or pass 0 when ELF addresses already match runtime \
            addresses. May be specified multiple times."
     and nom_freq =
       flag
         "-tsc-nom-freq"
         (optional_with_default 0 int)
         ~doc:
           "N CPU nominal frequency as max-non-turbo ratio (TSC freq / 100 MHz). Used to \
            convert TSC ticks to nanoseconds. Pass 0 to treat TSC as nanoseconds \
            directly. (default: 0)"
     and pid =
       flag
         "-pid"
         (optional_with_default 1 int)
         ~doc:"N PID to assign to the decoded thread in the trace. (default: 1)"
     and tid =
       flag
         "-tid"
         (optional_with_default 1 int)
         ~doc:"N TID to assign to the decoded thread in the trace. (default: 1)"
     and trace_scope = Trace_scope.param
     and output_config = Tracing_tool_output.param
     and trace_filter = Trace_filter.param
     and _debug_print_perf_commands = debug_print_perf_commands in
     fun () ->
       let open Deferred.Or_error.Let_syntax in
       if List.is_empty executables
       then
         Deferred.Or_error.error_string
           "At least one -executable must be provided for symbol resolution."
       else (
         let elfs =
           List.filter_map executables ~f:(fun (path, load_offset) ->
             match Elf.create path with
             | None ->
               Core.eprintf "Warning: could not parse ELF file %s\n%!" path;
               None
             | Some elf -> Some (elf, load_offset))
         in
         let pid = Pid.of_int pid in
         let tid = Pid.of_int tid in
         let debug_info =
           match List.hd elfs with
           | None -> None
           | Some (elf, _) ->
             (match Option.try_with (fun () -> Elf.addr_table elf) with
              | None -> None
              | Some _ as x -> x)
         in
         let ocaml_exception_info =
           match Env_vars.no_ocaml_exception_debug_info with
           | true -> None
           | false -> List.find_map elfs ~f:(fun (elf, _) -> Elf.ocaml_exception_info elf)
         in
         let%bind range_symbols =
           match trace_filter with
           | None -> Deferred.Or_error.return None
           | Some { Trace_filter.Unevaluated.start_symbol; stop_symbol } ->
             let elf = Option.map (List.hd elfs) ~f:fst in
             let%bind start_symbol =
               Symbol_selection.evaluate
                 ~supports_fzf:(lazy false)
                 ~elf
                 ~header:"start"
                 start_symbol
             in
             let%bind stop_symbol =
               Symbol_selection.evaluate
                 ~supports_fzf:(lazy false)
                 ~elf
                 ~header:"stop"
                 stop_symbol
             in
             Deferred.Or_error.return (Some { Trace_filter.start_symbol; stop_symbol })
         in
         let decode_events () =
           decode_raw_pt_to_events ~pt_filename ~elfs ~nom_freq ~pid ~tid
         in
         Tracing_tool_output.write_and_maybe_view
           output_config
           ~f:(fun ~events_writer ~writer () ->
             let%bind events, close_result =
               get_events_and_close_result ~decode_events ~range_symbols
             in
             write_trace_from_events
               ?ocaml_exception_info
               ~events_writer
               ~writer
               ~debug_info
               ~trace_scope
               ~print_events:false
               ~events
               ~close_result
               ())))
;;

let command =
  Command.group
    ~summary:"Decode raw Intel Processor Trace data into Fuchsia Trace Format"
    [ "decode", decode_command ]
;;

module For_testing = struct
  let get_events_pipe ?range_symbols ~events () =
    let decode_events () =
      Deferred.Or_error.return
        { Decode_result.events = [ Pipe.of_list events ]
        ; close_result = Deferred.Or_error.return ()
        }
    in
    let%map events, _ =
      get_events_and_close_result ~decode_events ~range_symbols
      |> Deferred.Or_error.ok_exn
    in
    List.hd_exn events
  ;;

  let write_trace_from_events = write_trace_from_events ~print_events:false
end
