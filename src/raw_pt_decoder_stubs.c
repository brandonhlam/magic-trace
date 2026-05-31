/* Raw Intel Processor Trace decoder using libipt.
   Decodes a raw PT binary by loading code sections from ELF files directly,
   without requiring Linux perf sideband data. */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <fcntl.h>
#include <unistd.h>
#include <sys/stat.h>

#include <intel-pt.h>

#include <caml/mlvalues.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

/* Event kind constants — must match raw_pt_decoder.ml */
#define EV_CALL    0
#define EV_RETURN  1
#define EV_JUMP    2
#define EV_SYSCALL 3
#define EV_SYSRET  4
#define EV_START   5
#define EV_END     6
#define EV_ERROR   7

struct decoder_state {
  struct pt_image       *image;
  struct pt_insn_decoder *decoder;
  uint8_t               *pt_data;
  size_t                 pt_size;

  /* Pending control-flow event: we know the kind and src IP, but need to
     decode one more instruction to learn the dst IP. */
  int      pending_kind;   /* -1 = none */
  uint64_t pending_src_ip;
  uint64_t current_tsc;

  int  saved_status;
  int  synced;             /* bool: have we called pt_insn_sync_forward yet */

  /* When recovering from a decode error we set this so the next call
     to next() knows we need to re-sync. */
  int  need_resync;
};

static void destroy_state(struct decoder_state *s)
{
  if (!s) return;
  if (s->decoder) pt_insn_free_decoder(s->decoder);
  if (s->image)   pt_image_free(s->image);
  if (s->pt_data) free(s->pt_data);
  free(s);
}

static void finalize_decoder(value v)
{
  destroy_state(*((struct decoder_state **)Data_custom_val(v)));
}

static struct custom_operations decoder_ops = {
  .identifier          = "com.magic-trace.raw_pt_decoder",
  .finalize            = finalize_decoder,
  .compare             = custom_compare_default,
  .hash                = custom_hash_default,
  .serialize           = custom_serialize_default,
  .deserialize         = custom_deserialize_default,
  .fixed_length        = custom_fixed_length_default,
};

/* OCaml stub: magic_raw_pt_create(pt_filename, sections, nom_freq) → decoder
   sections is an OCaml list of (filename, file_offset, size, vaddr) tuples. */
CAMLprim value magic_raw_pt_create(value v_pt_filename,
                                    value v_sections,
                                    value v_nom_freq)
{
  CAMLparam3(v_pt_filename, v_sections, v_nom_freq);
  CAMLlocal2(v_result, v_sect);

  /* Read PT file into memory */
  const char *pt_filename = String_val(v_pt_filename);
  int fd = open(pt_filename, O_RDONLY);
  if (fd < 0) caml_failwith("raw_pt_decoder: cannot open PT trace file");

  struct stat st;
  if (fstat(fd, &st) < 0) { close(fd); caml_failwith("raw_pt_decoder: fstat failed"); }
  size_t pt_size = (size_t)st.st_size;
  if (pt_size == 0) { close(fd); caml_failwith("raw_pt_decoder: PT trace file is empty"); }

  uint8_t *pt_data = malloc(pt_size);
  if (!pt_data) { close(fd); caml_failwith("raw_pt_decoder: out of memory"); }

  ssize_t n = read(fd, pt_data, pt_size);
  close(fd);
  if (n != (ssize_t)pt_size) {
    free(pt_data);
    caml_failwith("raw_pt_decoder: failed to read PT trace file");
  }

  /* Build pt_image from sections list */
  struct pt_image *image = pt_image_alloc(NULL);
  if (!image) { free(pt_data); caml_failwith("raw_pt_decoder: pt_image_alloc failed"); }

  for (value cur = v_sections; Is_block(cur); cur = Field(cur, 1)) {
    v_sect = Field(cur, 0);
    const char *filename    = String_val(Field(v_sect, 0));
    uint64_t    file_offset = (uint64_t)Long_val(Field(v_sect, 1));
    uint64_t    size        = (uint64_t)Long_val(Field(v_sect, 2));
    uint64_t    vaddr       = (uint64_t)(intnat)Long_val(Field(v_sect, 3));

    int err = pt_image_add_file(image, filename, file_offset, size, NULL, vaddr);
    if (err < 0) {
      /* Non-fatal: some sections may overlap or be unreachable; log and continue. */
      (void)err;
    }
  }

  /* Configure the instruction decoder */
  struct pt_config config;
  memset(&config, 0, sizeof(config));
  config.size     = sizeof(config);
  config.begin    = pt_data;
  config.end      = pt_data + pt_size;
  config.nom_freq = (uint32_t)Long_val(v_nom_freq);

  struct pt_insn_decoder *decoder = pt_insn_alloc_decoder(&config);
  if (!decoder) {
    pt_image_free(image);
    free(pt_data);
    caml_failwith("raw_pt_decoder: pt_insn_alloc_decoder failed");
  }

  int err = pt_insn_set_image(decoder, image);
  if (err < 0) {
    pt_insn_free_decoder(decoder);
    pt_image_free(image);
    free(pt_data);
    caml_failwith(pt_errstr(-err));
  }

  struct decoder_state *state = calloc(1, sizeof(*state));
  if (!state) {
    pt_insn_free_decoder(decoder);
    pt_image_free(image);
    free(pt_data);
    caml_failwith("raw_pt_decoder: out of memory");
  }
  state->image        = image;
  state->decoder      = decoder;
  state->pt_data      = pt_data;
  state->pt_size      = pt_size;
  state->pending_kind = -1;
  state->current_tsc  = 0;
  state->synced       = 0;
  state->need_resync  = 0;
  state->saved_status = 0;

  v_result = caml_alloc_custom(&decoder_ops, sizeof(state), 0, 1);
  *((struct decoder_state **)Data_custom_val(v_result)) = state;
  CAMLreturn(v_result);
}

/* Drain pending events from the decoder, updating tsc.
   Returns the last status, or negative on error. */
static int drain_events(struct decoder_state *s, int status)
{
  while (status & pts_event_pending) {
    struct pt_event ev;
    status = pt_insn_event(s->decoder, &ev, sizeof(ev));
    if (status < 0) break;
    if (ev.has_tsc) s->current_tsc = ev.tsc;
  }
  return status;
}

/* OCaml stub: magic_raw_pt_next(decoder) → (kind * src_ip * dst_ip * tsc) option
   All integers are OCaml int (63-bit on 64-bit platforms), addresses sign-extended. */
CAMLprim value magic_raw_pt_next(value v_decoder)
{
  CAMLparam1(v_decoder);
  CAMLlocal2(v_some, v_tuple);

  struct decoder_state *s = *((struct decoder_state **)Data_custom_val(v_decoder));

  for (;;) {
    /* Initial sync */
    if (!s->synced || s->need_resync) {
      s->need_resync = 0;
      int st = pt_insn_sync_forward(s->decoder);
      if (st == -pte_eos) CAMLreturn(Val_int(0)); /* None */
      if (st < 0) {
        /* Emit a decode error event */
        if (s->pending_kind >= 0) {
          v_tuple = caml_alloc_small(4, 0);
          Store_field(v_tuple, 0, Val_int(EV_ERROR));
          Store_field(v_tuple, 1, Val_long((intnat)(int64_t)s->pending_src_ip));
          Store_field(v_tuple, 2, Val_long(0));
          Store_field(v_tuple, 3, Val_long((intnat)(int64_t)s->current_tsc));
          s->pending_kind = -1;
          v_some = caml_alloc_small(1, 0);
          Store_field(v_some, 0, v_tuple);
          CAMLreturn(v_some);
        }
        CAMLreturn(Val_int(0)); /* None */
      }
      s->synced = 1;
      s->saved_status = st;
    }

    int status = s->saved_status;

    /* Drain any pending events first */
    status = drain_events(s, status);
    if (status < 0) {
      s->need_resync = 1;
      /* Emit error then continue */
      if (s->pending_kind >= 0) {
        v_tuple = caml_alloc_small(4, 0);
        Store_field(v_tuple, 0, Val_int(EV_ERROR));
        Store_field(v_tuple, 1, Val_long((intnat)(int64_t)s->pending_src_ip));
        Store_field(v_tuple, 2, Val_long(0));
        Store_field(v_tuple, 3, Val_long((intnat)(int64_t)s->current_tsc));
        s->pending_kind = -1;
        s->saved_status = 0;
        v_some = caml_alloc_small(1, 0);
        Store_field(v_some, 0, v_tuple);
        CAMLreturn(v_some);
      }
      s->saved_status = 0;
      continue;
    }

    /* Decode next instruction */
    struct pt_insn insn;
    memset(&insn, 0, sizeof(insn));
    status = pt_insn_next(s->decoder, &insn, sizeof(insn));

    /* Update TSC from instruction time query */
    {
      uint64_t tsc;
      uint32_t lost_mtc, lost_cyc;
      if (pt_insn_time(s->decoder, &tsc, &lost_mtc, &lost_cyc) == 0 && tsc != 0)
        s->current_tsc = tsc;
    }

    if (status == -pte_eos) {
      /* End of trace — flush any pending event */
      if (s->pending_kind >= 0) {
        v_tuple = caml_alloc_small(4, 0);
        Store_field(v_tuple, 0, Val_int(s->pending_kind));
        Store_field(v_tuple, 1, Val_long((intnat)(int64_t)s->pending_src_ip));
        Store_field(v_tuple, 2, Val_long(0));
        Store_field(v_tuple, 3, Val_long((intnat)(int64_t)s->current_tsc));
        s->pending_kind = -1;
        s->saved_status = status;
        v_some = caml_alloc_small(1, 0);
        Store_field(v_some, 0, v_tuple);
        CAMLreturn(v_some);
      }
      CAMLreturn(Val_int(0)); /* None */
    }

    if (status < 0) {
      s->need_resync = 1;
      s->saved_status = 0;
      /* Flush pending then emit error */
      if (s->pending_kind >= 0) {
        v_tuple = caml_alloc_small(4, 0);
        Store_field(v_tuple, 0, Val_int(EV_ERROR));
        Store_field(v_tuple, 1, Val_long((intnat)(int64_t)s->pending_src_ip));
        Store_field(v_tuple, 2, Val_long(0));
        Store_field(v_tuple, 3, Val_long((intnat)(int64_t)s->current_tsc));
        s->pending_kind = -1;
        v_some = caml_alloc_small(1, 0);
        Store_field(v_some, 0, v_tuple);
        CAMLreturn(v_some);
      }
      continue;
    }

    s->saved_status = status;

    /* If we have a pending control-flow event, emit it now that we know dst_ip */
    if (insn.iclass != ptic_error && s->pending_kind >= 0) {
      int kind        = s->pending_kind;
      uint64_t src_ip = s->pending_src_ip;
      uint64_t dst_ip = insn.ip;
      uint64_t tsc    = s->current_tsc;
      s->pending_kind = -1;

      v_tuple = caml_alloc_small(4, 0);
      Store_field(v_tuple, 0, Val_int(kind));
      Store_field(v_tuple, 1, Val_long((intnat)(int64_t)src_ip));
      Store_field(v_tuple, 2, Val_long((intnat)(int64_t)dst_ip));
      Store_field(v_tuple, 3, Val_long((intnat)(int64_t)tsc));

      /* Queue the new instruction's potential pending event for next call */
      int new_kind = -1;
      switch (insn.iclass) {
      case ptic_call:      new_kind = EV_CALL;    break;
      case ptic_return:    new_kind = EV_RETURN;  break;
      case ptic_far_call:  new_kind = EV_SYSCALL; break;
      case ptic_far_return:new_kind = EV_SYSRET;  break;
      case ptic_jump:
      case ptic_cond_jump:
      case ptic_far_jump:  new_kind = EV_JUMP;    break;
      default: break;
      }
      if (new_kind >= 0) {
        s->pending_kind   = new_kind;
        s->pending_src_ip = insn.ip;
      }

      v_some = caml_alloc_small(1, 0);
      Store_field(v_some, 0, v_tuple);
      CAMLreturn(v_some);
    }

    /* No pending event yet — classify the current instruction */
    if (insn.iclass != ptic_error) {
      int new_kind = -1;
      switch (insn.iclass) {
      case ptic_call:       new_kind = EV_CALL;    break;
      case ptic_return:     new_kind = EV_RETURN;  break;
      case ptic_far_call:   new_kind = EV_SYSCALL; break;
      case ptic_far_return: new_kind = EV_SYSRET;  break;
      case ptic_jump:
      case ptic_cond_jump:
      case ptic_far_jump:   new_kind = EV_JUMP;    break;
      default: break;
      }
      if (new_kind >= 0) {
        s->pending_kind   = new_kind;
        s->pending_src_ip = insn.ip;
      }
    }
    /* Continue loop to find an event to return */
  }
}
