// OCaml glue for slot_core: a custom block owning a sealed, linearised assembly slot.
extern "C" {
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/signals.h>
}

#include <cstring>
#include "slot_core.hpp"

// layout of the Mlcpp_cstdio.Cstdio.File.Buffer.ta custom block (see assembly.cxx / helper.cxx)
struct _cpp_cstdio_buffer {
    char *_buf {nullptr};
    long _len {0};
};
#define CPP_CSTDIO_BUFFER(v) (*((_cpp_cstdio_buffer**) Data_custom_val(v)))
#define SLOT_VAL(v) (*((lxr::slot::Slot**) Data_custom_val(v)))

static void slot_finalize(value v) {
    lxr::slot::release(SLOT_VAL(v));          // wipes the memory
    SLOT_VAL(v) = nullptr;
}

static struct custom_operations slot_ops = {
    "elykseer.slot", slot_finalize,
    custom_compare_default, custom_hash_default,
    custom_serialize_default, custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default
};

extern "C" {

// cpp_slot_configure : bool -> int -> int -> unit    (seal, cipher 0=chacha20 1=aes256ctr, threads)
value cpp_slot_configure(value vseal, value vcipher, value vthreads)
{
    lxr::slot::Config c;
    c.seal = Bool_val(vseal);
    c.cipher = Long_val(vcipher) == 0 ? lxr::slot::Cipher::chacha20 : lxr::slot::Cipher::aes256ctr;
    c.threads = (int)Long_val(vthreads);
    lxr::slot::configure(c);
    return Val_unit;
}

// cpp_slot_adopt : buffer -> slot
// Transposes and seals the striped plaintext, then wipes the source buffer.
// Raises Failure on a size that is not a multiple of the chunk size or on out of memory.
value cpp_slot_adopt(value vsrc)
{
    CAMLparam1(vsrc);
    CAMLlocal1(res);
    _cpp_cstdio_buffer *src = CPP_CSTDIO_BUFFER(vsrc);
    const uint8_t *p = reinterpret_cast<const uint8_t *>(src->_buf);
    const size_t len = (size_t)src->_len;
    int err = 0;
    lxr::slot::Slot *s = nullptr;
    caml_enter_blocking_section();            // only raw pointers are used until we return
    s = lxr::slot::adopt(p, len, err);
    if (s) lxr::slot::secure_wipe(src->_buf, len);
    caml_leave_blocking_section();
    if (!s) caml_failwith(err == -5 ? "assembly size not a multiple of the chunk size (-5)"
                       : err == -101 ? "cipher failure (-101)" : "out of memory (-100)");
    res = caml_alloc_custom_mem(&slot_ops, sizeof(lxr::slot::Slot *), len);
    SLOT_VAL(res) = s;
    CAMLreturn(res);
}

// cpp_slot_get : slot -> int -> int -> buffer -> int       (slot, sz, pos, target) as cpp_get_content
value cpp_slot_get(value vslot, value vsz, value vpos, value vtgt)
{
    CAMLparam4(vslot, vsz, vpos, vtgt);
    const lxr::slot::Slot *s = SLOT_VAL(vslot);
    if (!s) caml_failwith("slot already released");
    _cpp_cstdio_buffer *tgt = CPP_CSTDIO_BUFFER(vtgt);
    long r = lxr::slot::get(s, Long_val(vpos), Long_val(vsz), reinterpret_cast<uint8_t *>(tgt->_buf), (size_t)tgt->_len);
    CAMLreturn(Val_long(r));
}

value cpp_slot_length(value vslot)
{
    const lxr::slot::Slot *s = SLOT_VAL(vslot);
    return Val_long(s ? (long)lxr::slot::length(s) : 0);
}

// test hook: the stored (sealed) bytes
value cpp_slot_raw(value vslot, value vpos, value vsz)
{
    CAMLparam3(vslot, vpos, vsz);
    CAMLlocal1(res);
    const lxr::slot::Slot *s = SLOT_VAL(vslot);
    const long pos = Long_val(vpos), sz = Long_val(vsz);
    if (!s || pos < 0 || sz < 0 || (size_t)(pos + sz) > lxr::slot::length(s)) caml_invalid_argument("Slot.Debug.raw");
    res = caml_alloc_string((mlsize_t)sz);
    lxr::slot::raw(s, pos, sz, (uint8_t *)Bytes_val(res));
    CAMLreturn(res);
}

} // extern C
