#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <string.h>

extern void *raft_ffi_create(const uint8_t *req, size_t req_len,
                             uint8_t **out, size_t *out_len);
extern void raft_ffi_destroy(void *handle);
extern int32_t raft_ffi_call(void *handle, uint8_t op, const uint8_t *req,
                             size_t req_len, uint8_t **out, size_t *out_len);
extern void raft_ffi_free_buf(uint8_t *ptr, size_t len);

#define Raft_handle_val(v) (*((void **)Data_custom_val(v)))

static void finalize_raft_handle(value v) {
  void *h = Raft_handle_val(v);
  if (h != NULL) {
    raft_ffi_destroy(h);
    Raft_handle_val(v) = NULL;
  }
}

static struct custom_operations raft_handle_ops = {
    "recollect.raft_rs.handle",
    finalize_raft_handle,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default,
};

static value copy_and_free(uint8_t *ptr, size_t len) {
  CAMLparam0();
  CAMLlocal1(res);
  res = caml_alloc_string(len);
  if (len > 0 && ptr != NULL) {
    memcpy((void *)String_val(res), ptr, len);
  }
  raft_ffi_free_buf(ptr, len);
  CAMLreturn(res);
}

CAMLprim value caml_raft_rs_create(value v_req) {
  CAMLparam1(v_req);
  CAMLlocal3(v_handle, v_bytes, v_res);
  const uint8_t *req = (const uint8_t *)String_val(v_req);
  size_t req_len = caml_string_length(v_req);
  uint8_t *out = NULL;
  size_t out_len = 0;
  void *h = raft_ffi_create(req, req_len, &out, &out_len);
  if (h != NULL) {
    raft_ffi_free_buf(out, out_len);
    v_handle = caml_alloc_custom(&raft_handle_ops, sizeof(void *), 0, 1);
    Raft_handle_val(v_handle) = h;
    v_res = caml_alloc(1, 0); /* Ok */
    Store_field(v_res, 0, v_handle);
  } else {
    v_bytes = copy_and_free(out, out_len);
    v_res = caml_alloc(1, 1); /* Error */
    Store_field(v_res, 0, v_bytes);
  }
  CAMLreturn(v_res);
}

CAMLprim value caml_raft_rs_call(value v_handle, value v_op, value v_req) {
  CAMLparam3(v_handle, v_op, v_req);
  CAMLlocal2(v_bytes, v_res);
  void *h = Raft_handle_val(v_handle);
  uint8_t op = (uint8_t)Int_val(v_op);
  const uint8_t *req = (const uint8_t *)String_val(v_req);
  size_t req_len = caml_string_length(v_req);
  uint8_t *out = NULL;
  size_t out_len = 0;
  int32_t rc = raft_ffi_call(h, op, req, req_len, &out, &out_len);
  v_bytes = copy_and_free(out, out_len);
  v_res = caml_alloc(1, rc == 0 ? 0 : 1);
  Store_field(v_res, 0, v_bytes);
  CAMLreturn(v_res);
}
