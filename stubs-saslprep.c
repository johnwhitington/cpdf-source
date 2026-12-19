/* OCaml interface to PostgreSQL's SASLprep (see postgres_fe.h) */
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>

#include "postgres_fe.h"
#include "saslprep.h"

/* Returns (0, prepared password) on success, (1, "") for input which is not
UTF-8, or (2, "") for input containing a prohibited character. The input must
not contain a null byte: the caller checks. */
CAMLprim value cpdf_caml_saslprep(value input)
{
  CAMLparam1(input);
  CAMLlocal2(result, prepared);
  char *output = NULL;
  int code;
  pg_saslprep_rc rc = pg_saslprep(String_val(input), &output);
  switch (rc)
  {
    case SASLPREP_SUCCESS:
      prepared = caml_copy_string(output);
      free(output);
      code = 0;
      break;
    case SASLPREP_INVALID_UTF8:
      prepared = caml_copy_string("");
      code = 1;
      break;
    case SASLPREP_PROHIBITED:
      prepared = caml_copy_string("");
      code = 2;
      break;
    default:
      caml_raise_out_of_memory();
  }
  result = caml_alloc_tuple(2);
  Store_field(result, 0, Val_int(code));
  Store_field(result, 1, prepared);
  CAMLreturn(result);
}
