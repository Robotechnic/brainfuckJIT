#include <caml/mlvalues.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/bigarray.h>
#include <errno.h>
#include <string.h>
#include "executableArray.h"

void caml_executable_array_finalize(value v) {
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	free_executable_array(&arr);
}

int caml_executable_array_compare(value v1, value v2) {
	const struct executableArray *arr1 = *(struct executableArray **)Data_custom_val(v1);
	const struct executableArray *arr2 = *(struct executableArray **)Data_custom_val(v2);

	if (arr1 == arr2) {
		return 0;
	}
	return (arr1 < arr2) ? -1 : 1;
}


struct custom_operations executable_array_ops = {
	.identifier = "executable_array",
	.finalize = caml_executable_array_finalize,
	.compare = caml_executable_array_compare,
	.compare_ext = custom_compare_ext_default,
	.hash = custom_hash_default,
	.serialize = custom_serialize_default,
	.deserialize = custom_deserialize_default,
};


CAMLprim value caml_executable_array_create(value unit) {
	CAMLparam1(unit);
	struct executableArray *arr = init_executable_array();
	if (arr == NULL) {
		caml_raise_sys_error(caml_copy_string(strerror(errno)));
	}
	CAMLlocal1(v);
	v = caml_alloc_custom(&executable_array_ops, sizeof(struct executableArray *), 0, 1);
	*(struct executableArray **)Data_custom_val(v) = arr;
	CAMLreturn(v);
}

CAMLprim bool caml_executable_array_is_executable(value v) {
	CAMLparam1(v);
	const struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_is_executable: null executable array");
	}
	CAMLreturn(is_executable(arr));
}

CAMLprim int64_t caml_executable_array_length(value v) {
	CAMLparam1(v);
	const struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_length: null executable array");
	}
	CAMLreturn(Val_int((int)sizeof_executable_array(arr)));
}

CAMLprim value caml_executable_array_get(value v, value n) {
	CAMLparam2(v, n);
	const struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	size_t index = Int_val(n);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_get_nth: null executable array");
	}
	if (!in_bounds(arr, index)) {
		caml_invalid_argument("caml_executable_array_get_nth: index out of bounds");
	}
	CAMLreturn(Val_int((int)get_executable_array_nth(arr, index)));
}

CAMLprim value caml_executable_array_set(value v, value n, value char_val) {
	CAMLparam3(v, n, char_val);
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	size_t index = Int_val(n);
	unsigned char chr = Int_val(char_val) & 0xFF;
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_set_nth: null executable array");
	}
	if (is_executable(arr)) {
		caml_raise_with_arg(*caml_named_value("executable_array_error"), Val_bool(true));
	}
	if (!in_bounds(arr, index)) {
		caml_invalid_argument("caml_executable_array_set_nth: index out of bounds");
	}
	set_executable_array_nth(arr, index, chr);
	CAMLreturn(Val_unit);
}

CAMLprim value caml_executable_array_push(value v, value char_val) {
	CAMLparam2(v, char_val);
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	unsigned char chr = Int_val(char_val) & 0xFF;
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_push: null executable array");
	}
	if (is_executable(arr)) {
		caml_raise_with_arg(*caml_named_value("executable_array_error"), Val_bool(true));
	}
	if (!push_executable_array(arr, chr)) {
		caml_raise_sys_error(caml_copy_string(strerror(errno)));
	}
	CAMLreturn(Val_unit);
}

CAMLprim value caml_executable_array_clear(value v) {
	CAMLparam1(v);
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_clear: null executable array");
	}
	if (is_executable(arr)) {
		caml_raise_with_arg(*caml_named_value("executable_array_error"), Val_bool(true));
	}
	clear_executable_array(arr);
	CAMLreturn(Val_unit);
}

CAMLprim value caml_executable_array_set_executable(value v) {
	CAMLparam1(v);
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_set_executable: null executable array");
	}
	if (is_executable(arr)) {
		CAMLreturn(Val_bool(false));
	}
	const void* func = get_function_pointer(arr);
	if (func == NULL) {
		caml_raise_sys_error(caml_copy_string(strerror(errno)));
	}
	CAMLreturn(Val_bool(true));
}

typedef int (*print_char_func)(int c);
typedef void (*exec_function)(unsigned char *buffer, print_char_func print_char);

CAMLprim value caml_executable_array_run_function(value v, value flush_output) {
	CAMLparam2(v, flush_output);
	struct executableArray *arr = *(struct executableArray **)Data_custom_val(v);
	if (arr == NULL) {
		caml_invalid_argument("caml_executable_array_run_function: null executable array");
	}
	exec_function function_ptr = get_function_pointer(arr);
	if (function_ptr == NULL) {
		caml_raise_sys_error(caml_copy_string(strerror(errno)));
	}

	CAMLlocal1(buffer);
	long dims[] = {30000};
	buffer = caml_ba_alloc(CAML_BA_UINT8 | CAML_BA_C_LAYOUT, 1, NULL, dims);
	memset(Caml_ba_data_val(buffer), 0, 30000); // Clear the memory buffer
	function_ptr(Caml_ba_data_val(buffer), putchar);

	if (Bool_val(flush_output)) {
		fflush(stdout);
	}

	CAMLreturn(buffer);
}
