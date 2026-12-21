
#include "rts/io.h"
#include "rts/log.h"
#include "yyjson.h"

static struct B_ValueError stdQ_jsonQ_float_out_of_range_error =
    STATIC_EXCEPTION(B_ValueError, "JSON floating-point number is out of range");
static struct B_ValueError stdQ_jsonQ_root_not_object_error =
    STATIC_EXCEPTION(B_ValueError, "JSON root is not an object");
static struct B_ValueError stdQ_jsonQ_root_not_array_error =
    STATIC_EXCEPTION(B_ValueError, "JSON root is not an array");
static struct B_MemoryError stdQ_jsonQ_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");

// yyjson allocates its documents, value pools, string copies, parse buffers
// and the encoded text with malloc, its default allocator, which is selected
// by passing NULL as the allocator. None of yyjson's memory is on the GC
// heap. The GC does not scan malloc memory, so a document must never hold the
// only reference to a GC object. Encoding and decoding free yyjson's memory
// before they return, and an exception handler pushed before the first
// allocation frees it when anything raises in between: a value that can't be
// converted, or a failed GC allocation while the result is built.

void stdQ_jsonQ___ext_init__() {
}

static void stdQ_jsonQ_encode_dict(yyjson_mut_doc *doc, yyjson_mut_val *node, B_dict data, bool bigint_as_string);
static void stdQ_jsonQ_encode_list_into(yyjson_mut_doc *doc, yyjson_mut_val *node, B_list data, bool bigint_as_string);

// get_str returns the digits in a GC allocation that nothing else refers to,
// so they are copied into the document.
static yyjson_mut_val *stdQ_jsonQ_encode_bigint(yyjson_mut_doc *doc, B_bigint value, bool as_string) {
    char *number = get_str(&value->val);
    if (as_string)
        return yyjson_mut_strcpy(doc, number);
    return yyjson_mut_rawcpy(doc, number);
}

// Builds the yyjson value for v. key is the dict key v is stored under, or
// NULL when v is a list element or the root, and is named in the error for an
// unsupported type. Raises ValueError when v or a value in it can't be
// encoded, and MemoryError when yyjson can't allocate memory.
//
// A str value refers to the bytes of the str object without copying them. The
// object is reachable from the data being encoded, which stdQ_jsonQ_encode_root
// keeps reachable until the document has been written.
// A JSON string of s: one that refers to the bytes of a flat s, which the
// caller keeps reachable until the document is written, or a copy in the
// document of a node's bytes. NULL when allocation fails.
static yyjson_mut_val *stdQ_jsonQ_str(yyjson_mut_doc *doc, B_str s) {
    if (s->bytes != NULL)
        return yyjson_mut_strn(doc, (const char *)s->bytes, s->nbytes);
    unsigned char *copy = malloc((size_t)s->nbytes);
    if (copy == NULL)
        return NULL;
    actStrCopyTo(copy, s);
    yyjson_mut_val *val = yyjson_mut_strncpy(doc, (const char *)copy, s->nbytes);
    free(copy);
    return val;
}

static yyjson_mut_val *stdQ_jsonQ_encode_value(yyjson_mut_doc *doc, B_value v, B_str key, bool bigint_as_string) {
    yyjson_mut_val *val;
    if (!v) {
        val = yyjson_mut_null(doc);
    } else {
        switch (v->$class->$class_id) {
            case INT_ID:
                val = yyjson_mut_sint(doc, fromB_int((B_int)v));
                break;
            case FLOAT_ID:
                val = yyjson_mut_real(doc, fromB_float((B_float)v));
                break;
            case BOOL_ID:
                val = yyjson_mut_bool(doc, fromB_bool((B_bool)v));
                break;
            case STR_ID:
                val = stdQ_jsonQ_str(doc, (B_str)v);
                break;
            case BIGINT_ID:
                val = stdQ_jsonQ_encode_bigint(doc, (B_bigint)v, bigint_as_string);
                break;
            case LIST_ID:
                val = yyjson_mut_arr(doc);
                if (val)
                    stdQ_jsonQ_encode_list_into(doc, val, (B_list)v, bigint_as_string);
                break;
            case DICT_ID:
                val = yyjson_mut_obj(doc);
                if (val)
                    stdQ_jsonQ_encode_dict(doc, val, (B_dict)v, bigint_as_string);
                break;
            case I8_ID:
                val = yyjson_mut_sint(doc, ((B_i8)v)->val);
                break;
            case I16_ID:
                val = yyjson_mut_sint(doc, ((B_i16)v)->val);
                break;
            case I32_ID:
                val = yyjson_mut_sint(doc, ((B_i32)v)->val);
                break;
            case I64_ID:
                val = yyjson_mut_sint(doc, ((B_int)v)->val);
                break;
            case U1_ID:
                val = yyjson_mut_uint(doc, ((B_u1)v)->val);
                break;
            case U8_ID:
                val = yyjson_mut_uint(doc, ((B_u8)v)->val);
                break;
            case U16_ID:
                val = yyjson_mut_uint(doc, ((B_u16)v)->val);
                break;
            case U32_ID:
                val = yyjson_mut_uint(doc, ((B_u32)v)->val);
                break;
            case U64_ID:
                val = yyjson_mut_uint(doc, ((B_u64)v)->val);
                break;
            default:
                // TODO: hmm, at least handle all builtin types? and that's it,
                // maybe? like we really shouldn't accept user-defined types
                // here, just throw an exception? or when we have unions, just
                // accept union of the types we support
                if (key) {
                    B_str message = B_TimesD_strD___add__(B_TimesD_strG_witness,
                        actStrFromCString("stdQ_jsonQ_encode_dict: for key "), key);
                    RAISE(B_ValueError, B_TimesD_strD___add__(B_TimesD_strG_witness,
                        message, $FORMAT(" unknown type: %s", v->$class->$name)));
                } else {
                    RAISE(B_ValueError,
                        $FORMAT("stdQ_jsonQ_encode_list: unknown type: %s", v->$class->$name));
                }
                return NULL;
        }
    }
    if (!val)
        RAISE_EXC(&stdQ_jsonQ_allocation_failed_error);
    return val;
}

static void stdQ_jsonQ_encode_dict(yyjson_mut_doc *doc, yyjson_mut_val *node, B_dict data, bool bigint_as_string) {
    B_IteratorD_dict_items iter = $NEW(B_IteratorD_dict_items, data);
    for (int64_t i = 0; i < data->numelements; i++) {
        $WORD next;
        iter->$class->__next__(iter, &next);
        B_tuple item = (B_tuple)next;
        B_str name = (B_str)item->components[0];
        yyjson_mut_val *key = stdQ_jsonQ_str(doc, name);
        if (!key)
            RAISE_EXC(&stdQ_jsonQ_allocation_failed_error);
        yyjson_mut_val *val = stdQ_jsonQ_encode_value(doc, item->components[1], name, bigint_as_string);
        yyjson_mut_obj_add(node, key, val);
    }
}

static void stdQ_jsonQ_encode_list_into(yyjson_mut_doc *doc, yyjson_mut_val *node, B_list data, bool bigint_as_string) {
    for (int64_t i = 0; i < data->length; i++) {
        yyjson_mut_val *val = stdQ_jsonQ_encode_value(doc, data->data[i], NULL, bigint_as_string);
        yyjson_mut_arr_append(node, val);
    }
}

// Encodes data, a dict or a list, as JSON text.
static B_str stdQ_jsonQ_encode_root(B_value data, bool pretty, bool bigint_as_string) {
    // doc and json are assigned after the setjmp of $PUSH and read in the
    // handler, thus volatile. The frees accept NULL.
    yyjson_mut_doc *volatile doc = NULL;
    char *volatile json = NULL;
    B_str res = NULL;
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        doc = yyjson_mut_doc_new(NULL);
        if (!doc)
            RAISE_EXC(&stdQ_jsonQ_allocation_failed_error);
        yyjson_mut_doc_set_root(doc, stdQ_jsonQ_encode_value(doc, data, NULL, bigint_as_string));

        yyjson_write_err err;
        size_t len;
        json = yyjson_mut_write_opts(doc, pretty ? YYJSON_WRITE_PRETTY : YYJSON_WRITE_NOFLAG, NULL, &len, &err);
        // The document refers to the bytes of str objects in data up to here.
        GC_reachable_here(data);
        yyjson_mut_doc_free(doc);
        doc = NULL;
        if (!json) {
            if (err.code == YYJSON_WRITE_ERROR_MEMORY_ALLOCATION)
                RAISE_EXC(&stdQ_jsonQ_allocation_failed_error);
            RAISE(B_ValueError, $FORMAT("JSON encoding error: %s", err.msg));
        }
        // The writer rejects invalid UTF-8 in strings and writes only bigint
        // digits as raw text, so json is valid UTF-8 and the conversion raises
        // only MemoryError.
        res = actStrFromCStringLengthCopy(json, len);
        $DROP();
    } else {
        B_BaseException ex = $POP();
        yyjson_mut_doc_free(doc);
        free(json);
        $RAISE(ex);
    }
    free(json);
    return res;
}

static B_dict stdQ_jsonQ_decode_obj(yyjson_val *obj);
static B_list stdQ_jsonQ_decode_arr(yyjson_val *arr);

// Raises ValueError for a number too large for a float, and MemoryError when
// malloc fails.
static B_value stdQ_jsonQ_decode_integer(yyjson_val *val) {
    if (yyjson_is_raw(val)) {
        size_t len = yyjson_get_len(val);
        const char *raw = yyjson_get_raw(val);
        for (size_t i = 0; i < len; i++) {
            if (raw[i] == '.' || raw[i] == 'e' || raw[i] == 'E')
                RAISE_EXC(&stdQ_jsonQ_float_out_of_range_error);
        }
        // Any other raw number is a JSON integer, digits after an optional
        // minus sign, which toB_bigint2 parses without raising.
        char *number = malloc(len + 1);
        if (!number)
            RAISE_EXC(&stdQ_jsonQ_allocation_failed_error);
        memcpy(number, raw, len);
        number[len] = '\0';
        B_bigint res = toB_bigint2(number);
        free(number);
        return (B_value)res;
    }
    if (yyjson_get_subtype(val) == YYJSON_SUBTYPE_UINT) {
        uint64_t number = yyjson_get_uint(val);
        if (number > INT64_MAX)
            return (B_value)toB_u64(number);
        return (B_value)toB_int((int64_t)number);
    }
    return (B_value)toB_int(yyjson_get_sint(val));
}

// Converts val to Acton values. Raises ValueError when val or a value in it
// can't be decoded.
//
// yyjson rejects invalid UTF-8 and lone surrogate escapes, so the strings are
// valid UTF-8 and their conversion raises only MemoryError.
static B_value stdQ_jsonQ_decode_value(yyjson_val *val) {
    switch (yyjson_get_type(val)) {
        case YYJSON_TYPE_RAW:
            return stdQ_jsonQ_decode_integer(val);
        case YYJSON_TYPE_NULL:
            return B_None;
        case YYJSON_TYPE_BOOL:
            return (B_value)toB_bool(yyjson_get_bool(val));
        case YYJSON_TYPE_NUM:
            if (yyjson_get_subtype(val) == YYJSON_SUBTYPE_REAL)
                return (B_value)to$float(yyjson_get_real(val));
            return stdQ_jsonQ_decode_integer(val);
        case YYJSON_TYPE_STR:
            return (B_value)actStrFromCStringLengthCopy(yyjson_get_str(val), yyjson_get_len(val));
        case YYJSON_TYPE_ARR:
            return (B_value)stdQ_jsonQ_decode_arr(val);
        case YYJSON_TYPE_OBJ:
            return (B_value)stdQ_jsonQ_decode_obj(val);
        default:
            // unreachable
            RAISE(B_ValueError, $FORMAT("stdQ_jsonQ_decode: unknown type: %d", yyjson_get_type(val)));
            return NULL;
    }
}

static B_dict stdQ_jsonQ_decode_obj(yyjson_val *obj) {
    B_Hashable wit = (B_Hashable)B_HashableD_strG_witness;
    B_dict res = $NEW(B_dict, wit, NULL, NULL);
    yyjson_obj_iter iter;
    yyjson_obj_iter_init(obj, &iter);
    yyjson_val *key;
    while ((key = yyjson_obj_iter_next(&iter))) {
        B_str name = actStrFromCStringLengthCopy(yyjson_get_str(key), yyjson_get_len(key));
        B_value v = stdQ_jsonQ_decode_value(yyjson_obj_iter_get_val(key));
        B_dictD_setitem(res, name, v);
    }
    return res;
}

static B_list stdQ_jsonQ_decode_arr(yyjson_val *arr) {
    B_SequenceD_list wit = B_SequenceD_listG_witness;
    B_list res = B_listG_new(NULL, NULL);
    yyjson_val *val;
    yyjson_arr_iter iter;
    yyjson_arr_iter_init(arr, &iter);
    while ((val = yyjson_arr_iter_next(&iter))) {
        B_value v = stdQ_jsonQ_decode_value(val);
        wit->$class->append(wit, res, v);
    }
    return res;
}

// Parses data and converts its root, which must be of type root_type: an
// object for decode, an array for decode_list.
static B_value stdQ_jsonQ_decode_root(B_str data, yyjson_type root_type) {
    // doc and copy are assigned after the setjmp of $PUSH and read in the
    // handler, thus volatile. yyjson_doc_free accepts NULL. copy holds a
    // node's bytes, which yyjson copies.
    yyjson_doc *volatile doc = NULL;
    unsigned char *volatile copy = NULL;
    B_value res = NULL;
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        yyjson_read_err err;
        doc = yyjson_read_opts((char *)actStrRead(data, &copy), data->nbytes, YYJSON_READ_BIGNUM_AS_RAW, NULL, &err);
        free(copy);
        copy = NULL;
        if (!doc) {
            char errmsg[1024];
            snprintf(errmsg, sizeof(errmsg), "JSON parsing error: %s (%u) at position %" PRIu64,
                     err.msg, err.code, (uint64_t)err.pos);
            RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
        }
        yyjson_val *root = yyjson_doc_get_root(doc);
        if (yyjson_get_type(root) != root_type) {
            if (root_type == YYJSON_TYPE_OBJ)
                RAISE_EXC(&stdQ_jsonQ_root_not_object_error);
            RAISE_EXC(&stdQ_jsonQ_root_not_array_error);
        }
        res = stdQ_jsonQ_decode_value(root);
        $DROP();
    } else {
        B_BaseException ex = $POP();
        yyjson_doc_free(doc);
        free(copy);
        $RAISE(ex);
    }
    yyjson_doc_free(doc);
    return res;
}

B_dict stdQ_jsonQ__decode (B_str data) {
    return (B_dict)stdQ_jsonQ_decode_root(data, YYJSON_TYPE_OBJ);
}

B_list stdQ_jsonQ__decode_list (B_str data) {
    return (B_list)stdQ_jsonQ_decode_root(data, YYJSON_TYPE_ARR);
}

B_str stdQ_jsonQ__encode (B_dict data, bool pretty, bool bigint_as_string) {
    return stdQ_jsonQ_encode_root((B_value)data, pretty, bigint_as_string);
}

B_str stdQ_jsonQ__encode_list (B_list data, bool pretty, bool bigint_as_string) {
    return stdQ_jsonQ_encode_root((B_value)data, pretty, bigint_as_string);
}
