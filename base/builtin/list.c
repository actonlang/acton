/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

static struct B_MemoryError B_list_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");
static struct B_ValueError B_list_too_long_error =
    STATIC_EXCEPTION(B_ValueError, "result too long");
static struct B_ValueError B_list_invalid_slice_error =
    STATIC_EXCEPTION(B_ValueError, "setslice: illegal slice");
static struct B_ValueError B_list_invalid_iterator_source_error =
    STATIC_EXCEPTION(B_ValueError, "list iterator source is not a list");

// Generic list implementation /////////////////////////////////////////////////////////////////////

// The length of a result is computed in 64 bits and checked with this before
// the result is allocated
static void check_list_len(int64_t n) {
    if (n > MAX_LIST_LEN)
        RAISE_EXC(&B_list_too_long_error);
}

// For now, expansion doubles capacity.
static void B_list_base_expand(B_list_base lst, int64_t n) {
    int64_t needed = lst->length + n;
    if (lst->capacity >= needed)
        return;
    check_list_len(needed);
    int64_t newcapacity = lst->capacity == 0 ? 1 : lst->capacity;
    while (newcapacity < needed)
        newcapacity <<= 1;
    // Doubling can pass the limit on lengths
    if (newcapacity > MAX_LIST_LEN)
        newcapacity = MAX_LIST_LEN;
    $WORD *newptr = lst->data == NULL
        ? acton_malloc(newcapacity * sizeof($WORD))
        : acton_realloc(lst->data, newcapacity * sizeof($WORD));
    if (newptr == NULL)
        RAISE_EXC(&B_list_allocation_failed_error);
    lst->data = newptr;
    ACTON_WBAR(lst, &lst->data, newptr);
    lst->capacity = newcapacity;
}

static void B_list_base_shrink(B_list_base lst) {
    if (lst->capacity > 20 && 2 * lst->length < lst->capacity) {
        int64_t newcapacity = lst->length;
        $WORD *old = lst->data;
        assert(old != NULL);
        // The new array is filled while only a local holds it
        $WORD *newptr = acton_malloc(newcapacity * sizeof($WORD));
        // Shrinking only saves memory, so a list keeps its larger data if
        // the smaller allocation fails
        if (newptr == NULL)
            return;
        memcpy(newptr, old, newcapacity * sizeof($WORD));
        lst->data = newptr;
        ACTON_WBAR(lst, &lst->data, newptr);
        lst->capacity = newcapacity;
    }
}

B_list_base B_list_base_new(int64_t capacity, $SuperG_class cls) {
    if (capacity < 0) {
        fprintf(stderr, "Internal error list_new: negative capacity");
        exit(-1);
    }
    B_list_base lst = acton_new(sizeof(struct B_list_base), cls, GC_I_NORMAL);
    lst->data = capacity > 0 ? acton_malloc(capacity * sizeof($WORD)) : NULL;
    if (capacity > 0 && lst->data == NULL)
        RAISE_EXC(&B_list_allocation_failed_error);
    lst->length = 0;
    lst->capacity = capacity;
    return lst;
}

B_NoneType B_list_base_append(B_list_base lst, $WORD elem) {
    B_list_base_expand(lst, 1);
    $WORD *data = lst->data;
    ACTON_STORE_ELEM(data, lst->length, elem);
    lst->length++;
    return B_None;
}

static B_NoneType B_list_base_init(B_list_base lst, B_Iterable wit, $WORD iterable) {
    lst->length = 0;
    lst->capacity = 0;
    lst->data = NULL;
    if (!iterable || !wit)
        return B_None;

    B_Iterator it = wit->$class->__iter__(wit, iterable);
    $WORD e;
    while (it->$class->__next__(it, &e))
        B_list_base_append(lst, e);
    return B_None;
}

static bool B_list_base_bool(B_list_base self) {
    return self->length > 0;
}

B_str B_list_base_str(B_list_base self, B_Show show) {
    B_list parts = B_listD_new(self->length);
    for (int64_t i = 0; i < self->length; i++) {
        B_value elem = (B_value)self->data[i];
        // __repr__ allocates, and the array of parts is reached through
        // parts, so each store has a barrier.
        B_str r = show->$class->__repr__(show, elem);
        $WORD *data = parts->data;
        ACTON_STORE_ELEM(data, parts->length, r);
        parts->length++;
    }
    return B_strD_join_par('[', parts, ']');
}

static void B_list_base_serialize(B_list_base self, int class_id, $Serial$state state) {
    B_int prevkey = (B_int)B_dictD_get(state->done, self, NULL);
    if (prevkey) {
        int64_t pk = fromB_int(prevkey);
        $val_serialize(-class_id, &pk, state);
        return;
    }
    B_dictD_setitem(state->done, self, toB_int(state->row_no));
    int64_t len = self->length;
    $val_serialize(class_id, &len, state);
    for (int64_t i = 0; i < self->length; i++)
        $step_serialize(self->data[i], state);
}

static B_list_base B_list_base_deserialize(B_list_base res, $SuperG_class cls, $Serial$state state) {
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    if (row->class_id < 0)
        return (B_list_base)B_dictD_get(state->done, toB_int((int64_t)row->blob[0]), NULL);

    int64_t len = (int64_t)row->blob[0];
    check_list_len(len);
    if (!res)
        res = B_list_base_new(len, cls);
    else
        res->$class = cls;
    B_dictD_setitem(state->done, toB_int(state->row_no - 1), res);
    res->length = len;
    res->capacity = len;
    // The --db restore fills a list that an earlier pass allocated, and the
    // array is reached through res, so every store has a barrier.
    if (len > 0 && res->data == NULL) {
        $WORD *data = acton_malloc(len * sizeof($WORD));
        if (data == NULL)
            RAISE_EXC(&B_list_allocation_failed_error);
        res->data = data;
        ACTON_WBAR(res, &res->data, data);
    }
    for (int64_t i = 0; i < len; i++) {
        $WORD v = $step_deserialize(state);
        $WORD *data = res->data;
        ACTON_STORE_ELEM(data, i, v);
    }
    return res;
}

static B_list_base B_list_base_copy_as(B_list_base lst, $SuperG_class cls) {
    B_list_base res = B_list_base_new(lst->length, cls);
    res->length = lst->length;
    // The new array is reached through res, not held in a local since its
    // allocation
    if (lst->length > 0) {
        ACTON_WBAR_RANGE(res->data, res->data, lst->length * sizeof($WORD));
        memcpy(res->data, lst->data, lst->length * sizeof($WORD));
    }
    return res;
}

static B_NoneType B_list_base_clear(B_list_base lst) {
    lst->data = NULL;
    lst->capacity = 0;
    lst->length = 0;
    return B_None;
}

B_NoneType B_list_base_extend(B_list_base lst, B_list_base other) {
    if (other->length == 0)
        return B_None;
    int64_t otherlen = other->length;
    B_list_base_expand(lst, otherlen);
    ACTON_WBAR_RANGE(lst->data, lst->data + lst->length, otherlen * sizeof($WORD));
    memcpy(lst->data + lst->length, other->data, otherlen * sizeof($WORD));
    lst->length += otherlen;
    return B_None;
}

// Constant messages, so that a raise allocates no message. They are ASCII,
// so nchars is nbytes.
static const char list_pop_text[] = "pop: index outside list";
static const struct B_str list_pop_msg = {&B_strG_methods, sizeof list_pop_text - 1, sizeof list_pop_text - 1, (unsigned char *)list_pop_text};

static $WORD B_list_base_pop(B_list_base lst, B_int i) {
    int64_t len = lst->length;
    int64_t ix = i ? fromB_int(i) : len - 1;
    int64_t ix0 = ix < 0 ? len + ix : ix;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&list_pop_msg);
    $WORD res = lst->data[ix0];
    // A move within the array: the bits are set before the first move, since
    // a step of a sliced collection can scan the array between two moves
    ACTON_WBAR_RANGE(lst->data, lst->data + ix0, (len - ix0 - 1) * sizeof($WORD));
    memmove(lst->data + ix0, lst->data + ix0 + 1, (len - ix0 - 1) * sizeof($WORD));
    lst->data[len - 1] = NULL;
    lst->length--;
    B_list_base_shrink(lst);
    return res;
}

// start and stop work as in slice notation: a negative position counts from
// the end of the list, and a position past either end is cut to the list.
static const char list_index_text[] = "element is not in list";
static const struct B_str list_index_msg = {&B_strG_methods, sizeof list_index_text - 1, sizeof list_index_text - 1, (unsigned char *)list_index_text};

static int64_t B_list_base_index(B_list_base self, B_Eq eqwit, B_Show showwit, $WORD val, int64_t start, B_int stop) {
    int64_t len = self->length;
    int64_t strt = start < 0 ? start + len : start;
    if (strt < 0)
        strt = 0;
    int64_t stp = stop ? fromB_int(stop) : len;
    if (stp < 0)
        stp += len;
    if (stp > len)
        stp = len;
    for (int64_t i = strt; i < stp; i++) {
        if (eqwit->$class->__eq__(eqwit, val, self->data[i]))
            return i;
    }
    RAISE(B_KeyError, showwit, val, (B_str)&list_index_msg);
    return 0;
}

static int64_t B_list_base_count(B_list_base self, B_Eq eqwit, $WORD val) {
    int64_t count = 0;
    for (int64_t i = 0; i < self->length; i++) {
        if (eqwit->$class->__eq__(eqwit, val, self->data[i]))
            count++;
    }
    return count;
}

static bool B_list_base_eq(B_list_base a, B_list_base b, B_Eq eqwit) {
    if (a == b)
        return true;
    if (a->length != b->length)
        return false;
    for (int64_t i = 0; i < a->length; i++) {
        if (eqwit->$class->__ne__(eqwit, a->data[i], b->data[i]))
            return false;
    }
    return true;
}

static bool B_list_base_lt(B_list_base a, B_list_base b, B_Ord ordwit) {
    int64_t minlen = a->length < b->length ? a->length : b->length;
    int64_t i = 0;
    while (i < minlen && ordwit->$class->__eq__(ordwit, a->data[i], b->data[i]))
        i++;
    if (i == a->length)
        return i < b->length;
    if (i == b->length)
        return false;
    return ordwit->$class->__lt__(ordwit, a->data[i], b->data[i]);
}

B_list_base B_list_base_add(B_list_base lst, B_list_base other, $SuperG_class cls) {
    int64_t reslen = lst->length + other->length;
    check_list_len(reslen);
    B_list_base res = B_list_base_new(reslen, cls);
    // The new array is reached through res
    ACTON_WBAR_RANGE(res->data, res->data, reslen * sizeof($WORD));
    if (lst->length > 0)
        memcpy(res->data, lst->data, lst->length * sizeof($WORD));
    if (other->length > 0)
        memcpy(res->data + lst->length, other->data, other->length * sizeof($WORD));
    res->length = reslen;
    return res;
}

B_list_base B_list_base_mul(B_list_base lst, int64_t count, $SuperG_class cls) {
    if (lst->length == 0 || count <= 0)
        return B_list_base_new(0, cls);
    // The count times the length could overflow, so the count is checked
    // against how many copies fit instead
    if (count > MAX_LIST_LEN / lst->length)
        RAISE_EXC(&B_list_too_long_error);
    int64_t reslen = lst->length * count;
    B_list_base res = B_list_base_new(reslen, cls);
    // The new array is reached through res
    ACTON_WBAR_RANGE(res->data, res->data, reslen * sizeof($WORD));
    for (int64_t i = 0; i < count; i++)
        memcpy(res->data + i * lst->length, lst->data, lst->length * sizeof($WORD));
    res->length = reslen;
    return res;
}

// Repeat the elements of lst n times in lst, or remove them if n <= 0. Only
// the added copies are written.
void B_list_base_imul(B_list_base lst, int64_t count) {
    int64_t len = lst->length;
    if (count <= 0) {
        B_list_base_clear(lst);
        return;
    }
    if (len == 0 || count == 1)
        return;
    // The count times the length could overflow, so the count is checked
    // against how many copies fit instead
    if (count > MAX_LIST_LEN / len)
        RAISE_EXC(&B_list_too_long_error);
    B_list_base_expand(lst, len * (count - 1));
    ACTON_WBAR_RANGE(lst->data, lst->data + len, len * (count - 1) * sizeof($WORD));
    for (int64_t i = 1; i < count; i++)
        memcpy(lst->data + i * len, lst->data, len * sizeof($WORD));
    lst->length = len * count;
}

static const char list_getitem_text[] = "getitem: index outside list";
static const struct B_str list_getitem_msg = {&B_strG_methods, sizeof list_getitem_text - 1, sizeof list_getitem_text - 1, (unsigned char *)list_getitem_text};
static const char list_setitem_text[] = "setitem: index outside list";
static const struct B_str list_setitem_msg = {&B_strG_methods, sizeof list_setitem_text - 1, sizeof list_setitem_text - 1, (unsigned char *)list_setitem_text};

$WORD B_list_base_getitem(B_list_base lst, int64_t n) {
    int64_t len = lst->length;
    int64_t ix0 = n < 0 ? len + n : n;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&list_getitem_msg);
    return lst->data[ix0];
}

B_NoneType B_list_base_setitem(B_list_base lst, int64_t n, $WORD val) {
    int64_t len = lst->length;
    int64_t ix0 = n < 0 ? len + n : n;
    if (ix0 < 0 || ix0 >= len)
        B_IndexError_raise(ix0, (B_str)&list_setitem_msg);
    $WORD *data = lst->data;
    ACTON_STORE_ELEM(data, ix0, val);
    return B_None;
}

B_NoneType B_list_base_delitem(B_list_base lst, int64_t n) {
    int64_t len = lst->length;
    int64_t ix0 = n < 0 ? len + n : n;
    if (ix0 < 0 || ix0 >= len)
        return B_None;
    ACTON_WBAR_RANGE(lst->data, lst->data + ix0, (len - ix0 - 1) * sizeof($WORD));
    memmove(lst->data + ix0, lst->data + ix0 + 1, (len - ix0 - 1) * sizeof($WORD));
    lst->data[len - 1] = NULL;
    lst->length--;
    B_list_base_shrink(lst);
    return B_None;
}

B_list_base B_list_base_getslice(B_list_base lst, B_slice slc, $SuperG_class cls) {
    int64_t start, stop, step, slen;
    normalize_slice(slc, lst->length, &slen, &start, &stop, &step);
    B_list_base res = B_list_base_new(slen, cls);
    int64_t pos = start;
    for (int64_t i = 0; i < slen; i++) {
        B_list_base_append(res, lst->data[pos]);
        pos += step;
    }
    return res;
}

B_NoneType B_list_base_setslice(B_list_base lst, B_Iterable wit, B_slice slc, $WORD iter) {
    B_list_base other = B_list_base_new(0, ($SuperG_class)&B_listG_methods);
    B_list_base_init(other, wit, iter);

    int64_t start, stop, step, slen;
    normalize_slice(slc, lst->length, &slen, &start, &stop, &step);
    if (step != 1 && other->length != slen)
        RAISE_EXC(&B_list_invalid_slice_error);

    int64_t copy = other->length <= slen ? other->length : slen;
    int64_t pos = start;
    for (int64_t i = 0; i < copy; i++) {
        $WORD v = other->data[i];
        $WORD *data = lst->data;
        ACTON_STORE_ELEM(data, pos, v);
        pos += step;
    }
    if (other->length == slen)
        return B_None;

    // If the lengths differ, normalize_slice guarantees that step is one.
    if (other->length < slen) {
        ACTON_WBAR_RANGE(lst->data, lst->data + start + copy,
                         (lst->length - start - slen) * sizeof($WORD));
        memmove(lst->data + start + copy, lst->data + start + slen,
                (lst->length - start - slen) * sizeof($WORD));
        // The collector scans the whole array, also the slots past the end
        int64_t length = lst->length - (slen - other->length);
        memset(lst->data + length, 0, (lst->length - length) * sizeof($WORD));
        lst->length = length;
    } else {
        int64_t increment = other->length - slen;
        B_list_base_expand(lst, increment);
        int64_t rest = lst->length - start - copy;
        // The moved elements and the new ones
        ACTON_WBAR_RANGE(lst->data, lst->data + start + copy,
                         (rest + increment) * sizeof($WORD));
        memmove(lst->data + start + copy + increment, lst->data + start + copy,
                rest * sizeof($WORD));
        for (int64_t i = copy; i < other->length; i++)
            lst->data[start + i] = other->data[i];
        lst->length += increment;
    }
    return B_None;
}

B_NoneType B_list_base_delslice(B_list_base lst, B_slice slc) {
    int64_t start, stop, step, slen;
    normalize_slice(slc, lst->length, &slen, &start, &stop, &step);
    if (slen == 0)
        return B_None;
    if (step < 0) {
        // The loop below needs a positive step: delete the same elements,
        // taking them in increasing order
        start += (slen - 1) * step;
        step = -step;
    }
    ACTON_WBAR_RANGE(lst->data, lst->data + start, (lst->length - start) * sizeof($WORD));
    $WORD *p = lst->data + start;
    for (int64_t i = 0; i < slen - 1; i++) {
        memmove(p, p + i + 1, (step - 1) * sizeof($WORD));
        p += step - 1;
    }
    memmove(p, p + slen, (lst->length - 1 - (start + step * (slen - 1))) * sizeof($WORD));
    // The collector scans the whole array, also the slots past the end
    memset(lst->data + lst->length - slen, 0, slen * sizeof($WORD));
    lst->length -= slen;
    return B_None;
}

B_NoneType B_list_base_reverse(B_list_base lst) {
    ACTON_WBAR_RANGE(lst->data, lst->data, lst->length * sizeof($WORD));
    for (int64_t i = 0; i < lst->length / 2; i++) {
        $WORD tmp = lst->data[i];
        lst->data[i] = lst->data[lst->length - 1 - i];
        lst->data[lst->length - 1 - i] = tmp;
    }
    return B_None;
}

B_NoneType B_list_base_insert(B_list_base lst, int64_t n, $WORD elem) {
    int64_t len = lst->length;
    B_list_base_expand(lst, 1);
    int64_t ix0 = n < 0 ? (len + n < 0 ? 0 : len + n) : (n < len ? n : len);
    // The moved elements and the new one
    ACTON_WBAR_RANGE(lst->data, lst->data + ix0, (len - ix0 + 1) * sizeof($WORD));
    memmove(lst->data + ix0 + 1, lst->data + ix0, (len - ix0) * sizeof($WORD));
    lst->data[ix0] = elem;
    lst->length++;
    return B_None;
}

static bool B_list_base_contains(B_list_base lst, B_Eq eqwit, $WORD elem) {
    for (int64_t i = 0; i < lst->length; i++) {
        if (eqwit->$class->__eq__(eqwit, elem, lst->data[i]))
            return true;
    }
    return false;
}

// list and ilist object methods ///////////////////////////////////////////////////////////////////

B_list B_listD_new(int64_t capacity) {
    return (B_list)B_list_base_new(capacity, ($SuperG_class)&B_listG_methods);
}

B_ilist B_ilistD_new(int64_t capacity) {
    return (B_ilist)B_list_base_new(capacity, ($SuperG_class)&B_ilistG_methods);
}

B_list B_listG_new(B_Iterable wit, $WORD iterable) {
    return $NEW(B_list, wit, iterable);
}

B_NoneType B_listD___init__(B_list self, B_Iterable wit, $WORD iterable) {
    return B_list_base_init((B_list_base)self, wit, iterable);
}

bool B_list_bool(B_list self) {
    return B_list_base_bool((B_list_base)self);
}

void B_listD___serialize__(B_list self, $Serial$state state) {
    B_list_base_serialize((B_list_base)self, LIST_ID, state);
}

B_list B_listD___deserialize__(B_list self, $Serial$state state) {
    return (B_list)B_list_base_deserialize((B_list_base)self, ($SuperG_class)&B_listG_methods, state);
}

B_list B_listD_copy(B_list self) {
    return (B_list)B_list_base_copy_as((B_list_base)self, ($SuperG_class)&B_listG_methods);
}

B_NoneType B_listD_clear(B_list self) {
    return B_list_base_clear((B_list_base)self);
}

B_NoneType B_listD_extend(B_list self, B_list other) {
    return B_list_base_extend((B_list_base)self, (B_list_base)other);
}

$WORD B_listD_pop(B_list self, B_int i) {
    return B_list_base_pop((B_list_base)self, i);
}

int64_t B_listD_index(B_list self, B_Eq eqwit, B_Show showwit, $WORD val, int64_t start, B_int stop) {
    return B_list_base_index((B_list_base)self, eqwit, showwit, val, start, stop);
}

int64_t B_listD_count(B_list self, B_Eq eqwit, $WORD val) {
    return B_list_base_count((B_list_base)self, eqwit, val);
}

// Freeze[list] ////////////////////////////////////////////////////////////////////////////////////

B_ilist B_FreezeD_listD_freeze(B_FreezeD_list wit, B_list self) {
    B_ilist frozen = (B_ilist)self;
    frozen->$class = &B_ilistG_methods;
    return frozen;
}

B_ilist B_ilistG_new(B_Iterable wit, $WORD iterable) {
    return $NEW(B_ilist, wit, iterable);
}

B_NoneType B_ilistD___init__(B_ilist self, B_Iterable wit, $WORD iterable) {
    return B_list_base_init((B_list_base)self, wit, iterable);
}

bool B_ilist_bool(B_ilist self) {
    return B_list_base_bool((B_list_base)self);
}

void B_ilistD___serialize__(B_ilist self, $Serial$state state) {
    B_list_base_serialize((B_list_base)self, ILIST_ID, state);
}

B_ilist B_ilistD___deserialize__(B_ilist self, $Serial$state state) {
    return (B_ilist)B_list_base_deserialize((B_list_base)self, ($SuperG_class)&B_ilistG_methods, state);
}

// Iterators ////////////////////////////////////////////////////////////////////////////////////////

static B_list_base B_list_base_from_iter_src($WORD src) {
    if (src == NULL)
        return NULL;
    $SuperG_class cls = (($Super)src)->$class;
    if (cls == ($SuperG_class)&B_listG_methods || cls == ($SuperG_class)&B_ilistG_methods)
        return (B_list_base)src;
    RAISE_EXC(&B_list_invalid_iterator_source_error);
    return NULL;
}

static bool B_IteratorD_listD_next(B_IteratorD_list self, $WORD *out) {
    if (self->nxt >= self->data->length)
        return false;
    *out = self->data->data[self->nxt++];
    return true;
}

B_Iterator B_list_base_iter_init(B_IteratorD_list iter, $WORD src) {
    iter->$class = &B_IteratorD_listG_methods;
    iter->src = src;
    iter->data = (B_list_base)src;
    iter->nxt = 0;
    return (B_Iterator)iter;
}

B_Iterator B_list_base_iter(B_list_base src) {
    B_IteratorD_list iter = acton_new(sizeof(struct B_IteratorD_list), &B_IteratorD_listG_methods, GC_I_NORMAL);
    return B_list_base_iter_init(iter, src);
}

// reversed() owns a copy, so later mutation of the source is independent.
B_Iterator B_list_base_reversed(B_list_base src, $SuperG_class cls) {
    B_list_base copy = B_list_base_copy_as(src, cls);
    B_list_base_reverse(copy);
    return B_list_base_iter(copy);
}

B_IteratorD_list B_IteratorD_listG_new(B_list lst) {
    return $NEW(B_IteratorD_list, lst);
}

void B_IteratorD_listD_init(B_IteratorD_list self, B_list lst) {
    self->src = lst;
    self->data = (B_list_base)lst;
    self->nxt = 0;
}

bool B_IteratorD_listD_bool(B_IteratorD_list self) {
    return true;
}

B_str B_IteratorD_listD_str(B_IteratorD_list self) {
    return $FORMAT("<list iterator object at %p>", self);
}

void B_IteratorD_listD_serialize(B_IteratorD_list self, $Serial$state state) {
    $step_serialize(self->src, state);
    $step_serialize(toB_int(self->nxt), state);
}

B_IteratorD_list B_IteratorD_list$_deserialize(B_IteratorD_list self, $Serial$state state) {
    if (!self)
        self = $DNEW(B_IteratorD_list, state);
    ACTON_STORE(self, self->src, $step_deserialize(state));
    ACTON_STORE(self, self->data, B_list_base_from_iter_src(self->src));
    self->nxt = fromB_int((B_int)$step_deserialize(state));
    return self;
}

struct B_IteratorD_listG_class B_IteratorD_listG_methods = {
    "B_IteratorD_list", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_IteratorD_listD_init, B_IteratorD_listD_serialize, B_IteratorD_list$_deserialize, B_IteratorD_listD_next
};

// Sequence[list] wrappers /////////////////////////////////////////////////////////////////////////

$WORD B_SequenceD_listD___getitem__(B_SequenceD_list wit, B_list lst, B_int n) {
    return B_list_base_getitem((B_list_base)lst, n->val);
}

B_list B_SequenceD_listD___getslice__(B_SequenceD_list wit, B_list lst, B_slice slc) {
    return (B_list)B_list_base_getslice((B_list_base)lst, slc, ($SuperG_class)&B_listG_methods);
}

B_Iterator B_SequenceD_listD___reversed__(B_SequenceD_list wit, B_list lst) {
    return B_list_base_reversed((B_list_base)lst, ($SuperG_class)&B_listG_methods);
}

B_NoneType B_SequenceD_listD_insert(B_SequenceD_list wit, B_list lst, int64_t n, $WORD elem) {
    return B_list_base_insert((B_list_base)lst, n, elem);
}

B_NoneType B_SequenceD_listD_append(B_SequenceD_list wit, B_list lst, $WORD elem) {
    return B_list_base_append((B_list_base)lst, elem);
}

B_NoneType B_SequenceD_listD_reverse(B_SequenceD_list wit, B_list lst) {
    return B_list_base_reverse((B_list_base)lst);
}

$WORD B_SliceableD_SequenceD_listD___getitem__(B_SliceableD_SequenceD_list wit, B_list lst, B_int n) {
    return B_list_base_getitem((B_list_base)lst, n->val);
}

B_list B_SliceableD_SequenceD_listD___getslice__(B_SliceableD_SequenceD_list wit, B_list lst, B_slice slc) {
    return (B_list)B_list_base_getslice((B_list_base)lst, slc, ($SuperG_class)&B_listG_methods);
}

B_NoneType B_SliceableD_SequenceD_listD___setslice__(B_SliceableD_SequenceD_list wit, B_list lst,
                                                      B_Iterable iterwit, B_slice slc, $WORD iter) {
    return B_list_base_setslice((B_list_base)lst, iterwit, slc, iter);
}

B_NoneType B_SliceableD_SequenceD_listD___delslice__(B_SliceableD_SequenceD_list wit, B_list lst, B_slice slc) {
    return B_list_base_delslice((B_list_base)lst, slc);
}

$WORD B_IndexedD_SliceableD_SequenceD_listD___getitem__(B_IndexedD_SliceableD_SequenceD_list wit,
                                                        B_list lst, B_int n) {
    return B_list_base_getitem((B_list_base)lst, n->val);
}

B_NoneType B_IndexedD_SliceableD_SequenceD_listD___setitem__(B_IndexedD_SliceableD_SequenceD_list wit,
                                                             B_list lst, B_int n, $WORD val) {
    return B_list_base_setitem((B_list_base)lst, n->val, val);
}

B_NoneType B_IndexedD_SliceableD_SequenceD_listD___delitem__(B_IndexedD_SliceableD_SequenceD_list wit,
                                                             B_list lst, B_int n) {
    return B_list_base_delitem((B_list_base)lst, n->val);
}

B_Iterator B_CollectionD_SequenceD_listD___iter__(B_CollectionD_SequenceD_list wit, B_list lst) {
    return B_list_base_iter((B_list_base)lst);
}

B_list B_CollectionD_SequenceD_listD___fromiter__(B_CollectionD_SequenceD_list wit,
                                                  B_Iterable iterwit, $WORD iter) {
    return B_listG_new(iterwit, iter);
}

int64_t B_CollectionD_SequenceD_listD___len__(B_CollectionD_SequenceD_list wit, B_list lst) {
    return lst->length;
}

B_list B_TimesD_SequenceD_listD___add__(B_TimesD_SequenceD_list wit, B_list lst, B_list other) {
    return (B_list)B_list_base_add((B_list_base)lst, (B_list_base)other,
                                  ($SuperG_class)&B_listG_methods);
}

B_list B_TimesD_SequenceD_listD___zero__(B_TimesD_SequenceD_list wit) {
    return B_listD_new(0);
}

B_list B_TimesD_SequenceD_listD___mul__(B_TimesD_SequenceD_list wit, B_list lst, B_int n) {
    return (B_list)B_list_base_mul((B_list_base)lst, n->val, ($SuperG_class)&B_listG_methods);
}

B_list B_TimesD_SequenceD_listD___iadd__(B_TimesD_SequenceD_list wit, B_list lst, B_list other) {
    B_list_base_extend((B_list_base)lst, (B_list_base)other);
    return lst;
}

B_list B_TimesD_SequenceD_listD___imul__(B_TimesD_SequenceD_list wit, B_list lst, B_int n) {
    B_list_base_imul((B_list_base)lst, n->val);
    return lst;
}

bool B_ContainerD_listD___contains__(B_ContainerD_list wit, B_list lst, $WORD elem) {
    return B_list_base_contains((B_list_base)lst, wit->W_EqD_AD_ContainerD_list, elem);
}

bool B_ContainerD_listD___containsnot__(B_ContainerD_list wit, B_list lst, $WORD elem) {
    return !B_ContainerD_listD___contains__(wit, lst, elem);
}

bool B_EqD_listD___eq__(B_EqD_list wit, B_list a, B_list b) {
    return B_list_base_eq((B_list_base)a, (B_list_base)b, wit->W_EqD_AD_EqD_list);
}

bool B_OrdD_listD___lt__(B_OrdD_list wit, B_list a, B_list b) {
    return B_list_base_lt((B_list_base)a, (B_list_base)b, wit->W_OrdD_AD_OrdD_list);
}

// ISequence[ilist] wrappers ///////////////////////////////////////////////////////////////////////

$WORD B_ISequenceD_ilistD___getitem__(B_ISequenceD_ilist wit, B_ilist lst, B_int n) {
    return B_list_base_getitem((B_list_base)lst, n->val);
}

B_ilist B_ISequenceD_ilistD___getslice__(B_ISequenceD_ilist wit, B_ilist lst, B_slice slc) {
    return (B_ilist)B_list_base_getslice((B_list_base)lst, slc, ($SuperG_class)&B_ilistG_methods);
}

B_Iterator B_ISequenceD_ilistD___reversed__(B_ISequenceD_ilist wit, B_ilist lst) {
    return B_list_base_reversed((B_list_base)lst, ($SuperG_class)&B_ilistG_methods);
}

B_Iterator B_CollectionD_ISequenceD_ilistD___iter__(B_CollectionD_ISequenceD_ilist wit, B_ilist lst) {
    return B_list_base_iter((B_list_base)lst);
}

B_ilist B_CollectionD_ISequenceD_ilistD___fromiter__(B_CollectionD_ISequenceD_ilist wit,
                                                      B_Iterable iterwit, $WORD iter) {
    return B_ilistG_new(iterwit, iter);
}

int64_t B_CollectionD_ISequenceD_ilistD___len__(B_CollectionD_ISequenceD_ilist wit, B_ilist lst) {
    return lst->length;
}

B_ilist B_TimesD_ISequenceD_ilistD___add__(B_TimesD_ISequenceD_ilist wit, B_ilist lst, B_ilist other) {
    return (B_ilist)B_list_base_add((B_list_base)lst, (B_list_base)other,
                                   ($SuperG_class)&B_ilistG_methods);
}

B_ilist B_TimesD_ISequenceD_ilistD___zero__(B_TimesD_ISequenceD_ilist wit) {
    return B_ilistD_new(0);
}

B_ilist B_TimesD_ISequenceD_ilistD___mul__(B_TimesD_ISequenceD_ilist wit, B_ilist lst, B_int n) {
    return (B_ilist)B_list_base_mul((B_list_base)lst, n->val, ($SuperG_class)&B_ilistG_methods);
}

bool B_ContainerD_ilistD___contains__(B_ContainerD_ilist wit, B_ilist lst, $WORD elem) {
    return B_list_base_contains((B_list_base)lst, wit->W_EqD_AD_ContainerD_ilist, elem);
}

bool B_ContainerD_ilistD___containsnot__(B_ContainerD_ilist wit, B_ilist lst, $WORD elem) {
    return !B_ContainerD_ilistD___contains__(wit, lst, elem);
}

bool B_EqD_ilistD___eq__(B_EqD_ilist wit, B_ilist a, B_ilist b) {
    return B_list_base_eq((B_list_base)a, (B_list_base)b, wit->W_EqD_AD_EqD_ilist);
}

bool B_OrdD_ilistD___lt__(B_OrdD_ilist wit, B_ilist a, B_ilist b) {
    return B_list_base_lt((B_list_base)a, (B_list_base)b, wit->W_OrdD_AD_OrdD_ilist);
}

// Witness needed while the method-table registry itself is being initialized. ////////////////////

struct B_SequenceD_listG_class B_SequenceD_listG_methods = {
    "B_SequenceD_list",
    0,
    UNASSIGNED,
    ($SuperG_class)&B_SequenceG_methods,
    NULL, // B_SequenceD_listD___init__
    NULL, // B_SequenceD_listD___serialize__
    NULL,
    B_SequenceD_listD___getitem__,
    B_SequenceD_listD___getslice__,
    B_SequenceD_listD___reversed__,
    B_SequenceD_listD_insert,
    B_SequenceD_listD_append,
    B_SequenceD_listD_reverse
};

B_DEFINE_BOOL(list)
B_DEFINE_BOOL(ilist)



B_str B_ShowD_listD___str__(B_ShowD_list witness, B_list self) {
    return B_list_base_str((B_list_base)self, witness->W_ShowD_AD_ShowD_list);
}

B_str B_ShowD_listD___repr__(B_ShowD_list witness, B_list self) {
    return B_list_base_str((B_list_base)self, witness->W_ShowD_AD_ShowD_list);
}

B_str B_ilist_str(B_ilist self, B_Show elements) {
    B_str contents = B_list_base_str((B_list_base)self, elements);
    return $FORMAT_len("ilist(%s)", 9, contents);
}


B_str B_ShowD_ilistD___str__(B_ShowD_ilist witness, B_ilist self) {
    return B_ilist_str(self, witness->W_ShowD_AD_ShowD_ilist);
}

B_str B_ShowD_ilistD___repr__(B_ShowD_ilist witness, B_ilist self) {
    return B_ilist_str(self, witness->W_ShowD_AD_ShowD_ilist);
}
