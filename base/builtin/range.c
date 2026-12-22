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

static struct B_ValueError B_range_zero_step_error =
    STATIC_EXCEPTION(B_ValueError, "range() step size must not be zero");
static struct B_ValueError B_range_invalid_serialized_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized range");

B_range B_rangeG_new(int64_t start, B_int stop, int64_t step) {
    B_range self = acton_new(sizeof(struct B_range), &B_rangeG_methods, GC_I_PTRFREE);
    B_rangeD___init__(self, start, stop, step);
    return self;
}

// A range holds no heap pointers, so it is allocated pointer-free and not
// zeroed: this must write every field.
void $rangeD_U_init(B_range self, int64_t start, int64_t stop, int64_t step) {
    if (step == 0) {
        RAISE_EXC(&B_range_zero_step_error);
    }

    self->$class = &B_rangeG_methods;
    self->step = step;
    int64_t distance = stop - start;
    self->nxt = start - step; // __next__ will add step
    self->remaining = step > 0
        ? (distance > 0 ? distance / step + (distance % step != 0) : 0)
        : (distance < 0 ? distance / step + (distance % step != 0) : 0);
}

B_range $rangeD_U_new(int64_t start, int64_t stop, int64_t step) {
    B_range self = acton_new(sizeof(struct B_range), &B_rangeG_methods, GC_I_PTRFREE);
    $rangeD_U_init(self, start, stop, step);
    return self;
}

B_NoneType B_rangeD___init__(B_range self, int64_t start, B_int stop, int64_t step) {
    int64_t ustart, ustop, ustep;
    if (stop) {
        ustart = start;
        ustop = stop->val;
    } else {
        ustart = 0;
        ustop = start;
    }
    ustep = step;
    $rangeD_U_init(self, ustart, ustop, ustep);
    return B_None;
}

bool $rangeD_U__next_i64(B_range self, int64_t *out) {
    if (self->remaining-- <= 0)
        return false;
    *out = self->nxt += self->step;
    return true;
}

bool B_rangeD___next__(B_range self, $WORD *out) {
    int64_t value;
    if (!$rangeD_U__next_i64(self, &value))
        return false;
    *out = (B_value)toB_int(value);
    return true;
}

bool B_range_bool(B_range self) {
    return true;
}

B_str B_range_repr(B_range self) {
    return $FORMAT("<range object at %p>", self);
}

B_str B_range_str(B_range self) {
    return $FORMAT("<range object at %p>", self);
}

// RANGE_ID is not above ITEM_ID, so $step_serialize writes no row for a
// range and leaves it all to this method. A range is one row that holds its
// three fields, or a row that refers back to that row when the range was
// serialized before: a range is an iterator, so two references to one range
// must give one range back.
void B_rangeD___serialize__(B_range self, $Serial$state state) {
    B_int prevkey = (B_int)B_dictD_get(state->done, self, NULL);
    if (prevkey) {
        int64_t pk = fromB_int(prevkey);
        $val_serialize(-RANGE_ID, &pk, state);
        return;
    }
    B_dictD_setitem(state->done, self, toB_int(state->row_no));
    $ROW row = $add_header(RANGE_ID, 3, state);
    row->blob[0] = ($WORD)(intptr_t)self->nxt;
    row->blob[1] = ($WORD)(intptr_t)self->step;
    row->blob[2] = ($WORD)(intptr_t)self->remaining;
}

B_range B_rangeD___deserialize__(B_range self, $Serial$state state) {
    $ROW row = state->row;
    state->row = row->next;
    state->row_no++;
    if (row->class_id < 0)
        return (B_range)B_dictD_get(state->done, toB_int((int64_t)(intptr_t)row->blob[0]), NULL);
    if (row->blob_size != 3)
        RAISE_EXC(&B_range_invalid_serialized_error);
    B_range res = $DNEW(B_range, state);
    res->nxt = (int64_t)(intptr_t)row->blob[0];
    res->step = (int64_t)(intptr_t)row->blob[1];
    res->remaining = (int64_t)(intptr_t)row->blob[2];
    return res;
}

// Show/Bool protocol entry points and legacy class-method shims.
B_DEFINE_SHOW(range)
B_DEFINE_BOOL(range)
