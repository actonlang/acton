static struct B_ValueError B_bitarray_negative_length_error =
    STATIC_EXCEPTION(B_ValueError, "bitarray length must be non-negative");
static struct B_MemoryError B_bitarray_too_large_error =
    STATIC_EXCEPTION(B_MemoryError, "bitarray is too large");
static struct B_ValueError B_bitarray_serialization_too_large_error =
    STATIC_EXCEPTION(B_ValueError, "bitarray is too large to serialize");
static struct B_ValueError B_bitarray_invalid_serialized_error =
    STATIC_EXCEPTION(B_ValueError, "invalid serialized bitarray");

static uint64_t B_bitarray_word_count(int64_t length) {
    return ((uint64_t)length + 63) / 64;
}

static uint64_t B_bitarray_tail_mask(int64_t length) {
    unsigned used = (unsigned)((uint64_t)length & 63);
    return used == 0 ? UINT64_MAX : (UINT64_C(1) << used) - 1;
}

static void B_bitarray_init_storage(B_bitarray self, int64_t length, bool initial) {
    if (length < 0)
        RAISE_EXC(&B_bitarray_negative_length_error);

    uint64_t word_count = B_bitarray_word_count(length);
    if (word_count > SIZE_MAX / sizeof(uint64_t))
        RAISE_EXC(&B_bitarray_too_large_error);

    self->length = length;
    self->count = initial ? length : 0;
    if (word_count == 0) {
        self->data = NULL;
        return;
    }

    size_t nbytes = (size_t)word_count * sizeof(uint64_t);
    // The --db restore initializes a bitarray that an earlier pass allocated
    uint64_t *data = acton_malloc_atomic(nbytes);
    self->data = data;
    ACTON_WBAR(self, &self->data, data);
    memset(self->data, initial ? 0xff : 0, nbytes);
    if (initial)
        self->data[word_count - 1] &= B_bitarray_tail_mask(length);
}

// Constant messages, so that a raise allocates no message. They are ASCII,
// so nchars is nbytes.
static const char bitarray_index_text[] = "bitarray index out of range";
static const struct B_str bitarray_index_msg = {&B_strG_methods, sizeof bitarray_index_text - 1, sizeof bitarray_index_text - 1, (unsigned char *)bitarray_index_text};

static int64_t B_bitarray_checked_index(B_bitarray self, int64_t index) {
    if (index < 0 || index >= self->length)
        RAISE(B_IndexError, index, (B_str)&bitarray_index_msg);
    return index;
}

B_bitarray B_bitarrayG_new(int64_t length, bool initial) {
    B_bitarray self = acton_malloc(sizeof(struct B_bitarray));
    self->$class = &B_bitarrayG_methods;
    B_bitarray_init_storage(self, length, initial);
    return self;
}

B_NoneType B_bitarrayD___init__(B_bitarray self, int64_t length, bool initial) {
    B_bitarray_init_storage(self, length, initial);
    return B_None;
}

bool B_bitarray_bool(B_bitarray self) {
    return self->length != 0;
}

B_str B_bitarray_str(B_bitarray self) {
    return B_objectD___str__((B_object)self);
}

B_str B_bitarray_repr(B_bitarray self) {
    return B_bitarray_str(self);
}

bool $bitarrayD_U__getitem__(B_bitarray self, int64_t index) {
    index = B_bitarray_checked_index(self, index);
    uint64_t word = self->data[(uint64_t)index >> 6];
    return (word >> ((uint64_t)index & 63)) & UINT64_C(1);
}

B_NoneType $bitarrayD_U__setitem__(B_bitarray self, int64_t index, bool value) {
    index = B_bitarray_checked_index(self, index);
    uint64_t *word = &self->data[(uint64_t)index >> 6];
    uint64_t mask = UINT64_C(1) << ((uint64_t)index & 63);
    bool old = (*word & mask) != 0;
    if (value)
        *word |= mask;
    else
        *word &= ~mask;
    if (old != value)
        self->count += value ? 1 : -1;
    return B_None;
}

int64_t $bitarrayD_U__len(B_bitarray self) {
    return self->length;
}

int64_t B_bitarrayD___len__(B_bitarray self) {
    return self->length;
}

bool B_bitarrayD___getitem__(B_bitarray self, int64_t index) {
    return $bitarrayD_U__getitem__(self, index);
}

B_NoneType B_bitarrayD___setitem__(B_bitarray self, int64_t index, bool value) {
    return $bitarrayD_U__setitem__(self, index, value);
}

// Logical operations treat a missing suffix of the shorter operand as false.
// Consequently, intersection has the shorter length while union and symmetric
// difference have the longer length.
enum B_bitarray_op { B_BITARRAY_AND, B_BITARRAY_OR, B_BITARRAY_XOR };

static uint64_t B_bitarray_word_at(B_bitarray self, uint64_t index) {
    return index < B_bitarray_word_count(self->length) ? self->data[index] : 0;
}

static B_bitarray B_bitarray_binary(B_bitarray left, B_bitarray right,
                                     enum B_bitarray_op op) {
    int64_t length;
    if (op == B_BITARRAY_AND)
        length = left->length < right->length ? left->length : right->length;
    else
        length = left->length > right->length ? left->length : right->length;

    B_bitarray result = B_bitarrayG_new(length, false);
    uint64_t word_count = B_bitarray_word_count(length);
    for (uint64_t i = 0; i < word_count; i++) {
        uint64_t a = B_bitarray_word_at(left, i);
        uint64_t b = B_bitarray_word_at(right, i);
        switch (op) {
        case B_BITARRAY_AND: result->data[i] = a & b; break;
        case B_BITARRAY_OR:  result->data[i] = a | b; break;
        case B_BITARRAY_XOR: result->data[i] = a ^ b; break;
        }
        if (i + 1 == word_count)
            result->data[i] &= B_bitarray_tail_mask(length);
        result->count += __builtin_popcountll(result->data[i]);
    }
    return result;
}

// Give self a new length, in new storage. Bits past a smaller length are
// dropped and bits past the old length are false. The cost is proportional to
// the new length.
static void B_bitarray_set_length(B_bitarray self, int64_t length) {
    bool shrinks = length < self->length;
    uint64_t old_words = B_bitarray_word_count(self->length);
    uint64_t new_words = B_bitarray_word_count(length);
    uint64_t *data = NULL;
    if (new_words) {
        uint64_t kept = old_words < new_words ? old_words : new_words;
        data = acton_malloc_atomic((size_t)new_words * sizeof(uint64_t));
        if (kept)
            memcpy(data, self->data, (size_t)kept * sizeof(uint64_t));
        memset(data + kept, 0, (size_t)(new_words - kept) * sizeof(uint64_t));
        data[new_words - 1] &= B_bitarray_tail_mask(length);
    }
    self->data = data;
    ACTON_WBAR(self, &self->data, data);
    self->length = length;
    if (shrinks) {
        self->count = 0;
        for (uint64_t i = 0; i < new_words; i++)
            self->count += __builtin_popcountll(data[i]);
    }
}

// An in-place operation changes left and gives it the length that the binary
// operation gives its result. Its cost is proportional to the shorter of the
// two lengths, or to the length of right when left grows to it.
static void B_bitarray_inplace(B_bitarray left, B_bitarray right,
                               enum B_bitarray_op op) {
    int64_t length = left->length;
    if (op == B_BITARRAY_AND ? right->length < length : right->length > length)
        length = right->length;
    if (length != left->length)
        B_bitarray_set_length(left, length);

    uint64_t word_count = B_bitarray_word_count(left->length < right->length
                                                ? left->length : right->length);
    int64_t count = left->count;
    for (uint64_t i = 0; i < word_count; i++) {
        uint64_t a = left->data[i];
        uint64_t b = right->data[i];
        uint64_t r = 0;
        switch (op) {
        case B_BITARRAY_AND: r = a & b; break;
        case B_BITARRAY_OR:  r = a | b; break;
        case B_BITARRAY_XOR: r = a ^ b; break;
        }
        left->data[i] = r;
        count += __builtin_popcountll(r) - __builtin_popcountll(a);
    }
    left->count = count;
}

B_bitarray B_LogicalD_bitarrayD___and__(B_LogicalD_bitarray wit,
                                        B_bitarray left, B_bitarray right) {
    return B_bitarray_binary(left, right, B_BITARRAY_AND);
}

B_bitarray B_LogicalD_bitarrayD___or__(B_LogicalD_bitarray wit,
                                       B_bitarray left, B_bitarray right) {
    return B_bitarray_binary(left, right, B_BITARRAY_OR);
}

B_bitarray B_LogicalD_bitarrayD___xor__(B_LogicalD_bitarray wit,
                                        B_bitarray left, B_bitarray right) {
    return B_bitarray_binary(left, right, B_BITARRAY_XOR);
}

B_bitarray B_LogicalD_bitarrayD___iand__(B_LogicalD_bitarray wit,
                                         B_bitarray left, B_bitarray right) {
    B_bitarray_inplace(left, right, B_BITARRAY_AND);
    return left;
}

B_bitarray B_LogicalD_bitarrayD___ior__(B_LogicalD_bitarray wit,
                                        B_bitarray left, B_bitarray right) {
    B_bitarray_inplace(left, right, B_BITARRAY_OR);
    return left;
}

B_bitarray B_LogicalD_bitarrayD___ixor__(B_LogicalD_bitarray wit,
                                         B_bitarray left, B_bitarray right) {
    B_bitarray_inplace(left, right, B_BITARRAY_XOR);
    return left;
}

// MutIndexed uses the ordinary boxed protocol ABI. Direct bitarray indexing
// continues to use the raw bool workers above.
B_bool B_MutIndexedD_bitarrayD___getitem__(B_MutIndexedD_bitarray wit,
                                           B_bitarray self, B_int index) {
    return toB_bool($bitarrayD_U__getitem__(self, index->val));
}

B_NoneType B_MutIndexedD_bitarrayD___setitem__(B_MutIndexedD_bitarray wit,
                                               B_bitarray self, B_int index,
                                               B_bool value) {
    return $bitarrayD_U__setitem__(self, index->val, value->val);
}

// Container[bool] /////////////////////////////////////////////////////////////////////////////////

static bool B_IteratorD_bitarrayD_next(B_IteratorD_bitarray self, $WORD *out) {
    if (self->next >= self->src->length)
        return false;
    *out = (B_value)toB_bool($bitarrayD_U__getitem__(self->src, self->next++));
    return true;
}

B_IteratorD_bitarray B_IteratorD_bitarrayG_new(B_bitarray src) {
    return $NEW(B_IteratorD_bitarray, src);
}

void B_IteratorD_bitarrayD_init(B_IteratorD_bitarray self, B_bitarray src) {
    self->src = src;
    self->next = 0;
}

B_Iterator $bitarrayD_U_iter_init(B_IteratorD_bitarray iter, B_bitarray src) {
    iter->$class = &B_IteratorD_bitarrayG_methods;
    B_IteratorD_bitarrayD_init(iter, src);
    return (B_Iterator)iter;
}

bool B_IteratorD_bitarrayD_bool(B_IteratorD_bitarray self) {
    return true;
}

B_str B_IteratorD_bitarrayD_str(B_IteratorD_bitarray self) {
    return $FORMAT("<bitarray iterator object at %p>", self);
}

void B_IteratorD_bitarrayD_serialize(B_IteratorD_bitarray self, $Serial$state state) {
    $step_serialize(self->src, state);
    $step_serialize(toB_int(self->next), state);
}

B_IteratorD_bitarray B_IteratorD_bitarrayD_deserialize(B_IteratorD_bitarray self,
                                                        $Serial$state state) {
    if (!self)
        self = $DNEW(B_IteratorD_bitarray, state);
    ACTON_STORE(self, self->src, (B_bitarray)$step_deserialize(state));
    self->next = fromB_int((B_int)$step_deserialize(state));
    return self;
}

struct B_IteratorD_bitarrayG_class B_IteratorD_bitarrayG_methods = {
    "B_IteratorD_bitarray", 0, UNASSIGNED, ($SuperG_class)&B_IteratorG_methods,
    B_IteratorD_bitarrayD_init, B_IteratorD_bitarrayD_serialize,
    B_IteratorD_bitarrayD_deserialize,
    B_IteratorD_bitarrayD_next
};

B_Iterator B_ContainerD_bitarrayD___iter__(B_ContainerD_bitarray wit,
                                            B_bitarray self) {
    return (B_Iterator)B_IteratorD_bitarrayG_new(self);
}

B_bitarray B_ContainerD_bitarrayD___fromiter__(B_ContainerD_bitarray wit,
                                               B_Iterable iter_wit, $WORD iterable) {
    B_list values = B_listG_new(iter_wit, iterable);
    B_bitarray result = B_bitarrayG_new(values->length, false);
    for (int64_t i = 0; i < values->length; i++) {
        if (((B_bool)values->data[i])->val)
            $bitarrayD_U__setitem__(result, i, true);
    }
    return result;
}

int64_t B_ContainerD_bitarrayD___len__(B_ContainerD_bitarray wit,
                                       B_bitarray self) {
    return self->length;
}

bool B_ContainerD_bitarrayD___contains__(B_ContainerD_bitarray wit,
                                         B_bitarray self, B_bool value) {
    return value->val ? self->count > 0 : self->count < self->length;
}

bool B_ContainerD_bitarrayD___containsnot__(B_ContainerD_bitarray wit,
                                            B_bitarray self, B_bool value) {
    return !B_ContainerD_bitarrayD___contains__(wit, self, value);
}

void B_bitarrayD___serialize__(B_bitarray self, $Serial$state state) {
    uint64_t word_count = B_bitarray_word_count(self->length);
    if (word_count > INT_MAX - 1)
        RAISE_EXC(&B_bitarray_serialization_too_large_error);

    // BITARRAY_ID is above ITEM_ID, so the generic serializer has already
    // emitted the object header and installed self in its back-reference table.
    $ROW row = $add_header(BITARRAY_ID, (int)word_count + 1, state);
    row->blob[0] = ($WORD)(intptr_t)self->length;
    if (word_count > 0)
        memcpy(&row->blob[1], self->data, (size_t)word_count * sizeof(uint64_t));
}

B_bitarray B_bitarrayD___deserialize__(B_bitarray self, $Serial$state state) {
    // The generic deserializer consumed the object header before dispatching
    // here.  Register the object before consuming its packed payload.
    if (!self) {
        self = acton_malloc(sizeof(struct B_bitarray));
        self->$class = &B_bitarrayG_methods;
        B_dictD_setitem(state->done, toB_int(state->row_no - 1), self);
    }

    $ROW row = state->row;
    if (!row || row->class_id != BITARRAY_ID || row->blob_size < 1)
        RAISE_EXC(&B_bitarray_invalid_serialized_error);
    state->row = row->next;
    state->row_no++;

    int64_t length = (int64_t)(intptr_t)row->blob[0];
    if (length < 0)
        RAISE_EXC(&B_bitarray_invalid_serialized_error);
    uint64_t word_count = B_bitarray_word_count(length);
    if (word_count > INT_MAX - 1 || row->blob_size != (int)word_count + 1)
        RAISE_EXC(&B_bitarray_invalid_serialized_error);

    self->$class = &B_bitarrayG_methods;
    B_bitarray_init_storage(self, length, false);
    if (word_count > 0) {
        memcpy(self->data, &row->blob[1], (size_t)word_count * sizeof(uint64_t));
        self->data[word_count - 1] &= B_bitarray_tail_mask(length);
        self->count = 0;
        for (uint64_t i = 0; i < word_count; i++)
            self->count += __builtin_popcountll(self->data[i]);
    }
    return self;
}

// Show/Bool protocol entry points.
B_DEFINE_SHOW(bitarray)
B_DEFINE_BOOL(bitarray)
