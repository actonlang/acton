// Serialization: an object as a list of rows, struct $ROW, one for each
// object that it reaches, with a header row of its class id before the rows
// of its fields. A second visit of an object, or an actor that globmap names,
// is a row of the negated class id and the number of the first row of the
// object, or the key of the actor. Deserialization reads the rows in the same
// order and calls the __deserialize__ of each class, which the class id
// names.
//
// serialize.h is what C sees: the rows, the state of a serialization, the
// layouts of the closures that the compiler makes, and the declarations of
// what this file exports. ../c_checks.zig checks them against the Zig code.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const class_hierarchy = @import("class_hierarchy.zig");
const int = @import("int.zig");
const registration = @import("registration.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Row = common.Row;
const State = common.State;
const Hasher = common.Hasher;
const Kind = common.Kind;
const Serializable = class_hierarchy.Serializable;
const NoneType = common.Opaque("struct B_NoneType");
const Value = common.Opaque("struct B_value");
const Dict = @import("dict.zig").Dict;
const HashableInt = common.Opaque("struct B_HashableD_int");

const Bytes = common.Bytes;

// The class ids that this file tests, beyond the fixed ones of registration.zig
const item_id = 14;
const actor_id = 16;
// The length that a str or bytes can have at most
const max_str_len = std.math.maxInt(i64) / 8;

// The values of C constants
pub const c_values = .{
    .{ "ITEM_ID", item_id },
    .{ "ACTOR_ID", actor_id },
    .{ "MAX_STR_LEN", max_str_len },
    .{ "$CLOSURE_REF", closure_ref },
};

const none_id = registration.id("NONE_ID");
const cptr_id = registration.id("CPTR_ID");

// What this file uses of C
pub const c = struct {
    pub extern fn acton_malloc(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_atomic(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count(size: usize, kind: c_int) ?*anyopaque;
    pub extern fn free(p: ?*anyopaque) void;
    pub extern var B_HashableG_methods: Class;
    pub extern var B_HashableD_intG_witness: *HashableInt;
    pub extern fn actBytesRead(b: *Bytes, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actBytesUnfilled(len: i64) *Bytes;
};

// The ValueError of message, raised in place of a serialization that cannot
// be made or read
fn raise(comptime message: []const u8) noreturn {
    common.raise(&common.c.B_ValueErrorG_methods.class, message);
}

// The witness of the dict of the objects that a serialization has done:
// words equal by identity ////////////////////////////////////////////////////

const WordWitness = extern struct {
    class: *const HashableClass,
};

// struct B_HashableG_class in the generated __builtin__.h
pub const HashableClass = extern struct {
    class: Class,
    __init__: *const fn (*WordWitness) callconv(.c) ?*NoneType,
    __serialize__: *const fn (*WordWitness, *State) callconv(.c) void,
    __deserialize__: *const fn (?*WordWitness, ?*State) callconv(.c) *WordWitness,
    __eq__: *const fn (*WordWitness, Word, Word) callconv(.c) bool,
    __ne__: *const fn (*WordWitness, Word, Word) callconv(.c) bool,
    hash: *const fn (*WordWitness, Word, *Hasher) callconv(.c) ?*NoneType,

    pub const c_name = "struct B_HashableG_class";
    pub const c_fields = .{ .class = "" };
};

fn wordInit(_: *WordWitness) callconv(.c) ?*NoneType {
    return null;
}

fn wordSerialize(_: *WordWitness, _: *State) callconv(.c) void {}

fn wordDeserialize(_: ?*WordWitness, state: ?*State) callconv(.c) *WordWitness {
    const w = common.cleared(WordWitness, comptime common.kindOf(WordWitness), &word_class);
    register(w, state.?);
    return w;
}

fn wordEq(_: *WordWitness, a: Word, b: Word) callconv(.c) bool {
    return a == b;
}

fn wordNe(_: *WordWitness, a: Word, b: Word) callconv(.c) bool {
    return a != b;
}

fn wordHash(_: *WordWitness, a: Word, h: *Hasher) callconv(.c) ?*NoneType {
    h.wyhash.update(std.mem.asBytes(&a));
    return null;
}

var word_class: HashableClass = .{
    .class = .{ .name = "B_HashableD_WORD", .descriptor = common.descriptor(WordWitness), .superclass = &c.B_HashableG_methods },
    .__init__ = wordInit,
    .__serialize__ = wordSerialize,
    .__deserialize__ = wordDeserialize,
    .__eq__ = wordEq,
    .__ne__ = wordNe,
    .hash = wordHash,
};

var word_witness: WordWitness = .{ .class = &word_class };

// The dict of done ////////////////////////////////////////////////////////////

// The objects that are serialized or restored, with the numbers of their rows
fn doneOf(state: *State) *Dict {
    return @ptrCast(@alignCast(state.done));
}

// Whether x, of class id, has been serialized: then a row refers to the first
// time. Else x is registered under the number of the next row.
pub fn serializedBefore(x: Word, id: c_int, state: *State) bool {
    if (doneOf(state).get(x, null)) |first| {
        const row_no: *common.Int = @ptrCast(@alignCast(first));
        valSerialize(-id, &row_no.val, state);
        return true;
    }
    _ = doneOf(state).setitem(x, int.boxed(state.row_no));
    return false;
}

// The object that row, from serializedBefore, stands for
pub fn restoredBefore(row: *Row, state: *State) Word {
    if (row.class_id >= 0) return null;
    return byRow(@bitCast(@intFromPtr(row.blob()[0])), state);
}

// The object that a deserialization made of the rows from row_no on
pub fn byRow(row_no: i64, state: *State) Word {
    return doneOf(state).get(int.boxed(row_no), null);
}

// The next object, an int
pub fn unboxed(state: *State) *common.Int {
    return @ptrCast(@alignCast(stepDeserialize(state).?));
}

// $DREGISTER in common.h: registers x, which a deserializer allocated, under
// the number of its row, before its attributes are restored: they may lead
// back to it
pub fn register(x: Word, state: *State) void {
    _ = doneOf(state).setitem(int.boxed(state.row_no - 1), x);
}

// The idict or iset to restore, registered under the number of its row
pub fn restoredValue(comptime D: type, class: *Class, restored: ?*D, state: *State) *D {
    const d = restored orelse d: {
        const d = common.cleared(D, common.kindOf(D), class);
        register(d, state);
        break :d d;
    };
    d.class = class;
    return d;
}

// $dregister, register for Zig outside base, which cannot use the macro
fn dregister(x: Word, state: *State) callconv(.c) void {
    register(x, state);
}

// A new state, whose dict of done finds its keys by hashwit
fn newState(hashwit: *anyopaque, globmap: ?*const Globmap, row_no: i64, row: ?*Row) *State {
    const state: *State = @ptrCast(@alignCast(c.acton_malloc(@sizeOf(State)) orelse common.raiseNoMemory()));
    state.* = .{
        .name = null,
        .done = Dict.new(@ptrCast(@alignCast(hashwit)), null, null),
        .globmap = globmap,
        .row_no = row_no,
        .row = row,
        .fst = null,
    };
    return state;
}

const Globmap = fn (Word) callconv(.c) Word;

// Rows ////////////////////////////////////////////////////////////////////////

// A new row of blob_size words, cleared
fn newRow(blob_size: c_int) ?*Row {
    const n: usize = @intCast(blob_size);
    return @ptrCast(@alignCast(c.acton_malloc(2 * @sizeOf(c_int) + (n + 1) * @sizeOf(Word))));
}

fn blobBytes(row: *Row) [*]u8 {
    return @ptrCast(row.blob());
}

// Appends row to the rows of state. The serializer holds state in a local
// since its allocation, so only the previous row needs the barrier.
fn enqueue(state: *State, row: *Row) void {
    if (state.row) |last| wbar.store(&last.next, row) else state.fst = row;
    state.row = row;
}

// The rows that a deserialization reads, which no object holds yet
const RowList = struct {
    fst: ?*Row = null,
    last: ?*Row = null,

    fn append(list: *RowList, row: *Row) void {
        if (list.last) |last| wbar.store(&last.next, row) else list.fst = row;
        list.last = row;
    }
};

// Appends a row of class_id with room for blob_size words
fn addHeader(class_id: c_int, blob_size: i64, state: *State) callconv(.c) *Row {
    // A row keeps the size of its blob as an int
    if (blob_size > std.math.maxInt(c_int)) raise("serialize: object too large");
    const row = newRow(@intCast(blob_size)) orelse common.raiseNoMemory();
    row.class_id = class_id;
    state.row_no += 1;
    row.blob_size = @intCast(blob_size);
    row.next = null;
    enqueue(state, row);
    return row;
}

// Small steps of a serialization //////////////////////////////////////////////

fn methodsOf(class_id: c_int) *const class_hierarchy.SerializableClass {
    return @ptrCast(@alignCast(registration.methodsOf(class_id)));
}

// Serializes self, a header row and its fields, or a row that refers to its
// first serialization or to the actor that globmap gives its key
fn stepSerialize(self: Word, state: *State) callconv(.c) void {
    const x: *Serializable = @ptrCast(@alignCast(self orelse {
        _ = addHeader(none_id, 0, state);
        return;
    }));
    const class_id = x.class.class.class_id;
    // An unregistered class would serialize without a header row, which
    // misaligns the blob and corrupts deserialization
    if (class_id == Class.unassigned) raise("serialize: class not registered");
    // The builtin types of Acton serialize by hand
    if (class_id <= item_id) return x.class.__serialize__.?(x, state);
    // This also catches Msg and Cont, which reach their actor
    if (state.globmap == null and registration.issubtype(class_id, actor_id)) raise("serialize: cannot serialize actors");
    if (state.globmap) |globmap| {
        var key: i64 = @bitCast(@intFromPtr(globmap(self)));
        if (key < 0) return valSerialize(-class_id, &key, state);
    }
    if (serializedBefore(self, class_id, state)) return;
    _ = addHeader(class_id, 0, state);
    x.class.__serialize__.?(x, state);
}

fn stepDeserialize(state: *State) callconv(.c) Word {
    const id = state.row.?.class_id;
    if (@abs(id) <= item_id) return @ptrCast(methodsOf(@intCast(@abs(id))).__deserialize__.?(null, state));
    const row = state.takeRow();
    if (row.class_id < 0) {
        const key: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        if (key < 0) return state.globmap.?(@ptrFromInt(@as(usize, @bitCast(key))));
        return byRow(key, state);
    }
    const key = state.row_no - 1;
    const res: Word = @ptrCast(methodsOf(row.class_id).__deserialize__.?(null, state));
    // Classes with recursive fields register before they restore them. The
    // decoders of scalars return a value without doing so, but the serializer
    // can still emit back references to their boxes.
    _ = doneOf(state).setitem(int.boxed(key), res);
    return res;
}

// The size of an unboxed value of the type that class_id names. Every other
// class id stands for a word, such as an int, a float, a length or a back
// reference. A cptr keeps none of its bytes: its row holds a zero word, and a
// restore gives NULL whatever the row holds.
fn valSize(class_id: c_int) usize {
    return switch (class_id) {
        cptr_id => 0,
        registration.id("BOOL_ID"), registration.id("U1_ID"), registration.id("I8_ID"), registration.id("U8_ID") => 1,
        registration.id("I16_ID"), registration.id("U16_ID") => 2,
        registration.id("I32_ID"), registration.id("U32_ID") => 4,
        else => @sizeOf(Word),
    };
}

// A row of class_id with the value at val. val may point at a field narrower
// than a word at the end of an object, so only the value's own bytes are
// read. The new row is cleared, so its word holds the value followed by
// zeros.
fn valSerialize(class_id: c_int, val: *anyopaque, state: *State) callconv(.c) void {
    const row = addHeader(class_id, 1, state);
    const n = valSize(class_id);
    @memcpy(blobBytes(row)[0..n], @as([*]const u8, @ptrCast(val))[0..n]);
}

fn valDeserialize(state: *State) callconv(.c) Word {
    return state.takeRow().blob()[0];
}

// The closures that the compiler makes ////////////////////////////////////////

// struct $ClosureField in serialize.h: a capture of a closure, at offset in
// it, size bytes of the type of class_id, or a reference, closure_ref
pub const ClosureField = extern struct {
    offset: usize,
    size: usize,
    class_id: c_int,

    pub const c_name = "struct $ClosureField";
};

// $CLOSURE_REF
pub const closure_ref = 0;

// struct $ClosureLayout in serialize.h: a closure of size bytes, its class,
// the kind that closureDeserialize allocates it in and its captures
pub const ClosureLayout = extern struct {
    size: usize,
    methods: *const anyopaque,
    kind: c_int,
    field_count: usize,
    fields: [*]const ClosureField,

    pub const c_name = "struct $ClosureLayout";
};

pub fn closureSerialize(self: *anyopaque, layout: *const ClosureLayout, state: *State) callconv(.c) void {
    const object: [*]const u8 = @ptrCast(self);
    for (layout.fields[0..layout.field_count]) |*field| {
        var value: Word = null;
        // A narrow capture must not read past its field or the closure
        @memcpy(std.mem.asBytes(&value)[0..field.size], object[field.offset..][0..field.size]);
        if (field.class_id == closure_ref)
            stepSerialize(value, state)
        else
            valSerialize(field.class_id, @ptrCast(&value), state);
    }
}

// An object of class methods in kind, which is no constant here, as acton_new
// in rts/common.h makes it
fn newIn(size: usize, methods: *const anyopaque, kind: c_int) *anyopaque {
    if (kind == @intFromEnum(Kind.class)) return common.make(.class, methods, size);
    const first_count = @intFromEnum(Kind.count(1));
    const p = if (@as(c_uint, @bitCast(kind -% first_count)) < common.count_kinds)
        c.acton_malloc_count(size, kind)
    else if (kind == @intFromEnum(Kind.pointer_free))
        c.acton_malloc_atomic(size)
    else
        c.acton_malloc(size);
    const object = p orelse common.raiseNoMemory();
    @as(**const anyopaque, @ptrCast(@alignCast(object))).* = methods;
    return object;
}

// Restores the captures of self, allocated here if it is null. With state
// null, the allocation-only phase, it only allocates.
pub fn closureDeserialize(restored: Word, layout: *const ClosureLayout, state: ?*State) callconv(.c) *anyopaque {
    const self = restored orelse self: {
        const x = newIn(layout.size, layout.methods, layout.kind);
        // Register before restoring captures: they may lead back to x
        register(x, state orelse return x);
        break :self x;
    };
    const s = state.?;
    const object: [*]u8 = @ptrCast(self);
    for (layout.fields[0..layout.field_count]) |*field| {
        var value = if (field.class_id == closure_ref) stepDeserialize(s) else valDeserialize(s);
        // A cptr comes back NULL whatever its row holds
        if (field.class_id == cptr_id) value = null;
        const slot = object + field.offset;
        @memcpy(slot[0..field.size], std.mem.asBytes(&value)[0..field.size]);
        // The --db restore fills closures that an earlier pass allocated
        if (field.class_id == closure_ref) wbar.after(slot, value);
    }
    return self;
}

// Serializations of objects ///////////////////////////////////////////////////

fn serialize(s: ?*Serializable, globmap: ?*const Globmap) callconv(.c) ?*Row {
    const state = newState(&word_witness, globmap, 0, null);
    stepSerialize(s, state);
    return state.fst;
}

// The rows of self, an actor, without the test of its class
fn globSerialize(self: *Serializable, globmap: ?*const Globmap) callconv(.c) ?*Row {
    const state = newState(&word_witness, globmap, 0, null);
    _ = addHeader(self.class.class.class_id, 0, state);
    self.class.__serialize__.?(self, state);
    return state.fst;
}

fn deserialize(row: ?*Row, globmap: ?*const Globmap) callconv(.c) ?*Serializable {
    const state = newState(c.B_HashableD_intG_witness, globmap, 0, row);
    return @ptrCast(@alignCast(stepDeserialize(state)));
}

// Restores self, an actor, from row, its header, and the rows after it
fn globDeserialize(self: *Serializable, row: *Row, globmap: ?*const Globmap) callconv(.c) ?*Serializable {
    const state = newState(c.B_HashableD_intG_witness, globmap, 1, row.next);
    return self.class.__deserialize__.?(self, state);
}

// The rows as bytes and back //////////////////////////////////////////////////

// Each row is written as its class_id (int) and blob_size (int), followed by
// blob_size words of blob data. The in-memory next pointer is never written.

fn rowsToBytes(rows: ?*Row) *Bytes {
    var size: i64 = 0;
    var r = rows;
    while (r) |row| : (r = row.next)
        size += 2 * @sizeOf(c_int) + @as(i64, row.blob_size) * @sizeOf(Word);
    if (size > max_str_len) raise("serialize: object graph too large");
    const res = c.actBytesUnfilled(size);
    var p = common.bytesBuffer(res).ptr;
    r = rows;
    while (r) |row| : (r = row.next) {
        p[0..4].* = @bitCast(row.class_id);
        p[4..8].* = @bitCast(row.blob_size);
        p += 8;
        const n: usize = @as(usize, @intCast(row.blob_size)) * @sizeOf(Word);
        @memcpy(p[0..n], blobBytes(row)[0..n]);
        p += n;
    }
    return res;
}

// Frees copy, a malloc'd copy of the bytes of a node, and raises the
// ValueError of message
inline fn fail(copy: ?[*]u8, comptime message: []const u8) noreturn {
    c.free(copy);
    raise(message);
}

// The rows of the len bytes at bytes, which are copy if it is not null. Each
// raise frees copy first.
fn bytesToRows(bytes: [*]const u8, len: i64, copy: ?[*]u8) *Row {
    var list: RowList = .{};
    var p = bytes;
    var remaining = len;
    while (remaining > 0) {
        if (remaining < 2 * @sizeOf(c_int)) fail(copy, "deserialize: truncated row header");
        const class_id: c_int = @bitCast(p[0..4].*);
        const blob_size: c_int = @bitCast(p[4..8].*);
        p += 8;
        remaining -= 8;
        if (blob_size < 0) fail(copy, "deserialize: invalid blob size");
        const blob_bytes = @as(i64, blob_size) * @sizeOf(Word);
        if (remaining < blob_bytes) fail(copy, "deserialize: truncated row data");
        const row = newRow(blob_size) orelse {
            c.free(copy);
            common.raiseNoMemory();
        };
        row.next = null;
        row.class_id = class_id;
        row.blob_size = blob_size;
        const n: usize = @intCast(blob_bytes);
        @memcpy(blobBytes(row)[0..n], p[0..n]);
        p += n;
        remaining -= blob_bytes;
        list.append(row);
    }
    return list.fst orelse fail(copy, "deserialize: empty input");
}

// The builtins serialize() and deserialize() of Acton
fn builtinSerialize(obj: ?*Value) callconv(.c) *Bytes {
    return rowsToBytes(serialize(@ptrCast(@alignCast(obj)), null));
}

fn builtinDeserialize(data: *Bytes) callconv(.c) ?*Value {
    // The bytes of a node come from a malloc'd copy
    var copy: ?[*]u8 = null;
    const rows = bytesToRows(c.actBytesRead(data, &copy), data.nbytes, copy);
    c.free(copy);
    return @ptrCast(deserialize(rows, null));
}

// What this file exports
pub const c_exports = .{
    .{ "$add_header", &addHeader },
    .{ "$step_serialize", &stepSerialize },
    .{ "$step_deserialize", &stepDeserialize },
    .{ "$dregister", &dregister },
    .{ "$val_serialize", &valSerialize },
    .{ "$val_deserialize", &valDeserialize },
    .{ "$closure_serialize", &closureSerialize },
    .{ "$closure_deserialize", &closureDeserialize },
    .{ "$serialize", &serialize },
    .{ "$glob_serialize", &globSerialize },
    .{ "$deserialize", &deserialize },
    .{ "$glob_deserialize", &globDeserialize },
    .{ "B_serialize", &builtinSerialize },
    .{ "B_deserialize", &builtinDeserialize },
};

comptime {
    common.exportAll(@This());
}
