// The NotImplemented bodies of json.act, with yyjson.
//
// decode has yyjson parse the text into a document, a list of values on
// malloc, and makes the Acton values from it. The functions of yyjson that read
// a document are inline C, which Zig cannot call, so Val and Doc read it.
//
// encode writes the text itself, on malloc, and calls yyjson for numbers only.
//
// A Decoder and an Encoder hold what is on malloc, and free it when the work is
// done or raises. The collector does not scan malloc memory, and nothing there
// refers to an Acton value.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;
const native = acton.rt.native;

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const List = common.List;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");
const Dict = common.Opaque("struct B_dict");
const DictBase = common.Opaque("struct B_dict_base");
const HashableStr = common.Opaque("struct B_HashableD_str");

pub const c_include =
    \\#include <yyjson.h>
;

pub const c_values = .{
    .{ "INT_ID", @intFromEnum(Id.int) },
    .{ "FLOAT_ID", @intFromEnum(Id.float) },
    .{ "BOOL_ID", @intFromEnum(Id.bool) },
    .{ "STR_ID", @intFromEnum(Id.str) },
    .{ "LIST_ID", @intFromEnum(Id.list) },
    .{ "DICT_ID", @intFromEnum(Id.dict) },
    .{ "I8_ID", @intFromEnum(Id.i8) },
    .{ "I16_ID", @intFromEnum(Id.i16) },
    .{ "I32_ID", @intFromEnum(Id.i32) },
    .{ "I64_ID", @intFromEnum(Id.i64) },
    .{ "U1_ID", @intFromEnum(Id.u1) },
    .{ "U8_ID", @intFromEnum(Id.u8) },
    .{ "U16_ID", @intFromEnum(Id.u16) },
    .{ "U32_ID", @intFromEnum(Id.u32) },
    .{ "U64_ID", @intFromEnum(Id.u64) },
    .{ "BIGINT_ID", @intFromEnum(Id.bigint) },
    .{ "YYJSON_TYPE_RAW", Tag.word(.{ .type = .raw }) },
    .{ "YYJSON_TYPE_NULL", Tag.word(.{ .type = .null }) },
    .{ "(YYJSON_TYPE_BOOL | YYJSON_SUBTYPE_TRUE)", Tag.word(.{ .type = .bool, .subtype = Tag.true_ }) },
    .{ "(YYJSON_TYPE_NUM | YYJSON_SUBTYPE_UINT)", Tag.word(.{ .type = .num, .subtype = Tag.uint }) },
    .{ "(YYJSON_TYPE_NUM | YYJSON_SUBTYPE_SINT)", Tag.word(.{ .type = .num, .subtype = Tag.sint }) },
    .{ "(YYJSON_TYPE_NUM | YYJSON_SUBTYPE_REAL)", Tag.word(.{ .type = .num, .subtype = Tag.real }) },
    .{ "YYJSON_TYPE_STR", Tag.word(.{ .type = .str }) },
    .{ "YYJSON_TYPE_ARR", Tag.word(.{ .type = .arr }) },
    .{ "YYJSON_TYPE_OBJ", Tag.word(.{ .type = .obj }) },
    .{ "YYJSON_TAG_BIT", @bitOffsetOf(Tag, "len") },
    .{ "YYJSON_READ_BIGNUM_AS_RAW", read_bignum_as_raw },
};

// What this file uses of C and of base
pub const c = struct {
    pub extern fn yyjson_read_opts(dat: [*]c_char, len: usize, flags: u32, allocator: ?*const Doc.Allocator, err: *ReadError) ?*Doc;
    pub extern fn yyjson_write_number(val: *const Val, buf: [*]c_char) ?[*]c_char;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn free(ptr: ?*anyopaque) void;

    pub extern fn actStrRead(s: *Str, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actStrFromCStringLengthCopy(s: [*]const c_char, nbytes: i64) *Str;
    pub extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
    pub extern fn actStrChunks(it: *common.Chunks, s: *Str) void;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern var B_HashableD_strG_witness: *HashableStr;
    pub extern fn B_dictG_new(hashwit: *common.Hashable, wit: ?*common.Iterable, iterable: Word) *Dict;
    pub extern fn B_dict_base_setitem(dict: *DictBase, key: Word, value: Word) ?*NoneType;
    pub extern fn B_dict_base_key_iterator(dict: *DictBase) *common.Iterator;
    pub extern fn B_dict_base_values_iterator(dict: *DictBase) *common.Iterator;
    pub extern fn toB_bigint2(digits: [*:0]u8) *Bigint;
    pub extern fn get_str(n: *Bigint.Value) [*:0]u8;
};

// The documents of yyjson //////////////////////////////////////////////////////

// The tag of a value: its type, its subtype, and the bytes of a string or a raw
// number, the elements of an array or the pairs of an object
const Tag = bitpack struct(u64) {
    type: Type,
    subtype: u2 = 0,
    reserved: u3 = 0,
    len: u56 = 0,

    const Type = enum(u3) {
        none = 0,
        // A number as text
        raw = 1,
        null = 2,
        bool = 3,
        num = 4,
        str = 5,
        arr = 6,
        obj = 7,
    };

    // The subtype of a bool that is true, and those of a number
    const true_ = 1;
    const uint = 0;
    const sint = 1;
    const real = 2;

    fn word(tag: Tag) u64 {
        return @bitCast(tag);
    }
};

// struct yyjson_val. The values in an array or an object follow it in memory,
// each with the values in it after it. Those of an object are a key and a value
// in turn.
const Val = extern struct {
    tag_word: u64,
    payload: extern union {
        uint: u64,
        sint: i64,
        real: f64,
        text: [*]u8,
        // The bytes of an array or an object and the values in it
        size: usize,
    },

    pub const c_name = "yyjson_val";
    pub const c_fields = .{ .tag_word = "tag", .payload = "uni" };

    fn tag(v: *const Val) Tag {
        return @bitCast(v.tag_word);
    }

    // The text of a string or a raw number
    fn text(v: *const Val) []const u8 {
        return v.payload.text[0..v.tag().len];
    }

    fn first(v: *const Val) *const Val {
        return &@as([*]const Val, @ptrCast(v))[1];
    }

    // The value after v and the values in it
    fn next(v: *const Val) *const Val {
        return switch (v.tag().type) {
            .arr, .obj => @ptrCast(@alignCast(@as([*]const u8, @ptrCast(v)) + v.payload.size)),
            else => v.first(),
        };
    }

    // The Acton value of v
    fn decode(v: *const Val) Word {
        return switch (v.tag().type) {
            .none => unreachable,
            .raw => v.decodeRaw(),
            .null => null,
            .bool => native.bool.box(v.tag().subtype == Tag.true_),
            .num => switch (v.tag().subtype) {
                Tag.real => native.float.box(v.payload.real),
                Tag.sint => native.int.box(v.payload.sint),
                else => if (std.math.cast(i64, v.payload.uint)) |n| native.int.box(n) else native.u64.box(v.payload.uint),
            },
            .str => newStr(v.text()),
            .arr => v.decodeList(),
            .obj => v.decodeDict(),
        };
    }

    fn decodeList(v: *const Val) *List {
        const n = v.tag().len;
        const list = c.B_listD_new(n);
        var item = v.first();
        for (0..n) |_| {
            _ = c.B_list_base_append(@ptrCast(list), item.decode());
            item = item.next();
        }
        return list;
    }

    fn decodeDict(v: *const Val) *Dict {
        const dict = c.B_dictG_new(@ptrCast(@alignCast(c.B_HashableD_strG_witness)), null, null);
        var key = v.first();
        for (0..v.tag().len) |_| {
            const name = newStr(key.text());
            const value = key.next();
            _ = c.B_dict_base_setitem(@ptrCast(dict), name, value.decode());
            key = value.next();
        }
        return dict;
    }

    // yyjson leaves a number as text if it is an integer that fits neither i64
    // nor u64, or too large for a float
    fn decodeRaw(v: *const Val) *Bigint {
        const number = v.text();
        if (std.mem.findAny(u8, number, ".eE") != null)
            common.raise(&common.c.B_ValueErrorG_methods.class, "JSON floating-point number is out of range");
        // The document is private and parsed, so the byte after the number,
        // which is in no string, can become the NUL that ends its digits
        v.payload.text[number.len] = 0;
        return c.toB_bigint2(v.payload.text[0..number.len :0].ptr);
    }
};

// struct yyjson_doc
const Doc = extern struct {
    root: *const Val,
    allocator: Allocator,
    dat_read: usize,
    val_read: usize,
    // The text of the document, to which its strings refer
    str_pool: ?*anyopaque,

    pub const c_name = "yyjson_doc";
    pub const c_fields = .{ .allocator = "alc" };

    const Allocator = extern struct {
        malloc: ?*const anyopaque,
        realloc: ?*const anyopaque,
        free: *const fn (ctx: ?*anyopaque, ptr: ?*anyopaque) callconv(.c) void,
        ctx: ?*anyopaque,

        pub const c_name = "yyjson_alc";
    };

    // yyjson_doc_free
    fn free(doc: *Doc) void {
        const allocator = doc.allocator;
        if (doc.str_pool) |pool| allocator.free(allocator.ctx, pool);
        allocator.free(allocator.ctx, doc);
    }
};

const ReadError = extern struct {
    code: u32,
    msg: [*:0]const u8,
    pos: usize,

    pub const c_name = "yyjson_read_err";
};

// The option of yyjson_read_opts to keep a number that fits no other type as
// text
const read_bignum_as_raw = 1 << 7;

fn newStr(s: []const u8) *Str {
    return c.actStrFromCStringLengthCopy(@ptrCast(s.ptr), @intCast(s.len));
}

// decode //////////////////////////////////////////////////////////////////////

const Decoder = struct {
    data: *Str,
    // The type of the value that the text must hold
    root: Tag.Type,
    result: Word = null,
    // What to free
    doc: ?*Doc = null,
    // The bytes of data, if it is a node
    copy: ?[*]u8 = null,

    fn run(d: *Decoder) Word {
        const raised = common.catching(d, decodeDoc);
        if (d.doc) |doc| doc.free();
        c.free(d.copy);
        if (raised) |e| common.c.@"$RAISE"(e);
        return d.result;
    }

    fn decodeDoc(d: *Decoder) void {
        var err: ReadError = undefined;
        // yyjson parses a copy that it makes of the text
        d.doc = c.yyjson_read_opts(@ptrCast(@constCast(c.actStrRead(d.data, &d.copy))), @intCast(d.data.nbytes), read_bignum_as_raw, null, &err);
        c.free(d.copy);
        d.copy = null;
        const doc = d.doc orelse
            common.raiseValueError(common.c.@"$FORMAT"("JSON parsing error: %s (%u) at position %llu", err.msg, err.code, @as(c_ulonglong, err.pos)));
        if (doc.root.tag().type != d.root) {
            const class = &common.c.B_ValueErrorG_methods.class;
            if (d.root == .obj) common.raise(class, "JSON root is not an object");
            common.raise(class, "JSON root is not an array");
        }
        d.result = doc.root.decode();
    }
};

pub fn _decode(data: *Str) callconv(.c) *Dict {
    var d: Decoder = .{ .data = data, .root = .obj };
    return @ptrCast(d.run().?);
}

pub fn _decode_list(data: *Str) callconv(.c) *List {
    var d: Decoder = .{ .data = data, .root = .arr };
    return @ptrCast(@alignCast(d.run().?));
}

// encode //////////////////////////////////////////////////////////////////////

// The class ids in registration.h of the types that JSON has values for
const Id = enum(c_int) {
    int = 2,
    float = 3,
    bool = 5,
    str = 6,
    list = 7,
    dict = 8,
    i8 = 54,
    i16 = 55,
    i32 = 56,
    i64 = 57,
    u1 = 58,
    u8 = 59,
    u16 = 60,
    u32 = 61,
    u64 = 62,
    bigint = 63,
    _,
};

const Object = extern struct {
    class: *const Class,
};

const Bigint = extern struct {
    class: *Class,
    val: Value,

    pub const c_name = "struct B_bigint";

    const Value = extern struct {
        n: ?[*]u64,
        size: i64,
        alloc: i64,

        pub const c_name = "zz_struct";
    };
};

const Encoder = struct {
    data: Word,
    pretty: bool,
    bigint_as_string: bool,
    result: ?*Str = null,
    // The piece of the text being written, which has room for capacity bytes,
    // and the bytes in the pieces before it
    piece: ?*Piece = null,
    capacity: usize = 0,
    len: usize = 0,
    before: usize = 0,
    // The bytes in the text beyond one for each char
    extra: usize = 0,
    // Whether there was a number that JSON cannot express
    not_finite: bool = false,

    // A part of the text, each larger than the one before. The bytes follow it.
    const Piece = struct {
        previous: ?*Piece,
        // Set when the next piece starts
        len: usize = 0,

        fn bytes(piece: *Piece) [*]u8 {
            return @as([*]u8, @ptrCast(piece)) + @sizeOf(Piece);
        }
    };

    fn run(e: *Encoder) *Str {
        const raised = common.catching(e, encodeRoot);
        while (e.piece) |piece| {
            e.piece = piece.previous;
            c.free(piece);
        }
        if (raised) |ex| common.c.@"$RAISE"(ex);
        return e.result.?;
    }

    fn encodeRoot(e: *Encoder) void {
        e.value(e.data, null, 0);
        // A value of a type that JSON does not have raises first, wherever it is
        if (e.not_finite)
            common.raise(&common.c.B_ValueErrorG_methods.class, "JSON encoding error: nan or inf number is not allowed");
        e.result = e.str();
    }

    // The text as a str, filled from its end
    fn str(e: *const Encoder) *Str {
        var end = e.before + e.len;
        const res = c.actStrUnfilled(@intCast(end - e.extra), @intCast(end));
        const to = @constCast(res.bytes.?);
        var len = e.len;
        var piece = e.piece.?;
        while (true) {
            end -= len;
            @memcpy(to[end..][0..len], piece.bytes());
            piece = piece.previous orelse return res;
            len = piece.len;
        }
    }

    // Where n more bytes go, for the caller to write and count in len
    inline fn room(e: *Encoder, n: usize) [*]u8 {
        if (e.capacity - e.len < n) e.startPiece(n);
        return e.piece.?.bytes() + e.len;
    }

    noinline fn startPiece(e: *Encoder, n: usize) void {
        const capacity = @max(n, 2 * e.capacity, 256);
        const piece: *Piece = @ptrCast(@alignCast(c.malloc(@sizeOf(Piece) + capacity) orelse common.raiseNoMemory()));
        piece.* = .{ .previous = e.piece };
        if (e.piece) |previous| previous.len = e.len;
        e.before += e.len;
        e.piece = piece;
        e.capacity = capacity;
        e.len = 0;
    }

    inline fn ascii(e: *Encoder, s: []const u8) void {
        @memcpy(e.room(s.len), s);
        e.len += s.len;
    }

    // The end of a line of pretty text and the indent of the next one
    fn line(e: *Encoder, depth: usize) void {
        if (!e.pretty) return;
        const n = 4 * depth;
        // Without a call of memset for the usual few spaces
        const few = 32;
        const to = e.room(1 + @max(n, few));
        to[0] = '\n';
        to[1..][0..few].* = @splat(' ');
        if (n > few) @memset(to[1 + few ..][0 .. n - few], ' ');
        e.len += 1 + n;
    }

    // Writes v, which is in depth lists and dicts. key is the key of v in the
    // dict that holds it, or null in a list, and names v in an error.
    fn value(e: *Encoder, v: Word, key: ?*Str, depth: usize) void {
        const object: *const Object = @ptrCast(@alignCast(v orelse return e.ascii("null")));
        switch (@as(Id, @enumFromInt(object.class.class_id))) {
            .int, .i64 => e.sint(native.int, v),
            .i32 => e.sint(native.i32, v),
            .i16 => e.sint(native.i16, v),
            .i8 => e.sint(native.i8, v),
            .u64 => e.uint(native.u64, v),
            .u32 => e.uint(native.u32, v),
            .u16 => e.uint(native.u16, v),
            .u8 => e.uint(native.u8, v),
            .u1 => e.uint(native.u1, v),
            .float => {
                const x = unbox(native.float, v);
                if (std.math.isFinite(x)) e.number(Tag.real, .{ .real = x }) else e.not_finite = true;
            },
            .bool => e.ascii(if (unbox(native.bool, v)) "true" else "false"),
            .str => e.string(@ptrCast(@alignCast(v))),
            .bigint => e.bigint(@ptrCast(@alignCast(v))),
            .list => e.list(@ptrCast(@alignCast(v)), depth),
            .dict => e.dict(@ptrCast(v), depth),
            _ => raiseUnknown(object.class.name.?, key),
        }
    }

    fn unbox(comptime Box: type, v: Word) Box.Raw {
        return acton.rt.unbox(Box, v);
    }

    fn sint(e: *Encoder, comptime Box: type, v: Word) void {
        e.number(Tag.sint, .{ .sint = unbox(Box, v) });
    }

    fn uint(e: *Encoder, comptime Box: type, v: Word) void {
        e.number(Tag.uint, .{ .uint = unbox(Box, v) });
    }

    fn number(e: *Encoder, subtype: u2, payload: @FieldType(Val, "payload")) void {
        // The most that yyjson writes, with a NUL at the end
        const to: [*]c_char = @ptrCast(e.room(40));
        const val: Val = .{ .tag_word = Tag.word(.{ .type = .num, .subtype = subtype }), .payload = payload };
        e.len += c.yyjson_write_number(&val, to).? - to;
    }

    fn bigint(e: *Encoder, v: *Bigint) void {
        const digits = std.mem.span(c.get_str(&v.val));
        if (e.bigint_as_string) e.ascii("\"");
        e.ascii(digits);
        if (e.bigint_as_string) e.ascii("\"");
    }

    fn list(e: *Encoder, v: *const List, depth: usize) void {
        if (v.length == 0) return e.ascii("[]");
        e.ascii("[");
        for (v.elements(), 0..) |elem, i| {
            if (i > 0) e.ascii(",");
            e.line(depth + 1);
            e.value(elem, null, depth + 1);
        }
        e.line(depth);
        e.ascii("]");
    }

    fn dict(e: *Encoder, v: *DictBase, depth: usize) void {
        const keys = c.B_dict_base_key_iterator(v);
        const values = c.B_dict_base_values_iterator(v);
        var next = keys.next();
        if (next == null) return e.ascii("{}");
        e.ascii("{");
        while (next) |word| {
            const key: *Str = @ptrCast(@alignCast(word.?));
            e.line(depth + 1);
            e.string(key);
            e.ascii(if (e.pretty) ": " else ":");
            e.value(values.next().?, key, depth + 1);
            next = keys.next();
            if (next != null) e.ascii(",");
        }
        e.line(depth);
        e.ascii("}");
    }

    fn string(e: *Encoder, s: *Str) void {
        e.ascii("\"");
        if (s.bytes) |bytes| e.escaped(bytes[0..@intCast(s.nbytes)]) else e.escapedChunks(s);
        e.extra += @intCast(s.nbytes - s.nchars);
        e.ascii("\"");
    }

    // Out of line, so that the cursor over the chunks is not in the frame of
    // value, which calls itself
    noinline fn escapedChunks(e: *Encoder, s: *Str) void {
        var it: common.Chunks = undefined;
        c.actStrChunks(&it, s);
        var p: [*]const u8 = undefined;
        var n: i64 = undefined;
        while (common.c.actChunkNext(&it, &p, &n)) e.escaped(p[0..@intCast(n)]);
    }

    // Writes s with an escape for each char that a JSON string cannot hold.
    // Those are ASCII, and the bytes of any other char are all 0x80 or more.
    fn escaped(e: *Encoder, s: []const u8) void {
        const width = 16;
        const Block = @Vector(width, u8);
        var pieces = std.mem.window(u8, s, 4096, 4096);
        while (pieces.next()) |piece| {
            // A byte takes 6 bytes at most, and escapes are written 8 at a time
            const start = e.room(6 * piece.len + 8);
            var to = start;
            var from = piece;
            while (from.len > 0) {
                const n = @min(from.len, width);
                if (n == width) {
                    const block: Block = from[0..width].*;
                    const special = (block < @as(Block, @splat(' '))) | (block == @as(Block, @splat('"'))) | (block == @as(Block, @splat('\\')));
                    if (!@reduce(.Or, special)) {
                        to[0..width].* = block;
                        to += width;
                        from = from[width..];
                        continue;
                    }
                }
                for (from[0..n]) |b| {
                    to[0..8].* = escapes[b];
                    to += escapes[b][7];
                }
                from = from[n..];
            }
            e.len += to - start;
        }
    }

    // What stands for each byte in a JSON string, with its length at the end
    const escapes: [256][8]u8 = blk: {
        var table: [256][8]u8 = undefined;
        for (&table, 0..) |*entry, b| {
            const text = switch (b) {
                '"' => "\\\"",
                '\\' => "\\\\",
                '\n' => "\\n",
                '\r' => "\\r",
                '\t' => "\\t",
                0x08 => "\\b",
                0x0C => "\\f",
                else => if (b < ' ') std.fmt.comptimePrint("\\u{X:0>4}", .{b}) else &[_]u8{b},
            };
            entry.* = @splat(0);
            @memcpy(entry[0..text.len], text);
            entry[7] = text.len;
        }
        break :blk table;
    };

    fn raiseUnknown(class: [*:0]const u8, key: ?*Str) noreturn {
        @branchHint(.cold);
        const format = common.c.@"$FORMAT";
        const name = key orelse common.raiseValueError(format("stdQ_jsonQ_encode_list: unknown type: %s", class));
        // Not all by the format, as a NUL in the key would end it there
        const parts = [_]*Str{ format("stdQ_jsonQ_encode_dict: for key "), name, format(" unknown type: %s", class) };
        var nchars: i64 = 0;
        var nbytes: i64 = 0;
        for (parts) |part| {
            nchars += part.nchars;
            nbytes += part.nbytes;
        }
        const message = c.actStrUnfilled(nchars, nbytes);
        var to = @constCast(message.bytes.?);
        for (parts) |part| {
            const bytes = common.strData(part);
            @memcpy(to, bytes);
            to += bytes.len;
        }
        common.raiseValueError(message);
    }
};

pub fn _encode(data: *Dict, pretty: bool, bigint_as_string: bool) callconv(.c) *Str {
    var e: Encoder = .{ .data = data, .pretty = pretty, .bigint_as_string = bigint_as_string };
    return e.run();
}

pub fn _encode_list(data: *List, pretty: bool, bigint_as_string: bool) callconv(.c) *Str {
    var e: Encoder = .{ .data = data, .pretty = pretty, .bigint_as_string = bigint_as_string };
    return e.run();
}

// The generated C of the module calls it, and there is nothing to do
fn extInit() callconv(.c) void {}

pub const c_exports = .{
    .{ "stdQ_jsonQ___ext_init__", &extInit },
    .{ "stdQ_jsonQ__decode", &_decode },
    .{ "stdQ_jsonQ__decode_list", &_decode_list },
    .{ "stdQ_jsonQ__encode", &_encode },
    .{ "stdQ_jsonQ__encode_list", &_encode_list },
};
