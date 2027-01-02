// Tests of the containers written in Zig, without the C runtime: what they need
// of it are the stand-ins below. The values of the first tests are built at
// compile time and read at run time.

const std = @import("std");
const common = @import("common.zig");
const ilist = @import("ilist_tree.zig");
const hash_table = @import("hash_table.zig");
const slot_table = @import("slot_table.zig");
const Idict = @import("idict.zig").Idict;
const Iset = @import("iset.zig").Iset;

const expect = std.testing.expect;
const expectEqual = std.testing.expectEqual;
const Word = common.Word;
const Class = common.Class;
const Hashable = common.Hashable;

// Stand-ins for the runtime ///////////////////////////////////////////////////

export var acton_gc_dirty_bits: ?[*]volatile usize = null;

// The kind of the latest allocation: 0 pointer-free, 1 normal, 4 the class
// kind and 5 to 11 the count kinds. malloc has no kind and sets -1.
var last_kind: c_int = -1;

fn mallocKind(kind: c_int, size: usize) ?*anyopaque {
    last_kind = kind;
    return std.c.calloc(1, size);
}

fn mallocNormal(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(1, size);
}

fn mallocAtomic(size: usize) callconv(.c) ?*anyopaque {
    last_kind = 0;
    return std.c.malloc(size);
}

fn mallocPlain(size: usize) callconv(.c) ?*anyopaque {
    last_kind = -1;
    return std.c.malloc(size);
}

fn reallocPlain(ptr: ?*anyopaque, size: usize) callconv(.c) ?*anyopaque {
    return std.c.realloc(ptr, size);
}

export var acton__allocator: common.Allocator = .{
    .malloc_cleared = &mallocNormal,
    .malloc = &mallocPlain,
    .malloc_atomic = &mallocAtomic,
    .realloc = &reallocPlain,
};

export fn acton_malloc_class(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(4, size);
}

export fn acton_malloc_count1(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(5, size);
}

export fn acton_malloc_count2(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(6, size);
}

export fn acton_malloc_count3(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(7, size);
}

export fn acton_malloc_count4(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(8, size);
}

export fn acton_malloc_count5(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(9, size);
}

export fn acton_malloc_count6(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(10, size);
}

export fn acton_malloc_count7(size: usize) callconv(.c) ?*anyopaque {
    return mallocKind(11, size);
}

export fn @"$RAISE"(e: *const common.Exception) callconv(.c) noreturn {
    @panic(e.error_message.bytes.?[0..@intCast(e.error_message.nbytes)]);
}

export var B_strG_methods: Class = .{ .name = "str" };
export var B_intG_methods: Class = .{ .name = "int" };
export var B_tupleG_methods: Class = .{ .name = "tuple" };
export var B_ilistG_methods: Class = .{ .name = "ilist" };
export var B_idictG_methods: Class = .{ .name = "idict" };
export var B_isetG_methods: Class = .{ .name = "iset" };
export var B_MemoryErrorG_methods: Class = .{ .name = "MemoryError" };
export var B_ValueErrorG_methods: Class = .{ .name = "ValueError" };
export var B_hasherG_methods: Class = .{ .name = "hasher" };
export var B_ShowD_BaseExceptionG_instance: Class = .{ .name = "Show" };
export var B_dict_tableG_classes = hash_table.Table(KeyValue).classes("dict table");
export var B_set_tableG_classes = slot_table.Table.classes("set table");

// The Hashable witnesses of the builtin types, which hash compares with. Only
// those of str and int have methods here.
comptime {
    @export(&Hashing(Str).witness, .{ .name = "B_HashableD_strG_instance" });
    @export(&Hashing(Int).witness, .{ .name = "B_HashableD_intG_instance" });
    for (.{ "bytes", "float", "complex", "bool", "i32", "i16", "i8", "u64", "u32", "u16", "u8", "u1" }) |name|
        @export(&Unused(name).witness, .{ .name = "B_HashableD_" ++ name ++ "G_instance" });
}

fn Unused(comptime name: []const u8) type {
    return struct {
        const witness: *const Class = &class;
        const class: Class = .{ .name = "Hashable of " ++ name };
    };
}

// The Hashable of T, a str or an int
fn Hashing(comptime T: type) type {
    return struct {
        const witness: Hashable = .{ .class = &methods };
        const methods: @typeInfo(@FieldType(Hashable, "class")).pointer.child = .{
            .class = .{ .name = "Hashable" },
            .__init__ = null,
            .__serialize__ = null,
            .__deserialize__ = null,
            .method = .{ .__eq__ = equal, .__ne__ = undefined, .hash = undefined },
        };

        fn equal(_: *Hashable, a: Word, b: Word) callconv(.c) bool {
            return std.mem.eql(u8, bytesOf(a), bytesOf(b));
        }

        fn bytesOf(x: Word) []const u8 {
            const v: *const T = @ptrCast(@alignCast(x.?));
            return if (T == Str) v.bytes.?[0..@intCast(v.nbytes)] else std.mem.asBytes(&v.val);
        }
    };
}

const Str = common.Str;
const Int = common.Int;
const KeyValue = hash_table.KeyValue;
const str_hashing: *Hashable = @constCast(&Hashing(Str).witness);
const int_hashing: *Hashable = @constCast(&Hashing(Int).witness);
const Element = slot_table.Element;

// Values //////////////////////////////////////////////////////////////////////

fn str(comptime s: []const u8) *const Str {
    return comptime v: {
        const v = common.staticStr(s);
        break :v &v;
    };
}

fn int(comptime i: i64) *const Int {
    return comptime v: {
        const v: Int = .{ .class = &B_intG_methods, .val = i };
        break :v &v;
    };
}

fn key(comptime i: usize) *const Str {
    return str(std.fmt.comptimePrint("key{d}", .{i}));
}

fn word(x: anytype) Word {
    return @ptrCast(@constCast(x));
}

fn intOf(x: Word) i64 {
    return @as(*const Int, @ptrCast(@alignCast(x.?))).val;
}

fn textOf(x: Word) []const u8 {
    return Hashing(Str).bytesOf(x);
}

// The ints from from to end - 1
fn ints(comptime from: usize, comptime end: usize) [end - from]Word {
    @setEvalBranchQuota(100_000);
    var res: [end - from]Word = undefined;
    for (&res, from..) |*x, i| x.* = word(int(i));
    return res;
}

// The entries of key0 to key<n - 1> with the ints from 0 on
fn entries(comptime n: usize) [n]KeyValue {
    @setEvalBranchQuota(1000 * n + 1000);
    var res: [n]KeyValue = undefined;
    for (&res, 0..) |*e, i|
        e.* = .{ .hash = hash_table.constantHash(key(i)), .key = word(key(i)), .value = word(int(i)) };
    return res;
}

// Constants ///////////////////////////////////////////////////////////////////

const words = [_]Word{ word(str("one")), word(str("two")), null, word(str("four")) };
const flat = ilist.constant(&words);
const none = ilist.constant(&.{});

// A tree of all forms of nodes: the first part has full leaves, and the second
// starts within one
const first = ints(0, 2000);
const second = ints(2000, 2900);
const tree = tree: {
    @setEvalBranchQuota(1_000_000);
    const a = ilist.add(@constCast(ilist.constant(&first)), @constCast(ilist.constant(&second)));
    const cut = ilist.slice(a, 7, 2893);
    break :tree ilist.add(cut, a);
};

test "an ilist constant" {
    try expect(!flat.isTree());
    try std.testing.expectEqualStrings("ilist", std.mem.span(flat.class.name.?));
    try expectEqual(4, flat.len());
    for ([_][]const u8{ "one", "two", "", "four" }, 0..) |s, i| {
        const x = ilist.get(flat, i);
        if (i == 2) try expectEqual(null, x) else try std.testing.expectEqualStrings(s, textOf(x));
    }
    try expectEqual(0, none.len());
}

test "an ilist tree constant" {
    try expect(tree.isTree());
    try expectEqual(2886 + 2900, tree.len());
    var r: ilist.Reader = .{ .il = tree };
    for (0..tree.len()) |i| {
        const want: i64 = @intCast(if (i < 2886) i + 7 else i - 2886);
        try expectEqual(want, intOf(ilist.get(tree, i)));
        try expectEqual(want, intOf(r.read(i)));
    }
    // A value built at run time shares the parts of the constant
    const longer = ilist.add(tree, @constCast(flat));
    try expectEqual(tree.len() + 4, longer.len());
    try expectEqual(@as(i64, 7), intOf(ilist.get(longer, 0)));
    try std.testing.expectEqualStrings("four", textOf(ilist.get(longer, longer.len() - 1)));
}

test "idict constants" {
    inline for (.{ 0, 1, 2, 3, 6, 100, 1000 }) |n| {
        const d = comptime Idict.ops.constant(str_hashing, &entries(n));
        try expect(!d.val.isChanged());
        try std.testing.expectEqualStrings("idict", std.mem.span(d.class.name.?));
        try expectEqual(n, d.val.numelements);
        var buf: [32]u8 = undefined;
        for (0..n + 10) |i| {
            const text = try std.fmt.bufPrint(&buf, "key{d}", .{i});
            var k: Str = common.staticStr("");
            k.bytes = text.ptr;
            k.nbytes = @intCast(text.len);
            k.nchars = k.nbytes;
            const e = Idict.ops.lookup(d, &k);
            try expectEqual(i < n, e != null);
            if (e) |found| try expectEqual(@as(i64, @intCast(i)), intOf(found.value));
        }
        var it: Idict.ops.Iter = undefined;
        it.start(d);
        var i: usize = 0;
        while (it.next()) |e| : (i += 1) try expectEqual(@as(i64, @intCast(i)), intOf(e.value));
        try expectEqual(n, i);
    }
}

test "changes of an idict constant" {
    const d = @constCast(comptime Idict.ops.constant(str_hashing, &entries(1000)));
    const more = @constCast(comptime Idict.ops.constant(str_hashing, &.{
        .{ .hash = hash_table.constantHash(key(17)), .key = word(key(17)), .value = word(int(-1)) },
        .{ .hash = hash_table.constantHash(key(5000)), .key = word(key(5000)), .value = word(int(-2)) },
    }));
    const e = Idict.ops.either(d, more);
    try expect(e.val.isChanged());
    try expectEqual(1001, e.val.numelements);
    try expectEqual(-1, intOf(Idict.ops.lookup(e, word(key(17))).?.value));
    try expectEqual(-2, intOf(Idict.ops.lookup(e, word(key(5000))).?.value));
    try expectEqual(17, intOf(Idict.ops.lookup(d, word(key(17))).?.value));
    const f = Idict.ops.without(e, more);
    try expectEqual(999, f.val.numelements);
    try expectEqual(null, Idict.ops.lookup(f, word(key(17))));
    try expectEqual(null, Idict.ops.lookup(f, word(key(5000))));
    try expectEqual(16, intOf(Idict.ops.lookup(f, word(key(16))).?.value));
}

// An iset of the words of constants, each a str or an int
fn elements(comptime constants: anytype) *const Iset {
    return comptime s: {
        var es: [constants.len]Element = undefined;
        for (&es, constants) |*e, x| e.* = .{ .key = word(x), .hash = hash_table.constantHash(x) };
        break :s Iset.ops.constant(if (@TypeOf(constants[0]) == *const Str) str_hashing else int_hashing, &es);
    };
}

test "iset constants" {
    const strs = elements(.{ key(0), key(1), key(2), key(3), key(4), key(5), key(6) });
    try expectEqual(7, strs.val.numelements);
    try std.testing.expectEqualStrings("iset", std.mem.span(strs.class.name.?));
    var buf: [32]u8 = undefined;
    for (0..20) |i| {
        const text = try std.fmt.bufPrint(&buf, "key{d}", .{i});
        var k: Str = common.staticStr("");
        k.bytes = text.ptr;
        k.nbytes = @intCast(text.len);
        k.nchars = k.nbytes;
        try expectEqual(i < 7, Iset.ops.lookup(strs, &k) != null);
    }
    const n = 1000;
    const large = comptime large: {
        @setEvalBranchQuota(1000 * n);
        var xs: [n]*const Int = undefined;
        for (&xs, 0..) |*x, i| x.* = int(3 * i);
        break :large elements(xs);
    };
    const small = elements(.{ int(3), int(6) });
    const none_of = comptime Iset.ops.constant(int_hashing, &.{});
    try expect(none_of.val.table == null and none_of.val.numelements == 0);
    var box: Int = .{ .class = &B_intG_methods, .val = 0 };
    for (0..3 * n + 10) |i| {
        box.val = @intCast(i);
        try expectEqual(i < 3 * n and i % 3 == 0, Iset.ops.lookup(large, &box) != null);
        try expectEqual(i == 3 or i == 6, Iset.ops.lookup(small, &box) != null);
        try expectEqual(null, Iset.ops.lookup(none_of, &box));
    }
    // Values built at run time share the table of the constant
    const less = Iset.ops.withoutFew(@constCast(large), small);
    try expect(less.val.isChanged());
    try expectEqual(n - 2, less.val.numelements);
    try expect(Iset.ops.isPart(less, large, {}) and !Iset.ops.isPart(large, less, {}));
    const again = Iset.ops.eitherFew(less, small);
    try expect(Iset.ops.isPart(again, large, {}) and Iset.ops.isPart(large, again, {}));
    try expect(Iset.ops.isApart(less, small) and !Iset.ops.isApart(small, again));
}

test "few changes of isets" {
    const n = 3000;
    var boxes: [n]Int = undefined;
    for (&boxes, 0..) |*b, i| b.* = .{ .class = &B_intG_methods, .val = @intCast(i) };
    var model: [n]bool = @splat(false);
    var random: std.Random.DefaultPrng = .init(1);
    const r = random.random();
    var start: slot_table.Slots = .{ .hashwit = int_hashing };
    for (0..n / 2) |i| {
        model[i] = true;
        start.add(hash_table.hashOf(int_hashing, &boxes[i]), &boxes[i]);
    }
    var s = Iset.ops.newValue(start);
    for (0..3000) |_| {
        const m = r.uintLessThan(usize, 12);
        var other: [n]bool = @splat(false);
        var some: slot_table.Slots = .{ .hashwit = int_hashing };
        for (0..m) |_| {
            const i = r.uintLessThan(usize, n);
            other[i] = true;
            some.add(hash_table.hashOf(int_hashing, &boxes[i]), &boxes[i]);
        }
        const o = Iset.ops.newValue(some);
        try expect(Iset.ops.isFew(s, o.val.len()));
        const op = r.uintLessThan(u8, 3);
        s = switch (op) {
            0 => Iset.ops.eitherFew(s, o),
            1 => Iset.ops.withoutFew(s, o),
            else => Iset.ops.oneOfFew(s, o),
        };
        var count: i64 = 0;
        for (&model, other) |*x, y| {
            x.* = switch (op) {
                0 => x.* or y,
                1 => x.* and !y,
                else => x.* != y,
            };
            count += @intFromBool(x.*);
        }
        try expectEqual(count, s.val.numelements);
        for (model, 0..) |x, i| try expectEqual(x, Iset.ops.lookup(s, &boxes[i]) != null);
        var it: Iset.Iter = undefined;
        it.start(s);
        while (it.next()) |e| {
            try expect(model[@intCast(intOf(e.key))]);
            count -= 1;
        }
        try expectEqual(0, count);
    }
}

// Kinds ///////////////////////////////////////////////////////////////////////

// The kinds that kindOf gives, which are those that ACTON_GC_KIND gives for
// field lists of the same layouts
test "kinds of layouts" {
    const P = ?*anyopaque;
    const C = *Class;
    const Kind = common.Kind;
    const kindOf = common.kindOf;
    try expectEqual(Kind.count(1), kindOf(extern struct { class: C, a: P, s: i64 }));
    try expectEqual(Kind.count(2), kindOf(extern struct { class: C, a: P, b: P, s: u8 }));
    try expectEqual(Kind.count(7), kindOf(extern struct { class: C, a: [7]P, s: f64 }));
    // Pointers in a struct of their own, then a scalar
    try expectEqual(Kind.count(2), kindOf(extern struct { class: C, e: extern struct { k: P, v: P, h: u64 } }));
    // More than 7 pointers before a scalar, or a pointer after one
    try expectEqual(Kind.class, kindOf(extern struct { class: C, a: [8]P, s: i64 }));
    try expectEqual(Kind.class, kindOf(extern struct { class: C, a: P, s: i64, b: P }));
    try expectEqual(Kind.class, kindOf(extern struct { class: C, s: i64, a: P }));
    try expectEqual(Kind.normal, kindOf(extern struct { class: C, a: [9]P }));
    try expectEqual(Kind.pointer_free, kindOf(extern struct { class: C, s: i64, t: f64 }));
    try expectEqual(Kind.pointer_free, kindOf(extern struct { class: C }));
    // A count kind does not scan word 0, where a struct without a class has a
    // pointer
    try expectEqual(Kind.normal, kindOf(extern struct { a: P, s: i64 }));
}

test "make allocates each kind with the function of its kind" {
    const Kind = common.Kind;
    const cls: Class = .{ .name = "cls" };
    inline for (.{ Kind.pointer_free, Kind.normal, Kind.class }, .{ 0, 1, 4 }) |k, want| {
        last_kind = -1;
        const p = common.make(k, &cls, 64);
        try expectEqual(@as(c_int, want), last_kind);
        try expectEqual(@as(*const anyopaque, &cls), @as(*const *const anyopaque, @ptrCast(@alignCast(p))).*);
    }
    inline for (1..8) |n| {
        last_kind = -1;
        const p = common.make(Kind.count(n), &cls, 64);
        try expectEqual(@as(c_int, 4 + n), last_kind);
        try expectEqual(@as(*const anyopaque, &cls), @as(*const *const anyopaque, @ptrCast(@alignCast(p))).*);
    }
}

// An object of its class, n pointers and a scalar
fn PointersThenScalar(comptime n: usize) type {
    return extern struct { class: *const Class, ptrs: [n]?*anyopaque, x: u64 };
}

test "new allocates n pointers then a scalar in count kind n" {
    const Kind = common.Kind;
    const cls: Class = .{ .name = "cls" };
    inline for (1..8) |n| {
        const T = PointersThenScalar(n);
        try expectEqual(Kind.count(n), common.kindOf(T));
        last_kind = -1;
        const o = common.new(T{ .class = &cls, .ptrs = @splat(null), .x = 7 });
        try expectEqual(@as(c_int, 4 + n), last_kind);
        try expectEqual(@as(*const Class, &cls), o.class);
        try expectEqual(@as(u64, 7), o.x);
    }
    // Eight pointers before the scalar give the class kind
    last_kind = -1;
    const o = common.new(PointersThenScalar(8){ .class = &cls, .ptrs = @splat(null), .x = 7 });
    try expectEqual(@as(c_int, 4), last_kind);
    try expectEqual(@as(*const Class, &cls), o.class);
}
