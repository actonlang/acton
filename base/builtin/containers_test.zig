// Tests of the containers written in Zig, without the C runtime: what they need
// of it are the stand-ins below. The values of the first tests are built at
// compile time and read at run time.

const std = @import("std");
const common = @import("common.zig");
const ilist = @import("ilist_tree.zig");
const hash_table = @import("hash_table.zig");
const hash_tree = @import("hash_tree.zig");

const expect = std.testing.expect;
const expectEqual = std.testing.expectEqual;
const Word = common.Word;
const Class = common.Class;
const Hashable = common.Hashable;

// Stand-ins for the runtime ///////////////////////////////////////////////////

export var acton_gc_dirty_bits: ?[*]volatile usize = null;

export var acton__allocator: common.Allocator = .{
    .malloc_cleared = &acton_malloc_class,
    .malloc = &std.c.malloc,
    .malloc_atomic = &std.c.malloc,
};

export fn acton_malloc_class(size: usize) callconv(.c) ?*anyopaque {
    return std.c.calloc(1, size);
}

export fn @"$RAISE"(e: *const common.Exception) callconv(.c) noreturn {
    @panic(e.error_message.bytes.?[0..@intCast(e.error_message.nbytes)]);
}

export var B_strG_methods: Class = .{ .name = "str" };
export var B_intG_methods: Class = .{ .name = "int" };
export var B_tupleG_methods: Class = .{ .name = "tuple" };
export var B_ilistG_methods: Class = .{ .name = "ilist" };
export var B_idictG_methods: Class = .{ .name = "idict" };
export var B_MemoryErrorG_methods: Class = .{ .name = "MemoryError" };
export var B_ValueErrorG_methods: Class = .{ .name = "ValueError" };
export var B_IndexErrorG_methods: Class = .{ .name = "IndexError" };
export var B_ShowD_BaseExceptionG_instance: Class = .{ .name = "Show" };
export var B_dict_tableG_classes = hash_table.Table(KeyValue).classes("dict table");

// The Hashable witnesses of str and int
fn Hashing(comptime T: type) type {
    return struct {
        const methods: @typeInfo(@FieldType(Hashable, "class")).pointer.child = .{
            .class = .{ .name = "Hashable" },
            .__init__ = null,
            .__serialize__ = null,
            .__deserialize__ = null,
            .method = .{ .__eq__ = equal },
        };
        var witness: Hashable = .{ .class = &methods };

        fn equal(_: *Hashable, a: Word, b: Word) callconv(.c) bool {
            return std.mem.eql(u8, bytesOf(a), bytesOf(b));
        }

        fn bytesOf(x: Word) []const u8 {
            const v: *const T = @ptrCast(@alignCast(x.?));
            return if (T == Str) v.bytes.?[0..@intCast(v.nbytes)] else std.mem.asBytes(&v.val);
        }
    };
}

export fn B_hash(wit: *Hashable, x: Word) callconv(.c) u64 {
    return std.hash.Wyhash.hash(0, if (wit == str_hashing) Hashing(Str).bytesOf(x) else Hashing(Int).bytesOf(x));
}

const Str = common.Str;
const Int = common.Int;
const KeyValue = hash_table.KeyValue;
const str_hashing = &Hashing(Str).witness;
const int_hashing = &Hashing(Int).witness;
const Idict = hash_tree.Values(KeyValue, "idict", &B_idictG_methods);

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
        const d = comptime Idict.constant(str_hashing, &entries(n));
        try expect(!Idict.isChanged(d));
        try std.testing.expectEqualStrings("idict", std.mem.span(d.class.name.?));
        try expectEqual(n, d.numelements);
        var buf: [32]u8 = undefined;
        for (0..n + 10) |i| {
            const text = try std.fmt.bufPrint(&buf, "key{d}", .{i});
            var k: Str = common.staticStr("");
            k.bytes = text.ptr;
            k.nbytes = @intCast(text.len);
            k.nchars = k.nbytes;
            const e = Idict.lookup(d, &k);
            try expectEqual(i < n, e != null);
            if (e) |found| try expectEqual(@as(i64, @intCast(i)), intOf(found.value));
        }
        var it: Idict.Iter = undefined;
        it.start(d);
        var i: usize = 0;
        while (it.next()) |e| : (i += 1) try expectEqual(@as(i64, @intCast(i)), intOf(e.value));
        try expectEqual(n, i);
    }
}

test "changes of an idict constant" {
    const d = @constCast(comptime Idict.constant(str_hashing, &entries(1000)));
    const more = @constCast(comptime Idict.constant(str_hashing, &.{
        .{ .hash = hash_table.constantHash(key(17)), .key = word(key(17)), .value = word(int(-1)) },
        .{ .hash = hash_table.constantHash(key(5000)), .key = word(key(5000)), .value = word(int(-2)) },
    }));
    const e = Idict.either(d, more);
    try expect(Idict.isChanged(e));
    try expectEqual(1001, e.numelements);
    try expectEqual(-1, intOf(Idict.lookup(e, word(key(17))).?.value));
    try expectEqual(-2, intOf(Idict.lookup(e, word(key(5000))).?.value));
    try expectEqual(17, intOf(Idict.lookup(d, word(key(17))).?.value));
    const f = Idict.without(e, more);
    try expectEqual(999, f.numelements);
    try expectEqual(null, Idict.lookup(f, word(key(17))));
    try expectEqual(null, Idict.lookup(f, word(key(5000))));
    try expectEqual(16, intOf(Idict.lookup(f, word(key(16))).?.value));
}

// Entries without values //////////////////////////////////////////////////////

var set_class: Class = .{ .name = "set" };
var set_table_classes: [64]hash_table.TableClass = hash_table.Table(SetEntry).classes("set table");

const SetEntry = hash_table.Key(&set_table_classes);
const Set = hash_tree.Values(SetEntry, "set", &set_class);

test "operators on entries without values" {
    const n = 3000;
    var boxes: [n]Int = undefined;
    for (&boxes, 0..) |*b, i| b.* = .{ .class = &B_intG_methods, .val = @intCast(i) };
    var model: [n]bool = @splat(false);
    var s = Set.newValue(int_hashing, 0, null);
    var random: std.Random.DefaultPrng = .init(1);
    const r = random.random();
    for (0..2000) |round| {
        // A few keys, or now and then many
        const m = r.uintLessThan(usize, if (round % 50 == 0) 2000 else 12);
        var other: [n]bool = @splat(false);
        var w: Set.Draft = .empty(int_hashing);
        for (0..m) |_| {
            const i = r.uintLessThan(usize, n);
            other[i] = true;
            w.put(.{ .hash = 0, .key = &boxes[i] }, 1);
        }
        const o = Set.newValue(int_hashing, @intCast(w.d.numelements), w.d.table);
        const op = r.uintLessThan(u8, 8);
        s = switch (op) {
            0...2 => Set.either(s, o),
            3...5 => Set.without(s, o),
            6 => Set.oneOf(s, o),
            else => if (round % 100 == 7) Set.both(s, o) else s,
        };
        var count: i64 = 0;
        for (&model, other) |*x, y| {
            x.* = switch (op) {
                0...2 => x.* or y,
                3...5 => x.* and !y,
                6 => x.* != y,
                else => if (round % 100 == 7) x.* and y else x.*,
            };
            count += @intFromBool(x.*);
        }
        try expectEqual(count, s.numelements);
        for (model, 0..) |x, i| try expectEqual(x, Set.lookup(s, &boxes[i]) != null);
        var it: Set.Iter = undefined;
        it.start(s);
        while (it.next()) |e| {
            try expect(model[@intCast(intOf(e.key))]);
            count -= 1;
        }
        try expectEqual(0, count);
    }
}
