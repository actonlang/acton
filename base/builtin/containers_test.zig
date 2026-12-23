// Tests of the containers written in Zig, without the C runtime: what they need
// of it are the stand-ins below. The values of the first tests are built at
// compile time and read at run time.

const std = @import("std");
const common = @import("common.zig");
const ilist = @import("ilist_tree.zig");

const expect = std.testing.expect;
const expectEqual = std.testing.expectEqual;
const Word = common.Word;
const Class = common.Class;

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
export var B_ilistG_methods: Class = .{ .name = "ilist" };
export var B_MemoryErrorG_methods: Class = .{ .name = "MemoryError" };
export var B_ValueErrorG_methods: Class = .{ .name = "ValueError" };
export var B_ShowD_BaseExceptionG_instance: Class = .{ .name = "Show" };

const Str = common.Str;
const Int = common.Int;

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

fn word(x: anytype) Word {
    return @ptrCast(@constCast(x));
}

fn intOf(x: Word) i64 {
    return @as(*const Int, @ptrCast(@alignCast(x.?))).val;
}

fn textOf(x: Word) []const u8 {
    const s: *const Str = @ptrCast(@alignCast(x.?));
    return s.bytes.?[0..@intCast(s.nbytes)];
}

// The ints from from to end - 1
fn ints(comptime from: usize, comptime end: usize) [end - from]Word {
    @setEvalBranchQuota(100_000);
    var res: [end - from]Word = undefined;
    for (&res, from..) |*x, i| x.* = word(int(i));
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
