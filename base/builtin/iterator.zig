// What base defines of the protocol Iterator: the __next__ of an iterator
// that has none, which raises, the Iterable witness of iterators and $next.
//
// Iterator.h is what C sees of it. ../c_checks.zig checks it against the Zig
// code.

const common = @import("common.zig");

const Word = common.Word;
const Class = common.Class;
const Iterator = common.Iterator;
const Maybe = common.Opaque("struct B_maybe");
const Just = common.Opaque("struct B_just");
const Nothing = common.Opaque("struct B_nothing");

// What this file uses of C
pub const c = struct {
    pub extern var B_NotImplementedErrorG_methods: Class;

    pub extern fn B_justG_new(value: Word) *Just;
    pub extern fn B_nothingG_new() *Nothing;
};

// B_IteratorD___next__
fn next(_: *Iterator, _: *Word) callconv(.c) bool {
    common.raise(&c.B_NotImplementedErrorG_methods, "");
}

const IterableD_Iterator = opaque {
    pub const c_name = "struct B_IterableD_Iterator";

    // An iterator is its own iterator
    pub fn __iter__(_: ?*IterableD_Iterator, self: *Iterator) callconv(.c) *Iterator {
        return self;
    }
};

// $next: just the next value of it, or nothing at its end
fn maybeNext(it: *Iterator) callconv(.c) *Maybe {
    if (it.next()) |value| return @ptrCast(c.B_justG_new(value));
    return @ptrCast(c.B_nothingG_new());
}

pub const c_exports = .{
    .{ "B_IteratorD___next__", &next },
    .{ "B_IterableD_IteratorD_", IterableD_Iterator },
    .{ "$next", &maybeNext },
};

comptime {
    common.exportAll(@This());
}
