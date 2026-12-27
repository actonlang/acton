const std = @import("std");
const expect = std.testing.expect;

pub const B_str = ?*str;
const B_BaseException = opaque {
    pub const c_name = "struct B_BaseException";
};
const B_ValueError = opaque {
    pub const c_name = "struct B_ValueError";
};
const B_MemoryError = opaque {
    pub const c_name = "struct B_MemoryError";
};

// What this file uses of C
pub const c = struct {
    pub extern fn actStrFromCString(str: [*:0]const u8) B_str;
    pub extern fn B_ValueErrorG_new(B_str) ?*B_ValueError;
    pub extern fn B_MemoryErrorG_new(B_str) ?*B_MemoryError;
    pub extern fn @"$RAISE"(?*B_BaseException) noreturn;
    pub extern fn actBytesUnfilled(nbytes: i64) *bytes;
    pub extern fn actBytesFlatten(b: *bytes) *bytes;
};

// B_bytes
pub const bytes = extern struct {
    class: *const anyopaque,
    nbytes: i64,              // length in bytes
    bytes: ?[*]const u8,      // nbytes bytes, not NUL-terminated; null in a node
    base: ?*bytes,            // as in struct B_bytes in builtin/str.h

    pub const c_name = "struct B_bytes";
};

// The nbytes bytes of b, read from a flat copy, as actBytesFlat in
// builtin/str.h makes it, when b is a node
pub fn bytes_data(b: *bytes) []const u8 {
    const f = if (b.bytes != null) b else c.actBytesFlatten(b);
    return f.bytes.?[0..@intCast(f.nbytes)];
}

// A new bytes value of nbytes bytes from actBytesUnfilled in builtin/str.c,
// whose data bytes[0..nbytes] the caller fills before anything else uses it.
// An empty value still has a real buffer from the collector instead of the
// dangling pointer a zero-length Zig allocation yields.
pub fn new_bytes(nbytes: usize) *bytes {
    return c.actBytesUnfilled(@intCast(nbytes));
}

// B_NoneType
pub const none = extern struct {
    class: *const anyopaque,

    pub const c_name = "struct B_NoneType";
};

// B_str
pub const str = extern struct {
    class: *const anyopaque,
    nbytes: i64,              // length of str in bytes
    nchars: i64,              // length of str in Unicode chars
    bytes: ?[*]const u8,      // nbytes bytes of UTF-8, not NUL-terminated;
                              // null in a node
    base: ?*str,              // as in struct B_str in builtin/str.h

    pub const c_name = "struct B_str";
};

// This is the equivalent of the expanded macro in C:
//   $NEW(B_ValueError,actStrFromCString(message))
pub fn new_ValueError(message: [:0]const u8) ?*B_ValueError {
    return c.B_ValueErrorG_new(c.actStrFromCString(message.ptr));
}

// This is the equivalent of the function call in C:
//   $RAISE((B_BaseException)$NEW(B_ValueError,actStrFromCString(message)))
pub fn raise_ValueError(message: [:0]const u8) void {
    const error_ptr = new_ValueError(message);
    // @ptrCast is used to cast the pointer to the correct type expected by the C function
    c.@"$RAISE"(@ptrCast(error_ptr));
}

// This is the equivalent of the expanded macro in C:
//  $NEW(B_MemoryError,actStrFromCString(message))
pub fn new_MemoryError(message: [:0]const u8) ?*B_MemoryError {
    return c.B_MemoryErrorG_new(c.actStrFromCString(message.ptr));
}

// This is the equivalent of the function call in C:
//   $RAISE((B_BaseException)$NEW(B_MemoryError,actStrFromCString(message)))
pub fn raise_MemoryError(message: [:0]const u8) void {
    const error_ptr = new_MemoryError(message);
    // @ptrCast is used to cast the pointer to the correct type expected by the C function
    c.@"$RAISE"(@ptrCast(error_ptr));
}

test "str struct" {
    // Check that our struct is the same size as the C struct, by using @typeInfo
    // B_str is a pointer to a C struct, so we need to "dereference" the pointer
    // type to get to the struct type, then check the size of the nbytes field
    try expect(@sizeOf(@FieldType(str, "nbytes")) == 8);
    try expect(@sizeOf(@FieldType(str, "nchars")) == 8);
    try expect(@sizeOf(str) == 40); // 8 + 8 + 8 + 8 + 8
//    std.debug.print("size of str: {d}\n", .{ @sizeOf(str) });
//    std.debug.print("size of B_str: {d}\n", .{ @sizeOf(B_str) });
//    std.debug.print("size of imported c_acton.B_str: {d}\n", .{ @sizeOf(c_acton.B_str.*) });
    //try expect(@sizeOf(c_acton.B_str) == 8);
    //try expect(@sizeOf(str) == @sizeOf(c_acton.B_str));
}

test {
    _ = @import("builtin/containers_test.zig");
}
