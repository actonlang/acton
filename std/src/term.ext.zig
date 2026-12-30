// The NotImplemented bodies of term.act

const acton = @import("acton_zig");
const common = acton.common;

const Str = common.Str;
const Chunks = common.Chunks;

// What this file uses of C and of base. base links utf8proc, the library
// that the str methods of the runtime take their Unicode data from.
pub const c = struct {
    pub extern fn actStrChunks(it: *Chunks, s: *Str) void;
    pub extern fn utf8proc_iterate(str: [*]const u8, len: isize, codepoint: *i32) isize;
    pub extern fn utf8proc_charwidth(codepoint: i32) c_int;
};

fn extInit() callconv(.c) void {}

// The width of each code point comes from the Unicode data of utf8proc
pub fn display_width(s: *Str) callconv(.c) i64 {
    var width: i64 = 0;
    var it: Chunks = undefined;
    c.actStrChunks(&it, s);
    var chunk: [*]const u8 = undefined;
    var len: i64 = 0;
    while (common.c.actChunkNext(&it, &chunk, &len)) {
        const end: usize = @intCast(len);
        var p: usize = 0;
        while (p < end) {
            var codepoint: i32 = undefined;
            const n = c.utf8proc_iterate(chunk + p, @intCast(end - p), &codepoint);
            if (n <= 0) break;
            width += c.utf8proc_charwidth(codepoint);
            p += @intCast(n);
        }
    }
    return width;
}

pub const c_exports = .{
    .{ "stdQ_termQ___ext_init__", &extInit },
    .{ "stdQ_termQ_display_width", &display_width },
};
