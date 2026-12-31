// The text of values: the quoted and escaped text of repr and ascii, and the
// formatting behind Acton's % operator and interpolated strings. utils.c has
// the variadic functions that C and generated code call for formatting.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const str = @import("str.zig");

const Str = str.Str;

// Quoted text /////////////////////////////////////////////////////////////////

// How a byte stands in quoted text: text[0..len], the byte itself when len is 1
const Escape = struct { text: [4]u8, len: u8 };

// ascii text is ASCII, and quoted by a quote that it can hold escaped. A
// literal is what stands for a str in Acton code: it keeps chars that are not
// ASCII, and doubles braces, which would start an interpolation.
const Style = enum { ascii, literal };

// The escapes of each byte in text of style, quoted by quote if quote is to
// be escaped
fn escapes(comptime style: Style, comptime quote: ?u8) *const [256]Escape {
    const table = comptime blk: {
        @setEvalBranchQuota(100_000);
        var table: [256]Escape = undefined;
        for (&table, 0..) |*escape, ch| {
            const text = escaped(ch, style, quote);
            escape.len = text.len;
            escape.text = @splat(0);
            @memcpy(escape.text[0..text.len], text);
        }
        break :blk table;
    };
    return &table;
}

fn escaped(comptime ch: u8, comptime style: Style, comptime quote: ?u8) []const u8 {
    if (ch == quote)
        return &.{ '\\', ch };
    return switch (ch) {
        '\\' => "\\\\",
        '\t' => "\\t",
        '\n' => "\\n",
        '\r' => "\\r",
        '{', '}' => if (style == .literal) &.{ ch, ch } else &.{ch},
        0...8, 11, 12, 14...31, 127 => std.fmt.comptimePrint("\\x{x:0>2}", .{ch}),
        128...255 => if (style == .ascii) std.fmt.comptimePrint("\\x{x:0>2}", .{ch}) else &.{ch},
        else => &.{ch},
    };
}

fn escapedLen(text: []const u8, table: *const [256]Escape) usize {
    var n: usize = 0;
    for (text) |ch| n += table[ch].len;
    return n;
}

// Writes text, escaped, at out and returns the end
fn writeEscaped(out: [*]u8, text: []const u8, table: *const [256]Escape) [*]u8 {
    var p = out;
    for (text) |ch| {
        const escape = &table[ch];
        switch (escape.len) {
            1 => p[0] = ch,
            2 => p[0..2].* = escape.text[0..2].*,
            else => p[0..4].* = escape.text,
        }
        p += escape.len;
    }
    return p;
}

fn write(out: [*]u8, text: []const u8) [*]u8 {
    @memcpy(out[0..text.len], text);
    return out + text.len;
}

// text in quotes, all in ASCII, after prefix and before suffix: in single
// quotes, unless it holds some and no double quotes
pub fn quoted(comptime prefix: []const u8, text: []const u8, comptime suffix: []const u8) *Str {
    const double = str.findByte(text, '\'') != null and str.findByte(text, '"') == null;
    const table = if (double) escapes(.ascii, '"') else escapes(.ascii, '\'');
    const quote = if (double) "\"" else "'";
    const nbytes = prefix.len + suffix.len + 2 + escapedLen(text, table);
    str.checkLen(@intCast(nbytes));
    const res = str.unfilled(Str, @intCast(nbytes), nbytes);
    var p = write(str.bytesOf(res), prefix);
    p = write(p, quote);
    p = writeEscaped(p, text, table);
    p = write(p, quote);
    _ = write(p, suffix);
    return res;
}

const three_quotes = "\"\"\"";

// A simple, readable literal of s: in single quotes, in double quotes if s
// holds single quotes, and in three double quotes if it holds both, where
// each quote of three double quotes in s is escaped
pub fn repr(value: *Str) callconv(.c) *Str {
    const s = str.flat(value);
    const text = str.data(s);
    const single = str.findByte(text, '\'') != null;
    const both = single and str.findByte(text, '"') != null;
    const quotes = if (both) three_quotes else if (single) "\"" else "'";
    const table = escapes(.literal, null);

    var nbytes = 2 * quotes.len + escapedLen(text, table);
    if (both)
        nbytes += 3 * std.mem.count(u8, text, three_quotes);
    str.checkLen(@intCast(nbytes));
    const added = @as(i64, @intCast(nbytes)) - s.nbytes;
    const res = str.unfilled(Str, s.nchars + added, nbytes);
    var p = write(str.bytesOf(res), quotes);
    if (both) {
        var pieces = std.mem.splitSequence(u8, text, three_quotes);
        p = writeEscaped(p, pieces.first(), table);
        while (pieces.next()) |piece| {
            p = write(p, "\\\"\\\"\\\"");
            p = writeEscaped(p, piece, table);
        }
    } else {
        p = writeEscaped(p, text, table);
    }
    _ = write(p, quotes);
    return res;
}

// Formatting //////////////////////////////////////////////////////////////////

// struct format_args in str.h: the arguments of a format, which are read in
// order
const Args = opaque {
    pub const c_name = "struct format_args";

    const nextInt = c.format_args_int;
    const nextInt64 = c.format_args_int64;
    const nextDouble = c.format_args_double;
    const nextStr = c.format_args_str;
};

// What this file uses of C
pub const c = struct {
    pub extern fn format_args_int(args: *Args) c_int;
    pub extern fn format_args_int64(args: *Args) i64;
    pub extern fn format_args_double(args: *Args) f64;
    pub extern fn format_args_str(args: *Args) *Str;
};

// Not in c, since stdio.h makes it a macro on some systems, which the checks
// of c can't declare again
extern fn snprintf(out: [*]c_char, size: usize, format: [*:0]const u8, ...) c_int;

pub fn raiseInvalid() noreturn {
    str.raiseValueError("Invalid format string");
}

// One conversion of a format, from its % to its letter
const Conversion = struct {
    // Those of "#0- +", the first max_flags of them
    flags: []const u8,
    // Whether the value is padded after it and not before
    left: bool,
    width: ?u31,
    // The precision
    prec: ?u31,
    // Those of "hlL", the length modifier
    length: []const u8,
    letter: u8,

    const max_flags = 15;
    const max_length = 3;
    // A spec has a %, the flags and one more, two numbers and a dot, the
    // length modifier, the letter and a NUL
    const max_spec = 1 + max_flags + 1 + 10 + 1 + 10 + max_length + 1 + 1;

    // The conversion as snprintf takes it, with length for the length
    // modifier and any * width or precision filled in
    fn spec(conv: *const Conversion, out: *[max_spec]u8, len_mod: []const u8) [*:0]const u8 {
        var w: std.Io.Writer = .fixed(out);
        conv.print(&w, len_mod) catch unreachable;
        return @ptrCast(out);
    }

    fn print(conv: *const Conversion, w: *std.Io.Writer, len_mod: []const u8) !void {
        try w.print("%{s}", .{conv.flags});
        if (conv.left and std.mem.findScalar(u8, conv.flags, '-') == null)
            try w.writeByte('-');
        if (conv.width) |n| try w.print("{d}", .{n});
        if (conv.prec) |n| try w.print(".{d}", .{n});
        try w.print("{s}{c}\x00", .{ len_mod, conv.letter });
    }
};

// Reads a format, and with it the arguments for each * width or precision
const Parser = struct {
    format: []const u8,
    at: usize = 0,
    args: *Args,

    // The text up to the next conversion, or to the end of the format
    fn literal(p: *Parser) []const u8 {
        const rest = p.format[p.at..];
        const text = rest[0 .. str.findByte(rest, '%') orelse rest.len];
        p.at += text.len;
        return text;
    }

    // The conversion that starts where literal stopped, or null at the end of
    // the format
    fn conversion(p: *Parser) ?Conversion {
        if (p.at == p.format.len)
            return null;
        p.at += 1;
        const flags = p.those("#0- +");
        var left = std.mem.findScalar(u8, flags, '-') != null;
        const width = if (p.star()) |n| width: {
            left = left or n < 0;
            break :width std.math.cast(u31, @abs(n)) orelse raiseInvalid();
        } else p.number();
        const prec: ?u31 = if (!p.skip('.'))
            null
        else if (p.star()) |n|
            std.math.cast(u31, n)
        else
            p.number() orelse 0;
        const len_mod = p.those("hlL");
        if (p.at == p.format.len)
            raiseInvalid();
        p.at += 1;
        return .{
            .flags = flags[0..@min(flags.len, Conversion.max_flags)],
            .left = left,
            .width = width,
            .prec = prec,
            .length = len_mod[0..@min(len_mod.len, Conversion.max_length)],
            .letter = p.format[p.at - 1],
        };
    }

    // The run of chars of set
    fn those(p: *Parser, comptime set: []const u8) []const u8 {
        const from = p.at;
        while (p.at < p.format.len and std.mem.findScalar(u8, set, p.format[p.at]) != null) p.at += 1;
        return p.format[from..p.at];
    }

    // Whether ch is next, which is then skipped
    fn skip(p: *Parser, ch: u8) bool {
        const found = p.at < p.format.len and p.format[p.at] == ch;
        if (found) p.at += 1;
        return found;
    }

    // The argument for a *
    fn star(p: *Parser) ?c_int {
        return if (p.skip('*')) p.args.nextInt() else null;
    }

    fn number(p: *Parser) ?u31 {
        var n: ?u31 = null;
        while (p.at < p.format.len) : (p.at += 1) {
            const digit = p.format[p.at] -% '0';
            if (digit > 9)
                break;
            n = std.math.cast(u31, @as(u64, n orelse 0) * 10 + digit) orelse raiseInvalid();
        }
        return n;
    }
};

// The length of the result for format and args, or more: exact for the
// literal text and the width of each conversion, at least the length of a %s
// argument and an estimate for the others, which the buffer grows past if it
// is short. An invalid letter stops the count; the formatting finds it too
// and raises.
fn estimate(text: []const u8, args: *Args) i64 {
    var p = Parser{ .format = text, .args = args };
    var n: i64 = 0;
    // Each term is at most max_str_len plus two widths, so the sum can't
    // overflow before the first term past max_str_len stops it
    while (n <= str.max_str_len) {
        n += @intCast(p.literal().len);
        const conv = p.conversion() orelse break;
        const width: i64 = conv.width orelse 0;
        const digits = width + (conv.prec orelse 0);
        switch (conv.letter) {
            '%' => n += 1,
            's' => n += args.nextStr().nbytes + width,
            // repr and ascii add quotes, and escapes that the buffer grows for
            'r', 'a' => n += args.nextStr().nbytes + width + 2,
            'd', 'i', 'o', 'u', 'x', 'X', 'c' => {
                _ = args.nextInt64();
                n += 24 + digits;
            },
            'e', 'E', 'f', 'F', 'g', 'G' => {
                _ = args.nextDouble();
                n += 32 + digits;
            },
            else => break,
        }
    }
    return n;
}

// The result as it is written: the first len of the cap bytes of s. A longer
// result is copied into a new str.
const Buffer = struct {
    s: *Str,
    len: usize = 0,
    cap: usize,

    fn init(cap: usize) Buffer {
        return .{ .s = str.unfilled(Str, 0, cap), .cap = cap };
    }

    // Where the next bytes go
    inline fn end(b: *const Buffer) [*]u8 {
        return str.bytesOf(b.s) + b.len;
    }

    // Makes room for n more bytes and a NUL, which snprintf writes. The
    // result is checked as it grows, by lengths and widths of at most
    // max_str_len, so the sum can't overflow before it is checked.
    inline fn reserve(b: *Buffer, n: usize) void {
        str.checkLen(@intCast(b.len + n));
        if (b.len + n >= b.cap)
            b.grow(b.len + n + 1);
    }

    noinline fn grow(b: *Buffer, n: usize) void {
        const wider = Buffer.init(@max(2 * b.cap, n));
        @memcpy(str.bytesOf(wider.s)[0..b.len], str.bytesOf(b.s)[0..b.len]);
        b.s = wider.s;
        b.cap = wider.cap;
    }

    fn append(b: *Buffer, text: []const u8) void {
        b.reserve(text.len);
        @memcpy(b.end()[0..text.len], text);
        b.len += text.len;
    }

    fn pad(b: *Buffer, n: usize) void {
        b.reserve(n);
        @memset(b.end()[0..n], ' ');
        b.len += n;
    }

    // Appends s, cut to the precision and padded with spaces to the width of
    // conv, both in chars
    fn appendStr(b: *Buffer, s: *Str, conv: *const Conversion) void {
        const nchars = @min(s.nchars, conv.prec orelse s.nchars);
        const nbytes = if (nchars < s.nchars) str.offsetOf(s, nchars) else str.sizeOf(s);
        const padding: usize = @intCast(@max((conv.width orelse 0) - nchars, 0));
        if (!conv.left) b.pad(padding);
        b.reserve(nbytes);
        str.copyStart(s, nbytes, b.end());
        b.len += nbytes;
        if (conv.left) b.pad(padding);
    }

    // Appends x as snprintf writes it by spec
    fn appendPrinted(b: *Buffer, spec: [*:0]const u8, x: anytype) void {
        const room = b.cap - b.len;
        const n = std.math.cast(usize, snprintf(@ptrCast(b.end()), room, spec, x)) orelse raiseInvalid();
        if (n >= room) {
            b.reserve(n);
            _ = snprintf(@ptrCast(b.end()), n + 1, spec, x);
        }
        b.len += n;
    }
};

// The str that format, of nbytes bytes, makes of args, for $FORMAT_len.
// sizing holds the same arguments, for a first pass that sizes the result.
//
// NUL bytes are kept in the format and in a %s, %r or %a argument, a str.
// Width and precision of those conversions count chars; %r and %a insert the
// repr and ascii of the str. Each other conversion is handed to snprintf on
// its own, with the length modifier that the compiler has added (%ld).
fn format(text: [*]const c_char, nbytes: i64, sizing: *Args, args: *Args) callconv(.c) *Str {
    const bytes = @as([*]const u8, @ptrCast(text))[0..@intCast(nbytes)];
    const size = estimate(bytes, sizing);
    // A result too long for a str raises as the buffer grows to it
    var b = Buffer.init(if (size <= str.max_str_len) @intCast(size + 1) else bytes.len + 16);
    var p = Parser{ .format = bytes, .args = args };
    var spec: [Conversion.max_spec]u8 = undefined;
    while (true) {
        b.append(p.literal());
        const conv = p.conversion() orelse break;
        switch (conv.letter) {
            '%' => b.append("%"),
            's' => b.appendStr(args.nextStr(), &conv),
            'r' => b.appendStr(repr(args.nextStr()), &conv),
            'a' => b.appendStr(quoted("", str.data(str.flat(args.nextStr())), ""), &conv),
            // The compiler passes every integer as an int64_t, which is a
            // long long on some platforms, so it is printed with ll
            'd', 'i', 'o', 'u', 'x', 'X' => b.appendPrinted(conv.spec(&spec, "ll"), @as(c_longlong, args.nextInt64())),
            'c' => b.appendPrinted(conv.spec(&spec, conv.length), @as(c_int, @truncate(args.nextInt64()))),
            'e', 'E', 'f', 'F', 'g', 'G' => b.appendPrinted(conv.spec(&spec, conv.length), args.nextDouble()),
            else => raiseInvalid(),
        }
    }
    return b.s.filled(b.len);
}

pub const c_exports = .{
    .{ "str_format", &format },
};

comptime {
    common.exportAll(@This());
}
