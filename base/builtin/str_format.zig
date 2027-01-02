// The text of values: the quoted and escaped text of repr and ascii, and the
// formatting behind Acton's % operator and interpolated strings.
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

// A value to format, struct format_arg in str.h
pub const Arg = extern struct {
    kind: Kind,
    value: Value,

    pub const Kind = enum(i64) { int, uint, float, str };
    pub const Value = extern union { int: i64, uint: u64, float: f64, str: *Str };

    pub const c_name = "struct format_arg";

    pub fn of(x: anytype) Arg {
        return switch (@typeInfo(@TypeOf(x))) {
            .int, .comptime_int => if (@TypeOf(x) == u64)
                .{ .kind = .uint, .value = .{ .uint = x } }
            else
                .{ .kind = .int, .value = .{ .int = x } },
            .float, .comptime_float => .{ .kind = .float, .value = .{ .float = x } },
            else => .{ .kind = .str, .value = .{ .str = @ptrCast(@alignCast(x)) } },
        };
    }
};

// The values that a format has left to read
const Args = struct {
    rest: []const Arg,

    fn next(args: *Args, comptime kind: Arg.Kind) @FieldType(Arg.Value, @tagName(kind)) {
        const arg = args.any();
        if (arg.kind != kind)
            raiseInvalid();
        return @field(arg.value, @tagName(kind));
    }

    fn any(args: *Args) Arg {
        if (args.rest.len == 0)
            raiseInvalid();
        const arg = args.rest[0];
        args.rest = args.rest[1..];
        return arg;
    }
};

pub fn raiseInvalid() noreturn {
    common.ValueError.raise("Invalid format string", .{});
}

// One conversion of a format, from its % to its letter
const Conversion = struct {
    // The flags - + space # 0
    left: bool = false,
    plus: bool = false,
    space: bool = false,
    alternate: bool = false,
    zero: bool = false,
    width: usize = 0,
    precision: ?usize = null,
    letter: u8 = undefined,

    // The conversion letter with only the width of conv
    fn as(conv: *const Conversion, letter: u8) Conversion {
        return .{ .left = conv.left, .width = conv.width, .letter = letter };
    }
};

// Reads a format, and with it the arguments for each * width or precision
const Parser = struct {
    rest: []const u8,
    args: Args,

    // The text up to the next conversion, or to the end of the format
    fn literal(p: *Parser) []const u8 {
        const text = p.rest[0 .. str.findByte(p.rest, '%') orelse p.rest.len];
        p.rest = p.rest[text.len..];
        return text;
    }

    // The conversion that starts where literal stopped, or null at the end of
    // the format
    fn conversion(p: *Parser) ?Conversion {
        if (!p.skip('%'))
            return null;
        var conv: Conversion = .{};
        while (p.rest.len > 0) : (p.rest = p.rest[1..]) switch (p.rest[0]) {
            '-' => conv.left = true,
            '+' => conv.plus = true,
            ' ' => conv.space = true,
            '#' => conv.alternate = true,
            '0' => conv.zero = true,
            else => break,
        };
        if (p.skip('*')) {
            const width = p.args.next(.int);
            if (width < 0) conv.left = true;
            conv.width = checked(@abs(width));
        } else {
            conv.width = p.number();
        }
        if (p.skip('.')) {
            if (p.skip('*')) {
                const precision = p.args.next(.int);
                if (precision >= 0) conv.precision = checked(@intCast(precision));
            } else {
                conv.precision = p.number();
            }
        }
        // A length modifier of C, which says nothing here
        while (p.skip('h') or p.skip('l') or p.skip('L')) {}
        if (p.rest.len == 0)
            raiseInvalid();
        conv.letter = p.rest[0];
        p.rest = p.rest[1..];
        return conv;
    }

    // Whether ch is next, which is then skipped
    fn skip(p: *Parser, ch: u8) bool {
        const found = p.rest.len > 0 and p.rest[0] == ch;
        if (found) p.rest = p.rest[1..];
        return found;
    }

    // The number that is next, or 0
    fn number(p: *Parser) usize {
        var n: usize = 0;
        while (p.rest.len > 0 and std.ascii.isDigit(p.rest[0])) : (p.rest = p.rest[1..])
            n = checked(10 * n + (p.rest[0] - '0'));
        return n;
    }

    // n as a width or a precision, which are at most the largest c_int
    fn checked(n: u64) usize {
        if (n > std.math.maxInt(c_int))
            raiseInvalid();
        return n;
    }
};

// The result as it is written: the first len of the cap bytes of s. A longer
// result is copied into a new str.
const Buffer = struct {
    s: *Str,
    len: usize = 0,
    cap: usize,

    fn init(cap: usize) Buffer {
        return .{ .s = str.unfilled(Str, 0, cap), .cap = cap };
    }

    // The next n bytes, for the caller to fill. The result is checked as it
    // grows, by lengths of at most max_str_len and widths of an int, so the
    // sum can't overflow before it is checked.
    inline fn add(b: *Buffer, n: usize) []u8 {
        const from = b.len;
        b.len += n;
        if (b.len > b.cap)
            b.grow(from);
        return str.bytesOf(b.s)[from..b.len];
    }

    // Makes room for len bytes, of which from are written
    noinline fn grow(b: *Buffer, from: usize) void {
        str.checkLen(@intCast(b.len));
        const wider = Buffer.init(@max(2 * b.cap, b.len));
        @memcpy(str.bytesOf(wider.s)[0..from], str.bytesOf(b.s)[0..from]);
        b.s = wider.s;
        b.cap = wider.cap;
    }

    fn addText(b: *Buffer, text: []const u8) void {
        @memcpy(b.add(text.len), text);
    }

    // Adds the str of arg, cut to the precision of conv
    fn addAny(b: *Buffer, arg: Arg, conv: *const Conversion) void {
        if (arg.kind != .str and conv.precision != null)
            return b.addStr(format("%s", &.{arg}), conv);
        switch (arg.kind) {
            .int => b.addInt(arg.value.int, &conv.as('d')),
            .uint => b.addInt(@bitCast(arg.value.uint), &conv.as('u')),
            .float => {
                var all_digits = conv.as('g');
                all_digits.precision = FloatText.max_digits;
                b.addFloat(arg.value.float, &all_digits);
            },
            .str => b.addStr(arg.value.str, conv),
        }
    }

    // Adds s, cut to the precision of conv, in chars
    fn addStr(b: *Buffer, s: *Str, conv: *const Conversion) void {
        const all: usize = @intCast(s.nchars);
        const nchars = @min(all, conv.precision orelse all);
        const nbytes = if (nchars < all) str.offsetOf(s, @intCast(nchars)) else str.sizeOf(s);
        const padding = conv.width -| nchars;
        if (!conv.left) @memset(b.add(padding), ' ');
        str.copyStart(s, nbytes, b.add(nbytes).ptr);
        if (conv.left) @memset(b.add(padding), ' ');
    }

    // Adds x, in at least as many digits as the precision of conv. The
    // letters but d and i take the bits of x as an unsigned integer.
    fn addInt(b: *Buffer, x: i64, conv: *const Conversion) void {
        const value: u64 = switch (conv.letter) {
            'd', 'i' => @abs(x),
            else => @bitCast(x),
        };
        const prefix: []const u8 = switch (conv.letter) {
            'd', 'i' => if (x < 0) "-" else if (conv.plus) "+" else if (conv.space) " " else "",
            'x' => if (conv.alternate and x != 0) "0x" else "",
            'X' => if (conv.alternate and x != 0) "0X" else "",
            else => "",
        };
        const base: u8 = switch (conv.letter) {
            'x', 'X' => 16,
            'o' => 8,
            else => 10,
        };
        const case: std.fmt.Case = if (conv.letter == 'X') .upper else .lower;
        var buffer: [22]u8 = undefined; // 64 bits in octal
        const digits = if (value == 0 and conv.precision == 0)
            ""
        else
            buffer[0..std.fmt.printInt(&buffer, value, base, case, .{})];

        var zeros = (conv.precision orelse 0) -| digits.len;
        // The alternate form of octal starts with a 0
        if (conv.letter == 'o' and conv.alternate and zeros == 0 and !std.mem.startsWith(u8, digits, "0"))
            zeros = 1;
        if (conv.zero and !conv.left and conv.precision == null)
            zeros = @max(zeros, conv.width -| (prefix.len + digits.len));

        const padding = conv.width -| (prefix.len + zeros + digits.len);
        if (!conv.left) @memset(b.add(padding), ' ');
        b.addText(prefix);
        @memset(b.add(zeros), '0');
        b.addText(digits);
        if (conv.left) @memset(b.add(padding), ' ');
    }

    // Adds x, rounded from the shortest digits that stand for it. Without an
    // exponent, an x of 2^53 or more has all of its digits.
    fn addFloat(b: *Buffer, x: f64, conv: *const Conversion) void {
        const upper = std.ascii.isUpper(conv.letter);
        const finite = std.math.isFinite(x);
        const sign = if (std.math.isNan(x)) "" else if (std.math.signbit(x)) "-" else if (conv.plus) "+" else if (conv.space) " " else "";
        const precision = conv.precision orelse 6;
        var buffer: FloatText.Digits = undefined;
        const text: FloatText = if (std.math.isNan(x))
            .{ .digits = if (upper) "NAN" else "nan" }
        else if (!finite)
            .{ .digits = if (upper) "INF" else "inf" }
        else switch (conv.letter) {
            'f', 'F' => .decimal(&buffer, @abs(x), precision),
            'e', 'E' => .scientific(&buffer, @abs(x), precision),
            else => .general(&buffer, @abs(x), @max(precision, 1), conv.alternate),
        };
        // The alternate form always has a point
        const point = if (conv.alternate and finite and !text.hasPoint()) "." else "";
        var exponent_buffer: ["e+308".len]u8 = undefined;
        const exponent = if (text.exponent) |e|
            std.fmt.bufPrint(&exponent_buffer, "{c}{c}{d:0>2}", .{
                @as(u8, if (upper) 'E' else 'e'), @as(u8, if (e < 0) '-' else '+'), @abs(e),
            }) catch unreachable
        else
            "";

        const padding = conv.width -| (sign.len + text.digits.len + point.len + text.zeros + exponent.len);
        const zeros = if (conv.zero and !conv.left and finite) padding else 0;
        if (!conv.left) @memset(b.add(padding - zeros), ' ');
        b.addText(sign);
        @memset(b.add(zeros), '0');
        b.addText(text.digits);
        b.addText(point);
        @memset(b.add(text.zeros), '0');
        b.addText(exponent);
        if (conv.left) @memset(b.add(padding), ' ');
    }
};

// The text of a float that is finite and not negative: digits, which can have
// a point among them, then zeros, then an exponent of ten
const FloatText = struct {
    digits: []const u8,
    zeros: usize = 0,
    exponent: ?i32 = null,

    // All digits that std.fmt gives for a float lie within so many, and
    // within so many decimals. What is asked for beyond them is zeros.
    const max_digits = 17;
    const max_decimals = 342;
    const Digits = [std.fmt.float.bufferSize(.decimal, f64) + max_decimals]u8;

    fn decimal(buffer: *Digits, x: f64, decimals: usize) FloatText {
        // From here on every float is a whole number, which can have more
        // digits than the shortest that stand for it
        if (x >= 1 << 53) {
            var n = std.fmt.printInt(buffer, @as(u1024, @intFromFloat(x)), 10, .lower, .{});
            if (decimals > 0) {
                buffer[n] = '.';
                n += 1;
            }
            return .{ .digits = buffer[0..n], .zeros = decimals };
        }
        const shown = @min(decimals, max_decimals);
        const digits = std.fmt.float.render(buffer, x, .{ .mode = .decimal, .precision = shown }) catch unreachable;
        return .{ .digits = digits, .zeros = decimals - shown };
    }

    fn scientific(buffer: *Digits, x: f64, decimals: usize) FloatText {
        const shown = @min(decimals, max_digits - 1);
        const text = std.fmt.float.render(buffer, x, .{ .mode = .scientific, .precision = shown }) catch unreachable;
        const digits, const exponent = std.mem.cutScalarLast(u8, text, 'e').?;
        return .{ .digits = digits, .zeros = decimals - shown, .exponent = std.fmt.parseInt(i32, exponent, 10) catch unreachable };
    }

    // n digits, with an exponent if it is under -4 or there are fewer digits
    // than it takes, and without the zeros at the end of the decimals unless
    // zeros is set
    fn general(buffer: *Digits, x: f64, n: usize, zeros: bool) FloatText {
        var text = scientific(buffer, x, n - 1);
        const exponent = text.exponent.?;
        if (exponent >= -4 and exponent < n)
            text = decimal(buffer, x, if (exponent < 0) n - 1 + @abs(exponent) else n - 1 - @abs(exponent));
        if (!zeros and text.hasPoint()) {
            text.digits = std.mem.trimEnd(u8, std.mem.trimEnd(u8, text.digits, "0"), ".");
            text.zeros = 0;
        }
        return text;
    }

    fn hasPoint(text: FloatText) bool {
        return str.findByte(text.digits, '.') != null;
    }
};

// The str that text, a format of the % operator, makes of args. Width and
// precision of %s, %r and %a count chars. %s takes a number for its str, %r and
// %a insert the repr and the ascii of a str, and %c the char of a code point.
pub fn format(text: []const u8, args: []const Arg) *Str {
    // The size when each value is as wide as its type gets, or a str takes
    // the place of its %s
    var size = text.len;
    for (args) |arg| size += switch (arg.kind) {
        .int, .uint => 20,
        .float => 24,
        .str => str.sizeOf(arg.value.str) -| 2,
    };
    // A result too long for a str raises as the buffer grows to it
    var b = Buffer.init(@min(size, str.max_str_len));
    var p: Parser = .{ .rest = text, .args = .{ .rest = args } };
    while (true) {
        b.addText(p.literal());
        const conv = p.conversion() orelse break;
        switch (conv.letter) {
            '%' => b.addText("%"),
            's' => b.addAny(p.args.any(), &conv),
            'r' => b.addStr(repr(p.args.next(.str)), &conv),
            'a' => b.addStr(quoted("", str.data(str.flat(p.args.next(.str))), ""), &conv),
            'c' => b.addStr(char(p.args.next(.int)), &conv),
            'd', 'i', 'o', 'u', 'x', 'X' => b.addInt(p.args.next(.int), &conv),
            'e', 'E', 'f', 'F', 'g', 'G' => b.addFloat(p.args.next(.float), &conv),
            else => raiseInvalid(),
        }
    }
    return b.s.filled(b.len);
}

fn char(code_point: i64) *Str {
    return str.fromCodePoint(code_point) orelse common.ValueError.raise("%c: argument is not a valid Unicode code point", .{});
}

// format for generated code
fn strFormat(text: [*]const u8, nbytes: i64, args: [*]const Arg, nargs: i64) callconv(.c) *Str {
    return format(text[0..@intCast(nbytes)], args[0..@intCast(nargs)]);
}

pub const c_exports = .{
    .{ "str_format", &strFormat },
};

comptime {
    common.exportAll(@This());
}
