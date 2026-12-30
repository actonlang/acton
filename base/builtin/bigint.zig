// The type bigint, the int of any size: its constructors, __init__,
// serialization, str and repr, the protocol witness methods and the
// functions that generated code calls for them, B_bigint_add and the others.
//
// bigint.h is what C sees of bigint: the box struct, the macros that
// generated code compares with and the declarations of what this file
// exports. ../c_checks.zig checks them against the Zig code.
//
// The value of a bigint is a zz_struct of bsdnt, and the arithmetic is that
// of bsdnt. The few bsdnt functions that are static inline in its headers
// are written out here.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");
const common = @import("common.zig");
const Bool = @import("bool.zig").Bool;
const Float = @import("float.zig").Float;
const ints = @import("int.zig");
const serialize = @import("serialize.zig");
const strs = @import("str.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Int = common.Int;
const Tuple = common.Tuple;
const State = common.State;
const Row = common.Row;
const Atom = common.Opaque("struct B_atom");
const NoneType = common.Opaque("struct B_NoneType");
const Complex = common.Opaque("struct B_complex");

// BIGINT_ID in registration.h
const serial_id = 63;

// The values of C constants
pub const c_values = .{
    .{ "ACTON_GC_KIND(struct B_bigint, B_bigintG_GCFIELDS)", @intFromEnum(common.kindOf(Bigint)) },
};

// A zz_struct of bsdnt: the limbs of the magnitude, lowest first, their
// number with the sign of the value, and how many fit in n. Zero has no
// limbs, and n is null until bsdnt allocates them.
pub const Zz = extern struct {
    n: ?[*]u64,
    size: i64,
    alloc: i64,

    pub const c_name = "zz_struct";

    // The magnitude, |size| limbs
    pub inline fn limbs(z: *const Zz) []u64 {
        return if (z.size == 0) &.{} else z.n.?[0..@abs(z.size)];
    }

    // The lowest limb of the magnitude, 0 for zero
    inline fn lowLimb(z: *const Zz) u64 {
        return if (z.size == 0) 0 else z.n.?[0];
    }

    // zz_equal in zz.h: whether a and b are the same value
    fn equal(a: *const Zz, b: *const Zz) bool {
        if (a.size != b.size) return false;
        return std.mem.eql(u64, a.limbs(), b.limbs());
    }

    // The largest power of 10 whose digits fit in a limb as a signed word
    const pow10_in_word = 18;

    // log2(64) - log2(18) - log2(log2(10)): how many squarings of 10^18 reach
    // the size of a value, less log2 of its number of limbs
    const squarings_offset = 9.805415291306852e-2;

    // Writes the decimal digits of n at pos in res and returns the position
    // after them. dens[i] is 10^18 squared i times, and n is less than dens[d]
    // squared, so it splits at dens[d] into a high and a low half. The head,
    // the top chunk of the value, has no leading zeros. Every other chunk takes
    // 18 * 2^(d+1) places, and the '0' bytes that res holds are its leading
    // zeros.
    fn digits(head: bool, n: *const Zz, dens: []const Zz, d: isize, res: [*]u8, pos: usize) usize {
        if (d >= 0) {
            const den = &dens[@intCast(d)];
            var hi: Zz = undefined;
            var lo: Zz = undefined;
            c.zz_init_fit(&hi, den.size);
            c.zz_init_fit(&lo, den.size);
            c.zz_divrem(&hi, &lo, n, den);
            if (hi.size == 0 and head) return digits(head, &lo, dens, d - 1, res, pos);
            const next = digits(head, &hi, dens, d - 1, res, pos);
            return digits(false, &lo, dens, d - 1, res, next);
        }
        // The leading chunk can be a whole limb, up to 20 decimal digits.
        // zz_divrem does not write the limbs of a zero result, and its limbs
        // are not cleared, so the size decides.
        var buf: [20]u8 = undefined;
        const s = std.fmt.bufPrint(&buf, "{d}", .{n.lowLimb()}) catch unreachable;
        if (head) {
            @memcpy(res[pos..][0..s.len], s);
            return pos + s.len;
        }
        @memcpy(res[pos + pow10_in_word - s.len ..][0..s.len], s);
        return pos + pow10_in_word;
    }

    // get_str: the decimal digits of n with a - if it is negative, as a C
    // string
    pub fn getStr(n: *Zz) callconv(.c) [*:0]u8 {
        // The length estimate below takes log10 of the top limb, so the zero
        // limbs at the top go first
        const nlen = normalise(n.n, @intCast(@abs(n.size)));
        if (nlen == 0) return @constCast("0");
        const m: usize = @intCast(nlen);
        var npos: Zz = undefined;
        c.zz_init_fit(&npos, nlen);
        @memcpy(npos.n.?[0..m], n.n.?[0..m]);
        npos.size = nlen;
        const negative = n.size < 0;
        // At most ceil(log2(2^63) + offset) = 64 squarings
        var dens: [64]Zz = undefined;
        var d: usize = 0;
        if (nlen > 1) {
            d = @intFromFloat(@ceil(c.log2(@floatFromInt(nlen)) + squarings_offset));
            c.zz_init_fit(&dens[0], 1);
            c.zz_seti(&dens[0], 10);
            c.zz_powi(&dens[0], &dens[0], pow10_in_word);
            for (1..d) |i| {
                c.zz_init_fit(&dens[i], 2 * dens[i - 1].size);
                c.zz_mul(&dens[i], &dens[i - 1], &dens[i - 1]);
            }
        }
        // For most n one more byte than the digits need, so that a value whose
        // estimate is close to an integer still fits
        const top: f32 = @floatFromInt(npos.n.?[m - 1]);
        const estimate = c.log10(top) + @as(f64, @floatFromInt((nlen - 1) * 64)) * c.log10(2.0) + @as(f64, if (negative) 1.0 else 0.0);
        const len: usize = @intFromFloat(@ceil(estimate) + 2.0);
        const res = common.pointerFree(u8, len);
        @memset(res, '0');
        var pos: usize = 0;
        if (negative) {
            res[0] = '-';
            pos = 1;
        }
        const end = digits(true, &npos, dens[0..d], @as(isize, @intCast(d)) - 1, res.ptr, pos);
        res[end] = 0;
        return res[0..end :0];
    }

    // Sets a to the int that s is, read with base if it is given
    fn setStr(a: *Zz, s: []const u8, base: ?*Int) void {
        const lit = Literal.scan(s, base);
        switch (lit) {
            .number => |k| setNumber(a, k.negative, k.base, k.digits),
            else => common.raiseValueError(lit.complaint(s)),
        }
    }

    // setStr of the bytes of s. A node is read from a malloc'd copy, which is
    // freed before a raise.
    fn setFromStr(a: *Zz, s: *Str, base: ?*Int) void {
        const n: usize = @intCast(s.nbytes);
        if (s.bytes) |bytes| return setStr(a, bytes[0..n], base);
        var copy: ?[*]u8 = null;
        const bytes = c.actStrRead(s, &copy)[0..n];
        const lit = Literal.scan(bytes, base);
        switch (lit) {
            .number => |k| setNumber(a, k.negative, k.base, k.digits),
            else => {
                const why = lit.complaint(bytes);
                c.free(copy);
                common.raiseValueError(why);
            },
        }
        c.free(copy);
    }

    // Sets a to the value of the digits of number
    fn setNumber(a: *Zz, negative: bool, base: u8, s: []const u8) void {
        const w = digits_in_word[base];
        const parts: i64 = @intCast(s.len / w);
        const offset = s.len % w;
        if (offset == 0) {
            setParts(a, s.ptr, base, parts);
        } else {
            const head = wordValue(s.ptr, offset, base);
            if (parts > 0) {
                var rest: Zz = .{ .n = null, .size = 0, .alloc = 0 };
                setParts(&rest, s.ptr + offset, base, parts);
                c.zz_seti(a, base);
                c.zz_powi(a, a, @as(i64, w) * parts);
                c.zz_muli(a, a, @intCast(head));
                c.zz_add(a, a, &rest);
            } else {
                c.zz_seti(a, @intCast(head));
            }
        }
        if (negative) a.size = -a.size;
    }

    // Sets a to the value of the digits at s, parts times digits_in_word[base]
    // of them: the top half and the bottom half each, joined with a power of
    // the base
    fn setParts(a: *Zz, s: [*]const u8, base: u8, parts: i64) void {
        const w = digits_in_word[base];
        if (parts == 1) {
            c.zz_seti(a, @intCast(wordValue(s, w, base)));
            return;
        }
        const hi = @divTrunc(parts, 2);
        const lo = parts - hi;
        var hires: Zz = .{ .n = null, .size = 0, .alloc = 0 };
        var lores: Zz = .{ .n = null, .size = 0, .alloc = 0 };
        setParts(&hires, s, base, hi);
        setParts(&lores, s + @as(usize, @intCast(hi * @as(i64, w))), base, lo);
        c.zz_seti(a, base);
        c.zz_powi(a, a, @as(i64, w) * lo);
        c.zz_mul(a, a, &hires);
        c.zz_add(a, a, &lores);
    }
};

// struct B_bigint in bigint.h
pub const Bigint = extern struct {
    class: *Class,
    val: Zz,

    pub const c_name = "struct B_bigint";

    // A new bigint of the value zero, which has no limbs: bsdnt allocates them
    // when an operation stores into it. Cleared fields are the zero of zz_init.
    fn fresh() *Bigint {
        return common.cleared(Bigint, comptime common.kindOf(Bigint), &c.B_bigintG_methods);
    }

    // A new bigint of one limb, word, and size 1 or -1
    fn ofWord(word: u64, size: i64) *Bigint {
        const res = fresh();
        c.zz_fit(&res.val, 1);
        res.val.n.?[0] = word;
        res.val.size = size;
        return res;
    }

    // The shared bigints 0 to 255, which toB_bigint returns and nothing writes
    const small: [256]Bigint = blk: {
        var t: [256]Bigint = undefined;
        for (&t, 0..) |*b, i| b.* = .{
            .class = &c.B_bigintG_methods,
            .val = .{ .n = @constCast(small_limbs[i..].ptr), .size = if (i == 0) 0 else 1, .alloc = 1 },
        };
        break :blk t;
    };

    // The limbs of the shared bigints 0 to 255
    const small_limbs: [256]u64 = blk: {
        var t: [256]u64 = undefined;
        for (&t, 0..) |*w, i| w.* = i;
        break :blk t;
    };

    // The bigint of n
    fn of(n: i64) callconv(.c) *Bigint {
        if (n >= 0 and n < small.len) return @constCast(&small[@intCast(n)]);
        return ofWord(@abs(n), if (n < 0) -1 else 1);
    }

    // The bigint of the unsigned v
    fn ofUnsigned(v: u64) *Bigint {
        return if (v == 0) of(0) else ofWord(v, 1);
    }

    // The bigint of the atom a, read in base if a is a str
    pub fn new(a: ?*Atom, base: ?*Int) callconv(.c) *Bigint {
        if (base != null) {
            if (!common.isInstance(a, &common.c.B_strG_methods))
                common.raise(&c.B_ValueErrorG_methods, "integer type constructor: base argument is only allowed when converting from a str");
            const res = fresh();
            res.val.setFromStr(@ptrCast(@alignCast(a)), base);
            return res;
        }
        if (common.isInstance(a, &c.B_bigintG_methods)) return @ptrCast(@alignCast(a));
        inline for (ints.types) |t| {
            const class = @extern(*Class, .{ .name = "B_" ++ t.name ++ "G_methods" });
            if (common.isInstance(a, class)) {
                const v = ints.value(t.T, a);
                return if (comptime @typeInfo(t.T).int.signedness == .signed) of(v) else ofUnsigned(v);
            }
        }
        if (common.isInstance(a, &c.B_floatG_methods)) {
            const x = @as(*Float, @ptrCast(@alignCast(a))).val;
            const fr = std.math.frexp(x);
            if (fr.exponent > 52) {
                const top = of(@intFromFloat(fr.significand * 4503599627370496.0)); // 2^52
                return top.lshift(fr.exponent - 52);
            }
            // Out of range, the nearest i64, as float.zig converts
            return of(std.math.lossyCast(i64, x));
        }
        if (common.isInstance(a, &c.B_boolG_methods))
            return of(@intFromBool(@as(*Bool, @ptrCast(@alignCast(a))).val));
        if (common.isInstance(a, &common.c.B_strG_methods)) {
            const res = fresh();
            res.val.setFromStr(@ptrCast(@alignCast(a)), null);
            return res;
        }
        common.raise(&c.B_ValueErrorG_methods, "integer type constructor: unsupported atom type");
    }

    // The bigint of the C string s, in base 10 unless it has a prefix
    fn ofCString(s: [*:0]u8) callconv(.c) *Bigint {
        const res = fresh();
        res.val.setStr(std.mem.span(s), null);
        return res;
    }

    // Returns None, which is NULL. self is new, so its fields need no write
    // barrier.
    pub fn __init__(self: *Bigint, a: ?*Atom, base: ?*Int) callconv(.c) ?*NoneType {
        self.val = new(a, base).val;
        return null;
    }

    // One row: the size, then the limbs of the magnitude
    pub fn __serialize__(self: *Bigint, state: *State) callconv(.c) void {
        const l = self.val.limbs();
        const row = c.@"$add_header"(serial_id, @intCast(1 + l.len), state);
        row.blob()[0] = @ptrFromInt(@as(usize, @bitCast(self.val.size)));
        const dst: [*]u64 = @ptrCast(row.blob() + 1);
        @memcpy(dst[0..l.len], l);
    }

    pub fn __deserialize__(restored: ?*Bigint, state: *State) callconv(.c) *Bigint {
        const res = restored orelse blk: {
            const b = fresh();
            serialize.register(b, state);
            break :blk b;
        };
        const row = state.takeRow();
        const size: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        const nwords: usize = @abs(size);
        // The --db restore fills a bigint that an earlier pass allocated
        wbar.store(&res.val.n, if (nwords > 0) common.pointerFree(u64, nwords).ptr else null);
        res.val.size = size;
        res.val.alloc = @intCast(nwords);
        const src: [*]const u64 = @ptrCast(row.blob() + 1);
        if (nwords > 0) @memcpy(res.val.n.?[0..nwords], src[0..nwords]);
        return res;
    }

    // str and repr, which are the same
    fn text(n: *Bigint) callconv(.c) *Str {
        return @ptrCast(strs.asciiStr(&.{std.mem.span(n.val.getStr())}));
    }

    // n as an i64, which it must fit in
    fn toI64(n: *Bigint) callconv(.c) i64 {
        const k = n.val.lowLimb();
        if (!fitsI64(n.val.size, k)) {
            std.debug.print("internal error: overflow in converting int to bounded int\n", .{});
            c.exit(1);
        }
        return limbI64(n.val.size, k);
    }

    // n as an i64 for __int__ and __index__, or a ValueError
    fn checkedI64(n: *Bigint, comptime what: []const u8) i64 {
        const k = n.val.lowLimb();
        if (!fitsI64(n.val.size, k))
            raiseValueError(&.{ "bigint." ++ what ++ ": value ", std.mem.span(n.val.getStr()), " out of range for type int" });
        return limbI64(n.val.size, k);
    }

    // Whether the value of sign size and lowest limb k fits in an i64
    inline fn fitsI64(size: i64, k: u64) bool {
        return @abs(size) <= 1 and k <= @as(u64, if (size < 0) 1 << 63 else std.math.maxInt(i64));
    }

    // The i64 of sign size and magnitude k, which fits
    inline fn limbI64(size: i64, k: u64) i64 {
        return if (size < 0) -@as(i64, @bitCast(k -% 1)) - 1 else @bitCast(k);
    }

    // What generated code calls for a bigint without a witness

    fn add(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        const res = fresh();
        c.zz_add(&res.val, &a.val, &b.val);
        return res;
    }

    fn zero() callconv(.c) *Bigint {
        return of(0);
    }

    fn complex(_: *Bigint) callconv(.c) *Complex {
        common.raise(&c.B_NotImplementedErrorG_methods, "Number.__complex__ not implemented for int");
    }

    fn fromatom(a: ?*Atom) callconv(.c) *Bigint {
        return new(a, null);
    }

    fn mul(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        const res = fresh();
        c.zz_mul(&res.val, &a.val, &b.val);
        return res;
    }

    fn pow(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (c.zz_cmpi(&b.val, 0) < 0)
            raiseValueError(&.{ "int.__pow__(): negative exponent: ", std.mem.span(b.val.getStr()) });
        if (c.zz_cmpi(&b.val, std.math.maxInt(i64)) > 0)
            raiseValueError(&.{ "int.__pow__(): exponent out of range (>INT64_MAX):  ", std.mem.span(b.val.getStr()) });
        const res = fresh();
        if (b.val.size == 0) {
            c.zz_seti(&res.val, 1);
        } else {
            // The exponent of __pow__ is an i64 in the Acton protocol
            c.zz_powi(&res.val, &a.val, @bitCast(b.val.n.?[0]));
        }
        return res;
    }

    fn neg(a: *Bigint) callconv(.c) *Bigint {
        const res = fresh();
        c.zz_neg(&res.val, &a.val);
        return res;
    }

    fn pos(a: *Bigint) callconv(.c) *Bigint {
        return a;
    }

    fn real(_: *Bigint, _: *common.Real) callconv(.c) Word {
        common.raise(&c.B_NotImplementedErrorG_methods, "Number.__real__ not implemented for int");
    }

    fn imag(_: *Bigint, _: *common.Real) callconv(.c) Word {
        common.raise(&c.B_NotImplementedErrorG_methods, "Number.__imag__ not implemented for int");
    }

    fn abs(a: *Bigint, wit: *common.Real) callconv(.c) Word {
        const res = fresh();
        c.zz_set(&res.val, &a.val);
        res.val.size = @intCast(@abs(a.val.size));
        return wit.fromatom(res);
    }

    fn conjugate(a: *Bigint) callconv(.c) *Bigint {
        return a;
    }

    fn float(n: *Bigint) callconv(.c) f64 {
        return Float.fromBigint(&n.val);
    }

    fn trunc(n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(n);
    }

    fn floor(n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(n);
    }

    fn ceil(n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(n);
    }

    // n rounded to 10^-p, halves away from zero
    fn round(n: *Bigint, p: *Int) callconv(.c) *Bigint {
        if (n.val.size < 0) {
            const m = fresh();
            c.zz_neg(&m.val, &n.val);
            const res = m.round(p);
            c.zz_neg(&res.val, &res.val);
            return res;
        }
        if (p.val >= 0) return n;
        const p10 = of(10).pow(of(p.val).neg());
        const half = p10.floordiv(of(2));
        return n.add(half).floordiv(p10).mul(p10);
    }

    fn numerator(n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(n);
    }

    fn denominator(_: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return wit.fromatom(of(1));
    }

    fn int(n: *Bigint) callconv(.c) i64 {
        return checkedI64(n, "__int__");
    }

    fn index(n: *Bigint) callconv(.c) i64 {
        return checkedI64(n, "__index__");
    }

    fn divmod(a: *Bigint, b: *Bigint) callconv(.c) *Tuple {
        if (b.val.size == 0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "integer divmod: divisor is zero");
        const q = fresh();
        const r = fresh();
        c.zz_divrem(&q.val, &r.val, &a.val, &b.val);
        return common.pair(q, r);
    }

    fn floordiv(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (b.val.size == 0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "integer floordiv: divisor is zero");
        const res = fresh();
        c.zz_div(&res.val, &a.val, &b.val);
        return res;
    }

    fn mod(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (b.val.size == 0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "integer divmod: divisor is zero");
        // bsdnt has no remainder-only operation, but its quotient need not
        // be a bigint: a zz value that is cleared after
        var q: Zz = .{ .n = null, .size = 0, .alloc = 0 };
        const r = fresh();
        c.zz_divrem(&q, &r.val, &a.val, &b.val);
        c.zz_clear(&q);
        return r;
    }

    fn lshift(a: *Bigint, b: i64) callconv(.c) *Bigint {
        const ma = a.val.size;
        if (ma == 0 or b == 0) return a;
        if (b < 0) {
            var buf: [20]u8 = undefined;
            raiseValueError(&.{ "bigint.__lshift__: negative shift count: ", decimal(&buf, b) });
        }
        const m: i64 = @intCast(@abs(ma));
        const shw = @divTrunc(b, 64);
        const shb = @rem(b, 64);
        var mres = m + shw + @intFromBool(shb > 0);
        const res = fresh();
        c.zz_fit(&res.val, mres);
        const r = res.val.n.?;
        r[@intCast(m)] = c.nn_shl_c(r, a.val.n.?, m, shb, 0);
        if (shw > 0) {
            var i: i64 = m - 1 + @intFromBool(shb > 0);
            while (i >= 0) : (i -= 1) r[@intCast(i + shw)] = r[@intCast(i)];
            @memset(r[0..@intCast(shw)], 0);
        }
        mres -= @intFromBool(r[@intCast(mres - 1)] == 0);
        res.val.size = if (ma < 0) -mres else mres;
        return res;
    }

    fn rshift(a: *Bigint, b: i64) callconv(.c) *Bigint {
        const ma = a.val.size;
        if (ma == 0 or b == 0) return a;
        if (b < 0) {
            var buf: [20]u8 = undefined;
            raiseValueError(&.{ "bigint.__rshift__: negative shift count: ", decimal(&buf, b) });
        }
        const res = fresh();
        const shw = @divTrunc(b, 64);
        const shb = @rem(b, 64);
        var mres = @as(i64, @intCast(@abs(ma))) - shw;
        // Every limb of a is shifted out, leaving zero
        if (mres <= 0) return res;
        c.zz_fit(&res.val, mres);
        const r = res.val.n.?;
        _ = c.nn_shr_c(r, a.val.n.? + @as(usize, @intCast(shw)), mres, shb, 0);
        mres -= @intFromBool(r[@intCast(mres - 1)] == 0);
        res.val.size = if (ma < 0) -mres else mres;
        return res;
    }

    fn invert(a: *Bigint) callconv(.c) *Bigint {
        const negated = fresh();
        const res = fresh();
        c.zz_neg(&negated.val, &a.val);
        c.zz_sub(&res.val, &negated.val, &of(1).val);
        return res;
    }

    fn @"and"(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (a.val.size == 0 or b.val.size == 0) return of(0);
        return bitwise(a, b, .@"and");
    }

    fn @"or"(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (b.val.size == 0) return a;
        if (a.val.size == 0) return b;
        return bitwise(a, b, .@"or");
    }

    fn xor(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        if (b.val.size == 0) return a;
        if (a.val.size == 0) return b;
        return bitwise(a, b, .xor);
    }

    fn sub(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        const res = fresh();
        c.zz_sub(&res.val, &a.val, &b.val);
        return res;
    }

    // a / b as a float: the quotient and remainder of a and b, divided by
    // their gcd, as floats
    fn truediv(a: *Bigint, b: *Bigint) callconv(.c) f64 {
        if (b.val.size == 0)
            common.raise(&c.B_ZeroDivisionErrorG_methods, "division by zero");
        const ared = fresh();
        const bred = fresh();
        const q = fresh();
        const r = fresh();
        const g = fresh();
        c.zz_gcd(&g.val, &a.val, &b.val);
        c.zz_div(&ared.val, &a.val, &g.val);
        c.zz_div(&bred.val, &b.val, &g.val);
        c.zz_divrem(&q.val, &r.val, &ared.val, &bred.val);
        return Float.fromBigint(&q.val) + Float.fromBigint(&r.val) / Float.fromBigint(&bred.val);
    }

    fn eq(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return a == b or a.val.equal(&b.val);
    }

    fn ne(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return !eq(a, b);
    }

    fn lt(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return c.zz_cmp(&a.val, &b.val) < 0;
    }

    fn le(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return c.zz_cmp(&a.val, &b.val) <= 0;
    }

    fn gt(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return c.zz_cmp(&a.val, &b.val) > 0;
    }

    fn ge(a: *Bigint, b: *Bigint) callconv(.c) bool {
        return c.zz_cmp(&a.val, &b.val) >= 0;
    }

    // Hashes the lowest limb, 0 for zero
    fn hash(a: *Bigint, h: *common.Hasher) callconv(.c) ?*NoneType {
        const data = a.val.lowLimb();
        h.wyhash.update(std.mem.asBytes(&data));
        return null;
    }

    fn @"bool"(n: *Bigint) callconv(.c) bool {
        return c.zz_cmpi(&n.val, 0) != 0;
    }

    // Applies op to the two's complement forms of a and b. Past its magnitude
    // an operand's limbs are all sign bits, so a non-negative operand of & or a
    // negative operand of | fixes every result limb from its size upwards. The
    // result is computed over the limbs that matter plus one, so its top limb
    // holds only sign bits. A negative result is negated back to a magnitude
    // over the same width; that magnitude is at most 2^(64*(n-1)), so it fits,
    // and normalising strips its zero top limbs.
    inline fn bitwise(a: *Bigint, b: *Bigint, comptime op: Bitwise) *Bigint {
        const as: usize = @abs(a.val.size);
        const bs: usize = @abs(b.val.size);
        const asign: u64 = if (a.val.size < 0) ~@as(u64, 0) else 0;
        const bsign: u64 = if (b.val.size < 0) ~@as(u64, 0) else 0;
        var n = @max(as, bs);
        if (op == .@"and" and !(asign != 0 and bsign != 0))
            n = if (asign != 0) bs else if (bsign != 0) as else @min(as, bs);
        if (op == .@"or" and (asign != 0 or bsign != 0))
            n = if (asign == 0) bs else if (bsign == 0) as else @min(as, bs);
        n += 1;
        const res = fresh();
        c.zz_fit(&res.val, @intCast(n));
        const r = res.val.n.?;
        const an = a.val.n;
        const bn = b.val.n;
        var i: usize = 0;
        if (asign == 0 and bsign == 0) {
            // Non-negative operands are their own two's complement forms. Past
            // the shorter one, & gives 0 and | and ^ copy the longer one.
            const longer = if (as > bs) an else bn;
            while (i < @min(as, bs)) : (i += 1) r[i] = bitwiseLimb(op, an.?[i], bn.?[i]);
            while (i < n - 1) : (i += 1) r[i] = longer.?[i];
            res.val.size = normalise(r, @intCast(n - 1));
            return res;
        }
        var acarry = asign & 1;
        var bcarry = bsign & 1;
        while (i < @min(as, bs)) : (i += 1)
            r[i] = bitwiseLimb(op, twosComplementLimb(an.?[i], asign, &acarry), twosComplementLimb(bn.?[i], bsign, &bcarry));
        while (i < n) : (i += 1)
            r[i] = bitwiseLimb(op, twosComplementLimb(if (i < as) an.?[i] else 0, asign, &acarry), twosComplementLimb(if (i < bs) bn.?[i] else 0, bsign, &bcarry));
        const negative = r[n - 1] != 0;
        if (negative) _ = c.nn_neg_c(r, r, @intCast(n), 0);
        const m = normalise(r, @intCast(n));
        res.val.size = if (negative) -m else m;
        return res;
    }

    fn gcd(a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        const res = fresh();
        c.zz_gcd(&res.val, &a.val, &b.val);
        return res;
    }

    // The gcd d of a and b, with s and t such that s*a + t*b = d
    fn xgcd(a: *Bigint, b: *Bigint) callconv(.c) *Tuple {
        const d = fresh();
        const s = fresh();
        const t = fresh();
        c.zz_xgcd(&d.val, &s.val, &t.val, &a.val, &b.val);
        return triple(d, s, t);
    }
};

const ShowD_bigint = opaque {
    pub const c_name = "struct B_ShowD_bigint";

    pub fn __str__(_: ?*ShowD_bigint, n: *Bigint) callconv(.c) *Str {
        return n.text();
    }

    pub fn __repr__(_: ?*ShowD_bigint, n: *Bigint) callconv(.c) *Str {
        return n.text();
    }
};

const BoolD_bigint = opaque {
    pub const c_name = "struct B_BoolD_bigint";

    pub fn __bool__(_: ?*BoolD_bigint, n: *Bigint) callconv(.c) bool {
        return n.bool();
    }
};

const IntegralD_bigint = opaque {
    pub const c_name = "struct B_IntegralD_bigint";

    pub fn __add__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.add(b);
    }

    pub fn __zero__(_: ?*IntegralD_bigint) callconv(.c) *Bigint {
        return Bigint.zero();
    }

    pub fn __complex__(_: ?*IntegralD_bigint, a: *Bigint) callconv(.c) *Complex {
        return a.complex();
    }

    pub fn __fromatom__(_: ?*IntegralD_bigint, a: ?*Atom) callconv(.c) *Bigint {
        return Bigint.fromatom(a);
    }

    pub fn __mul__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.mul(b);
    }

    pub fn __pow__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.pow(b);
    }

    pub fn __neg__(_: ?*IntegralD_bigint, a: *Bigint) callconv(.c) *Bigint {
        return a.neg();
    }

    pub fn __pos__(_: ?*IntegralD_bigint, a: *Bigint) callconv(.c) *Bigint {
        return a;
    }

    pub fn real(_: ?*IntegralD_bigint, a: *Bigint, wit: *common.Real) callconv(.c) Word {
        return a.real(wit);
    }

    pub fn imag(_: ?*IntegralD_bigint, a: *Bigint, wit: *common.Real) callconv(.c) Word {
        return a.imag(wit);
    }

    pub fn __abs__(_: ?*IntegralD_bigint, a: *Bigint, wit: *common.Real) callconv(.c) Word {
        return a.abs(wit);
    }

    pub fn conjugate(_: ?*IntegralD_bigint, a: *Bigint) callconv(.c) *Bigint {
        return a;
    }

    pub fn __float__(_: ?*IntegralD_bigint, n: *Bigint) callconv(.c) f64 {
        return n.float();
    }

    pub fn __trunc__(_: ?*IntegralD_bigint, n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return n.trunc(wit);
    }

    pub fn __floor__(_: ?*IntegralD_bigint, n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return n.floor(wit);
    }

    pub fn __ceil__(_: ?*IntegralD_bigint, n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return n.ceil(wit);
    }

    pub fn __round__(_: ?*IntegralD_bigint, n: *Bigint, p: *Int) callconv(.c) *Bigint {
        return n.round(p);
    }

    pub fn numerator(_: ?*IntegralD_bigint, n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return n.numerator(wit);
    }

    pub fn denominator(_: ?*IntegralD_bigint, n: *Bigint, wit: *common.Integral) callconv(.c) Word {
        return n.denominator(wit);
    }

    pub fn __int__(_: ?*IntegralD_bigint, n: *Bigint) callconv(.c) i64 {
        return n.int();
    }

    pub fn __index__(_: ?*IntegralD_bigint, n: *Bigint) callconv(.c) i64 {
        return n.index();
    }

    pub fn __divmod__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Tuple {
        return a.divmod(b);
    }

    pub fn __floordiv__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.floordiv(b);
    }

    pub fn __mod__(_: ?*IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.mod(b);
    }

    pub fn __lshift__(_: ?*IntegralD_bigint, a: *Bigint, b: i64) callconv(.c) *Bigint {
        return a.lshift(b);
    }

    pub fn __rshift__(_: ?*IntegralD_bigint, a: *Bigint, b: i64) callconv(.c) *Bigint {
        return a.rshift(b);
    }

    pub fn __invert__(_: ?*IntegralD_bigint, a: *Bigint) callconv(.c) *Bigint {
        return a.invert();
    }
};

const LogicalD_IntegralD_bigint = opaque {
    pub const c_name = "struct B_LogicalD_IntegralD_bigint";

    pub fn __and__(_: ?*LogicalD_IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.@"and"(b);
    }

    pub fn __or__(_: ?*LogicalD_IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.@"or"(b);
    }

    pub fn __xor__(_: ?*LogicalD_IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.xor(b);
    }
};

const MinusD_IntegralD_bigint = opaque {
    pub const c_name = "struct B_MinusD_IntegralD_bigint";

    pub fn __sub__(_: ?*MinusD_IntegralD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Bigint {
        return a.sub(b);
    }
};

const DivD_bigint = opaque {
    pub const c_name = "struct B_DivD_bigint";

    pub fn __truediv__(_: ?*DivD_bigint, a: *Bigint, b: *Bigint) callconv(.c) *Float {
        return Float.box(a.truediv(b));
    }
};

// Ord gives ne, le, gt and ge from these
const OrdD_bigint = opaque {
    pub const c_name = "struct B_OrdD_bigint";

    pub fn __eq__(_: ?*OrdD_bigint, a: *Bigint, b: *Bigint) callconv(.c) bool {
        return a.eq(b);
    }

    pub fn __lt__(_: ?*OrdD_bigint, a: *Bigint, b: *Bigint) callconv(.c) bool {
        return a.lt(b);
    }
};

const HashableD_bigint = opaque {
    pub const c_name = "struct B_HashableD_bigint";

    pub fn hash(_: ?*HashableD_bigint, a: *Bigint, h: *common.Hasher) callconv(.c) ?*NoneType {
        return a.hash(h);
    }
};

// What the text of an int is: its sign, base and digits, or what is wrong
// with it
const Literal = union(enum) {
    number: struct { negative: bool, base: u8, digits: []const u8 },
    // The base argument, which is out of range
    bad_base: i64,
    // The base of a 0x, 0o or 0b prefix, and the other base argument
    conflict: struct { prefix: u8, argument: u8 },
    // In base, s is no int
    not_int: u8,

    // What s is, as int() reads it with base, if base is given. s can hold a
    // NUL, so the digits must run to its end. White space before the number is
    // skipped.
    fn scan(s: []const u8, base_arg: ?*Int) Literal {
        var i: usize = 0;
        // 0 is no space, sign, prefix or digit, so it ends every scan
        const at = struct {
            fn f(t: []const u8, k: usize) u8 {
                return if (k < t.len) t[k] else 0;
            }
        }.f;
        while (std.ascii.isWhitespace(at(s, i))) i += 1;
        var negative = false;
        if (at(s, i) == '+') {
            i += 1;
        } else if (at(s, i) == '-') {
            negative = true;
            i += 1;
        }
        var len: usize = 0;
        var start = i;
        var prefix: u8 = 0;
        if (at(s, i) == '0') {
            i += 1;
            switch (at(s, i)) {
                'x', 'X' => prefix = 16,
                'o', 'O' => prefix = 8,
                'b', 'B' => prefix = 2,
                else => len += 1,
            }
            if (prefix != 0) {
                i += 1;
                start += 2;
            }
        }
        var argument: u8 = 0;
        if (base_arg) |b| {
            if (b.val < 2 or b.val > 36) return .{ .bad_base = b.val };
            argument = @intCast(b.val);
        }
        const base: u8 = if (argument == 0)
            (if (prefix != 0) prefix else 10)
        else if (prefix == 0 or prefix == argument)
            argument
        else
            return .{ .conflict = .{ .prefix = prefix, .argument = argument } };
        while (digit_value[at(s, i)] < base) {
            len += 1;
            i += 1;
        }
        if (len == 0 or i != s.len) return .{ .not_int = base };
        return .{ .number = .{ .negative = negative, .base = base, .digits = s[start..][0..len] } };
    }

    // The message of what is wrong with s, as a str
    fn complaint(lit: Literal, s: []const u8) *Str {
        var b1: [20]u8 = undefined;
        var b2: [20]u8 = undefined;
        return message(switch (lit) {
            .number => unreachable,
            .bad_base => |b| &.{ "integer type constructor: base parameter ", decimal(&b1, b), " is out of range (must be between 2 and 36, inclusive)" },
            .conflict => |k| &.{ "integer type constructor: base specified in str (", decimal(&b1, k.prefix), ") is in conflict with base in parameter base (", decimal(&b2, k.argument), ")" },
            // The message shows at most 512 bytes of s, up to a NUL
            .not_int => |base| blk: {
                const shown = s[0..@min(s.len, 512)];
                const end = std.mem.indexOfScalar(u8, shown, 0) orelse shown.len;
                break :blk &.{ "integer type constructor: string \"", shown[0..end], "\" cannot be interpreted as an int in base ", decimal(&b1, base) };
            },
        });
    }
};

// For each byte, its value as a digit, or 99 for a byte that is no digit.
// A byte is a digit in base b if its value is less than b.
const digit_value: [256]u8 = blk: {
    var t: [256]u8 = @splat(99);
    for ('0'..'9' + 1) |ch| t[ch] = ch - '0';
    for ('a'..'z' + 1) |ch| t[ch] = ch - 'a' + 10;
    for ('A'..'Z' + 1) |ch| t[ch] = ch - 'A' + 10;
    break :blk t;
};

// For each base, the most digits whose value fits in a limb as a signed word
const digits_in_word = [37]u8{ 0, 0, 62, 39, 31, 27, 24, 22, 20, 19, 18, 18, 17, 17, 16, 16, 15, 15, 15, 14, 14, 14, 14, 13, 13, 13, 13, 13, 13, 12, 12, 12, 12, 12, 12, 12, 12 };

// The value of the k digits at s in base
fn wordValue(s: [*]const u8, k: usize, base: u8) u64 {
    var v: u64 = 0;
    for (s[0..k]) |ch| v = v * base + digit_value[ch];
    return v;
}

const Bitwise = enum { @"and", @"or", xor };

inline fn bitwiseLimb(comptime op: Bitwise, x: u64, y: u64) u64 {
    return switch (op) {
        .@"and" => x & y,
        .@"or" => x | y,
        .xor => x ^ y,
    };
}

// The next limb of the two's complement form of a value, given the next limb
// m of its magnitude (0 past the magnitude) and its sign mask (0 for a value
// >= 0, all ones for a negative value). carry starts as the low bit of the
// sign mask and carries the +1 of ~m + 1 upwards.
inline fn twosComplementLimb(m: u64, sign: u64, carry: *u64) u64 {
    const w = (m ^ sign) +% carry.*;
    carry.* &= @intFromBool(m == 0);
    return w;
}

// nn_normalise in nn.h: m less the zero limbs at the top of the m limbs at a
fn normalise(a: ?[*]const u64, m: i64) i64 {
    var k = m;
    while (k != 0 and a.?[@intCast(k - 1)] == 0) k -= 1;
    return k;
}

// A new tuple of a, b and x, made as $NEWTUPLE in tuple.h makes it with
// acton_new and GC_I_NORMAL. Keep the two in step.
fn triple(a: Word, b: Word, x: Word) *Tuple {
    const bytes = @sizeOf(Tuple) + 3 * @sizeOf(Word);
    const t: *Tuple = @ptrCast(@alignCast(common.make(.normal, &common.c.B_tupleG_methods, bytes)));
    t.size = 3;
    t.components()[0] = a;
    t.components()[1] = b;
    t.components()[2] = x;
    return t;
}

// Raises a ValueError with the message of parts
fn raiseValueError(parts: []const []const u8) noreturn {
    @branchHint(.cold);
    common.raiseValueError(message(parts));
}

// The message of parts, joined and cut at 1023 bytes
fn message(parts: []const []const u8) *Str {
    var buf: [1024]u8 = undefined;
    var n: usize = 0;
    for (parts) |p| {
        const k = @min(p.len, buf.len - 1 - n);
        @memcpy(buf[n..][0..k], p[0..k]);
        n += k;
    }
    buf[n] = 0;
    return c.actStrFromCStringCopy(buf[0..n :0]);
}

// The decimal digits of n
fn decimal(buf: *[20]u8, n: i64) []const u8 {
    return std.fmt.bufPrint(buf, "{d}", .{n}) catch unreachable;
}

// What this file uses of C
pub const c = struct {
    pub extern var B_bigintG_methods: Class;
    pub extern var B_floatG_methods: Class;
    pub extern var B_boolG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_NotImplementedErrorG_methods: Class;
    pub extern var B_ZeroDivisionErrorG_methods: Class;

    pub extern fn zz_init_fit(r: *Zz, m: i64) void;
    pub extern fn zz_clear(r: *Zz) void;
    pub extern fn zz_fit(r: *Zz, m: i64) void;
    pub extern fn zz_cmpi(a: *const Zz, b: i64) c_int;
    pub extern fn zz_cmp(a: *const Zz, b: *const Zz) c_int;
    pub extern fn zz_seti(r: *Zz, x: i64) void;
    pub extern fn zz_set(r: *Zz, a: *const Zz) void;
    pub extern fn zz_neg(r: *Zz, a: *const Zz) void;
    pub extern fn zz_add(r: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_sub(r: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_muli(r: *Zz, a: *const Zz, x: i64) void;
    pub extern fn zz_mul(r: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_divrem(q: *Zz, r: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_div(q: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_powi(r: *Zz, a: *const Zz, b: i64) void;
    pub extern fn zz_gcd(g: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn zz_xgcd(g: *Zz, s: *Zz, t: *Zz, a: *const Zz, b: *const Zz) void;
    pub extern fn nn_neg_c(a: [*]u64, b: [*]const u64, m: i64, ci: u64) u64;
    pub extern fn nn_shl_c(a: [*]u64, b: [*]const u64, m: i64, bits: i64, ci: u64) u64;
    pub extern fn nn_shr_c(a: [*]u64, b: [*]const u64, m: i64, bits: i64, ci: u64) u64;

    pub extern fn actStrFromCStringCopy(s: [*:0]const u8) *Str;
    pub extern fn actStrRead(s: *Str, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn free(p: ?*anyopaque) void;
    pub extern fn exit(status: c_int) noreturn;
    pub extern fn log2(x: f64) f64;
    pub extern fn log10(x: f64) f64;
    pub extern fn @"$add_header"(class_id: c_int, blob_size: i64, state: *State) *Row;
};

// What this file exports
pub const c_exports = .{
    .{ "B_bigintG_new", &Bigint.new },
    .{ "B_bigintD___init__", &Bigint.__init__ },
    .{ "B_bigintD___serialize__", &Bigint.__serialize__ },
    .{ "B_bigintD___deserialize__", &Bigint.__deserialize__ },
    .{ "toB_bigint", &Bigint.of },
    .{ "toB_bigint2", &Bigint.ofCString },
    .{ "fromB_bigint", &Bigint.toI64 },
    .{ "get_str", &Zz.getStr },
    .{ "B_bigint_add", &Bigint.add },
    .{ "B_bigint_zero", &Bigint.zero },
    .{ "B_bigint_complex", &Bigint.complex },
    .{ "B_bigint_fromatom", &Bigint.fromatom },
    .{ "B_bigint_mul", &Bigint.mul },
    .{ "B_bigint_pow", &Bigint.pow },
    .{ "B_bigint_neg", &Bigint.neg },
    .{ "B_bigint_pos", &Bigint.pos },
    .{ "B_bigint_real", &Bigint.real },
    .{ "B_bigint_imag", &Bigint.imag },
    .{ "B_bigint_abs", &Bigint.abs },
    .{ "B_bigint_conjugate", &Bigint.conjugate },
    .{ "B_bigint_float", &Bigint.float },
    .{ "B_bigint_trunc", &Bigint.trunc },
    .{ "B_bigint_floor", &Bigint.floor },
    .{ "B_bigint_ceil", &Bigint.ceil },
    .{ "B_bigint_round", &Bigint.round },
    .{ "B_bigint_numerator", &Bigint.numerator },
    .{ "B_bigint_denominator", &Bigint.denominator },
    .{ "B_bigint_int", &Bigint.int },
    .{ "B_bigint_index", &Bigint.index },
    .{ "B_bigint_divmod", &Bigint.divmod },
    .{ "B_bigint_floordiv", &Bigint.floordiv },
    .{ "B_bigint_mod", &Bigint.mod },
    .{ "B_bigint_lshift", &Bigint.lshift },
    .{ "B_bigint_rshift", &Bigint.rshift },
    .{ "B_bigint_invert", &Bigint.invert },
    .{ "B_bigint_and", &Bigint.@"and" },
    .{ "B_bigint_or", &Bigint.@"or" },
    .{ "B_bigint_xor", &Bigint.xor },
    .{ "B_bigint_sub", &Bigint.sub },
    .{ "B_bigint_truediv", &Bigint.truediv },
    .{ "B_bigint_eq", &Bigint.eq },
    .{ "B_bigint_ne", &Bigint.ne },
    .{ "B_bigint_lt", &Bigint.lt },
    .{ "B_bigint_le", &Bigint.le },
    .{ "B_bigint_gt", &Bigint.gt },
    .{ "B_bigint_ge", &Bigint.ge },
    .{ "B_bigint_hash", &Bigint.hash },
    .{ "B_bigint_bool", &Bigint.@"bool" },
    .{ "B_bigint_str", &Bigint.text },
    .{ "B_bigint_repr", &Bigint.text },
    .{ "B_gcd", &Bigint.gcd },
    .{ "B_xgcd", &Bigint.xgcd },
    .{ "B_ShowD_bigintD_", ShowD_bigint },
    .{ "B_BoolD_bigintD_", BoolD_bigint },
    .{ "B_IntegralD_bigintD_", IntegralD_bigint },
    .{ "B_LogicalD_IntegralD_bigintD_", LogicalD_IntegralD_bigint },
    .{ "B_MinusD_IntegralD_bigintD_", MinusD_IntegralD_bigint },
    .{ "B_DivD_bigintD_", DivD_bigint },
    .{ "B_OrdD_bigintD_", OrdD_bigint },
    .{ "B_HashableD_bigintD_", HashableD_bigint },
};

comptime {
    common.exportAll(@This());
}
