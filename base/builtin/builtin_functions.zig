// The builtin functions print, sorted, type, actorid, ascii, bin, hex, chr and
// ord, the witnesses that the compiler makes for optional values and tuples
// (EqOpt, EqTuple, OrdTuple, HashableTuple, ShowOpt, BoolOpt, ShowTuple and
// BoolTuple), those of None, IdentityActor, and $ASSERT, which an assert
// statement calls.
//
// builtin_functions.h is what C sees: the class structs and objects, and the
// declarations of what this file exports. ../c_checks.zig checks them against
// this file.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");
const class_hierarchy = @import("class_hierarchy.zig");
const none = @import("none.zig");
const serialize = @import("serialize.zig");
const timsort = @import("timsort.zig");
const wbar = @import("../rts/wbar.zig");
const witnesses = @import("staticWitnesses.zig");
const hasher = @import("hasher.zig");
const int = @import("int.zig");
const format = @import("str_format.zig");
const str = @import("str.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const List = common.List;
const Tuple = common.Tuple;
const State = common.State;
const Hasher = common.Hasher;
const Eq = common.Eq;
const Ord = common.Ord;
const Hashable = hasher.Hashable;
const Show = common.Show;
const Integral = common.Integral;
const Bool = common.Bool;
const Iterable = common.Iterable;
const Exception = common.Exception;
const NoneType = common.Opaque("struct B_NoneType");
const File = common.Opaque("FILE");

// What this file uses of C
pub const c = struct {
    pub extern var B_AssertionErrorG_methods: AssertionErrorClass;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_IntegralD_u64G_methods: Class;
    pub extern fn actStrCopyTo(dst: [*]u8, s: *Str) void;
    pub extern fn fwrite(ptr: *const anyopaque, size: usize, n: usize, stream: *File) usize;
    pub extern fn fflush(stream: *File) c_int;
    pub extern fn get_self() ?*common.Actor;
};

// The values of C constants
pub const c_values = .{
    .{ "B_AssertionErrorG_GCKIND", @intFromEnum(common.kindOf(Exception)) },
};

// print ///////////////////////////////////////////////////////////////////////

// stdout and stderr of C, which stdio.h names differently on each system
pub const streams = switch (builtin.os.tag) {
    .windows => struct {
        extern fn __acrt_iob_func(index: c_uint) *File;

        pub fn get(to_stderr: bool) *File {
            return __acrt_iob_func(if (to_stderr) 2 else 1);
        }
    },
    else => if (builtin.os.tag.isDarwin()) struct {
        extern var __stdoutp: *File;
        extern var __stderrp: *File;

        pub fn get(to_stderr: bool) *File {
            return if (to_stderr) __stderrp else __stdoutp;
        }
    } else struct {
        extern var stdout: *File;
        extern var stderr: *File;

        pub fn get(to_stderr: bool) *File {
            return if (to_stderr) stderr else stdout;
        }
    },
};

const space = common.staticStr(" ");
const newline = common.staticStr("\n");

// Copies the bytes of s to dst, and gives their number
fn copyStr(dst: []u8, s: *const Str) usize {
    c.actStrCopyTo(dst.ptr, @constCast(s));
    return @intCast(s.nbytes);
}

// The row bound in the type of print makes show a ShowTuple, whose
// witnesses keep the Show of each element, also through generic *args.
//
// The line goes to the stream in one write, which keeps it whole when other
// threads print. The str of each element is taken once, since a second str
// can differ, and the line is written by its length, since a str can hold
// NUL.
fn print(show: *Show, t: *Tuple, sep_arg: ?*Str, end_arg: ?*Str, to_stderr: bool, flush: bool) callconv(.c) ?*NoneType {
    const shows = @as(*ShowTuple, @ptrCast(show)).w;
    const sep: *const Str = sep_arg orelse &space;
    const end: *const Str = end_arg orelse &newline;
    const n: usize = @intCast(t.size);
    const strs: []Word = common.elems(n);
    var len: usize = @intCast(end.nbytes);
    for (strs, 0..) |*s, i| {
        const w: *Show = @ptrCast(@alignCast(shows.components()[i]));
        const text = w.str(t.components()[i]);
        s.* = text;
        len += @intCast(text.nbytes);
        if (i > 0) len += @intCast(sep.nbytes);
    }
    const line = common.pointerFree(u8, len);
    var pos: usize = 0;
    for (strs, 0..) |s, i| {
        if (i > 0) pos += copyStr(line[pos..], sep);
        pos += copyStr(line[pos..], @ptrCast(@alignCast(s.?)));
    }
    pos += copyStr(line[pos..], end);
    const stream = streams.get(to_stderr);
    _ = c.fwrite(line.ptr, 1, pos, stream);
    if (flush) _ = c.fflush(stream);
    return null;
}

// sorted //////////////////////////////////////////////////////////////////////

fn sorted(wit: *Ord, wit2: *Iterable, iter: Word) callconv(.c) *List {
    const res = List.new(wit2, iter);
    timsort.sort(wit, res.elements());
    return res;
}

// type and actorid ////////////////////////////////////////////////////////////

pub fn @"type"(a: ?*class_hierarchy.Value) callconv(.c) *Str {
    const v = a orelse return none.str;
    return class_hierarchy.nameOf(v.class);
}

// The id of the actor that runs
pub fn actorid() callconv(.c) *Str {
    return common.c.@"$FORMAT"("%lld", @as(c_longlong, c.get_self().?.fields.globkey));
}

// Text of values //////////////////////////////////////////////////////////////

fn ascii(wit: *Show, x: Word) callconv(.c) *Str {
    return format.quoted("", str.data(str.flat(wit.str(x))), "");
}

fn bin(wit: *Integral, x: Word) callconv(.c) *Str {
    return digits('b', 1, wit, x);
}

fn hex(wit: *Integral, x: Word) callconv(.c) *Str {
    return digits('x', 4, wit, x);
}

// The sign of x, 0 and letter, and then the magnitude of x in digits of bits
// bits
inline fn digits(letter: u8, comptime bits: u6, wit: *Integral, x: Word) *Str {
    // A u64 must not pass through __int__, whose result is signed
    const is_u64 = @as(*const anyopaque, wit.class) == @as(*const anyopaque, &c.B_IntegralD_u64G_methods);
    const n: i64 = if (is_u64) 0 else wit.int(x);
    const magnitude: u64 = if (is_u64) int.value(u64, x.?) else @abs(n);
    const count = (64 - @clz(magnitude | 1) + @as(usize, bits) - 1) / bits;
    const before = @as(usize, @intFromBool(n < 0)) + 2;
    const res = str.unfilled(Str, @intCast(before + count), before + count);
    const out = str.bytesOf(res);
    // The 0 comes over it in a text without a sign
    out[0] = '-';
    out[before - 2 ..][0..2].* = .{ '0', letter };
    var rest = magnitude;
    var i = before + count;
    while (i > before) {
        i -= 1;
        out[i] = "0123456789abcdef"[rest % (1 << bits)];
        rest >>= bits;
    }
    return res;
}

// Surrogates are not chars and have no UTF-8 encoding
fn chr(wit: *Integral, x: Word) callconv(.c) *Str {
    const message = "chr: argument is not a valid Unicode code point";
    var char: [4]u8 = undefined;
    const code_point = std.math.cast(u21, wit.int(x)) orelse common.raise(&c.B_ValueErrorG_methods, message);
    _ = std.unicode.utf8Encode(code_point, &char) catch common.raise(&c.B_ValueErrorG_methods, message);
    return str.charFrom(&char);
}

fn ord(s: *Str) callconv(.c) i64 {
    if (s.nchars != 1)
        common.raise(&c.B_ValueErrorG_methods, "ord: argument is not a single Unicode char");
    return str.decode(str.bytesOf(s), str.sizeOf(s));
}

// The witnesses ///////////////////////////////////////////////////////////////

// The class struct of Self, the witness struct name, which holds a witness of
// type W, with the methods Methods(Self) after those of every class
fn WitnessClass(comptime name: [:0]const u8, comptime Self: type, comptime W: type, comptime Methods: fn (type) type) type {
    return extern struct {
        class: Class,
        __init__: *const fn (*Self, *W) callconv(.c) void,
        __serialize__: *const fn (*Self, *State) callconv(.c) void,
        __deserialize__: *const fn (?*Self, *State) callconv(.c) *Self,
        method: Methods(Self),

        pub const c_name = "struct " ++ name ++ "G_class";
        pub const c_fields = .{ .class = "", .method = "" };

        const Own = @This();

        // The class struct at class, whose descriptor comes from Self
        fn init(comptime class: *const Own, methods: Methods(Self)) Own {
            const own = struct {
                fn __init__(self: *Self, w: *W) callconv(.c) void {
                    self.w = w;
                }

                fn __serialize__(self: *Self, state: *State) callconv(.c) void {
                    common.stepSerialize(self.w, state);
                }

                // A new witness is registered before its witness, which may
                // lead back to it, is restored
                fn __deserialize__(res: ?*Self, state: *State) callconv(.c) *Self {
                    const self = res orelse fresh(Self, class, state);
                    wbar.store(&self.w, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
                    return self;
                }
            };
            return .{
                .class = .{ .name = name, .descriptor = common.descriptor(Self) },
                .__init__ = own.__init__,
                .__serialize__ = own.__serialize__,
                .__deserialize__ = own.__deserialize__,
                .method = methods,
            };
        }
    };
}

// A new T of class for a deserialization, cleared and registered for its row,
// as $DNEW in common.h makes it
fn fresh(comptime T: type, class: *const anyopaque, state: *State) *T {
    const self = common.cleared(T, comptime common.kindOf(T), class);
    serialize.register(self, state);
    return self;
}

// The methods of Eq, which those of Ord and Hashable start with
fn EqMethods(comptime Self: type) type {
    return extern struct {
        __eq__: *const fn (*Self, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Self, Word, Word) callconv(.c) bool,
    };
}

fn OrdMethods(comptime Self: type) type {
    return extern struct {
        eq: EqMethods(Self),
        __lt__: *const fn (*Self, Word, Word) callconv(.c) bool,
        __le__: *const fn (*Self, Word, Word) callconv(.c) bool,
        __gt__: *const fn (*Self, Word, Word) callconv(.c) bool,
        __ge__: *const fn (*Self, Word, Word) callconv(.c) bool,

        pub const c_fields = .{ .eq = "" };
    };
}

fn HashableMethods(comptime Self: type) type {
    return extern struct {
        eq: EqMethods(Self),
        hash: *const fn (*Self, Word, *Hasher) callconv(.c) ?*NoneType,

        pub const c_fields = .{ .eq = "" };
    };
}

fn ShowMethods(comptime Self: type) type {
    return extern struct {
        __str__: *const fn (*Self, Word) callconv(.c) *Str,
        __repr__: *const fn (*Self, Word) callconv(.c) *Str,
    };
}

fn BoolMethods(comptime Self: type) type {
    return extern struct {
        __bool__: *const fn (*Self, Word) callconv(.c) bool,
    };
}

// Optional values: a witness of the present value, which None, a null,
// never reaches

pub const EqOpt = extern struct {
    class: *const Methods = &methods,
    w: *Eq,

    pub const c_name = "struct $EqOpt";
    pub const c_fields = .{ .w = "W_Eq$A" };

    const Methods = WitnessClass("$EqOpt", EqOpt, Eq, EqMethods);

    var methods: Methods = .init(&methods, .{ .__eq__ = __eq__, .__ne__ = __ne__ });

    fn new(w: *Eq) callconv(.c) *EqOpt {
        return common.new(EqOpt{ .w = w });
    }

    fn __eq__(self: *EqOpt, a: Word, b: Word) callconv(.c) bool {
        if (a != null and b != null) return self.w.eq(a, b);
        return a == null and b == null;
    }

    fn __ne__(self: *EqOpt, a: Word, b: Word) callconv(.c) bool {
        if (a != null and b != null) return self.w.ne(a, b);
        return !(a == null and b == null);
    }
};

pub const ShowOpt = extern struct {
    class: *const Methods = &methods,
    w: *Show,

    pub const c_name = "struct $ShowOpt";
    pub const c_fields = .{ .w = "W_Show" };

    const Methods = WitnessClass("$ShowOpt", ShowOpt, Show, ShowMethods);

    var methods: Methods = .init(&methods, .{ .__str__ = __str__, .__repr__ = __repr__ });

    fn new(w: *Show) callconv(.c) *ShowOpt {
        return common.new(ShowOpt{ .w = w });
    }

    fn __str__(self: *ShowOpt, value: Word) callconv(.c) *Str {
        return if (value != null) self.w.str(value) else none.str;
    }

    fn __repr__(self: *ShowOpt, value: Word) callconv(.c) *Str {
        return if (value != null) self.w.repr(value) else none.str;
    }
};

pub const BoolOpt = extern struct {
    class: *const Methods = &methods,
    w: *Bool,

    pub const c_name = "struct $BoolOpt";
    pub const c_fields = .{ .w = "W_Bool" };

    const Methods = WitnessClass("$BoolOpt", BoolOpt, Bool, BoolMethods);

    var methods: Methods = .init(&methods, .{ .__bool__ = __bool__ });

    fn new(w: *Bool) callconv(.c) *BoolOpt {
        return common.new(BoolOpt{ .w = w });
    }

    fn __bool__(self: *BoolOpt, value: Word) callconv(.c) bool {
        return value != null and self.w.isTrue(value);
    }
};

// Tuples: a tuple of witnesses, one for each component, in component order.
// Two tuples that one witness compares are of one type, so of one size.

fn components(x: Word) [*]Word {
    return @as(*Tuple, @ptrCast(@alignCast(x.?))).components();
}

// The witnesses of EqTuple, OrdTuple and HashableTuple share it: __eq__ is
// at the same place in the class structs of Eq, Ord and Hashable
fn tupleEq(wits: *Tuple, a: Word, b: Word) bool {
    if (a == b) return true;
    const ws = wits.components();
    for (0..@intCast(wits.size)) |i| {
        const w: *Eq = @ptrCast(@alignCast(ws[i]));
        if (!w.eq(components(a)[i], components(b)[i])) return false;
    }
    return true;
}

// The first component that differs decides, and tuples with all components
// equal are only less or equal
fn tupleLess(wits: *Tuple, a: Word, b: Word, strict: bool) bool {
    const ws = wits.components();
    for (0..@intCast(wits.size)) |i| {
        const w: *Ord = @ptrCast(@alignCast(ws[i]));
        const x = components(a)[i];
        const y = components(b)[i];
        if (w.lt(x, y)) return true;
        if (w.class.method.__ne__(w, x, y)) return false;
    }
    return !strict;
}

// The __eq__ and __ne__ of a tuple witness T
fn TupleEq(comptime T: type) type {
    return struct {
        fn __eq__(self: *T, a: Word, b: Word) callconv(.c) bool {
            return tupleEq(self.w, a, b);
        }

        fn __ne__(self: *T, a: Word, b: Word) callconv(.c) bool {
            return !tupleEq(self.w, a, b);
        }

        const methods: EqMethods(T) = .{ .__eq__ = __eq__, .__ne__ = __ne__ };
    };
}

pub const EqTuple = extern struct {
    class: *const Methods = &methods,
    w: *Tuple,

    pub const c_name = "struct $EqTuple";
    pub const c_fields = .{ .w = "W_Eq" };

    const Methods = WitnessClass("$EqTuple", EqTuple, Tuple, EqMethods);

    var methods: Methods = .init(&methods, TupleEq(EqTuple).methods);

    fn new(w: *Tuple) callconv(.c) *EqTuple {
        return common.new(EqTuple{ .w = w });
    }
};

pub const OrdTuple = extern struct {
    class: *const Methods = &methods,
    w: *Tuple,

    pub const c_name = "struct $OrdTuple";
    pub const c_fields = .{ .w = "W_Ord" };

    const Methods = WitnessClass("$OrdTuple", OrdTuple, Tuple, OrdMethods);

    var methods: Methods = .init(&methods, .{
        .eq = TupleEq(OrdTuple).methods,
        .__lt__ = __lt__,
        .__le__ = __le__,
        .__gt__ = __gt__,
        .__ge__ = __ge__,
    });

    fn new(w: *Tuple) callconv(.c) *OrdTuple {
        return common.new(OrdTuple{ .w = w });
    }

    fn __lt__(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
        return tupleLess(self.w, a, b, true);
    }

    fn __le__(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
        return tupleLess(self.w, a, b, false);
    }

    fn __gt__(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
        return tupleLess(self.w, b, a, true);
    }

    fn __ge__(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
        return tupleLess(self.w, b, a, false);
    }
};

pub const HashableTuple = extern struct {
    class: *const Methods = &methods,
    w: *Tuple,

    pub const c_name = "struct $HashableTuple";
    pub const c_fields = .{ .w = "W_Hashable" };

    const Methods = WitnessClass("$HashableTuple", HashableTuple, Tuple, HashableMethods);

    var methods: Methods = .init(&methods, .{ .eq = TupleEq(HashableTuple).methods, .hash = hash });

    fn new(w: *Tuple) callconv(.c) *HashableTuple {
        return common.new(HashableTuple{ .w = w });
    }

    // Each component is followed by the number of bytes that it gave the hash,
    // so that the bounds of the components cannot shift: without it, ("ab", "c")
    // and ("a", "bc") would hash equal
    fn hash(self: *HashableTuple, a: Word, h: *Hasher) callconv(.c) ?*NoneType {
        const ws = self.w.components();
        for (0..@intCast(self.w.size)) |i| {
            const w: *Hashable = @ptrCast(@alignCast(ws[i]));
            const before = h.wyhash.total_len;
            w.hash(components(a)[i], h);
            const n: u64 = h.wyhash.total_len - before;
            h.wyhash.update(std.mem.asBytes(&n));
        }
        return null;
    }
};

pub const ShowTuple = extern struct {
    class: *const Methods = &methods,
    w: *Tuple,

    pub const c_name = "struct $ShowTuple";
    pub const c_fields = .{ .w = "W_Show" };

    const Methods = WitnessClass("$ShowTuple", ShowTuple, Tuple, ShowMethods);

    var methods: Methods = .init(&methods, .{ .__str__ = __str__, .__repr__ = __str__ });

    fn new(w: *Tuple) callconv(.c) *ShowTuple {
        return common.new(ShowTuple{ .w = w });
    }

    fn __str__(self: *ShowTuple, value: Word) callconv(.c) *Str {
        return Tuple.text(@ptrCast(@alignCast(value)), self.w);
    }

    // The witness of an open tuple from those of its known start and its tail,
    // both ShowTuple witnesses that the compiler made, whose component
    // witnesses keep any generic Show
    fn join(start: *Show, tail: *Show) callconv(.c) *Show {
        const a = @as(*ShowTuple, @ptrCast(start)).w;
        const b = @as(*ShowTuple, @ptrCast(tail)).w;
        if (a.size == 0) return tail;
        if (b.size == 0) return start;
        const na: usize = @intCast(a.size);
        const nb: usize = @intCast(b.size);
        // A new tuple, as $NEWTUPLE in tuple.h makes one, which needs no write
        // barrier while no other object holds it
        const bytes = @sizeOf(Tuple) + (na + nb) * @sizeOf(Word);
        const ws: *Tuple = @ptrCast(@alignCast(common.make(.normal, &common.c.B_tupleG_methods, bytes)));
        ws.size = @intCast(na + nb);
        @memcpy(ws.components()[0..na], a.components()[0..na]);
        @memcpy(ws.components()[na..][0..nb], b.components()[0..nb]);
        return @ptrCast(new(ws));
    }
};

// The witnesses without state: one object of each, which a deserialization
// gives back, registered for its row so that later references to it in the
// same graph keep sharing it

fn noSerialize(_: *anyopaque, _: *State) callconv(.c) void {}

// The __deserialize__ of the witness object of type T
fn Stateless(comptime T: type, comptime object: *const T) type {
    return struct {
        fn __deserialize__(res: ?*T, state: *State) callconv(.c) *T {
            if (res) |self| return self;
            const self: *T = @constCast(object);
            serialize.register(self, state);
            return self;
        }
    };
}

pub const BoolTuple = extern struct {
    class: *const Methods = &methods,

    pub const c_name = "struct $BoolTuple";

    const Methods = extern struct {
        class: Class,
        __init__: *const fn (*BoolTuple) callconv(.c) void,
        __serialize__: *const fn (*BoolTuple, *State) callconv(.c) void,
        __deserialize__: *const fn (?*BoolTuple, *State) callconv(.c) *BoolTuple,
        __bool__: *const fn (*BoolTuple, Word) callconv(.c) bool,

        pub const c_name = "struct $BoolTupleG_class";
        pub const c_fields = .{ .class = "" };
    };

    var methods: Methods = .{
        .class = .{ .name = "$BoolTuple", .descriptor = common.descriptor(BoolTuple) },
        .__init__ = __init__,
        .__serialize__ = @ptrCast(&noSerialize),
        .__deserialize__ = Stateless(BoolTuple, &object).__deserialize__,
        .__bool__ = __bool__,
    };

    const object: BoolTuple = .{};

    fn new() callconv(.c) *BoolTuple {
        return @constCast(&object);
    }

    fn __init__(_: *BoolTuple) callconv(.c) void {}

    fn __bool__(_: *BoolTuple, value: Word) callconv(.c) bool {
        return @as(*Tuple, @ptrCast(@alignCast(value))).bool();
    }
};

// The witnesses of None, the only value of its type, of the classes of the
// protocols Eq, Show and Bool themselves

// The class struct of Self, the witness of None that is a struct name, a
// protocol, with the methods Methods(Self) after those of every class
fn NoneClass(comptime name: []const u8, comptime Self: type, comptime Methods: fn (type) type) type {
    return extern struct {
        class: Class,
        __init__: *const fn (*Self) callconv(.c) ?*NoneType,
        __serialize__: *const fn (*Self, *State) callconv(.c) void,
        __deserialize__: *const fn (?*Self, *State) callconv(.c) *Self,
        method: Methods(Self),

        pub const c_name = "struct " ++ name ++ "G_class";
        pub const c_fields = .{ .class = "", .method = "" };

        // The class struct class_name of the witness object
        fn init(comptime class_name: [:0]const u8, comptime object: *const Self, methods: Methods(Self)) @This() {
            const own = struct {
                fn __init__(_: *Self) callconv(.c) ?*NoneType {
                    return null;
                }
            };
            return .{
                .class = .{ .name = class_name, .descriptor = common.descriptor(Self) },
                .__init__ = own.__init__,
                .__serialize__ = @ptrCast(&noSerialize),
                .__deserialize__ = Stateless(Self, object).__deserialize__,
                .method = methods,
            };
        }
    };
}

pub const EqNone = extern struct {
    class: *const Methods = &methods,

    pub const c_name = "struct B_Eq";

    const Methods = NoneClass("B_Eq", EqNone, EqMethods);

    var methods: Methods = .init("$wEqNone", &object, .{ .__eq__ = __eq__, .__ne__ = __ne__ });

    const object: EqNone = .{};
    const ref: *const EqNone = &object;

    fn __eq__(_: *EqNone, _: Word, _: Word) callconv(.c) bool {
        return true;
    }

    fn __ne__(_: *EqNone, _: Word, _: Word) callconv(.c) bool {
        return false;
    }
};

pub const ShowNone = extern struct {
    class: *const Methods = &methods,

    pub const c_name = "struct B_Show";

    const Methods = NoneClass("B_Show", ShowNone, ShowMethods);

    var methods: Methods = .init("$wShowNone", &object, .{ .__str__ = __str__, .__repr__ = __str__ });

    const object: ShowNone = .{};
    const ref: *const ShowNone = &object;

    fn __str__(_: *ShowNone, _: Word) callconv(.c) *Str {
        return none.str;
    }
};

pub const BoolNone = extern struct {
    class: *const Methods = &methods,

    pub const c_name = "struct B_Bool";

    const Methods = NoneClass("B_Bool", BoolNone, BoolMethods);

    var methods: Methods = .init("$wBoolNone", &object, .{ .__bool__ = __bool__ });

    const object: BoolNone = .{};
    const ref: *const BoolNone = &object;

    fn __bool__(_: *BoolNone, _: Word) callconv(.c) bool {
        return false;
    }
};

// The witness of is and is not for actors
pub const IdentityActor = extern struct {
    class: *const Methods = &methods,

    pub const c_name = "struct $IdentityActor";

    const Methods = extern struct {
        class: Class,
        __init__: *const fn (*IdentityActor) callconv(.c) void,
        __serialize__: *const fn (*IdentityActor, *State) callconv(.c) void,
        __deserialize__: *const fn (?*IdentityActor, *State) callconv(.c) *IdentityActor,
        __is__: *const fn (*IdentityActor, Word, Word) callconv(.c) bool,
        __isnot__: *const fn (*IdentityActor, Word, Word) callconv(.c) bool,

        pub const c_name = "struct $IdentityActorG_class";
        pub const c_fields = .{ .class = "" };
    };

    var methods: Methods = .{
        .class = .{ .name = "$IdentityActor", .descriptor = common.descriptor(IdentityActor) },
        .__init__ = __init__,
        .__serialize__ = @ptrCast(&noSerialize),
        .__deserialize__ = __deserialize__,
        .__is__ = __is__,
        .__isnot__ = __isnot__,
    };

    fn new() callconv(.c) *IdentityActor {
        return common.new(IdentityActor{});
    }

    fn __init__(_: *IdentityActor) callconv(.c) void {}

    fn __deserialize__(res: ?*IdentityActor, state: *State) callconv(.c) *IdentityActor {
        return res orelse fresh(IdentityActor, &methods, state);
    }

    fn __is__(_: *IdentityActor, a: Word, b: Word) callconv(.c) bool {
        return a == b;
    }

    fn __isnot__(_: *IdentityActor, a: Word, b: Word) callconv(.c) bool {
        return a != b;
    }
};

// $ASSERT /////////////////////////////////////////////////////////////////////

// The start of the class struct of AssertionError in the generated
// __builtin__.h
const AssertionErrorClass = extern struct {
    class: Class,
    __init__: *const fn (*Exception, *Str) callconv(.c) ?*NoneType,

    pub const c_start = "struct B_AssertionErrorG_class";
    pub const c_fields = .{ .class = "" };
};

// Raises a new AssertionError with message, made as RAISE in common.h makes
// it. The witness is static and the exception new, so the store needs no
// write barrier (rts/wbar.h).
fn raiseAssertionError(message: *Str) noreturn {
    @branchHint(.cold);
    const class = &c.B_AssertionErrorG_methods;
    const e: *Exception = @ptrCast(@alignCast(common.make(comptime common.kindOf(Exception), class, @sizeOf(Exception))));
    _ = class.__init__(e, message);
    @atomicStore(?*const anyopaque, &e.exception_show, &common.c.B_ShowD_BaseExceptionG_instance, .seq_cst);
    common.c.@"$RAISE"(e);
}

// Without a message, the one AssertionError with an empty message
fn assert(ok: bool, message: ?*Str) callconv(.c) Word {
    if (!ok) {
        if (message) |m| raiseAssertionError(m);
        common.raise(&c.B_AssertionErrorG_methods.class, "");
    }
    return null;
}

// What this file exports
pub const c_exports = .{
    .{ "B_print", &print },
    .{ "B_sorted", &sorted },
    .{ "B_type", &@"type" },
    .{ "B_actorid", &actorid },
    .{ "B_ascii", &ascii },
    .{ "B_bin", &bin },
    .{ "B_hex", &hex },
    .{ "B_chr", &chr },
    .{ "B_ord", &ord },
    .{ "$EqOptG_methods", &EqOpt.methods },
    .{ "$EqOptG_new", &EqOpt.new },
    .{ "$EqTupleG_methods", &EqTuple.methods },
    .{ "$EqTupleG_new", &EqTuple.new },
    .{ "$OrdTupleG_methods", &OrdTuple.methods },
    .{ "$OrdTupleG_new", &OrdTuple.new },
    .{ "$HashableTupleG_methods", &HashableTuple.methods },
    .{ "$HashableTupleG_new", &HashableTuple.new },
    .{ "$ShowOptG_methods", &ShowOpt.methods },
    .{ "$ShowOptG_new", &ShowOpt.new },
    .{ "$BoolOptG_methods", &BoolOpt.methods },
    .{ "$BoolOptG_new", &BoolOpt.new },
    .{ "$ShowTupleG_methods", &ShowTuple.methods },
    .{ "$ShowTupleG_new", &ShowTuple.new },
    .{ "$ShowTupleJoin", &ShowTuple.join },
    .{ "$BoolTupleG_methods", &BoolTuple.methods },
    .{ "$BoolTupleG_new", &BoolTuple.new },
    .{ "$wEqNoneG_class", &EqNone.methods },
    .{ "$wEqNone", &EqNone.ref },
    .{ "$wShowNoneG_class", &ShowNone.methods },
    .{ "$wShowNone", &ShowNone.ref },
    .{ "$wBoolNoneG_class", &BoolNone.methods },
    .{ "$wBoolNone", &BoolNone.ref },
    .{ "$IdentityActorG_methods", &IdentityActor.methods },
    .{ "$IdentityActorG_new", &IdentityActor.new },
    .{ "$ASSERT", &assert },
};

comptime {
    common.exportAll(@This());
}
