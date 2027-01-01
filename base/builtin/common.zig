// What the builtins written in Zig share: the structs of the C runtime that
// they read, the functions that they call, and the allocation of objects.
// ../c_checks.zig checks what this file shares with C against the C headers:
// the layouts of the mirrors, tagged with c_name or c_start, the types of
// what C defines, in the namespace c, and the values in c_values.
//
// The code that builds a value, from alloc to keep, runs at run time and at
// compile time. At run time its memory comes from the runtime's allocator. At
// compile time it becomes constants of the program.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const std = @import("std");

// $WORD in common.h: any Acton value, or null for None
pub const Word = ?*anyopaque;

// struct $SuperG_class in class_hierarchy.h, which every class struct starts
// with
pub const Class = extern struct {
    name: ?[*:0]const u8,
    // of the pointers in the objects of the class, for the collector
    descriptor: usize = 0,
    class_id: c_int = unassigned,
    superclass: ?*const Class = null,

    // UNASSIGNED in registration.h
    pub const unassigned = -1;

    pub const c_name = "struct $SuperG_class";
    pub const c_fields = .{ .name = "$name", .descriptor = "$GCdescr", .class_id = "$class_id", .superclass = "$superclass" };
};

// $ISINSTANCE0 in common.h: whether x is an instance of class or a subclass.
// None, which is NULL, is an instance of no class.
pub fn isInstance(x: Word, class: *const Class) bool {
    var k: ?*const Class = if (x) |v| @as(*const *Class, @ptrCast(@alignCast(v))).* else null;
    while (k) |cl| : (k = cl.superclass) if (cl == class) return true;
    return false;
}

// The values of C constants
pub const c_values = .{
    .{ "UNASSIGNED", Class.unassigned },
    .{ "GC_DS_BITMAP", no_pointers },
    .{ "GC_I_PTRFREE", @intFromEnum(Kind.pointer_free) },
    .{ "GC_I_NORMAL", @intFromEnum(Kind.normal) },
    .{ "ACTON_GC_CLASS_KIND", @intFromEnum(Kind.class) },
    .{ "ACTON_GC_COUNT_KINDS", count_kinds },
    .{ "B_ValueErrorG_GCKIND", @intFromEnum(kindOf(Exception)) },
    .{ "B_RuntimeErrorG_GCKIND", @intFromEnum(kindOf(Exception)) },
    .{ "B_OSErrorG_GCKIND", @intFromEnum(kindOf(Exception)) },
};

// What this file uses of C
pub const c = struct {
    pub extern var B_tupleG_methods: Class;
    pub extern var B_IteratorG_methods: Class;
    pub extern var B_ExceptionG_methods: Class;
    pub extern var B_arrayG_methods: Class;
    pub extern var B_bigintG_methods: Class;
    pub extern var B_boolG_methods: Class;
    pub extern var B_floatG_methods: Class;
    pub extern var B_idictG_methods: Class;
    pub extern var B_ilistG_methods: Class;
    pub extern var B_isetG_methods: Class;
    pub extern var B_setG_methods: Class;
    pub extern var B_strG_methods: Class;
    pub extern var B_valueG_methods: Class;
    pub extern var B_AssertionErrorG_methods: ErrorClass("B_AssertionError");
    pub extern var B_MemoryErrorG_methods: ErrorClass("B_MemoryError");
    pub extern var B_NotImplementedErrorG_methods: ErrorClass("B_NotImplementedError");
    pub extern var B_OSErrorG_methods: ErrorClass("B_OSError");
    pub extern var B_RuntimeErrorG_methods: ErrorClass("B_RuntimeError");
    pub extern var B_ValueErrorG_methods: ErrorClass("B_ValueError");
    pub extern var B_ZeroDivisionErrorG_methods: ErrorClass("B_ZeroDivisionError");
    pub extern var B_ShowD_BaseExceptionG_instance: Show;
    pub extern fn @"$RAISE"(e: *Exception) noreturn;
    pub extern fn @"$sync_try"(body: *const fn (Word) callconv(.c) c_int, ctx: Word, tag: *c_int) ?*Exception;
    pub extern fn @"$DROP"() void;
    pub extern fn B_IndexError_raise(index: i64, message: ?*Str) noreturn;
    pub extern fn B_KeyError_raise(show_key: *Show, key: Word, message: ?*Str) noreturn;
    pub extern var acton__allocator: Allocator;
    pub extern fn acton_realloc_atomic(ptr: ?*anyopaque, size: usize) ?*anyopaque;
    pub extern fn acton_malloc_class(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count1(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count2(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count3(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count4(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count5(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count6(size: usize) ?*anyopaque;
    pub extern fn acton_malloc_count7(size: usize) ?*anyopaque;
    pub extern fn @"$step_serialize"(x: Word, state: *State) void;
    pub extern fn @"$step_deserialize"(state: *State) Word;
    pub extern fn actBytesUnfilled(len: i64) *Bytes;
    pub extern fn actStrFlatten(s: *Str) *Str;
    pub extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
    pub extern fn str_printed(s: *Str, n: c_int) *Str;
    pub extern fn actBytesFlatten(b: *Bytes) *Bytes;
    pub extern fn actBytesChunks(it: *Chunks, b: *Bytes) void;
    pub extern fn actChunkNext(it: *Chunks, p: *[*]const u8, n: *i64) bool;
};

// A C type that Zig code only passes pointers to
pub fn Opaque(comptime name: []const u8) type {
    return opaque {
        pub const c_name = name;
    };
}

// The builtin types, each defined in its own file
pub const Str = @import("str.zig").Str;
pub const Bytes = @import("str.zig").Bytes;
pub const Bytearray = @import("str.zig").Bytearray;
pub const Int = @import("int.zig").Int;
pub const Tuple = @import("tuple.zig").Tuple;
pub const List = @import("list.zig").List;
pub const Hasher = @import("hasher.zig").Hasher;

// The cursor over the leaves of a str or a bytes
pub const Chunks = @import("str.zig").Chunks;

// The bytes of s, read from a flat copy, as actStrFlat in str.h makes it,
// when s is a node
pub fn strData(s: *Str) []const u8 {
    const flat = if (s.bytes != null) s else c.actStrFlatten(s);
    return flat.bytes.?[0..@intCast(flat.nbytes)];
}

// The str that std.fmt prints args to by format: {s} for a C string or bytes,
// {f} for a str
pub fn strPrint(comptime format: []const u8, args: anytype) *Str {
    const n = std.fmt.count(format, args);
    const res = c.actStrUnfilled(0, @intCast(n));
    _ = std.fmt.bufPrint(@constCast(res.bytes.?)[0..n], format, args) catch unreachable;
    return c.str_printed(res, @intCast(n));
}

// The bytes of b, read from a flat copy, as actBytesFlat in str.h makes it,
// when b is a node
pub fn bytesData(b: *Bytes) []const u8 {
    const flat = if (b.bytes != null) b else c.actBytesFlatten(b);
    return flat.bytes.?[0..@intCast(flat.nbytes)];
}

// A new bytes value of n bytes, which the caller fills through bytesBuffer
// before anything else reads it. Its data is aligned as the collector aligns
// an object, also when it is empty.
pub fn newBytes(n: usize) *Bytes {
    return c.actBytesUnfilled(@intCast(n));
}

// The data of a new bytes value from newBytes, to fill
pub fn bytesBuffer(b: *Bytes) []u8 {
    return @constCast(b.bytes.?[0..@intCast(b.nbytes)]);
}

// Calls f(context, chunk) for each leaf of b, in order
pub fn eachChunk(b: *Bytes, context: anytype, comptime f: fn (@TypeOf(context), []const u8) void) void {
    var it: Chunks = undefined;
    c.actBytesChunks(&it, b);
    var p: [*]const u8 = undefined;
    var n: i64 = 0;
    while (c.actChunkNext(&it, &p, &n)) f(context, p[0..@intCast(n)]);
}

// The start of the method table of a protocol, C struct name
fn Methods(comptime name: []const u8, comptime methods: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const anyopaque,
        __serialize__: ?*const anyopaque,
        __deserialize__: ?*const anyopaque,
        method: methods,

        pub const c_start = name;
        pub const c_fields = .{ .class = "", .method = "" };
    };
}

pub const Eq = extern struct {
    class: *const Methods("struct B_EqG_class", extern struct {
        __eq__: *const fn (*Eq, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Eq, Word, Word) callconv(.c) bool,
    }),

    pub const c_name = "struct B_Eq";

    pub inline fn eq(w: *Eq, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }

    pub inline fn ne(w: *Eq, a: Word, b: Word) bool {
        return w.class.method.__ne__(w, a, b);
    }
};

pub const Ord = extern struct {
    class: *const Methods("struct B_OrdG_class", extern struct {
        __eq__: *const fn (*Ord, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Ord, Word, Word) callconv(.c) bool,
        __lt__: *const fn (*Ord, Word, Word) callconv(.c) bool,
    }),

    pub const c_name = "struct B_Ord";

    pub inline fn eq(w: *Ord, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }

    pub inline fn lt(w: *Ord, a: Word, b: Word) bool {
        return w.class.method.__lt__(w, a, b);
    }
};

pub const Hashable = extern struct {
    class: *const Methods("struct B_HashableG_class", extern struct {
        __eq__: *const fn (*Hashable, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Hashable, Word, Word) callconv(.c) bool,
        hash: *const fn (*Hashable, Word, *Hasher) callconv(.c) ?*Opaque("struct B_NoneType"),
    }),

    pub const c_name = "struct B_Hashable";

    pub inline fn eq(w: *Hashable, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }

    pub inline fn hash(w: *Hashable, x: Word, h: *Hasher) void {
        _ = w.class.method.hash(w, x, h);
    }
};

pub const Show = extern struct {
    class: *const Methods("struct B_ShowG_class", extern struct {
        __str__: *const fn (*Show, Word) callconv(.c) *Str,
        __repr__: *const fn (*Show, Word) callconv(.c) *Str,
    }),

    pub const c_name = "struct B_Show";

    pub inline fn str(w: *Show, x: Word) *Str {
        return w.class.method.__str__(w, x);
    }

    pub inline fn repr(w: *Show, x: Word) *Str {
        return w.class.method.__repr__(w, x);
    }
};

pub const Iterator = extern struct {
    class: *const Methods("struct B_IteratorG_class", extern struct {
        __next__: *const fn (*Iterator, *Word) callconv(.c) bool,
    }),

    pub const c_name = "struct B_Iterator";

    pub inline fn next(it: *Iterator) ?Word {
        var out: Word = undefined;
        return if (it.class.method.__next__(it, &out)) out else null;
    }
};

// The class struct of an iterator It over an Src. __init__ is null for one
// that generated code does not name.
pub fn IteratorClass(comptime It: type, comptime Src: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const fn (*It, *Src) callconv(.c) void = null,
        __serialize__: *const fn (*It, *State) callconv(.c) void,
        __deserialize__: *const fn (?*It, *State) callconv(.c) *It,
        __next__: *const fn (*It, *Word) callconv(.c) bool,

        // The class struct of every iterator starts as that of Iterator
        pub const c_start = "struct B_IteratorG_class";
        pub const c_fields = .{ .class = "" };
    };
}

pub const Iterable = extern struct {
    class: *const Methods("struct B_IterableG_class", extern struct {
        __iter__: *const fn (*Iterable, Word) callconv(.c) *Iterator,
    }),

    pub const c_name = "struct B_Iterable";

    pub inline fn iter(w: *Iterable, x: Word) *Iterator {
        return w.class.method.__iter__(w, x);
    }
};

pub const Bool = extern struct {
    class: *const Methods("struct B_BoolG_class", extern struct {
        __bool__: *const fn (*Bool, Word) callconv(.c) bool,
    }),

    pub const c_name = "struct B_Bool";

    pub inline fn isTrue(w: *Bool, x: Word) bool {
        return w.class.method.__bool__(w, x);
    }
};

// The methods that the table of Number holds, and those of Real and Integral,
// which extend it, start with
fn NumberMethods(comptime W: type) type {
    return extern struct {
        __add__: ?*const anyopaque,
        __iadd__: ?*const anyopaque,
        __zero__: ?*const anyopaque,
        __mul__: ?*const anyopaque,
        __imul__: ?*const anyopaque,
        // The atom is a B_atom
        __fromatom__: *const fn (*W, Word) callconv(.c) Word,
        // The result is a B_complex
        __complx__: *const fn (*W, Word) callconv(.c) Word,
        __pow__: ?*const anyopaque,
        __ipow__: ?*const anyopaque,
        __neg__: ?*const anyopaque,
        __pos__: ?*const anyopaque,
        real: ?*const anyopaque,
        imag: ?*const anyopaque,
        __abs__: ?*const anyopaque,
        conjugate: ?*const anyopaque,
    };
}

// The methods that the tables of Real and Integral start with
fn RealMethods(comptime W: type) type {
    return extern struct {
        number: NumberMethods(W),
        __float__: *const fn (*W, Word) callconv(.c) f64,
        __trunc__: ?*const anyopaque,
        __floor__: ?*const anyopaque,
        __ceil__: ?*const anyopaque,
        __round__: ?*const anyopaque,

        pub const c_fields = .{ .number = "" };
    };
}

// The methods that the table of Integral starts with
fn IntegralMethods(comptime W: type) type {
    return extern struct {
        real: RealMethods(W),
        numerator: ?*const anyopaque,
        denominator: ?*const anyopaque,
        __int__: *const fn (*W, Word) callconv(.c) i64,

        pub const c_fields = .{ .real = "" };
    };
}

// The struct of a witness starts with its class, and witnesses of the
// protocols that it extends follow
pub const Number = extern struct {
    class: *const Methods("struct B_NumberG_class", NumberMethods(Number)),

    pub const c_start = "struct B_Number";

    pub inline fn complex(w: *Number, x: Word) Word {
        return w.class.method.__complx__(w, x);
    }
};

pub const Real = extern struct {
    class: *const Methods("struct B_RealG_class", RealMethods(Real)),

    pub const c_start = "struct B_Real";

    pub inline fn fromatom(w: *Real, a: Word) Word {
        return w.class.method.number.__fromatom__(w, a);
    }

    pub inline fn float(w: *Real, x: Word) f64 {
        return w.class.method.__float__(w, x);
    }
};

pub const Integral = extern struct {
    class: *const Methods("struct B_IntegralG_class", IntegralMethods(Integral)),

    pub const c_start = "struct B_Integral";

    pub inline fn fromatom(w: *Integral, a: Word) Word {
        return w.class.method.real.number.__fromatom__(w, a);
    }

    pub inline fn float(w: *Integral, x: Word) f64 {
        return w.class.method.real.__float__(w, x);
    }

    pub inline fn int(w: *Integral, x: Word) i64 {
        return w.class.method.__int__(w, x);
    }
};

// Exceptions //////////////////////////////////////////////////////////////////

// The fields that the struct of every actor starts with in a generated header
pub const ActorFields = extern struct {
    class: *Class,
    next: ?*anyopaque,
    msg: ?*anyopaque,
    msg_tail: ?*anyopaque,
    // $Lock
    msg_lock: u8,
    affinity: i64,
    outgoing: ?*anyopaque,
    newborns: ?*anyopaque,
    waitsfor: ?*anyopaque,
    consume_hd: i64,
    catcher: ?*anyopaque,
    globkey: i64,

    pub const c_fields = .{
        .next = "$next",
        .msg = "$msg",
        .msg_tail = "$msg_tail",
        .msg_lock = "$msg_lock",
        .affinity = "$affinity",
        .outgoing = "$outgoing",
        .newborns = "$newborns",
        .waitsfor = "$waitsfor",
        .consume_hd = "$consume_hd",
        .catcher = "$catcher",
        .globkey = "$globkey",
    };
};

// struct B_Actor in rts/rts.h, which has other names for some of the fields
pub const Actor = extern struct {
    fields: ActorFields,

    pub const c_type = "struct B_Actor";
};

// struct B_Msg in rts/rts.h
pub const Msg = extern struct {
    class: *Class,
    next: ?*Msg,
    to: ?*anyopaque,
    cont: ?*anyopaque,
    waiting: ?*anyopaque,
    value: ?*anyopaque,
    // time_t
    baseline: i64,
    // $Lock
    wait_lock: u8,
    ready_us: u32,
    globkey: i64,

    pub const c_name = "struct B_Msg";
    pub const c_fields = .{
        .next = "$next",
        .to = "$to",
        .cont = "$cont",
        .waiting = "$waiting",
        .baseline = "$baseline",
        .wait_lock = "$wait_lock",
        .ready_us = "$ready_us",
        .globkey = "$globkey",
    };
};

// The start of an exception object, all of one without fields of its own. A
// static one is a var: a raise statement calls $exceptionShow in
// exceptions.zig, whose compare-exchange on exception_show faults on
// read-only memory even when the compare fails.
pub const Exception = extern struct {
    class: *Class,
    error_message: *const Str,
    // _Atomic(B_value) in C
    exception_show: ?*const anyopaque,

    pub const c_name = .{ "struct B_BaseException", "struct B_ValueError", "struct B_ZeroDivisionError", "struct B_RuntimeError", "struct B_OSError", "struct B_MemoryError" };
    pub const c_fields = .{ .exception_show = "_exception_show" };
};

// A str of the ASCII chars of s
pub fn staticStr(comptime s: []const u8) Str {
    comptime for (s) |ch| if (ch >= 0x80) @compileError("not ASCII: " ++ s);
    return .{ .class = &c.B_strG_methods, .nbytes = s.len, .nchars = s.len, .bytes = s.ptr };
}

// The builtin exceptions that Zig code raises, as in
// ValueError.raise("n must not be negative, got {d}", .{n})
pub const AssertionError = Raised(&c.B_AssertionErrorG_methods);
pub const MemoryError = Raised(&c.B_MemoryErrorG_methods);
pub const NotImplementedError = Raised(&c.B_NotImplementedErrorG_methods);
pub const OSError = Raised(&c.B_OSErrorG_methods);
pub const RuntimeError = Raised(&c.B_RuntimeErrorG_methods);
pub const ValueError = Raised(&c.B_ValueErrorG_methods);
pub const ZeroDivisionError = Raised(&c.B_ZeroDivisionErrorG_methods);

// The raises of class, an ErrorClass
fn Raised(comptime class: anytype) type {
    return struct {
        // Raises the exception with the message that std.fmt prints args to by
        // format. Without args it is one object for every raise.
        pub fn raise(comptime format: []const u8, args: anytype) noreturn {
            @branchHint(.cold);
            if (args.len > 0) {
                raiseStr(strPrint(format, args));
            } else {
                const static = struct {
                    var exception = object(std.fmt.comptimePrint(format, .{}));
                };
                c.@"$RAISE"(&static.exception);
            }
        }

        // Raises a new exception with message, made as RAISE in common.h makes
        // it
        pub fn raiseStr(message: *Str) noreturn {
            @branchHint(.cold);
            const e: *Exception = @ptrCast(@alignCast(make(comptime kindOf(Exception), class, @sizeOf(Exception))));
            _ = class.__init__(e, message);
            // No write barrier: e is new and the witness is static (rts/wbar.h)
            @atomicStore(?*const anyopaque, &e.exception_show, &c.B_ShowD_BaseExceptionG_instance, .seq_cst);
            c.@"$RAISE"(e);
        }

        // An exception for a static variable, with an ASCII message, as
        // STATIC_EXCEPTION in exceptions.h makes it
        pub fn object(comptime message: []const u8) Exception {
            const static = struct {
                const str = staticStr(message);
            };
            return .{
                .class = &class.class,
                .error_message = &static.str,
                .exception_show = &c.B_ShowD_BaseExceptionG_instance,
            };
        }
    };
}

// Calls f(context), context a pointer, and gives the exception that it raises,
// or null. What f leaves for the caller, such as memory to free, belongs in
// context.*: a raise jumps over the frames of f, whose defers do not run.
pub fn catching(context: anytype, comptime f: fn (@TypeOf(context)) void) ?*Exception {
    const body = struct {
        fn run(p: Word) callconv(.c) c_int {
            f(@ptrCast(@alignCast(p)));
            // The body takes its frame down on a normal exit
            c.@"$DROP"();
            return 0;
        }
    }.run;
    var tag: c_int = undefined;
    return c.@"$sync_try"(body, context, &tag);
}

pub fn raiseNoMemory() noreturn {
    MemoryError.raise("memory allocation failed", .{});
}

// The start of the class struct of the exception name in the generated
// __builtin__.h, whose __init__ takes the message
fn ErrorClass(comptime name: []const u8) type {
    return extern struct {
        class: Class,
        __init__: *const fn (*Exception, *Str) callconv(.c) ?*Opaque("struct B_NoneType"),

        pub const c_start = "struct " ++ name ++ "G_class";
        pub const c_fields = .{ .class = "" };
    };
}

// Allocation //////////////////////////////////////////////////////////////////

// The start of acton__allocator_t in rts/common.h. acton_malloc and the like
// only call it, and would not inline here as they do into C.
pub const Allocator = extern struct {
    malloc_cleared: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc_atomic: *const fn (usize) callconv(.c) ?*anyopaque,
    realloc: *const fn (?*anyopaque, usize) callconv(.c) ?*anyopaque,

    pub const c_start = "acton__allocator_t";
};

// The words of an object that a bitmap descriptor covers
pub const descriptor_words = 62;

// The words of a T, which has at most 62, that hold pointers other than class,
// with the first word in the highest bit, where a bitmap descriptor has it
// (ACTON_GC_BITMAP_BIT in rts/common.h). A class must be the first word of an
// object, which no descriptor names.
fn pointerWords(comptime T: type) usize {
    var words: usize = 0;
    switch (@typeInfo(T)) {
        .pointer => words = 1 << 63,
        .optional => |o| words = pointerWords(o.child),
        .array => |a| for (0..a.len) |i| {
            words |= pointerWords(a.child) >> (i * @sizeOf(a.child) / 8);
        },
        .@"struct" => |info| for (info.field_names, info.field_types) |name, F| {
            const is_class = std.mem.eql(u8, name, "class");
            const has_class = is_class or (@typeInfo(F) == .@"struct" and @hasField(F, "class"));
            if (has_class and @offsetOf(T, name) != 0)
                @compileError("a class that is not the first word of " ++ @typeName(T));
            if (!is_class) words |= pointerWords(F) >> (@offsetOf(T, name) / 8);
        },
        else => {},
    }
    return words;
}

// The bitmap descriptor that names no word, GC_DS_BITMAP in gc/gc_mark.h
pub const no_pointers = 1;

// The bitmap descriptor of a T for the collector
pub fn descriptor(comptime T: type) usize {
    return pointerWords(T) | no_pointers;
}

// The number of count kinds, ACTON_GC_COUNT_KINDS in rts/common.h
pub const count_kinds = 7;

// The kinds of the collector that the memory of an object can come from, by
// the numbers that the collector and the RTS give them: GC_I_PTRFREE and
// GC_I_NORMAL in gc/gc_inline.h, ACTON_GC_CLASS_KIND and the count kinds
// after it in rts/common.h
pub const Kind = enum(c_int) {
    // It scans nothing, and the memory is not cleared
    pointer_free = 0,
    // It scans every word
    normal = 1,
    // It scans the words that the descriptor of the class names
    class = 4,
    // The count kinds, count(1) to count(count_kinds)
    _,

    // The kind that scans words 1 to p of an object by a descriptor of its
    // own, without a load of the class
    pub fn count(comptime p: c_int) Kind {
        comptime std.debug.assert(p >= 1 and p <= count_kinds);
        return @enumFromInt(@intFromEnum(Kind.class) + p);
    }
};

// The kind for a T, as ACTON_GC_KIND in rts/common.h gives it for the field
// list of the same layout: pointer-free without a pointer, normal if every
// word after the class is a pointer, count(p) if the pointers are exactly
// words 1 to p, for p up to count_kinds, with a scalar after them, and the
// class kind for any other layout. A T without a class is normal if it holds
// a pointer, as a count kind does not scan word 0.
pub fn kindOf(comptime T: type) Kind {
    const words = comptime pointerWords(T);
    const n = @popCount(words);
    if (n == 0) return .pointer_free;
    if (!@hasField(T, "class") or n == @sizeOf(T) / 8 - 1) return .normal;
    // Whether the pointers are words 1 to n, as word w is bit 63 - w
    if (n <= count_kinds and words == ((1 << n) - 1) << (63 - n)) return Kind.count(n);
    return .class;
}

// Check that the pointers of an object of a class are the words after the
// class, which lets a kind name them by their number
fn checkPointersFirst(comptime T: type) void {
    const words = pointerWords(T);
    const n = @popCount(words);
    if (words != ((1 << n) - 1) << (63 - n))
        @compileError("the pointers of " ++ @typeName(T) ++ " must come right after its class");
}

// The count kinds, worked out once: a call of Kind.count in an inline function
// would count against the branch quota of every function that uses it
const counts = blk: {
    var kinds: [count_kinds]Kind = undefined;
    for (&kinds, 1..) |*k, p| k.* = Kind.count(p);
    break :blk kinds;
};

// Memory for an object of kind, from where acton_new in rts/common.h takes
// it: acton_malloc_class for the class kind, acton_malloc_count1 to
// acton_malloc_count7 for count(1) to count(7). The kind is known at compile
// time, so the switch leaves the one call of that kind.
inline fn allocIn(comptime kind: Kind, bytes: usize) *anyopaque {
    return switch (kind) {
        .normal => c.acton__allocator.malloc_cleared(bytes),
        .class => c.acton_malloc_class(bytes),
        .pointer_free => c.acton__allocator.malloc_atomic(bytes),
        counts[0] => c.acton_malloc_count1(bytes),
        counts[1] => c.acton_malloc_count2(bytes),
        counts[2] => c.acton_malloc_count3(bytes),
        counts[3] => c.acton_malloc_count4(bytes),
        counts[4] => c.acton_malloc_count5(bytes),
        counts[5] => c.acton_malloc_count6(bytes),
        counts[6] => c.acton_malloc_count7(bytes),
        _ => @compileError("a kind without an allocation function"),
    } orelse raiseNoMemory();
}

// A T, a struct without a class, to fill and then keep. It is cleared if it
// holds pointers. While no other object holds it, a store into it needs no
// write barrier.
pub inline fn alloc(comptime T: type) *T {
    if (@inComptime()) return compileTime(T);
    return @ptrCast(@alignCast(allocIn(comptime kindOf(T), @sizeOf(T))));
}

// n values to fill and then keep, null until then
pub inline fn elems(n: usize) []Word {
    if (@inComptime()) return compileTime([n]Word);
    const p = allocIn(.normal, n * @sizeOf(Word));
    return @as([*]Word, @ptrCast(@alignCast(p)))[0..n];
}

// n values of T, which holds no pointers, to fill
pub inline fn pointerFree(comptime T: type, n: usize) []T {
    const p = allocIn(.pointer_free, n * @sizeOf(T));
    return @as([*]T, @ptrCast(@alignCast(p)))[0..n];
}

// Keeps the object p reachable up to here (GC_reachable_here in gc.h), for one
// that owns memory which its finalizer frees
pub inline fn reachable(p: anytype) void {
    asm volatile (""
        :
        : [p] "r" (p),
        : .{ .memory = true });
}

fn compileTime(comptime T: type) *T {
    var v: T = std.mem.zeroes(T);
    const p = &v;
    return p;
}

// p, from alloc or elems, with its final contents
pub inline fn keep(p: anytype) @TypeOf(p) {
    if (@inComptime()) {
        const v = if (@typeInfo(@TypeOf(p)).pointer.size == .slice) p[0..p.len].* else p.*;
        return @constCast(&v);
    }
    return p;
}

// An object of bytes bytes of a class, which is its first word, as acton_new
// in rts/common.h makes it: cleared but in the pointer-free kind, and with
// class stored first. In the class kind, which the collector scans by the
// class, a compiler barrier keeps every store of a field after that store.
// The other kinds do not read the class. Keep the two in step.
pub inline fn make(comptime kind: Kind, class: *const anyopaque, bytes: usize) *anyopaque {
    const p = allocIn(kind, bytes);
    @as(**const anyopaque, @ptrCast(@alignCast(p))).* = class;
    if (kind == .class) asm volatile ("" ::: .{ .memory = true });
    return p;
}

// A new object with the fields of v, which is constant from then on
pub inline fn new(v: anytype) *@TypeOf(v) {
    if (@inComptime()) {
        const value = v;
        return @constCast(&value);
    }
    return newIn(comptime kindOf(@TypeOf(v)), v);
}

pub inline fn newIn(comptime kind: Kind, v: anytype) *@TypeOf(v) {
    const T = @TypeOf(v);
    comptime checkPointersFirst(T);
    const p: *T = @ptrCast(@alignCast(make(kind, v.class, @sizeOf(T))));
    inline for (comptime std.meta.fieldNames(T)) |name|
        if (comptime !std.mem.eql(u8, name, "class")) {
            @field(p, name) = @field(v, name);
        };
    return p;
}

// A new object of a class whose other fields are cleared
pub fn cleared(comptime T: type, comptime kind: Kind, class: *const anyopaque) *T {
    comptime checkPointersFirst(T);
    return @ptrCast(@alignCast(make(kind, class, @sizeOf(T))));
}

// Serialization ///////////////////////////////////////////////////////////////

// struct $ROW in serialize.h, whose blob follows blob_size
pub const Row = extern struct {
    next: ?*Row,
    class_id: c_int,
    blob_size: c_int,

    pub const c_name = "struct $ROW";

    pub inline fn blob(row: *Row) [*]Word {
        return @ptrCast(@alignCast(@as([*]Row, @ptrCast(row)) + 1));
    }
};

// struct $Serial$state in serialize.h
pub const State = extern struct {
    name: ?[*:0]u8,
    done: *anyopaque,
    // The key of an actor that has one, which serializes in place of the actor
    globmap: ?*const fn (Word) callconv(.c) Word,
    row_no: i64,
    row: ?*Row,
    fst: ?*Row,

    pub const c_name = "struct $Serial$state";
    pub const c_fields = .{ .name = "$name" };

    // The next row, which the state steps over
    pub fn takeRow(state: *State) *Row {
        const row = state.row.?;
        state.row = row.next;
        state.row_no += 1;
        return row;
    }
};

pub inline fn stepSerialize(x: ?*const anyopaque, state: *State) void {
    c.@"$step_serialize"(@constCast(x), state);
}

pub const stepDeserialize = c.@"$step_deserialize";

// Exports /////////////////////////////////////////////////////////////////////

// What an entry of an export list exports, by name: holder.ptr
pub const Export = struct {
    name: []const u8,
    holder: type,
};

fn Holder(comptime p: anytype) type {
    return struct {
        pub const ptr = p;
    };
}

// The exports of a list. An entry is .{ name, &value }, .{ prefix, T } for
// every pub declaration of the type T by prefix ++ its name, a type with a list
// c_exports of its own, or a list. A prefix leaves out the tags of T for
// ../c_checker.zig, such as c_name, what the list exports by a name of its own,
// and what C cannot use: types, numbers without a type and the functions
// without the calling convention of C.
pub fn exports(comptime list: anytype) []const Export {
    comptime var out: []const Export = &.{};
    inline for (list) |e| {
        const E = @TypeOf(e);
        if (E == type) {
            out = out ++ exports(e.c_exports);
        } else if (@typeInfo(E) == .@"struct" and e.len == 2 and isName(@TypeOf(e[0]))) {
            if (@TypeOf(e[1]) == type) {
                for (std.meta.declarations(e[1])) |n| {
                    if (!std.mem.startsWith(u8, n, "c_") and isForC(@TypeOf(@field(e[1], n))) and !isListed(list, &@field(e[1], n)))
                        out = out ++ [_]Export{.{ .name = e[0] ++ n, .holder = Holder(&@field(e[1], n)) }};
                }
            } else {
                out = out ++ [_]Export{.{ .name = e[0], .holder = Holder(e[1]) }};
            }
        } else {
            out = out ++ exports(e);
        }
    }
    return out;
}

// Whether a list has an entry .{ name, p }
fn isListed(comptime list: anytype, comptime p: anytype) bool {
    inline for (list) |e| {
        if (@typeInfo(@TypeOf(e)) == .@"struct" and e.len == 2 and @TypeOf(e[1]) == @TypeOf(p) and e[1] == p) return true;
    }
    return false;
}

fn isForC(comptime T: type) bool {
    return switch (@typeInfo(T)) {
        .type, .comptime_int => false,
        .@"fn" => |f| f.attrs.@"callconv".eql(.c),
        else => true,
    };
}

fn isName(comptime T: type) bool {
    return switch (@typeInfo(T)) {
        .pointer => |p| p.child == u8 or (@typeInfo(p.child) == .array and @typeInfo(p.child).array.child == u8),
        else => false,
    };
}

// Called at comptime by a function that works only as the one copy in base, as it
// compares addresses of base's variables: stops the compilation of a copy
pub fn onlyInBase() void {
    const root = @import("root");
    if (!@import("builtin").is_test and !@hasDecl(root, "acton_base") and !@hasDecl(root, "acton_c_checks_text"))
        @compileError("outside base, this function of base has to be called by its C name");
}

// Exports what the list c_exports of a file names, in base's own compilation,
// whose root, ../__root.zig, declares acton_base. Another compilation that
// imports the file, such as the Zig of a std module, does not read the list,
// so it analyzes none of the functions and variables that the list names and
// holds no copies of them: it calls base through the symbols of base's
// library. ../c_checks.zig reads the lists itself.
pub fn exportAll(comptime file: type) void {
    if (!@hasDecl(@import("root"), "acton_base")) return;
    exportList(file.c_exports);
}

// Exports what a list names. The Zig root of a library outside base calls it
// with the list c_exports of each <module>.ext.zig that the root imports.
pub fn exportList(comptime list: anytype) void {
    @setEvalBranchQuota(100_000);
    for (exports(list)) |e| @export(e.holder.ptr, .{ .name = e.name });
}
