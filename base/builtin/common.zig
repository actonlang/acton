// What the containers written in Zig share: the structs of the C runtime that
// they read, the functions that they call, and the allocation of objects.
// common_zig.h checks the layouts.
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
};

// struct B_str in str.h
pub const Str = extern struct {
    class: *Class,
    nbytes: i64,
    nchars: i64,
    bytes: ?[*]const u8,
    base: ?*const Str = null,
};

// struct B_int in int.h
pub const Int = extern struct {
    class: *Class,
    val: i64,
};

// struct B_list in list.h
pub const List = extern struct {
    class: *Class,
    data: ?[*]Word,
    capacity: i64,
    length: i64,
};

// struct B_tuple in tuple.h, whose components follow size
pub const Tuple = extern struct {
    class: *Class,
    size: c_int,

    pub inline fn components(t: *Tuple) [*]Word {
        return @ptrCast(@alignCast(@as([*]Tuple, @ptrCast(t)) + 1));
    }
};

// The start of the method table of a protocol
fn Methods(comptime methods: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const anyopaque,
        __serialize__: ?*const anyopaque,
        __deserialize__: ?*const anyopaque,
        method: methods,
    };
}

pub const Eq = extern struct {
    class: *const Methods(extern struct {
        __eq__: *const fn (*Eq, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Eq, Word, Word) callconv(.c) bool,
    }),

    pub inline fn eq(w: *Eq, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }

    pub inline fn ne(w: *Eq, a: Word, b: Word) bool {
        return w.class.method.__ne__(w, a, b);
    }
};

pub const Ord = extern struct {
    class: *const Methods(extern struct {
        __eq__: *const fn (*Ord, Word, Word) callconv(.c) bool,
        __ne__: *const fn (*Ord, Word, Word) callconv(.c) bool,
        __lt__: *const fn (*Ord, Word, Word) callconv(.c) bool,
    }),

    pub inline fn eq(w: *Ord, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }

    pub inline fn lt(w: *Ord, a: Word, b: Word) bool {
        return w.class.method.__lt__(w, a, b);
    }
};

pub const Hashable = extern struct {
    class: *const Methods(extern struct {
        __eq__: *const fn (*Hashable, Word, Word) callconv(.c) bool,
    }),

    pub inline fn eq(w: *Hashable, a: Word, b: Word) bool {
        return w.class.method.__eq__(w, a, b);
    }
};

pub const Show = extern struct {
    class: *const Methods(extern struct {
        __str__: *const fn (*Show, Word) callconv(.c) *Str,
        __repr__: *const fn (*Show, Word) callconv(.c) *Str,
    }),

    pub inline fn repr(w: *Show, x: Word) *Str {
        return w.class.method.__repr__(w, x);
    }
};

pub const Iterator = extern struct {
    class: *const Methods(extern struct {
        __next__: *const fn (*Iterator, *Word) callconv(.c) bool,
    }),

    pub inline fn next(it: *Iterator) ?Word {
        var out: Word = undefined;
        return if (it.class.method.__next__(it, &out)) out else null;
    }
};

// The class struct of an iterator It over an Src
pub fn IteratorClass(comptime It: type, comptime Src: type) type {
    return extern struct {
        class: Class,
        __init__: *const fn (*It, *Src) callconv(.c) void,
        __serialize__: *const fn (*It, *State) callconv(.c) void,
        __deserialize__: *const fn (?*It, *State) callconv(.c) *It,
        __next__: *const fn (*It, *Word) callconv(.c) bool,
    };
}

pub const Iterable = extern struct {
    class: *const Methods(extern struct {
        __iter__: *const fn (*Iterable, Word) callconv(.c) *Iterator,
    }),

    pub inline fn iter(w: *Iterable, x: Word) *Iterator {
        return w.class.method.__iter__(w, x);
    }
};

extern var B_tupleG_methods: Class;

// A new tuple of a and b, made as $NEWTUPLE in tuple.h makes it with acton_new
// and GC_I_NORMAL. Keep the two in step
pub inline fn pair(a: Word, b: Word) *Tuple {
    const bytes = @sizeOf(Tuple) + 2 * @sizeOf(Word);
    const t: *Tuple = @ptrCast(@alignCast(make(.normal, &B_tupleG_methods, bytes)));
    t.size = 2;
    t.components()[0] = a;
    t.components()[1] = b;
    return t;
}

// Exceptions //////////////////////////////////////////////////////////////////

// The start of an exception object, all of one without fields of its own
pub const Exception = extern struct {
    class: *Class,
    error_message: *const Str,
    // _Atomic(B_value) in C
    exception_show: ?*const anyopaque,
};

extern var B_strG_methods: Class;
extern var B_MemoryErrorG_methods: Class;
extern var B_ShowD_BaseExceptionG_instance: Class;
extern fn @"$RAISE"(e: *const Exception) noreturn;

// A str of the ASCII chars of s
pub fn staticStr(comptime s: []const u8) Str {
    comptime for (s) |c| if (c >= 0x80) @compileError("not ASCII: " ++ s);
    return .{ .class = &B_strG_methods, .nbytes = s.len, .nchars = s.len, .bytes = s.ptr };
}

// Raises the exception of class with message, one object for every raise, as
// STATIC_EXCEPTION in exceptions.h makes it. A class with fields of its own,
// such as IndexError, needs a larger object.
pub fn raise(comptime class: *Class, comptime message: []const u8) noreturn {
    @branchHint(.cold);
    const static = struct {
        const str = staticStr(message);
        var exception: Exception = .{
            .class = class,
            .error_message = &str,
            .exception_show = &B_ShowD_BaseExceptionG_instance,
        };
    };
    @"$RAISE"(&static.exception);
}

pub fn raiseNoMemory() noreturn {
    raise(&B_MemoryErrorG_methods, "memory allocation failed");
}

// Allocation //////////////////////////////////////////////////////////////////

// The start of acton__allocator_t in rts/common.h. acton_malloc and
// acton_malloc_atomic only call it, and would not inline here as they do into
// C.
pub const Allocator = extern struct {
    malloc_cleared: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc: *const fn (usize) callconv(.c) ?*anyopaque,
    malloc_atomic: *const fn (usize) callconv(.c) ?*anyopaque,
};

extern var acton__allocator: Allocator;
extern fn acton_malloc_class(size: usize) ?*anyopaque;
extern fn acton_malloc_count1(size: usize) ?*anyopaque;
extern fn acton_malloc_count2(size: usize) ?*anyopaque;
extern fn acton_malloc_count3(size: usize) ?*anyopaque;
extern fn acton_malloc_count4(size: usize) ?*anyopaque;
extern fn acton_malloc_count5(size: usize) ?*anyopaque;
extern fn acton_malloc_count6(size: usize) ?*anyopaque;
extern fn acton_malloc_count7(size: usize) ?*anyopaque;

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

// Memory for an object of kind, from where acton_new in rts/common.h takes
// it: acton_malloc_class for the class kind, acton_malloc_count1 to
// acton_malloc_count7 for count(1) to count(7). The kind is known at compile
// time, so the switch leaves the one call of that kind.
inline fn allocIn(comptime kind: Kind, bytes: usize) *anyopaque {
    return switch (kind) {
        .normal => acton__allocator.malloc_cleared(bytes),
        .class => acton_malloc_class(bytes),
        .pointer_free => acton__allocator.malloc_atomic(bytes),
        Kind.count(1) => acton_malloc_count1(bytes),
        Kind.count(2) => acton_malloc_count2(bytes),
        Kind.count(3) => acton_malloc_count3(bytes),
        Kind.count(4) => acton_malloc_count4(bytes),
        Kind.count(5) => acton_malloc_count5(bytes),
        Kind.count(6) => acton_malloc_count6(bytes),
        Kind.count(7) => acton_malloc_count7(bytes),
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
        const c = v;
        return @constCast(&c);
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

    pub inline fn blob(row: *Row) [*]Word {
        return @ptrCast(@alignCast(@as([*]Row, @ptrCast(row)) + 1));
    }
};

// struct $Serial$state in serialize.h
pub const State = extern struct {
    name: ?[*:0]u8,
    done: *anyopaque,
    globmap: ?*const anyopaque,
    row_no: i64,
    row: ?*Row,
    fst: ?*Row,

    // The next row, which the state steps over
    pub fn takeRow(state: *State) *Row {
        const row = state.row.?;
        state.row = row.next;
        state.row_no += 1;
        return row;
    }
};

extern fn @"$step_serialize"(x: ?*const anyopaque, state: *State) void;
extern fn @"$step_deserialize"(state: *State) Word;

pub const stepSerialize = @"$step_serialize";
pub const stepDeserialize = @"$step_deserialize";
