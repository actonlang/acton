// The builtin functions print, sorted, type and actorid, the witnesses that
// the compiler makes for optional values and tuples (EqOpt, EqTuple,
// OrdTuple, HashableTuple, ShowOpt, BoolOpt, ShowTuple and BoolTuple), those
// of None, IdentityActor, and $ASSERT, which an assert statement calls.
//
// builtin_functions.h is what C sees: the class structs and objects, and the
// declarations of what this file exports. ../c_checks.zig checks them against
// this file.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");
const class_hierarchy = @import("class_hierarchy.zig");
const none = @import("none.zig");
const tuple = @import("tuple.zig");
const serialize = @import("serialize.zig");
const wbar = @import("../rts/wbar.zig");
const witnesses = @import("staticWitnesses.zig");
const hasher = @import("hasher.zig");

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
const Bool = common.Bool;
const Iterable = common.Iterable;
const Exception = common.Exception;
const NoneType = common.Opaque("struct B_NoneType");
const File = common.Opaque("FILE");

// What this file uses of C
pub const c = struct {
    pub extern var B_AssertionErrorG_methods: AssertionErrorClass;
    pub extern fn B_CollectionD_SequenceD_listD___fromiter__(w: *witnesses.B_CollectionD_SequenceD_list, wit: *Iterable, iter: Word) *List;
    pub extern fn B_tim_sort(w: *Ord, dst: ?[*]Word, size: usize) void;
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
        const str = w.str(t.components()[i]);
        s.* = str;
        len += @intCast(str.nbytes);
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
    const lists = @constCast(&witnesses.B_CollectionD_SequenceD_listG_instance);
    const res = c.B_CollectionD_SequenceD_listD___fromiter__(lists, wit2, iter);
    c.B_tim_sort(wit, res.data, @intCast(res.length));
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

// The witnesses ///////////////////////////////////////////////////////////////

// The object struct name of a witness that holds the witness w of type W, in
// the C member field, with a class struct of the methods Methods(Self) after
// those of every class
fn Witness(comptime name: []const u8, comptime field: []const u8, comptime W: type, comptime Methods: fn (type) type) type {
    return extern struct {
        class: *const ClassStruct,
        w: *W,

        const Self = @This();

        pub const c_name = name;
        pub const c_fields = .{ .w = field };

        pub const ClassStruct = extern struct {
            class: Class,
            __init__: *const fn (*Self, *W) callconv(.c) void,
            __serialize__: *const fn (*Self, *State) callconv(.c) void,
            __deserialize__: *const fn (?*Self, *State) callconv(.c) *Self,
            method: Methods(Self),

            pub const c_name = name ++ "G_class";
            pub const c_fields = .{ .class = "", .method = "" };
        };

        // The class struct class_name, which lies at class, with methods. Its
        // descriptor comes from Self.
        pub fn classStruct(comptime class_name: [:0]const u8, comptime class: *const ClassStruct, methods: Methods(Self)) ClassStruct {
            return .{
                .class = .{ .name = class_name, .descriptor = common.descriptor(Self) },
                .__init__ = init,
                .__serialize__ = save,
                .__deserialize__ = Restore(class).deserialize,
                .method = methods,
            };
        }

        // A new witness of class that holds w, made as $NEW in common.h makes
        // it
        pub fn new(class: *const ClassStruct, w: *W) *Self {
            return common.new(Self{ .class = class, .w = w });
        }

        fn init(self: *Self, w: *W) callconv(.c) void {
            self.w = w;
        }

        fn save(self: *Self, state: *State) callconv(.c) void {
            common.stepSerialize(self.w, state);
        }

        fn Restore(comptime class: *const ClassStruct) type {
            return struct {
                // A new witness is registered before its witness, which may
                // lead back to it, is restored
                fn deserialize(res: ?*Self, state: *State) callconv(.c) *Self {
                    const self = res orelse fresh(Self, class, state);
                    wbar.store(&self.w, @ptrCast(@alignCast(common.stepDeserialize(state).?)));
                    return self;
                }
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

pub const EqOpt = Witness("struct $EqOpt", "W_Eq$A", Eq, EqMethods);
pub const EqTuple = Witness("struct $EqTuple", "W_Eq", Tuple, EqMethods);
pub const OrdTuple = Witness("struct $OrdTuple", "W_Ord", Tuple, OrdMethods);
pub const HashableTuple = Witness("struct $HashableTuple", "W_Hashable", Tuple, HashableMethods);
pub const ShowOpt = Witness("struct $ShowOpt", "W_Show", Show, ShowMethods);
pub const BoolOpt = Witness("struct $BoolOpt", "W_Bool", Bool, BoolMethods);
pub const ShowTuple = Witness("struct $ShowTuple", "W_Show", Tuple, ShowMethods);

// Optional values: a witness of the present value, which None, a null,
// never reaches

fn eqOptEq(self: *EqOpt, a: Word, b: Word) callconv(.c) bool {
    if (a != null and b != null) return self.w.eq(a, b);
    return a == null and b == null;
}

fn eqOptNe(self: *EqOpt, a: Word, b: Word) callconv(.c) bool {
    if (a != null and b != null) return self.w.ne(a, b);
    return !(a == null and b == null);
}

var eq_opt_class: EqOpt.ClassStruct = EqOpt.classStruct("$EqOpt", &eq_opt_class, .{ .__eq__ = eqOptEq, .__ne__ = eqOptNe });

fn eqOptNew(w: *Eq) callconv(.c) *EqOpt {
    return EqOpt.new(&eq_opt_class, w);
}

fn showOptStr(self: *ShowOpt, value: Word) callconv(.c) *Str {
    return if (value != null) self.w.str(value) else none.str;
}

fn showOptRepr(self: *ShowOpt, value: Word) callconv(.c) *Str {
    return if (value != null) self.w.repr(value) else none.str;
}

var show_opt_class: ShowOpt.ClassStruct = ShowOpt.classStruct("$ShowOpt", &show_opt_class, .{ .__str__ = showOptStr, .__repr__ = showOptRepr });

fn showOptNew(w: *Show) callconv(.c) *ShowOpt {
    return ShowOpt.new(&show_opt_class, w);
}

fn boolOptBool(self: *BoolOpt, value: Word) callconv(.c) bool {
    return value != null and self.w.isTrue(value);
}

var bool_opt_class: BoolOpt.ClassStruct = BoolOpt.classStruct("$BoolOpt", &bool_opt_class, .{ .__bool__ = boolOptBool });

fn boolOptNew(w: *Bool) callconv(.c) *BoolOpt {
    return BoolOpt.new(&bool_opt_class, w);
}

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
        fn eq(self: *T, a: Word, b: Word) callconv(.c) bool {
            return tupleEq(self.w, a, b);
        }

        fn ne(self: *T, a: Word, b: Word) callconv(.c) bool {
            return !tupleEq(self.w, a, b);
        }

        const methods: EqMethods(T) = .{ .__eq__ = eq, .__ne__ = ne };
    };
}

var eq_tuple_class: EqTuple.ClassStruct = EqTuple.classStruct("$EqTuple", &eq_tuple_class, TupleEq(EqTuple).methods);

fn eqTupleNew(w: *Tuple) callconv(.c) *EqTuple {
    return EqTuple.new(&eq_tuple_class, w);
}

fn ordTupleLt(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
    return tupleLess(self.w, a, b, true);
}

fn ordTupleLe(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
    return tupleLess(self.w, a, b, false);
}

fn ordTupleGt(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
    return tupleLess(self.w, b, a, true);
}

fn ordTupleGe(self: *OrdTuple, a: Word, b: Word) callconv(.c) bool {
    return tupleLess(self.w, b, a, false);
}

var ord_tuple_class: OrdTuple.ClassStruct = OrdTuple.classStruct("$OrdTuple", &ord_tuple_class, .{
    .eq = TupleEq(OrdTuple).methods,
    .__lt__ = ordTupleLt,
    .__le__ = ordTupleLe,
    .__gt__ = ordTupleGt,
    .__ge__ = ordTupleGe,
});

fn ordTupleNew(w: *Tuple) callconv(.c) *OrdTuple {
    return OrdTuple.new(&ord_tuple_class, w);
}

// Each component is followed by the number of bytes that it gave the hash,
// so that the bounds of the components cannot shift: without it, ("ab", "c")
// and ("a", "bc") would hash equal
fn hashableTupleHash(self: *HashableTuple, a: Word, h: *Hasher) callconv(.c) ?*NoneType {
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

var hashable_tuple_class: HashableTuple.ClassStruct = HashableTuple.classStruct("$HashableTuple", &hashable_tuple_class, .{
    .eq = TupleEq(HashableTuple).methods,
    .hash = hashableTupleHash,
});

fn hashableTupleNew(w: *Tuple) callconv(.c) *HashableTuple {
    return HashableTuple.new(&hashable_tuple_class, w);
}

fn showTupleStr(self: *ShowTuple, value: Word) callconv(.c) *Str {
    return tuple.text(@ptrCast(@alignCast(value)), self.w);
}

var show_tuple_class: ShowTuple.ClassStruct = ShowTuple.classStruct("$ShowTuple", &show_tuple_class, .{ .__str__ = showTupleStr, .__repr__ = showTupleStr });

fn showTupleNew(w: *Tuple) callconv(.c) *ShowTuple {
    return ShowTuple.new(&show_tuple_class, w);
}

// The witness of an open tuple from those of its known start and its tail,
// both ShowTuple witnesses that the compiler made, whose component
// witnesses keep any generic Show
fn showTupleJoin(start: *Show, tail: *Show) callconv(.c) *Show {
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
    return @ptrCast(showTupleNew(ws));
}

// The witnesses without state: one object of each, which a deserialization
// gives back, registered for its row so that later references to it in the
// same graph keep sharing it

fn noSerialize(_: *anyopaque, _: *State) callconv(.c) void {}

// The deserialize of the witness object of type T
fn Stateless(comptime T: type, comptime object: *const T) type {
    return struct {
        fn deserialize(res: ?*T, state: *State) callconv(.c) *T {
            if (res) |self| return self;
            const self: *T = @constCast(object);
            serialize.register(self, state);
            return self;
        }
    };
}

pub const BoolTuple = extern struct {
    class: *const BoolTupleClass,

    pub const c_name = "struct $BoolTuple";
};

pub const BoolTupleClass = extern struct {
    class: Class,
    __init__: *const fn (*BoolTuple) callconv(.c) void,
    __serialize__: *const fn (*BoolTuple, *State) callconv(.c) void,
    __deserialize__: *const fn (?*BoolTuple, *State) callconv(.c) *BoolTuple,
    __bool__: *const fn (*BoolTuple, Word) callconv(.c) bool,

    pub const c_name = "struct $BoolTupleG_class";
    pub const c_fields = .{ .class = "" };
};

fn boolTupleInit(_: *BoolTuple) callconv(.c) void {}

fn boolTupleBool(_: *BoolTuple, value: Word) callconv(.c) bool {
    return tuple.isTrue(@ptrCast(@alignCast(value)));
}

var bool_tuple_class: BoolTupleClass = .{
    .class = .{ .name = "$BoolTuple", .descriptor = common.descriptor(BoolTuple) },
    .__init__ = boolTupleInit,
    .__serialize__ = @ptrCast(&noSerialize),
    .__deserialize__ = Stateless(BoolTuple, &bool_tuple).deserialize,
    .__bool__ = boolTupleBool,
};

const bool_tuple: BoolTuple = .{ .class = &bool_tuple_class };

fn boolTupleNew() callconv(.c) *BoolTuple {
    return @constCast(&bool_tuple);
}

// The witnesses of None, the only value of its type, of the classes of the
// protocols Eq, Show and Bool themselves

fn ProtocolWitness(comptime name: []const u8, comptime Methods: fn (type) type) type {
    return extern struct {
        class: *const ClassStruct,

        const Self = @This();

        pub const c_name = "struct " ++ name;

        pub const ClassStruct = extern struct {
            class: Class,
            __init__: *const fn (*Self) callconv(.c) ?*NoneType,
            __serialize__: *const fn (*Self, *State) callconv(.c) void,
            __deserialize__: *const fn (?*Self, *State) callconv(.c) *Self,
            method: Methods(Self),

            pub const c_name = "struct " ++ name ++ "G_class";
            pub const c_fields = .{ .class = "", .method = "" };
        };

        // The class struct class_name of the witness object, with methods
        pub fn classStruct(comptime class_name: [:0]const u8, comptime object: *const Self, methods: Methods(Self)) ClassStruct {
            return .{
                .class = .{ .name = class_name, .descriptor = common.descriptor(Self) },
                .__init__ = init,
                .__serialize__ = @ptrCast(&noSerialize),
                .__deserialize__ = Stateless(Self, object).deserialize,
                .method = methods,
            };
        }

        fn init(_: *Self) callconv(.c) ?*NoneType {
            return null;
        }
    };
}

pub const EqNone = ProtocolWitness("B_Eq", EqMethods);
pub const ShowNone = ProtocolWitness("B_Show", ShowMethods);
pub const BoolNone = ProtocolWitness("B_Bool", BoolMethods);

fn eqNoneEq(_: *EqNone, _: Word, _: Word) callconv(.c) bool {
    return true;
}

fn eqNoneNe(_: *EqNone, _: Word, _: Word) callconv(.c) bool {
    return false;
}

var eq_none_class: EqNone.ClassStruct = EqNone.classStruct("$wEqNone", &eq_none, .{ .__eq__ = eqNoneEq, .__ne__ = eqNoneNe });
const eq_none: EqNone = .{ .class = &eq_none_class };
const eq_none_ref: *const EqNone = &eq_none;

fn showNoneStr(_: *ShowNone, _: Word) callconv(.c) *Str {
    return none.str;
}

var show_none_class: ShowNone.ClassStruct = ShowNone.classStruct("$wShowNone", &show_none, .{ .__str__ = showNoneStr, .__repr__ = showNoneStr });
const show_none: ShowNone = .{ .class = &show_none_class };
const show_none_ref: *const ShowNone = &show_none;

fn boolNoneBool(_: *BoolNone, _: Word) callconv(.c) bool {
    return false;
}

var bool_none_class: BoolNone.ClassStruct = BoolNone.classStruct("$wBoolNone", &bool_none, .{ .__bool__ = boolNoneBool });
const bool_none: BoolNone = .{ .class = &bool_none_class };
const bool_none_ref: *const BoolNone = &bool_none;

// IdentityActor: the witness of is and is not for actors

pub const IdentityActor = extern struct {
    class: *const IdentityActorClass,

    pub const c_name = "struct $IdentityActor";
};

pub const IdentityActorClass = extern struct {
    class: Class,
    __init__: *const fn (*IdentityActor) callconv(.c) void,
    __serialize__: *const fn (*IdentityActor, *State) callconv(.c) void,
    __deserialize__: *const fn (?*IdentityActor, *State) callconv(.c) *IdentityActor,
    __is__: *const fn (*IdentityActor, Word, Word) callconv(.c) bool,
    __isnot__: *const fn (*IdentityActor, Word, Word) callconv(.c) bool,

    pub const c_name = "struct $IdentityActorG_class";
    pub const c_fields = .{ .class = "" };
};

fn identityActorInit(_: *IdentityActor) callconv(.c) void {}

fn identityActorDeserialize(res: ?*IdentityActor, state: *State) callconv(.c) *IdentityActor {
    return res orelse fresh(IdentityActor, &identity_actor_class, state);
}

fn identityActorIs(_: *IdentityActor, a: Word, b: Word) callconv(.c) bool {
    return a == b;
}

fn identityActorIsNot(_: *IdentityActor, a: Word, b: Word) callconv(.c) bool {
    return a != b;
}

var identity_actor_class: IdentityActorClass = .{
    .class = .{ .name = "$IdentityActor", .descriptor = common.descriptor(IdentityActor) },
    .__init__ = identityActorInit,
    .__serialize__ = @ptrCast(&noSerialize),
    .__deserialize__ = identityActorDeserialize,
    .__is__ = identityActorIs,
    .__isnot__ = identityActorIsNot,
};

fn identityActorNew() callconv(.c) *IdentityActor {
    return common.new(IdentityActor{ .class = &identity_actor_class });
}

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
    .{ "$EqOptG_methods", &eq_opt_class },
    .{ "$EqOptG_new", &eqOptNew },
    .{ "$EqTupleG_methods", &eq_tuple_class },
    .{ "$EqTupleG_new", &eqTupleNew },
    .{ "$OrdTupleG_methods", &ord_tuple_class },
    .{ "$OrdTupleG_new", &ordTupleNew },
    .{ "$HashableTupleG_methods", &hashable_tuple_class },
    .{ "$HashableTupleG_new", &hashableTupleNew },
    .{ "$ShowOptG_methods", &show_opt_class },
    .{ "$ShowOptG_new", &showOptNew },
    .{ "$BoolOptG_methods", &bool_opt_class },
    .{ "$BoolOptG_new", &boolOptNew },
    .{ "$ShowTupleG_methods", &show_tuple_class },
    .{ "$ShowTupleG_new", &showTupleNew },
    .{ "$ShowTupleJoin", &showTupleJoin },
    .{ "$BoolTupleG_methods", &bool_tuple_class },
    .{ "$BoolTupleG_new", &boolTupleNew },
    .{ "$wEqNoneG_class", &eq_none_class },
    .{ "$wEqNone", &eq_none_ref },
    .{ "$wShowNoneG_class", &show_none_class },
    .{ "$wShowNone", &show_none_ref },
    .{ "$wBoolNoneG_class", &bool_none_class },
    .{ "$wBoolNone", &bool_none_ref },
    .{ "$IdentityActorG_methods", &identity_actor_class },
    .{ "$IdentityActorG_new", &identityActorNew },
    .{ "$ASSERT", &assert },
};

comptime {
    common.exportAll(@This());
}
