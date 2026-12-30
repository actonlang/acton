// How exceptions show, the Show witnesses of the native exceptions, the
// raise of IndexError and KeyError, and the hidden exceptions $SEQ, $BRK,
// $CNT and $RET, which carry control flow through finally.
//
// exceptions.h is what C sees: the exception frames and the macros that push
// them, STATIC_EXCEPTION, the structs of the hidden exceptions and the
// declarations of what this file exports. ../c_checks.zig checks them against
// the Zig code. The frames and the raise itself are in rts/rts.c.
//
// A raise longjmps out of the Zig frames that called it. Zig knows nothing of
// that, so no defer or errdefer may wait in a function that can raise.

const common = @import("common.zig");
const class_hierarchy = @import("class_hierarchy.zig");
const none = @import("none.zig");
const Bool = @import("bool.zig").Bool;
const dict = @import("dict.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const Show = common.Show;
const NoneType = common.Opaque("struct B_NoneType");
const Value = common.Opaque("struct B_value");

// The start of the class struct of a native exception, struct
// B_BaseExceptionG_class in the generated __builtin__.h, and of those of its
// subclasses, whose methods take their own types
const ExceptionClass = extern struct {
    class: Class,
    __init__: ?*const anyopaque,
    __serialize__: ?*const anyopaque,
    __deserialize__: ?*const anyopaque,
    // The name of the class of the exception
    _name: *const fn (*BaseException) callconv(.c) *Str,

    pub const c_start = .{
        "struct B_BaseExceptionG_class",
        "struct B_IndexErrorG_class",
        "struct B_KeyErrorG_class",
        "struct B_FileNotFoundErrorG_class",
    };
    pub const c_fields = .{ .class = "" };
};

// struct B_BaseException in the generated __builtin__.h, which every native
// exception starts with
const BaseException = extern struct {
    class: *const ExceptionClass,
    error_message: ?*Str,
    // _Atomic(B_value) in C: the Show witness that the exception shows by
    exception_show: ?*Show,

    pub const c_name = "struct B_BaseException";
    pub const c_fields = .{ .exception_show = "_exception_show" };

    // The name of the class of the exception
    pub fn _name(self: *BaseException) callconv(.c) *Str {
        return class_hierarchy.nameOf(&self.class.class);
    }
};

const IndexError = extern struct {
    base: BaseException,
    index: i64,

    pub const c_name = "struct B_IndexError";
    pub const c_fields = .{ .base = "" };
};

const KeyError = extern struct {
    base: BaseException,
    key: Word,
    // Shows the key: its __eval__ takes a B_bool, true for repr
    _key_render: *Pure,

    pub const c_name = "struct B_KeyError";
    pub const c_fields = .{ .base = "" };
};

const FileNotFoundError = extern struct {
    base: BaseException,
    filename: ?*Str,

    pub const c_name = "struct B_FileNotFoundError";
    pub const c_fields = .{ .base = "" };
};

// The starts of the class structs of IndexError, KeyError and
// FileNotFoundError, with the types of their __init__
const IndexErrorClass = extern struct {
    class: Class,
    __init__: *const fn (*IndexError, i64, ?*Str) callconv(.c) ?*NoneType,

    pub const c_start = "struct B_IndexErrorG_class";
    pub const c_fields = .{ .class = "" };
};

const KeyErrorClass = extern struct {
    class: Class,
    __init__: *const fn (*KeyError, *Show, Word, ?*Str) callconv(.c) ?*NoneType,

    pub const c_start = "struct B_KeyErrorG_class";
    pub const c_fields = .{ .class = "" };
};

const FileNotFoundErrorClass = extern struct {
    class: Class,
    __init__: *const fn (*FileNotFoundError, *Str) callconv(.c) ?*NoneType,

    pub const c_start = "struct B_FileNotFoundErrorG_class";
    pub const c_fields = .{ .class = "" };
};

// The kinds of the three in the generated __builtin__.h
const index_error_kind = common.Kind.count(2);
const key_error_kind = common.Kind.normal;
const file_not_found_error_kind = common.Kind.normal;

pub const c_values = .{
    .{ "B_IndexErrorG_GCKIND", @intFromEnum(index_error_kind) },
    .{ "B_KeyErrorG_GCKIND", @intFromEnum(key_error_kind) },
    .{ "B_FileNotFoundErrorG_GCKIND", @intFromEnum(file_not_found_error_kind) },
};

const Exception = common.Opaque("struct B_Exception");

// struct $pure in function.h
const Pure = extern struct {
    class: *const extern struct {
        class: Class,
        __init__: ?*const anyopaque,
        __serialize__: ?*const anyopaque,
        __deserialize__: ?*const anyopaque,
        __call__: ?*const anyopaque,
        __eval__: *const fn (*Pure, Word) callconv(.c) Word,

        pub const c_start = "struct $pureG_class";
        pub const c_fields = .{ .class = "" };
    },

    pub const c_name = "struct $pure";
};

// What this file uses of C
pub const c = struct {
    pub extern var B_ExceptionG_methods: Class;
    pub extern var B_ShowD_ExceptionG_methods: common.Opaque("struct B_ShowD_ExceptionG_class");
    pub extern var B_ShowD_IndexErrorG_witness: *common.Opaque("struct B_ShowD_IndexError");
    pub extern var B_ShowD_KeyErrorG_witness: *common.Opaque("struct B_ShowD_KeyError");
    pub extern var B_ShowD_FileNotFoundErrorG_witness: *common.Opaque("struct B_ShowD_FileNotFoundError");
    pub extern var B_IndexErrorG_methods: IndexErrorClass;
    pub extern var B_KeyErrorG_methods: KeyErrorClass;
    pub extern var B_FileNotFoundErrorG_methods: FileNotFoundErrorClass;
    pub extern fn B_BaseExceptionD___serialize__(self: *BaseException, state: *State) void;
    pub extern fn B_BaseExceptionD___deserialize__(self: *BaseException, state: ?*State) *BaseException;
    pub extern fn @"$FORMAT_len"(format: [*:0]const u8, nbytes: i64, ...) *Str;
    pub extern fn B_str_repr(self: ?*Str) *Str;
};

fn nameOf(e: *BaseException) *Str {
    return e.class._name(e);
}

// Show ////////////////////////////////////////////////////////////////////////

// The native ways to show an exception, which need no witness. KeyError keeps
// how to show its key in the exception, not in the Show witness. The
// exceptions of STATIC_EXCEPTION and the Show witnesses are made without
// a constructor.
const Native = struct {
    fn baseStr(self: *BaseException) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s: %s", 6, nameOf(self), self.error_message);
    }

    fn baseRepr(self: *BaseException) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s(%s)", 6, nameOf(self), c.B_str_repr(self.error_message));
    }

    fn indexStr(self: *IndexError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s: %s, index: %lld", 19, nameOf(&self.base), self.base.error_message, self.index);
    }

    fn indexRepr(self: *IndexError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s(%lld, %s)", 12, nameOf(&self.base), self.index, c.B_str_repr(self.base.error_message));
    }

    // The renderer holds the key with its type and its Show witness. It is
    // called only here, so the key shows only if the exception does, and never
    // by the class of the key.
    fn keyText(self: *KeyError, repr: bool) Word {
        if (self.key == null) return none.str;
        const r = self._key_render;
        return r.class.__eval__(r, Bool.box(repr));
    }

    fn keyStr(self: *KeyError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s: %s, key: %s", 15, nameOf(&self.base), self.base.error_message, keyText(self, false));
    }

    fn keyRepr(self: *KeyError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s(%s, %s)", 10, nameOf(&self.base), keyText(self, true), c.B_str_repr(self.base.error_message));
    }

    fn fileNotFoundStr(self: *FileNotFoundError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s: No such file or directory: '%s'", 35, nameOf(&self.base), self.filename);
    }

    fn fileNotFoundRepr(self: *FileNotFoundError) callconv(.c) *Str {
        return c.@"$FORMAT_len"("%s(%s)", 6, nameOf(&self.base), c.B_str_repr(self.filename));
    }
};

// The Show witness B_ShowD_<name> of an exception T, by the native str and
// repr of T
fn ShowWitness(comptime name: []const u8, comptime T: type, comptime str: anytype, comptime repr: anytype) type {
    return struct {
        const W = common.Opaque("struct B_ShowD_" ++ name);

        pub fn __str__(_: ?*W, self: *T) callconv(.c) *Str {
            return str(self);
        }

        pub fn __repr__(_: ?*W, self: *T) callconv(.c) *Str {
            return repr(self);
        }
    };
}

// The Show witness that self shows by: the one a raise saw first, as a later
// catch can have lost the type of the exception. A shared exception can be
// raised by several actors at once, so the witness is published by an atomic
// compare-exchange. A static native exception has its witness from the start.
fn exceptionShow(show: *Show, self: *BaseException) callconv(.c) *BaseException {
    if (@cmpxchgStrong(?*Show, &self.exception_show, null, show, .release, .monotonic) == null)
        wbar.after(&self.exception_show, show);
    return self;
}

// Shows self by its witness. The witness of Exception itself shows by these
// functions, so they stop there instead of calling it again.
fn exceptionText(self: *BaseException, comptime repr: bool) *Str {
    const show = @atomicLoad(?*Show, &self.exception_show, .acquire);
    if (show) |s| {
        if (@as(*const anyopaque, s.class) != @as(*const anyopaque, &c.B_ShowD_ExceptionG_methods))
            return if (repr) s.repr(self) else s.str(self);
    }
    return if (repr) Native.baseRepr(self) else Native.baseStr(self);
}

fn exceptionStr(self: *BaseException) callconv(.c) *Str {
    return exceptionText(self, false);
}

fn exceptionRepr(self: *BaseException) callconv(.c) *Str {
    return exceptionText(self, true);
}

// B_ShowD_Exception: a catch sees an Exception, whose saved witness can still
// show the exception by its own type
const ShowException = struct {
    const W = common.Opaque("struct B_ShowD_Exception");

    pub fn __str__(_: ?*W, self: *Exception) callconv(.c) *Str {
        return exceptionStr(@ptrCast(@alignCast(self)));
    }

    pub fn __repr__(_: ?*W, self: *Exception) callconv(.c) *Str {
        return exceptionRepr(@ptrCast(@alignCast(self)));
    }
};

// Raise ///////////////////////////////////////////////////////////////////////

// The witness is static and the exception new, so the store needs no write
// barrier (rts/wbar.h). Inline, as Zig does not inline into a cold function.
inline fn raiseWith(e: *BaseException, show: *anyopaque) noreturn {
    @atomicStore(?*Show, &e.exception_show, @ptrCast(@alignCast(show)), .seq_cst);
    common.c.@"$RAISE"(@ptrCast(e));
}

// A new exception, as RAISE in common.h makes it before its __init__. Inline,
// like raiseWith.
inline fn make(comptime T: type, comptime kind: common.Kind, class: *const anyopaque) *T {
    return @ptrCast(@alignCast(common.make(kind, class, @sizeOf(T))));
}

pub fn raiseIndexError(index: i64, message: ?*Str) callconv(.c) noreturn {
    @branchHint(.cold);
    const e = make(IndexError, index_error_kind, &c.B_IndexErrorG_methods);
    _ = c.B_IndexErrorG_methods.__init__(e, index, message);
    raiseWith(&e.base, c.B_ShowD_IndexErrorG_witness);
}

fn raiseKeyError(show_key: *Show, key: Word, message: ?*Str) callconv(.c) noreturn {
    @branchHint(.cold);
    const e = make(KeyError, key_error_kind, &c.B_KeyErrorG_methods);
    _ = c.B_KeyErrorG_methods.__init__(e, show_key, key, message);
    raiseWith(&e.base, c.B_ShowD_KeyErrorG_witness);
}

pub fn raiseFileNotFoundError(filename: *Str) noreturn {
    @branchHint(.cold);
    const e = make(FileNotFoundError, file_not_found_error_kind, &c.B_FileNotFoundErrorG_methods);
    _ = c.B_FileNotFoundErrorG_methods.__init__(e, filename);
    raiseWith(&e.base, c.B_ShowD_FileNotFoundErrorG_witness);
}

// The code of x! raises ValueError by this when x is None
fn raiseValueError(message: *Str) callconv(.c) noreturn {
    @branchHint(.cold);
    @call(.always_inline, common.raiseValueError, .{message});
}

// The hidden exceptions ///////////////////////////////////////////////////////

// The class struct of a hidden exception Object, whose __init__ takes Init
fn HiddenClass(comptime name: []const u8, comptime Object: type, comptime Init: type) type {
    return extern struct {
        class: Class,
        __init__: Init,
        __serialize__: *const fn (*Object, *State) callconv(.c) void,
        __deserialize__: *const fn (?*Object, ?*State) callconv(.c) *Object,

        pub const c_name = "struct " ++ name ++ "G_class";
        pub const c_fields = .{ .class = "" };
    };
}

// The class struct of a hidden exception, with the descriptor of its objects
fn hiddenClass(comptime C: type, comptime Object: type, comptime name: [:0]const u8, init: anytype, serialize: anytype, deserialize: anytype) C {
    return .{
        .class = .{ .name = name, .descriptor = common.descriptor(Object), .superclass = &c.B_ExceptionG_methods },
        .__init__ = init,
        .__serialize__ = serialize,
        .__deserialize__ = deserialize,
    };
}

// The object of class that the deserializer of a hidden exception fills: self,
// or a new one, which is registered under the number of its row. A new one
// without a state is only allocated, which null says.
fn deserializeInto(comptime T: type, self: ?*T, class: *const anyopaque, state: ?*State) ?*T {
    if (self) |e| return e;
    const s = state orelse return null;
    const e = common.cleared(T, .normal, class);
    dict.register(e, s);
    return e;
}

// $SEQ, $BRK or $CNT, a hidden exception without a value. The one exception of
// each class is static, since it carries nothing.
fn Hidden(comptime name: [:0]const u8) type {
    return struct {
        // struct <name> in exceptions.h
        const Object = extern struct {
            class: *const Methods,
            error_message: ?*Str = null,
            exception_show: ?*Show = null,

            pub const c_name = "struct " ++ name;
            pub const c_fields = .{ .exception_show = "_exception_show" };
        };

        const Methods = HiddenClass(name, Object, *const fn (*Object) callconv(.c) ?*NoneType);

        var class: Methods = hiddenClass(Methods, Object, name, &init, &serialize, &deserialize);

        // A raise statement does not raise it, so nothing gives it a witness,
        // but a static exception is a var, as common.Exception says
        var exception: Object = .{ .class = &class };

        fn init(self: *Object) callconv(.c) ?*NoneType {
            self.error_message = null;
            @atomicStore(?*Show, &self.exception_show, null, .seq_cst);
            return null;
        }

        fn serialize(self: *Object, state: *State) callconv(.c) void {
            c.B_BaseExceptionD___serialize__(@ptrCast(self), state);
        }

        fn deserialize(self: ?*Object, state: ?*State) callconv(.c) *Object {
            const e = deserializeInto(Object, self, &class, state) orelse
                return common.cleared(Object, .normal, &class);
            _ = c.B_BaseExceptionD___deserialize__(@ptrCast(e), state);
            return e;
        }

        fn new() callconv(.c) *Object {
            return &exception;
        }
    };
}

const Seq = Hidden("$SEQ");
const Brk = Hidden("$BRK");
const Cnt = Hidden("$CNT");

// $RET, a return through a finally, with its value
const Ret = struct {
    // struct $RET in exceptions.h
    const Object = extern struct {
        class: *const Methods,
        error_message: ?*Str,
        exception_show: ?*Show,
        val: ?*Value,

        pub const c_name = "struct $RET";
        pub const c_fields = .{ .exception_show = "_exception_show" };
    };

    const Methods = HiddenClass("$RET", Object, *const fn (*Object, ?*Value) callconv(.c) ?*NoneType);

    var class: Methods = hiddenClass(Methods, Object, "$RET", &init, &serialize, &deserialize);

    fn init(self: *Object, val: ?*Value) callconv(.c) ?*NoneType {
        self.error_message = null;
        @atomicStore(?*Show, &self.exception_show, null, .seq_cst);
        self.val = val;
        return null;
    }

    fn serialize(self: *Object, state: *State) callconv(.c) void {
        c.B_BaseExceptionD___serialize__(@ptrCast(self), state);
        common.stepSerialize(self.val, state);
    }

    fn deserialize(self: ?*Object, state: ?*State) callconv(.c) *Object {
        const e = deserializeInto(Object, self, &class, state) orelse
            return common.cleared(Object, .normal, &class);
        _ = c.B_BaseExceptionD___deserialize__(@ptrCast(e), state);
        wbar.store(&e.val, @ptrCast(common.stepDeserialize(state.?)));
        return e;
    }

    fn new(val: ?*Value) callconv(.c) *Object {
        const e = common.cleared(Object, .normal, &class);
        _ = init(e, val);
        return e;
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_BaseExceptionD__name", &BaseException._name },
    .{ "B_BaseException_str", &Native.baseStr },
    .{ "B_BaseException_repr", &Native.baseRepr },
    .{ "B_IndexError_str", &Native.indexStr },
    .{ "B_IndexError_repr", &Native.indexRepr },
    .{ "B_KeyError_str", &Native.keyStr },
    .{ "B_KeyError_repr", &Native.keyRepr },
    .{ "B_FileNotFoundError_str", &Native.fileNotFoundStr },
    .{ "B_FileNotFoundError_repr", &Native.fileNotFoundRepr },
    .{ "B_ShowD_BaseExceptionD_", ShowWitness("BaseException", BaseException, Native.baseStr, Native.baseRepr) },
    .{ "B_ShowD_IndexErrorD_", ShowWitness("IndexError", IndexError, Native.indexStr, Native.indexRepr) },
    .{ "B_ShowD_KeyErrorD_", ShowWitness("KeyError", KeyError, Native.keyStr, Native.keyRepr) },
    .{ "B_ShowD_FileNotFoundErrorD_", ShowWitness("FileNotFoundError", FileNotFoundError, Native.fileNotFoundStr, Native.fileNotFoundRepr) },
    .{ "B_ShowD_ExceptionD_", ShowException },
    .{ "$exceptionShow", &exceptionShow },
    .{ "B_exception_str", &exceptionStr },
    .{ "B_exception_repr", &exceptionRepr },
    .{ "B_IndexError_raise", &raiseIndexError },
    .{ "B_KeyError_raise", &raiseKeyError },
    .{ "$raiseValueError", &raiseValueError },
    .{ "$SEQG_methods", &Seq.class },
    .{ "$BRKG_methods", &Brk.class },
    .{ "$CNTG_methods", &Cnt.class },
    .{ "$RETG_methods", &Ret.class },
    .{ "$SEQG_new", &Seq.new },
    .{ "$BRKG_new", &Brk.new },
    .{ "$CNTG_new", &Cnt.new },
    .{ "$RETG_new", &Ret.new },
};

comptime {
    common.exportAll(@This());
}
