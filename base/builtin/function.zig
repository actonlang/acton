// The classes of closures: continuations ($Cont), procs, actions and the mut
// and pure functions, and the shared classes that the compiler makes most of
// its closures of: Cont R1 to R8 and Proc0 R1 to R4, which hold 1 to 8 or 1
// to 4 references, and Action0 to Action3 R1, which hold one. A shared class
// stands for one resume body, which its __call__ or __asyn__ runs, and holds
// the shape of its closures, which serializes them.
//
// function.h is what C sees: the class structs and objects, the inline
// constructors of the shared closures and the declarations of what this file
// exports. ../c_checks.zig checks them against the Zig code.

const common = @import("common.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");

const Word = common.Word;
const Class = common.Class;
const State = common.State;
const ClosureField = serialize.ClosureField;
const ClosureLayout = serialize.ClosureLayout;
const Msg = common.Opaque("struct B_Msg");

// struct $R in builtin.h, what a call of a closure returns: done with value,
// failed with value, the exception, or to go on with cont and value
pub const R = extern struct {
    // enum $RTAG
    tag: c_uint,
    cont: ?*Cont,
    value: Word,

    pub const c_name = "struct $R";

    // $R_CONT in builtin.h: go on with cont and value
    pub inline fn proceed(cont: ?*Cont, value: Word) R {
        return .{ .tag = r_cont, .cont = cont, .value = value };
    }
};

// $RCONT of enum $RTAG in builtin.h
const r_cont = 2;

// The values of C constants
pub const c_values = .{
    .{ "$RCONT", r_cont },
};

// The objects of the classes, all of them their class alone

pub const Cont = extern struct {
    class: *const ContClass,

    pub const c_name = "struct $Cont";

    var methods: ContClass = .{
        .class = .{ .name = "$Cont", .descriptor = common.descriptor(Cont) },
        .__init__ = __init__,
        .__serialize__ = __serialize__,
        .__deserialize__ = __deserialize__,
        .__call__ = null,
    };

    fn __init__(_: *Cont) callconv(.c) void {}

    fn __serialize__(_: *Cont, _: *State) callconv(.c) void {}

    fn __deserialize__(_: ?*Cont, state: ?*State) callconv(.c) *Cont {
        const self = common.cleared(Cont, comptime common.kindOf(Cont), &methods);
        serialize.register(self, state.?);
        return self;
    }
};

pub const Proc = extern struct {
    class: *const ProcClass,

    pub const c_name = "struct $proc";

    var methods: ProcClass = .{
        .class = .{ .name = "$proc", .descriptor = common.descriptor(Proc) },
        .__init__ = null,
        .__serialize__ = null,
        .__deserialize__ = null,
        .__call__ = null,
    };
};

pub const Action = extern struct {
    class: *const ActionClass,

    pub const c_name = "struct $action";

    var methods: ActionClass = .{
        .class = .{ .name = "$action", .descriptor = common.descriptor(Action) },
        .__init__ = null,
        .__serialize__ = null,
        .__deserialize__ = null,
        .__asyn__ = null,
    };

    // Calls self, an action of 1 parameter
    pub fn call1(self: *Action, a: Word) *Msg {
        const class: *const Action1Class = @ptrCast(self.class);
        return class.__asyn__.?(self, a);
    }

    // Calls self, an action of 2 parameters
    pub fn call2(self: *Action, a: Word, b: Word) *Msg {
        const class: *const Action2Class = @ptrCast(self.class);
        return class.__asyn__.?(self, a, b);
    }

    // Calls self, an action of 3 parameters
    pub fn call3(self: *Action, a: Word, b: Word, c_: Word) *Msg {
        const class: *const Action3Class = @ptrCast(self.class);
        return class.__asyn__.?(self, a, b, c_);
    }

    // Calls self, an action of 4 parameters
    pub fn call4(self: *Action, a: Word, b: Word, c_: Word, d: Word) *Msg {
        const class: *const Action4Class = @ptrCast(self.class);
        return class.__asyn__.?(self, a, b, c_, d);
    }

    // The closures of the shared classes of actions, of the shape of ActionR1

    // The function that fills a shared class of actions of the class struct A,
    // which send asyn, and registers it
    fn SharedInit(comptime A: type) type {
        return struct {
            fn init(class: *A, name: [*:0]u8, asyn: *const A.Send, restore: *const ActionRestore) callconv(.c) void {
                class.* = .{
                    .class = .{ .name = name, .superclass = &Action.methods.class },
                    .__init__ = null,
                    .__serialize__ = serializeClosure,
                    .__deserialize__ = restore,
                    .__asyn__ = asyn,
                };
                registration.register(class);
            }
        };
    }

    fn serializeClosure(self: *Action, state: *State) callconv(.c) void {
        serialize.closureSerialize(self, &layoutOf(self.class, &ActionR1.shape), state);
    }

    fn restoreClosure(class: *const anyopaque, self: ?*Action, state: ?*State) callconv(.c) *Action {
        return @ptrCast(@alignCast(serialize.closureDeserialize(self, &layoutOf(class, &ActionR1.shape), state)));
    }
};

pub const Mut = extern struct {
    class: *const MutClass,

    pub const c_name = "struct $mut";

    var methods: MutClass = .{
        .class = .{ .name = "$mut", .descriptor = common.descriptor(Mut) },
        .__init__ = null,
        .__serialize__ = null,
        .__deserialize__ = null,
        .__call__ = null,
        .__eval__ = null,
    };
};

pub const Pure = extern struct {
    class: *const PureClass,

    pub const c_name = "struct $pure";

    var methods: PureClass = .{
        .class = .{ .name = "$pure", .descriptor = common.descriptor(Pure) },
        .__init__ = null,
        .__serialize__ = null,
        .__deserialize__ = null,
        .__call__ = null,
        .__eval__ = null,
    };
};

// The class structs ///////////////////////////////////////////////////////////

// The class struct name of the closures of Self that __call__ of type Call runs
fn CallClass(comptime name: []const u8, comptime Self: type, comptime Call: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const fn (*Self) callconv(.c) void,
        __serialize__: ?*const fn (*Self, *State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Self, ?*State) callconv(.c) *Self,
        __call__: ?*const Call,

        pub const c_name = name;
        pub const c_fields = .{ .class = "" };
    };
}

pub const ContClass = CallClass("struct $ContG_class", Cont, ContCall);
pub const ProcClass = CallClass("struct $procG_class", Proc, fn (*Proc, *Cont, Word) callconv(.c) R);
// A Proc of no arguments, which still takes the continuation of its caller
pub const Proc0Class = CallClass("struct $Proc0G_class", Proc, Proc0Call);

const ContCall = fn (*Cont, Word) callconv(.c) R;
const Proc0Call = fn (*Proc, *Cont) callconv(.c) R;

// The class struct name of actions that send __asyn__ of type Asyn
fn AsynClass(comptime name: []const u8, comptime Asyn: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const fn (*Action) callconv(.c) void,
        __serialize__: ?*const fn (*Action, *State) callconv(.c) void,
        __deserialize__: ?*const ActionRestore,
        __asyn__: ?*const Asyn,

        pub const c_name = name;
        pub const c_fields = .{ .class = "" };
        pub const Send = Asyn;
    };
}

const ActionRestore = fn (?*Action, ?*State) callconv(.c) *Action;

pub const ActionClass = AsynClass("struct $actionG_class", fn (*Action, Word) callconv(.c) *Msg);
pub const Action0Class = AsynClass("struct $Action0G_class", fn (*Action) callconv(.c) *Msg);
pub const Action1Class = AsynClass("struct $Action1G_class", fn (*Action, Word) callconv(.c) *Msg);
pub const Action2Class = AsynClass("struct $Action2G_class", fn (*Action, Word, Word) callconv(.c) *Msg);
pub const Action3Class = AsynClass("struct $Action3G_class", fn (*Action, Word, Word, Word) callconv(.c) *Msg);
// Of the actions of 4 parameters, which C has no class struct for: that of
// $action with their __asyn__
const Action4Class = AsynClass("struct $actionG_class", fn (*Action, Word, Word, Word, Word) callconv(.c) *Msg);

// The class struct name of the mut or pure functions Self
fn EvalClass(comptime name: []const u8, comptime Self: type) type {
    return extern struct {
        class: Class,
        __init__: ?*const fn (*Self) callconv(.c) void,
        __serialize__: ?*const fn (*Self, *State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Self, ?*State) callconv(.c) *Self,
        __call__: ?*const fn (*Self, *Cont, Word) callconv(.c) R,
        __eval__: ?*const fn (*Self, Word) callconv(.c) Word,

        pub const c_name = name;
        pub const c_fields = .{ .class = "" };
    };
}

pub const MutClass = EvalClass("struct $mutG_class", Mut);
pub const PureClass = EvalClass("struct $pureG_class", Pure);

// The shared calls of the async slot and the call slot by the class structs
// of their bases
comptime {
    if (@offsetOf(Proc0Class, "__call__") != @offsetOf(ProcClass, "__call__")) @compileError("Proc0 call slot mismatch");
    for (.{ Action0Class, Action1Class, Action2Class, Action3Class }) |A| {
        if (@offsetOf(A, "__asyn__") != @offsetOf(ActionClass, "__asyn__")) @compileError("Action async slot mismatch");
    }
}

// The shared closures /////////////////////////////////////////////////////////

// struct $ClosureShape in function.h: the size and captures of the closures
// of a shared class
pub const ClosureShape = extern struct {
    size: usize,
    field_count: usize,
    fields: [*]const ClosureField,

    pub const c_name = "struct $ClosureShape";
};

// struct $ContClass in function.h: a shared class of continuations, its class
// struct and the shape of its closures
pub const ContShared = extern struct {
    methods: ContClass,
    shape: *const ClosureShape,

    pub const c_name = "struct $ContClass";

    // Fills cls, a shared class name of continuations that run call and that
    // restore restores, and registers it. Its descriptor stays 0: the closures
    // are of the normal kind.
    fn init(cls: *ContShared, name: [*:0]u8, shape: *const ClosureShape, call: *const ContCall, restore: *const fn (?*Cont, ?*State) callconv(.c) *Cont) callconv(.c) void {
        cls.shape = shape;
        cls.methods = .{
            .class = .{ .name = name, .superclass = &Cont.methods.class },
            .__init__ = null,
            .__serialize__ = serializeClosure,
            .__deserialize__ = restore,
            .__call__ = call,
        };
        registration.register(&cls.methods);
    }

    fn serializeClosure(self: *Cont, state: *State) callconv(.c) void {
        const cls: *const ContShared = @ptrCast(self.class);
        serialize.closureSerialize(self, &layoutOf(&cls.methods, cls.shape), state);
    }

    // Restores self, allocated here if it is null, also with state null, the
    // allocation-only phase. The codec registers the object before it restores
    // its captures, which keeps back references, cycles and the references of
    // external actors.
    fn restoreClosure(cls: *const ContShared, self: ?*Cont, state: ?*State) callconv(.c) *Cont {
        return @ptrCast(@alignCast(serialize.closureDeserialize(self, &layoutOf(&cls.methods, cls.shape), state)));
    }
};

// struct $Proc0Class in function.h: a shared class of Procs of no arguments
pub const Proc0Shared = extern struct {
    methods: Proc0Class,
    shape: *const ClosureShape,

    pub const c_name = "struct $Proc0Class";

    // Like ContShared.init
    fn init(cls: *Proc0Shared, name: [*:0]u8, shape: *const ClosureShape, call: *const Proc0Call, restore: *const fn (?*Proc, ?*State) callconv(.c) *Proc) callconv(.c) void {
        cls.shape = shape;
        cls.methods = .{
            .class = .{ .name = name, .superclass = &Proc.methods.class },
            .__init__ = null,
            .__serialize__ = serializeClosure,
            .__deserialize__ = restore,
            .__call__ = call,
        };
        registration.register(&cls.methods);
    }

    fn serializeClosure(self: *Proc, state: *State) callconv(.c) void {
        const cls: *const Proc0Shared = @ptrCast(self.class);
        serialize.closureSerialize(self, &layoutOf(&cls.methods, cls.shape), state);
    }

    fn restoreClosure(cls: *const Proc0Shared, self: ?*Proc, state: ?*State) callconv(.c) *Proc {
        return @ptrCast(@alignCast(serialize.closureDeserialize(self, &layoutOf(&cls.methods, cls.shape), state)));
    }
};

// The names ref0 to ref<n-1>
fn refNames(comptime n: usize) [n][]const u8 {
    var names: [n][]const u8 = undefined;
    for (&names, 0..) |*name, i| name.* = "ref" ++ [_]u8{'0' + i};
    return names;
}

// struct name in function.h: a closure of a shared class, of the class struct
// Methods, which holds n references
fn Refs(comptime name: []const u8, comptime Methods: type, comptime n: usize) type {
    return extern struct {
        class: *const Methods,
        refs: [n]Word,

        const Self = @This();

        pub const c_name = "struct " ++ name;
        pub const c_fields = .{ .refs = refNames(n) };

        // The references, which serialize as objects
        const fields = fields: {
            var list: [n]ClosureField = undefined;
            for (&list, 0..) |*f, i| f.* = .{
                .offset = @offsetOf(Self, "refs") + i * @sizeOf(Word),
                .size = @sizeOf(Word),
                .class_id = serialize.closure_ref,
            };
            break :fields list;
        };

        pub const shape: ClosureShape = .{ .size = @sizeOf(Self), .field_count = n, .fields = &fields };
    };
}

pub const ContR1 = Refs("$Cont_R1", ContClass, 1);
pub const ContR2 = Refs("$Cont_R2", ContClass, 2);
pub const ContR3 = Refs("$Cont_R3", ContClass, 3);
pub const ContR4 = Refs("$Cont_R4", ContClass, 4);
pub const ContR5 = Refs("$Cont_R5", ContClass, 5);
pub const ContR6 = Refs("$Cont_R6", ContClass, 6);
pub const ContR7 = Refs("$Cont_R7", ContClass, 7);
pub const ContR8 = Refs("$Cont_R8", ContClass, 8);
pub const Proc0R1 = Refs("$Proc0_R1", Proc0Class, 1);
pub const Proc0R2 = Refs("$Proc0_R2", Proc0Class, 2);
pub const Proc0R3 = Refs("$Proc0_R3", Proc0Class, 3);
pub const Proc0R4 = Refs("$Proc0_R4", Proc0Class, 4);
// All actions share one storage, whatever the number of their arguments
pub const ActionR1 = Refs("$Action_R1", ActionClass, 1);

// The layout of the closures of a shared class, whose objects hold references
// only and so are of the normal kind
fn layoutOf(methods: *const anyopaque, shape: *const ClosureShape) ClosureLayout {
    return .{
        .size = shape.size,
        .methods = methods,
        .kind = @intFromEnum(common.Kind.normal),
        .field_count = shape.field_count,
        .fields = shape.fields,
    };
}

// What this file exports
pub const c_exports = .{
    .{ "$ContG_methods", &Cont.methods },
    .{ "$procG_methods", &Proc.methods },
    .{ "$actionG_methods", &Action.methods },
    .{ "$mutG_methods", &Mut.methods },
    .{ "$pureG_methods", &Pure.methods },
    .{ "$ContD___init__", &Cont.__init__ },
    .{ "$ContD___serialize__", &Cont.__serialize__ },
    .{ "$ContD___deserialize__", &Cont.__deserialize__ },
    .{ "$cont_class_init", &ContShared.init },
    .{ "$cont_serialize", &ContShared.serializeClosure },
    .{ "$cont_restore", &ContShared.restoreClosure },
    .{ "$Cont_R1_shape", &ContR1.shape },
    .{ "$Cont_R2_shape", &ContR2.shape },
    .{ "$Cont_R3_shape", &ContR3.shape },
    .{ "$Cont_R4_shape", &ContR4.shape },
    .{ "$Cont_R5_shape", &ContR5.shape },
    .{ "$Cont_R6_shape", &ContR6.shape },
    .{ "$Cont_R7_shape", &ContR7.shape },
    .{ "$Cont_R8_shape", &ContR8.shape },
    .{ "$proc0_class_init", &Proc0Shared.init },
    .{ "$proc0_serialize", &Proc0Shared.serializeClosure },
    .{ "$proc0_restore", &Proc0Shared.restoreClosure },
    .{ "$Proc0_R1_shape", &Proc0R1.shape },
    .{ "$Proc0_R2_shape", &Proc0R2.shape },
    .{ "$Proc0_R3_shape", &Proc0R3.shape },
    .{ "$Proc0_R4_shape", &Proc0R4.shape },
    .{ "$action_r1_serialize", &Action.serializeClosure },
    .{ "$action_r1_restore", &Action.restoreClosure },
    .{ "$action0_class_init", &Action.SharedInit(Action0Class).init },
    .{ "$action1_class_init", &Action.SharedInit(Action1Class).init },
    .{ "$action2_class_init", &Action.SharedInit(Action2Class).init },
    .{ "$action3_class_init", &Action.SharedInit(Action3Class).init },
};

comptime {
    common.exportAll(@This());
}
