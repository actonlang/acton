const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");

const Holder = extern struct {
    class: *Class,
    item: rt.Word,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Holder, rt.Word) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Holder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Holder, ?*rt.State) callconv(.c) ?*Holder,
        __get_attr__: ?*const fn (?*Holder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Holder) callconv(.c) ?*rt.NoneType,
        set: ?*const fn (?*Holder, rt.Word) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Holder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        return null;
    }

    fn G_init(_: ?*Holder) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Holder, item: rt.Word) callconv(.c) ?*rt.NoneType {
        self.?.item = item;
        return null;
    }

    fn set(self: ?*Holder, x: rt.Word) callconv(.c) ?*rt.NoneType {
        rt.store(&self.?.item, x);
        return null;
    }

    fn __serialize__(self: ?*Holder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
    }

    fn __deserialize__(self0: ?*Holder, state: ?*rt.State) callconv(.c) ?*Holder {
        const self: ?*Holder = self0 orelse create: {
            const new_: ?*Holder = rt.new(Holder, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: rt.Word) callconv(.c) ?*Holder {
        const tmp: ?*Holder = @ptrCast(rt.new(Holder, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const IntHolder = extern struct {
    class: *Class,
    item: rt.FieldOr(Holder, "item", rt.Word),

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*IntHolder, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*IntHolder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*IntHolder, ?*rt.State) callconv(.c) ?*IntHolder,
        __get_attr__: ?*const fn (?*IntHolder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*IntHolder) callconv(.c) ?*rt.NoneType,
        set: ?*const fn (?*IntHolder, ?*B.int) callconv(.c) ?*rt.NoneType,
        read: ?*const fn (?*IntHolder) callconv(.c) i64,
        bump: ?*const fn (?*IntHolder) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*IntHolder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        return null;
    }

    fn G_init(self: ?*IntHolder) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*IntHolder, item: i64) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.__init__.?(@ptrCast(@alignCast(self)), B.int.box(item));
        return null;
    }

    fn read(self: ?*IntHolder) callconv(.c) i64 {
        return rt.unbox(B.int, @as(?*B.int, @ptrCast(@alignCast(self.?.item))));
    }

    fn bump(self: ?*IntHolder) callconv(.c) ?*rt.NoneType {
        rt.store(&self.?.item, B.int.box(rt.unbox(B.int, @as(?*B.int, @ptrCast(@alignCast(self.?.item)))) +% 1));
        return null;
    }

    fn __serialize__(self: ?*IntHolder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
    }

    fn __deserialize__(self0: ?*IntHolder, state: ?*rt.State) callconv(.c) ?*IntHolder {
        const self: ?*IntHolder = self0 orelse create: {
            const new_: ?*IntHolder = rt.new(IntHolder, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: i64) callconv(.c) ?*IntHolder {
        const tmp: ?*IntHolder = @ptrCast(rt.new(IntHolder, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const OptHolder = extern struct {
    class: *Class,
    item: rt.FieldOr(Holder, "item", rt.Word),

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*OptHolder, ?*B.int) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*OptHolder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*OptHolder, ?*rt.State) callconv(.c) ?*OptHolder,
        __get_attr__: ?*const fn (?*OptHolder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*OptHolder) callconv(.c) ?*rt.NoneType,
        set: ?*const fn (?*OptHolder, ?*B.int) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*OptHolder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        return null;
    }

    fn G_init(self: ?*OptHolder) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*OptHolder, item: ?*B.int) callconv(.c) ?*rt.NoneType {
        rt.setOptional(B.int, "item", "", 0, rt.Optional(B.int).fromBox(item), self);
        return null;
    }

    fn __serialize__(self: ?*OptHolder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
    }

    fn __deserialize__(self0: ?*OptHolder, state: ?*rt.State) callconv(.c) ?*OptHolder {
        const self: ?*OptHolder = self0 orelse create: {
            const new_: ?*OptHolder = rt.new(OptHolder, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*B.int) callconv(.c) ?*OptHolder {
        const tmp: ?*OptHolder = @ptrCast(rt.new(OptHolder, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    export fn generic_field_storageQ_OptHolderG_new_optional(G_1: rt.Optional(B.int)) callconv(.c) ?*OptHolder {
        return OptHolder.new(@as(?*B.int, @ptrCast(@alignCast(G_1.box()))));
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Pair = extern struct {
    class: *Class,
    a: rt.Word,
    b: rt.Word,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Pair, rt.Word, rt.Word) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Pair, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Pair, ?*rt.State) callconv(.c) ?*Pair,
        __get_attr__: ?*const fn (?*Pair, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Pair) callconv(.c) ?*rt.NoneType,
        second: ?*const fn (?*Pair) callconv(.c) rt.Word,
    };

    fn __get_attr__(self: ?*Pair, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "a")) {
            return @ptrCast(@alignCast(self.?.a));
        }
        if (rt.strIs(name, "b")) {
            return @ptrCast(@alignCast(self.?.b));
        }
        return null;
    }

    fn G_init(_: ?*Pair) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Pair, a: rt.Word, b: rt.Word) callconv(.c) ?*rt.NoneType {
        self.?.a = a;
        self.?.b = b;
        return null;
    }

    fn second(self: ?*Pair) callconv(.c) rt.Word {
        return self.?.b;
    }

    fn __serialize__(self: ?*Pair, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.a, state);
        rt.step_serialize(self.?.b, state);
    }

    fn __deserialize__(self0: ?*Pair, state: ?*rt.State) callconv(.c) ?*Pair {
        const self: ?*Pair = self0 orelse create: {
            const new_: ?*Pair = rt.new(Pair, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.a, @ptrCast(@alignCast(rt.step_deserialize(state))));
        rt.store(&self.?.b, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: rt.Word, G_2: rt.Word) callconv(.c) ?*Pair {
        const tmp: ?*Pair = @ptrCast(rt.new(Pair, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1, G_2);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Flags = extern struct {
    class: *Class,
    a: rt.FieldOr(Pair, "a", rt.Word),
    b: rt.FieldOr(Pair, "b", rt.Word),

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Flags) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Flags, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Flags, ?*rt.State) callconv(.c) ?*Flags,
        __get_attr__: ?*const fn (?*Flags, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Flags) callconv(.c) ?*rt.NoneType,
        second: ?*const fn (?*Flags) callconv(.c) ?*B.bool,
        both: ?*const fn (?*Flags) callconv(.c) bool,
    };

    fn __get_attr__(self: ?*Flags, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "a")) {
            return @ptrCast(@alignCast(self.?.a));
        }
        if (rt.strIs(name, "b")) {
            return @ptrCast(@alignCast(self.?.b));
        }
        return null;
    }

    fn G_init(self: ?*Flags) callconv(.c) ?*rt.NoneType {
        _ = Pair.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*Flags) callconv(.c) ?*rt.NoneType {
        self.?.a = B.bool.box(true);
        self.?.b = B.bool.box(false);
        return null;
    }

    fn both(self: ?*Flags) callconv(.c) bool {
        const V_Holder_121: bool = rt.unbox(B.bool, @as(?*B.bool, @ptrCast(@alignCast(self.?.a))));
        const V_Holder_122: bool = if (V_Holder_121) @as(bool, rt.unbox(B.bool, @as(?*B.bool, @ptrCast(@alignCast(self.?.b))))) else @as(bool, V_Holder_121);
        const N_tmp: bool = V_Holder_122;
        return N_tmp;
    }

    fn __serialize__(self: ?*Flags, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.a, state);
        rt.step_serialize(self.?.b, state);
    }

    fn __deserialize__(self0: ?*Flags, state: ?*rt.State) callconv(.c) ?*Flags {
        const self: ?*Flags = self0 orelse create: {
            const new_: ?*Flags = rt.new(Flags, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.a, @ptrCast(@alignCast(rt.step_deserialize(state))));
        rt.store(&self.?.b, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new() callconv(.c) ?*Flags {
        const tmp: ?*Flags = @ptrCast(rt.new(Flags, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(2290);
    if (done != 0) return;
    done = 1;
    {
        Holder.methods.class.name = "generic_field_storageQ_Holder";
        Holder.methods.class.superclass = &B.object.methods.class;
        if (Holder.methods.class.descriptor == 0) Holder.methods.class.descriptor = rt.descriptor(Holder);
        Holder.methods.__get_attr__ = @ptrCast(&Holder.__get_attr__);
        Holder.methods.G_init = @ptrCast(&Holder.G_init);
        Holder.methods.__init__ = @ptrCast(&Holder.__init__);
        Holder.methods.set = @ptrCast(&Holder.set);
        Holder.methods.__serialize__ = @ptrCast(&Holder.__serialize__);
        Holder.methods.__deserialize__ = @ptrCast(&Holder.__deserialize__);
        rt.register(&Holder.methods);
    }
    {
        IntHolder.methods.class.name = "generic_field_storageQ_IntHolder";
        IntHolder.methods.class.superclass = &Holder.methods.class;
        IntHolder.methods.set = @ptrCast(Holder.methods.set);
        if (IntHolder.methods.class.descriptor == 0) IntHolder.methods.class.descriptor = rt.descriptor(IntHolder);
        IntHolder.methods.__get_attr__ = @ptrCast(&IntHolder.__get_attr__);
        IntHolder.methods.G_init = @ptrCast(&IntHolder.G_init);
        IntHolder.methods.__init__ = @ptrCast(&IntHolder.__init__);
        IntHolder.methods.read = @ptrCast(&IntHolder.read);
        IntHolder.methods.bump = @ptrCast(&IntHolder.bump);
        IntHolder.methods.__serialize__ = @ptrCast(&IntHolder.__serialize__);
        IntHolder.methods.__deserialize__ = @ptrCast(&IntHolder.__deserialize__);
        rt.register(&IntHolder.methods);
    }
    {
        OptHolder.methods.class.name = "generic_field_storageQ_OptHolder";
        OptHolder.methods.class.superclass = &Holder.methods.class;
        OptHolder.methods.set = @ptrCast(Holder.methods.set);
        if (OptHolder.methods.class.descriptor == 0) OptHolder.methods.class.descriptor = rt.descriptor(OptHolder);
        OptHolder.methods.__get_attr__ = @ptrCast(&OptHolder.__get_attr__);
        OptHolder.methods.G_init = @ptrCast(&OptHolder.G_init);
        OptHolder.methods.__init__ = @ptrCast(&OptHolder.__init__);
        OptHolder.methods.__serialize__ = @ptrCast(&OptHolder.__serialize__);
        OptHolder.methods.__deserialize__ = @ptrCast(&OptHolder.__deserialize__);
        rt.register(&OptHolder.methods);
    }
    {
        Pair.methods.class.name = "generic_field_storageQ_Pair";
        Pair.methods.class.superclass = &B.object.methods.class;
        if (Pair.methods.class.descriptor == 0) Pair.methods.class.descriptor = rt.descriptor(Pair);
        Pair.methods.__get_attr__ = @ptrCast(&Pair.__get_attr__);
        Pair.methods.G_init = @ptrCast(&Pair.G_init);
        Pair.methods.__init__ = @ptrCast(&Pair.__init__);
        Pair.methods.second = @ptrCast(&Pair.second);
        Pair.methods.__serialize__ = @ptrCast(&Pair.__serialize__);
        Pair.methods.__deserialize__ = @ptrCast(&Pair.__deserialize__);
        rt.register(&Pair.methods);
    }
    Flags.methods.class.name = "generic_field_storageQ_Flags";
    Flags.methods.class.superclass = &Pair.methods.class;
    Flags.methods.second = @ptrCast(Pair.methods.second);
    if (Flags.methods.class.descriptor == 0) Flags.methods.class.descriptor = rt.descriptor(Flags);
    Flags.methods.__get_attr__ = @ptrCast(&Flags.__get_attr__);
    Flags.methods.G_init = @ptrCast(&Flags.G_init);
    Flags.methods.__init__ = @ptrCast(&Flags.__init__);
    Flags.methods.both = @ptrCast(&Flags.both);
    Flags.methods.__serialize__ = @ptrCast(&Flags.__serialize__);
    Flags.methods.__deserialize__ = @ptrCast(&Flags.__deserialize__);
    rt.register(&Flags.methods);
}

comptime { @export(&Holder.__get_attr__, .{ .name = "generic_field_storageQ_HolderD___get_attr__" }); }
comptime { @export(&Holder.G_init, .{ .name = "generic_field_storageQ_HolderG_init" }); }
comptime { @export(&Holder.__init__, .{ .name = "generic_field_storageQ_HolderD___init__" }); }
comptime { @export(&Holder.set, .{ .name = "generic_field_storageQ_HolderD_set" }); }
comptime { @export(&Holder.__serialize__, .{ .name = "generic_field_storageQ_HolderD___serialize__" }); }
comptime { @export(&Holder.__deserialize__, .{ .name = "generic_field_storageQ_HolderD___deserialize__" }); }
comptime { @export(&Holder.new, .{ .name = "generic_field_storageQ_HolderG_new" }); }
comptime { @export(&Holder.methods, .{ .name = "generic_field_storageQ_HolderG_methods" }); }
comptime { @export(&IntHolder.__get_attr__, .{ .name = "generic_field_storageQ_IntHolderD___get_attr__" }); }
comptime { @export(&IntHolder.G_init, .{ .name = "generic_field_storageQ_IntHolderG_init" }); }
comptime { @export(&IntHolder.__init__, .{ .name = "generic_field_storageQ_IntHolderD___init__" }); }
comptime { @export(&IntHolder.read, .{ .name = "generic_field_storageQ_IntHolderD_read" }); }
comptime { @export(&IntHolder.bump, .{ .name = "generic_field_storageQ_IntHolderD_bump" }); }
comptime { @export(&IntHolder.__serialize__, .{ .name = "generic_field_storageQ_IntHolderD___serialize__" }); }
comptime { @export(&IntHolder.__deserialize__, .{ .name = "generic_field_storageQ_IntHolderD___deserialize__" }); }
comptime { @export(&IntHolder.new, .{ .name = "generic_field_storageQ_IntHolderG_new" }); }
comptime { @export(&IntHolder.methods, .{ .name = "generic_field_storageQ_IntHolderG_methods" }); }
comptime { @export(&OptHolder.__get_attr__, .{ .name = "generic_field_storageQ_OptHolderD___get_attr__" }); }
comptime { @export(&OptHolder.G_init, .{ .name = "generic_field_storageQ_OptHolderG_init" }); }
comptime { @export(&OptHolder.__init__, .{ .name = "generic_field_storageQ_OptHolderD___init__" }); }
comptime { @export(&OptHolder.__serialize__, .{ .name = "generic_field_storageQ_OptHolderD___serialize__" }); }
comptime { @export(&OptHolder.__deserialize__, .{ .name = "generic_field_storageQ_OptHolderD___deserialize__" }); }
comptime { @export(&OptHolder.new, .{ .name = "generic_field_storageQ_OptHolderG_new" }); }
comptime { @export(&OptHolder.methods, .{ .name = "generic_field_storageQ_OptHolderG_methods" }); }
comptime { @export(&Pair.__get_attr__, .{ .name = "generic_field_storageQ_PairD___get_attr__" }); }
comptime { @export(&Pair.G_init, .{ .name = "generic_field_storageQ_PairG_init" }); }
comptime { @export(&Pair.__init__, .{ .name = "generic_field_storageQ_PairD___init__" }); }
comptime { @export(&Pair.second, .{ .name = "generic_field_storageQ_PairD_second" }); }
comptime { @export(&Pair.__serialize__, .{ .name = "generic_field_storageQ_PairD___serialize__" }); }
comptime { @export(&Pair.__deserialize__, .{ .name = "generic_field_storageQ_PairD___deserialize__" }); }
comptime { @export(&Pair.new, .{ .name = "generic_field_storageQ_PairG_new" }); }
comptime { @export(&Pair.methods, .{ .name = "generic_field_storageQ_PairG_methods" }); }
comptime { @export(&Flags.__get_attr__, .{ .name = "generic_field_storageQ_FlagsD___get_attr__" }); }
comptime { @export(&Flags.G_init, .{ .name = "generic_field_storageQ_FlagsG_init" }); }
comptime { @export(&Flags.__init__, .{ .name = "generic_field_storageQ_FlagsD___init__" }); }
comptime { @export(&Flags.both, .{ .name = "generic_field_storageQ_FlagsD_both" }); }
comptime { @export(&Flags.__serialize__, .{ .name = "generic_field_storageQ_FlagsD___serialize__" }); }
comptime { @export(&Flags.__deserialize__, .{ .name = "generic_field_storageQ_FlagsD___deserialize__" }); }
comptime { @export(&Flags.new, .{ .name = "generic_field_storageQ_FlagsG_new" }); }
comptime { @export(&Flags.methods, .{ .name = "generic_field_storageQ_FlagsG_methods" }); }
comptime { @export(&done, .{ .name = "generic_field_storageQ_done$" }); }
comptime { @export(&__init__, .{ .name = "generic_field_storageQ___init__" }); }
