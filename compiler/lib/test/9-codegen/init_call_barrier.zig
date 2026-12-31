const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");
const L_2Cont = rt.Cont_R1;
const L_5Cont = rt.Cont_R1;
const L_6Cont = rt.Cont_R2;
const L_8Cont = rt.Cont_R1;

fn step(C_cont: ?*rt.Cont) callconv(.c) rt.R {
    return rt.R_CONT(C_cont, null);
}

fn L_1C_1cont(C_cont: ?*rt.Cont, _: ?*rt.NoneType) callconv(.c) rt.R {
    return rt.R_CONT(C_cont, null);
}

fn L_2ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_2Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*rt.NoneType = @ptrCast(@alignCast(result));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[0]));
    return L_1C_1cont(C_cont, G_1);
}

fn L_2ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_2ContG_methods, self, state);
}

var L_2ContG_methods: rt.ContClass = undefined;

fn L_4C_5cont(C_cont: ?*rt.Cont, _: ?*rt.NoneType) callconv(.c) rt.R {
    return rt.R_CONT(C_cont, null);
}

fn L_5ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_5Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*rt.NoneType = @ptrCast(@alignCast(result));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[0]));
    return L_4C_5cont(C_cont, G_1);
}

fn L_5ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_5ContG_methods, self, state);
}

var L_5ContG_methods: rt.ContClass = undefined;

fn L_3C_3cont(C_cont: ?*rt.Cont, self: ?*Later, _: ?*rt.NoneType) callconv(.c) rt.R {
    return Base.methods.__init__.?(rt.wbarObject(Base, self), @ptrCast(@alignCast(rt.SKIPRES(rt.closure(L_5Cont, &L_5ContG_methods.methods, .{ C_cont })))));
}

fn L_6ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_6Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*rt.NoneType = @ptrCast(@alignCast(result));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[0]));
    const self: ?*Later = @ptrCast(@alignCast(L_self.?.refs[1]));
    return L_3C_3cont(C_cont, self, G_1);
}

fn L_6ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_6ContG_methods, self, state);
}

var L_6ContG_methods: rt.ContClass = undefined;

const Base = extern struct {
    class: *Class,
    items: ?*B.list,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Base, ?*rt.Cont) callconv(.c) rt.R,
        __serialize__: ?*const fn (?*Base, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Base, ?*rt.State) callconv(.c) ?*Base,
        __get_attr__: ?*const fn (?*Base, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Base) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Base, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "items")) {
            return @ptrCast(@alignCast(self.?.items));
        }
        return null;
    }

    fn G_init(_: ?*Base) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Base, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        self.?.items = rt.newList(&.{ B.int.box(1) });
        return rt.R_CONT(C_cont, null);
    }

    fn __serialize__(self: ?*Base, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.items, state);
    }

    fn __deserialize__(self0: ?*Base, state: ?*rt.State) callconv(.c) ?*Base {
        const self: ?*Base = self0 orelse create: {
            const new_: ?*Base = rt.new(Base, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.items, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*rt.Cont) callconv(.c) rt.R {
        const tmp: ?*Base = @ptrCast(rt.new(Base, &methods));
        _ = methods.G_init.?(tmp);
        return methods.__init__.?(tmp, rt.CONSTCONT(tmp, G_1));
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Derived = extern struct {
    class: *Class,
    items: ?*B.list,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Derived, ?*rt.Cont) callconv(.c) rt.R,
        __serialize__: ?*const fn (?*Derived, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Derived, ?*rt.State) callconv(.c) ?*Derived,
        __get_attr__: ?*const fn (?*Derived, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Derived) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Derived, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "items")) {
            return @ptrCast(@alignCast(self.?.items));
        }
        return null;
    }

    fn G_init(self: ?*Derived) callconv(.c) ?*rt.NoneType {
        _ = Base.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*Derived, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        return Base.methods.__init__.?(@ptrCast(@alignCast(self)), @ptrCast(@alignCast(rt.SKIPRES(rt.closure(L_2Cont, &L_2ContG_methods.methods, .{ C_cont })))));
    }

    fn __serialize__(self: ?*Derived, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.items, state);
    }

    fn __deserialize__(self0: ?*Derived, state: ?*rt.State) callconv(.c) ?*Derived {
        const self: ?*Derived = self0 orelse create: {
            const new_: ?*Derived = rt.new(Derived, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.items, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*rt.Cont) callconv(.c) rt.R {
        const tmp: ?*Derived = @ptrCast(rt.new(Derived, &methods));
        _ = methods.G_init.?(tmp);
        return methods.__init__.?(tmp, rt.CONSTCONT(tmp, G_1));
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Later = extern struct {
    class: *Class,
    items: ?*B.list,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Later, ?*rt.Cont) callconv(.c) rt.R,
        __serialize__: ?*const fn (?*Later, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Later, ?*rt.State) callconv(.c) ?*Later,
        __get_attr__: ?*const fn (?*Later, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Later) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Later, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "items")) {
            return @ptrCast(@alignCast(self.?.items));
        }
        return null;
    }

    fn G_init(self: ?*Later) callconv(.c) ?*rt.NoneType {
        _ = Base.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*Later, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        return step(@ptrCast(@alignCast(rt.SKIPRES(rt.closure(L_6Cont, &L_6ContG_methods.methods, .{ C_cont, self })))));
    }

    fn __serialize__(self: ?*Later, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.items, state);
    }

    fn __deserialize__(self0: ?*Later, state: ?*rt.State) callconv(.c) ?*Later {
        const self: ?*Later = self0 orelse create: {
            const new_: ?*Later = rt.new(Later, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.items, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*rt.Cont) callconv(.c) rt.R {
        const tmp: ?*Later = @ptrCast(rt.new(Later, &methods));
        _ = methods.G_init.?(tmp);
        return methods.__init__.?(tmp, rt.CONSTCONT(tmp, G_1));
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Renew = extern struct {
    class: *Class,
    items: ?*rt.NoneType,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Base) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Renew, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Renew, ?*rt.State) callconv(.c) ?*Renew,
        __get_attr__: ?*const fn (?*Renew, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Renew) callconv(.c) ?*rt.NoneType,
        hook: ?*const fn (?*Renew) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Renew, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "items")) {
            return @ptrCast(@alignCast(self.?.items));
        }
        return null;
    }

    fn G_init(_: ?*Renew) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(b: ?*Base) callconv(.c) ?*rt.NoneType {
        rt.store(&b.?.items, rt.newList(&.{ B.int.box(3) }));
        return null;
    }

    fn __serialize__(self: ?*Renew, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.items, state);
    }

    fn __deserialize__(self0: ?*Renew, state: ?*rt.State) callconv(.c) ?*Renew {
        const self: ?*Renew = self0 orelse create: {
            const new_: ?*Renew = rt.new(Renew, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.items, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_7C_7cont(C_cont: ?*rt.Cont, _: ?*rt.NoneType) callconv(.c) rt.R {
    return rt.R_CONT(C_cont, null);
}

fn L_8ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_8Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*rt.NoneType = @ptrCast(@alignCast(result));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[0]));
    return L_7C_7cont(C_cont, G_1);
}

fn L_8ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_8ContG_methods, self, state);
}

var L_8ContG_methods: rt.ContClass = undefined;

fn reinit(C_cont: ?*rt.Cont, b: ?*Base) callconv(.c) rt.R {
    return Base.methods.__init__.?(rt.wbarObject(Base, b), @ptrCast(@alignCast(rt.SKIPRES(rt.closure(L_8Cont, &L_8ContG_methods.methods, .{ C_cont })))));
}

fn renew(b: ?*Base) callconv(.c) ?*rt.NoneType {
    _ = Renew.methods.__init__.?(b);
    return null;
}

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(2320);
    if (done != 0) return;
    done = 1;
    rt.cont_class_init(&L_2ContG_methods, @constCast("init_call_barrierQ_L_2Cont"), rt.shape("$Cont_R1"), &L_2ContD___call__, &L_2ContD___deserialize__);
    if (L_2ContG_methods.methods.class.descriptor == 0) L_2ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R1);
    rt.cont_class_init(&L_5ContG_methods, @constCast("init_call_barrierQ_L_5Cont"), rt.shape("$Cont_R1"), &L_5ContD___call__, &L_5ContD___deserialize__);
    if (L_5ContG_methods.methods.class.descriptor == 0) L_5ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R1);
    rt.cont_class_init(&L_6ContG_methods, @constCast("init_call_barrierQ_L_6Cont"), rt.shape("$Cont_R2"), &L_6ContD___call__, &L_6ContD___deserialize__);
    if (L_6ContG_methods.methods.class.descriptor == 0) L_6ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R2);
    {
        Base.methods.class.name = "init_call_barrierQ_Base";
        Base.methods.class.superclass = &B.object.methods.class;
        if (Base.methods.class.descriptor == 0) Base.methods.class.descriptor = rt.descriptor(Base);
        Base.methods.__get_attr__ = @ptrCast(&Base.__get_attr__);
        Base.methods.G_init = @ptrCast(&Base.G_init);
        Base.methods.__init__ = @ptrCast(&Base.__init__);
        Base.methods.__serialize__ = @ptrCast(&Base.__serialize__);
        Base.methods.__deserialize__ = @ptrCast(&Base.__deserialize__);
        rt.register(&Base.methods);
    }
    {
        Derived.methods.class.name = "init_call_barrierQ_Derived";
        Derived.methods.class.superclass = &Base.methods.class;
        if (Derived.methods.class.descriptor == 0) Derived.methods.class.descriptor = rt.descriptor(Derived);
        Derived.methods.__get_attr__ = @ptrCast(&Derived.__get_attr__);
        Derived.methods.G_init = @ptrCast(&Derived.G_init);
        Derived.methods.__init__ = @ptrCast(&Derived.__init__);
        Derived.methods.__serialize__ = @ptrCast(&Derived.__serialize__);
        Derived.methods.__deserialize__ = @ptrCast(&Derived.__deserialize__);
        rt.register(&Derived.methods);
    }
    {
        Later.methods.class.name = "init_call_barrierQ_Later";
        Later.methods.class.superclass = &Base.methods.class;
        if (Later.methods.class.descriptor == 0) Later.methods.class.descriptor = rt.descriptor(Later);
        Later.methods.__get_attr__ = @ptrCast(&Later.__get_attr__);
        Later.methods.G_init = @ptrCast(&Later.G_init);
        Later.methods.__init__ = @ptrCast(&Later.__init__);
        Later.methods.__serialize__ = @ptrCast(&Later.__serialize__);
        Later.methods.__deserialize__ = @ptrCast(&Later.__deserialize__);
        rt.register(&Later.methods);
    }
    {
        Renew.methods.class.name = "init_call_barrierQ_Renew";
        Renew.methods.class.superclass = &B.object.methods.class;
        if (Renew.methods.class.descriptor == 0) Renew.methods.class.descriptor = rt.descriptor(Renew);
        Renew.methods.__get_attr__ = @ptrCast(&Renew.__get_attr__);
        Renew.methods.G_init = @ptrCast(&Renew.G_init);
        Renew.methods.__init__ = @ptrCast(&Renew.__init__);
        Renew.methods.__serialize__ = @ptrCast(&Renew.__serialize__);
        Renew.methods.__deserialize__ = @ptrCast(&Renew.__deserialize__);
        rt.register(&Renew.methods);
    }
    rt.cont_class_init(&L_8ContG_methods, @constCast("init_call_barrierQ_L_8Cont"), rt.shape("$Cont_R1"), &L_8ContD___call__, &L_8ContD___deserialize__);
    if (L_8ContG_methods.methods.class.descriptor == 0) L_8ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R1);
}

comptime { @export(&step, .{ .name = "init_call_barrierQ_step" }); }
comptime { @export(&L_1C_1cont, .{ .name = "init_call_barrierQ_L_1C_1cont" }); }
comptime { @export(&L_2ContD___call__, .{ .name = "init_call_barrierQ_L_2ContD___call__" }); }
comptime { @export(&L_2ContD___deserialize__, .{ .name = "init_call_barrierQ_L_2ContD___deserialize__" }); }
comptime { @export(&L_2ContG_methods, .{ .name = "init_call_barrierQ_L_2ContG_methods" }); }
comptime { @export(&L_4C_5cont, .{ .name = "init_call_barrierQ_L_4C_5cont" }); }
comptime { @export(&L_5ContD___call__, .{ .name = "init_call_barrierQ_L_5ContD___call__" }); }
comptime { @export(&L_5ContD___deserialize__, .{ .name = "init_call_barrierQ_L_5ContD___deserialize__" }); }
comptime { @export(&L_5ContG_methods, .{ .name = "init_call_barrierQ_L_5ContG_methods" }); }
comptime { @export(&L_3C_3cont, .{ .name = "init_call_barrierQ_L_3C_3cont" }); }
comptime { @export(&L_6ContD___call__, .{ .name = "init_call_barrierQ_L_6ContD___call__" }); }
comptime { @export(&L_6ContD___deserialize__, .{ .name = "init_call_barrierQ_L_6ContD___deserialize__" }); }
comptime { @export(&L_6ContG_methods, .{ .name = "init_call_barrierQ_L_6ContG_methods" }); }
comptime { @export(&Base.__get_attr__, .{ .name = "init_call_barrierQ_BaseD___get_attr__" }); }
comptime { @export(&Base.G_init, .{ .name = "init_call_barrierQ_BaseG_init" }); }
comptime { @export(&Base.__init__, .{ .name = "init_call_barrierQ_BaseD___init__" }); }
comptime { @export(&Base.__serialize__, .{ .name = "init_call_barrierQ_BaseD___serialize__" }); }
comptime { @export(&Base.__deserialize__, .{ .name = "init_call_barrierQ_BaseD___deserialize__" }); }
comptime { @export(&Base.new, .{ .name = "init_call_barrierQ_BaseG_new" }); }
comptime { @export(&Base.methods, .{ .name = "init_call_barrierQ_BaseG_methods" }); }
comptime { @export(&Derived.__get_attr__, .{ .name = "init_call_barrierQ_DerivedD___get_attr__" }); }
comptime { @export(&Derived.G_init, .{ .name = "init_call_barrierQ_DerivedG_init" }); }
comptime { @export(&Derived.__init__, .{ .name = "init_call_barrierQ_DerivedD___init__" }); }
comptime { @export(&Derived.__serialize__, .{ .name = "init_call_barrierQ_DerivedD___serialize__" }); }
comptime { @export(&Derived.__deserialize__, .{ .name = "init_call_barrierQ_DerivedD___deserialize__" }); }
comptime { @export(&Derived.new, .{ .name = "init_call_barrierQ_DerivedG_new" }); }
comptime { @export(&Derived.methods, .{ .name = "init_call_barrierQ_DerivedG_methods" }); }
comptime { @export(&Later.__get_attr__, .{ .name = "init_call_barrierQ_LaterD___get_attr__" }); }
comptime { @export(&Later.G_init, .{ .name = "init_call_barrierQ_LaterG_init" }); }
comptime { @export(&Later.__init__, .{ .name = "init_call_barrierQ_LaterD___init__" }); }
comptime { @export(&Later.__serialize__, .{ .name = "init_call_barrierQ_LaterD___serialize__" }); }
comptime { @export(&Later.__deserialize__, .{ .name = "init_call_barrierQ_LaterD___deserialize__" }); }
comptime { @export(&Later.new, .{ .name = "init_call_barrierQ_LaterG_new" }); }
comptime { @export(&Later.methods, .{ .name = "init_call_barrierQ_LaterG_methods" }); }
comptime { @export(&Renew.__get_attr__, .{ .name = "init_call_barrierQ_RenewD___get_attr__" }); }
comptime { @export(&Renew.G_init, .{ .name = "init_call_barrierQ_RenewG_init" }); }
comptime { @export(&Renew.__init__, .{ .name = "init_call_barrierQ_RenewD___init__" }); }
comptime { @export(&Renew.__serialize__, .{ .name = "init_call_barrierQ_RenewD___serialize__" }); }
comptime { @export(&Renew.__deserialize__, .{ .name = "init_call_barrierQ_RenewD___deserialize__" }); }
comptime { @export(&Renew.methods, .{ .name = "init_call_barrierQ_RenewG_methods" }); }
comptime { @export(&L_7C_7cont, .{ .name = "init_call_barrierQ_L_7C_7cont" }); }
comptime { @export(&L_8ContD___call__, .{ .name = "init_call_barrierQ_L_8ContD___call__" }); }
comptime { @export(&L_8ContD___deserialize__, .{ .name = "init_call_barrierQ_L_8ContD___deserialize__" }); }
comptime { @export(&L_8ContG_methods, .{ .name = "init_call_barrierQ_L_8ContG_methods" }); }
comptime { @export(&reinit, .{ .name = "init_call_barrierQ_reinit" }); }
comptime { @export(&renew, .{ .name = "init_call_barrierQ_renew" }); }
comptime { @export(&done, .{ .name = "init_call_barrierQ_done$" }); }
comptime { @export(&__init__, .{ .name = "init_call_barrierQ___init__" }); }
