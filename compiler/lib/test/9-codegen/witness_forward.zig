const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");

const PA = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*PA) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*PA, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*PA, ?*rt.State) callconv(.c) ?*PA,
        same: ?*const fn (?*PA, rt.Word, rt.Word) callconv(.c) bool,
        total: ?*const fn (?*PA, rt.Word) callconv(.c) i64,
    };

    fn __init__(_: ?*PA) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __serialize__(_: ?*PA, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*PA, state: ?*rt.State) callconv(.c) ?*PA {
        const self: ?*PA = self0 orelse create: {
            const new_: ?*PA = rt.new(PA, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const PB = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*PB) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*PB, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*PB, ?*rt.State) callconv(.c) ?*PB,
        same: ?*const fn (?*PB, rt.Word, rt.Word) callconv(.c) bool,
        total: ?*const fn (?*PB, rt.Word) callconv(.c) i64,
        beta: ?*const fn (?*PB, rt.Word) callconv(.c) i64,
    };

    fn __init__(W_self: ?*PB) callconv(.c) ?*rt.NoneType {
        _ = PA.methods.__init__.?(@ptrCast(@alignCast(W_self)));
        return null;
    }

    fn __serialize__(_: ?*PB, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*PB, state: ?*rt.State) callconv(.c) ?*PB {
        const self: ?*PB = self0 orelse create: {
            const new_: ?*PB = rt.new(PB, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const PC = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*PC) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*PC, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*PC, ?*rt.State) callconv(.c) ?*PC,
        same: ?*const fn (?*PC, rt.Word, rt.Word) callconv(.c) bool,
        total: ?*const fn (?*PC, rt.Word) callconv(.c) i64,
        gamma: ?*const fn (?*PC, rt.Word) callconv(.c) i64,
    };

    fn __init__(W_self: ?*PC) callconv(.c) ?*rt.NoneType {
        _ = PA.methods.__init__.?(@ptrCast(@alignCast(W_self)));
        return null;
    }

    fn __serialize__(_: ?*PC, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*PC, state: ?*rt.State) callconv(.c) ?*PC {
        const self: ?*PC = self0 orelse create: {
            const new_: ?*PC = rt.new(PC, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Thing = extern struct {
    class: *Class,
    n: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Thing, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Thing, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Thing, ?*rt.State) callconv(.c) ?*Thing,
        __get_attr__: ?*const fn (?*Thing, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Thing) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Thing, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "n")) {
            return @ptrCast(@alignCast(B.int.box(self.?.n)));
        }
        return null;
    }

    fn G_init(_: ?*Thing) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Thing, n: i64) callconv(.c) ?*rt.NoneType {
        self.?.n = n;
        return null;
    }

    fn __serialize__(self: ?*Thing, state: ?*rt.State) callconv(.c) void {
        rt.serializeRaw(B.int, &self.?.n, state);
    }

    fn __deserialize__(self0: ?*Thing, state: ?*rt.State) callconv(.c) ?*Thing {
        const self: ?*Thing = self0 orelse create: {
            const new_: ?*Thing = rt.new(Thing, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.n = rt.deserializeRaw(B.int, state);
        return self;
    }

    fn new(G_1: i64) callconv(.c) ?*Thing {
        const tmp: ?*Thing = @ptrCast(rt.new(Thing, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const PBD_Thing = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*PBD_Thing) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*PBD_Thing, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*PBD_Thing, ?*rt.State) callconv(.c) ?*PBD_Thing,
        same: ?*const fn (?*PBD_Thing, ?*Thing, ?*Thing) callconv(.c) bool,
        total: ?*const fn (?*PBD_Thing, ?*Thing) callconv(.c) i64,
        beta: ?*const fn (?*PBD_Thing, ?*Thing) callconv(.c) i64,
    };

    fn __init__(W_self: ?*PBD_Thing) callconv(.c) ?*rt.NoneType {
        _ = PB.methods.__init__.?(@ptrCast(@alignCast(W_self)));
        return null;
    }

    fn same(_: ?*PBD_Thing, a: ?*Thing, b: ?*Thing) callconv(.c) bool {
        const N_tmp: bool = a.?.n == b.?.n;
        return N_tmp;
    }

    fn total(_: ?*PBD_Thing, self: ?*Thing) callconv(.c) i64 {
        return self.?.n;
    }

    fn beta(_: ?*PBD_Thing, _: ?*Thing) callconv(.c) i64 {
        const N_1tmp: i64 = 1;
        return N_1tmp;
    }

    fn __serialize__(_: ?*PBD_Thing, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*PBD_Thing, state: ?*rt.State) callconv(.c) ?*PBD_Thing {
        const self: ?*PBD_Thing = self0 orelse create: {
            const new_: ?*PBD_Thing = rt.new(PBD_Thing, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    fn new() callconv(.c) ?*PBD_Thing {
        const tmp: ?*PBD_Thing = @ptrCast(rt.new(PBD_Thing, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const PCD_Thing = extern struct {
    class: *Class,
    W_PA_34: ?*PA,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*PCD_Thing) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*PCD_Thing, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*PCD_Thing, ?*rt.State) callconv(.c) ?*PCD_Thing,
        same: ?*const fn (?*PCD_Thing, ?*Thing, ?*Thing) callconv(.c) bool,
        total: ?*const fn (?*PCD_Thing, ?*Thing) callconv(.c) i64,
        gamma: ?*const fn (?*PCD_Thing, ?*Thing) callconv(.c) i64,
    };

    fn __init__(W_self: ?*PCD_Thing) callconv(.c) ?*rt.NoneType {
        W_self.?.W_PA_34 = @ptrCast(@alignCast(PBD_Thing.new()));
        _ = PC.methods.__init__.?(@ptrCast(@alignCast(W_self)));
        return null;
    }

    fn gamma(_: ?*PCD_Thing, _: ?*Thing) callconv(.c) i64 {
        const N_2tmp: i64 = 2;
        return N_2tmp;
    }

    fn total(W_self: ?*PCD_Thing, G_1p: ?*Thing) callconv(.c) i64 {
        const N_3tmp: i64 = W_self.?.W_PA_34.?.class.total.?(W_self.?.W_PA_34, G_1p);
        return N_3tmp;
    }

    fn same(W_self: ?*PCD_Thing, G_1p: ?*Thing, G_2p: ?*Thing) callconv(.c) bool {
        const N_4tmp: bool = W_self.?.W_PA_34.?.class.same.?(W_self.?.W_PA_34, G_1p, G_2p);
        return N_4tmp;
    }

    fn __serialize__(self: ?*PCD_Thing, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.W_PA_34, state);
    }

    fn __deserialize__(self0: ?*PCD_Thing, state: ?*rt.State) callconv(.c) ?*PCD_Thing {
        const self: ?*PCD_Thing = self0 orelse create: {
            const new_: ?*PCD_Thing = rt.new(PCD_Thing, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.W_PA_34, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new() callconv(.c) ?*PCD_Thing {
        const tmp: ?*PCD_Thing = @ptrCast(rt.new(PCD_Thing, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(2140);
    if (done != 0) return;
    done = 1;
    {
        PA.methods.class.name = "witness_forwardQ_PA";
        PA.methods.class.superclass = &B.value.methods.class;
        if (PA.methods.class.descriptor == 0) PA.methods.class.descriptor = rt.descriptor(PA);
        PA.methods.__init__ = @ptrCast(&PA.__init__);
        PA.methods.__serialize__ = @ptrCast(&PA.__serialize__);
        PA.methods.__deserialize__ = @ptrCast(&PA.__deserialize__);
        rt.register(&PA.methods);
    }
    {
        PB.methods.class.name = "witness_forwardQ_PB";
        PB.methods.class.superclass = &PA.methods.class;
        if (PB.methods.class.descriptor == 0) PB.methods.class.descriptor = rt.descriptor(PB);
        PB.methods.__init__ = @ptrCast(&PB.__init__);
        PB.methods.__serialize__ = @ptrCast(&PB.__serialize__);
        PB.methods.__deserialize__ = @ptrCast(&PB.__deserialize__);
        rt.register(&PB.methods);
    }
    {
        PC.methods.class.name = "witness_forwardQ_PC";
        PC.methods.class.superclass = &PA.methods.class;
        if (PC.methods.class.descriptor == 0) PC.methods.class.descriptor = rt.descriptor(PC);
        PC.methods.__init__ = @ptrCast(&PC.__init__);
        PC.methods.__serialize__ = @ptrCast(&PC.__serialize__);
        PC.methods.__deserialize__ = @ptrCast(&PC.__deserialize__);
        rt.register(&PC.methods);
    }
    {
        Thing.methods.class.name = "witness_forwardQ_Thing";
        Thing.methods.class.superclass = &B.object.methods.class;
        if (Thing.methods.class.descriptor == 0) Thing.methods.class.descriptor = rt.descriptor(Thing);
        Thing.methods.__get_attr__ = @ptrCast(&Thing.__get_attr__);
        Thing.methods.G_init = @ptrCast(&Thing.G_init);
        Thing.methods.__init__ = @ptrCast(&Thing.__init__);
        Thing.methods.__serialize__ = @ptrCast(&Thing.__serialize__);
        Thing.methods.__deserialize__ = @ptrCast(&Thing.__deserialize__);
        rt.register(&Thing.methods);
    }
    {
        PBD_Thing.methods.class.name = "witness_forwardQ_PBD_Thing";
        PBD_Thing.methods.class.superclass = &PB.methods.class;
        if (PBD_Thing.methods.class.descriptor == 0) PBD_Thing.methods.class.descriptor = rt.descriptor(PBD_Thing);
        PBD_Thing.methods.__init__ = @ptrCast(&PBD_Thing.__init__);
        PBD_Thing.methods.same = @ptrCast(&PBD_Thing.same);
        PBD_Thing.methods.total = @ptrCast(&PBD_Thing.total);
        PBD_Thing.methods.beta = @ptrCast(&PBD_Thing.beta);
        PBD_Thing.methods.__serialize__ = @ptrCast(&PBD_Thing.__serialize__);
        PBD_Thing.methods.__deserialize__ = @ptrCast(&PBD_Thing.__deserialize__);
        rt.register(&PBD_Thing.methods);
    }
    PCD_Thing.methods.class.name = "witness_forwardQ_PCD_Thing";
    PCD_Thing.methods.class.superclass = &PC.methods.class;
    if (PCD_Thing.methods.class.descriptor == 0) PCD_Thing.methods.class.descriptor = rt.descriptor(PCD_Thing);
    PCD_Thing.methods.__init__ = @ptrCast(&PCD_Thing.__init__);
    PCD_Thing.methods.gamma = @ptrCast(&PCD_Thing.gamma);
    PCD_Thing.methods.total = @ptrCast(&PCD_Thing.total);
    PCD_Thing.methods.same = @ptrCast(&PCD_Thing.same);
    PCD_Thing.methods.__serialize__ = @ptrCast(&PCD_Thing.__serialize__);
    PCD_Thing.methods.__deserialize__ = @ptrCast(&PCD_Thing.__deserialize__);
    rt.register(&PCD_Thing.methods);
}

comptime { @export(&PA.__init__, .{ .name = "witness_forwardQ_PAD___init__" }); }
comptime { @export(&PA.__serialize__, .{ .name = "witness_forwardQ_PAD___serialize__" }); }
comptime { @export(&PA.__deserialize__, .{ .name = "witness_forwardQ_PAD___deserialize__" }); }
comptime { @export(&PA.methods, .{ .name = "witness_forwardQ_PAG_methods" }); }
comptime { @export(&PB.__init__, .{ .name = "witness_forwardQ_PBD___init__" }); }
comptime { @export(&PB.__serialize__, .{ .name = "witness_forwardQ_PBD___serialize__" }); }
comptime { @export(&PB.__deserialize__, .{ .name = "witness_forwardQ_PBD___deserialize__" }); }
comptime { @export(&PB.methods, .{ .name = "witness_forwardQ_PBG_methods" }); }
comptime { @export(&PC.__init__, .{ .name = "witness_forwardQ_PCD___init__" }); }
comptime { @export(&PC.__serialize__, .{ .name = "witness_forwardQ_PCD___serialize__" }); }
comptime { @export(&PC.__deserialize__, .{ .name = "witness_forwardQ_PCD___deserialize__" }); }
comptime { @export(&PC.methods, .{ .name = "witness_forwardQ_PCG_methods" }); }
comptime { @export(&Thing.__get_attr__, .{ .name = "witness_forwardQ_ThingD___get_attr__" }); }
comptime { @export(&Thing.G_init, .{ .name = "witness_forwardQ_ThingG_init" }); }
comptime { @export(&Thing.__init__, .{ .name = "witness_forwardQ_ThingD___init__" }); }
comptime { @export(&Thing.__serialize__, .{ .name = "witness_forwardQ_ThingD___serialize__" }); }
comptime { @export(&Thing.__deserialize__, .{ .name = "witness_forwardQ_ThingD___deserialize__" }); }
comptime { @export(&Thing.new, .{ .name = "witness_forwardQ_ThingG_new" }); }
comptime { @export(&Thing.methods, .{ .name = "witness_forwardQ_ThingG_methods" }); }
comptime { @export(&PBD_Thing.__init__, .{ .name = "witness_forwardQ_PBD_ThingD___init__" }); }
comptime { @export(&PBD_Thing.same, .{ .name = "witness_forwardQ_PBD_ThingD_same" }); }
comptime { @export(&PBD_Thing.total, .{ .name = "witness_forwardQ_PBD_ThingD_total" }); }
comptime { @export(&PBD_Thing.beta, .{ .name = "witness_forwardQ_PBD_ThingD_beta" }); }
comptime { @export(&PBD_Thing.__serialize__, .{ .name = "witness_forwardQ_PBD_ThingD___serialize__" }); }
comptime { @export(&PBD_Thing.__deserialize__, .{ .name = "witness_forwardQ_PBD_ThingD___deserialize__" }); }
comptime { @export(&PBD_Thing.new, .{ .name = "witness_forwardQ_PBD_ThingG_new" }); }
comptime { @export(&PBD_Thing.methods, .{ .name = "witness_forwardQ_PBD_ThingG_methods" }); }
comptime { @export(&PCD_Thing.__init__, .{ .name = "witness_forwardQ_PCD_ThingD___init__" }); }
comptime { @export(&PCD_Thing.gamma, .{ .name = "witness_forwardQ_PCD_ThingD_gamma" }); }
comptime { @export(&PCD_Thing.total, .{ .name = "witness_forwardQ_PCD_ThingD_total" }); }
comptime { @export(&PCD_Thing.same, .{ .name = "witness_forwardQ_PCD_ThingD_same" }); }
comptime { @export(&PCD_Thing.__serialize__, .{ .name = "witness_forwardQ_PCD_ThingD___serialize__" }); }
comptime { @export(&PCD_Thing.__deserialize__, .{ .name = "witness_forwardQ_PCD_ThingD___deserialize__" }); }
comptime { @export(&PCD_Thing.new, .{ .name = "witness_forwardQ_PCD_ThingG_new" }); }
comptime { @export(&PCD_Thing.methods, .{ .name = "witness_forwardQ_PCD_ThingG_methods" }); }
comptime { @export(&done, .{ .name = "witness_forwardQ_done$" }); }
comptime { @export(&__init__, .{ .name = "witness_forwardQ___init__" }); }
