const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");

const Base = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Base) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Base, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Base, ?*rt.State) callconv(.c) ?*Base,
        __get_attr__: ?*const fn (?*Base, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Base) callconv(.c) ?*rt.NoneType,
        cmp: ?*const fn (?*Base, rt.Word) callconv(.c) bool,
        bump: ?*const fn (?*Base, rt.Word) callconv(.c) rt.Word,
        fwd: ?*const fn (?*Base, rt.Word) callconv(.c) rt.Word,
    };

    fn __get_attr__(_: ?*Base, _: ?*B.str) callconv(.c) ?*B.value {
        return null;
    }

    fn G_init(_: ?*Base) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(_: ?*Base) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn cmp(_: ?*Base, _: rt.Word) callconv(.c) bool {
        return true;
    }

    fn bump(_: ?*Base, x: rt.Word) callconv(.c) rt.Word {
        return x;
    }

    fn fwd(_: ?*Base, x: rt.Word) callconv(.c) rt.Word {
        return x;
    }

    fn __serialize__(_: ?*Base, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*Base, state: ?*rt.State) callconv(.c) ?*Base {
        const self: ?*Base = self0 orelse create: {
            const new_: ?*Base = rt.new(Base, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    fn new() callconv(.c) ?*Base {
        const tmp: ?*Base = @ptrCast(rt.new(Base, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Deriv = extern struct {
    class: *Class,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Deriv) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Deriv, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Deriv, ?*rt.State) callconv(.c) ?*Deriv,
        __get_attr__: ?*const fn (?*Deriv, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Deriv) callconv(.c) ?*rt.NoneType,
        cmp: ?*const fn (?*Deriv, ?*B.int) callconv(.c) bool,
        bump: ?*const fn (?*Deriv, ?*B.int) callconv(.c) ?*B.int,
        fwd: ?*const fn (?*Deriv, ?*B.int) callconv(.c) ?*B.int,
    };

    fn __init__(G_1p: ?*Deriv) callconv(.c) ?*rt.NoneType {
        _ = Base.methods.__init__.?(@ptrCast(@alignCast(G_1p)));
        return null;
    }

    fn __get_attr__(_: ?*Deriv, _: ?*B.str) callconv(.c) ?*B.value {
        return null;
    }

    fn G_init(self: ?*Deriv) callconv(.c) ?*rt.NoneType {
        _ = Base.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn cmp(_: ?*Deriv, x: ?*B.int) callconv(.c) bool {
        const N_tmp: bool = x.?.val > 3;
        return N_tmp;
    }

    fn bump(_: ?*Deriv, xD_boxed: ?*B.int) callconv(.c) ?*B.int {
        var x: i64 = xD_boxed.?.val;
        x = x +% 1;
        return B.int.box(x);
    }

    fn fwd(self: ?*Deriv, x: ?*B.int) callconv(.c) ?*B.int {
        const N_1tmp: i64 = rt.unbox(B.int, self.?.class.bump.?(self, x));
        return B.int.box(N_1tmp);
    }

    fn __serialize__(_: ?*Deriv, _: ?*rt.State) callconv(.c) void {
    }

    fn __deserialize__(self0: ?*Deriv, state: ?*rt.State) callconv(.c) ?*Deriv {
        const self: ?*Deriv = self0 orelse create: {
            const new_: ?*Deriv = rt.new(Deriv, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        return self;
    }

    fn new() callconv(.c) ?*Deriv {
        const tmp: ?*Deriv = @ptrCast(rt.new(Deriv, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

var done: c_int = 0;

fn __init__() callconv(.c) void {
    if (done != 0) return;
    done = 1;
    {
        Base.methods.class.name = "boxparamQ_Base";
        Base.methods.class.superclass = &B.object.methods.class;
        if (Base.methods.class.descriptor == 0) Base.methods.class.descriptor = rt.descriptor(Base);
        Base.methods.__get_attr__ = @ptrCast(&Base.__get_attr__);
        Base.methods.G_init = @ptrCast(&Base.G_init);
        Base.methods.__init__ = @ptrCast(&Base.__init__);
        Base.methods.cmp = @ptrCast(&Base.cmp);
        Base.methods.bump = @ptrCast(&Base.bump);
        Base.methods.fwd = @ptrCast(&Base.fwd);
        Base.methods.__serialize__ = @ptrCast(&Base.__serialize__);
        Base.methods.__deserialize__ = @ptrCast(&Base.__deserialize__);
        rt.register(&Base.methods);
    }
    Deriv.methods.class.name = "boxparamQ_Deriv";
    Deriv.methods.class.superclass = &Base.methods.class;
    if (Deriv.methods.class.descriptor == 0) Deriv.methods.class.descriptor = rt.descriptor(Deriv);
    Deriv.methods.__init__ = @ptrCast(&Deriv.__init__);
    Deriv.methods.__get_attr__ = @ptrCast(&Deriv.__get_attr__);
    Deriv.methods.G_init = @ptrCast(&Deriv.G_init);
    Deriv.methods.cmp = @ptrCast(&Deriv.cmp);
    Deriv.methods.bump = @ptrCast(&Deriv.bump);
    Deriv.methods.fwd = @ptrCast(&Deriv.fwd);
    Deriv.methods.__serialize__ = @ptrCast(&Deriv.__serialize__);
    Deriv.methods.__deserialize__ = @ptrCast(&Deriv.__deserialize__);
    rt.register(&Deriv.methods);
}

comptime { @export(&Base.__get_attr__, .{ .name = "boxparamQ_BaseD___get_attr__" }); }
comptime { @export(&Base.G_init, .{ .name = "boxparamQ_BaseG_init" }); }
comptime { @export(&Base.__init__, .{ .name = "boxparamQ_BaseD___init__" }); }
comptime { @export(&Base.cmp, .{ .name = "boxparamQ_BaseD_cmp" }); }
comptime { @export(&Base.bump, .{ .name = "boxparamQ_BaseD_bump" }); }
comptime { @export(&Base.fwd, .{ .name = "boxparamQ_BaseD_fwd" }); }
comptime { @export(&Base.__serialize__, .{ .name = "boxparamQ_BaseD___serialize__" }); }
comptime { @export(&Base.__deserialize__, .{ .name = "boxparamQ_BaseD___deserialize__" }); }
comptime { @export(&Base.new, .{ .name = "boxparamQ_BaseG_new" }); }
comptime { @export(&Base.methods, .{ .name = "boxparamQ_BaseG_methods" }); }
comptime { @export(&Deriv.__init__, .{ .name = "boxparamQ_DerivD___init__" }); }
comptime { @export(&Deriv.__get_attr__, .{ .name = "boxparamQ_DerivD___get_attr__" }); }
comptime { @export(&Deriv.G_init, .{ .name = "boxparamQ_DerivG_init" }); }
comptime { @export(&Deriv.cmp, .{ .name = "boxparamQ_DerivD_cmp" }); }
comptime { @export(&Deriv.bump, .{ .name = "boxparamQ_DerivD_bump" }); }
comptime { @export(&Deriv.fwd, .{ .name = "boxparamQ_DerivD_fwd" }); }
comptime { @export(&Deriv.__serialize__, .{ .name = "boxparamQ_DerivD___serialize__" }); }
comptime { @export(&Deriv.__deserialize__, .{ .name = "boxparamQ_DerivD___deserialize__" }); }
comptime { @export(&Deriv.new, .{ .name = "boxparamQ_DerivG_new" }); }
comptime { @export(&Deriv.methods, .{ .name = "boxparamQ_DerivG_methods" }); }
comptime { @export(&done, .{ .name = "boxparamQ_done$" }); }
comptime { @export(&__init__, .{ .name = "boxparamQ___init__" }); }
