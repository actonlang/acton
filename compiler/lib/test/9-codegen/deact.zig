const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");
const L_2Cont = rt.Cont_R2;
const L_4Cont = rt.Cont_R2;
const L_6action = rt.Action_R1;
const L_7proc = rt.Proc0_R2;
const L_8proc = rt.Proc0_R2;
const L_10proc = rt.Proc0_R1;
const L_12proc = rt.Proc0_R1;
const L_15action = rt.Action_R1;
const L_17action = rt.Action_R1;
const L_21Cont = rt.Cont_R5;
const L_22proc = rt.Proc0_R1;
var W_348module: ?*B.ShowD_str = null;
var W_349module: ?*rt.ShowTuple = null;
var W_1module: ?*B.ShowD_int = null;
var W_Apa_550: ?*B.Show = null;
var W_445module: ?*rt.ShowTuple = null;

fn L_1C_2cont(cb: ?*rt.action, C_cont: ?*rt.Cont, C_3res: i64) callconv(.c) rt.R {
    const C_1pre: i64 = C_3res;
    const v: i64 = C_1pre;
    const m: ?*B.Msg = @ptrCast(@alignCast(@as(*const fn (rt.Word, ?*B.int) callconv(.c) ?*B.Msg, @ptrCast(rt.classOf(rt.actionG_class, cb).__asyn__))(cb, B.int.box(2))));
    _ = &m;
    const N_1tmp: i64 = v *% 10;
    return rt.R_CONT(C_cont, B.int.box(N_1tmp));
}

fn L_2ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_2Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*B.int = @ptrCast(@alignCast(result));
    const cb: ?*rt.action = @ptrCast(@alignCast(L_self.?.refs[0]));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[1]));
    return L_1C_2cont(cb, C_cont, rt.unbox(B.int, G_1));
}

fn L_2ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_2ContG_methods, self, state);
}

var L_2ContG_methods: rt.ContClass = undefined;

fn L_3C_4cont(W_Apa_191: ?*B.Show, C_cont: ?*rt.Cont, _: ?*rt.NoneType) callconv(.c) rt.R {
    _ = B.print(W_Apa_191, rt.newTuple(&.{ rt.str("Apa") }), rt.str(" "), rt.str("\x0a"), false, false);
    return rt.R_CONT(C_cont, null);
}

fn L_4ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_4Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*rt.NoneType = @ptrCast(@alignCast(result));
    const W_Apa_191: ?*B.Show = @ptrCast(@alignCast(L_self.?.refs[0]));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[1]));
    return L_3C_4cont(W_Apa_191, C_cont, G_1);
}

fn L_4ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_4ContG_methods, self, state);
}

var L_4ContG_methods: rt.ContClass = undefined;

fn L_6actionD___asyn__(closure_: *rt.action, arg1: rt.Word) callconv(.c) ?*B.Msg {
    const L_self: ?*L_6action = @ptrCast(@alignCast(closure_));
    const G_1: ?*B.int = @ptrCast(@alignCast(arg1));
    const L_5obj: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[0]));
    return @as(?*B.Msg, @ptrCast(@alignCast(L_5obj.?.class.notice.?(L_5obj, rt.unbox(B.int, G_1)))));
}

fn L_6actionD___deserialize__(self: ?*rt.action, state: ?*rt.State) callconv(.c) *rt.action {
    return rt.action_r1_restore(&L_6actionG_methods, self, state);
}

var L_6actionG_methods: rt.Action1G_class = undefined;

fn L_7procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_7proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[0]));
    const cb: ?*rt.action = @ptrCast(@alignCast(L_self.?.refs[1]));
    return self.?.class.setupG_local.?(self, C_cont, cb);
}

fn L_7procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_7procG_methods, self, state);
}

var L_7procG_methods: rt.Proc0Class = undefined;

fn L_8procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_8proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[0]));
    const cb: ?*rt.action = @ptrCast(@alignCast(L_self.?.refs[1]));
    return self.?.class.computeG_local.?(self, C_cont, cb);
}

fn L_8procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_8procG_methods, self, state);
}

var L_8procG_methods: rt.Proc0Class = undefined;

const L_9proc = extern struct {
    class: *Class,
    self: ?*Apa,
    i: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_9proc, ?*Apa, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_9proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_9proc, ?*rt.State) callconv(.c) ?*L_9proc,
        __call__: ?*const fn (?*L_9proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_9proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Apa = L_self.?.self;
        const i: i64 = L_self.?.i;
        return self.?.class.noticeG_local.?(self, C_cont, i);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_9proc, "self"), .size = @sizeOf(@FieldType(L_9proc, "self")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_9proc, "i"), .size = @sizeOf(@FieldType(L_9proc, "i")), .class_id = rt.I64_ID },
    };

    const layout = rt.closureLayout(L_9proc, &methods, &L_9proc.fields);

    fn __serialize__(self: ?*L_9proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_9proc.layout, state);
    }

    fn __deserialize__(self: ?*L_9proc, state: ?*rt.State) callconv(.c) ?*L_9proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_9proc.layout, state)));
    }

    fn new(G_1: ?*Apa, G_2: i64) callconv(.c) ?*L_9proc {
        const tmp: ?*L_9proc = @ptrCast(rt.new(L_9proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.i = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_10procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_10proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[0]));
    return self.?.class.__startup__G_local.?(self, C_cont);
}

fn L_10procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_10procG_methods, self, state);
}

var L_10procG_methods: rt.Proc0Class = undefined;

const L_11proc = extern struct {
    class: *Class,
    self: ?*Bepa,
    i: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_11proc, ?*Bepa, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_11proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_11proc, ?*rt.State) callconv(.c) ?*L_11proc,
        __call__: ?*const fn (?*L_11proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_11proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Bepa = L_self.?.self;
        const i: i64 = L_self.?.i;
        return self.?.class.callbackG_local.?(self, C_cont, i);
    }

    comptime {
        if (@offsetOf(L_11proc, "self") != @offsetOf(L_9proc, "self") or @sizeOf(@FieldType(L_11proc, "self")) != @sizeOf(@FieldType(L_9proc, "self"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_11proc, "i") != @offsetOf(L_9proc, "i") or @sizeOf(@FieldType(L_11proc, "i")) != @sizeOf(@FieldType(L_9proc, "i"))) @compileError("Closure capture layout mismatch");
    }

    const layout = rt.closureLayout(L_11proc, &methods, &L_9proc.fields);

    fn __serialize__(self: ?*L_11proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_11proc.layout, state);
    }

    fn __deserialize__(self: ?*L_11proc, state: ?*rt.State) callconv(.c) ?*L_11proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_11proc.layout, state)));
    }

    fn new(G_1: ?*Bepa, G_2: i64) callconv(.c) ?*L_11proc {
        const tmp: ?*L_11proc = @ptrCast(rt.new(L_11proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.i = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_12procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_12proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*Bepa = @ptrCast(@alignCast(L_self.?.refs[0]));
    return self.?.class.__startup__G_local.?(self, C_cont);
}

fn L_12procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_12procG_methods, self, state);
}

var L_12procG_methods: rt.Proc0Class = undefined;

fn L_13myproc(W_Apa_455: ?*B.Show, self: ?*main, C_cont: ?*rt.Cont, i: i64) callconv(.c) rt.R {
    _ = B.print(W_Apa_455, rt.newTuple(&.{ rt.str("myproc"), B.int.box(i) }), rt.str(" "), rt.str("\x0a"), false, false);
    if (i == 2) {
        _ = self.?.mainD_deactD_envG_capture.?.class.exit.?(self.?.mainD_deactD_envG_capture, 0);
    }
    return rt.R_CONT(C_cont, B.int.box(i));
}

fn L_15actionD___asyn__(closure_: *rt.action, arg1: rt.Word) callconv(.c) ?*B.Msg {
    const L_self: ?*L_15action = @ptrCast(@alignCast(closure_));
    const G_1: ?*B.int = @ptrCast(@alignCast(arg1));
    const L_14obj: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[0]));
    return @as(?*B.Msg, @ptrCast(@alignCast(L_14obj.?.class.notice.?(L_14obj, rt.unbox(B.int, G_1)))));
}

fn L_15actionD___deserialize__(self: ?*rt.action, state: ?*rt.State) callconv(.c) *rt.action {
    return rt.action_r1_restore(&L_15actionG_methods, self, state);
}

var L_15actionG_methods: rt.Action1G_class = undefined;

fn L_17actionD___asyn__(closure_: *rt.action, arg1: rt.Word) callconv(.c) ?*B.Msg {
    const L_self: ?*L_17action = @ptrCast(@alignCast(closure_));
    const G_1: ?*B.int = @ptrCast(@alignCast(arg1));
    const L_16obj: ?*Bepa = @ptrCast(@alignCast(L_self.?.refs[0]));
    return @as(?*B.Msg, @ptrCast(@alignCast(L_16obj.?.class.callback.?(L_16obj, rt.unbox(B.int, G_1)))));
}

fn L_17actionD___deserialize__(self: ?*rt.action, state: ?*rt.State) callconv(.c) *rt.action {
    return rt.action_r1_restore(&L_17actionG_methods, self, state);
}

var L_17actionG_methods: rt.Action1G_class = undefined;

const L_19proc = extern struct {
    class: *Class,
    W_Apa_455: ?*B.Show,
    self: ?*main,
    G_1: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_19proc, i64, ?*B.Show, ?*main) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_19proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_19proc, ?*rt.State) callconv(.c) ?*L_19proc,
        __call__: ?*const fn (?*L_19proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_19proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const G_1: i64 = L_self.?.G_1;
        const W_Apa_455: ?*B.Show = L_self.?.W_Apa_455;
        const self: ?*main = L_self.?.self;
        return L_13myproc(W_Apa_455, self, C_cont, G_1);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_19proc, "G_1"), .size = @sizeOf(@FieldType(L_19proc, "G_1")), .class_id = rt.I64_ID },
        .{ .offset = @offsetOf(L_19proc, "W_Apa_455"), .size = @sizeOf(@FieldType(L_19proc, "W_Apa_455")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_19proc, "self"), .size = @sizeOf(@FieldType(L_19proc, "self")), .class_id = rt.CLOSURE_REF },
    };

    const layout = rt.closureLayout(L_19proc, &methods, &L_19proc.fields);

    fn __serialize__(self: ?*L_19proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_19proc.layout, state);
    }

    fn __deserialize__(self: ?*L_19proc, state: ?*rt.State) callconv(.c) ?*L_19proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_19proc.layout, state)));
    }

    fn new(G_1: i64, G_2: ?*B.Show, G_3: ?*main) callconv(.c) ?*L_19proc {
        const tmp: ?*L_19proc = @ptrCast(rt.new(L_19proc, &methods));
        tmp.?.G_1 = G_1;
        tmp.?.W_Apa_455 = @ptrCast(@alignCast(G_2));
        tmp.?.self = @ptrCast(@alignCast(G_3));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const L_20action = extern struct {
    class: *Class,
    W_Apa_455: ?*B.Show,
    self: ?*main,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_20action, ?*B.Show, ?*main) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_20action, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_20action, ?*rt.State) callconv(.c) ?*L_20action,
        __asyn__: ?*const fn (?*L_20action, ?*B.int) callconv(.c) ?*B.Msg,
    };

    fn __asyn__(L_self: ?*L_20action, G_1: ?*B.int) callconv(.c) ?*B.Msg {
        const W_Apa_455: ?*B.Show = L_self.?.W_Apa_455;
        const self: ?*main = L_self.?.self;
        return rt.ASYNC(self, L_19proc.new(G_1.?.val, W_Apa_455, self));
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_20action, "W_Apa_455"), .size = @sizeOf(@FieldType(L_20action, "W_Apa_455")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_20action, "self"), .size = @sizeOf(@FieldType(L_20action, "self")), .class_id = rt.CLOSURE_REF },
    };

    const layout = rt.closureLayout(L_20action, &methods, &L_20action.fields);

    fn __serialize__(self: ?*L_20action, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_20action.layout, state);
    }

    fn __deserialize__(self: ?*L_20action, state: ?*rt.State) callconv(.c) ?*L_20action {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_20action.layout, state)));
    }

    fn new(G_1: ?*B.Show, G_2: ?*main) callconv(.c) ?*L_20action {
        const tmp: ?*L_20action = @ptrCast(rt.new(L_20action, &methods));
        tmp.?.W_Apa_455 = @ptrCast(@alignCast(G_1));
        tmp.?.self = @ptrCast(@alignCast(G_2));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_18C_6cont(W_Apa_455: ?*B.Show, a: ?*Apa, self: ?*main, W_Apa_397: ?*B.Show, C_cont: ?*rt.Cont, C_7res: i64) callconv(.c) rt.R {
    const r: i64 = C_7res;
    _ = B.print(W_Apa_455, rt.newTuple(&.{ rt.str("r ="), B.int.box(r) }), rt.str(" "), rt.str("\x0a"), false, false);
    _ = a.?.class.compute.?(a, @ptrCast(@alignCast(L_20action.new(W_Apa_455, self))));
    _ = B.print(W_Apa_397, rt.newTuple(&.{ rt.str("main") }), rt.str(" "), rt.str("\x0a"), false, false);
    return rt.R_CONT(C_cont, null);
}

fn L_21ContD___call__(closure_: *rt.Cont, result: rt.Word) callconv(.c) rt.R {
    const L_self: ?*L_21Cont = @ptrCast(@alignCast(closure_));
    const G_1: ?*B.int = @ptrCast(@alignCast(result));
    const W_Apa_455: ?*B.Show = @ptrCast(@alignCast(L_self.?.refs[0]));
    const a: ?*Apa = @ptrCast(@alignCast(L_self.?.refs[1]));
    const self: ?*main = @ptrCast(@alignCast(L_self.?.refs[2]));
    const W_Apa_397: ?*B.Show = @ptrCast(@alignCast(L_self.?.refs[3]));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(L_self.?.refs[4]));
    return L_18C_6cont(W_Apa_455, a, self, W_Apa_397, C_cont, rt.unbox(B.int, G_1));
}

fn L_21ContD___deserialize__(self: ?*rt.Cont, state: ?*rt.State) callconv(.c) *rt.Cont {
    return rt.cont_restore(&L_21ContG_methods, self, state);
}

var L_21ContG_methods: rt.ContClass = undefined;

fn L_22procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_22proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*main = @ptrCast(@alignCast(L_self.?.refs[0]));
    return self.?.class.__startup__G_local.?(self, C_cont);
}

fn L_22procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_22procG_methods, self, state);
}

var L_22procG_methods: rt.Proc0Class = undefined;

const Apa = extern struct {
    class: *Class,
    next: ?*B.Actor,
    msg: ?*B.Msg,
    msg_tail: ?*B.Msg,
    msg_lock: rt.Lock,
    affinity: i64,
    outgoing: ?*B.Msg,
    newborns: ?*B.list,
    waitsfor: ?*B.Msg,
    consume_hd: i64,
    catcher: ?*rt.Catcher,
    globkey: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Apa) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Apa, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Apa, ?*rt.State) callconv(.c) ?*Apa,
        __resume__: ?*const fn (?*Apa) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*Apa) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*Apa) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*Apa, ?*rt.Cont) callconv(.c) rt.R,
        setupG_local: ?*const fn (?*Apa, ?*rt.Cont, ?*rt.action) callconv(.c) rt.R,
        computeG_local: ?*const fn (?*Apa, ?*rt.Cont, ?*rt.action) callconv(.c) rt.R,
        noticeG_local: ?*const fn (?*Apa, ?*rt.Cont, i64) callconv(.c) rt.R,
        setup: ?*const fn (?*Apa, ?*rt.action) callconv(.c) ?*B.Msg,
        compute: ?*const fn (?*Apa, ?*rt.action) callconv(.c) ?*B.Msg,
        notice: ?*const fn (?*Apa, i64) callconv(.c) ?*B.Msg,
    };

    fn __init__(self: ?*Apa) callconv(.c) ?*rt.NoneType {
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        return null;
    }

    fn setupG_local(_: ?*Apa, C_cont: ?*rt.Cont, cb: ?*rt.action) callconv(.c) rt.R {
        const W_Apa_10: ?*B.Show = @ptrCast(@alignCast(W_349module));
        _ = B.print(W_Apa_10, rt.newTuple(&.{ rt.str("setup") }), rt.str(" "), rt.str("\x0a"), false, false);
        _ = @as(*const fn (rt.Word, ?*B.int) callconv(.c) ?*B.Msg, @ptrCast(rt.classOf(rt.actionG_class, cb).__asyn__))(cb, B.int.box(0));
        return rt.R_CONT(C_cont, null);
    }

    fn computeG_local(_: ?*Apa, C_cont: ?*rt.Cont, cb: ?*rt.action) callconv(.c) rt.R {
        const W_Apa_55: ?*B.Show = @ptrCast(@alignCast(W_349module));
        _ = B.print(W_Apa_55, rt.newTuple(&.{ rt.str("compute") }), rt.str(" "), rt.str("\x0a"), false, false);
        const N_function: ?*rt.action = cb;
        return rt.AWAIT(rt.closure(L_2Cont, &L_2ContG_methods.methods, .{ cb, C_cont }), @as(*const fn (rt.Word, ?*B.int) callconv(.c) ?*B.Msg, @ptrCast(rt.classOf(rt.actionG_class, N_function).__asyn__))(N_function, B.int.box(1)));
    }

    fn noticeG_local(_: ?*Apa, C_cont: ?*rt.Cont, i: i64) callconv(.c) rt.R {
        const W_Apa_131: ?*B.Show = @ptrCast(@alignCast(W_349module));
        _ = B.print(W_Apa_131, rt.newTuple(&.{ rt.str("notice") }), rt.str(" "), rt.str("\x0a"), false, false);
        const N_2tmp: i64 = i +% 1;
        return rt.R_CONT(C_cont, B.int.box(N_2tmp));
    }

    fn __startup__G_local(self: ?*Apa, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const W_Apa_191: ?*B.Show = @ptrCast(@alignCast(W_349module));
        return self.?.class.setupG_local.?(self, @ptrCast(@alignCast(rt.SKIPRES(rt.closure(L_4Cont, &L_4ContG_methods.methods, .{ W_Apa_191, C_cont })))), @ptrCast(@alignCast(rt.closure(L_6action, &L_6actionG_methods, .{ self }))));
    }

    fn setup(self: ?*Apa, cb: ?*rt.action) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_7proc, &L_7procG_methods.methods, .{ self, cb }));
    }

    fn compute(self: ?*Apa, cb: ?*rt.action) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_8proc, &L_8procG_methods.methods, .{ self, cb }));
    }

    fn notice(self: ?*Apa, i: i64) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_9proc.new(self, i));
    }

    fn __startup__(self: ?*Apa) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_10proc, &L_10procG_methods.methods, .{ self }));
    }

    fn __serialize__(self: ?*Apa, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
    }

    fn __deserialize__(self0: ?*Apa, state: ?*rt.State) callconv(.c) ?*Apa {
        const self: ?*Apa = self0 orelse create: {
            const new_: ?*Apa = rt.new(Apa, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*Apa = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new() callconv(.c) ?*Apa {
        const tmp: ?*Apa = @ptrCast(rt.new(Apa, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact() callconv(.c) ?*Apa {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*Apa = undefined;
        {
            const Try0 = struct {
                G_act: *?*Apa,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(Apa, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &Apa.GCfinalizer);
                    _ = try1.G_act.*.?.class.__init__.?(try1.G_act.*);
                    _ = rt.ConstructionStartup(try1.G_act.*);
                    rt.DROP();
                    return .ended;
                }
            };
            switch (rt.attempt(Try0, .{ .G_act = &G_act })) {
                .ended => {},
                .raised => |raised0| {
                    const N_construction_exception: ?*B.BaseException = @ptrCast(@alignCast(raised0));
                    _ = rt.ConstructionAbort(N_construction_parent, N_construction_exception);
                    rt.RAISE(N_construction_exception);
                },
                else => unreachable,
            }
        }
        _ = rt.ConstructionEnd(N_construction_parent);
        return G_act;
    }
};

const Bepa = extern struct {
    class: *Class,
    next: ?*B.Actor,
    msg: ?*B.Msg,
    msg_tail: ?*B.Msg,
    msg_lock: rt.Lock,
    affinity: i64,
    outgoing: ?*B.Msg,
    newborns: ?*B.list,
    waitsfor: ?*B.Msg,
    consume_hd: i64,
    catcher: ?*rt.Catcher,
    globkey: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Bepa) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Bepa, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Bepa, ?*rt.State) callconv(.c) ?*Bepa,
        __resume__: ?*const fn (?*Bepa) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*Bepa) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*Bepa) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*Bepa, ?*rt.Cont) callconv(.c) rt.R,
        callbackG_local: ?*const fn (?*Bepa, ?*rt.Cont, i64) callconv(.c) rt.R,
        callback: ?*const fn (?*Bepa, i64) callconv(.c) ?*B.Msg,
    };

    fn __init__(self: ?*Bepa) callconv(.c) ?*rt.NoneType {
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        return null;
    }

    fn callbackG_local(_: ?*Bepa, C_cont: ?*rt.Cont, i: i64) callconv(.c) rt.R {
        const W_Apa_239: ?*B.Show = @ptrCast(@alignCast(W_445module));
        _ = B.print(W_Apa_239, rt.newTuple(&.{ rt.str("callback"), B.int.box(i) }), rt.str(" "), rt.str("\x0a"), false, false);
        const N_5tmp: i64 = i +% 1;
        return rt.R_CONT(C_cont, B.int.box(N_5tmp));
    }

    fn __startup__G_local(_: ?*Bepa, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const W_Apa_278: ?*B.Show = @ptrCast(@alignCast(W_349module));
        _ = B.print(W_Apa_278, rt.newTuple(&.{ rt.str("Bepa") }), rt.str(" "), rt.str("\x0a"), false, false);
        return rt.R_CONT(C_cont, null);
    }

    fn callback(self: ?*Bepa, i: i64) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_11proc.new(self, i));
    }

    fn __startup__(self: ?*Bepa) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_12proc, &L_12procG_methods.methods, .{ self }));
    }

    fn __serialize__(self: ?*Bepa, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
    }

    fn __deserialize__(self0: ?*Bepa, state: ?*rt.State) callconv(.c) ?*Bepa {
        const self: ?*Bepa = self0 orelse create: {
            const new_: ?*Bepa = rt.new(Bepa, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*Bepa = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new() callconv(.c) ?*Bepa {
        const tmp: ?*Bepa = @ptrCast(rt.new(Bepa, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact() callconv(.c) ?*Bepa {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*Bepa = undefined;
        {
            const Try0 = struct {
                G_act: *?*Bepa,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(Bepa, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &Bepa.GCfinalizer);
                    _ = try1.G_act.*.?.class.__init__.?(try1.G_act.*);
                    _ = rt.ConstructionStartup(try1.G_act.*);
                    rt.DROP();
                    return .ended;
                }
            };
            switch (rt.attempt(Try0, .{ .G_act = &G_act })) {
                .ended => {},
                .raised => |raised0| {
                    const N_construction_exception: ?*B.BaseException = @ptrCast(@alignCast(raised0));
                    _ = rt.ConstructionAbort(N_construction_parent, N_construction_exception);
                    rt.RAISE(N_construction_exception);
                },
                else => unreachable,
            }
        }
        _ = rt.ConstructionEnd(N_construction_parent);
        return G_act;
    }
};

const main = extern struct {
    class: *Class,
    next: ?*B.Actor,
    msg: ?*B.Msg,
    msg_tail: ?*B.Msg,
    msg_lock: rt.Lock,
    affinity: i64,
    outgoing: ?*B.Msg,
    newborns: ?*B.list,
    waitsfor: ?*B.Msg,
    consume_hd: i64,
    catcher: ?*rt.Catcher,
    globkey: i64,
    mainD_deactD_envG_capture: ?*B.Env,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*main, ?*B.Env) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*main, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*main, ?*rt.State) callconv(.c) ?*main,
        __resume__: ?*const fn (?*main) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*main) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*main) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*main, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __init__(self: ?*main, env: ?*B.Env) callconv(.c) ?*rt.NoneType {
        rt.store(&self.?.mainD_deactD_envG_capture, env);
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        return null;
    }

    fn __startup__G_local(self: ?*main, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const W_Apa_455: ?*B.Show = @ptrCast(@alignCast(W_445module));
        const W_Apa_397: ?*B.Show = @ptrCast(@alignCast(W_349module));
        const a: ?*Apa = Apa.newact();
        const b: ?*Bepa = Bepa.newact();
        _ = B.print(W_Apa_397, rt.newTuple(&.{ rt.str("-----") }), rt.str(" "), rt.str("\x0a"), false, false);
        _ = a.?.class.setup.?(a, @ptrCast(@alignCast(rt.closure(L_15action, &L_15actionG_methods, .{ a }))));
        const x: ?*B.Msg = @ptrCast(@alignCast(a.?.class.compute.?(a, @ptrCast(@alignCast(rt.closure(L_17action, &L_17actionG_methods, .{ b }))))));
        return rt.AWAIT(rt.closure(L_21Cont, &L_21ContG_methods.methods, .{ W_Apa_455, a, self, W_Apa_397, C_cont }), x);
    }

    fn __startup__(self: ?*main) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_22proc, &L_22procG_methods.methods, .{ self }));
    }

    fn __serialize__(self: ?*main, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        rt.step_serialize(self.?.mainD_deactD_envG_capture, state);
    }

    fn __deserialize__(self0: ?*main, state: ?*rt.State) callconv(.c) ?*main {
        const self: ?*main = self0 orelse create: {
            const new_: ?*main = rt.new(main, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        rt.store(&self.?.mainD_deactD_envG_capture, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*main = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new(G_1: ?*B.Env) callconv(.c) ?*main {
        const tmp: ?*main = @ptrCast(rt.new(main, &methods));
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact(env: ?*B.Env) callconv(.c) ?*main {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*main = undefined;
        {
            const Try0 = struct {
                G_act: *?*main,
                env: ?*B.Env,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(main, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &main.GCfinalizer);
                    _ = try1.G_act.*.?.class.__init__.?(try1.G_act.*, try1.env);
                    _ = rt.ConstructionStartup(try1.G_act.*);
                    rt.DROP();
                    return .ended;
                }
            };
            switch (rt.attempt(Try0, .{ .G_act = &G_act, .env = env })) {
                .ended => {},
                .raised => |raised0| {
                    const N_construction_exception: ?*B.BaseException = @ptrCast(@alignCast(raised0));
                    _ = rt.ConstructionAbort(N_construction_parent, N_construction_exception);
                    rt.RAISE(N_construction_exception);
                },
                else => unreachable,
            }
        }
        _ = rt.ConstructionEnd(N_construction_parent);
        return G_act;
    }
};

fn __init___g0() void {
    W_348module = @ptrCast(B.ShowD_str.witness.*);
    W_349module = @ptrCast(@alignCast(rt.ShowTupleG_new(rt.newTuple(&.{ W_348module }))));
    W_1module = @ptrCast(B.ShowD_int.witness.*);
    W_Apa_550 = @ptrCast(@alignCast(W_1module));
    W_445module = @ptrCast(@alignCast(rt.ShowTupleG_new(rt.newTuple(&.{ W_348module, W_1module }))));
}

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(3910);
    if (done != 0) return;
    done = 1;
    rt.cont_class_init(&L_2ContG_methods, @constCast("deactQ_L_2Cont"), rt.shape("$Cont_R2"), &L_2ContD___call__, &L_2ContD___deserialize__);
    if (L_2ContG_methods.methods.class.descriptor == 0) L_2ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R2);
    rt.cont_class_init(&L_4ContG_methods, @constCast("deactQ_L_4Cont"), rt.shape("$Cont_R2"), &L_4ContD___call__, &L_4ContD___deserialize__);
    if (L_4ContG_methods.methods.class.descriptor == 0) L_4ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R2);
    rt.action1_class_init(&L_6actionG_methods, @constCast("deactQ_L_6action"), &L_6actionD___asyn__, &L_6actionD___deserialize__);
    if (L_6actionG_methods.class.descriptor == 0) L_6actionG_methods.class.descriptor = rt.descriptor(rt.Action_R1);
    rt.proc0_class_init(&L_7procG_methods, @constCast("deactQ_L_7proc"), rt.shape("$Proc0_R2"), &L_7procD___call__, &L_7procD___deserialize__);
    if (L_7procG_methods.methods.class.descriptor == 0) L_7procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R2);
    rt.proc0_class_init(&L_8procG_methods, @constCast("deactQ_L_8proc"), rt.shape("$Proc0_R2"), &L_8procD___call__, &L_8procD___deserialize__);
    if (L_8procG_methods.methods.class.descriptor == 0) L_8procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R2);
    {
        L_9proc.methods.class.name = "deactQ_L_9proc";
        L_9proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_9proc.methods.class.descriptor == 0) L_9proc.methods.class.descriptor = rt.descriptor(L_9proc);
        L_9proc.methods.__init__ = null;
        L_9proc.methods.__call__ = @ptrCast(&L_9proc.__call__);
        L_9proc.methods.__serialize__ = @ptrCast(&L_9proc.__serialize__);
        L_9proc.methods.__deserialize__ = @ptrCast(&L_9proc.__deserialize__);
        rt.register(&L_9proc.methods);
    }
    rt.proc0_class_init(&L_10procG_methods, @constCast("deactQ_L_10proc"), rt.shape("$Proc0_R1"), &L_10procD___call__, &L_10procD___deserialize__);
    if (L_10procG_methods.methods.class.descriptor == 0) L_10procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R1);
    {
        L_11proc.methods.class.name = "deactQ_L_11proc";
        L_11proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_11proc.methods.class.descriptor == 0) L_11proc.methods.class.descriptor = rt.descriptor(L_11proc);
        L_11proc.methods.__init__ = null;
        L_11proc.methods.__call__ = @ptrCast(&L_11proc.__call__);
        L_11proc.methods.__serialize__ = @ptrCast(&L_11proc.__serialize__);
        L_11proc.methods.__deserialize__ = @ptrCast(&L_11proc.__deserialize__);
        rt.register(&L_11proc.methods);
    }
    rt.proc0_class_init(&L_12procG_methods, @constCast("deactQ_L_12proc"), rt.shape("$Proc0_R1"), &L_12procD___call__, &L_12procD___deserialize__);
    if (L_12procG_methods.methods.class.descriptor == 0) L_12procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R1);
    rt.action1_class_init(&L_15actionG_methods, @constCast("deactQ_L_15action"), &L_15actionD___asyn__, &L_15actionD___deserialize__);
    if (L_15actionG_methods.class.descriptor == 0) L_15actionG_methods.class.descriptor = rt.descriptor(rt.Action_R1);
    rt.action1_class_init(&L_17actionG_methods, @constCast("deactQ_L_17action"), &L_17actionD___asyn__, &L_17actionD___deserialize__);
    if (L_17actionG_methods.class.descriptor == 0) L_17actionG_methods.class.descriptor = rt.descriptor(rt.Action_R1);
    {
        L_19proc.methods.class.name = "deactQ_L_19proc";
        L_19proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_19proc.methods.class.descriptor == 0) L_19proc.methods.class.descriptor = rt.descriptor(L_19proc);
        L_19proc.methods.__init__ = null;
        L_19proc.methods.__call__ = @ptrCast(&L_19proc.__call__);
        L_19proc.methods.__serialize__ = @ptrCast(&L_19proc.__serialize__);
        L_19proc.methods.__deserialize__ = @ptrCast(&L_19proc.__deserialize__);
        rt.register(&L_19proc.methods);
    }
    {
        L_20action.methods.class.name = "deactQ_L_20action";
        L_20action.methods.class.superclass = &rt.actionG_methods.class;
        if (L_20action.methods.class.descriptor == 0) L_20action.methods.class.descriptor = rt.descriptor(L_20action);
        L_20action.methods.__init__ = null;
        L_20action.methods.__asyn__ = @ptrCast(&L_20action.__asyn__);
        L_20action.methods.__serialize__ = @ptrCast(&L_20action.__serialize__);
        L_20action.methods.__deserialize__ = @ptrCast(&L_20action.__deserialize__);
        rt.register(&L_20action.methods);
    }
    rt.cont_class_init(&L_21ContG_methods, @constCast("deactQ_L_21Cont"), rt.shape("$Cont_R5"), &L_21ContD___call__, &L_21ContD___deserialize__);
    if (L_21ContG_methods.methods.class.descriptor == 0) L_21ContG_methods.methods.class.descriptor = rt.descriptor(rt.Cont_R5);
    rt.proc0_class_init(&L_22procG_methods, @constCast("deactQ_L_22proc"), rt.shape("$Proc0_R1"), &L_22procD___call__, &L_22procD___deserialize__);
    if (L_22procG_methods.methods.class.descriptor == 0) L_22procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R1);
    {
        Apa.methods.class.name = "deactQ_Apa";
        Apa.methods.class.superclass = &B.Actor.methods.class;
        Apa.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
        Apa.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
        if (Apa.methods.class.descriptor == 0) Apa.methods.class.descriptor = rt.descriptor(Apa);
        Apa.methods.__init__ = @ptrCast(&Apa.__init__);
        Apa.methods.setupG_local = @ptrCast(&Apa.setupG_local);
        Apa.methods.computeG_local = @ptrCast(&Apa.computeG_local);
        Apa.methods.noticeG_local = @ptrCast(&Apa.noticeG_local);
        Apa.methods.__startup__G_local = @ptrCast(&Apa.__startup__G_local);
        Apa.methods.setup = @ptrCast(&Apa.setup);
        Apa.methods.compute = @ptrCast(&Apa.compute);
        Apa.methods.notice = @ptrCast(&Apa.notice);
        Apa.methods.__startup__ = @ptrCast(&Apa.__startup__);
        Apa.methods.__serialize__ = @ptrCast(&Apa.__serialize__);
        Apa.methods.__deserialize__ = @ptrCast(&Apa.__deserialize__);
        rt.register(&Apa.methods);
    }
    {
        Bepa.methods.class.name = "deactQ_Bepa";
        Bepa.methods.class.superclass = &B.Actor.methods.class;
        Bepa.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
        Bepa.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
        if (Bepa.methods.class.descriptor == 0) Bepa.methods.class.descriptor = rt.descriptor(Bepa);
        Bepa.methods.__init__ = @ptrCast(&Bepa.__init__);
        Bepa.methods.callbackG_local = @ptrCast(&Bepa.callbackG_local);
        Bepa.methods.__startup__G_local = @ptrCast(&Bepa.__startup__G_local);
        Bepa.methods.callback = @ptrCast(&Bepa.callback);
        Bepa.methods.__startup__ = @ptrCast(&Bepa.__startup__);
        Bepa.methods.__serialize__ = @ptrCast(&Bepa.__serialize__);
        Bepa.methods.__deserialize__ = @ptrCast(&Bepa.__deserialize__);
        rt.register(&Bepa.methods);
    }
    {
        main.methods.class.name = "deactQ_main";
        main.methods.class.superclass = &B.Actor.methods.class;
        main.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
        main.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
        if (main.methods.class.descriptor == 0) main.methods.class.descriptor = rt.descriptor(main);
        main.methods.__init__ = @ptrCast(&main.__init__);
        main.methods.__startup__G_local = @ptrCast(&main.__startup__G_local);
        main.methods.__startup__ = @ptrCast(&main.__startup__);
        main.methods.__serialize__ = @ptrCast(&main.__serialize__);
        main.methods.__deserialize__ = @ptrCast(&main.__deserialize__);
        rt.register(&main.methods);
    }
    __init___g0();
}

comptime { @export(&W_348module, .{ .name = "deactQ_W_348module" }); }
comptime { @export(&W_349module, .{ .name = "deactQ_W_349module" }); }
comptime { @export(&W_1module, .{ .name = "deactQ_W_1module" }); }
comptime { @export(&W_Apa_550, .{ .name = "deactQ_W_Apa_550" }); }
comptime { @export(&W_445module, .{ .name = "deactQ_W_445module" }); }
comptime { @export(&L_1C_2cont, .{ .name = "deactQ_L_1C_2cont" }); }
comptime { @export(&L_2ContD___call__, .{ .name = "deactQ_L_2ContD___call__" }); }
comptime { @export(&L_2ContD___deserialize__, .{ .name = "deactQ_L_2ContD___deserialize__" }); }
comptime { @export(&L_2ContG_methods, .{ .name = "deactQ_L_2ContG_methods" }); }
comptime { @export(&L_3C_4cont, .{ .name = "deactQ_L_3C_4cont" }); }
comptime { @export(&L_4ContD___call__, .{ .name = "deactQ_L_4ContD___call__" }); }
comptime { @export(&L_4ContD___deserialize__, .{ .name = "deactQ_L_4ContD___deserialize__" }); }
comptime { @export(&L_4ContG_methods, .{ .name = "deactQ_L_4ContG_methods" }); }
comptime { @export(&L_6actionD___asyn__, .{ .name = "deactQ_L_6actionD___asyn__" }); }
comptime { @export(&L_6actionD___deserialize__, .{ .name = "deactQ_L_6actionD___deserialize__" }); }
comptime { @export(&L_6actionG_methods, .{ .name = "deactQ_L_6actionG_methods" }); }
comptime { @export(&L_7procD___call__, .{ .name = "deactQ_L_7procD___call__" }); }
comptime { @export(&L_7procD___deserialize__, .{ .name = "deactQ_L_7procD___deserialize__" }); }
comptime { @export(&L_7procG_methods, .{ .name = "deactQ_L_7procG_methods" }); }
comptime { @export(&L_8procD___call__, .{ .name = "deactQ_L_8procD___call__" }); }
comptime { @export(&L_8procD___deserialize__, .{ .name = "deactQ_L_8procD___deserialize__" }); }
comptime { @export(&L_8procG_methods, .{ .name = "deactQ_L_8procG_methods" }); }
comptime { @export(&L_9proc.__call__, .{ .name = "deactQ_L_9procD___call__" }); }
comptime { @export(&L_9proc.__serialize__, .{ .name = "deactQ_L_9procD___serialize__" }); }
comptime { @export(&L_9proc.__deserialize__, .{ .name = "deactQ_L_9procD___deserialize__" }); }
comptime { @export(&L_9proc.new, .{ .name = "deactQ_L_9procG_new" }); }
comptime { @export(&L_9proc.methods, .{ .name = "deactQ_L_9procG_methods" }); }
comptime { @export(&L_10procD___call__, .{ .name = "deactQ_L_10procD___call__" }); }
comptime { @export(&L_10procD___deserialize__, .{ .name = "deactQ_L_10procD___deserialize__" }); }
comptime { @export(&L_10procG_methods, .{ .name = "deactQ_L_10procG_methods" }); }
comptime { @export(&L_11proc.__call__, .{ .name = "deactQ_L_11procD___call__" }); }
comptime { @export(&L_11proc.__serialize__, .{ .name = "deactQ_L_11procD___serialize__" }); }
comptime { @export(&L_11proc.__deserialize__, .{ .name = "deactQ_L_11procD___deserialize__" }); }
comptime { @export(&L_11proc.new, .{ .name = "deactQ_L_11procG_new" }); }
comptime { @export(&L_11proc.methods, .{ .name = "deactQ_L_11procG_methods" }); }
comptime { @export(&L_12procD___call__, .{ .name = "deactQ_L_12procD___call__" }); }
comptime { @export(&L_12procD___deserialize__, .{ .name = "deactQ_L_12procD___deserialize__" }); }
comptime { @export(&L_12procG_methods, .{ .name = "deactQ_L_12procG_methods" }); }
comptime { @export(&L_13myproc, .{ .name = "deactQ_L_13myproc" }); }
comptime { @export(&L_15actionD___asyn__, .{ .name = "deactQ_L_15actionD___asyn__" }); }
comptime { @export(&L_15actionD___deserialize__, .{ .name = "deactQ_L_15actionD___deserialize__" }); }
comptime { @export(&L_15actionG_methods, .{ .name = "deactQ_L_15actionG_methods" }); }
comptime { @export(&L_17actionD___asyn__, .{ .name = "deactQ_L_17actionD___asyn__" }); }
comptime { @export(&L_17actionD___deserialize__, .{ .name = "deactQ_L_17actionD___deserialize__" }); }
comptime { @export(&L_17actionG_methods, .{ .name = "deactQ_L_17actionG_methods" }); }
comptime { @export(&L_19proc.__call__, .{ .name = "deactQ_L_19procD___call__" }); }
comptime { @export(&L_19proc.__serialize__, .{ .name = "deactQ_L_19procD___serialize__" }); }
comptime { @export(&L_19proc.__deserialize__, .{ .name = "deactQ_L_19procD___deserialize__" }); }
comptime { @export(&L_19proc.new, .{ .name = "deactQ_L_19procG_new" }); }
comptime { @export(&L_19proc.methods, .{ .name = "deactQ_L_19procG_methods" }); }
comptime { @export(&L_20action.__asyn__, .{ .name = "deactQ_L_20actionD___asyn__" }); }
comptime { @export(&L_20action.__serialize__, .{ .name = "deactQ_L_20actionD___serialize__" }); }
comptime { @export(&L_20action.__deserialize__, .{ .name = "deactQ_L_20actionD___deserialize__" }); }
comptime { @export(&L_20action.new, .{ .name = "deactQ_L_20actionG_new" }); }
comptime { @export(&L_20action.methods, .{ .name = "deactQ_L_20actionG_methods" }); }
comptime { @export(&L_18C_6cont, .{ .name = "deactQ_L_18C_6cont" }); }
comptime { @export(&L_21ContD___call__, .{ .name = "deactQ_L_21ContD___call__" }); }
comptime { @export(&L_21ContD___deserialize__, .{ .name = "deactQ_L_21ContD___deserialize__" }); }
comptime { @export(&L_21ContG_methods, .{ .name = "deactQ_L_21ContG_methods" }); }
comptime { @export(&L_22procD___call__, .{ .name = "deactQ_L_22procD___call__" }); }
comptime { @export(&L_22procD___deserialize__, .{ .name = "deactQ_L_22procD___deserialize__" }); }
comptime { @export(&L_22procG_methods, .{ .name = "deactQ_L_22procG_methods" }); }
comptime { @export(&Apa.__init__, .{ .name = "deactQ_ApaD___init__" }); }
comptime { @export(&Apa.setupG_local, .{ .name = "deactQ_ApaD_setupG_local" }); }
comptime { @export(&Apa.computeG_local, .{ .name = "deactQ_ApaD_computeG_local" }); }
comptime { @export(&Apa.noticeG_local, .{ .name = "deactQ_ApaD_noticeG_local" }); }
comptime { @export(&Apa.__startup__G_local, .{ .name = "deactQ_ApaD___startup__G_local" }); }
comptime { @export(&Apa.setup, .{ .name = "deactQ_ApaD_setup" }); }
comptime { @export(&Apa.compute, .{ .name = "deactQ_ApaD_compute" }); }
comptime { @export(&Apa.notice, .{ .name = "deactQ_ApaD_notice" }); }
comptime { @export(&Apa.__startup__, .{ .name = "deactQ_ApaD___startup__" }); }
comptime { @export(&Apa.__serialize__, .{ .name = "deactQ_ApaD___serialize__" }); }
comptime { @export(&Apa.__deserialize__, .{ .name = "deactQ_ApaD___deserialize__" }); }
comptime { @export(&Apa.GCfinalizer, .{ .name = "deactQ_ApaD_GCfinalizer" }); }
comptime { @export(&Apa.new, .{ .name = "deactQ_ApaG_new" }); }
comptime { @export(&Apa.methods, .{ .name = "deactQ_ApaG_methods" }); }
comptime { @export(&Apa.newact, .{ .name = "deactQ_ApaG_newact" }); }
comptime { @export(&Bepa.__init__, .{ .name = "deactQ_BepaD___init__" }); }
comptime { @export(&Bepa.callbackG_local, .{ .name = "deactQ_BepaD_callbackG_local" }); }
comptime { @export(&Bepa.__startup__G_local, .{ .name = "deactQ_BepaD___startup__G_local" }); }
comptime { @export(&Bepa.callback, .{ .name = "deactQ_BepaD_callback" }); }
comptime { @export(&Bepa.__startup__, .{ .name = "deactQ_BepaD___startup__" }); }
comptime { @export(&Bepa.__serialize__, .{ .name = "deactQ_BepaD___serialize__" }); }
comptime { @export(&Bepa.__deserialize__, .{ .name = "deactQ_BepaD___deserialize__" }); }
comptime { @export(&Bepa.GCfinalizer, .{ .name = "deactQ_BepaD_GCfinalizer" }); }
comptime { @export(&Bepa.new, .{ .name = "deactQ_BepaG_new" }); }
comptime { @export(&Bepa.methods, .{ .name = "deactQ_BepaG_methods" }); }
comptime { @export(&Bepa.newact, .{ .name = "deactQ_BepaG_newact" }); }
comptime { @export(&main.__init__, .{ .name = "deactQ_mainD___init__" }); }
comptime { @export(&main.__startup__G_local, .{ .name = "deactQ_mainD___startup__G_local" }); }
comptime { @export(&main.__startup__, .{ .name = "deactQ_mainD___startup__" }); }
comptime { @export(&main.__serialize__, .{ .name = "deactQ_mainD___serialize__" }); }
comptime { @export(&main.__deserialize__, .{ .name = "deactQ_mainD___deserialize__" }); }
comptime { @export(&main.GCfinalizer, .{ .name = "deactQ_mainD_GCfinalizer" }); }
comptime { @export(&main.new, .{ .name = "deactQ_mainG_new" }); }
comptime { @export(&main.methods, .{ .name = "deactQ_mainG_methods" }); }
comptime { @export(&main.newact, .{ .name = "deactQ_mainG_newact" }); }
comptime { @export(&done, .{ .name = "deactQ_done$" }); }
comptime { @export(&__init__, .{ .name = "deactQ___init__" }); }
