const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");
const L_3proc = rt.Proc0_R1;
extern fn cptr_fieldsQ___ext_init__() callconv(.c) void;
var W_88module: ?*B.ShowD_cptr = null;
var W_89module: ?*B.ShowD_list = null;

const Handle = extern struct {
    class: *Class,
    p: ?*anyopaque,
    opt: ?*anyopaque,
    optional_cptr_fieldsQ_Handle_0: bitpack struct(u64) { count: bool = false, _: u63 = 0 },
    count: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Handle, ?*anyopaque) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Handle, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Handle, ?*rt.State) callconv(.c) ?*Handle,
        __get_attr__: ?*const fn (?*Handle, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Handle) callconv(.c) ?*rt.NoneType,
        set: ?*const fn (?*Handle, ?*anyopaque, ?*anyopaque) callconv(.c) ?*rt.NoneType,
        clear: ?*const fn (?*Handle) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Handle, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "p")) {
            return @ptrCast(@alignCast(B.cptr.box(self.?.p)));
        }
        if (rt.strIs(name, "opt")) {
            return @ptrCast(@alignCast(B.cptr.box(self.?.opt)));
        }
        if (rt.strIs(name, "count")) {
            return @ptrCast(@alignCast(rt.Optional(B.int).of(self.?.optional_cptr_fieldsQ_Handle_0.count, self.?.count).box()));
        }
        return null;
    }

    fn G_init(_: ?*Handle) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Handle, p: ?*anyopaque) callconv(.c) ?*rt.NoneType {
        self.?.p = p;
        self.?.opt = null;
        self.?.count, self.?.optional_cptr_fieldsQ_Handle_0.count = rt.Optional(B.int).none.parts();
        return null;
    }

    fn set(self: ?*Handle, p: ?*anyopaque, q: ?*anyopaque) callconv(.c) ?*rt.NoneType {
        rt.store(&self.?.p, p);
        rt.store(&self.?.opt, q);
        return null;
    }

    fn clear(self: ?*Handle) callconv(.c) ?*rt.NoneType {
        self.?.opt = null;
        return null;
    }

    fn __serialize__(self: ?*Handle, state: ?*rt.State) callconv(.c) void {
        rt.serializeRaw(B.cptr, &self.?.p, state);
        rt.serializeRaw(B.cptr, &self.?.opt, state);
        rt.step_serialize(rt.Optional(B.int).of(self.?.optional_cptr_fieldsQ_Handle_0.count, self.?.count).box(), state);
    }

    fn __deserialize__(self0: ?*Handle, state: ?*rt.State) callconv(.c) ?*Handle {
        const self: ?*Handle = self0 orelse create: {
            const new_: ?*Handle = rt.new(Handle, &methods);
            rt.clearOptionals("optional_cptr_fieldsQ_Handle_0", new_);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.p = rt.deserializeRaw(B.cptr, state);
        self.?.opt = rt.deserializeRaw(B.cptr, state);
        self.?.count, self.?.optional_cptr_fieldsQ_Handle_0.count = rt.Optional(B.int).fromBox(rt.step_deserialize(state)).parts();
        return self;
    }

    fn new(G_1: ?*anyopaque) callconv(.c) ?*Handle {
        const tmp: ?*Handle = @ptrCast(rt.new(Handle, &methods));
        rt.clearOptionals("optional_cptr_fieldsQ_Handle_0", tmp);
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

extern fn cptr_fieldsQ__open() callconv(.c) ?*anyopaque;
const _open = cptr_fieldsQ__open;
extern fn cptr_fieldsQ__maybe(bool) callconv(.c) ?*anyopaque;
const _maybe = cptr_fieldsQ__maybe;
extern fn cptr_fieldsQ__size(?*anyopaque) callconv(.c) i64;
const _size = cptr_fieldsQ__size;

fn handles(p: ?*anyopaque, q: ?*anyopaque) callconv(.c) ?*B.list {
    const N_tmp: ?*B.list = rt.newList(&.{ B.cptr.box(p), B.cptr.box(q), null });
    return N_tmp;
}

fn first(xs: ?*B.list) callconv(.c) rt.Word {
    const N_1tmp: rt.Word = B.list.getitem(xs, 0);
    return N_1tmp;
}

fn size_of(xs: ?*B.list) callconv(.c) i64 {
    const q: ?*anyopaque = rt.unbox(B.cptr, first(xs));
    if (q != null) {
        const N_2tmp: i64 = _size(q);
        return N_2tmp;
    }
    const N_3tmp: i64 = -1;
    return N_3tmp;
}

fn same(p: ?*anyopaque, q: ?*anyopaque) callconv(.c) bool {
    const V_same_12: bool = q == p;
    const V_same_13: bool = if (V_same_12) @as(bool, rt.unbox(B.bool, B.bool.box(V_same_12))) else @as(bool, q == null);
    const N_4tmp: bool = V_same_13;
    return N_4tmp;
}

fn describe(ps: ?*B.list, q: ?*anyopaque) callconv(.c) ?*B.str {
    const W_describe_17: ?*B.Show = @ptrCast(B.ShowD_cptr.witness.*);
    const W_describe_4: ?*B.Show = @ptrCast(@alignCast(W_89module));
    const N_5tmp: ?*B.str = @ptrCast(@alignCast(B.str.add(B.str.new(W_describe_4, ps), B.str.new(W_describe_17, B.cptr.box(q)))));
    return N_5tmp;
}

fn nones(xs: ?*B.list) callconv(.c) i64 {
    var n: i64 = 0;
    var N_6iter: rt.ListIterator = .init(xs);
    while (N_6iter.next()) |N_7maybe| {
        const x: ?*anyopaque = rt.unbox(B.cptr, N_7maybe);
        if (x == null) {
            n = n +% 1;
        }
    }
    return n;
}

fn kept(p: ?*anyopaque) callconv(.c) ?*anyopaque {
    var q: ?*anyopaque = null;
    var N_10x: ?*B.BaseException = undefined;
    {
        const Try0 = struct {
            p: ?*anyopaque,
            q: *?*anyopaque,

            pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                const try1: *@This() = @ptrCast(@alignCast(state0));
                try1.q.* = @ptrCast(@alignCast(try1.p));
                rt.RAISE(rt.exceptionShow(B.ShowD_Exception.new(), B.ValueError.new(rt.str("after the store"))));
            }
        };
        switch (rt.attempt(Try0, .{ .p = p, .q = &q })) {
            .ended => {},
            .raised => |raised0| {
                N_10x = @ptrCast(@alignCast(raised0));
                if (rt.isinstance(N_10x, B.ValueError.methods)) {} else {
                    rt.RAISE(N_10x);
                }
            },
            else => unreachable,
        }
    }
    return q;
}

fn truth(p: ?*anyopaque) callconv(.c) bool {
    const N_11tmp: bool = B.valueD___bool__(@ptrCast(@alignCast(B.cptr.box(p))));
    return N_11tmp;
}

const L_1proc = extern struct {
    class: *Class,
    self: ?*Conn,
    h: ?*anyopaque,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_1proc, ?*Conn, ?*anyopaque) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_1proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_1proc, ?*rt.State) callconv(.c) ?*L_1proc,
        __call__: ?*const fn (?*L_1proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_1proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Conn = L_self.?.self;
        const h: ?*anyopaque = @as(?*anyopaque, @ptrCast(@alignCast(L_self.?.h)));
        return self.?.class._on_openG_local.?(self, C_cont, h);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_1proc, "self"), .size = @sizeOf(@FieldType(L_1proc, "self")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_1proc, "h"), .size = @sizeOf(@FieldType(L_1proc, "h")), .class_id = rt.CPTR_ID },
    };

    const layout = rt.closureLayout(L_1proc, &methods, &L_1proc.fields);

    fn __serialize__(self: ?*L_1proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_1proc.layout, state);
    }

    fn __deserialize__(self: ?*L_1proc, state: ?*rt.State) callconv(.c) ?*L_1proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_1proc.layout, state)));
    }

    fn new(G_1: ?*Conn, G_2: ?*anyopaque) callconv(.c) ?*L_1proc {
        const tmp: ?*L_1proc = @ptrCast(rt.new(L_1proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.h = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const L_2proc = extern struct {
    class: *Class,
    self: ?*Conn,
    h: ?*anyopaque,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_2proc, ?*Conn, ?*anyopaque) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_2proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_2proc, ?*rt.State) callconv(.c) ?*L_2proc,
        __call__: ?*const fn (?*L_2proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_2proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Conn = L_self.?.self;
        const h: ?*anyopaque = @as(?*anyopaque, @ptrCast(@alignCast(L_self.?.h)));
        return self.?.class._on_closeG_local.?(self, C_cont, h);
    }

    comptime {
        if (@offsetOf(L_2proc, "self") != @offsetOf(L_1proc, "self") or @sizeOf(@FieldType(L_2proc, "self")) != @sizeOf(@FieldType(L_1proc, "self"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_2proc, "h") != @offsetOf(L_1proc, "h") or @sizeOf(@FieldType(L_2proc, "h")) != @sizeOf(@FieldType(L_1proc, "h"))) @compileError("Closure capture layout mismatch");
    }

    const layout = rt.closureLayout(L_2proc, &methods, &L_1proc.fields);

    fn __serialize__(self: ?*L_2proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_2proc.layout, state);
    }

    fn __deserialize__(self: ?*L_2proc, state: ?*rt.State) callconv(.c) ?*L_2proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_2proc.layout, state)));
    }

    fn new(G_1: ?*Conn, G_2: ?*anyopaque) callconv(.c) ?*L_2proc {
        const tmp: ?*L_2proc = @ptrCast(rt.new(L_2proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.h = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_3procD___call__(closure_: *rt.proc, continuation: *rt.Cont) callconv(.c) rt.R {
    const L_self: ?*L_3proc = @ptrCast(@alignCast(closure_));
    const C_cont: ?*rt.Cont = @ptrCast(@alignCast(continuation));
    const self: ?*Conn = @ptrCast(@alignCast(L_self.?.refs[0]));
    return self.?.class.closedG_local.?(self, C_cont);
}

fn L_3procD___deserialize__(self: ?*rt.proc, state: ?*rt.State) callconv(.c) *rt.proc {
    return rt.proc0_restore(&L_3procG_methods, self, state);
}

var L_3procG_methods: rt.Proc0Class = undefined;

const Conn = extern struct {
    class: *Class,
    next_: ?*B.Actor,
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
    _h: ?*anyopaque,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Conn) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Conn, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Conn, ?*rt.State) callconv(.c) ?*Conn,
        __resume__: ?*const fn (?*Conn) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*Conn) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*Conn) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*Conn, ?*rt.Cont) callconv(.c) rt.R,
        _on_openG_local: ?*const fn (?*Conn, ?*rt.Cont, ?*anyopaque) callconv(.c) rt.R,
        _on_closeG_local: ?*const fn (?*Conn, ?*rt.Cont, ?*anyopaque) callconv(.c) rt.R,
        closedG_local: ?*const fn (?*Conn, ?*rt.Cont) callconv(.c) rt.R,
        _on_open: ?*const fn (?*Conn, ?*anyopaque) callconv(.c) ?*B.Msg,
        _on_close: ?*const fn (?*Conn, ?*anyopaque) callconv(.c) ?*B.Msg,
        closed: ?*const fn (?*Conn) callconv(.c) ?*B.Msg,
    };

    fn __init__(self: ?*Conn) callconv(.c) ?*rt.NoneType {
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        self.?._h = null;
        return null;
    }

    fn _on_openG_local(self: ?*Conn, C_cont: ?*rt.Cont, h: ?*anyopaque) callconv(.c) rt.R {
        rt.store(&self.?._h, h);
        return rt.R_CONT(C_cont, null);
    }

    fn _on_closeG_local(self: ?*Conn, C_cont: ?*rt.Cont, h: ?*anyopaque) callconv(.c) rt.R {
        if (h == @as(?*anyopaque, @ptrCast(@alignCast(self.?._h)))) {
            self.?._h = null;
        }
        return rt.R_CONT(C_cont, null);
    }

    fn closedG_local(self: ?*Conn, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const N_12tmp: bool = @as(?*anyopaque, @ptrCast(@alignCast(self.?._h))) == null;
        return rt.R_CONT(C_cont, B.bool.box(N_12tmp));
    }

    fn _on_open(self: ?*Conn, h: ?*anyopaque) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_1proc.new(self, h));
    }

    fn _on_close(self: ?*Conn, h: ?*anyopaque) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_2proc.new(self, h));
    }

    fn closed(self: ?*Conn) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, rt.closure(L_3proc, &L_3procG_methods.methods, .{ self }));
    }

    fn __serialize__(self: ?*Conn, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        rt.serializeRaw(B.cptr, &self.?._h, state);
    }

    fn __deserialize__(self0: ?*Conn, state: ?*rt.State) callconv(.c) ?*Conn {
        const self: ?*Conn = self0 orelse create: {
            const new_: ?*Conn = rt.new(Conn, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        self.?._h = rt.deserializeRaw(B.cptr, state);
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*Conn = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new() callconv(.c) ?*Conn {
        const tmp: ?*Conn = @ptrCast(rt.new(Conn, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact() callconv(.c) ?*Conn {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*Conn = undefined;
        {
            const Try0 = struct {
                G_act: *?*Conn,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(Conn, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &Conn.GCfinalizer);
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

fn __init___g0() void {
    W_88module = @ptrCast(B.ShowD_cptr.witness.*);
    W_89module = @ptrCast(@alignCast(B.ShowD_list.new(@ptrCast(@alignCast(W_88module)))));
}

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(2200);
    if (done != 0) return;
    done = 1;
    cptr_fieldsQ___ext_init__();
    {
        Handle.methods.class.name = "cptr_fieldsQ_Handle";
        Handle.methods.class.superclass = &B.object.methods.class;
        if (Handle.methods.class.descriptor == 0) Handle.methods.class.descriptor = rt.descriptor(Handle);
        Handle.methods.__get_attr__ = @ptrCast(&Handle.__get_attr__);
        Handle.methods.G_init = @ptrCast(&Handle.G_init);
        Handle.methods.__init__ = @ptrCast(&Handle.__init__);
        Handle.methods.set = @ptrCast(&Handle.set);
        Handle.methods.clear = @ptrCast(&Handle.clear);
        Handle.methods.__serialize__ = @ptrCast(&Handle.__serialize__);
        Handle.methods.__deserialize__ = @ptrCast(&Handle.__deserialize__);
        rt.register(&Handle.methods);
    }
    {
        L_1proc.methods.class.name = "cptr_fieldsQ_L_1proc";
        L_1proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_1proc.methods.class.descriptor == 0) L_1proc.methods.class.descriptor = rt.descriptor(L_1proc);
        L_1proc.methods.__init__ = null;
        L_1proc.methods.__call__ = @ptrCast(&L_1proc.__call__);
        L_1proc.methods.__serialize__ = @ptrCast(&L_1proc.__serialize__);
        L_1proc.methods.__deserialize__ = @ptrCast(&L_1proc.__deserialize__);
        rt.register(&L_1proc.methods);
    }
    {
        L_2proc.methods.class.name = "cptr_fieldsQ_L_2proc";
        L_2proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_2proc.methods.class.descriptor == 0) L_2proc.methods.class.descriptor = rt.descriptor(L_2proc);
        L_2proc.methods.__init__ = null;
        L_2proc.methods.__call__ = @ptrCast(&L_2proc.__call__);
        L_2proc.methods.__serialize__ = @ptrCast(&L_2proc.__serialize__);
        L_2proc.methods.__deserialize__ = @ptrCast(&L_2proc.__deserialize__);
        rt.register(&L_2proc.methods);
    }
    rt.proc0_class_init(&L_3procG_methods, @constCast("cptr_fieldsQ_L_3proc"), rt.shape("$Proc0_R1"), &L_3procD___call__, &L_3procD___deserialize__);
    if (L_3procG_methods.methods.class.descriptor == 0) L_3procG_methods.methods.class.descriptor = rt.descriptor(rt.Proc0_R1);
    {
        Conn.methods.class.name = "cptr_fieldsQ_Conn";
        Conn.methods.class.superclass = &B.Actor.methods.class;
        Conn.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
        Conn.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
        Conn.methods.__startup__ = @ptrCast(B.Actor.methods.__startup__);
        Conn.methods.__startup__G_local = @ptrCast(B.Actor.methods.__startup__G_local);
        if (Conn.methods.class.descriptor == 0) Conn.methods.class.descriptor = rt.descriptor(Conn);
        Conn.methods.__init__ = @ptrCast(&Conn.__init__);
        Conn.methods._on_openG_local = @ptrCast(&Conn._on_openG_local);
        Conn.methods._on_closeG_local = @ptrCast(&Conn._on_closeG_local);
        Conn.methods.closedG_local = @ptrCast(&Conn.closedG_local);
        Conn.methods._on_open = @ptrCast(&Conn._on_open);
        Conn.methods._on_close = @ptrCast(&Conn._on_close);
        Conn.methods.closed = @ptrCast(&Conn.closed);
        Conn.methods.__serialize__ = @ptrCast(&Conn.__serialize__);
        Conn.methods.__deserialize__ = @ptrCast(&Conn.__deserialize__);
        rt.register(&Conn.methods);
    }
    __init___g0();
}

comptime { @export(&W_88module, .{ .name = "cptr_fieldsQ_W_88module" }); }
comptime { @export(&W_89module, .{ .name = "cptr_fieldsQ_W_89module" }); }
comptime { @export(&Handle.__get_attr__, .{ .name = "cptr_fieldsQ_HandleD___get_attr__" }); }
comptime { @export(&Handle.G_init, .{ .name = "cptr_fieldsQ_HandleG_init" }); }
comptime { @export(&Handle.__init__, .{ .name = "cptr_fieldsQ_HandleD___init__" }); }
comptime { @export(&Handle.set, .{ .name = "cptr_fieldsQ_HandleD_set" }); }
comptime { @export(&Handle.clear, .{ .name = "cptr_fieldsQ_HandleD_clear" }); }
comptime { @export(&Handle.__serialize__, .{ .name = "cptr_fieldsQ_HandleD___serialize__" }); }
comptime { @export(&Handle.__deserialize__, .{ .name = "cptr_fieldsQ_HandleD___deserialize__" }); }
comptime { @export(&Handle.new, .{ .name = "cptr_fieldsQ_HandleG_new" }); }
comptime { @export(&Handle.methods, .{ .name = "cptr_fieldsQ_HandleG_methods" }); }
comptime { @export(&handles, .{ .name = "cptr_fieldsQ_handles" }); }
comptime { @export(&first, .{ .name = "cptr_fieldsQ_first" }); }
comptime { @export(&size_of, .{ .name = "cptr_fieldsQ_size_of" }); }
comptime { @export(&same, .{ .name = "cptr_fieldsQ_same" }); }
comptime { @export(&describe, .{ .name = "cptr_fieldsQ_describe" }); }
comptime { @export(&nones, .{ .name = "cptr_fieldsQ_nones" }); }
comptime { @export(&kept, .{ .name = "cptr_fieldsQ_kept" }); }
comptime { @export(&truth, .{ .name = "cptr_fieldsQ_truth" }); }
comptime { @export(&L_1proc.__call__, .{ .name = "cptr_fieldsQ_L_1procD___call__" }); }
comptime { @export(&L_1proc.__serialize__, .{ .name = "cptr_fieldsQ_L_1procD___serialize__" }); }
comptime { @export(&L_1proc.__deserialize__, .{ .name = "cptr_fieldsQ_L_1procD___deserialize__" }); }
comptime { @export(&L_1proc.new, .{ .name = "cptr_fieldsQ_L_1procG_new" }); }
comptime { @export(&L_1proc.methods, .{ .name = "cptr_fieldsQ_L_1procG_methods" }); }
comptime { @export(&L_2proc.__call__, .{ .name = "cptr_fieldsQ_L_2procD___call__" }); }
comptime { @export(&L_2proc.__serialize__, .{ .name = "cptr_fieldsQ_L_2procD___serialize__" }); }
comptime { @export(&L_2proc.__deserialize__, .{ .name = "cptr_fieldsQ_L_2procD___deserialize__" }); }
comptime { @export(&L_2proc.new, .{ .name = "cptr_fieldsQ_L_2procG_new" }); }
comptime { @export(&L_2proc.methods, .{ .name = "cptr_fieldsQ_L_2procG_methods" }); }
comptime { @export(&L_3procD___call__, .{ .name = "cptr_fieldsQ_L_3procD___call__" }); }
comptime { @export(&L_3procD___deserialize__, .{ .name = "cptr_fieldsQ_L_3procD___deserialize__" }); }
comptime { @export(&L_3procG_methods, .{ .name = "cptr_fieldsQ_L_3procG_methods" }); }
comptime { @export(&Conn.__init__, .{ .name = "cptr_fieldsQ_ConnD___init__" }); }
comptime { @export(&Conn._on_openG_local, .{ .name = "cptr_fieldsQ_ConnD__on_openG_local" }); }
comptime { @export(&Conn._on_closeG_local, .{ .name = "cptr_fieldsQ_ConnD__on_closeG_local" }); }
comptime { @export(&Conn.closedG_local, .{ .name = "cptr_fieldsQ_ConnD_closedG_local" }); }
comptime { @export(&Conn._on_open, .{ .name = "cptr_fieldsQ_ConnD__on_open" }); }
comptime { @export(&Conn._on_close, .{ .name = "cptr_fieldsQ_ConnD__on_close" }); }
comptime { @export(&Conn.closed, .{ .name = "cptr_fieldsQ_ConnD_closed" }); }
comptime { @export(&Conn.__serialize__, .{ .name = "cptr_fieldsQ_ConnD___serialize__" }); }
comptime { @export(&Conn.__deserialize__, .{ .name = "cptr_fieldsQ_ConnD___deserialize__" }); }
comptime { @export(&Conn.GCfinalizer, .{ .name = "cptr_fieldsQ_ConnD_GCfinalizer" }); }
comptime { @export(&Conn.new, .{ .name = "cptr_fieldsQ_ConnG_new" }); }
comptime { @export(&Conn.methods, .{ .name = "cptr_fieldsQ_ConnG_methods" }); }
comptime { @export(&Conn.newact, .{ .name = "cptr_fieldsQ_ConnG_newact" }); }
comptime { @export(&done, .{ .name = "cptr_fieldsQ_done$" }); }
comptime { @export(&__init__, .{ .name = "cptr_fieldsQ___init__" }); }
