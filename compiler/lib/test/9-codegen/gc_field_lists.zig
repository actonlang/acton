const std = @import("std");
const rt = @import("acton_zig").rt;
const B = @import("__builtin__");
extern fn gc_field_listsQ___ext_init__() callconv(.c) void;

fn V_1closure_adapter(V_adapter: ?*rt.pure, V_1adapter: ?*rt.Cont) callconv(.c) rt.R {
    return rt.R_CONT(V_1adapter, @as(*const fn (rt.Word) callconv(.c) rt.Word, @ptrCast(rt.classOf(rt.pureG_class, V_adapter).__eval__))(V_adapter));
}

const Scalars = extern struct {
    class: *Class,
    s: ?*B.str,
    i: i64,
    f: f64,
    b: bool,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Scalars, i64, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Scalars, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Scalars, ?*rt.State) callconv(.c) ?*Scalars,
        __get_attr__: ?*const fn (?*Scalars, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Scalars) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Scalars, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "i")) {
            return @ptrCast(@alignCast(B.int.box(self.?.i)));
        }
        if (rt.strIs(name, "f")) {
            return @ptrCast(@alignCast(B.float.box(self.?.f)));
        }
        if (rt.strIs(name, "b")) {
            return @ptrCast(@alignCast(B.bool.box(self.?.b)));
        }
        if (rt.strIs(name, "s")) {
            return @ptrCast(@alignCast(self.?.s));
        }
        return null;
    }

    fn G_init(_: ?*Scalars) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Scalars, i: i64, s: ?*B.str) callconv(.c) ?*rt.NoneType {
        self.?.i = i;
        self.?.f = 0.5;
        self.?.b = true;
        self.?.s = s;
        return null;
    }

    fn __serialize__(self: ?*Scalars, state: ?*rt.State) callconv(.c) void {
        rt.serializeRaw(B.int, &self.?.i, state);
        rt.serializeRaw(B.float, &self.?.f, state);
        rt.serializeRaw(B.bool, &self.?.b, state);
        rt.step_serialize(self.?.s, state);
    }

    fn __deserialize__(self0: ?*Scalars, state: ?*rt.State) callconv(.c) ?*Scalars {
        const self: ?*Scalars = self0 orelse create: {
            const new_: ?*Scalars = rt.new(Scalars, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.i = rt.deserializeRaw(B.int, state);
        self.?.f = rt.deserializeRaw(B.float, state);
        self.?.b = rt.deserializeRaw(B.bool, state);
        rt.store(&self.?.s, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: i64, G_2: ?*B.str) callconv(.c) ?*Scalars {
        const tmp: ?*Scalars = @ptrCast(rt.new(Scalars, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1, G_2);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Fixed = extern struct {
    class: *Class,
    s: ?*B.str,
    a: i8,
    b: i16,
    c: i32,
    d: u8,
    e: u16,
    f: u32,
    g: u64,
    h: u8,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Fixed, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Fixed, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Fixed, ?*rt.State) callconv(.c) ?*Fixed,
        __get_attr__: ?*const fn (?*Fixed, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Fixed) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Fixed, name: ?*B.str) callconv(.c) ?*B.value {
        @setEvalBranchQuota(2050);
        if (rt.strIs(name, "a")) {
            return @ptrCast(@alignCast(B.i8.box(self.?.a)));
        }
        if (rt.strIs(name, "b")) {
            return @ptrCast(@alignCast(B.i16.box(self.?.b)));
        }
        if (rt.strIs(name, "c")) {
            return @ptrCast(@alignCast(B.i32.box(self.?.c)));
        }
        if (rt.strIs(name, "d")) {
            return @ptrCast(@alignCast(B.u8.box(self.?.d)));
        }
        if (rt.strIs(name, "e")) {
            return @ptrCast(@alignCast(B.u16.box(self.?.e)));
        }
        if (rt.strIs(name, "f")) {
            return @ptrCast(@alignCast(B.u32.box(self.?.f)));
        }
        if (rt.strIs(name, "g")) {
            return @ptrCast(@alignCast(B.u64.box(self.?.g)));
        }
        if (rt.strIs(name, "h")) {
            return @ptrCast(@alignCast(B.u1.box(self.?.h)));
        }
        if (rt.strIs(name, "s")) {
            return @ptrCast(@alignCast(self.?.s));
        }
        return null;
    }

    fn G_init(_: ?*Fixed) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Fixed, s: ?*B.str) callconv(.c) ?*rt.NoneType {
        @setEvalBranchQuota(1960);
        self.?.a = @as(i8, @intCast(rt.convert(B.i8, @as(i64, 1))));
        self.?.b = @as(i16, @intCast(rt.convert(B.i16, @as(i64, 2))));
        self.?.c = @as(i32, @intCast(rt.convert(B.i32, @as(i64, 3))));
        self.?.d = @as(u8, @intCast(rt.convert(B.u8, @as(i64, 4))));
        self.?.e = @as(u16, @intCast(rt.convert(B.u16, @as(i64, 5))));
        self.?.f = @as(u32, @intCast(rt.convert(B.u32, @as(i64, 6))));
        self.?.g = @as(u64, @intCast(rt.convert(B.u64, @as(i64, 7))));
        self.?.h = @as(u8, @intCast(rt.convert(B.u1, @as(i64, 1))));
        self.?.s = s;
        return null;
    }

    fn __serialize__(self: ?*Fixed, state: ?*rt.State) callconv(.c) void {
        rt.serializeRaw(B.i8, &self.?.a, state);
        rt.serializeRaw(B.i16, &self.?.b, state);
        rt.serializeRaw(B.i32, &self.?.c, state);
        rt.serializeRaw(B.u8, &self.?.d, state);
        rt.serializeRaw(B.u16, &self.?.e, state);
        rt.serializeRaw(B.u32, &self.?.f, state);
        rt.serializeRaw(B.u64, &self.?.g, state);
        rt.serializeRaw(B.u1, &self.?.h, state);
        rt.step_serialize(self.?.s, state);
    }

    fn __deserialize__(self0: ?*Fixed, state: ?*rt.State) callconv(.c) ?*Fixed {
        const self: ?*Fixed = self0 orelse create: {
            const new_: ?*Fixed = rt.new(Fixed, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.a = rt.deserializeRaw(B.i8, state);
        self.?.b = rt.deserializeRaw(B.i16, state);
        self.?.c = rt.deserializeRaw(B.i32, state);
        self.?.d = rt.deserializeRaw(B.u8, state);
        self.?.e = rt.deserializeRaw(B.u16, state);
        self.?.f = rt.deserializeRaw(B.u32, state);
        self.?.g = rt.deserializeRaw(B.u64, state);
        self.?.h = rt.deserializeRaw(B.u1, state);
        rt.store(&self.?.s, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*B.str) callconv(.c) ?*Fixed {
        const tmp: ?*Fixed = @ptrCast(rt.new(Fixed, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Optionals = extern struct {
    class: *Class,
    s: ?*B.str,
    ol: ?*B.list,
    optional_gc_field_listsQ_Optionals_0: bitpack struct(u64) { oi: bool = false, of: bool = false, ob: bool = false, o8: bool = false, _: u60 = 0 },
    oi: i64,
    of: f64,
    ob: bool,
    o8: u8,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Optionals, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Optionals, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Optionals, ?*rt.State) callconv(.c) ?*Optionals,
        __get_attr__: ?*const fn (?*Optionals, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Optionals) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Optionals, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "oi")) {
            return @ptrCast(@alignCast(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_Optionals_0.oi, self.?.oi).box()));
        }
        if (rt.strIs(name, "of")) {
            return @ptrCast(@alignCast(rt.Optional(B.float).of(self.?.optional_gc_field_listsQ_Optionals_0.of, self.?.of).box()));
        }
        if (rt.strIs(name, "ob")) {
            return @ptrCast(@alignCast(rt.Optional(B.bool).of(self.?.optional_gc_field_listsQ_Optionals_0.ob, self.?.ob).box()));
        }
        if (rt.strIs(name, "o8")) {
            return @ptrCast(@alignCast(rt.Optional(B.u8).of(self.?.optional_gc_field_listsQ_Optionals_0.o8, self.?.o8).box()));
        }
        if (rt.strIs(name, "s")) {
            return @ptrCast(@alignCast(self.?.s));
        }
        if (rt.strIs(name, "ol")) {
            return @ptrCast(@alignCast(self.?.ol));
        }
        return null;
    }

    fn G_init(_: ?*Optionals) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Optionals, s: ?*B.str) callconv(.c) ?*rt.NoneType {
        self.?.oi, self.?.optional_gc_field_listsQ_Optionals_0.oi = rt.Optional(B.int).some(1).parts();
        self.?.of, self.?.optional_gc_field_listsQ_Optionals_0.of = rt.Optional(B.float).none.parts();
        self.?.ob, self.?.optional_gc_field_listsQ_Optionals_0.ob = rt.Optional(B.bool).some(true).parts();
        self.?.o8, self.?.optional_gc_field_listsQ_Optionals_0.o8 = rt.Optional(B.u8).some(@as(u8, @intCast(rt.convert(B.u8, @as(i64, 4))))).parts();
        self.?.s = s;
        self.?.ol = null;
        return null;
    }

    fn __serialize__(self: ?*Optionals, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_Optionals_0.oi, self.?.oi).box(), state);
        rt.step_serialize(rt.Optional(B.float).of(self.?.optional_gc_field_listsQ_Optionals_0.of, self.?.of).box(), state);
        rt.step_serialize(rt.Optional(B.bool).of(self.?.optional_gc_field_listsQ_Optionals_0.ob, self.?.ob).box(), state);
        rt.step_serialize(rt.Optional(B.u8).of(self.?.optional_gc_field_listsQ_Optionals_0.o8, self.?.o8).box(), state);
        rt.step_serialize(self.?.s, state);
        rt.step_serialize(self.?.ol, state);
    }

    fn __deserialize__(self0: ?*Optionals, state: ?*rt.State) callconv(.c) ?*Optionals {
        const self: ?*Optionals = self0 orelse create: {
            const new_: ?*Optionals = rt.new(Optionals, &methods);
            rt.clearOptionals("optional_gc_field_listsQ_Optionals_0", new_);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.oi, self.?.optional_gc_field_listsQ_Optionals_0.oi = rt.Optional(B.int).fromBox(rt.step_deserialize(state)).parts();
        self.?.of, self.?.optional_gc_field_listsQ_Optionals_0.of = rt.Optional(B.float).fromBox(rt.step_deserialize(state)).parts();
        self.?.ob, self.?.optional_gc_field_listsQ_Optionals_0.ob = rt.Optional(B.bool).fromBox(rt.step_deserialize(state)).parts();
        self.?.o8, self.?.optional_gc_field_listsQ_Optionals_0.o8 = rt.Optional(B.u8).fromBox(rt.step_deserialize(state)).parts();
        rt.store(&self.?.s, @ptrCast(@alignCast(rt.step_deserialize(state))));
        rt.store(&self.?.ol, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*B.str) callconv(.c) ?*Optionals {
        const tmp: ?*Optionals = @ptrCast(rt.new(Optionals, &methods));
        rt.clearOptionals("optional_gc_field_listsQ_Optionals_0", tmp);
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Point = extern struct {
    class: *Class,
    x: i64,
    y: f64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Point, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Point, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Point, ?*rt.State) callconv(.c) ?*Point,
        __get_attr__: ?*const fn (?*Point, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Point) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Point, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "x")) {
            return @ptrCast(@alignCast(B.int.box(self.?.x)));
        }
        if (rt.strIs(name, "y")) {
            return @ptrCast(@alignCast(B.float.box(self.?.y)));
        }
        return null;
    }

    fn G_init(_: ?*Point) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Point, x: i64) callconv(.c) ?*rt.NoneType {
        self.?.x = x;
        self.?.y = 1.5;
        return null;
    }

    fn __serialize__(self: ?*Point, state: ?*rt.State) callconv(.c) void {
        rt.serializeRaw(B.int, &self.?.x, state);
        rt.serializeRaw(B.float, &self.?.y, state);
    }

    fn __deserialize__(self0: ?*Point, state: ?*rt.State) callconv(.c) ?*Point {
        const self: ?*Point = self0 orelse create: {
            const new_: ?*Point = rt.new(Point, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.x = rt.deserializeRaw(B.int, state);
        self.?.y = rt.deserializeRaw(B.float, state);
        return self;
    }

    fn new(G_1: i64) callconv(.c) ?*Point {
        const tmp: ?*Point = @ptrCast(rt.new(Point, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Holder = extern struct {
    class: *Class,
    item: rt.Word,
    count: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Holder, rt.Word) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Holder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Holder, ?*rt.State) callconv(.c) ?*Holder,
        __get_attr__: ?*const fn (?*Holder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Holder) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Holder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        if (rt.strIs(name, "count")) {
            return @ptrCast(@alignCast(B.int.box(self.?.count)));
        }
        return null;
    }

    fn G_init(_: ?*Holder) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Holder, item: rt.Word) callconv(.c) ?*rt.NoneType {
        self.?.item = item;
        self.?.count = 1;
        return null;
    }

    fn __serialize__(self: ?*Holder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
        rt.serializeRaw(B.int, &self.?.count, state);
    }

    fn __deserialize__(self0: ?*Holder, state: ?*rt.State) callconv(.c) ?*Holder {
        const self: ?*Holder = self0 orelse create: {
            const new_: ?*Holder = rt.new(Holder, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.count = rt.deserializeRaw(B.int, state);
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
    count: i64,
    name: ?*B.str,
    extra: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*IntHolder, i64, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*IntHolder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*IntHolder, ?*rt.State) callconv(.c) ?*IntHolder,
        __get_attr__: ?*const fn (?*IntHolder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*IntHolder) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*IntHolder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        if (rt.strIs(name, "count")) {
            return @ptrCast(@alignCast(B.int.box(self.?.count)));
        }
        if (rt.strIs(name, "extra")) {
            return @ptrCast(@alignCast(B.int.box(self.?.extra)));
        }
        if (rt.strIs(name, "name")) {
            return @ptrCast(@alignCast(self.?.name));
        }
        return null;
    }

    fn G_init(self: ?*IntHolder) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*IntHolder, item: i64, name: ?*B.str) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.__init__.?(@ptrCast(@alignCast(self)), B.int.box(item));
        self.?.extra = 2;
        self.?.name = name;
        return null;
    }

    fn __serialize__(self: ?*IntHolder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
        rt.serializeRaw(B.int, &self.?.count, state);
        rt.serializeRaw(B.int, &self.?.extra, state);
        rt.step_serialize(self.?.name, state);
    }

    fn __deserialize__(self0: ?*IntHolder, state: ?*rt.State) callconv(.c) ?*IntHolder {
        const self: ?*IntHolder = self0 orelse create: {
            const new_: ?*IntHolder = rt.new(IntHolder, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.count = rt.deserializeRaw(B.int, state);
        self.?.extra = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.name, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: i64, G_2: ?*B.str) callconv(.c) ?*IntHolder {
        const tmp: ?*IntHolder = @ptrCast(rt.new(IntHolder, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1, G_2);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const OptHolder = extern struct {
    class: *Class,
    item: rt.FieldOr(Holder, "item", rt.Word),
    count: i64,
    optional_gc_field_listsQ_OptHolder_0: bitpack struct(u64) { o: bool = false, _: u63 = 0 },
    o: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*OptHolder, ?*B.int) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*OptHolder, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*OptHolder, ?*rt.State) callconv(.c) ?*OptHolder,
        __get_attr__: ?*const fn (?*OptHolder, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*OptHolder) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*OptHolder, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "item")) {
            return @ptrCast(@alignCast(self.?.item));
        }
        if (rt.strIs(name, "count")) {
            return @ptrCast(@alignCast(B.int.box(self.?.count)));
        }
        if (rt.strIs(name, "o")) {
            return @ptrCast(@alignCast(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_OptHolder_0.o, self.?.o).box()));
        }
        return null;
    }

    fn G_init(self: ?*OptHolder) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*OptHolder, item: ?*B.int) callconv(.c) ?*rt.NoneType {
        _ = Holder.methods.__init__.?(@ptrCast(@alignCast(self)), item);
        self.?.o, self.?.optional_gc_field_listsQ_OptHolder_0.o = rt.Optional(B.int).fromBox(item).parts();
        return null;
    }

    fn __serialize__(self: ?*OptHolder, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.item, state);
        rt.serializeRaw(B.int, &self.?.count, state);
        rt.step_serialize(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_OptHolder_0.o, self.?.o).box(), state);
    }

    fn __deserialize__(self0: ?*OptHolder, state: ?*rt.State) callconv(.c) ?*OptHolder {
        const self: ?*OptHolder = self0 orelse create: {
            const new_: ?*OptHolder = rt.new(OptHolder, &methods);
            rt.clearOptionals("optional_gc_field_listsQ_OptHolder_0", new_);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.item, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.count = rt.deserializeRaw(B.int, state);
        self.?.o, self.?.optional_gc_field_listsQ_OptHolder_0.o = rt.Optional(B.int).fromBox(rt.step_deserialize(state)).parts();
        return self;
    }

    fn new(G_1: ?*B.int) callconv(.c) ?*OptHolder {
        const tmp: ?*OptHolder = @ptrCast(rt.new(OptHolder, &methods));
        rt.clearOptionals("optional_gc_field_listsQ_OptHolder_0", tmp);
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    export fn gc_field_listsQ_OptHolderG_new_optional(G_1: rt.Optional(B.int)) callconv(.c) ?*OptHolder {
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
        _ = Pair.methods.__init__.?(@ptrCast(@alignCast(self)), B.bool.box(true), B.bool.box(false));
        return null;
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

const Wide = extern struct {
    class: *Class,
    f1: ?*B.str,
    f3: ?*B.str,
    f5: ?*B.str,
    f7: ?*B.str,
    f9: ?*B.str,
    f11: ?*B.str,
    f13: ?*B.str,
    f15: ?*B.str,
    f17: ?*B.str,
    f19: ?*B.str,
    f21: ?*B.str,
    f23: ?*B.str,
    f25: ?*B.str,
    f27: ?*B.str,
    f29: ?*B.str,
    f31: ?*B.str,
    f33: ?*B.str,
    f35: ?*B.str,
    f37: ?*B.str,
    f39: ?*B.str,
    f41: ?*B.str,
    f43: ?*B.str,
    f45: ?*B.str,
    f47: ?*B.str,
    f49: ?*B.str,
    f51: ?*B.str,
    f53: ?*B.str,
    f55: ?*B.str,
    f57: ?*B.str,
    f59: ?*B.str,
    f61: ?*B.str,
    f63: ?*B.str,
    f65: ?*B.str,
    f67: ?*B.str,
    f69: ?*B.str,
    f0: i64,
    f2: i64,
    f4: i64,
    f6: i64,
    f8: i64,
    f10: i64,
    f12: i64,
    f14: i64,
    f16: i64,
    f18: i64,
    f20: i64,
    f22: i64,
    f24: i64,
    f26: i64,
    f28: i64,
    f30: i64,
    f32: i64,
    f34: i64,
    f36: i64,
    f38: i64,
    f40: i64,
    f42: i64,
    f44: i64,
    f46: i64,
    f48: i64,
    f50: i64,
    f52: i64,
    f54: i64,
    f56: i64,
    f58: i64,
    f60: i64,
    f62: i64,
    f64: i64,
    f66: i64,
    f68: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Wide, i64, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Wide, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Wide, ?*rt.State) callconv(.c) ?*Wide,
        __get_attr__: ?*const fn (?*Wide, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Wide) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Wide, name: ?*B.str) callconv(.c) ?*B.value {
        @setEvalBranchQuota(8350);
        if (rt.strIs(name, "f0")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f0)));
        }
        if (rt.strIs(name, "f1")) {
            return @ptrCast(@alignCast(self.?.f1));
        }
        if (rt.strIs(name, "f2")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f2)));
        }
        if (rt.strIs(name, "f3")) {
            return @ptrCast(@alignCast(self.?.f3));
        }
        if (rt.strIs(name, "f4")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f4)));
        }
        if (rt.strIs(name, "f5")) {
            return @ptrCast(@alignCast(self.?.f5));
        }
        if (rt.strIs(name, "f6")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f6)));
        }
        if (rt.strIs(name, "f7")) {
            return @ptrCast(@alignCast(self.?.f7));
        }
        if (rt.strIs(name, "f8")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f8)));
        }
        if (rt.strIs(name, "f9")) {
            return @ptrCast(@alignCast(self.?.f9));
        }
        if (rt.strIs(name, "f10")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f10)));
        }
        if (rt.strIs(name, "f11")) {
            return @ptrCast(@alignCast(self.?.f11));
        }
        if (rt.strIs(name, "f12")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f12)));
        }
        if (rt.strIs(name, "f13")) {
            return @ptrCast(@alignCast(self.?.f13));
        }
        if (rt.strIs(name, "f14")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f14)));
        }
        if (rt.strIs(name, "f15")) {
            return @ptrCast(@alignCast(self.?.f15));
        }
        if (rt.strIs(name, "f16")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f16)));
        }
        if (rt.strIs(name, "f17")) {
            return @ptrCast(@alignCast(self.?.f17));
        }
        if (rt.strIs(name, "f18")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f18)));
        }
        if (rt.strIs(name, "f19")) {
            return @ptrCast(@alignCast(self.?.f19));
        }
        if (rt.strIs(name, "f20")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f20)));
        }
        if (rt.strIs(name, "f21")) {
            return @ptrCast(@alignCast(self.?.f21));
        }
        if (rt.strIs(name, "f22")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f22)));
        }
        if (rt.strIs(name, "f23")) {
            return @ptrCast(@alignCast(self.?.f23));
        }
        if (rt.strIs(name, "f24")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f24)));
        }
        if (rt.strIs(name, "f25")) {
            return @ptrCast(@alignCast(self.?.f25));
        }
        if (rt.strIs(name, "f26")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f26)));
        }
        if (rt.strIs(name, "f27")) {
            return @ptrCast(@alignCast(self.?.f27));
        }
        if (rt.strIs(name, "f28")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f28)));
        }
        if (rt.strIs(name, "f29")) {
            return @ptrCast(@alignCast(self.?.f29));
        }
        if (rt.strIs(name, "f30")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f30)));
        }
        if (rt.strIs(name, "f31")) {
            return @ptrCast(@alignCast(self.?.f31));
        }
        if (rt.strIs(name, "f32")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f32)));
        }
        if (rt.strIs(name, "f33")) {
            return @ptrCast(@alignCast(self.?.f33));
        }
        if (rt.strIs(name, "f34")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f34)));
        }
        if (rt.strIs(name, "f35")) {
            return @ptrCast(@alignCast(self.?.f35));
        }
        if (rt.strIs(name, "f36")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f36)));
        }
        if (rt.strIs(name, "f37")) {
            return @ptrCast(@alignCast(self.?.f37));
        }
        if (rt.strIs(name, "f38")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f38)));
        }
        if (rt.strIs(name, "f39")) {
            return @ptrCast(@alignCast(self.?.f39));
        }
        if (rt.strIs(name, "f40")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f40)));
        }
        if (rt.strIs(name, "f41")) {
            return @ptrCast(@alignCast(self.?.f41));
        }
        if (rt.strIs(name, "f42")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f42)));
        }
        if (rt.strIs(name, "f43")) {
            return @ptrCast(@alignCast(self.?.f43));
        }
        if (rt.strIs(name, "f44")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f44)));
        }
        if (rt.strIs(name, "f45")) {
            return @ptrCast(@alignCast(self.?.f45));
        }
        if (rt.strIs(name, "f46")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f46)));
        }
        if (rt.strIs(name, "f47")) {
            return @ptrCast(@alignCast(self.?.f47));
        }
        if (rt.strIs(name, "f48")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f48)));
        }
        if (rt.strIs(name, "f49")) {
            return @ptrCast(@alignCast(self.?.f49));
        }
        if (rt.strIs(name, "f50")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f50)));
        }
        if (rt.strIs(name, "f51")) {
            return @ptrCast(@alignCast(self.?.f51));
        }
        if (rt.strIs(name, "f52")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f52)));
        }
        if (rt.strIs(name, "f53")) {
            return @ptrCast(@alignCast(self.?.f53));
        }
        if (rt.strIs(name, "f54")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f54)));
        }
        if (rt.strIs(name, "f55")) {
            return @ptrCast(@alignCast(self.?.f55));
        }
        if (rt.strIs(name, "f56")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f56)));
        }
        if (rt.strIs(name, "f57")) {
            return @ptrCast(@alignCast(self.?.f57));
        }
        if (rt.strIs(name, "f58")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f58)));
        }
        if (rt.strIs(name, "f59")) {
            return @ptrCast(@alignCast(self.?.f59));
        }
        if (rt.strIs(name, "f60")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f60)));
        }
        if (rt.strIs(name, "f61")) {
            return @ptrCast(@alignCast(self.?.f61));
        }
        if (rt.strIs(name, "f62")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f62)));
        }
        if (rt.strIs(name, "f63")) {
            return @ptrCast(@alignCast(self.?.f63));
        }
        if (rt.strIs(name, "f64")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f64)));
        }
        if (rt.strIs(name, "f65")) {
            return @ptrCast(@alignCast(self.?.f65));
        }
        if (rt.strIs(name, "f66")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f66)));
        }
        if (rt.strIs(name, "f67")) {
            return @ptrCast(@alignCast(self.?.f67));
        }
        if (rt.strIs(name, "f68")) {
            return @ptrCast(@alignCast(B.int.box(self.?.f68)));
        }
        if (rt.strIs(name, "f69")) {
            return @ptrCast(@alignCast(self.?.f69));
        }
        return null;
    }

    fn G_init(_: ?*Wide) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Wide, n: i64, s: ?*B.str) callconv(.c) ?*rt.NoneType {
        self.?.f0 = n;
        self.?.f1 = s;
        self.?.f2 = n;
        self.?.f3 = s;
        self.?.f4 = n;
        self.?.f5 = s;
        self.?.f6 = n;
        self.?.f7 = s;
        self.?.f8 = n;
        self.?.f9 = s;
        self.?.f10 = n;
        self.?.f11 = s;
        self.?.f12 = n;
        self.?.f13 = s;
        self.?.f14 = n;
        self.?.f15 = s;
        self.?.f16 = n;
        self.?.f17 = s;
        self.?.f18 = n;
        self.?.f19 = s;
        self.?.f20 = n;
        self.?.f21 = s;
        self.?.f22 = n;
        self.?.f23 = s;
        self.?.f24 = n;
        self.?.f25 = s;
        self.?.f26 = n;
        self.?.f27 = s;
        self.?.f28 = n;
        self.?.f29 = s;
        self.?.f30 = n;
        self.?.f31 = s;
        self.?.f32 = n;
        self.?.f33 = s;
        self.?.f34 = n;
        self.?.f35 = s;
        self.?.f36 = n;
        self.?.f37 = s;
        self.?.f38 = n;
        self.?.f39 = s;
        self.?.f40 = n;
        self.?.f41 = s;
        self.?.f42 = n;
        self.?.f43 = s;
        self.?.f44 = n;
        self.?.f45 = s;
        self.?.f46 = n;
        self.?.f47 = s;
        self.?.f48 = n;
        self.?.f49 = s;
        self.?.f50 = n;
        self.?.f51 = s;
        self.?.f52 = n;
        self.?.f53 = s;
        self.?.f54 = n;
        self.?.f55 = s;
        self.?.f56 = n;
        self.?.f57 = s;
        self.?.f58 = n;
        self.?.f59 = s;
        self.?.f60 = n;
        self.?.f61 = s;
        self.?.f62 = n;
        self.?.f63 = s;
        self.?.f64 = n;
        self.?.f65 = s;
        self.?.f66 = n;
        self.?.f67 = s;
        self.?.f68 = n;
        self.?.f69 = s;
        return null;
    }

    fn __serialize__(self: ?*Wide, state: ?*rt.State) callconv(.c) void {
        @setEvalBranchQuota(3100);
        rt.serializeRaw(B.int, &self.?.f0, state);
        rt.step_serialize(self.?.f1, state);
        rt.serializeRaw(B.int, &self.?.f2, state);
        rt.step_serialize(self.?.f3, state);
        rt.serializeRaw(B.int, &self.?.f4, state);
        rt.step_serialize(self.?.f5, state);
        rt.serializeRaw(B.int, &self.?.f6, state);
        rt.step_serialize(self.?.f7, state);
        rt.serializeRaw(B.int, &self.?.f8, state);
        rt.step_serialize(self.?.f9, state);
        rt.serializeRaw(B.int, &self.?.f10, state);
        rt.step_serialize(self.?.f11, state);
        rt.serializeRaw(B.int, &self.?.f12, state);
        rt.step_serialize(self.?.f13, state);
        rt.serializeRaw(B.int, &self.?.f14, state);
        rt.step_serialize(self.?.f15, state);
        rt.serializeRaw(B.int, &self.?.f16, state);
        rt.step_serialize(self.?.f17, state);
        rt.serializeRaw(B.int, &self.?.f18, state);
        rt.step_serialize(self.?.f19, state);
        rt.serializeRaw(B.int, &self.?.f20, state);
        rt.step_serialize(self.?.f21, state);
        rt.serializeRaw(B.int, &self.?.f22, state);
        rt.step_serialize(self.?.f23, state);
        rt.serializeRaw(B.int, &self.?.f24, state);
        rt.step_serialize(self.?.f25, state);
        rt.serializeRaw(B.int, &self.?.f26, state);
        rt.step_serialize(self.?.f27, state);
        rt.serializeRaw(B.int, &self.?.f28, state);
        rt.step_serialize(self.?.f29, state);
        rt.serializeRaw(B.int, &self.?.f30, state);
        rt.step_serialize(self.?.f31, state);
        rt.serializeRaw(B.int, &self.?.f32, state);
        rt.step_serialize(self.?.f33, state);
        rt.serializeRaw(B.int, &self.?.f34, state);
        rt.step_serialize(self.?.f35, state);
        rt.serializeRaw(B.int, &self.?.f36, state);
        rt.step_serialize(self.?.f37, state);
        rt.serializeRaw(B.int, &self.?.f38, state);
        rt.step_serialize(self.?.f39, state);
        rt.serializeRaw(B.int, &self.?.f40, state);
        rt.step_serialize(self.?.f41, state);
        rt.serializeRaw(B.int, &self.?.f42, state);
        rt.step_serialize(self.?.f43, state);
        rt.serializeRaw(B.int, &self.?.f44, state);
        rt.step_serialize(self.?.f45, state);
        rt.serializeRaw(B.int, &self.?.f46, state);
        rt.step_serialize(self.?.f47, state);
        rt.serializeRaw(B.int, &self.?.f48, state);
        rt.step_serialize(self.?.f49, state);
        rt.serializeRaw(B.int, &self.?.f50, state);
        rt.step_serialize(self.?.f51, state);
        rt.serializeRaw(B.int, &self.?.f52, state);
        rt.step_serialize(self.?.f53, state);
        rt.serializeRaw(B.int, &self.?.f54, state);
        rt.step_serialize(self.?.f55, state);
        rt.serializeRaw(B.int, &self.?.f56, state);
        rt.step_serialize(self.?.f57, state);
        rt.serializeRaw(B.int, &self.?.f58, state);
        rt.step_serialize(self.?.f59, state);
        rt.serializeRaw(B.int, &self.?.f60, state);
        rt.step_serialize(self.?.f61, state);
        rt.serializeRaw(B.int, &self.?.f62, state);
        rt.step_serialize(self.?.f63, state);
        rt.serializeRaw(B.int, &self.?.f64, state);
        rt.step_serialize(self.?.f65, state);
        rt.serializeRaw(B.int, &self.?.f66, state);
        rt.step_serialize(self.?.f67, state);
        rt.serializeRaw(B.int, &self.?.f68, state);
        rt.step_serialize(self.?.f69, state);
    }

    fn __deserialize__(self0: ?*Wide, state: ?*rt.State) callconv(.c) ?*Wide {
        @setEvalBranchQuota(6340);
        const self: ?*Wide = self0 orelse create: {
            const new_: ?*Wide = rt.new(Wide, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.f0 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f1, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f2 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f3, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f4 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f5, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f6 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f7, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f8 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f9, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f10 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f11, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f12 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f13, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f14 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f15, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f16 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f17, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f18 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f19, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f20 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f21, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f22 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f23, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f24 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f25, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f26 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f27, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f28 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f29, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f30 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f31, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f32 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f33, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f34 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f35, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f36 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f37, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f38 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f39, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f40 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f41, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f42 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f43, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f44 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f45, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f46 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f47, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f48 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f49, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f50 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f51, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f52 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f53, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f54 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f55, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f56 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f57, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f58 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f59, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f60 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f61, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f62 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f63, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f64 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f65, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f66 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f67, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.f68 = rt.deserializeRaw(B.int, state);
        rt.store(&self.?.f69, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: i64, G_2: ?*B.str) callconv(.c) ?*Wide {
        const tmp: ?*Wide = @ptrCast(rt.new(Wide, &methods));
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1, G_2);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const SubOptionals = extern struct {
    class: *Class,
    s: ?*B.str,
    ol: ?*B.list,
    optional_gc_field_listsQ_Optionals_0: rt.FieldOr(Optionals, "optional_gc_field_listsQ_Optionals_0", void),
    oi: rt.FieldOr(Optionals, "oi", ?*B.int),
    of: rt.FieldOr(Optionals, "of", ?*B.float),
    ob: rt.FieldOr(Optionals, "ob", ?*B.bool),
    o8: rt.FieldOr(Optionals, "o8", ?*B.u8),
    t: ?*B.str,
    optional_gc_field_listsQ_SubOptionals_0: bitpack struct(u64) { oj: bool = false, _: u63 = 0 },
    oj: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*SubOptionals, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*SubOptionals, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*SubOptionals, ?*rt.State) callconv(.c) ?*SubOptionals,
        __get_attr__: ?*const fn (?*SubOptionals, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*SubOptionals) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*SubOptionals, name: ?*B.str) callconv(.c) ?*B.value {
        @setEvalBranchQuota(2170);
        if (rt.strIs(name, "oi")) {
            return @ptrCast(@alignCast(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_Optionals_0.oi, self.?.oi).box()));
        }
        if (rt.strIs(name, "of")) {
            return @ptrCast(@alignCast(rt.Optional(B.float).of(self.?.optional_gc_field_listsQ_Optionals_0.of, self.?.of).box()));
        }
        if (rt.strIs(name, "ob")) {
            return @ptrCast(@alignCast(rt.Optional(B.bool).of(self.?.optional_gc_field_listsQ_Optionals_0.ob, self.?.ob).box()));
        }
        if (rt.strIs(name, "o8")) {
            return @ptrCast(@alignCast(rt.Optional(B.u8).of(self.?.optional_gc_field_listsQ_Optionals_0.o8, self.?.o8).box()));
        }
        if (rt.strIs(name, "s")) {
            return @ptrCast(@alignCast(self.?.s));
        }
        if (rt.strIs(name, "ol")) {
            return @ptrCast(@alignCast(self.?.ol));
        }
        if (rt.strIs(name, "oj")) {
            return @ptrCast(@alignCast(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_SubOptionals_0.oj, self.?.oj).box()));
        }
        if (rt.strIs(name, "t")) {
            return @ptrCast(@alignCast(self.?.t));
        }
        return null;
    }

    fn G_init(self: ?*SubOptionals) callconv(.c) ?*rt.NoneType {
        _ = Optionals.methods.G_init.?(@ptrCast(@alignCast(self)));
        return null;
    }

    fn __init__(self: ?*SubOptionals, s: ?*B.str) callconv(.c) ?*rt.NoneType {
        _ = Optionals.methods.__init__.?(@ptrCast(@alignCast(self)), s);
        self.?.oj, self.?.optional_gc_field_listsQ_SubOptionals_0.oj = rt.Optional(B.int).some(2).parts();
        self.?.t = s;
        return null;
    }

    fn __serialize__(self: ?*SubOptionals, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_Optionals_0.oi, self.?.oi).box(), state);
        rt.step_serialize(rt.Optional(B.float).of(self.?.optional_gc_field_listsQ_Optionals_0.of, self.?.of).box(), state);
        rt.step_serialize(rt.Optional(B.bool).of(self.?.optional_gc_field_listsQ_Optionals_0.ob, self.?.ob).box(), state);
        rt.step_serialize(rt.Optional(B.u8).of(self.?.optional_gc_field_listsQ_Optionals_0.o8, self.?.o8).box(), state);
        rt.step_serialize(self.?.s, state);
        rt.step_serialize(self.?.ol, state);
        rt.step_serialize(rt.Optional(B.int).of(self.?.optional_gc_field_listsQ_SubOptionals_0.oj, self.?.oj).box(), state);
        rt.step_serialize(self.?.t, state);
    }

    fn __deserialize__(self0: ?*SubOptionals, state: ?*rt.State) callconv(.c) ?*SubOptionals {
        @setEvalBranchQuota(2110);
        const self: ?*SubOptionals = self0 orelse create: {
            const new_: ?*SubOptionals = rt.new(SubOptionals, &methods);
            rt.clearOptionals("optional_gc_field_listsQ_Optionals_0", new_);
            rt.clearOptionals("optional_gc_field_listsQ_SubOptionals_0", new_);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        self.?.oi, self.?.optional_gc_field_listsQ_Optionals_0.oi = rt.Optional(B.int).fromBox(rt.step_deserialize(state)).parts();
        self.?.of, self.?.optional_gc_field_listsQ_Optionals_0.of = rt.Optional(B.float).fromBox(rt.step_deserialize(state)).parts();
        self.?.ob, self.?.optional_gc_field_listsQ_Optionals_0.ob = rt.Optional(B.bool).fromBox(rt.step_deserialize(state)).parts();
        self.?.o8, self.?.optional_gc_field_listsQ_Optionals_0.o8 = rt.Optional(B.u8).fromBox(rt.step_deserialize(state)).parts();
        rt.store(&self.?.s, @ptrCast(@alignCast(rt.step_deserialize(state))));
        rt.store(&self.?.ol, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.oj, self.?.optional_gc_field_listsQ_SubOptionals_0.oj = rt.Optional(B.int).fromBox(rt.step_deserialize(state)).parts();
        rt.store(&self.?.t, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn new(G_1: ?*B.str) callconv(.c) ?*SubOptionals {
        const tmp: ?*SubOptionals = @ptrCast(rt.new(SubOptionals, &methods));
        rt.clearOptionals("optional_gc_field_listsQ_Optionals_0", tmp);
        rt.clearOptionals("optional_gc_field_listsQ_SubOptionals_0", tmp);
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Fault = extern struct {
    class: *Class,
    error_message: ?*B.str,
    _exception_show: ?*B.value,
    code: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Fault, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Fault, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Fault, ?*rt.State) callconv(.c) ?*Fault,
        _name: ?*const fn (?*Fault) callconv(.c) ?*B.str,
        __get_attr__: ?*const fn (?*Fault, ?*B.str) callconv(.c) ?*B.value,
        G_init: ?*const fn (?*Fault) callconv(.c) ?*rt.NoneType,
    };

    fn __get_attr__(self: ?*Fault, name: ?*B.str) callconv(.c) ?*B.value {
        if (rt.strIs(name, "error_message")) {
            return @ptrCast(@alignCast(self.?.error_message));
        }
        if (rt.strIs(name, "_exception_show")) {
            return @ptrCast(@alignCast(self.?._exception_show));
        }
        if (rt.strIs(name, "code")) {
            return @ptrCast(@alignCast(B.int.box(self.?.code)));
        }
        return null;
    }

    fn G_init(_: ?*Fault) callconv(.c) ?*rt.NoneType {
        return null;
    }

    fn __init__(self: ?*Fault, code: i64) callconv(.c) ?*rt.NoneType {
        self.?.error_message = rt.str("fault");
        self.?.code = code;
        return null;
    }

    fn __serialize__(self: ?*Fault, state: ?*rt.State) callconv(.c) void {
        rt.step_serialize(self.?.error_message, state);
        rt.step_serialize(self.?._exception_show, state);
        rt.serializeRaw(B.int, &self.?.code, state);
    }

    fn __deserialize__(self0: ?*Fault, state: ?*rt.State) callconv(.c) ?*Fault {
        const self: ?*Fault = self0 orelse create: {
            const new_: ?*Fault = rt.new(Fault, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        rt.store(&self.?.error_message, @ptrCast(@alignCast(rt.step_deserialize(state))));
        rt.store(&self.?._exception_show, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.code = rt.deserializeRaw(B.int, state);
        return self;
    }

    fn new(G_1: i64) callconv(.c) ?*Fault {
        const tmp: ?*Fault = @ptrCast(rt.new(Fault, &methods));
        tmp.?._exception_show = null;
        _ = methods.G_init.?(tmp);
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Native = @compileError("the layout of class Native is written in C: it belongs in Zig, in the .ext.zig of its module");

const L_1pure = extern struct {
    class: *Class,
    s: ?*B.str,
    k: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_1pure, i64, ?*B.str) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_1pure, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_1pure, ?*rt.State) callconv(.c) ?*L_1pure,
        __call__: ?*const fn (?*L_1pure, ?*rt.Cont) callconv(.c) rt.R,
        __eval__: ?*const fn (?*L_1pure) callconv(.c) ?*rt.tuple,
    };

    fn __eval__(L_self: ?*L_1pure) callconv(.c) ?*rt.tuple {
        const k: i64 = L_self.?.k;
        const s: ?*B.str = L_self.?.s;
        return rt.newTuple(&.{ B.int.box(k), s });
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_1pure, "k"), .size = @sizeOf(@FieldType(L_1pure, "k")), .class_id = rt.I64_ID },
        .{ .offset = @offsetOf(L_1pure, "s"), .size = @sizeOf(@FieldType(L_1pure, "s")), .class_id = rt.CLOSURE_REF },
    };

    const layout = rt.closureLayout(L_1pure, &methods, &L_1pure.fields);

    fn __serialize__(self: ?*L_1pure, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_1pure.layout, state);
    }

    fn __deserialize__(self: ?*L_1pure, state: ?*rt.State) callconv(.c) ?*L_1pure {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_1pure.layout, state)));
    }

    fn new(G_1: i64, G_2: ?*B.str) callconv(.c) ?*L_1pure {
        const tmp: ?*L_1pure = @ptrCast(rt.new(L_1pure, &methods));
        tmp.?.k = G_1;
        tmp.?.s = @ptrCast(@alignCast(G_2));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn capture(k: i64, s: ?*B.str) callconv(.c) ?*rt.pure {
    return @ptrCast(@alignCast(L_1pure.new(k, s)));
}

const L_2proc = extern struct {
    class: *Class,
    self: ?*Worker,
    n: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_2proc, ?*Worker, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_2proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_2proc, ?*rt.State) callconv(.c) ?*L_2proc,
        __call__: ?*const fn (?*L_2proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_2proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Worker = L_self.?.self;
        const n: i64 = L_self.?.n;
        return self.?.class.workG_local.?(self, C_cont, n);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_2proc, "self"), .size = @sizeOf(@FieldType(L_2proc, "self")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_2proc, "n"), .size = @sizeOf(@FieldType(L_2proc, "n")), .class_id = rt.I64_ID },
    };

    const layout = rt.closureLayout(L_2proc, &methods, &L_2proc.fields);

    fn __serialize__(self: ?*L_2proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_2proc.layout, state);
    }

    fn __deserialize__(self: ?*L_2proc, state: ?*rt.State) callconv(.c) ?*L_2proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_2proc.layout, state)));
    }

    fn new(G_1: ?*Worker, G_2: i64) callconv(.c) ?*L_2proc {
        const tmp: ?*L_2proc = @ptrCast(rt.new(L_2proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.n = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_3C_2cont(self: ?*Counter, total: i64, C_cont: ?*rt.Cont, _: ?*rt.NoneType) callconv(.c) rt.R {
    self.?.count = self.?.count +% total;
    self.?.ratio = self.?.ratio / 2.0;
    return rt.R_CONT(C_cont, B.int.box(total));
}

const L_7Cont = extern struct {
    class: *Class,
    N_2iter: ?*B.Iterator,
    self: ?*Counter,
    C_cont: ?*rt.Cont,
    total: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_7Cont, i64, ?*B.Iterator, ?*Counter, ?*rt.Cont) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_7Cont, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_7Cont, ?*rt.State) callconv(.c) ?*L_7Cont,
        __call__: ?*const fn (?*L_7Cont, ?*rt.NoneType) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_7Cont, G_skip: ?*rt.NoneType) callconv(.c) rt.R {
        const total: i64 = L_self.?.total;
        const N_2iter: ?*B.Iterator = L_self.?.N_2iter;
        const self: ?*Counter = L_self.?.self;
        const C_cont: ?*rt.Cont = L_self.?.C_cont;
        return L_4C_4loop(N_2iter, self, C_cont, G_skip, total);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_7Cont, "total"), .size = @sizeOf(@FieldType(L_7Cont, "total")), .class_id = rt.I64_ID },
        .{ .offset = @offsetOf(L_7Cont, "N_2iter"), .size = @sizeOf(@FieldType(L_7Cont, "N_2iter")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_7Cont, "self"), .size = @sizeOf(@FieldType(L_7Cont, "self")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_7Cont, "C_cont"), .size = @sizeOf(@FieldType(L_7Cont, "C_cont")), .class_id = rt.CLOSURE_REF },
    };

    const layout = rt.closureLayout(L_7Cont, &methods, &L_7Cont.fields);

    fn __serialize__(self: ?*L_7Cont, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_7Cont.layout, state);
    }

    fn __deserialize__(self: ?*L_7Cont, state: ?*rt.State) callconv(.c) ?*L_7Cont {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_7Cont.layout, state)));
    }

    fn new(G_1: i64, G_2: ?*B.Iterator, G_3: ?*Counter, G_4: ?*rt.Cont) callconv(.c) ?*L_7Cont {
        const tmp: ?*L_7Cont = @ptrCast(rt.new(L_7Cont, &methods));
        tmp.?.total = G_1;
        tmp.?.N_2iter = @ptrCast(@alignCast(G_2));
        tmp.?.self = @ptrCast(@alignCast(G_3));
        tmp.?.C_cont = @ptrCast(@alignCast(G_4));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_6C_8cont(N_2iter: ?*B.Iterator, self: ?*Counter, C_cont: ?*rt.Cont, C_9res: i64, total_par: i64) callconv(.c) rt.R {
    var total = total_par;
    const C_1pre: i64 = C_9res;
    total = total +% C_1pre;
    return rt.R_CONT(L_7Cont.new(total, N_2iter, self, C_cont), null);
}

const L_8Cont = extern struct {
    class: *Class,
    N_2iter: ?*B.Iterator,
    self: ?*Counter,
    C_cont: ?*rt.Cont,
    total: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_8Cont, i64, ?*B.Iterator, ?*Counter, ?*rt.Cont) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_8Cont, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_8Cont, ?*rt.State) callconv(.c) ?*L_8Cont,
        __call__: ?*const fn (?*L_8Cont, ?*B.int) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_8Cont, C_9res: ?*B.int) callconv(.c) rt.R {
        const total: i64 = L_self.?.total;
        const N_2iter: ?*B.Iterator = L_self.?.N_2iter;
        const self: ?*Counter = L_self.?.self;
        const C_cont: ?*rt.Cont = L_self.?.C_cont;
        return L_6C_8cont(N_2iter, self, C_cont, C_9res.?.val, total);
    }

    comptime {
        if (@offsetOf(L_8Cont, "total") != @offsetOf(L_7Cont, "total") or @sizeOf(@FieldType(L_8Cont, "total")) != @sizeOf(@FieldType(L_7Cont, "total"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_8Cont, "N_2iter") != @offsetOf(L_7Cont, "N_2iter") or @sizeOf(@FieldType(L_8Cont, "N_2iter")) != @sizeOf(@FieldType(L_7Cont, "N_2iter"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_8Cont, "self") != @offsetOf(L_7Cont, "self") or @sizeOf(@FieldType(L_8Cont, "self")) != @sizeOf(@FieldType(L_7Cont, "self"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_8Cont, "C_cont") != @offsetOf(L_7Cont, "C_cont") or @sizeOf(@FieldType(L_8Cont, "C_cont")) != @sizeOf(@FieldType(L_7Cont, "C_cont"))) @compileError("Closure capture layout mismatch");
    }

    const layout = rt.closureLayout(L_8Cont, &methods, &L_7Cont.fields);

    fn __serialize__(self: ?*L_8Cont, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_8Cont.layout, state);
    }

    fn __deserialize__(self: ?*L_8Cont, state: ?*rt.State) callconv(.c) ?*L_8Cont {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_8Cont.layout, state)));
    }

    fn new(G_1: i64, G_2: ?*B.Iterator, G_3: ?*Counter, G_4: ?*rt.Cont) callconv(.c) ?*L_8Cont {
        const tmp: ?*L_8Cont = @ptrCast(rt.new(L_8Cont, &methods));
        tmp.?.total = G_1;
        tmp.?.N_2iter = @ptrCast(@alignCast(G_2));
        tmp.?.self = @ptrCast(@alignCast(G_3));
        tmp.?.C_cont = @ptrCast(@alignCast(G_4));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const L_9Cont = extern struct {
    class: *Class,
    self: ?*Counter,
    C_cont: ?*rt.Cont,
    total: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_9Cont, ?*Counter, i64, ?*rt.Cont) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_9Cont, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_9Cont, ?*rt.State) callconv(.c) ?*L_9Cont,
        __call__: ?*const fn (?*L_9Cont, ?*rt.NoneType) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_9Cont, G_1: ?*rt.NoneType) callconv(.c) rt.R {
        const self: ?*Counter = L_self.?.self;
        const total: i64 = L_self.?.total;
        const C_cont: ?*rt.Cont = L_self.?.C_cont;
        return L_3C_2cont(self, total, C_cont, G_1);
    }

    const fields = [_]rt.ClosureField{
        .{ .offset = @offsetOf(L_9Cont, "self"), .size = @sizeOf(@FieldType(L_9Cont, "self")), .class_id = rt.CLOSURE_REF },
        .{ .offset = @offsetOf(L_9Cont, "total"), .size = @sizeOf(@FieldType(L_9Cont, "total")), .class_id = rt.I64_ID },
        .{ .offset = @offsetOf(L_9Cont, "C_cont"), .size = @sizeOf(@FieldType(L_9Cont, "C_cont")), .class_id = rt.CLOSURE_REF },
    };

    const layout = rt.closureLayout(L_9Cont, &methods, &L_9Cont.fields);

    fn __serialize__(self: ?*L_9Cont, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_9Cont.layout, state);
    }

    fn __deserialize__(self: ?*L_9Cont, state: ?*rt.State) callconv(.c) ?*L_9Cont {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_9Cont.layout, state)));
    }

    fn new(G_1: ?*Counter, G_2: i64, G_3: ?*rt.Cont) callconv(.c) ?*L_9Cont {
        const tmp: ?*L_9Cont = @ptrCast(rt.new(L_9Cont, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.total = G_2;
        tmp.?.C_cont = @ptrCast(@alignCast(G_3));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_5C_6cont(N_2iter: ?*B.Iterator, self: ?*Counter, C_cont: ?*rt.Cont, _: ?*rt.NoneType, total: i64) callconv(.c) rt.R {
    const N_3maybe: rt.Maybe(rt.Word) = .from(rt.next(N_2iter));
    if (N_3maybe.just) {
        const i: i64 = rt.unbox(B.int, N_3maybe.val);
        return rt.AWAIT(L_8Cont.new(total, N_2iter, self, C_cont), self.?.CounterD_gc_field_listsD_wG_capture.?.class.work.?(self.?.CounterD_gc_field_listsD_wG_capture, i));
    } else {
        return rt.R_CONT(L_9Cont.new(self, total, C_cont), null);
    }
}

const L_10Cont = extern struct {
    class: *Class,
    N_2iter: ?*B.Iterator,
    self: ?*Counter,
    C_cont: ?*rt.Cont,
    total: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_10Cont, i64, ?*B.Iterator, ?*Counter, ?*rt.Cont) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_10Cont, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_10Cont, ?*rt.State) callconv(.c) ?*L_10Cont,
        __call__: ?*const fn (?*L_10Cont, ?*rt.NoneType) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_10Cont, G_skip: ?*rt.NoneType) callconv(.c) rt.R {
        const total: i64 = L_self.?.total;
        const N_2iter: ?*B.Iterator = L_self.?.N_2iter;
        const self: ?*Counter = L_self.?.self;
        const C_cont: ?*rt.Cont = L_self.?.C_cont;
        return L_5C_6cont(N_2iter, self, C_cont, G_skip, total);
    }

    comptime {
        if (@offsetOf(L_10Cont, "total") != @offsetOf(L_7Cont, "total") or @sizeOf(@FieldType(L_10Cont, "total")) != @sizeOf(@FieldType(L_7Cont, "total"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_10Cont, "N_2iter") != @offsetOf(L_7Cont, "N_2iter") or @sizeOf(@FieldType(L_10Cont, "N_2iter")) != @sizeOf(@FieldType(L_7Cont, "N_2iter"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_10Cont, "self") != @offsetOf(L_7Cont, "self") or @sizeOf(@FieldType(L_10Cont, "self")) != @sizeOf(@FieldType(L_7Cont, "self"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_10Cont, "C_cont") != @offsetOf(L_7Cont, "C_cont") or @sizeOf(@FieldType(L_10Cont, "C_cont")) != @sizeOf(@FieldType(L_7Cont, "C_cont"))) @compileError("Closure capture layout mismatch");
    }

    const layout = rt.closureLayout(L_10Cont, &methods, &L_7Cont.fields);

    fn __serialize__(self: ?*L_10Cont, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_10Cont.layout, state);
    }

    fn __deserialize__(self: ?*L_10Cont, state: ?*rt.State) callconv(.c) ?*L_10Cont {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_10Cont.layout, state)));
    }

    fn new(G_1: i64, G_2: ?*B.Iterator, G_3: ?*Counter, G_4: ?*rt.Cont) callconv(.c) ?*L_10Cont {
        const tmp: ?*L_10Cont = @ptrCast(rt.new(L_10Cont, &methods));
        tmp.?.total = G_1;
        tmp.?.N_2iter = @ptrCast(@alignCast(G_2));
        tmp.?.self = @ptrCast(@alignCast(G_3));
        tmp.?.C_cont = @ptrCast(@alignCast(G_4));
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

fn L_4C_4loop(N_2iter: ?*B.Iterator, self: ?*Counter, C_cont: ?*rt.Cont, _: ?*rt.NoneType, total: i64) callconv(.c) rt.R {
    if (true) {
        if (true) {
            return rt.R_CONT(L_10Cont.new(total, N_2iter, self, C_cont), null);
        } else {
            return rt.R_CONT(L_9Cont.new(self, total, C_cont), null);
        }
    } else {
        return rt.R_CONT(L_9Cont.new(self, total, C_cont), null);
    }
}

const L_11proc = extern struct {
    class: *Class,
    self: ?*Counter,
    n: i64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*L_11proc, ?*Counter, i64) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*L_11proc, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*L_11proc, ?*rt.State) callconv(.c) ?*L_11proc,
        __call__: ?*const fn (?*L_11proc, ?*rt.Cont) callconv(.c) rt.R,
    };

    fn __call__(L_self: ?*L_11proc, C_cont: ?*rt.Cont) callconv(.c) rt.R {
        const self: ?*Counter = L_self.?.self;
        const n: i64 = L_self.?.n;
        return self.?.class.runG_local.?(self, C_cont, n);
    }

    comptime {
        if (@offsetOf(L_11proc, "self") != @offsetOf(L_2proc, "self") or @sizeOf(@FieldType(L_11proc, "self")) != @sizeOf(@FieldType(L_2proc, "self"))) @compileError("Closure capture layout mismatch");
        if (@offsetOf(L_11proc, "n") != @offsetOf(L_2proc, "n") or @sizeOf(@FieldType(L_11proc, "n")) != @sizeOf(@FieldType(L_2proc, "n"))) @compileError("Closure capture layout mismatch");
    }

    const layout = rt.closureLayout(L_11proc, &methods, &L_2proc.fields);

    fn __serialize__(self: ?*L_11proc, state: ?*rt.State) callconv(.c) void {
        rt.closure_serialize(@ptrCast(self), &L_11proc.layout, state);
    }

    fn __deserialize__(self: ?*L_11proc, state: ?*rt.State) callconv(.c) ?*L_11proc {
        return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &L_11proc.layout, state)));
    }

    fn new(G_1: ?*Counter, G_2: i64) callconv(.c) ?*L_11proc {
        const tmp: ?*L_11proc = @ptrCast(rt.new(L_11proc, &methods));
        tmp.?.self = @ptrCast(@alignCast(G_1));
        tmp.?.n = G_2;
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);
};

const Worker = extern struct {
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

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Worker) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Worker, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Worker, ?*rt.State) callconv(.c) ?*Worker,
        __resume__: ?*const fn (?*Worker) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*Worker) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*Worker) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*Worker, ?*rt.Cont) callconv(.c) rt.R,
        workG_local: ?*const fn (?*Worker, ?*rt.Cont, i64) callconv(.c) rt.R,
        work: ?*const fn (?*Worker, i64) callconv(.c) ?*B.Msg,
    };

    fn __init__(self: ?*Worker) callconv(.c) ?*rt.NoneType {
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        return null;
    }

    fn workG_local(_: ?*Worker, C_cont: ?*rt.Cont, n: i64) callconv(.c) rt.R {
        const N_tmp: i64 = n *% 2;
        return rt.R_CONT(C_cont, B.int.box(N_tmp));
    }

    fn work(self: ?*Worker, n: i64) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_2proc.new(self, n));
    }

    fn __serialize__(self: ?*Worker, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
    }

    fn __deserialize__(self0: ?*Worker, state: ?*rt.State) callconv(.c) ?*Worker {
        const self: ?*Worker = self0 orelse create: {
            const new_: ?*Worker = rt.new(Worker, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*Worker = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new() callconv(.c) ?*Worker {
        const tmp: ?*Worker = @ptrCast(rt.new(Worker, &methods));
        _ = methods.__init__.?(tmp);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact() callconv(.c) ?*Worker {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*Worker = undefined;
        {
            const Try0 = struct {
                G_act: *?*Worker,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(Worker, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &Worker.GCfinalizer);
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

const Counter = extern struct {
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
    CounterD_gc_field_listsD_wG_capture: ?*Worker,
    label: ?*B.str,
    count: i64,
    ratio: f64,

    const Class = extern struct {
        class: rt.Class,
        __init__: ?*const fn (?*Counter, ?*Worker) callconv(.c) ?*rt.NoneType,
        __serialize__: ?*const fn (?*Counter, ?*rt.State) callconv(.c) void,
        __deserialize__: ?*const fn (?*Counter, ?*rt.State) callconv(.c) ?*Counter,
        __resume__: ?*const fn (?*Counter) callconv(.c) ?*rt.NoneType,
        __cleanup__: ?*const fn (?*Counter) callconv(.c) ?*rt.NoneType,
        __startup__: ?*const fn (?*Counter) callconv(.c) ?*B.Msg,
        __startup__G_local: ?*const fn (?*Counter, ?*rt.Cont) callconv(.c) rt.R,
        runG_local: ?*const fn (?*Counter, ?*rt.Cont, i64) callconv(.c) rt.R,
        run: ?*const fn (?*Counter, i64) callconv(.c) ?*B.Msg,
    };

    fn __init__(self: ?*Counter, w: ?*Worker) callconv(.c) ?*rt.NoneType {
        rt.store(&self.?.CounterD_gc_field_listsD_wG_capture, w);
        _ = B.Actor.methods.__init__.?(rt.wbarObject(B.Actor, self));
        self.?.count = 0;
        self.?.ratio = 0.5;
        rt.store(&self.?.label, rt.str("c"));
        return null;
    }

    fn runG_local(self: ?*Counter, C_cont: ?*rt.Cont, n: i64) callconv(.c) rt.R {
        const total: i64 = 0;
        const N_2iter: ?*B.Iterator = @ptrCast(@alignCast(B.IterableD_Iterator.__iter__(@as(?*B.IterableD_Iterator, @ptrCast(@alignCast(B.IterableD_Iterator.witness.*))), @ptrCast(@alignCast(B.range.new(n, null, 1))))));
        return L_4C_4loop(N_2iter, self, C_cont, null, total);
    }

    fn run(self: ?*Counter, n: i64) callconv(.c) ?*B.Msg {
        return rt.ASYNC(self, L_11proc.new(self, n));
    }

    fn __serialize__(self: ?*Counter, state: ?*rt.State) callconv(.c) void {
        B.Actor.methods.__serialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        rt.step_serialize(self.?.CounterD_gc_field_listsD_wG_capture, state);
        rt.serializeRaw(B.int, &self.?.count, state);
        rt.serializeRaw(B.float, &self.?.ratio, state);
        rt.step_serialize(self.?.label, state);
    }

    fn __deserialize__(self0: ?*Counter, state: ?*rt.State) callconv(.c) ?*Counter {
        const self: ?*Counter = self0 orelse create: {
            const new_: ?*Counter = rt.new(Counter, &methods);
            if (state == null) return new_;
            rt.dregister(@ptrCast(new_), state);
            break :create new_;
        };
        _ = B.Actor.methods.__deserialize__.?(@as(?*B.Actor, @ptrCast(@alignCast(self))), state);
        rt.store(&self.?.CounterD_gc_field_listsD_wG_capture, @ptrCast(@alignCast(rt.step_deserialize(state))));
        self.?.count = rt.deserializeRaw(B.int, state);
        self.?.ratio = rt.deserializeRaw(B.float, state);
        rt.store(&self.?.label, @ptrCast(@alignCast(rt.step_deserialize(state))));
        return self;
    }

    fn GCfinalizer(obj: ?*anyopaque, _: ?*anyopaque) callconv(.c) void {
        const self: ?*Counter = @ptrCast(@alignCast(obj));
        _ = self.?.class.__cleanup__.?(self);
    }

    fn new(G_1: ?*Worker) callconv(.c) ?*Counter {
        const tmp: ?*Counter = @ptrCast(rt.new(Counter, &methods));
        _ = methods.__init__.?(tmp, G_1);
        return tmp;
    }

    var methods: Class = std.mem.zeroes(Class);

    fn newact(w: ?*Worker) callconv(.c) ?*Counter {
        const N_construction_parent: ?*B.Actor = rt.ConstructionBegin();
        var G_act: ?*Counter = undefined;
        {
            const Try0 = struct {
                G_act: *?*Counter,
                w: ?*Worker,

                pub fn __body__(state0: rt.Word) callconv(.c) rt.Exit {
                    const try1: *@This() = @ptrCast(@alignCast(state0));
                    try1.G_act.* = rt.newActor(Counter, &methods);
                    _ = rt.ConstructionEnter(try1.G_act.*);
                    _ = rt.installFinalizer(try1.G_act.*, try1.G_act.*.?.class.__cleanup__, &Counter.GCfinalizer);
                    _ = try1.G_act.*.?.class.__init__.?(try1.G_act.*, try1.w);
                    _ = rt.ConstructionStartup(try1.G_act.*);
                    rt.DROP();
                    return .ended;
                }
            };
            switch (rt.attempt(Try0, .{ .G_act = &G_act, .w = w })) {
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

var done: c_int = 0;

fn __init__() callconv(.c) void {
    @setEvalBranchQuota(5530);
    if (done != 0) return;
    done = 1;
    gc_field_listsQ___ext_init__();
    {
        Scalars.methods.class.name = "gc_field_listsQ_Scalars";
        Scalars.methods.class.superclass = &B.value.methods.class;
        if (Scalars.methods.class.descriptor == 0) Scalars.methods.class.descriptor = rt.descriptor(Scalars);
        Scalars.methods.__get_attr__ = @ptrCast(&Scalars.__get_attr__);
        Scalars.methods.G_init = @ptrCast(&Scalars.G_init);
        Scalars.methods.__init__ = @ptrCast(&Scalars.__init__);
        Scalars.methods.__serialize__ = @ptrCast(&Scalars.__serialize__);
        Scalars.methods.__deserialize__ = @ptrCast(&Scalars.__deserialize__);
        rt.register(&Scalars.methods);
    }
    {
        Fixed.methods.class.name = "gc_field_listsQ_Fixed";
        Fixed.methods.class.superclass = &B.value.methods.class;
        if (Fixed.methods.class.descriptor == 0) Fixed.methods.class.descriptor = rt.descriptor(Fixed);
        Fixed.methods.__get_attr__ = @ptrCast(&Fixed.__get_attr__);
        Fixed.methods.G_init = @ptrCast(&Fixed.G_init);
        Fixed.methods.__init__ = @ptrCast(&Fixed.__init__);
        Fixed.methods.__serialize__ = @ptrCast(&Fixed.__serialize__);
        Fixed.methods.__deserialize__ = @ptrCast(&Fixed.__deserialize__);
        rt.register(&Fixed.methods);
    }
    {
        Optionals.methods.class.name = "gc_field_listsQ_Optionals";
        Optionals.methods.class.superclass = &B.value.methods.class;
        if (Optionals.methods.class.descriptor == 0) Optionals.methods.class.descriptor = rt.descriptor(Optionals);
        Optionals.methods.__get_attr__ = @ptrCast(&Optionals.__get_attr__);
        Optionals.methods.G_init = @ptrCast(&Optionals.G_init);
        Optionals.methods.__init__ = @ptrCast(&Optionals.__init__);
        Optionals.methods.__serialize__ = @ptrCast(&Optionals.__serialize__);
        Optionals.methods.__deserialize__ = @ptrCast(&Optionals.__deserialize__);
        rt.register(&Optionals.methods);
    }
    {
        Point.methods.class.name = "gc_field_listsQ_Point";
        Point.methods.class.superclass = &B.value.methods.class;
        if (Point.methods.class.descriptor == 0) Point.methods.class.descriptor = rt.descriptor(Point);
        Point.methods.__get_attr__ = @ptrCast(&Point.__get_attr__);
        Point.methods.G_init = @ptrCast(&Point.G_init);
        Point.methods.__init__ = @ptrCast(&Point.__init__);
        Point.methods.__serialize__ = @ptrCast(&Point.__serialize__);
        Point.methods.__deserialize__ = @ptrCast(&Point.__deserialize__);
        rt.register(&Point.methods);
    }
    {
        Holder.methods.class.name = "gc_field_listsQ_Holder";
        Holder.methods.class.superclass = &B.value.methods.class;
        if (Holder.methods.class.descriptor == 0) Holder.methods.class.descriptor = rt.descriptor(Holder);
        Holder.methods.__get_attr__ = @ptrCast(&Holder.__get_attr__);
        Holder.methods.G_init = @ptrCast(&Holder.G_init);
        Holder.methods.__init__ = @ptrCast(&Holder.__init__);
        Holder.methods.__serialize__ = @ptrCast(&Holder.__serialize__);
        Holder.methods.__deserialize__ = @ptrCast(&Holder.__deserialize__);
        rt.register(&Holder.methods);
    }
    {
        IntHolder.methods.class.name = "gc_field_listsQ_IntHolder";
        IntHolder.methods.class.superclass = &Holder.methods.class;
        if (IntHolder.methods.class.descriptor == 0) IntHolder.methods.class.descriptor = rt.descriptor(IntHolder);
        IntHolder.methods.__get_attr__ = @ptrCast(&IntHolder.__get_attr__);
        IntHolder.methods.G_init = @ptrCast(&IntHolder.G_init);
        IntHolder.methods.__init__ = @ptrCast(&IntHolder.__init__);
        IntHolder.methods.__serialize__ = @ptrCast(&IntHolder.__serialize__);
        IntHolder.methods.__deserialize__ = @ptrCast(&IntHolder.__deserialize__);
        rt.register(&IntHolder.methods);
    }
    {
        OptHolder.methods.class.name = "gc_field_listsQ_OptHolder";
        OptHolder.methods.class.superclass = &Holder.methods.class;
        if (OptHolder.methods.class.descriptor == 0) OptHolder.methods.class.descriptor = rt.descriptor(OptHolder);
        OptHolder.methods.__get_attr__ = @ptrCast(&OptHolder.__get_attr__);
        OptHolder.methods.G_init = @ptrCast(&OptHolder.G_init);
        OptHolder.methods.__init__ = @ptrCast(&OptHolder.__init__);
        OptHolder.methods.__serialize__ = @ptrCast(&OptHolder.__serialize__);
        OptHolder.methods.__deserialize__ = @ptrCast(&OptHolder.__deserialize__);
        rt.register(&OptHolder.methods);
    }
    {
        Pair.methods.class.name = "gc_field_listsQ_Pair";
        Pair.methods.class.superclass = &B.value.methods.class;
        if (Pair.methods.class.descriptor == 0) Pair.methods.class.descriptor = rt.descriptor(Pair);
        Pair.methods.__get_attr__ = @ptrCast(&Pair.__get_attr__);
        Pair.methods.G_init = @ptrCast(&Pair.G_init);
        Pair.methods.__init__ = @ptrCast(&Pair.__init__);
        Pair.methods.__serialize__ = @ptrCast(&Pair.__serialize__);
        Pair.methods.__deserialize__ = @ptrCast(&Pair.__deserialize__);
        rt.register(&Pair.methods);
    }
    {
        Flags.methods.class.name = "gc_field_listsQ_Flags";
        Flags.methods.class.superclass = &Pair.methods.class;
        if (Flags.methods.class.descriptor == 0) Flags.methods.class.descriptor = rt.descriptor(Flags);
        Flags.methods.__get_attr__ = @ptrCast(&Flags.__get_attr__);
        Flags.methods.G_init = @ptrCast(&Flags.G_init);
        Flags.methods.__init__ = @ptrCast(&Flags.__init__);
        Flags.methods.__serialize__ = @ptrCast(&Flags.__serialize__);
        Flags.methods.__deserialize__ = @ptrCast(&Flags.__deserialize__);
        rt.register(&Flags.methods);
    }
    {
        Wide.methods.class.name = "gc_field_listsQ_Wide";
        Wide.methods.class.superclass = &B.value.methods.class;
        if (Wide.methods.class.descriptor == 0) Wide.methods.class.descriptor = rt.descriptor(Wide);
        Wide.methods.__get_attr__ = @ptrCast(&Wide.__get_attr__);
        Wide.methods.G_init = @ptrCast(&Wide.G_init);
        Wide.methods.__init__ = @ptrCast(&Wide.__init__);
        Wide.methods.__serialize__ = @ptrCast(&Wide.__serialize__);
        Wide.methods.__deserialize__ = @ptrCast(&Wide.__deserialize__);
        rt.register(&Wide.methods);
    }
    {
        SubOptionals.methods.class.name = "gc_field_listsQ_SubOptionals";
        SubOptionals.methods.class.superclass = &Optionals.methods.class;
        if (SubOptionals.methods.class.descriptor == 0) SubOptionals.methods.class.descriptor = rt.descriptor(SubOptionals);
        SubOptionals.methods.__get_attr__ = @ptrCast(&SubOptionals.__get_attr__);
        SubOptionals.methods.G_init = @ptrCast(&SubOptionals.G_init);
        SubOptionals.methods.__init__ = @ptrCast(&SubOptionals.__init__);
        SubOptionals.methods.__serialize__ = @ptrCast(&SubOptionals.__serialize__);
        SubOptionals.methods.__deserialize__ = @ptrCast(&SubOptionals.__deserialize__);
        rt.register(&SubOptionals.methods);
    }
    {
        Fault.methods.class.name = "gc_field_listsQ_Fault";
        Fault.methods.class.superclass = &B.Exception.methods.class;
        Fault.methods._name = @ptrCast(B.BaseException.methods._name);
        if (Fault.methods.class.descriptor == 0) Fault.methods.class.descriptor = rt.descriptor(Fault);
        Fault.methods.__get_attr__ = @ptrCast(&Fault.__get_attr__);
        Fault.methods.G_init = @ptrCast(&Fault.G_init);
        Fault.methods.__init__ = @ptrCast(&Fault.__init__);
        Fault.methods.__serialize__ = @ptrCast(&Fault.__serialize__);
        Fault.methods.__deserialize__ = @ptrCast(&Fault.__deserialize__);
        rt.register(&Fault.methods);
    }
    {
        Native.methods.class.name = "gc_field_listsQ_Native";
        Native.methods.class.superclass = &B.value.methods.class;
        if (Native.methods.class.descriptor == 0) Native.methods.class.descriptor = rt.descriptor(Native);
        Native.methods.__get_attr__ = @ptrCast(&Native.__get_attr__);
        Native.methods.G_init = @ptrCast(&Native.G_init);
        Native.methods.__init__ = @ptrCast(&Native.__init__);
        Native.methods.__serialize__ = @ptrCast(&Native.__serialize__);
        Native.methods.__deserialize__ = @ptrCast(&Native.__deserialize__);
        rt.register(&Native.methods);
    }
    {
        L_1pure.methods.class.name = "gc_field_listsQ_L_1pure";
        L_1pure.methods.class.superclass = &rt.pureG_methods.class;
        if (L_1pure.methods.class.descriptor == 0) L_1pure.methods.class.descriptor = rt.descriptor(L_1pure);
        L_1pure.methods.__init__ = null;
        L_1pure.methods.__call__ = @ptrCast(&V_1closure_adapter);
        L_1pure.methods.__eval__ = @ptrCast(&L_1pure.__eval__);
        L_1pure.methods.__serialize__ = @ptrCast(&L_1pure.__serialize__);
        L_1pure.methods.__deserialize__ = @ptrCast(&L_1pure.__deserialize__);
        rt.register(&L_1pure.methods);
    }
    {
        L_2proc.methods.class.name = "gc_field_listsQ_L_2proc";
        L_2proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_2proc.methods.class.descriptor == 0) L_2proc.methods.class.descriptor = rt.descriptor(L_2proc);
        L_2proc.methods.__init__ = null;
        L_2proc.methods.__call__ = @ptrCast(&L_2proc.__call__);
        L_2proc.methods.__serialize__ = @ptrCast(&L_2proc.__serialize__);
        L_2proc.methods.__deserialize__ = @ptrCast(&L_2proc.__deserialize__);
        rt.register(&L_2proc.methods);
    }
    {
        L_7Cont.methods.class.name = "gc_field_listsQ_L_7Cont";
        L_7Cont.methods.class.superclass = &rt.ContG_methods.class;
        if (L_7Cont.methods.class.descriptor == 0) L_7Cont.methods.class.descriptor = rt.descriptor(L_7Cont);
        L_7Cont.methods.__init__ = null;
        L_7Cont.methods.__call__ = @ptrCast(&L_7Cont.__call__);
        L_7Cont.methods.__serialize__ = @ptrCast(&L_7Cont.__serialize__);
        L_7Cont.methods.__deserialize__ = @ptrCast(&L_7Cont.__deserialize__);
        rt.register(&L_7Cont.methods);
    }
    {
        L_8Cont.methods.class.name = "gc_field_listsQ_L_8Cont";
        L_8Cont.methods.class.superclass = &rt.ContG_methods.class;
        if (L_8Cont.methods.class.descriptor == 0) L_8Cont.methods.class.descriptor = rt.descriptor(L_8Cont);
        L_8Cont.methods.__init__ = null;
        L_8Cont.methods.__call__ = @ptrCast(&L_8Cont.__call__);
        L_8Cont.methods.__serialize__ = @ptrCast(&L_8Cont.__serialize__);
        L_8Cont.methods.__deserialize__ = @ptrCast(&L_8Cont.__deserialize__);
        rt.register(&L_8Cont.methods);
    }
    {
        L_9Cont.methods.class.name = "gc_field_listsQ_L_9Cont";
        L_9Cont.methods.class.superclass = &rt.ContG_methods.class;
        if (L_9Cont.methods.class.descriptor == 0) L_9Cont.methods.class.descriptor = rt.descriptor(L_9Cont);
        L_9Cont.methods.__init__ = null;
        L_9Cont.methods.__call__ = @ptrCast(&L_9Cont.__call__);
        L_9Cont.methods.__serialize__ = @ptrCast(&L_9Cont.__serialize__);
        L_9Cont.methods.__deserialize__ = @ptrCast(&L_9Cont.__deserialize__);
        rt.register(&L_9Cont.methods);
    }
    {
        L_10Cont.methods.class.name = "gc_field_listsQ_L_10Cont";
        L_10Cont.methods.class.superclass = &rt.ContG_methods.class;
        if (L_10Cont.methods.class.descriptor == 0) L_10Cont.methods.class.descriptor = rt.descriptor(L_10Cont);
        L_10Cont.methods.__init__ = null;
        L_10Cont.methods.__call__ = @ptrCast(&L_10Cont.__call__);
        L_10Cont.methods.__serialize__ = @ptrCast(&L_10Cont.__serialize__);
        L_10Cont.methods.__deserialize__ = @ptrCast(&L_10Cont.__deserialize__);
        rt.register(&L_10Cont.methods);
    }
    {
        L_11proc.methods.class.name = "gc_field_listsQ_L_11proc";
        L_11proc.methods.class.superclass = &rt.procG_methods.class;
        if (L_11proc.methods.class.descriptor == 0) L_11proc.methods.class.descriptor = rt.descriptor(L_11proc);
        L_11proc.methods.__init__ = null;
        L_11proc.methods.__call__ = @ptrCast(&L_11proc.__call__);
        L_11proc.methods.__serialize__ = @ptrCast(&L_11proc.__serialize__);
        L_11proc.methods.__deserialize__ = @ptrCast(&L_11proc.__deserialize__);
        rt.register(&L_11proc.methods);
    }
    {
        Worker.methods.class.name = "gc_field_listsQ_Worker";
        Worker.methods.class.superclass = &B.Actor.methods.class;
        Worker.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
        Worker.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
        Worker.methods.__startup__ = @ptrCast(B.Actor.methods.__startup__);
        Worker.methods.__startup__G_local = @ptrCast(B.Actor.methods.__startup__G_local);
        if (Worker.methods.class.descriptor == 0) Worker.methods.class.descriptor = rt.descriptor(Worker);
        Worker.methods.__init__ = @ptrCast(&Worker.__init__);
        Worker.methods.workG_local = @ptrCast(&Worker.workG_local);
        Worker.methods.work = @ptrCast(&Worker.work);
        Worker.methods.__serialize__ = @ptrCast(&Worker.__serialize__);
        Worker.methods.__deserialize__ = @ptrCast(&Worker.__deserialize__);
        rt.register(&Worker.methods);
    }
    Counter.methods.class.name = "gc_field_listsQ_Counter";
    Counter.methods.class.superclass = &B.Actor.methods.class;
    Counter.methods.__resume__ = @ptrCast(B.Actor.methods.__resume__);
    Counter.methods.__cleanup__ = @ptrCast(B.Actor.methods.__cleanup__);
    Counter.methods.__startup__ = @ptrCast(B.Actor.methods.__startup__);
    Counter.methods.__startup__G_local = @ptrCast(B.Actor.methods.__startup__G_local);
    if (Counter.methods.class.descriptor == 0) Counter.methods.class.descriptor = rt.descriptor(Counter);
    Counter.methods.__init__ = @ptrCast(&Counter.__init__);
    Counter.methods.runG_local = @ptrCast(&Counter.runG_local);
    Counter.methods.run = @ptrCast(&Counter.run);
    Counter.methods.__serialize__ = @ptrCast(&Counter.__serialize__);
    Counter.methods.__deserialize__ = @ptrCast(&Counter.__deserialize__);
    rt.register(&Counter.methods);
}

comptime { @export(&V_1closure_adapter, .{ .name = "gc_field_listsQ_V_1closure_adapter" }); }
comptime { @export(&Scalars.__get_attr__, .{ .name = "gc_field_listsQ_ScalarsD___get_attr__" }); }
comptime { @export(&Scalars.G_init, .{ .name = "gc_field_listsQ_ScalarsG_init" }); }
comptime { @export(&Scalars.__init__, .{ .name = "gc_field_listsQ_ScalarsD___init__" }); }
comptime { @export(&Scalars.__serialize__, .{ .name = "gc_field_listsQ_ScalarsD___serialize__" }); }
comptime { @export(&Scalars.__deserialize__, .{ .name = "gc_field_listsQ_ScalarsD___deserialize__" }); }
comptime { @export(&Scalars.new, .{ .name = "gc_field_listsQ_ScalarsG_new" }); }
comptime { @export(&Scalars.methods, .{ .name = "gc_field_listsQ_ScalarsG_methods" }); }
comptime { @export(&Fixed.__get_attr__, .{ .name = "gc_field_listsQ_FixedD___get_attr__" }); }
comptime { @export(&Fixed.G_init, .{ .name = "gc_field_listsQ_FixedG_init" }); }
comptime { @export(&Fixed.__init__, .{ .name = "gc_field_listsQ_FixedD___init__" }); }
comptime { @export(&Fixed.__serialize__, .{ .name = "gc_field_listsQ_FixedD___serialize__" }); }
comptime { @export(&Fixed.__deserialize__, .{ .name = "gc_field_listsQ_FixedD___deserialize__" }); }
comptime { @export(&Fixed.new, .{ .name = "gc_field_listsQ_FixedG_new" }); }
comptime { @export(&Fixed.methods, .{ .name = "gc_field_listsQ_FixedG_methods" }); }
comptime { @export(&Optionals.__get_attr__, .{ .name = "gc_field_listsQ_OptionalsD___get_attr__" }); }
comptime { @export(&Optionals.G_init, .{ .name = "gc_field_listsQ_OptionalsG_init" }); }
comptime { @export(&Optionals.__init__, .{ .name = "gc_field_listsQ_OptionalsD___init__" }); }
comptime { @export(&Optionals.__serialize__, .{ .name = "gc_field_listsQ_OptionalsD___serialize__" }); }
comptime { @export(&Optionals.__deserialize__, .{ .name = "gc_field_listsQ_OptionalsD___deserialize__" }); }
comptime { @export(&Optionals.new, .{ .name = "gc_field_listsQ_OptionalsG_new" }); }
comptime { @export(&Optionals.methods, .{ .name = "gc_field_listsQ_OptionalsG_methods" }); }
comptime { @export(&Point.__get_attr__, .{ .name = "gc_field_listsQ_PointD___get_attr__" }); }
comptime { @export(&Point.G_init, .{ .name = "gc_field_listsQ_PointG_init" }); }
comptime { @export(&Point.__init__, .{ .name = "gc_field_listsQ_PointD___init__" }); }
comptime { @export(&Point.__serialize__, .{ .name = "gc_field_listsQ_PointD___serialize__" }); }
comptime { @export(&Point.__deserialize__, .{ .name = "gc_field_listsQ_PointD___deserialize__" }); }
comptime { @export(&Point.new, .{ .name = "gc_field_listsQ_PointG_new" }); }
comptime { @export(&Point.methods, .{ .name = "gc_field_listsQ_PointG_methods" }); }
comptime { @export(&Holder.__get_attr__, .{ .name = "gc_field_listsQ_HolderD___get_attr__" }); }
comptime { @export(&Holder.G_init, .{ .name = "gc_field_listsQ_HolderG_init" }); }
comptime { @export(&Holder.__init__, .{ .name = "gc_field_listsQ_HolderD___init__" }); }
comptime { @export(&Holder.__serialize__, .{ .name = "gc_field_listsQ_HolderD___serialize__" }); }
comptime { @export(&Holder.__deserialize__, .{ .name = "gc_field_listsQ_HolderD___deserialize__" }); }
comptime { @export(&Holder.new, .{ .name = "gc_field_listsQ_HolderG_new" }); }
comptime { @export(&Holder.methods, .{ .name = "gc_field_listsQ_HolderG_methods" }); }
comptime { @export(&IntHolder.__get_attr__, .{ .name = "gc_field_listsQ_IntHolderD___get_attr__" }); }
comptime { @export(&IntHolder.G_init, .{ .name = "gc_field_listsQ_IntHolderG_init" }); }
comptime { @export(&IntHolder.__init__, .{ .name = "gc_field_listsQ_IntHolderD___init__" }); }
comptime { @export(&IntHolder.__serialize__, .{ .name = "gc_field_listsQ_IntHolderD___serialize__" }); }
comptime { @export(&IntHolder.__deserialize__, .{ .name = "gc_field_listsQ_IntHolderD___deserialize__" }); }
comptime { @export(&IntHolder.new, .{ .name = "gc_field_listsQ_IntHolderG_new" }); }
comptime { @export(&IntHolder.methods, .{ .name = "gc_field_listsQ_IntHolderG_methods" }); }
comptime { @export(&OptHolder.__get_attr__, .{ .name = "gc_field_listsQ_OptHolderD___get_attr__" }); }
comptime { @export(&OptHolder.G_init, .{ .name = "gc_field_listsQ_OptHolderG_init" }); }
comptime { @export(&OptHolder.__init__, .{ .name = "gc_field_listsQ_OptHolderD___init__" }); }
comptime { @export(&OptHolder.__serialize__, .{ .name = "gc_field_listsQ_OptHolderD___serialize__" }); }
comptime { @export(&OptHolder.__deserialize__, .{ .name = "gc_field_listsQ_OptHolderD___deserialize__" }); }
comptime { @export(&OptHolder.new, .{ .name = "gc_field_listsQ_OptHolderG_new" }); }
comptime { @export(&OptHolder.methods, .{ .name = "gc_field_listsQ_OptHolderG_methods" }); }
comptime { @export(&Pair.__get_attr__, .{ .name = "gc_field_listsQ_PairD___get_attr__" }); }
comptime { @export(&Pair.G_init, .{ .name = "gc_field_listsQ_PairG_init" }); }
comptime { @export(&Pair.__init__, .{ .name = "gc_field_listsQ_PairD___init__" }); }
comptime { @export(&Pair.__serialize__, .{ .name = "gc_field_listsQ_PairD___serialize__" }); }
comptime { @export(&Pair.__deserialize__, .{ .name = "gc_field_listsQ_PairD___deserialize__" }); }
comptime { @export(&Pair.new, .{ .name = "gc_field_listsQ_PairG_new" }); }
comptime { @export(&Pair.methods, .{ .name = "gc_field_listsQ_PairG_methods" }); }
comptime { @export(&Flags.__get_attr__, .{ .name = "gc_field_listsQ_FlagsD___get_attr__" }); }
comptime { @export(&Flags.G_init, .{ .name = "gc_field_listsQ_FlagsG_init" }); }
comptime { @export(&Flags.__init__, .{ .name = "gc_field_listsQ_FlagsD___init__" }); }
comptime { @export(&Flags.__serialize__, .{ .name = "gc_field_listsQ_FlagsD___serialize__" }); }
comptime { @export(&Flags.__deserialize__, .{ .name = "gc_field_listsQ_FlagsD___deserialize__" }); }
comptime { @export(&Flags.new, .{ .name = "gc_field_listsQ_FlagsG_new" }); }
comptime { @export(&Flags.methods, .{ .name = "gc_field_listsQ_FlagsG_methods" }); }
comptime { @export(&Wide.__get_attr__, .{ .name = "gc_field_listsQ_WideD___get_attr__" }); }
comptime { @export(&Wide.G_init, .{ .name = "gc_field_listsQ_WideG_init" }); }
comptime { @export(&Wide.__init__, .{ .name = "gc_field_listsQ_WideD___init__" }); }
comptime { @export(&Wide.__serialize__, .{ .name = "gc_field_listsQ_WideD___serialize__" }); }
comptime { @export(&Wide.__deserialize__, .{ .name = "gc_field_listsQ_WideD___deserialize__" }); }
comptime { @export(&Wide.new, .{ .name = "gc_field_listsQ_WideG_new" }); }
comptime { @export(&Wide.methods, .{ .name = "gc_field_listsQ_WideG_methods" }); }
comptime { @export(&SubOptionals.__get_attr__, .{ .name = "gc_field_listsQ_SubOptionalsD___get_attr__" }); }
comptime { @export(&SubOptionals.G_init, .{ .name = "gc_field_listsQ_SubOptionalsG_init" }); }
comptime { @export(&SubOptionals.__init__, .{ .name = "gc_field_listsQ_SubOptionalsD___init__" }); }
comptime { @export(&SubOptionals.__serialize__, .{ .name = "gc_field_listsQ_SubOptionalsD___serialize__" }); }
comptime { @export(&SubOptionals.__deserialize__, .{ .name = "gc_field_listsQ_SubOptionalsD___deserialize__" }); }
comptime { @export(&SubOptionals.new, .{ .name = "gc_field_listsQ_SubOptionalsG_new" }); }
comptime { @export(&SubOptionals.methods, .{ .name = "gc_field_listsQ_SubOptionalsG_methods" }); }
comptime { @export(&Fault.__get_attr__, .{ .name = "gc_field_listsQ_FaultD___get_attr__" }); }
comptime { @export(&Fault.G_init, .{ .name = "gc_field_listsQ_FaultG_init" }); }
comptime { @export(&Fault.__init__, .{ .name = "gc_field_listsQ_FaultD___init__" }); }
comptime { @export(&Fault.__serialize__, .{ .name = "gc_field_listsQ_FaultD___serialize__" }); }
comptime { @export(&Fault.__deserialize__, .{ .name = "gc_field_listsQ_FaultD___deserialize__" }); }
comptime { @export(&Fault.new, .{ .name = "gc_field_listsQ_FaultG_new" }); }
comptime { @export(&Fault.methods, .{ .name = "gc_field_listsQ_FaultG_methods" }); }
comptime { @export(&L_1pure.__eval__, .{ .name = "gc_field_listsQ_L_1pureD___eval__" }); }
comptime { @export(&L_1pure.__serialize__, .{ .name = "gc_field_listsQ_L_1pureD___serialize__" }); }
comptime { @export(&L_1pure.__deserialize__, .{ .name = "gc_field_listsQ_L_1pureD___deserialize__" }); }
comptime { @export(&L_1pure.new, .{ .name = "gc_field_listsQ_L_1pureG_new" }); }
comptime { @export(&L_1pure.methods, .{ .name = "gc_field_listsQ_L_1pureG_methods" }); }
comptime { @export(&capture, .{ .name = "gc_field_listsQ_capture" }); }
comptime { @export(&L_2proc.__call__, .{ .name = "gc_field_listsQ_L_2procD___call__" }); }
comptime { @export(&L_2proc.__serialize__, .{ .name = "gc_field_listsQ_L_2procD___serialize__" }); }
comptime { @export(&L_2proc.__deserialize__, .{ .name = "gc_field_listsQ_L_2procD___deserialize__" }); }
comptime { @export(&L_2proc.new, .{ .name = "gc_field_listsQ_L_2procG_new" }); }
comptime { @export(&L_2proc.methods, .{ .name = "gc_field_listsQ_L_2procG_methods" }); }
comptime { @export(&L_3C_2cont, .{ .name = "gc_field_listsQ_L_3C_2cont" }); }
comptime { @export(&L_7Cont.__call__, .{ .name = "gc_field_listsQ_L_7ContD___call__" }); }
comptime { @export(&L_7Cont.__serialize__, .{ .name = "gc_field_listsQ_L_7ContD___serialize__" }); }
comptime { @export(&L_7Cont.__deserialize__, .{ .name = "gc_field_listsQ_L_7ContD___deserialize__" }); }
comptime { @export(&L_7Cont.new, .{ .name = "gc_field_listsQ_L_7ContG_new" }); }
comptime { @export(&L_7Cont.methods, .{ .name = "gc_field_listsQ_L_7ContG_methods" }); }
comptime { @export(&L_6C_8cont, .{ .name = "gc_field_listsQ_L_6C_8cont" }); }
comptime { @export(&L_8Cont.__call__, .{ .name = "gc_field_listsQ_L_8ContD___call__" }); }
comptime { @export(&L_8Cont.__serialize__, .{ .name = "gc_field_listsQ_L_8ContD___serialize__" }); }
comptime { @export(&L_8Cont.__deserialize__, .{ .name = "gc_field_listsQ_L_8ContD___deserialize__" }); }
comptime { @export(&L_8Cont.new, .{ .name = "gc_field_listsQ_L_8ContG_new" }); }
comptime { @export(&L_8Cont.methods, .{ .name = "gc_field_listsQ_L_8ContG_methods" }); }
comptime { @export(&L_9Cont.__call__, .{ .name = "gc_field_listsQ_L_9ContD___call__" }); }
comptime { @export(&L_9Cont.__serialize__, .{ .name = "gc_field_listsQ_L_9ContD___serialize__" }); }
comptime { @export(&L_9Cont.__deserialize__, .{ .name = "gc_field_listsQ_L_9ContD___deserialize__" }); }
comptime { @export(&L_9Cont.new, .{ .name = "gc_field_listsQ_L_9ContG_new" }); }
comptime { @export(&L_9Cont.methods, .{ .name = "gc_field_listsQ_L_9ContG_methods" }); }
comptime { @export(&L_5C_6cont, .{ .name = "gc_field_listsQ_L_5C_6cont" }); }
comptime { @export(&L_10Cont.__call__, .{ .name = "gc_field_listsQ_L_10ContD___call__" }); }
comptime { @export(&L_10Cont.__serialize__, .{ .name = "gc_field_listsQ_L_10ContD___serialize__" }); }
comptime { @export(&L_10Cont.__deserialize__, .{ .name = "gc_field_listsQ_L_10ContD___deserialize__" }); }
comptime { @export(&L_10Cont.new, .{ .name = "gc_field_listsQ_L_10ContG_new" }); }
comptime { @export(&L_10Cont.methods, .{ .name = "gc_field_listsQ_L_10ContG_methods" }); }
comptime { @export(&L_4C_4loop, .{ .name = "gc_field_listsQ_L_4C_4loop" }); }
comptime { @export(&L_11proc.__call__, .{ .name = "gc_field_listsQ_L_11procD___call__" }); }
comptime { @export(&L_11proc.__serialize__, .{ .name = "gc_field_listsQ_L_11procD___serialize__" }); }
comptime { @export(&L_11proc.__deserialize__, .{ .name = "gc_field_listsQ_L_11procD___deserialize__" }); }
comptime { @export(&L_11proc.new, .{ .name = "gc_field_listsQ_L_11procG_new" }); }
comptime { @export(&L_11proc.methods, .{ .name = "gc_field_listsQ_L_11procG_methods" }); }
comptime { @export(&Worker.__init__, .{ .name = "gc_field_listsQ_WorkerD___init__" }); }
comptime { @export(&Worker.workG_local, .{ .name = "gc_field_listsQ_WorkerD_workG_local" }); }
comptime { @export(&Worker.work, .{ .name = "gc_field_listsQ_WorkerD_work" }); }
comptime { @export(&Worker.__serialize__, .{ .name = "gc_field_listsQ_WorkerD___serialize__" }); }
comptime { @export(&Worker.__deserialize__, .{ .name = "gc_field_listsQ_WorkerD___deserialize__" }); }
comptime { @export(&Worker.GCfinalizer, .{ .name = "gc_field_listsQ_WorkerD_GCfinalizer" }); }
comptime { @export(&Worker.new, .{ .name = "gc_field_listsQ_WorkerG_new" }); }
comptime { @export(&Worker.methods, .{ .name = "gc_field_listsQ_WorkerG_methods" }); }
comptime { @export(&Worker.newact, .{ .name = "gc_field_listsQ_WorkerG_newact" }); }
comptime { @export(&Counter.__init__, .{ .name = "gc_field_listsQ_CounterD___init__" }); }
comptime { @export(&Counter.runG_local, .{ .name = "gc_field_listsQ_CounterD_runG_local" }); }
comptime { @export(&Counter.run, .{ .name = "gc_field_listsQ_CounterD_run" }); }
comptime { @export(&Counter.__serialize__, .{ .name = "gc_field_listsQ_CounterD___serialize__" }); }
comptime { @export(&Counter.__deserialize__, .{ .name = "gc_field_listsQ_CounterD___deserialize__" }); }
comptime { @export(&Counter.GCfinalizer, .{ .name = "gc_field_listsQ_CounterD_GCfinalizer" }); }
comptime { @export(&Counter.new, .{ .name = "gc_field_listsQ_CounterG_new" }); }
comptime { @export(&Counter.methods, .{ .name = "gc_field_listsQ_CounterG_methods" }); }
comptime { @export(&Counter.newact, .{ .name = "gc_field_listsQ_CounterG_newact" }); }
comptime { @export(&done, .{ .name = "gc_field_listsQ_done$" }); }
comptime { @export(&__init__, .{ .name = "gc_field_listsQ___init__" }); }
