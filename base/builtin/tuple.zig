// The builtin tuple: its class, serialization, str and truth. Its __init__
// is variadic, which Zig cannot define on every target, so it is in utils.c.
//
// tuple.h is what C sees of it: the structs, $NEWTUPLE and the declarations
// of what this file exports. ../c_checks.zig checks them against the Zig
// code.

const common = @import("common.zig");
const registration = @import("registration.zig");
const serialize = @import("serialize.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const State = common.State;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");

const serial_id = registration.id("TUPLE_ID");

pub const c_values = .{
    // Where Tuple.components finds them
    .{ "offsetof(struct B_tuple, components)", @sizeOf(Tuple) },
};

// struct B_tuple in tuple.h, whose components follow size
pub const Tuple = extern struct {
    class: *Class,
    size: c_int,

    pub const c_name = "struct B_tuple";

    // struct B_tupleG_class in tuple.h
    const Methods = extern struct {
        class: Class,
        __init__: *const fn (*Tuple, c_int, ...) callconv(.c) ?*NoneType,
        __serialize__: *const fn (*Tuple, *State) callconv(.c) void,
        __deserialize__: *const fn (?*Tuple, *State) callconv(.c) ?*Tuple,

        pub const c_name = "struct B_tupleG_class";
        pub const c_fields = .{ .class = "" };
    };

    var methods: Methods = .{
        .class = .{ .name = "tuple", .descriptor = common.descriptor(Tuple), .superclass = &c.B_valueG_methods },
        .__init__ = &c.B_tupleD___init__,
        .__serialize__ = &__serialize__,
        .__deserialize__ = &__deserialize__,
    };

    // A new tuple of values, made as $NEWTUPLE in tuple.h makes it with
    // acton_new and GC_I_NORMAL. Keep the two in step
    pub fn of(values: []const Word) *Tuple {
        const bytes = @sizeOf(Tuple) + values.len * @sizeOf(Word);
        const t: *Tuple = @ptrCast(@alignCast(common.make(.normal, &common.c.B_tupleG_methods, bytes)));
        t.size = @intCast(values.len);
        @memcpy(t.components()[0..values.len], values);
        return t;
    }

    // A new tuple of a and b, made in the same way
    pub inline fn pair(a: Word, b: Word) *Tuple {
        const bytes = @sizeOf(Tuple) + 2 * @sizeOf(Word);
        const t: *Tuple = @ptrCast(@alignCast(common.make(.normal, &common.c.B_tupleG_methods, bytes)));
        t.size = 2;
        t.components()[0] = a;
        t.components()[1] = b;
        return t;
    }

    pub inline fn components(t: *Tuple) [*]Word {
        return @ptrCast(@alignCast(@as([*]Tuple, @ptrCast(t)) + 1));
    }

    // A row of the size, then the components, or a row of the first row of an
    // earlier serialization of self
    fn __serialize__(self: *Tuple, state: *State) callconv(.c) void {
        if (serialize.previous(self, state)) |first| {
            var row = first;
            return c.@"$val_serialize"(-serial_id, &row, state);
        }
        var len: i64 = self.size;
        c.@"$val_serialize"(serial_id, &len, state);
        for (self.components()[0..@intCast(self.size)]) |x| common.stepSerialize(x, state);
    }

    fn __deserialize__(_: ?*Tuple, state: *State) callconv(.c) ?*Tuple {
        const row = state.takeRow();
        const word: i64 = @bitCast(@intFromPtr(row.blob()[0]));
        if (row.class_id < 0) return @ptrCast(@alignCast(serialize.byRow(word, state)));
        const len: c_int = @truncate(word);
        const n: usize = @intCast(len);
        const res: *Tuple = @ptrCast(@alignCast(common.make(.normal, &methods, @sizeOf(Tuple) + n * @sizeOf(Word))));
        serialize.register(res, state);
        res.size = len;
        for (res.components()[0..n]) |*x| wbar.store(x, common.stepDeserialize(state));
        return res;
    }

    // What generated code calls for a tuple without a witness

    pub fn @"bool"(self: *Tuple) callconv(.c) bool {
        return self.size > 0;
    }

    // The reprs of the components, by the Show witnesses in witnesses, in
    // parentheses
    pub fn text(self: *Tuple, witnesses: *Tuple) callconv(.c) *Str {
        const n: usize = @intCast(self.size);
        const reprs = c.B_listD_new(self.size);
        for (self.components()[0..n], witnesses.components()[0..n]) |elem, w| {
            const show: *common.Show = @ptrCast(@alignCast(w.?));
            _ = c.B_list_base_append(@ptrCast(reprs), show.repr(elem));
        }
        return c.B_strD_join_par('(', reprs, ')');
    }
};

// What this file uses of C
pub const c = struct {
    pub extern var B_valueG_methods: Class;

    pub extern fn B_tupleD___init__(self: *Tuple, size: c_int, ...) ?*NoneType;
    pub extern fn B_listD_new(capacity: i64) *common.List;
    pub extern fn B_list_base_append(lst: *ListBase, elem: Word) ?*NoneType;
    pub extern fn B_strD_join_par(lpar: c_char, elems: *common.List, rpar: c_char) *Str;
    pub extern fn @"$val_serialize"(class_id: c_int, val: *anyopaque, state: *State) void;
};

pub const c_exports = .{
    .{ "B_tupleG_methods", &Tuple.methods },
    .{ "B_tuple_bool", &Tuple.bool },
    .{ "B_tuple_str", &Tuple.text },
};

comptime {
    common.exportAll(@This());
}
