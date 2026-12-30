// The functions of native_layout.act without an Acton body, and the struct of
// the objects of Native: the attribute that the class declares, then a field
// that only this file knows of

const acton = @import("acton_zig");
const rt = acton.rt;
const State = acton.common.State;

extern fn @"$serialize"(self: *anyopaque, globmap: ?*anyopaque) *anyopaque;
extern fn @"$deserialize"(row: *anyopaque, globmap: ?*anyopaque) *anyopaque;
const methods = @extern(*rt.Class, .{ .name = "zig_codegenQ_native_layoutQ_NativeG_methods" });

pub const Native = extern struct {
    class: *const rt.Class,
    value: i64,
    private_payload: i64,

    pub fn __init__(self: *Native, value: i64) ?*rt.NoneType {
        self.private_payload = -1;
        self.value = value;
        return null;
    }

    pub fn __serialize__(self: *Native, state: *State) void {
        rt.serializeRaw(rt.native.int, &self.value, state);
    }

    pub fn __deserialize__(restored: ?*Native, state: ?*State) *Native {
        const self = restored orelse new: {
            const self = rt.new(Native, methods);
            if (state == null) return self;
            rt.dregister(self, state);
            break :new self;
        };
        self.private_payload = -1;
        self.value = rt.deserializeRaw(rt.native.int, state);
        return self;
    }
};

pub fn round_trip(value: *Native) *Native {
    return @ptrCast(@alignCast(@"$deserialize"(@"$serialize"(value, null), null)));
}
