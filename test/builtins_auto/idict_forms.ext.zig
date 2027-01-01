// The NotImplemented functions of idict_forms.act

const acton = @import("acton_zig");
const immutable_forms = @import("immutable_forms.zig");
const forms = immutable_forms.Forms(acton.idict.Idict);

pub const form = forms.form;
pub const same = forms.same;
pub const shares_table = forms.shares_table;
pub const broken_rule = forms.broken_rule;
pub const changes = forms.changes;
pub const collect = immutable_forms.collect;
pub const restored = forms.restored;
pub const restore_iterator = immutable_forms.restore_iterator;
