// The NotImplemented functions of str_concat_nodes.act

const common = @import("acton_zig").common;
const str_forms = @import("str_forms.zig");
const strs = str_forms.Forms(common.Str);
const bytes = str_forms.Forms(common.Bytes);

pub const node_depth = strs.depth;
pub const bytes_node_depth = bytes.depth;
pub const node_check = strs.check;
pub const bytes_node_check = bytes.check;
pub const str_form = strs.form;
pub const bytes_form = bytes.form;
pub const new_nodes = strs.new_nodes;
pub const leaf_count = strs.leaf_count;
pub const bytes_leaf_count = bytes.leaf_count;
pub const distinct_nodes = strs.distinct_nodes;
pub const same = strs.same;
pub const same_bytes = bytes.same;

pub fn restore_str_iterator(data: *common.Bytes) *common.Iterator {
    return @ptrCast(@alignCast(str_forms.c.B_deserialize(data)));
}
