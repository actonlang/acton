// The NotImplemented functions of str_shared_reads.act

const common = @import("acton_zig").common;
const str_forms = @import("str_forms.zig");
const strs = str_forms.Forms(common.Str);
const bytes = str_forms.Forms(common.Bytes);

pub const checksum = strs.checksum;
pub const bytes_checksum = bytes.checksum;
pub const node_depth = strs.depth;
pub const bytes_node_depth = bytes.depth;
