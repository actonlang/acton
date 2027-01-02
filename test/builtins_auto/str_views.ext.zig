// The NotImplemented functions of str_views.act

const common = @import("acton_zig").common;
const str_forms = @import("str_forms.zig");
const strs = str_forms.Forms(common.Str);
const bytes = str_forms.Forms(common.Bytes);

pub const str_form = strs.form;
pub const bytes_form = bytes.form;
pub const same_block = strs.same_block;
pub const same_bytes_block = bytes.same_block;
pub const same_str = strs.same;
pub const same_bytes = bytes.same;
