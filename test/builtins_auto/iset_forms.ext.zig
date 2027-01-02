// The NotImplemented functions of iset_forms.act

const std = @import("std");
const acton = @import("acton_zig");
const immutable_forms = @import("immutable_forms.zig");

const Hashable = acton.common.Hashable;
const Iset = acton.iset.Iset;
const forms = immutable_forms.Forms(Iset);

pub const form = forms.form;
pub const same = forms.same;
pub const shares_table = forms.shares_table;
pub const broken_rule = forms.broken_rule;
pub const changes = forms.changes;
pub const collect = immutable_forms.collect;
pub const restored = forms.restored;
pub const restore_iterator = immutable_forms.restore_iterator;

// A set has the fields of a flat iset
pub const broken_set_rule = forms.broken_rule;

// The words that a hash of an iset gives to the hasher, computed from its
// elements
pub fn hash_elements(wit: *Hashable, elements: *acton.common.List, h: *acton.hasher.Hasher) ?*acton.rt.NoneType {
    const n: u64 = @intCast(elements.length);
    var sum: u64 = 0x1927868237a12d3b;
    var xors = 0x9e3779b97f4a7c15 ^ n;
    for (0..elements.len()) |i| {
        const hash = immutable_forms.c.B_hash(wit, elements.at(i));
        sum +%= hash;
        xors ^= hash +% 0x9e3779b97f4a7c15;
    }
    h.wyhash.update(std.mem.asBytes(&[_]u64{ n, sum, xors }));
    return null;
}
