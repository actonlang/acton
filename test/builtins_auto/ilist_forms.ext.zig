// The NotImplemented functions of ilist_forms.act: the form of an ilist, and
// whether the nodes of a tree keep their rules. base/builtin/ilist_tree.zig has
// the structs of a tree.

const acton = @import("acton_zig");
const common = acton.common;
const ilist_tree = acton.ilist_tree;

const Ilist = acton.ilist.Ilist;
const Node = ilist_tree.Node;
const Tree = ilist_tree.Tree;
const bits = ilist_tree.bits;
const width = ilist_tree.width;

pub const c = struct {
    pub extern fn B_deserialize(data: *common.Bytes) *anyopaque;
    pub extern fn actStrFromCString(s: [*:0]const u8) *common.Str;
    pub extern fn GC_gcollect() void;
};

pub fn form(il: *const Ilist) i64 {
    if (il.data == null and il.length > 0) return 2;
    return @intFromBool(il.part != null);
}

pub fn same(a: *const Ilist, b: *const Ilist) bool {
    return a == b;
}

pub fn collect() ?*acton.rt.NoneType {
    c.GC_gcollect();
    return null;
}

pub fn restore_iterator(data: *common.Bytes) *common.Iterator {
    return @ptrCast(@alignCast(c.B_deserialize(data)));
}

pub fn broken_rule(il: *const Ilist) *common.Str {
    return c.actStrFromCString(Check.of(il).broken);
}

pub fn nodes_with_sizes(il: *const Ilist) i64 {
    return Check.of(il).with_sizes;
}

pub fn most_steps(il: *const Ilist) i64 {
    return @intCast(Check.of(il).steps);
}

const Check = struct {
    // The first rule that the tree breaks
    broken: [*:0]const u8 = "",
    // The nodes that hold a table of sizes
    with_sizes: i64 = 0,
    // The most entries of a table of sizes that a lookup passes over
    steps: usize = 0,

    fn of(il: *const Ilist) Check {
        var check: Check = .{};
        if (form(il) == 2) check.tree(@ptrCast(@alignCast(il.part.?)), @intCast(il.length)) catch {};
        return check;
    }

    fn rule(check: *Check, text: [*:0]const u8, holds: bool) error{Broken}!void {
        if (holds) return;
        check.broken = text;
        return error.Broken;
    }

    fn tree(check: *Check, t: *const Tree, length: usize) error{Broken}!void {
        try check.rule("a tree is above the copy limit", length > ilist_tree.copy_limit);
        try check.rule("the tail has as many elements as a leaf at most", t.tail_len >= 1 and t.tail_len <= width);
        try check.rule("the shift of the root is a multiple of 5 from 5 on", t.shift >= bits and t.shift % bits == 0);
        try check.node(t.root, @intCast(t.shift), length - t.tail_len);
        try check.rule("a root above nodes has two children", t.shift == bits or t.root.child[1] != null);
    }

    // Check n, which is at shift and should hold size elements
    fn node(check: *Check, n: *const Node, shift: u6, size: usize) error{Broken}!void {
        const full = @as(usize, 1) << shift;
        const len = for (n.child, 0..) |child, k| {
            if (child == null) break k;
        } else width;
        try check.rule("a node has a child", len > 0);
        for (n.child[len..]) |child| try check.rule("no child follows a null", child == null);
        if (n.sizes != null) check.with_sizes += 1;
        // The elements of the children before child k
        var sum: usize = 0;
        for (n.child[0..len], 0..) |child, k| {
            const child_size = if (n.sizes) |sizes|
                sizes.total[k] -% sum
            else if (k < len - 1)
                full
            else
                size -% sum;
            try check.rule("a child has 1 to 1 << shift elements", child_size > 0 and child_size <= full);
            // A lookup starts at child sum >> shift
            check.steps = @max(check.steps, k - (sum >> shift));
            if (shift > bits) try check.node(@ptrCast(@alignCast(child.?)), shift - bits, child_size);
            sum += child_size;
        }
        try check.rule("the children of a node have its elements", sum == size);
        if (n.sizes) |sizes| {
            for (sizes.total[len..]) |total| try check.rule("the totals after the last child repeat its total", total == size);
        }
    }
};
