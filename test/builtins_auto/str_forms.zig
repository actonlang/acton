// What the tests of the forms of str and bytes look at: str_concat_nodes.act,
// str_views.act and str_shared_reads.act. base/builtin/str.zig has the structs.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;
const str = acton.str;

const Str = common.Str;
const Kind = common.Kind;
const gpa = std.heap.c_allocator;

pub const c = struct {
    pub extern var B_bytesG_methods: common.Class;
    pub extern fn GC_base(p: *const anyopaque) ?*anyopaque;
    pub extern fn GC_size(p: *const anyopaque) usize;
    pub extern fn GC_get_kind_and_size(p: *const anyopaque, size: ?*usize) Kind;
    pub extern fn B_deserialize(data: *common.Bytes) *anyopaque;
    pub extern fn actStrFromCString(s: [*:0]const u8) *Str;
};

// The functions for a T, Str or Bytes
pub fn Forms(comptime T: type) type {
    return struct {
        const Node = str.Node(T);
        const Set = std.AutoHashMapUnmanaged(*const T, void);

        // The offset of the bytes of a block
        const header = 32;

        fn nodeOf(s: *T) ?*Node {
            return if (str.isNode(s)) str.nodeOf(s) else null;
        }

        fn bytesOf(s: *T) []const u8 {
            return s.bytes.?[0..@intCast(s.nbytes)];
        }

        fn isBlock(s: *T) bool {
            return @intFromPtr(s.bytes) == @intFromPtr(s) + header;
        }

        pub fn same(a: *T, b: *T) bool {
            return a == b;
        }

        // Whether the bytes of a and b lie in the same block
        pub fn same_block(a: *T, b: *T) bool {
            const block = c.GC_base(a.bytes.?) orelse return false;
            return block == c.GC_base(b.bytes.?);
        }

        // 0 for a block, its header with its bytes right behind it, of the
        // pointer-free kind, 1 for a view of a block, of the class kind, 2 for
        // a header whose bytes lie in permanent storage, and 3 for a node.
        // Less than 0 if the fields or the kind of s do not fit its form.
        pub fn form(s: *T) i64 {
            const bytes = s.bytes orelse return 3;
            const object = c.GC_base(s);
            const kind: ?Kind = if (object != null) c.GC_get_kind_and_size(s, null) else null;
            if (isBlock(s)) {
                if (object != @as(*anyopaque, s)) return -1;
                return if (kind == .pointer_free) 0 else -5;
            }
            const block = s.base orelse {
                if (c.GC_base(bytes) != null) return -2;
                return if (kind == null or kind == .pointer_free or kind == .class) 2 else -6;
            };
            // The base of a view is the block, never another view
            if (!isBlock(block)) return -3;
            if (c.GC_base(bytes) != @as(*anyopaque, block)) return -4;
            if (kind != .class) return -7;
            // A view holds the word where a node has right, which the
            // descriptor of the class names, as zero
            const right = @offsetOf(Node, "right") / @sizeOf(usize);
            const words: [*]const usize = @ptrCast(s);
            if (c.GC_size(s) < (right + 1) * @sizeOf(usize) or words[right] != 0) return -8;
            return 1;
        }

        // The depth of s, 0 when it is flat
        pub fn depth(s: *T) i64 {
            return if (nodeOf(s)) |n| n.depth else 0;
        }

        // The leaves of s, counted once per reference
        pub fn leaf_count(s: *T) i64 {
            const n = nodeOf(s) orelse return 1;
            return leaf_count(n.left) + leaf_count(n.right);
        }

        // Add s to set. False if set has it.
        fn add(set: *Set, s: *T) bool {
            return !(set.getOrPut(gpa, s) catch @panic("out of memory")).found_existing;
        }

        fn addNodes(set: *Set, s: *T) void {
            const n = nodeOf(s) orelse return;
            if (!add(set, s)) return;
            addNodes(set, n.left);
            addNodes(set, n.right);
        }

        // The nodes of s, each counted once however many nodes share it
        pub fn distinct_nodes(s: *T) i64 {
            var nodes: Set = .empty;
            defer nodes.deinit(gpa);
            addNodes(&nodes, s);
            return nodes.count();
        }

        // The nodes that r has and neither s nor t has: those that a + of s
        // and t, which gave r, allocated
        pub fn new_nodes(r: *T, s: *T, t: *T) i64 {
            var nodes: Set = .empty;
            defer nodes.deinit(gpa);
            addNodes(&nodes, s);
            addNodes(&nodes, t);
            const old = nodes.count();
            addNodes(&nodes, r);
            return nodes.count() - old;
        }

        // "" when the nodes of s keep their rules, else the rule that one
        // breaks
        pub fn check(s: *T) *Str {
            var state: Check = .{};
            defer state.seen.deinit(gpa);
            state.value(s) catch {};
            return c.actStrFromCString(state.broken);
        }

        const Check = struct {
            // The values that were checked: a subtree that nodes share is
            // checked once
            seen: Set = .empty,
            broken: [*:0]const u8 = "",

            const class = if (T == Str) &common.c.B_strG_methods else &c.B_bytesG_methods;

            fn rule(state: *Check, text: [*:0]const u8, holds: bool) error{Broken}!void {
                if (holds) return;
                state.broken = text;
                return error.Broken;
            }

            fn value(state: *Check, s: *T) error{Broken}!void {
                if (!add(&state.seen, s)) return;
                try state.rule("a value has the class of its type", s.class == class);
                const n = nodeOf(s) orelse {
                    if (T != Str) return;
                    const chars = std.unicode.utf8CountCodepoints(bytesOf(s)) catch null;
                    try state.rule("a leaf is valid UTF-8 on its own", chars != null);
                    return state.rule("nchars of a leaf counts its chars", chars.? == s.nchars);
                };
                const l = n.left;
                const r = n.right;
                try state.rule("no child is empty", l.nbytes > 0 and r.nbytes > 0);
                try state.rule("nbytes of a node is that of its children", n.nbytes == l.nbytes + r.nbytes);
                if (T == Str) try state.rule("nchars of a node is that of its children", n.nchars == l.nchars + r.nchars);
                try state.rule("a node is above the copy limit", n.nbytes > str.copy_limit);
                try state.value(l);
                try state.value(r);
                try state.rule("a node is one deeper than its children", n.depth == 1 + @max(depth(l), depth(r)));
            }
        };

        // A checksum of everything that s holds: its header, the nodes under
        // it and every byte of its leaves
        pub fn checksum(s: *T) i64 {
            var h: std.hash.Wyhash = .init(0);
            addToHash(&h, s);
            return @intCast(h.final() >> 1);
        }

        fn addToHash(h: *std.hash.Wyhash, s: *T) void {
            h.update(std.mem.asBytes(&s));
            if (nodeOf(s)) |n| {
                h.update(std.mem.asBytes(n));
                addToHash(h, n.left);
                addToHash(h, n.right);
            } else {
                const size: usize = if (isBlock(s)) header else @sizeOf(T);
                h.update(std.mem.asBytes(s)[0..size]);
                h.update(bytesOf(s));
            }
        }
    };
}
