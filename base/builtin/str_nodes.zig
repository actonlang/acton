// The trees that +, * and join make of long strs and bytes, so that none of
// them copies a long value. A node holds two values, its children, in place
// of bytes, and a value without children is a leaf. Values never change, so
// trees share the parts that they have in common.

const std = @import("std");
const common = @import("common.zig");
const str = @import("str.zig");

const Str = str.Str;
const isNode = str.isNode;
const nodeOf = str.nodeOf;
const sizeOf = str.sizeOf;
const length = str.length;
const bytesOf = str.bytesOf;
const data = str.data;

// A result of + of at most this many bytes is flat, and + copies an edge leaf
// of at most this many bytes together with an operand. Every node holds more
// bytes than this, so a value of at most this many is flat.
const copy_limit = str.copy_limit;

// A result of + this deep or deeper is rebuilt
const depth_cap = 48;

// The minimum length of a balanced node of each depth: the Fibonacci numbers
// from 1 and 2, as in the cord library of libgc (CORD_init_min_len). The
// forest of a rebuild has a level for each of them, which cover every length
// of 64 bits.
const min_len: [92]u64 = blk: {
    var lens: [92]u64 = undefined;
    lens[0..2].* = .{ 1, 2 };
    for (lens[2..], 0..) |*len, i| len.* = lens[i] + lens[i + 1];
    break :blk lens;
};

// What this file uses of C
pub const c = struct {
    pub extern fn GC_get_memory_limit() usize;
};

// The trees of T, Str or Bytes
pub fn Nodes(comptime T: type) type {
    return struct {
        const Node = str.Node(T);

        fn depth(s: *T) i64 {
            return if (isNode(s)) nodeOf(s).depth else 0;
        }

        // A node of left and right, which are not empty
        pub fn node(left: *T, right: *T) callconv(.c) *T {
            const n: *Node = @ptrCast(@alignCast(common.make(.class, str.classOf(T), @sizeOf(Node))));
            n.nbytes = left.nbytes + right.nbytes;
            if (T == Str)
                n.nchars = left.nchars + right.nchars;
            n.bytes = null;
            n.left = left;
            n.right = right;
            n.depth = 1 + @max(depth(left), depth(right));
            return @ptrCast(n);
        }

        // A new flat value of the bytes of s and then t, which are flat
        inline fn flatCopy(s: *T, t: *T) *T {
            const n = sizeOf(s);
            const m = sizeOf(t);
            const res = str.unfilled(T, length(s) + length(t), n + m);
            const out = bytesOf(res);
            @memcpy(out[0..n], bytesOf(s));
            @memcpy(out[n..][0..m], bytesOf(t));
            return res;
        }

        // Raises the allocation error for a value longer than the memory
        // limit by which the collector sizes its heap, when that limit is
        // known, so that no node is longer than a flat value that could be
        // allocated
        fn checkMemoryLimit(nbytes: i64) void {
            const limit = c.GC_get_memory_limit();
            if (limit != 0 and nbytes > limit)
                common.raiseNoMemory();
        }

        // s + t, which writes into neither of them. The first rule that
        // applies gives the result:
        // - an empty operand adds nothing, and the result is the other
        //   operand;
        // - a result of at most the copy limit is one flat copy;
        // - a short t and the last leaf of s, s itself or the right child of
        //   a node, when that is short too, are copied into one flat leaf;
        // - a short s and the first leaf of t, the left child of a node, when
        //   the two fit in the copy limit, are copied into one flat leaf;
        // - else a node over s and t, rebuilt when it is too deep.
        // No + copies more than twice the copy limit, nor an operand longer
        // than it.
        pub fn add(s: *T, t: *T) callconv(.c) *T {
            if (s.nbytes == 0)
                return t;
            if (t.nbytes == 0)
                return s;
            const nbytes = s.nbytes + t.nbytes;
            str.checkLen(nbytes);
            if (nbytes <= copy_limit)
                return flatCopy(s, t);
            checkMemoryLimit(nbytes);
            if (isShort(t)) {
                if (isShort(s))
                    return flatCopy(s, t);
                if (isNode(s) and isShort(nodeOf(s).right))
                    return node(nodeOf(s).left, flatCopy(nodeOf(s).right, t));
            }
            if (isShort(s) and isNode(t)) {
                const n = nodeOf(t);
                if (s.nbytes + n.left.nbytes <= copy_limit)
                    return node(flatCopy(s, n.left), n.right);
            }
            return over(s, t);
        }

        // Whether + copies s together with another short value. A node is
        // longer.
        fn isShort(s: *T) bool {
            return s.nbytes <= copy_limit;
        }

        // Whether node s needs no rebuild: less deep than the cap, and at
        // least as long as the minimum length of its depth
        fn balanced(s: *T) bool {
            const d: usize = @intCast(depth(s));
            return d < depth_cap and s.nbytes >= min_len[d];
        }

        // a and then b: a node, or a flat copy when they hold no more than
        // the copy limit together, which keeps every node longer than the
        // copy limit
        pub fn cat(a: *T, b: *T) *T {
            return if (a.nbytes + b.nbytes <= copy_limit) flatCopy(a, b) else node(a, b);
        }

        // The forest of a rebuild: the concatenation of its trees from the
        // last to the first is the part of the value rebuilt so far. Tree i
        // is balanced and holds at least min_len[i] bytes.
        const Forest = struct {
            trees: [min_len.len]?*T = @splat(null),

            // Adds x, balanced, after the values in the forest, as
            // CORD_add_forest does: the lower trees are joined in front of
            // it, and the sum moves up while it is long enough for the next
            // level
            fn add(f: *Forest, x: *T) void {
                var i: usize = 0;
                var lower: ?*T = null;
                while (x.nbytes > min_len[i + 1]) : (i += 1)
                    lower = f.take(i, lower);
                var sum = if (lower) |y| cat(y, x) else x;
                while (sum.nbytes >= min_len[i]) : (i += 1)
                    sum = f.take(i, sum).?;
                f.trees[i - 1] = sum;
            }

            // Tree i, which leaves the forest, and then sum
            fn take(f: *Forest, i: usize, sum: ?*T) ?*T {
                const x = f.trees[i] orelse return sum;
                f.trees[i] = null;
                return if (sum) |y| cat(x, y) else x;
            }

            // Adds the leaves of x, and each subtree of x that is balanced
            // already as a whole, as CORD_balance_insert does. A subtree that
            // two nodes share is added once for each.
            fn insert(f: *Forest, x: *T) void {
                if (!isNode(x) or balanced(x))
                    return f.add(x);
                f.insert(nodeOf(x).left);
                f.insert(nodeOf(x).right);
            }
        };

        // a and then b, or a alone, rebuilt by the Fibonacci balancing of the
        // cord library's CORD_balance (libgc cord/cordbscs.c), with a forest
        // of a level for every length of 64 bits where the library's 48
        // levels stop at about 7.8 * 10^9 bytes. The rebuild makes nodes and
        // copies only leaves that hold no more than the copy limit together.
        fn rebuild(a: *T, b: ?*T) *T {
            var f: Forest = .{};
            f.insert(a);
            if (b) |x| f.insert(x);
            var sum: ?*T = null;
            for (0..min_len.len) |i| sum = f.take(i, sum);
            return sum.?;
        }

        // A node over s and t, which hold more than the copy limit together
        // and neither of which is empty. A result depth_cap or more deep is
        // rebuilt: s alone when t is flat, so that the last leaf stays where
        // + finds it, and else both. A node of a value with itself that fails
        // the balance test holds two references to its rebuild.
        fn over(s: *T, t: *T) *T {
            if (s == t and isNode(s) and !balanced(s)) {
                const half = rebuild(s, null);
                return if (depth(half) + 1 < depth_cap) node(half, half) else rebuild(half, half);
            }
            if (@max(depth(s), depth(t)) + 1 < depth_cap)
                return node(s, t);
            if (!isNode(t))
                return node(rebuild(s, null), t);
            return rebuild(s, t);
        }

        // Concatenation of many values

        // The values that a concatenation joins: parts, with sep between each
        // two unless it is null, as join has them
        const Sequence = struct {
            parts: []const *T,
            sep: ?*T = null,

            fn len(q: *const Sequence) usize {
                return if (q.sep == null or q.parts.len == 0) q.parts.len else 2 * q.parts.len - 1;
            }

            fn at(q: *const Sequence, k: usize) *T {
                const sep = q.sep orelse return q.parts[k];
                return if (k % 2 == 0) q.parts[k / 2] else sep;
            }

            // The first value after value k that is not empty
            fn after(q: *const Sequence, k: usize) ?*T {
                for (k + 1..q.len()) |i|
                    if (q.at(i).nbytes > 0) return q.at(i);
                return null;
            }
        };

        // Values that a concatenation copies into one flat leaf: head, the
        // values lo to hi - 1 of its sequence, which are flat and at most the
        // copy limit long or empty, and tail. count is the number of them
        // that are not empty, and one the last of those.
        const Run = struct {
            head: ?*T = null,
            tail: ?*T = null,
            one: ?*T = null,
            lo: usize = 0,
            hi: usize = 0,
            nbytes: i64 = 0,
            nchars: i64 = 0,
            count: usize = 0,

            fn take(r: *Run, v: *T) void {
                r.nbytes += v.nbytes;
                r.nchars += length(v);
                r.count += 1;
                r.one = v;
            }

            // Adds v, value k of the sequence, to the end of the run, which
            // has no tail
            fn add(r: *Run, k: usize, v: *T) void {
                if (r.lo == r.hi)
                    r.lo = k;
                r.hi = k + 1;
                r.take(v);
            }

            // A new flat value of the run's bytes
            fn copy(r: *const Run, q: *const Sequence) *T {
                const res = str.unfilled(T, r.nchars, @intCast(r.nbytes));
                var out = bytesOf(res);
                if (r.head) |v| out = append(out, v);
                for (r.lo..r.hi) |k| out = append(out, q.at(k));
                if (r.tail) |v| _ = append(out, v);
                return res;
            }

            inline fn append(out: [*]u8, v: *T) [*]u8 {
                @memcpy(out[0..sizeOf(v)], data(v));
                return out + sizeOf(v);
            }

            // The leaf of the run: its one value, or a copy of its values
            fn leaf(r: *const Run, q: *const Sequence) *T {
                return if (r.count == 1) r.one.? else r.copy(q);
            }
        };

        // A balanced tree over values added one after the other. Entry i is a
        // tree over 2^levels[i] of them, and the levels decrease, as the
        // digits of a binary counter do.
        const Tree = struct {
            trees: [64]*T = undefined,
            levels: [64]u8 = undefined,
            n: usize = 0,

            fn add(t: *Tree, value: *T) void {
                var x = value;
                var level: u8 = 0;
                while (t.n > 0 and t.levels[t.n - 1] == level) : (level += 1) {
                    t.n -= 1;
                    x = over(t.trees[t.n], x);
                }
                t.trees[t.n] = x;
                t.levels[t.n] = level;
                t.n += 1;
            }

            fn sum(t: *Tree) *T {
                t.n -= 1;
                var x = t.trees[t.n];
                while (t.n > 0) {
                    t.n -= 1;
                    x = over(t.trees[t.n], x);
                }
                return x;
            }
        };

        // The concatenation of the sequence, which writes into none of its
        // values. Empty values add nothing; a lone value that is not empty is
        // the result itself; a result of at most the copy limit is one flat
        // copy. Above it, neighbouring values of at most the copy limit are
        // copied together into flat leaves of at most twice the copy limit,
        // and longer values are kept, with a balanced tree of nodes over the
        // leaves and the values kept. As + copies the edge leaf of a node
        // with a short operand, the last leaf of a node, when it is short,
        // starts the leaf of the short values after the node, and the first
        // leaf ends the leaf of the short values before it when the two fit
        // in the copy limit. Any two neighbouring leaves hold more than the
        // copy limit together, so every node does.
        fn concatenation(q: *const Sequence) *T {
            var all: Run = .{ .hi = q.len() };
            // The totals are checked as they grow by values of at most
            // max_str_len, so they can't overflow before they are checked
            for (0..q.len()) |k| {
                const v = q.at(k);
                if (v.nbytes == 0)
                    continue;
                all.take(v);
                str.checkLen(all.nbytes);
            }
            if (all.count == 0)
                return str.empty(T);
            if (all.count == 1)
                return all.one.?;
            if (all.nbytes <= copy_limit)
                return all.copy(q);
            checkMemoryLimit(all.nbytes);
            return balancedOver(q);
        }

        fn balancedOver(q: *const Sequence) *T {
            var t: Tree = .{};
            var r: Run = .{};
            for (0..q.len()) |k| {
                var v = q.at(k);
                if (v.nbytes == 0)
                    continue;
                if (isShort(v)) {
                    if (r.nbytes + v.nbytes > 2 * copy_limit) {
                        t.add(r.leaf(q));
                        r = .{};
                    }
                    r.add(k, v);
                    continue;
                }
                if (r.count > 0) {
                    if (isNode(v)) {
                        const n = nodeOf(v);
                        if (r.nbytes + n.left.nbytes <= copy_limit and !isShort(n.right)) {
                            r.tail = n.left;
                            r.take(n.left);
                            v = n.right;
                        }
                    }
                    t.add(r.leaf(q));
                    r = .{};
                }
                if (isNode(v)) {
                    const n = nodeOf(v);
                    if (isShort(n.right) and !isShort(n.left)) if (q.after(k)) |next| if (isShort(next)) {
                        t.add(n.left);
                        r = .{ .head = n.right, .lo = k + 1, .hi = k + 1 };
                        r.take(n.right);
                        continue;
                    };
                }
                t.add(v);
            }
            if (r.count > 0)
                t.add(r.leaf(q));
            return t.sum();
        }

        pub fn concat(n: i64, parts: [*]const *T) callconv(.c) *T {
            return concatenation(&.{ .parts = parts[0..@intCast(n)] });
        }

        // parts with sep between each two
        pub fn join(sep: *T, parts: []const *T) *T {
            return concatenation(&.{ .parts = parts, .sep = if (sep.nbytes > 0) sep else null });
        }

        // Repetition

        // A new flat value of n copies of s, which is flat
        fn copies(s: *T, n: usize) *T {
            const res = str.unfilled(T, length(s) * @as(i64, @intCast(n)), sizeOf(s) * n);
            @memcpy(bytesOf(res)[0..sizeOf(s)], data(s));
            str.repeat(data(res), sizeOf(s));
            return res;
        }

        // The trees of n and n + 1 units, n >= 1. Each node is over a tree of
        // half its units, rounded up, and one of the rest, so the trees of
        // each depth are of two sizes, which the nodes above share.
        fn repeatPair(unit: *T, n: usize) struct { *T, *T } {
            if (n == 1)
                return .{ unit, node(unit, unit) };
            const half, const more = repeatPair(unit, n / 2);
            return if (n % 2 == 0)
                .{ node(half, half), node(more, half) }
            else
                .{ node(more, half), node(more, more) };
        }

        // s repeated n times, n >= 2, for a result of more than twice the
        // copy limit that is not too long: a balanced tree of nodes over one
        // shared unit, depth(s) + log2 n deep, with a flat leaf of the copies
        // left over at its end. The unit is s itself when s is longer than
        // the copy limit, rebuilt first when it is a node that fails the
        // balance test, since a rebuild visits a shared subtree once for each
        // reference; else it is as many whole copies of s as twice the copy
        // limit holds.
        pub fn repeated(s: *T, n: usize) *T {
            checkMemoryLimit(s.nbytes * @as(i64, @intCast(n)));
            if (isShort(s)) {
                const k = 2 * copy_limit / sizeOf(s);
                const tree, _ = repeatPair(copies(s, k), n / k);
                return if (n % k == 0) capped(tree) else over(tree, copies(s, n % k));
            }
            const unit = if (isNode(s) and !balanced(s)) rebuild(s, null) else s;
            const tree, _ = repeatPair(unit, n);
            return capped(tree);
        }

        // s, or its rebuild when it is too deep
        fn capped(s: *T) *T {
            return if (depth(s) >= depth_cap) rebuild(s, null) else s;
        }
    };
}
