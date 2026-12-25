// The forms of an immutable list and the operations on them. A tree is a
// relaxed radix balanced tree (Bagwell and Rompf 2011; L'orange 2014) with a
// tail. ilist.h describes the structs, which it declares for C.
//
// An array, a node or a tree object is filled while only a local variable
// holds it, so the stores into it need no write barrier.
//
// This file exports nothing. Everything here but the raises runs at compile
// time too, where the values become constants.

const std = @import("std");
const common = @import("common.zig");

const Word = common.Word;
const Class = common.Class;
const alloc = common.alloc;
const elems = common.elems;
const keep = common.keep;

const bits = 5;
// The children of a node, and the elements of a leaf
pub const width = 1 << bits;
// A slice of at most this many elements is a copy
const copy_limit = width;
// A sum of at most this many elements is a copy
const add_copy_limit = 2 * width;
// The extra children that a join leaves in a node
const slack = 2;

// MAX_LIST_LEN in list.h
const max_len: i64 = std.math.maxInt(i64) / 8;

extern var B_ilistG_methods: Class;
extern var B_ValueErrorG_methods: Class;

// struct B_ilist
pub const Ilist = extern struct {
    class: *Class = &B_ilistG_methods,
    data: ?[*]const Word = null,
    part: ?*const anyopaque = null,
    length: i64 = 0,

    pub inline fn len(il: *const Ilist) usize {
        return @intCast(il.length);
    }

    pub fn isTree(il: *const Ilist) bool {
        return il.data == null and il.length > 0;
    }

    inline fn tree(il: *const Ilist) *const Tree {
        return @ptrCast(@alignCast(il.part.?));
    }

    // The elements, of a value that is no tree
    inline fn flat(il: *const Ilist) []const Word {
        return if (il.data) |data| data[0..il.len()] else &.{};
    }
};

// struct B_ilist_tree
const Tree = extern struct {
    root: *const Node,
    tail: [*]const Word,
    shift: u8,
    tail_len: u8,

    inline fn tailElems(t: *const Tree) []const Word {
        return t.tail[0..t.tail_len];
    }
};

// struct B_ilist_sizes
const Sizes = extern struct {
    // int64_t in C
    total: [width]usize,
};

// struct B_ilist_node
const Node = extern struct {
    sizes: ?*const Sizes,
    child: [width]?*const anyopaque,
};

inline fn asNode(child: ?*const anyopaque) *const Node {
    return @ptrCast(@alignCast(child.?));
}

inline fn asLeaf(child: ?*const anyopaque) [*]const Word {
    return @ptrCast(@alignCast(child.?));
}

// leaf as the child of a node
inline fn asChild(leaf: []const Word) *const anyopaque {
    return @ptrCast(leaf.ptr);
}

pub const empty: Ilist = .{};

// A value of length elements: those at data, or if it is null, those of the
// Tree at part
fn value(data: ?[*]const Word, length: usize, part: ?*const anyopaque) *Ilist {
    return common.new(Ilist{ .data = data, .length = @intCast(length), .part = part });
}

// A flat value of the elements of data, from keep
pub fn fromElems(data: []const Word) *Ilist {
    return if (data.len == 0) @constCast(&empty) else value(data.ptr, data.len, null);
}

pub fn checkLen(n: i64) void {
    if (n > max_len) raiseTooLong();
}

fn raiseTooLong() noreturn {
    common.raise(&B_ValueErrorG_methods, "result too long");
}

// A copy of a and then b
fn concat(a: []const Word, b: []const Word) []const Word {
    const data = elems(a.len + b.len);
    @memcpy(data[0..a.len], a);
    @memcpy(data[a.len..], b);
    return keep(data);
}

// Nodes ///////////////////////////////////////////////////////////////////////

const Shift = u6;

// The most elements of a child of a node at shift
inline fn full(shift: Shift) usize {
    return @as(usize, 1) << shift;
}

// The number of children of node, which is at shift and holds size elements
fn childCount(node: *const Node, shift: Shift, size: usize) usize {
    var k = (size - 1) >> shift;
    if (node.sizes) |sizes| {
        while (sizes.total[k] < size) k += 1;
    }
    return k + 1;
}

// The child of node, which is at shift, that holds element i.*, which becomes
// the index in the child. No child holds more than full(shift) elements, so
// the child is not before i.* >> shift.
inline fn findChild(node: *const Node, shift: Shift, i: *usize) usize {
    var k = i.* >> shift;
    const sizes = node.sizes orelse {
        i.* &= full(shift) - 1;
        return k;
    };
    // The number of elements before child k. Loading it after the search
    // instead took longer.
    var before = if (k > 0) sizes.total[k - 1] else 0;
    while (sizes.total[k] <= i.*) : (k += 1) before = sizes.total[k];
    i.* -= before;
    return k;
}

// The number of elements in child k of node, which is at shift and holds size
// elements
fn childSize(node: *const Node, shift: Shift, size: usize, k: usize) usize {
    if (node.sizes) |sizes|
        return sizes.total[k] - if (k > 0) sizes.total[k - 1] else 0;
    return @min(size - (k << shift), full(shift));
}

// A node at shift of children with the given sizes
fn newNode(child: []const ?*const anyopaque, size: []const usize, shift: Shift) *const Node {
    const node = alloc(Node);
    @memcpy(node.child[0..child.len], child);
    var all_full = true;
    for (size[0 .. size.len - 1]) |n| all_full = all_full and n == full(shift);
    if (!all_full) {
        const sizes = alloc(Sizes);
        var total: usize = 0;
        for (&sizes.total, 0..) |*t, k| {
            if (k < size.len) total += size[k];
            t.* = total;
        }
        node.sizes = keep(sizes);
    }
    return keep(node);
}

// The children of one or two nodes at one shift, on the stack while they
// change
const Kids = struct {
    n: usize = 0,
    child: [2 * width]?*const anyopaque = undefined,
    size: [2 * width]usize = undefined,

    inline fn push(kids: *Kids, child: *const anyopaque, size: usize) void {
        kids.child[kids.n] = child;
        kids.size[kids.n] = size;
        kids.n += 1;
    }

    // Add children from to end - 1 of node, which is at shift and holds size
    // elements
    fn pushNode(kids: *Kids, node: *const Node, shift: Shift, size: usize, from: usize, end: usize) void {
        for (from..end) |k| kids.push(node.child[k].?, childSize(node, shift, size, k));
    }

    // A node at shift of the children from to end - 1
    fn toNode(kids: *const Kids, from: usize, end: usize, shift: Shift) Root {
        var size: usize = 0;
        for (kids.size[from..end]) |s| size += s;
        return .{
            .node = newNode(kids.child[from..end], kids.size[from..end], shift),
            .shift = shift,
            .size = size,
        };
    }

    // Move slots between the children of a node at shift, until there are at
    // most slack more children than the fewest that could hold the slots.
    // This bounds the search in findChild. A slot is an element of a leaf or
    // a child of a node.
    fn balance(kids: *Kids, shift: Shift) void {
        var slots: [2 * width]usize = undefined;
        var want: [2 * width]usize = undefined;
        var sum: usize = 0;
        for (0..kids.n) |k| {
            slots[k] = if (shift == bits)
                kids.size[k]
            else if (kids.size[k] == full(shift))
                width
            else
                childCount(asNode(kids.child[k]), shift - bits, kids.size[k]);
            want[k] = slots[k];
            sum += slots[k];
        }
        const most = (sum + width - 1) / width + slack;
        if (kids.n <= most) return;
        var n = kids.n;
        var k: usize = 0;
        while (n > most) : (n -= 1) {
            // The first child with room for more than one slot is spread over
            // the children after it
            while (want[k] >= width - 1) k += 1;
            var rest = want[k];
            while (rest > 0) : (k += 1) {
                const all = rest + want[k + 1];
                want[k] = @min(all, width);
                rest = all - want[k];
            }
            @memmove(want[k .. n - 1], want[k + 1 .. n]);
            k -= 1;
        }
        const old = kids.*;
        var from: Gather = .{ .kids = &old, .slots = &slots, .shift = shift };
        kids.n = 0;
        for (want[0..n]) |w| from.move(w, kids);
    }
};

// Takes the slots of kids, the children of a node at shift, one after the
// other: the next is slot slot of child k
const Gather = struct {
    kids: *const Kids,
    slots: *const [2 * width]usize,
    shift: Shift,
    k: usize = 0,
    slot: usize = 0,

    // Add one child of want slots to to
    fn move(g: *Gather, want: usize, to: *Kids) void {
        const kids = g.kids;
        if (g.slot == 0 and g.slots[g.k] == want) {
            to.push(kids.child[g.k].?, kids.size[g.k]);
            g.k += 1;
            return;
        }
        if (g.shift == bits) {
            const leaf = elems(want);
            var have: usize = 0;
            while (have < want) {
                const from = asLeaf(kids.child[g.k]);
                const start = g.slot;
                const take = g.step(want - have);
                @memcpy(leaf[have..][0..take], from[start..][0..take]);
                have += take;
            }
            to.push(asChild(keep(leaf)), want);
            return;
        }
        var below: Kids = .{};
        while (below.n < want) {
            const node = asNode(kids.child[g.k]);
            const size = kids.size[g.k];
            const start = g.slot;
            below.pushNode(node, g.shift - bits, size, start, start + g.step(want - below.n));
        }
        const child = below.toNode(0, below.n, g.shift - bits);
        to.push(child.node, child.size);
    }

    // Step over at most most slots of child k, and return how many
    inline fn step(g: *Gather, most: usize) usize {
        const n = @min(g.slots[g.k] - g.slot, most);
        g.slot += n;
        if (g.slot == g.slots[g.k]) {
            g.slot = 0;
            g.k += 1;
        }
        return n;
    }
};

// Trees ///////////////////////////////////////////////////////////////////////

// The nodes of a tree without its tail, or a part of them: a node at shift
// that holds size elements, or below shift bits a leaf
const Root = struct {
    node: *const anyopaque,
    shift: Shift,
    size: usize,

    inline fn top(r: Root) *const Node {
        return asNode(r.node);
    }

    inline fn leaf(r: Root) []const Word {
        return asLeaf(r.node)[0..r.size];
    }

    inline fn count(r: Root) usize {
        return childCount(r.top(), r.shift, r.size);
    }

    fn child(r: Root, k: usize) Root {
        return .{
            .node = r.top().child[k].?,
            .shift = r.shift - bits,
            .size = childSize(r.top(), r.shift, r.size, k),
        };
    }
};

// One node, or two at one shift
const Nodes = struct {
    first: Root,
    second: ?Root = null,

    fn root(nodes: Nodes) Root {
        var r = nodes.first;
        if (nodes.second) |second| {
            r.shift += bits;
            r.node = newNode(&.{ r.node, second.node }, &.{ r.size, second.size }, r.shift);
            r.size += second.size;
        }
        while (r.shift > bits and r.count() == 1) r = r.child(0);
        return r;
    }
};

fn treeValue(r: Root, tail: []const Word) *Ilist {
    const t = alloc(Tree);
    t.* = .{ .root = r.top(), .tail = tail.ptr, .shift = r.shift, .tail_len = @intCast(tail.len) };
    return value(null, r.size + tail.len, keep(t));
}

// Give node, which is at shift, children from child from on that hold the
// elements of data. The leaves are pointers into data.
fn carveInto(node: *Node, from: usize, data: []const Word, shift: Shift) void {
    var k = from;
    var i: usize = 0;
    while (i < data.len) : (k += 1) {
        const part = data[i..@min(i + full(shift), data.len)];
        if (shift == bits) {
            node.child[k] = asChild(part);
        } else {
            const child = alloc(Node);
            carveInto(child, 0, part, shift - bits);
            node.child[k] = keep(child);
        }
        i += part.len;
    }
}

fn carve(data: []const Word) Root {
    var shift: Shift = bits;
    while (data.len > width * full(shift)) shift += bits;
    const node = alloc(Node);
    carveInto(node, 0, data, shift);
    return .{ .node = keep(node), .shift = shift, .size = data.len };
}

fn treeRoot(il: *const Ilist) Root {
    const t = il.tree();
    return .{ .node = t.root, .shift = @intCast(t.shift), .size = il.len() - t.tail_len };
}

const Split = struct { root: Root, tail: []const Word };

// The nodes and the tail of a tree, or of a value of more than width elements
// in one array, whose leaves then lie in that array
fn split(il: *const Ilist) Split {
    if (il.data == null)
        return .{ .root = treeRoot(il), .tail = il.tree().tailElems() };
    const data = il.flat();
    const from = data.len - ((data.len - 1) % width + 1);
    return .{ .root = carve(data[0..from]), .tail = data[from..] };
}

// A chain of nodes up to shift that holds only leaf
fn chain(leaf: []const Word, shift: Shift) *const anyopaque {
    var child = asChild(leaf);
    var s: Shift = bits;
    while (s <= shift) : (s += bits) {
        const above = alloc(Node);
        above.child[0] = child;
        child = keep(above);
    }
    return child;
}

// node, which is at shift and holds size elements, with leaf after its last
// element, or null if its last node at some shift has no room
fn pushLeaf(node: *const Node, shift: Shift, size: usize, leaf: []const Word) ?*const Node {
    var k = childCount(node, shift, size) - 1;
    var all_full = true;
    var child: ?*const anyopaque = null;
    if (shift > bits)
        child = pushLeaf(asNode(node.child[k]), shift - bits, childSize(node, shift, size, k), leaf);
    if (child == null) {
        k += 1;
        if (k == width) return null;
        all_full = size == k << shift;
        child = chain(leaf, shift - bits);
    }
    const res = alloc(Node);
    @memcpy(res.child[0..k], node.child[0..k]);
    res.child[k] = child;
    if (node.sizes != null or !all_full) {
        const sizes = alloc(Sizes);
        for (sizes.total[0..k], 0..) |*total, j| {
            total.* = if (node.sizes) |old|
                old.total[j]
            else if (j < k - 1) (j + 1) << shift else size;
        }
        @memset(sizes.total[k..], size + leaf.len);
        res.sizes = keep(sizes);
    }
    return keep(res);
}

fn pushRoot(r: Root, leaf: []const Word) Root {
    const size = r.size + leaf.len;
    if (pushLeaf(r.top(), r.shift, r.size, leaf)) |node|
        return .{ .node = node, .shift = r.shift, .size = size };
    const shift = r.shift + bits;
    const node = newNode(&.{ r.node, chain(leaf, r.shift) }, &.{ r.size, leaf.len }, shift);
    return .{ .node = node, .shift = shift, .size = size };
}

// node, which is at shift and holds size elements, and after them the elements
// of data, for which it has room. The first of them fill up the last leaf of
// node, so that the other leaves can be pointers into data and no node needs
// sizes. null if a node on the right edge of node has sizes. If none has, the
// other nodes are full and have none either.
fn fillNode(node: *const Node, shift: Shift, size: usize, data: []const Word) ?*const Node {
    if (node.sizes != null) return null;
    const k = childCount(node, shift, size) - 1;
    const have = size - (k << shift);
    const fill = @min(data.len, full(shift) - have);
    var last = node.child[k];
    if (fill > 0) {
        if (shift == bits)
            last = asChild(concat(asLeaf(node.child[k])[0..have], data[0..fill]))
        else
            last = fillNode(asNode(node.child[k]), shift - bits, have, data[0..fill]) orelse return null;
    }
    const res = alloc(Node);
    @memcpy(res.child[0..k], node.child[0..k]);
    res.child[k] = last;
    carveInto(res, k + 1, data[fill..], shift);
    return keep(res);
}

// The same for a root, which gets nodes above it where it has no room
fn fillRoot(root: Root, data: []const Word) ?Root {
    var r = root;
    while (r.size + data.len > width * full(r.shift)) {
        const above = alloc(Node);
        above.child[0] = r.node;
        r.node = keep(above);
        r.shift += bits;
    }
    r.node = fillNode(r.top(), r.shift, r.size, data) orelse return null;
    r.size += data.len;
    return r;
}

// The elements of root, the tail and then more, which is not empty and with
// the tail has at most 2 * width elements
fn extend(root: Root, tail: []const Word, more: []const Word) *Ilist {
    if (tail.len + more.len <= width)
        return treeValue(root, concat(tail, more));
    const fill = width - tail.len;
    const leaf = if (fill > 0) concat(tail, more[0..fill]) else tail;
    const r = pushRoot(root, leaf);
    return treeValue(r, concat(&.{}, more[fill..]));
}

// Reads ///////////////////////////////////////////////////////////////////////

// Elements that lie next to each other in one array, the first of which has
// index start in the ilist
pub const Run = struct {
    data: []const Word,
    start: usize,
};

// The run that holds element i, i < il.len()
pub fn runAt(il: *const Ilist, i: usize) Run {
    if (il.data != null) return .{ .data = il.flat(), .start = 0 };
    const t = il.tree();
    var size = il.len() - t.tail_len;
    if (i >= size) return .{ .data = t.tailElems(), .start = size };
    var node = t.root;
    var at = i;
    var shift: Shift = @intCast(t.shift);
    while (true) : (shift -= bits) {
        const k = findChild(node, shift, &at);
        size = childSize(node, shift, size, k);
        if (shift == bits)
            return .{ .data = asLeaf(node.child[k])[0..size], .start = i - at };
        node = asNode(node.child[k]);
    }
}

fn getFromTree(il: *const Ilist, index: usize) Word {
    const t = il.tree();
    const size = il.len() - t.tail_len;
    if (index >= size) return t.tail[index - size];
    var i = index;
    var node = t.root;
    var shift: Shift = @intCast(t.shift);
    while (shift > bits) : (shift -= bits)
        node = asNode(node.child[findChild(node, shift, &i)]);
    return asLeaf(node.child[findChild(node, bits, &i)])[i];
}

// Element i, i < il.len()
pub inline fn get(il: *const Ilist, i: usize) Word {
    return if (il.data) |data| data[i] else getFromTree(il, i);
}

// Reads of elements that lie near each other: it holds the run of the element
// read last
pub const Reader = struct {
    il: *const Ilist,
    run: Run = .{ .data = &.{}, .start = 0 },

    // Element i, i < il.len()
    pub inline fn read(r: *Reader, i: usize) Word {
        if (i < r.run.start or i - r.run.start >= r.run.data.len)
            r.run = runAt(r.il, i);
        return r.run.data[i - r.run.start];
    }
};

// Copy the elements of il from index from on that fill to
fn copyElems(to: []Word, il: *const Ilist, from: usize) void {
    var n: usize = 0;
    while (n < to.len) {
        const run = runAt(il, from + n);
        const part = run.data[from + n - run.start ..];
        const take = @min(part.len, to.len - n);
        @memcpy(to[n..][0..take], part[0..take]);
        n += take;
    }
}

// n elements of il from index i on, as a flat value of its own
pub fn copy(il: *const Ilist, i: usize, n: usize) *Ilist {
    if (n == 0) return @constCast(&empty);
    const data = elems(n);
    copyElems(data, il, i);
    return fromElems(keep(data));
}

// il itself if its elements lie in one array, else a flat copy
pub fn contiguous(il: *Ilist) *Ilist {
    return if (il.isTree()) copy(il, 0, il.len()) else il;
}

// Slices //////////////////////////////////////////////////////////////////////

// The first end elements of node, 1 <= end <= size
fn cutRight(node: *const Node, shift: Shift, size: usize, end: usize) *const Node {
    if (end == size) return node;
    var last = end - 1;
    const k = findChild(node, shift, &last);
    var kids: Kids = .{};
    kids.pushNode(node, shift, size, 0, k + 1);
    if (shift > bits)
        kids.child[k] = cutRight(asNode(node.child[k]), shift - bits, kids.size[k], last + 1);
    kids.size[k] = last + 1;
    return kids.toNode(0, kids.n, shift).top();
}

// The elements of node from from on, from < size
fn cutLeft(node: *const Node, shift: Shift, size: usize, from: usize) *const Node {
    if (from == 0) return node;
    var start = from;
    const k = findChild(node, shift, &start);
    var kids: Kids = .{};
    kids.pushNode(node, shift, size, k, childCount(node, shift, size));
    kids.child[0] = if (shift == bits)
        asChild(asLeaf(node.child[k])[start..kids.size[0]])
    else
        cutLeft(asNode(node.child[k]), shift - bits, kids.size[0], start);
    kids.size[0] -= start;
    return kids.toNode(0, kids.n, shift).top();
}

// Elements start to stop - 1 of il, start <= stop <= il.len()
pub fn slice(il: *Ilist, start: usize, stop: usize) *Ilist {
    const n = stop - start;
    if (n == il.len()) return il;
    if (n <= copy_limit) return copy(il, start, n);
    if (il.data) |data| return value(data + start, n, il.part orelse @ptrCast(data));
    // The run that holds the last element gives the tail. It starts after
    // start, since the slice is longer than a run.
    const last = runAt(il, stop - 1);
    const r = treeRoot(il);
    const node = cutRight(r.top(), r.shift, r.size, last.start);
    const nodes: Nodes = .{ .first = .{
        .node = cutLeft(node, r.shift, last.start, start),
        .shift = r.shift,
        .size = last.start - start,
    } };
    return treeValue(nodes.root(), last.data[0 .. stop - last.start]);
}

// Concatenation ///////////////////////////////////////////////////////////////

// The elements of l and then those of r, in one or two nodes at the higher
// shift of the two. Only the nodes on the right edge of l and on the left edge
// of r change.
fn join(l: Root, r: Root) Nodes {
    const shift = @max(l.shift, r.shift);
    // The last child of l and the first of r, or all of the lower one
    var last = l;
    var first = r;
    var kids: Kids = .{};
    if (l.shift == shift) {
        const n = l.count();
        last = l.child(n - 1);
        kids.pushNode(l.top(), shift, l.size, 0, n - 1);
    }
    if (r.shift == shift) first = r.child(0);
    if (shift > bits) {
        const mid = join(last, first);
        kids.push(mid.first.node, mid.first.size);
        if (mid.second) |second| kids.push(second.node, second.size);
    } else if (last.size + first.size <= width) {
        // Two leaves that fit in one become one. So the parts of a tree with
        // full leaves, put back around a replaced element, have full leaves.
        kids.push(asChild(concat(last.leaf(), first.leaf())), last.size + first.size);
    } else {
        kids.push(last.node, last.size);
        kids.push(first.node, first.size);
    }
    if (r.shift == shift)
        kids.pushNode(r.top(), shift, r.size, 1, r.count());

    kids.balance(shift);
    const end = @min(kids.n, width);
    return .{
        .first = kids.toNode(0, end, shift),
        .second = if (end < kids.n) kids.toNode(end, kids.n, shift) else null,
    };
}

pub fn add(a: *Ilist, b: *Ilist) *Ilist {
    if (a.length == 0) return b;
    if (b.length == 0) return a;
    checkLen(a.length + b.length);
    const n = a.len() + b.len();
    if (n <= add_copy_limit) {
        const data = elems(n);
        copyElems(data[0..a.len()], a, 0);
        copyElems(data[a.len()..], b, 0);
        return fromElems(keep(data));
    }
    var l: Root = undefined;
    if (a.data != null and a.len() <= width) {
        l = carve(a.flat());
    } else {
        const parts = split(a);
        if (b.data != null and parts.tail.len + b.len() <= 2 * width)
            return extend(parts.root, parts.tail, b.flat());
        l = pushRoot(parts.root, parts.tail);
    }
    if (b.data != null) {
        // b has more than width elements here
        const from = b.len() - ((n - 1) % width + 1);
        if (fillRoot(l, b.flat()[0..from])) |r|
            return treeValue(r, b.flat()[from..]);
    }
    const parts = split(b);
    return treeValue(join(l, parts.root).root(), parts.tail);
}

pub fn mul(il: *Ilist, count: i64) *Ilist {
    if (il.length == 0 or count <= 0) return @constCast(&empty);
    if (count == 1) return il;
    // The count times the length could overflow, so the count is checked
    // against how many copies fit instead
    if (count > @divTrunc(max_len, il.length)) raiseTooLong();
    const n = il.len();
    const data = elems(n * @as(usize, @intCast(count)));
    copyElems(data[0..n], il, 0);
    var i = n;
    while (i < data.len) : (i += n) @memcpy(data[i..][0..n], data[0..n]);
    return fromElems(keep(data));
}

// Constants ///////////////////////////////////////////////////////////////////

// The value that ilist() makes of the elements of data, a constant
pub fn constant(comptime data: []const Word) *const Ilist {
    return comptime fromElems(data);
}
