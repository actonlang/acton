// The sort of sorted(): a stable merge sort that starts from the runs that are
// in order already, a simplified Timsort without galloping.
//
// From timsort.h of libxml2, which took it from https://github.com/swenson/sort:
//
// The MIT License (MIT)
//
// Copyright (c) 2010-2017 Christopher Swenson.
// Copyright (c) 2012 Vojtech Fried.
// Copyright (c) 2012 Google Inc. All Rights Reserved.
//
// Permission is hereby granted, free of charge, to any person obtaining a
// copy of this software and associated documentation files (the "Software"),
// to deal in the Software without restriction, including without limitation
// the rights to use, copy, modify, merge, publish, distribute, sublicense,
// and/or sell copies of the Software, and to permit persons to whom the
// Software is furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in
// all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
// FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
// DEALINGS IN THE SOFTWARE.

const std = @import("std");
const common = @import("common.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Ord = common.Ord;

// Sorts items, the array of a list. A comparison that raises leaves some order
// of them behind, in which an item can be missing and another be there twice.
pub fn sort(ord: *Ord, items: []Word) void {
    if (items.len <= 1) return;
    // The sort moves the items around in the array, through registers and
    // temp, so the barrier comes before the first move (rts/wbar.h)
    wbar.range(@ptrCast(items.ptr), items.len * @sizeOf(Word));
    if (items.len < 64) return insertionSort(ord, items, 1);
    var s: Merges = .{ .ord = ord, .items = items, .min_run = minRun(items.len) };
    for (0..3) |_| if (!s.pushRun()) return;
    while (true) {
        if (!s.balanced()) s.collapse() else if (!s.pushRun()) return;
    }
}

// Whether x comes after y: is neither less nor equal
inline fn after(ord: *Ord, x: Word, y: Word) bool {
    return !ord.lt(x, y) and !ord.eq(x, y);
}

// Sorts items, whose first sorted ones are in order
fn insertionSort(ord: *Ord, items: []Word, sorted: usize) void {
    for (sorted..items.len) |i| {
        if (!after(ord, items[i - 1], items[i])) continue;
        const x = items[i];
        const place = placeOf(ord, items[0..i], x);
        @memmove(items[place + 1 .. i + 1], items[place..i]);
        items[place] = x;
    }
}

// The index at which x goes into sorted, after the items that equal it, by a
// binary search. The last item comes after x.
fn placeOf(ord: *Ord, sorted: []const Word, x: Word) usize {
    var lo: usize = 0;
    var hi = sorted.len - 1;
    if (ord.lt(x, sorted[0])) return 0;
    // Only of an order that is not total, such as that of floats with a NaN
    if (after(ord, x, sorted[hi])) return hi;
    while (true) {
        const mid = lo + (hi - lo) / 2;
        if (ord.lt(x, sorted[mid])) {
            if (mid - lo <= 1) return mid;
            hi = mid;
        } else {
            if (hi - mid <= 1) return mid + 1;
            lo = mid;
        }
    }
}

// The length of the shortest run to merge, from 32 to 64, for which n is a
// power of 2 times it, or a little less
fn minRun(n: usize) usize {
    const shift = std.math.log2_int(usize, n) - 5;
    const rest = n & ((@as(usize, 1) << shift) - 1);
    return (n >> shift) + @intFromBool(rest != 0);
}

const Run = struct {
    start: usize,
    len: usize,
};

// The state of a sort: the runs that wait to be merged lie next to each other
// at the start of items
const Merges = struct {
    ord: *Ord,
    items: []Word,
    min_run: usize,
    // The start of the items that are in no run yet
    next: usize = 0,
    runs: [128]Run = undefined,
    n: usize = 0,
    // Holds the shorter run of a merge
    temp: []Word = &.{},

    // Adds the next run, or the last one and merges all, which ends the sort:
    // whether there are more
    fn pushRun(s: *Merges) bool {
        const rest = s.items[s.next..];
        const min = @min(s.min_run, rest.len);
        var len = findRun(s.ord, rest);
        if (len < min) {
            insertionSort(s.ord, rest[0..min], len);
            len = min;
        }
        s.runs[s.n] = .{ .start = s.next, .len = len };
        s.n += 1;
        s.next += len;
        if (s.next < s.items.len) return true;
        while (s.n > 1) s.merge(s.n - 2);
        return false;
    }

    // Whether each run is longer than the next two together, which bounds the
    // number of runs that wait
    fn balanced(s: *const Merges) bool {
        const r = s.runs[0..s.n];
        const n = r.len;
        if (n < 2) return true;
        return r[n - 2].len > r[n - 1].len and (n == 2 or r[n - 3].len > r[n - 2].len + r[n - 1].len);
    }

    // Merges until the last runs are balanced
    fn collapse(s: *Merges) void {
        while (s.n > 1) {
            const r = s.runs[0..s.n];
            const n = r.len;
            if (n == 2) {
                if (r[0].len + r[1].len == s.items.len or r[0].len <= r[1].len) s.merge(0);
                return;
            }
            const b, const c, const d = .{ r[n - 3].len, r[n - 2].len, r[n - 1].len };
            if (c <= d) {
                s.merge(n - 2);
            } else if (b <= c + d or (n > 3 and r[n - 4].len <= b + c)) {
                s.merge(n - 3);
            } else return;
        }
    }

    // Merges run i with the next one
    fn merge(s: *Merges, i: usize) void {
        const a = s.runs[i];
        const b = s.runs[i + 1];
        const items = s.items[a.start..][0 .. a.len + b.len];
        if (a.len < b.len) s.mergeUp(items, a.len) else s.mergeDown(items, a.len);
        s.runs[i].len = items.len;
        s.n -= 1;
        if (i + 1 < s.n) s.runs[i + 1] = s.runs[i + 2];
    }

    // Merges the runs of items before and from middle, from the start on
    fn mergeUp(s: *Merges, items: []Word, middle: usize) void {
        const a = s.copyToTemp(items[0..middle]);
        var i: usize = 0;
        var j = middle;
        var to: usize = 0;
        while (i < a.len and j < items.len) : (to += 1) {
            if (after(s.ord, a[i], items[j])) {
                items[to] = items[j];
                j += 1;
            } else {
                items[to] = a[i];
                i += 1;
            }
        }
        @memcpy(items[to..][0 .. a.len - i], a[i..]);
    }

    // The same from the end on
    fn mergeDown(s: *Merges, items: []Word, middle: usize) void {
        const b = s.copyToTemp(items[middle..]);
        var i = middle;
        var j = b.len;
        var to = items.len;
        while (i > 0 and j > 0) {
            to -= 1;
            if (after(s.ord, items[i - 1], b[j - 1])) {
                i -= 1;
                items[to] = items[i];
            } else {
                j -= 1;
                items[to] = b[j];
            }
        }
        @memcpy(items[to - j ..][0..j], b[0..j]);
    }

    // The memory of temp is from the collector, as an item can have its only
    // reference there. The array that s has held since its allocation needs no
    // write barrier.
    fn copyToTemp(s: *Merges, run: []const Word) []const Word {
        if (s.temp.len < run.len) s.temp = common.elems(run.len);
        @memcpy(s.temp[0..run.len], run);
        return s.temp[0..run.len];
    }
};

// The length of the run that items starts with, at least 2 items unless there
// is only one. A run in falling order is turned around. The last item is left
// out of a longer run.
fn findRun(ord: *Ord, items: []Word) usize {
    if (items.len == 1) return 1;
    const falling = after(ord, items[0], items[1]);
    var n: usize = 2;
    while (n < items.len - 1 and after(ord, items[n - 1], items[n]) == falling) n += 1;
    if (falling) std.mem.reverse(Word, items[0..n]);
    return n;
}
