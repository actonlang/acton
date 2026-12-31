// The NotImplemented bodies of xml.act: decode, with libxml2, and
// Node.encode.
//
// libxml2 allocates with malloc and free. A Decoder holds what it allocated,
// and frees it when the document is converted or that raises.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;
const wbar = acton.wbar;

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const List = common.List;
const Tuple = common.Tuple;
const Exception = common.Exception;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");
const Show = common.Opaque("struct stdQ_xmlQ_ShowD_XmlParseError");
const ParserCtxt = common.Opaque("xmlParserCtxt");
const ParserInput = common.Opaque("xmlParserInput");
const Doc = common.Opaque("xmlDoc");

// xmlElementType in libxml/tree.h, of the nodes that decode knows
const XmlType = enum(c_uint) {
    element = 1,
    text = 3,
    cdata = 4,
    comment = 8,
    _,
};

// Options of the parser: no error and warning reports on stderr, nodes over
// libxml2's default limit of 10 MB, up to 1 GB, and no use of the global record
// of the last error, so that parsing writes no state that threads share.
const parse_noerror = 1 << 5;
const parse_huge = 1 << 19;
const parse_no_global_error = 1 << 28;

pub const c_include =
    \\#define LIBXML_STATIC
    \\#include <libxml/xmlmemory.h>
    \\#include <libxml/parser.h>
;

pub const c_values = .{
    .{ "XML_ELEMENT_NODE", @intFromEnum(XmlType.element) },
    .{ "XML_TEXT_NODE", @intFromEnum(XmlType.text) },
    .{ "XML_CDATA_SECTION_NODE", @intFromEnum(XmlType.cdata) },
    .{ "XML_COMMENT_NODE", @intFromEnum(XmlType.comment) },
    .{ "XML_PARSE_NOERROR", parse_noerror },
    .{ "XML_PARSE_HUGE", parse_huge },
    .{ "XML_PARSE_NO_GLOBAL_ERROR", parse_no_global_error },
};

// What this file uses of C and of base
pub const c = struct {
    pub extern fn xmlInitParser() void;
    pub extern fn xmlNewParserCtxt() ?*ParserCtxt;
    pub extern fn xmlFreeParserCtxt(ctxt: ?*ParserCtxt) void;
    pub extern fn xmlCtxtUseOptions(ctxt: *ParserCtxt, options: c_int) c_int;
    pub extern fn xmlNewInputFromMemory(url: ?[*:0]const u8, mem: *const anyopaque, size: usize, flags: c_uint) ?*ParserInput;
    pub extern fn xmlCtxtParseDocument(ctxt: *ParserCtxt, input: ?*ParserInput) ?*Doc;
    pub extern fn xmlCtxtGetLastError(ctxt: *anyopaque) ?*const XmlError;
    pub extern fn xmlFreeDoc(doc: ?*Doc) void;
    pub extern fn xmlDocGetRootElement(doc: *const Doc) ?*XmlNode;
    pub extern fn xmlGetProp(node: *const XmlNode, name: [*]const u8) ?[*]u8;
    pub extern var xmlFree: *const fn (?*anyopaque) callconv(.c) void;
    pub extern fn free(ptr: ?*anyopaque) void;

    pub extern fn actStrRead(s: *Str, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actStrFromCStringLengthCopy(s: [*]const c_char, nbytes: i64) *Str;
    pub extern fn actStrUnfilled(nchars: i64, nbytes: i64) *Str;
    pub extern fn actStrCopyTo(dst: [*]u8, s: *Str) void;
    pub extern fn actStrChunks(it: *common.Chunks, s: *Str) void;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: Word) ?*NoneType;
    pub extern fn stdQ_xmlQ_NodeG_new(tag: *Str, nsdefs: *List, prefix: ?*Str, attributes: *List, children: *List, text: ?*Str, tail: ?*Str) *Node;
    pub extern fn stdQ_xmlQ_XmlParseErrorG_new_optional(msg: *Str, line: OptionalInt, column: OptionalInt) *XmlParseError;
    pub extern fn stdQ_xmlQ_ShowD_XmlParseErrorG_new() *Show;
};

// The structs of libxml2 ///////////////////////////////////////////////////////

// The start of struct _xmlNs in libxml/tree.h: the definition of a namespace
const XmlNs = extern struct {
    next: ?*XmlNs,
    type: XmlType,
    href: ?[*]const u8,
    prefix: ?[*]const u8,

    pub const c_start = "xmlNs";
};

// The start of struct _xmlAttr in libxml/tree.h
const XmlAttr = extern struct {
    _private: ?*anyopaque,
    type: XmlType,
    name: [*]const u8,
    children: ?*XmlNode,
    last: ?*XmlNode,
    parent: ?*XmlNode,
    next: ?*XmlAttr,
    prev: ?*XmlAttr,
    doc: ?*Doc,
    ns: ?*XmlNs,

    pub const c_start = "xmlAttr";

    // libxml2 handles namespace prefixes in two ways:
    // 1. Defined namespaces: ns is set, name has the local name only.
    //    xmlns:ns="http://foo" ns:op="x" -> ns.prefix = "ns", name = "op"
    // 2. Undefined namespaces: ns is null, name has the full prefixed name.
    //    ns:op="x" (no xmlns:ns) -> ns = null, name = "ns:op"
    fn fullName(attr: *const XmlAttr) *Str {
        if (attr.ns) |ns| if (ns.prefix) |prefix|
            return common.c.@"$FORMAT"("%s:%s", prefix, attr.name);
        return newStr(span(attr.name));
    }
};

// The start of struct _xmlNode in libxml/tree.h
const XmlNode = extern struct {
    _private: ?*anyopaque,
    type: XmlType,
    name: [*]const u8,
    children: ?*XmlNode,
    last: ?*XmlNode,
    parent: ?*XmlNode,
    next: ?*XmlNode,
    prev: ?*XmlNode,
    doc: ?*Doc,
    ns: ?*XmlNs,
    content: ?[*]u8,
    properties: ?*XmlAttr,
    nsDef: ?*XmlNs,

    pub const c_start = "xmlNode";
};

// The start of struct _xmlError in libxml/xmlerror.h
const XmlError = extern struct {
    domain: c_int,
    code: c_int,
    message: ?[*:0]u8,
    level: c_uint,
    file: ?[*:0]u8,
    line: c_int,
    str1: ?[*:0]u8,
    str2: ?[*:0]u8,
    str3: ?[*:0]u8,
    int1: c_int,
    // The column
    int2: c_int,

    pub const c_start = "xmlError";
};

// The string s of libxml2, which ends at a NUL
fn span(s: [*]const u8) []const u8 {
    return std.mem.span(@as([*:0]const u8, @ptrCast(s)));
}

fn newStr(s: []const u8) *Str {
    return c.actStrFromCStringLengthCopy(@ptrCast(s.ptr), @intCast(s.len));
}

fn append(list: *List, elem: Word) void {
    _ = c.B_list_base_append(@ptrCast(list), elem);
}

// XmlParseError ///////////////////////////////////////////////////////////////

// ?int in optional.h
const OptionalInt = extern struct {
    present: u64 = 0,
    value: i64 = 0,

    pub const c_name = "B_OptionalInt";

    // libxml2 has 0 for a position that it does not know
    fn position(n: c_int) OptionalInt {
        return if (n > 0) .{ .present = 1, .value = n } else .{};
    }
};

// struct stdQ_xmlQ_XmlParseError in the generated xml.h
const XmlParseError = extern struct {
    exception: Exception,

    pub const c_start = "struct stdQ_xmlQ_XmlParseError";
    pub const c_fields = .{ .exception = "" };

    fn raise(message: *Str, line: OptionalInt, column: OptionalInt) noreturn {
        @branchHint(.cold);
        const show = c.stdQ_xmlQ_ShowD_XmlParseErrorG_new();
        const e = &c.stdQ_xmlQ_XmlParseErrorG_new_optional(message, line, column).exception;
        @atomicStore(?*const anyopaque, &e.exception_show, show, .seq_cst);
        wbar.after(&e.exception_show, show);
        common.c.@"$RAISE"(e);
    }

    fn raiseText(comptime message: []const u8) noreturn {
        raise(newStr(message), .{}, .{});
    }
};

// decode //////////////////////////////////////////////////////////////////////

const Decoder = struct {
    data: *Str,
    result: ?*Node = null,
    // What to free
    ctxt: ?*ParserCtxt = null,
    doc: ?*Doc = null,
    // The bytes of data, if it is a node
    copy: ?[*]u8 = null,
    // The value of an attribute, of which libxml2 makes a copy
    value: ?[*]u8 = null,

    fn run(d: *Decoder) void {
        const raised = common.catching(d, decodeDoc);
        c.xmlFree(d.value);
        c.xmlFreeDoc(d.doc);
        c.xmlFreeParserCtxt(d.ctxt);
        c.free(d.copy);
        if (raised) |e| common.c.@"$RAISE"(e);
    }

    fn decodeDoc(d: *Decoder) void {
        // The error of a failed parse is taken from the context, which has
        // the last one of this parse, whatever else libxml2 does. For an
        // empty document that is "Document is empty".
        const ctxt = c.xmlNewParserCtxt() orelse XmlParseError.raiseText("XML parse error");
        d.ctxt = ctxt;
        _ = c.xmlCtxtUseOptions(ctxt, parse_noerror | parse_no_global_error | parse_huge);
        // libxml2 parses from a copy of the str's bytes with a NUL after them,
        // which it makes here and frees with the input. Without the copy
        // (XML_INPUT_BUF_STATIC) it reads the bytes in pieces as it parses,
        // which makes a small document's parse about a tenth slower.
        const input = c.xmlNewInputFromMemory(null, c.actStrRead(d.data, &d.copy), @intCast(d.data.nbytes), 0);
        c.free(d.copy);
        d.copy = null;
        const doc = c.xmlCtxtParseDocument(ctxt, input) orelse raiseLastError(ctxt);
        d.doc = doc;
        const root = c.xmlDocGetRootElement(doc) orelse XmlParseError.raiseText("Document has no root element");
        d.result = d.element(root);
    }

    fn raiseLastError(ctxt: *ParserCtxt) noreturn {
        if (c.xmlCtxtGetLastError(ctxt)) |err| if (err.message) |message|
            XmlParseError.raise(newStr(std.mem.trimEnd(u8, std.mem.span(message), &std.ascii.whitespace)), .position(err.line), .position(err.int2));
        XmlParseError.raiseText("XML parse error");
    }

    // The Node of element node. Its tail, the text up to the next element, is
    // left None: that is among the children of the parent, which sets it.
    fn element(d: *Decoder, node: *const XmlNode) *Node {
        const nsdefs = c.B_listD_new(0);
        var next_ns = node.nsDef;
        while (next_ns) |ns| : (next_ns = ns.next) {
            const prefix = if (ns.prefix) |p| newStr(span(p)) else null;
            append(nsdefs, common.Tuple.pair(prefix, newStr(if (ns.href) |h| span(h) else "")));
        }

        const prefix = if (node.ns) |ns| if (ns.prefix) |p| newStr(span(p)) else null else null;

        const attributes = c.B_listD_new(0);
        var next_attr = node.properties;
        while (next_attr) |attr| : (next_attr = attr.next) {
            const name = attr.fullName();
            // The attribute exists, so only a failed malloc gives null
            const value = c.xmlGetProp(node, attr.name) orelse common.raiseNoMemory();
            d.value = value;
            const value_str = newStr(span(value));
            c.xmlFree(value);
            d.value = null;
            append(attributes, common.Tuple.pair(name, value_str));
        }

        const children = c.B_listD_new(0);
        // The text before the first child element is that of the node, and the
        // text after a child element is its tail
        const text = Text.collect(node.children);
        var next = text.end;
        while (next) |child| {
            const n = d.element(child);
            const tail = Text.collect(child.next);
            wbar.store(&n.tail, tail.str);
            append(children, n);
            next = tail.end;
        }
        return c.stdQ_xmlQ_NodeG_new(newStr(span(node.name)), nsdefs, prefix, attributes, children, text.str, null);
    }
};

// The text from a node up to the next element among its siblings
const Text = struct {
    // None if there is none
    str: ?*Str,
    // The element, or null if there are no more
    end: ?*const XmlNode,

    // Joins the text and CDATA nodes from first. Comments are skipped, and
    // the text on both sides of one is joined, whitespace included.
    fn collect(first: ?*const XmlNode) Text {
        var nbytes: usize = 0;
        var nchars: usize = 0;
        var next = first;
        while (next) |node| : (next = node.next) switch (node.type) {
            .element => break,
            .text, .cdata => {
                // libxml2 keeps content as UTF-8, whose chars are the bytes
                // that are not continuation bytes
                const content = contentOf(node);
                nbytes += content.len;
                for (content) |b| nchars += @intFromBool(b & 0xC0 != 0x80);
            },
            .comment => {},
            else => XmlParseError.raise(common.c.@"$FORMAT"("Unsupported XML node type %d", @as(c_int, @intCast(@intFromEnum(node.type)))), .{}, .{}),
        };
        const end = next;
        if (nbytes == 0) return .{ .str = null, .end = end };

        const res = c.actStrUnfilled(@intCast(nchars), @intCast(nbytes));
        var out: Out = .{ .p = @constCast(res.bytes.?) };
        next = first;
        while (next != end) : (next = next.?.next)
            if (next.?.type != .comment) out.bytes(contentOf(next.?));
        return .{ .str = res, .end = end };
    }

    fn contentOf(node: *const XmlNode) []const u8 {
        return if (node.content) |s| span(s) else "";
    }
};

pub fn decode(data: *Str) callconv(.c) *Node {
    var d: Decoder = .{ .data = data };
    d.run();
    return d.result.?;
}

// encode //////////////////////////////////////////////////////////////////////

// Measures the text that Node.write writes
const Size = struct {
    nbytes: usize = 0,
    nchars: usize = 0,

    fn bytes(s: *Size, ascii: []const u8) void {
        s.nbytes += ascii.len;
        s.nchars += ascii.len;
    }

    fn spaces(s: *Size, n: usize) void {
        s.nbytes += n;
        s.nchars += n;
    }

    fn str(s: *Size, x: *Str) void {
        s.nbytes += @intCast(x.nbytes);
        s.nchars += @intCast(x.nchars);
    }

    // Out of line, as is Out.escaped, so that the cursor over the chunks is
    // not in the frame of write, which calls itself
    noinline fn escaped(s: *Size, x: *Str, comptime quotes: bool) void {
        s.str(x);
        var it: common.Chunks = undefined;
        c.actStrChunks(&it, x);
        while (nextChunk(&it)) |chunk| for (chunk) |b| {
            const extra = if (escape(b, quotes)) |e| e.len - 1 else 0;
            s.nbytes += extra;
            s.nchars += extra;
        };
    }
};

// Writes text at p
const Out = struct {
    p: [*]u8,

    fn bytes(out: *Out, s: []const u8) void {
        @memcpy(out.p, s);
        out.p += s.len;
    }

    fn spaces(out: *Out, n: usize) void {
        @memset(out.p[0..n], ' ');
        out.p += n;
    }

    fn str(out: *Out, x: *Str) void {
        c.actStrCopyTo(out.p, x);
        out.p += @intCast(x.nbytes);
    }

    noinline fn escaped(out: *Out, x: *Str, comptime quotes: bool) void {
        var it: common.Chunks = undefined;
        c.actStrChunks(&it, x);
        var p = out.p;
        while (nextChunk(&it)) |chunk| for (chunk) |b| {
            if (escape(b, quotes)) |e| {
                @memcpy(p, e);
                p += e.len;
            } else {
                p[0] = b;
                p += 1;
            }
        };
        out.p = p;
    }
};

fn nextChunk(it: *common.Chunks) ?[]const u8 {
    var p: [*]const u8 = undefined;
    var n: i64 = undefined;
    return if (common.c.actChunkNext(it, &p, &n)) p[0..@intCast(n)] else null;
}

// What stands for byte b, or null if it stands for itself. The bytes of a
// char that is not ASCII are all 0x80 or more, so none is taken for one.
inline fn escape(b: u8, comptime quotes: bool) ?[]const u8 {
    return switch (b) {
        '&' => "&amp;",
        '<' => "&lt;",
        '"' => if (quotes) "&quot;" else null,
        else => null,
    };
}

// struct stdQ_xmlQ_Node in the generated xml.h
pub const Node = extern struct {
    class: *Class,
    tag: *Str,
    // Of (?str, str)
    nsdefs: *List,
    prefix: ?*Str,
    // Of (str, str)
    attributes: *List,
    // Of Node
    children: *List,
    text: ?*Str,
    tail: ?*Str,

    pub const c_name = "struct stdQ_xmlQ_Node";

    pub fn encode(self: *Node, pretty: bool) callconv(.c) *Str {
        var size: Size = .{};
        self.write(&size, pretty, 0);
        const res = c.actStrUnfilled(@intCast(size.nchars), @intCast(size.nbytes));
        var out: Out = .{ .p = @constCast(res.bytes.?) };
        self.write(&out, pretty, 0);
        return res;
    }

    // Writes the node, its children and its tail to out, a Size or an Out.
    // depth is the number of its ancestors.
    fn write(self: *const Node, out: anytype, pretty: bool, depth: usize) void {
        const indent = if (pretty) 2 * depth else 0;
        const children = itemsOf(*Node, self.children);

        out.spaces(indent);
        out.bytes("<");
        self.writeName(out);
        for (itemsOf(*Tuple, self.nsdefs)) |nsdef| {
            out.bytes(" xmlns");
            if (nsdef.components()[0]) |prefix| {
                out.bytes(":");
                out.str(@ptrCast(@alignCast(prefix)));
            }
            writeValue(out, nsdef.components()[1]);
        }
        for (itemsOf(*Tuple, self.attributes)) |attribute| {
            out.bytes(" ");
            out.str(@ptrCast(@alignCast(attribute.components()[0].?)));
            writeValue(out, attribute.components()[1]);
        }

        if (self.text == null and children.len == 0) {
            out.bytes("/>");
        } else {
            out.bytes(">");
            if (self.text) |text| out.escaped(text, false);
            for (children) |child| {
                if (pretty) out.bytes("\n");
                child.write(out, pretty, depth + 1);
            }
            if (pretty and children.len > 0) {
                out.bytes("\n");
                out.spaces(indent);
            }
            out.bytes("</");
            self.writeName(out);
            out.bytes(">");
        }
        if (self.tail) |tail| out.escaped(tail, false);
    }

    fn writeName(self: *const Node, out: anytype) void {
        if (self.prefix) |prefix| {
            out.str(prefix);
            out.bytes(":");
        }
        out.str(self.tag);
    }

    // The value of an attribute, a str
    fn writeValue(out: anytype, value: Word) void {
        out.bytes("=\"");
        out.escaped(@ptrCast(@alignCast(value.?)), true);
        out.bytes("\"");
    }

    fn itemsOf(comptime T: type, list: *const List) []const T {
        if (list.length == 0) return &.{};
        return @as([*]const T, @ptrCast(list.data.?))[0..@intCast(list.length)];
    }
};

// libxml2 is built without thread support, so its one-time initialisation is
// not locked. The initialisation of the module runs before any worker thread
// parses.
fn extInit() callconv(.c) void {
    c.xmlInitParser();
}

pub const c_exports = .{
    .{ "stdQ_xmlQ___ext_init__", &extInit },
    .{ "stdQ_xmlQ_decode", &decode },
    .{ "stdQ_xmlQ_NodeD_encode", &Node.encode },
};
