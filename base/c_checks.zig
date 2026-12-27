// The C that checks what the Zig code of base shares with C, written at
// compile time for the target that this file is compiled for. base/build.zig
// compiles this file to an object, copies the text out of it with
// c_checks_copy.zig and compiles the text with the C headers of base. Any
// difference then stops the build:
//
// - a mirror, an extern struct or opaque with c_name or c_start, gets the
//   offset and the size of each field, and its size, from @offsetOf and
//   @sizeOf, in _Static_asserts against offsetof and sizeof of the C struct,
//   and for each field of a pointer or a scalar type whether it is a
//   pointer, as ACTON_GC_IS_POINTER in rts/common.h tells for the C member:
//   Zig takes the descriptors and kinds of the collector from the mirrors
// - an imported or exported function gets a C prototype, which conflicts
//   with the declaration in a header if the types differ
// - an imported or exported variable gets its size checked
// - a constant in c_values gets its value checked
//
// The tags, which docs/acton-dev-guide/src/runtime/zig.md describes:
//
// - c_name: the C struct that a mirror is, or a tuple of several that it is
//   the whole of. A pointer to the mirror is a pointer to the first.
// - c_start: the C struct that a mirror is the start of
// - c_fields: the C names of fields whose Zig names differ. The field
//   class is $class. An empty name stands for no C member: the fields of
//   the field, a struct, are members of the C struct itself, as the fields
//   of $SuperG_class are in every class struct. Another struct field is a C
//   struct member, whose fields are checked as member.field. A list of
//   names for an array field names one C member for each element, as
//   ref0 to ref7 for the elements of refs.
// - c: a namespace of the extern functions and variables of a file, which
//   C defines, by their C names
// - c_exports: the list of what a file exports (common.exportAll)
// - c_values: a list of C constants by name, with their values in Zig
// - c_type: the C type that an extern struct is when Zig does not mirror
//   its members: a type that is no C struct, such as double _Complex, or a
//   struct whose members Zig does not name, such as a witness struct whose
//   members the compiler numbers. Only its size and alignment are checked.
//
// A function that does not return keeps the return type of its C
// declaration, as $RAISE has B_value, and only its parameters are checked.
// A variadic function ends its C parameters with "...".
//
// A function's types must be the C types of its declaration. A pointer is a
// pointer to a mirror, void * for anyopaque ($WORD), char * for a [*:0]u8,
// or a pointer to a C type below; const and volatile carry over.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("builtin/common.zig");

// The root of the compilation: common.exportAll exports nothing when it has
// this declaration, so the object holds the text and no code
pub const acton_c_checks = true;

// The files that the check covers, with their names for the messages
const files = .{
    .{ "builtin/common.zig", @import("builtin/common.zig") },
    .{ "builtin/array.zig", @import("builtin/array.zig") },
    .{ "builtin/bigint.zig", @import("builtin/bigint.zig") },
    .{ "builtin/bitarray.zig", @import("builtin/bitarray.zig") },
    .{ "builtin/bitset.zig", @import("builtin/bitset.zig") },
    .{ "builtin/env.zig", @import("builtin/env.zig") },
    .{ "builtin/env_rts.zig", @import("builtin/env_rts.zig") },
    .{ "builtin/bool.zig", @import("builtin/bool.zig") },
    .{ "builtin/builtin_functions.zig", @import("builtin/builtin_functions.zig") },
    .{ "builtin/cell.zig", @import("builtin/cell.zig") },
    .{ "builtin/class_hierarchy.zig", @import("builtin/class_hierarchy.zig") },
    .{ "builtin/complex.zig", @import("builtin/complex.zig") },
    .{ "builtin/cptr.zig", @import("builtin/cptr.zig") },
    .{ "builtin/exceptions.zig", @import("builtin/exceptions.zig") },
    .{ "builtin/float.zig", @import("builtin/float.zig") },
    .{ "builtin/function.zig", @import("builtin/function.zig") },
    .{ "builtin/hasher.zig", @import("builtin/hasher.zig") },
    .{ "builtin/int.zig", @import("builtin/int.zig") },
    .{ "builtin/iterator.zig", @import("builtin/iterator.zig") },
    .{ "builtin/none.zig", @import("builtin/none.zig") },
    .{ "builtin/range.zig", @import("builtin/range.zig") },
    .{ "builtin/registration.zig", @import("builtin/registration.zig") },
    .{ "builtin/serialize.zig", @import("builtin/serialize.zig") },
    .{ "builtin/slice.zig", @import("builtin/slice.zig") },
    .{ "builtin/staticWitnesses.zig", @import("builtin/staticWitnesses.zig") },
    .{ "builtin/tuple.zig", @import("builtin/tuple.zig") },
    .{ "rts/gc.zig", @import("rts/gc.zig") },
    .{ "rts/wbar.zig", @import("rts/wbar.zig") },
    .{ "acton.zig", @import("acton.zig") },
};

// c_checks_copy.zig copies what lies between the markers
export const acton_c_checks_text = ("@@ACTON-C-CHECKS-BEGIN@@\n" ++ text() ++ "@@ACTON-C-CHECKS-END@@").*;

fn text() []const u8 {
    @setEvalBranchQuota(10_000_000);
    comptime var out: []const []const u8 = &.{
        "// The checks of base/c_checks.zig for " ++ @tagName(builtin.cpu.arch) ++ "-" ++
            @tagName(builtin.os.tag) ++ "-" ++ @tagName(builtin.abi) ++ ".\n" ++
            "#ifdef __linux__\n#define _GNU_SOURCE 1\n#endif\n" ++
            "#include \"builtin/builtin.h\"\n#include \"rts/rts.h\"\n" ++
            "#include \"rts/io.h\"\n#include \"rts/log.h\"\n#include \"rts/perf.h\"\n" ++
            "#include \"builtin/env.h\"\n#include <acton_gc_config.h>\n" ++
            "#ifndef _WIN32\n#include <dirent.h>\n#include <sys/ioctl.h>\n#include <termios.h>\n#endif\n\n",
    };
    comptime var mirrors: []const type = &.{};
    for (files) |f| {
        const name = f[0];
        const file = f[1];
        if (@hasDecl(file, "c_values")) {
            for (file.c_values) |v| out = out ++ .{check(v[0] ++ " == " ++ number(v[1]), name ++ ": " ++ v[0])};
        }
        if (@hasDecl(file, "c")) {
            for (@typeInfo(file.c).@"struct".decl_names) |n| {
                const T = @typeInfo(@TypeOf(&@field(file.c, n))).pointer.child;
                out = out ++ .{symbol(name, n, T, .import)};
                mirrors = addTypes(mirrors, T);
            }
        }
        if (@hasDecl(file, "c_exports")) {
            for (common.exports(file.c_exports)) |e| {
                const T = @TypeOf(e.holder.ptr.*);
                out = out ++ .{symbol(name, e.name, T, .export_)};
                mirrors = addTypes(mirrors, T);
            }
        }
        for (@typeInfo(file).@"struct".decl_names) |n| {
            if (@TypeOf(@field(file, n)) == type) mirrors = addTypes(mirrors, @field(file, n));
        }
    }
    for (mirrors) |T| {
        for (names(T)) |cname| out = out ++ .{ "\n", layout(T, cname, @hasDecl(T, "c_start")) };
        if (@hasDecl(T, "c_type")) out = out ++ .{ "\n", size(T, T.c_type) };
    }
    return join(out);
}

// The pieces in one string, copied once
fn join(comptime pieces: []const []const u8) []const u8 {
    comptime var n = 0;
    for (pieces) |p| n += p.len;
    comptime var buf: [n]u8 = undefined;
    comptime var i = 0;
    for (pieces) |p| {
        @memcpy(buf[i..][0..p.len], p);
        i += p.len;
    }
    const final = buf;
    return &final;
}

fn check(comptime cond: []const u8, comptime message: []const u8) []const u8 {
    comptime var m = message[0..message.len].*;
    for (&m) |*ch| if (ch.* == '"' or ch.* == '\\') {
        ch.* = '\'';
    };
    return "_Static_assert(" ++ cond ++ ", \"" ++ &m ++ "\");\n";
}

fn number(comptime n: anytype) []const u8 {
    return std.fmt.comptimePrint("{d}", .{n});
}

// Imports and exports //////////////////////////////////////////////////////

const Side = enum { import, export_ };

// A prototype of a function, or the size check of a variable: C must hold
// what Zig reads of an import, and Zig what C reads of an export
fn symbol(comptime file: []const u8, comptime name: []const u8, comptime T: type, comptime side: Side) []const u8 {
    const where = file ++ ": " ++ name;
    switch (@typeInfo(T)) {
        .@"fn" => |f| {
            if (!f.attrs.@"callconv".eql(.c) or f.is_generic)
                @compileError(where ++ " is not a C function");
            comptime var params: []const u8 = "";
            comptime var zeros: []const u8 = "";
            for (f.param_types, 0..) |P, i| {
                const sep = if (i > 0) ", " else "";
                params = params ++ sep ++ cType(P.?, where);
                zeros = zeros ++ sep ++ "(" ++ cType(P.?, where) ++ ")0";
            }
            if (f.attrs.varargs) params = params ++ ", ...";
            if (f.param_types.len == 0) params = "void";
            // A function that does not return has the return type of its C
            // declaration, as $RAISE has B_value
            const ret = if (f.return_type.? == noreturn)
                "__typeof__(" ++ name ++ "(" ++ zeros ++ "))"
            else
                cType(f.return_type.?, where);
            // The comment shows in the message of a conflict
            return ret ++ " " ++ name ++ "(" ++ params ++ "); // " ++ file ++ "\n";
        },
        else => {
            if (!hasSize(T)) return check("sizeof(&" ++ name ++ ") == sizeof(void *)", where);
            const op = if (side == .import) " >= " else " <= ";
            return check("sizeof(" ++ name ++ ")" ++ op ++ number(@sizeOf(T)), where);
        },
    }
}

fn hasSize(comptime T: type) bool {
    return switch (@typeInfo(T)) {
        .@"opaque" => false,
        .array => |a| hasSize(a.child),
        else => true,
    };
}

// The C type of T, as it stands in a prototype
fn cType(comptime T: type, comptime where: []const u8) []const u8 {
    return switch (T) {
        void, noreturn, anyopaque => "void",
        bool => "bool",
        f32 => "float",
        f64 => "double",
        c_char => "char",
        c_short => "short",
        c_ushort => "unsigned short",
        c_int => "int",
        c_uint => "unsigned int",
        c_long => "long",
        c_ulong => "unsigned long",
        c_longlong => "long long",
        c_ulonglong => "unsigned long long",
        usize => "size_t",
        isize => "ptrdiff_t",
        else => switch (@typeInfo(T)) {
            .int => |i| switch (i.bits) {
                8, 16, 32, 64 => (if (i.signedness == .unsigned) "u" else "") ++ "int" ++ number(i.bits) ++ "_t",
                else => @compileError(where ++ ": no C type for " ++ @typeName(T)),
            },
            .@"enum" => |e| cType(e.tag_type, where),
            .optional => |o| switch (@typeInfo(o.child)) {
                .pointer => cType(o.child, where),
                else => @compileError(where ++ ": no C type for " ++ @typeName(T)),
            },
            .pointer => |p| blk: {
                if (p.size == .slice) @compileError(where ++ ": a slice has no C type");
                const quals = (if (p.attrs.@"const") " const" else "") ++ (if (p.attrs.@"volatile") " volatile" else "");
                // A Zig function is const, a C function has no qualifier
                if (@typeInfo(p.child) == .@"fn") {
                    const f = @typeInfo(p.child).@"fn";
                    comptime var params: []const u8 = "";
                    for (f.param_types, 0..) |P, i|
                        params = params ++ (if (i > 0) ", " else "") ++ cType(P.?, where);
                    if (f.param_types.len == 0) params = "void";
                    break :blk cType(f.return_type.?, where) ++ " (*)(" ++ params ++ ")";
                }
                const string = p.child == u8 and p.sentinel() != null and p.sentinel().? == 0;
                const child = if (string) "char" else cType(p.child, where);
                break :blk child ++ quals ++ " *";
            },
            .@"struct", .@"opaque" => if (@hasDecl(T, "c_type"))
                T.c_type
            else if (names(T).len > 0)
                names(T)[0]
            else
                @compileError(where ++ ": " ++ @typeName(T) ++ " has no c_name"),
            else => @compileError(where ++ ": no C type for " ++ @typeName(T)),
        },
    };
}

// Mirrors /////////////////////////////////////////////////////////////////

// The C names of a mirror, none for another type
fn names(comptime T: type) []const []const u8 {
    switch (@typeInfo(T)) {
        .@"struct", .@"opaque" => {},
        else => return &.{},
    }
    const tag = if (@hasDecl(T, "c_start")) T.c_start else if (@hasDecl(T, "c_name")) T.c_name else return &.{};
    if (@typeInfo(@TypeOf(tag)) != .@"struct") return &.{tag};
    comptime var list: []const []const u8 = &.{};
    for (tag) |n| list = list ++ .{@as([]const u8, n)};
    return list;
}

// list with the mirrors in T, the type of a symbol or a field, added
fn addTypes(comptime list: []const type, comptime T: type) []const type {
    for (list) |x| if (x == T) return list;
    return switch (@typeInfo(T)) {
        .pointer => |p| addTypes(list, p.child),
        .optional => |o| addTypes(list, o.child),
        .array => |a| addTypes(list, a.child),
        .@"fn" => |f| blk: {
            comptime var l = list;
            for (f.param_types) |P| if (P) |p| {
                l = addTypes(l, p);
            };
            if (f.return_type) |R| l = addTypes(l, R);
            break :blk l;
        },
        .@"struct" => |s| blk: {
            if (s.layout != .@"extern") break :blk list;
            comptime var l: []const type = if (names(T).len > 0 or @hasDecl(T, "c_type")) list ++ .{T} else list;
            for (s.field_types) |F| l = addTypes(l, F);
            break :blk l;
        },
        .@"opaque" => if (names(T).len > 0) list ++ .{T} else list,
        else => list,
    };
}

// The C name of field n of T
fn fieldName(comptime T: type, comptime n: []const u8) []const u8 {
    if (@hasDecl(T, "c_fields") and @hasField(@TypeOf(T.c_fields), n)) return @field(T.c_fields, n);
    if (std.mem.eql(u8, n, "class")) return "$class";
    return n;
}

// The checks of the layout of T against C struct cname, of which T is the
// start if start
fn layout(comptime T: type, comptime cname: []const u8, comptime start: bool) []const u8 {
    if (@typeInfo(T) == .@"opaque") return "";
    const where = @typeName(T) ++ " as " ++ cname;
    const op = if (start) " >= " else " == ";
    return fields(T, cname, "", 0, where) ++
        check("sizeof(" ++ cname ++ ")" ++ op ++ number(@sizeOf(T)), where);
}

// The checks of the size and alignment of T against C type ctype
fn size(comptime T: type, comptime ctype: []const u8) []const u8 {
    const where = @typeName(T) ++ " as " ++ ctype;
    return check("sizeof(" ++ ctype ++ ") == " ++ number(@sizeOf(T)), where) ++
        check("_Alignof(" ++ ctype ++ ") == " ++ number(@alignOf(T)), where);
}

fn fields(comptime T: type, comptime cname: []const u8, comptime path: []const u8, comptime base: usize, comptime where: []const u8) []const u8 {
    const s = @typeInfo(T).@"struct";
    if (s.layout != .@"extern") @compileError(where ++ ": " ++ @typeName(T) ++ " is not an extern struct");
    comptime var out: []const u8 = "";
    for (s.field_names, s.field_types) |n, F| {
        const offset = base + @offsetOf(T, n);
        if (elementNames(T, n)) |list| {
            const a = @typeInfo(F).array;
            if (a.len != list.len) @compileError(where ++ ": field " ++ n ++ " has " ++ number(a.len) ++ " elements and " ++ number(list.len) ++ " C names");
            for (list, 0..) |m, i| out = out ++ member(cname, path ++ m, a.child, offset + i * @sizeOf(a.child), where);
            continue;
        }
        const c = fieldName(T, n);
        const nested = @typeInfo(F) == .@"struct" and !@hasDecl(F, "c_type");
        if (c.len == 0) {
            if (!nested) @compileError(where ++ ": field " ++ n ++ " has an empty C name but is no struct");
            out = out ++ fields(F, cname, path, offset, where);
            continue;
        }
        out = out ++ member(cname, path ++ c, F, offset, where);
        if (nested) out = out ++ fields(F, cname, path ++ c ++ ".", offset, where);
    }
    return out;
}

// The checks of C member m of cname, which the Zig field of type F at offset
// stands for
fn member(comptime cname: []const u8, comptime m: []const u8, comptime F: type, comptime offset: usize, comptime where: []const u8) []const u8 {
    comptime var out = check("offsetof(" ++ cname ++ ", " ++ m ++ ") == " ++ number(offset), where ++ ": " ++ m);
    if (@sizeOf(F) > 0)
        out = out ++ check("sizeof(((" ++ cname ++ " *)0)->" ++ m ++ ") == " ++ number(@sizeOf(F)), where ++ ": " ++ m);
    if (isPointer(F)) |p|
        out = out ++ check("ACTON_GC_IS_POINTER(" ++ cname ++ ", " ++ m ++ ") == " ++ (if (p) "1" else "0"), where ++ ": " ++ m ++ (if (p) " is a pointer" else " is no pointer"));
    return out;
}

// The C names of the elements of field n of T, an array, if its entry in
// c_fields is a list
fn elementNames(comptime T: type, comptime n: []const u8) ?[]const []const u8 {
    if (!@hasDecl(T, "c_fields") or !@hasField(@TypeOf(T.c_fields), n)) return null;
    const list = @field(T.c_fields, n);
    if (@typeInfo(@TypeOf(list)) != .array) return null;
    return &list;
}

// Whether a field of type F is a pointer, which the collector scans, or null
// for a type that is neither a pointer nor a scalar
fn isPointer(comptime F: type) ?bool {
    return switch (@typeInfo(F)) {
        .pointer => |p| p.size != .slice,
        .optional => |o| if (@typeInfo(o.child) == .pointer) true else null,
        .int, .float, .bool, .@"enum" => false,
        else => null,
    };
}
