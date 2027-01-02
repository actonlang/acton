// Build each generated Zig module as its own compilation: an edit compiles one
// module again.
const std = @import("std");

// The Zig that the modules have of their own, <module>.ext.zig, with their
// NotImplemented bodies: its path by the path of the module's generated files
// without the extension
pub const Exts = std.StringHashMapUnmanaged([]const u8);

// The generated files of a system library: the Zig of its modules, and their C
// files, which include a C extension (.native.c) or hold the content of the
// files that a module embeds (.embed.c)
pub const Sources = struct {
    zig: []const []const u8,
    c: []const []const u8,
};

// The generated files of the system library that b builds, under out/types.
// Each module has a declaration file, <module>.h.zig, next to its Zig.
pub fn findSources(b: *std.Build) Sources {
    var zig: std.ArrayList([]const u8) = .empty;
    var c: std.ArrayList([]const u8) = .empty;
    const io = b.graph.io;
    b.dependOnDirectoryContents(b.path("out/types"));
    var dir = b.root.openDir(io, "out/types", .{ .iterate = true }) catch |err| {
        std.log.err("Error opening out/types: {}", .{err});
        std.process.exit(1);
    };
    defer dir.close(io);
    var walker = dir.walk(b.allocator) catch @panic("OOM");
    defer walker.deinit(io);
    while (walker.next(io) catch |err| {
        std.log.err("Error walking out/types: {}", .{err});
        std.process.exit(1);
    }) |entry| {
        const path = b.pathJoin(&.{ "out/types", entry.path });
        if (entry.kind == .directory) b.dependOnDirectoryContents(b.path(path));
        if (entry.kind != .file) continue;
        if (std.mem.endsWith(u8, path, ".h.zig")) {
            zig.append(b.allocator, b.fmt("{s}.zig", .{stem(path, ".h.zig")})) catch @panic("OOM");
        } else if (std.mem.endsWith(u8, path, ".native.c") or std.mem.endsWith(u8, path, ".embed.c")) {
            c.append(b.allocator, path) catch @panic("OOM");
        }
    }
    return .{
        .zig = zig.toOwnedSlice(b.allocator) catch @panic("OOM"),
        .c = c.toOwnedSlice(b.allocator) catch @panic("OOM"),
    };
}

// path without its suffix, such as .zig
pub fn stem(path: []const u8, suffix: []const u8) []const u8 {
    std.debug.assert(std.mem.endsWith(u8, path, suffix));
    return path[0 .. path.len - suffix.len];
}

// The declaration file of a module, and its own Zig
const Declaration = struct {
    file: std.Build.LazyPath,
    ext: ?*std.Build.Module,
};
const Declarations = std.StringArrayHashMapUnmanaged(Declaration);

// The declaration modules of dependency's acton_decls, for library
fn putLibrary(paths: *Declarations, b: *std.Build, library: *std.Build.Step.Compile, dependency: *std.Build.Step.Compile) void {
    if (dependency == library or dependency.kind != .lib) return;
    const decls = dependency.step.owner.modules.get("acton_decls") orelse return;
    var it = decls.import_table.iterator();
    while (it.next()) |entry| {
        if (!std.mem.endsWith(u8, entry.key_ptr.*, ".h")) continue;
        const module = entry.value_ptr.*;
        put(paths, b, entry.key_ptr.*[0 .. entry.key_ptr.len - ".h".len], .{
            .file = module.root_source_file.?,
            .ext = module.import_table.get("ext"),
        });
    }
}

// The declarations that generated Zig files import as acton_decls: one
// module for the declaration file (<module>.h.zig, the Zig counterpart of the
// module's C header) of each module in sources, the Zig files of modules, and
// for those of the packages whose libraries library links, which their
// acton_decls list. acton_decls names each by its Acton module and imports it
// as <module>.h, a name that no import of Zig's own takes. The package makes all the modules itself: a package that
// two others link has a build of its own in each, so a module of another
// package's build would share its file with one of this package's. Each
// Acton module has one declaration file in a build, as its C symbols carry
// its name. Declaration files import acton_zig (generated.zig) and
// acton_decls, and that of a module with Zig of its own (exts) imports it as
// ext, built in ext_optimize. rt, a part of acton_zig, hands out objects of the
// builtin types by their declarations, so acton_decls comes with an acton_zig
// of its own that imports it. Call it once everything is linked: Zig caches the
// dependency graph.
pub fn addDeclarations(b: *std.Build, library: *std.Build.Step.Compile, project_path: std.Build.LazyPath, sources: []const []const u8, exts: Exts, acton_zig: *std.Build.Module, target: std.Build.ResolvedTarget, optimize: std.builtin.Optimize, ext_optimize: std.builtin.Optimize) *std.Build.Module {
    var paths: Declarations = .empty;
    for (sources) |source| {
        const path = stem(source, ".zig");
        put(&paths, b, moduleName(b, path), .{
            .file = project_path.path(b, b.fmt("{s}.h.zig", .{path})),
            .ext = if (exts.get(path)) |ext| b.createModule(.{
                .root_source_file = project_path.path(b, ext),
                .optimize = ext_optimize,
            }) else null,
        });
    }
    // The libraries that library links, and those whose headers it takes
    // without linking them, as it takes base's when programs load base from
    // a shared library
    for (library.getCompileDependencies(true)) |dependency| {
        putLibrary(&paths, b, library, dependency);
        for (dependency.root_module.include_dirs.items) |dir| {
            if (dir == .other_step) putLibrary(&paths, b, library, dir.other_step);
        }
    }
    const Order = struct {
        keys: []const []const u8,
        pub fn lessThan(order: @This(), a: usize, c: usize) bool {
            return std.mem.order(u8, order.keys[a], order.keys[c]) == .lt;
        }
    };
    paths.sort(Order{ .keys = paths.keys() });
    var root: std.ArrayList(u8) = .empty;
    for (paths.keys()) |name| {
        root.print(b.allocator, "pub const @\"{s}\" = @import(\"{s}.h\");\n", .{ name, name }) catch @panic("OOM");
    }
    const hub = b.addModule("acton_decls", .{
        .root_source_file = b.addWriteFiles().add("acton_decls.zig", root.items),
        .target = target,
        .optimize = optimize,
    });
    const zig = withDeclarations(b, acton_zig, hub);
    hub.addImport("acton_zig", zig);
    var it = paths.iterator();
    while (it.next()) |entry| {
        const module = b.createModule(.{
            .root_source_file = entry.value_ptr.file,
            .target = target,
            .optimize = optimize,
        });
        module.addImport("acton_zig", zig);
        module.addImport("acton_decls", hub);
        if (entry.value_ptr.ext) |own| {
            const ext = b.createModule(.{
                .root_source_file = own.root_source_file,
                .target = target,
                .optimize = own.optimize,
            });
            ext.addImport("acton_zig", zig);
            module.addImport("ext", ext);
        }
        hub.addImport(b.fmt("{s}.h", .{entry.key_ptr.*}), module);
    }
    return hub;
}

// acton_zig with decls as its acton_decls
fn withDeclarations(b: *std.Build, acton_zig: *std.Build.Module, decls: *std.Build.Module) *std.Build.Module {
    // The helpers have no debug info: in a Debug build, each parameter of an
    // inlined one would be a variable at every call.
    const zig = b.createModule(.{
        .root_source_file = acton_zig.root_source_file,
        .strip = true,
    });
    var it = acton_zig.import_table.iterator();
    while (it.next()) |entry| zig.addImport(entry.key_ptr.*, entry.value_ptr.*);
    zig.addImport("acton_decls", decls);
    return zig;
}

// The Acton module of path, a path under out/types without its extension:
// its names joined with dots
fn moduleName(b: *std.Build, path: []const u8) []const u8 {
    const name = b.allocator.dupe(u8, path) catch @panic("OOM");
    for (name) |*c| {
        if (c.* == '/' or c.* == '\\') c.* = '.';
    }
    return if (std.mem.startsWith(u8, name, "out.types.")) name["out.types.".len..] else name;
}

// The first declaration file of a module counts: see addDeclarations
fn put(paths: *Declarations, b: *std.Build, name: []const u8, declaration: Declaration) void {
    const entry = paths.getOrPut(b.allocator, name) catch @panic("OOM");
    if (!entry.found_existing) entry.value_ptr.* = declaration;
}

// Add one object per module to library. A module imports base's Zig
// (acton_zig, generated.zig, as decls has it), the declarations (acton_decls) and Zig of its
// own (ext): see addDeclarations. A module that has some is built in the mode
// of that Zig, which it holds.
pub fn addSources(b: *std.Build, library: *std.Build.Step.Compile, sources: []const []const u8, project_path: std.Build.LazyPath, decls: *std.Build.Module, target: std.Build.ResolvedTarget, optimize: std.builtin.Optimize) void {
    for (sources) |source| {
        const name = moduleName(b, stem(source, ".zig"));
        const declaration = decls.import_table.get(b.fmt("{s}.h", .{name}));
        const ext = if (declaration) |d| d.import_table.get("ext") else null;
        const mode = if (ext) |own| own.optimize.? else optimize;
        // The library's C sources are position independent code when it
        // goes into a program that loads base from a shared library, and so
        // are its Zig modules
        const module = b.createModule(.{
            .root_source_file = project_path.path(b, source),
            .target = target,
            .optimize = mode,
            .link_libc = true,
            .pic = library.root_module.pic,
        });
        // __builtin__ declares the builtin types itself
        const acton_zig = if (std.mem.eql(u8, name, "__builtin__")) own: {
            const self = b.createModule(.{ .root_source_file = b.addWriteFiles().add("builtin_decls.zig", "pub const @\"__builtin__\" = @import(\"acton_module\");\n") });
            self.addImport("acton_module", module);
            break :own withDeclarations(b, decls.import_table.get("acton_zig").?, self);
        } else decls.import_table.get("acton_zig").?;
        module.addImport("acton_zig", acton_zig);
        module.addImport("acton_decls", decls);
        if (ext) |own| module.addImport("ext", own);
        // The Zig of a module imports the others by the names that they have
        // in Acton, but for those that are Zig's own (Acton.CodeGenZig)
        var others = decls.import_table.iterator();
        while (others.next()) |entry| {
            if (!std.mem.endsWith(u8, entry.key_ptr.*, ".h")) continue;
            const other = entry.key_ptr.*[0 .. entry.key_ptr.len - ".h".len];
            for ([_][]const u8{ "std", "root", "builtin" }) |own| {
                if (std.mem.eql(u8, other, own)) break;
            } else module.addImport(other, entry.value_ptr.*);
        }
        // The panic handler of base ends the program: one of the module's own
        // would bring Zig's I/O into every object
        const root = b.createModule(.{
            .root_source_file = b.addWriteFiles().add("root.zig",
                \\comptime {
                \\    _ = @import("acton_module");
                \\}
                \\pub const panic = @import("std").debug.FullPanic(report);
                \\fn report(message: []const u8, _: ?usize) noreturn {
                \\    @import("acton_zig").rt.panic(message);
                \\}
                \\
            ),
            .target = target,
            .optimize = mode,
            .link_libc = true,
            .pic = library.root_module.pic,
        });
        root.addImport("acton_module", module);
        root.addImport("acton_zig", acton_zig);
        const object = b.addObject(.{
            .name = name,
            .root_module = root,
            // Zig's own backends compile much faster than LLVM. LLVM
            // optimizes the release builds, which also take part in LTO.
            .use_llvm = mode != .debug or !ownBackend(target),
        });
        object.lto = library.lto;
        library.root_module.addObject(object);
    }
}

// Zig's own backends that compile the generated Zig code correctly. The
// aarch64 backend passes and returns a C struct of an integer and a float in
// the wrong registers (an optional float field) and has no atomics.
fn ownBackend(target: std.Build.ResolvedTarget) bool {
    return target.result.cpu.arch == .x86_64;
}
