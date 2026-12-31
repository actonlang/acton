// Acton Standard Library Builder
// Builds the generated C and Zig code for the std project.

const std = @import("std");
const ArrayList = std.ArrayList;
const codegen = @import("base").codegen;

pub const FilePath = struct {
    filename: []const u8,
    full_path: []const u8,
    dir: []const u8,
    file_path: []const u8,
};

fn joinPath(allocator: std.mem.Allocator, base: []const u8, relative: []const u8) []const u8 {
    const path = allocator.alloc(u8, base.len + relative.len + 1) catch @panic("OOM");
    _ = std.fmt.bufPrint(path, "{s}/{s}", .{base, relative}) catch @panic("Error joining paths");
    return path;
}

// The Zig of the modules, src/**/<module>.ext.zig, which the result gives to
// their generated Zig. With the generated C (zig_codegen is false) one Zig
// root exports what each lists in c_exports, as attachZigSources in
// builder/build.zig does for the modules of a project. The root is an object
// of lib, built in mode optimize, that of base, so that a Debug program runs
// it optimized, as it runs base's Zig. And the checks of what the files share
// with C (base/c_checker.zig), as base/build.zig runs those of base's Zig,
// against base's headers and the generated header of each module.
fn attachModuleZig(b: *std.Build, lib: *std.Build.Step.Compile, optimize: std.builtin.OptimizeMode, acton_zig: *std.Build.Module, copy_source: std.Build.LazyPath, flags: []const []const u8, zig_codegen: bool) codegen.Exts {
    var exts: codegen.Exts = .empty;
    const io = b.graph.io;
    b.dependOnDirectoryContents(b.path("src"));
    var dir = b.root.openDir(io, "src", .{ .iterate = true }) catch |err| {
        std.log.err("Error opening src: {}", .{err});
        std.process.exit(1);
    };
    defer dir.close(io);
    var walker = dir.walk(b.allocator) catch |err| {
        std.log.err("Error walking src: {}", .{err});
        std.process.exit(1);
    };
    defer walker.deinit(io);
    var paths = ArrayList([]const u8).empty;
    while (walker.next(io) catch |err| {
        std.log.err("Error walking src: {}", .{err});
        std.process.exit(1);
    }) |entry| {
        if (entry.kind == .directory) b.dependOnDirectoryContents(b.path(b.pathJoin(&.{ "src", entry.path })));
        if (entry.kind != .file or !std.mem.endsWith(u8, entry.basename, ".ext.zig")) continue;
        // With slashes on every host, as the generated roots quote the path
        const path = b.fmt("src/{s}", .{entry.path});
        std.mem.replaceScalar(u8, path, '\\', '/');
        paths.append(b.allocator, path) catch @panic("OOM");
    }
    if (paths.items.len == 0) return exts;
    // In the same order on every build, so that the root stays the same
    std.mem.sort([]const u8, paths.items, {}, lessThan);
    const mod = lib.root_module;
    const zig = b.addObject(.{
        .name = "acton_std_zig",
        .root_module = b.createModule(.{
            .target = mod.resolved_target,
            .optimize = optimize,
            .pic = mod.pic,
            // The program links libc, through which Zig's std then reads the
            // auxiliary vector and makes thread-local storage
            .link_libc = true,
        }),
    });
    zig.lto = lib.lto;
    const checks = b.addObject(.{
        .name = "c_checks",
        // LLVM puts the text into the object once. Zig's own backend can leave
        // old copies there, which other data then overwrites in part.
        .use_llvm = true,
        .root_module = b.createModule(.{
            .target = mod.resolved_target,
            // The text comes out the same, and Debug compiles the fastest
            .optimize = .Debug,
            .strip = true,
        }),
    });
    var imports = ArrayList(u8).empty;
    var files = ArrayList(u8).empty;
    var headers = ArrayList(u8).empty;
    for (paths.items, 0..) |path, i| {
        const key = b.fmt("ext_{d}", .{i});
        const file = b.createModule(.{ .root_source_file = b.path(path) });
        file.addImport("acton_zig", acton_zig);
        zig.root_module.addImport(key, file);
        checks.root_module.addImport(key, file);
        imports.appendSlice(b.allocator, b.fmt("comptime {{ @import(\"acton_zig\").common.exportList(@import(\"{s}\").c_exports); }}\n", .{key})) catch @panic("OOM");
        files.appendSlice(b.allocator, b.fmt("    .{{ \"{s}\", @import(\"{s}\") }},\n", .{ path, key })) catch @panic("OOM");
        // src/a/b.ext.zig is the extension of the module a.b
        const module = path["src/".len .. path.len - ".ext.zig".len];
        exts.put(b.allocator, b.pathJoin(&.{ "out/types/std", module }), path) catch @panic("OOM");
        headers.appendSlice(b.allocator, b.fmt("    \\\\#include \"out/types/std/{s}.h\"\n", .{module})) catch @panic("OOM");
    }
    const wf = b.addWriteFiles();
    zig.root_module.addImport("acton_zig", acton_zig);
    zig.root_module.root_source_file = wf.add("ext.zig", imports.items);
    if (!zig_codegen) mod.addObject(zig);

    checks.root_module.addImport("acton_zig", acton_zig);
    checks.root_module.root_source_file = wf.add("c_checks.zig", b.fmt(
        \\const checker = @import("acton_zig").c_checker;
        \\
        \\const files = .{{
        \\{s}}};
        \\
        \\const prelude =
        \\    \\#include "builtin/builtin.h"
        \\    \\#include "rts/rts.h"
        \\{s}
        \\;
        \\
        \\export const acton_c_checks_text = ("@@ACTON-C-CHECKS-BEGIN@@\n" ++ checker.text(files, prelude) ++ "@@ACTON-C-CHECKS-END@@").*;
        \\
    , .{ files.items, headers.items }));
    const copy = b.addRunArtifact(b.addExecutable(.{
        .name = "c_checks_copy",
        .root_module = b.createModule(.{
            .root_source_file = copy_source,
            .target = b.graph.host,
        }),
    }));
    copy.addFileArg(checks.getEmittedBin());
    mod.addCSourceFile(.{ .file = copy.addOutputFileArg("c_checks.c"), .flags = flags });
    return exts;
}

fn lessThan(_: void, a: []const u8, b: []const u8) bool {
    return std.mem.lessThan(u8, a, b);
}

pub fn build(b: *std.Build) void {
    const io = b.graph.io;
    // Normalize the serialized package root so C inputs and prefix maps agree.
    if (b.root.root_dir.path) |path| {
        b.root.root_dir.path = b.pathResolve(&.{path});
    }
    const buildroot_path = b.root.joinString(b.allocator, "") catch unreachable;
    const optimize = b.standardOptimizeOption(.{});
    const debug_all = b.option(bool, "debug_all", "Build base and the C libraries in Debug mode too when optimize is Debug") orelse false;
    // The mode of the C libraries, the same as in base/build.zig.
    const base_optimize: @TypeOf(optimize) = if (optimize == .debug and !debug_all) .safe else optimize;
    const target = b.standardTargetOptions(.{});
    const enable_lto = optimize != .debug and target.result.os.tag != .macos;
    const db = b.option(bool, "db", "") orelse false;
    const static = b.option(bool, "static", "Put base into each Debug program, not into a shared library") orelse false;
    const zig_codegen = b.option(bool, "zig_codegen", "Compile the generated Zig of every module instead of its C") orelse false;
    const no_threads = b.option(bool, "no_threads", "") orelse false;
    const gc_use_mark_bits = b.option(bool, "gc_use_mark_bits", "Use packed GC mark bits (default: true)") orelse true;
    const gc_mark_bit_per_object = b.option(bool, "gc_mark_bit_per_object", "Track GC marks per object") orelse false;
    const gc_mode = b.option([]const u8, "gc_mode", "Default GC mode, which the ACTON_GC_MODE environment variable overrides: ordinary (default) or generational") orelse "ordinary";
    const gc_page_hash_table_log2 = b.option(u8, "gc_page_hash_table_log2", "Log2 of GC page-hash entries (0 keeps the default)") orelse 0;
    const gc_heap_growth_divisor = b.option(u32, "gc_heap_growth_divisor", "Limit automatic GC heap growth to the heap size divided by this (default 4; 0 keeps the fixed increment)") orelse 4;
    const gc_alloc_budget_percent = b.option(u32, "gc_alloc_budget_percent", "Collect after allocating this percentage of the live data (default 250; 0 selects the free space divisor policy)") orelse 250;
    const gc_memory_limit = b.option(u64, "gc_memory_limit", "Memory limit in bytes for sizing the GC heap, used if smaller than the physical memory and the cgroup memory limit (default 0: none)") orelse 0;
    const gc_heap_ceiling_percent = b.option(u32, "gc_heap_ceiling_percent", "GC heap ceiling as a percentage of the memory limit: the allocation between collections shrinks as the live data approaches it (default 75; 0 turns the sizing of the heap by the memory limit off)") orelse 75;
    const gc_block_size = b.option(u32, "gc_block_size", "GC heap block size in bytes: a power of two from 4096 to 65536 (default 16384; 0 keeps the collector's 4096)") orelse 16384;
    const gc_mark_range_stealing = b.option(bool, "gc_mark_range_stealing", "Let parallel GC markers claim ranges of the global mark stack (default: true on targets with threads)") orelse !target.result.cpu.arch.isWasm();
    const gc_bytes_per_marker = b.option(u64, "gc_bytes_per_marker", "Give a parallel GC mark phase one marker per this many bytes it is estimated to scan (default 4194304; 0 gives every phase all the markers)") orelse 4194304;
    const gc_initial_mark_stack_size = b.option(u32, "gc_initial_mark_stack_size", "Initial number of GC mark stack entries: a power of two, 4096 at least (default: 4194304, 1048576 on Windows; 0 keeps the collector's default of as many entries as a heap block has bytes)") orelse @as(u32, if (target.result.os.tag == .windows) 1048576 else 4194304);
    const gc_no_end_padding = b.option(bool, "gc_no_end_padding", "Do not pad GC objects by a byte to keep them alive through pointers just past their end (default: true)") orelse true;
    const gc_thread_local_size_limit = b.option(u32, "gc_thread_local_size_limit", "Largest GC object size in bytes served from thread-local free lists: a multiple of 16 up to half the block size (default 2048 with blocks of 16384 bytes or more, else the collector's default, 384 on 64-bit targets; 0 keeps the collector's default)") orelse @as(u32, if (gc_block_size >= 16384) 2048 else 0);
    const gc_realloc_no_free = b.option(bool, "gc_realloc_no_free", "Leave a small collectable object moved by GC_realloc to the collector instead of freeing it (default: true)") orelse true;
    const gc_no_thread_local_warmup = b.option(bool, "gc_no_thread_local_warmup", "Let a new thread use its own GC free list of each size from its first allocation of that size (default: true on targets with threads)") orelse !target.result.cpu.arch.isWasm();
    const gc_thread_local_refill_blocks = b.option(u32, "gc_thread_local_refill_blocks", "Largest number of GC heap blocks that one refill of a thread-local free list takes under the allocator lock, from 1 to 32 (default 16)") orelse 16;
    const gc_disable_thp = b.option(bool, "gc_disable_thp", "Disable transparent huge pages for GC memory on Linux") orelse false;
    const max_wthreads = b.option(u16, "max_wthreads", "Most RTS worker threads, from 4 to 65535 (default 255)") orelse 255;

    const actonbase_dep = b.dependency("base", .{
        .target = target,
        .optimize = optimize,
        .debug_all = debug_all,
        .no_threads = no_threads,
        .zig_codegen = zig_codegen,
        .db = db,
        .static = static,
        .gc_use_mark_bits = gc_use_mark_bits,
        .gc_mark_bit_per_object = gc_mark_bit_per_object,
        .gc_page_hash_table_log2 = gc_page_hash_table_log2,
        .gc_heap_growth_divisor = gc_heap_growth_divisor,
        .gc_alloc_budget_percent = gc_alloc_budget_percent,
        .gc_memory_limit = gc_memory_limit,
        .gc_heap_ceiling_percent = gc_heap_ceiling_percent,
        .gc_block_size = gc_block_size,
        .gc_mark_range_stealing = gc_mark_range_stealing,
        .gc_bytes_per_marker = gc_bytes_per_marker,
        .gc_initial_mark_stack_size = gc_initial_mark_stack_size,
        .gc_no_end_padding = gc_no_end_padding,
        .gc_thread_local_size_limit = gc_thread_local_size_limit,
        .gc_realloc_no_free = gc_realloc_no_free,
        .gc_no_thread_local_warmup = gc_no_thread_local_warmup,
        .gc_thread_local_refill_blocks = gc_thread_local_refill_blocks,
        .gc_disable_thp = gc_disable_thp,
        .gc_mode = gc_mode,
        .max_wthreads = max_wthreads,
    });

    const libActon = actonbase_dep.artifact("Acton");
    // Whether programs load base from a shared library, see base/build.zig
    const shared = libActon.linkage == .dynamic;

    const dep_libpcre2 = b.dependency("libpcre2", .{
        .target = target,
        .optimize = base_optimize,
        .linkage = .static,
    });

    const dep_libxml2 = b.dependency("libxml2", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libyyjson = b.dependency("libyyjson", .{
        .target = target,
        .optimize = base_optimize,
    });

    // No LTO in a Debug build, as in base/build.zig.
    if (optimize == .debug) {
        for ([_]*std.Build.Step.Compile{
            dep_libpcre2.artifact("pcre2-8"),
            dep_libxml2.artifact("xml2"),
            dep_libyyjson.artifact("yyjson"),
        }) |lib| lib.lto = .none;
    }

    b.dependOnDirectoryContents(b.path("out/types"));
    var iter_dir = b.root.openDir(
        io,
        "out/types/",
        .{
            .iterate = true
        },
    ) catch |err| {
        std.log.err("Error opening iterable dir: {}", .{err});
        std.process.exit(1);
    };

    var c_files = ArrayList([]const u8).empty;
    var decl_files = ArrayList([]const u8).empty;
    defer c_files.deinit(b.allocator);
    defer decl_files.deinit(b.allocator);
    var walker = iter_dir.walk(b.allocator) catch |err| {
        std.log.err("Error walking dir: {}", .{err});
        std.process.exit(1);
    };
    defer walker.deinit(io);

    while (true) {
        const next_result = walker.next(io) catch |err| {
            std.log.err("Error getting next: {}", .{err});
            std.process.exit(1);
        };
        if (next_result) |entry| {
            if (entry.kind == .directory) {
                const dir_path = std.fs.path.join(b.allocator, &.{ "out/types", entry.path }) catch unreachable;
                b.dependOnDirectoryContents(b.path(dir_path));
            }
            if (entry.kind == .file and std.mem.endsWith(u8, entry.basename, ".h.zig")) {
                decl_files.append(b.allocator, std.fs.path.join(b.allocator, &.{ "out/types", entry.path }) catch @panic("OOM")) catch @panic("OOM");
            }
            if (entry.kind == .file and std.mem.endsWith(u8, entry.basename, ".c")) {
                if (std.mem.endsWith(u8, entry.basename, ".native.c")) continue;
                if (std.mem.endsWith(u8, entry.basename, ".root.c")) continue;
                if (std.mem.endsWith(u8, entry.basename, ".test_root.c")) continue;

                const file_path = std.fs.path.join(b.allocator, &.{ "out/types", entry.path }) catch |err| {
                    std.log.err("Error allocating C source path: {}", .{err});
                    std.process.exit(1);
                };
                c_files.append(b.allocator, file_path) catch |err| {
                    std.log.err("Error appending C source path: {}", .{err});
                    std.process.exit(1);
                };
            }
        } else {
            break;
        }
    }

    const zig_files = codegen.selectSources(b, &c_files, zig_codegen);

    if (c_files.items.len == 0 and zig_files.len == 0) {
        b.graph.poisonCache();
        const dummy_rel = "out/types/acton_empty.c";
        b.root.createDirPath(io, "out/types") catch |err| {
            std.log.err("Error creating out/types directory: {}", .{err});
            std.process.exit(1);
        };
        const dummy_file = iter_dir.createFile(io, "acton_empty.c", .{}) catch |err| {
            std.log.err("Error creating dummy C file: {}", .{err});
            std.process.exit(1);
        };
        var write_buffer: [64]u8 = undefined;
        var dummy_writer = dummy_file.writer(io, &write_buffer);
        dummy_writer.interface.writeAll("int acton_empty(void) { return 0; }\n") catch |err| switch (err) {
            error.WriteFailed => {
                std.log.err("Error writing dummy C file: {}", .{dummy_writer.err.?});
                std.process.exit(1);
            },
        };
        dummy_writer.flush() catch |err| {
            std.log.err("Error flushing dummy C file: {}", .{err});
            std.process.exit(1);
        };
        dummy_file.close(io);
        c_files.append(b.allocator, dummy_rel) catch |err| {
            std.log.err("Error appending dummy C file path: {}", .{err});
            std.process.exit(1);
        };
    }

    var flags = std.ArrayList([]const u8).empty;
    defer flags.deinit(b.allocator);

    var file_prefix_map = std.ArrayList(u8).empty;
    defer file_prefix_map.deinit(b.allocator);
    const file_prefix_path_path = std.fs.path.dirname(buildroot_path) orelse buildroot_path;
    file_prefix_map.appendSlice(b.allocator, "-ffile-prefix-map=") catch unreachable;
    file_prefix_map.appendSlice(b.allocator, file_prefix_path_path) catch unreachable;
    file_prefix_map.appendSlice(b.allocator, "/=") catch unreachable;
    flags.append(b.allocator, file_prefix_map.items) catch unreachable;

    if (optimize == .debug) {
        flags.appendSlice(b.allocator, &.{
            "-DDEV",
        }) catch |err| {
            std.log.err("Error appending flags: {}", .{err});
            std.process.exit(1);
        };
    }

    if (db)
        flags.appendSlice(b.allocator, &.{"-DACTON_DB",}) catch unreachable;

    if (!no_threads) {
        flags.appendSlice(b.allocator, &.{
            "-DACTON_THREADS",
            b.fmt("-DACTON_MAX_WTHREADS={d}", .{max_wthreads}),
        }) catch |err| {
            std.log.err("Error appending flags: {}", .{err});
            std.process.exit(1);
        };
    }

    // Acton subtyping shares object layouts across distinct C struct pointers.
    // Keep Clang 22's new error as a warning.
    flags.appendSlice(b.allocator, &.{
        "-fwrapv",
        // Ordinary float operations round separately, including in fast builds.
        "-ffp-contract=off",
        "-Wno-error=incompatible-pointer-types",
    }) catch unreachable;

    const libActonProject = b.addLibrary(.{
        .name = "ActonProject",
        .linkage = .static,
        .root_module = b.createModule(.{
            .target = target,
            .optimize = optimize,
            .pic = if (shared) true else null,
        }),
    });
    if (enable_lto) libActonProject.lto = .thin;
    const exts = attachModuleZig(b, libActonProject, base_optimize, actonbase_dep.module("acton_zig"), actonbase_dep.path("c_checks_copy.zig"), flags.items, zig_codegen);

    for (c_files.items) |entry| {
        libActonProject.root_module.addCSourceFile(.{ .file = b.path(entry), .flags = flags.items });
    }
    for (zig_files) |entry| {
        const native = b.fmt("{s}.native.c", .{entry[0 .. entry.len - ".zig".len]});
        libActonProject.root_module.addCSourceFile(.{ .file = b.path(native), .flags = flags.items });
    }

    libActonProject.root_module.addIncludePath(b.path("."));
    libActonProject.root_module.addIncludePath(b.path("../base"));

    if (shared) {
        libActonProject.root_module.include_dirs.append(b.allocator, .{ .other_step = libActon }) catch @panic("OOM");
    } else {
        libActonProject.root_module.linkLibrary(libActon);
    }
    libActonProject.root_module.linkLibrary(dep_libpcre2.artifact("pcre2-8"));
    libActonProject.root_module.linkLibrary(dep_libxml2.artifact("xml2"));
    libActonProject.root_module.linkLibrary(dep_libyyjson.artifact("yyjson"));

    libActonProject.installHeadersDirectory(b.path("out/types"), "out/types", .{});

    var hiter_dir = b.root.openDir(io, "out/types/", .{ .iterate = true }) catch unreachable;
    var hwalker = hiter_dir.walk(b.allocator) catch unreachable;
    defer hwalker.deinit(io);

    while (true) {
        const next_result = hwalker.next(io) catch unreachable;
        if (next_result) |entry| {
            if (entry.kind == .file and std.mem.endsWith(u8, entry.basename, ".h")) {
                const file_path = std.fs.path.join(b.allocator, &.{ "out/types", entry.path }) catch unreachable;
                libActonProject.installHeader(b.path(file_path), file_path);
            }
        } else {
            break;
        }
    }

    libActonProject.root_module.link_libc = true;
    const acton_zig = actonbase_dep.module("acton_zig");
    if (zig_codegen) {
        const decls = codegen.addDeclarations(b, libActonProject, b.path("."), decl_files.items, exts, acton_zig, target, optimize, base_optimize);
        codegen.addSources(b, libActonProject, zig_files, b.path("."), decls, target, optimize);
    }
    b.installArtifact(libActonProject);
}
