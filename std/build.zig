// Acton Standard Library Builder
// Builds the generated C code for the std project.

const std = @import("std");
const ArrayList = std.ArrayList;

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
    defer c_files.deinit(b.allocator);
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
            if (entry.kind == .file and std.mem.endsWith(u8, entry.basename, ".c")) {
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

    if (c_files.items.len == 0) {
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

    for (c_files.items) |entry| {
        libActonProject.root_module.addCSourceFile(.{ .file = b.path(entry), .flags = flags.items });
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
    b.installArtifact(libActonProject);
}
