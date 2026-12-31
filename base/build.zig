// Acton Base System Builder
// Performs the final build of the Acton base system from generated C and Zig sources.

const std = @import("std");
const ArrayList = std.ArrayList;
pub const codegen = @import("codegen.zig");

pub const FilePath = struct {
    filename: []const u8,
    full_path: []const u8,
    dir: []const u8,
    file_path: []const u8,
};

// We have an absolute path we want to get to, but we have to provide it as a
// relative path from the current position. The easiest way to do this is to go
// up the directory tree until we're at the root, and then the absolute path is
// relative to the root and can be used. It would be more elegant to figure out
// if there are actual commonalities between the paths and only traverse
// upwards as far as necessary.

fn joinPath(allocator: std.mem.Allocator, base: []const u8, relative: []const u8) []const u8 {
    const path = allocator.alloc(u8, base.len + relative.len + 1) catch @panic("OOM");
    _ = std.fmt.bufPrint(path, "{s}/{s}", .{base, relative}) catch @panic("Error joining paths");
    return path;
}

// The C compiler flags of the collector sources in lib.
fn cSourceFlags(lib: *std.Build.Step.Compile) []const []const u8 {
    for (lib.root_module.link_objects.items) |link_object| {
        switch (link_object) {
            .c_source_files => |c_source_files| return c_source_files.flags,
            else => {},
        }
    }
    @panic("no C sources in libgc");
}

// Gives zig, a module that holds rt.zig, the declarations of the builtin types
// that rt.zig imports: base's own structs, where there are none that the
// compiler generated. codegen.zig puts the generated ones in their place.
fn addOwnDeclarations(b: *std.Build, zig: *std.Build.Module) void {
    const decls = b.createModule(.{
        .root_source_file = b.addWriteFiles().add("acton_decls.zig", "pub const @\"__builtin__\" = @import(\"acton_zig\").rt.native;\n"),
    });
    decls.addImport("acton_zig", zig);
    zig.addImport("acton_decls", decls);
}

// Compiles into lib the C that c_checks.zig writes for the target of lib, which
// checks what the Zig code of base shares with C against the C headers
fn addCChecks(b: *std.Build, lib: *std.Build.Step.Compile, gc_options: *std.Build.Step.Options, flags: []const []const u8) void {
    const checks = b.addObject(.{
        .name = "c_checks",
        // LLVM puts the text into the object once. Zig's own backend can leave
        // old copies there, which other data then overwrites in part.
        .use_llvm = true,
        .root_module = b.createModule(.{
            .root_source_file = b.path("c_checks.zig"),
            .target = lib.root_module.resolved_target,
            // The text comes out the same, and Debug compiles the fastest
            .optimize = .Debug,
            .strip = true,
        }),
    });
    checks.root_module.addOptions("acton_gc_config", gc_options);
    addOwnDeclarations(b, checks.root_module);
    const copy = b.addRunArtifact(b.addExecutable(.{
        .name = "c_checks_copy",
        .root_module = b.createModule(.{
            .root_source_file = b.path("c_checks_copy.zig"),
            .target = b.graph.host,
        }),
    }));
    copy.addFileArg(checks.getEmittedBin());
    lib.root_module.addCSourceFile(.{ .file = copy.addOutputFileArg("c_checks.c"), .flags = flags });
}

pub fn build(b: *std.Build) void {
    const io = b.graph.io;
    // Normalize the serialized package root so C inputs and prefix maps agree.
    if (b.root.root_dir.path) |path| {
        b.root.root_dir.path = b.pathResolve(&.{path});
    }
    const buildroot_path = b.root.joinString(b.allocator, "") catch unreachable;
    const optimize = b.standardOptimizeOption(.{});
    const debug_all = b.option(bool, "debug_all", "Build base and its C libraries in Debug mode too when optimize is Debug") orelse false;
    // A Debug build compiles base's own Zig and C and its C libraries
    // optimized, with the safety checks kept. Unoptimized, Zig vector code is
    // many times slower, mbedtls encrypts and decrypts a few MB/s, and the
    // collector, pcre2 and libxml2 make tests take about twice as long.
    // debug_all builds them in Debug mode, for a debugger.
    // backend/build.zig, std/build.zig and builder/build.zig compute the same
    // mode for their C libraries.
    const base_optimize: @TypeOf(optimize) = if (optimize == .debug and !debug_all) .safe else optimize;
    const target = b.standardTargetOptions(.{});
    // Must match the collector options and mode in backend/build.zig, so
    // that both resolve to the same libgc. The collector has parallel
    // markers and thread-local allocation wherever it has threads.
    const gc_enable_threads = !target.result.cpu.arch.isWasm();
    const enable_lto = optimize != .debug and target.result.os.tag != .macos;
    const static = b.option(bool, "static", "Put base into each Debug program, not into a shared library") orelse false;
    // A Debug program loads base and its C libraries from one shared library,
    // which all Debug programs of a configuration use, instead of holding its
    // own copy. The other modes link them into each program, and so do -Dstatic
    // and a Debug build for another kind of machine, whose programs are copied
    // elsewhere. A static musl program cannot load a shared library.
    const host = b.graph.host.result;
    const shared = optimize == .debug and !static and
        target.result.os.tag == host.os.tag and
        target.result.cpu.arch == host.cpu.arch and
        (target.result.os.tag == .macos or (target.result.os.tag == .linux and !target.result.abi.isMusl()));
    const zig_codegen = b.option(bool, "zig_codegen", "Compile the generated Zig of every module instead of its C") orelse false;
    const use_db = b.option(bool, "db", "") orelse false;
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
    const gc_mark_range_stealing = b.option(bool, "gc_mark_range_stealing", "Let parallel GC markers claim ranges of the global mark stack (default: true on targets with threads)") orelse gc_enable_threads;
    const gc_bytes_per_marker = b.option(u64, "gc_bytes_per_marker", "Give a parallel GC mark phase one marker per this many bytes it is estimated to scan (default 4194304; 0 gives every phase all the markers)") orelse 4194304;
    // Windows commits the whole mark stack when the collector starts. On Linux
    // and macOS its pages become resident only when marking writes them.
    const gc_initial_mark_stack_size = b.option(u32, "gc_initial_mark_stack_size", "Initial number of GC mark stack entries: a power of two, 4096 at least (default: 4194304, 1048576 on Windows; 0 keeps the collector's default of as many entries as a heap block has bytes)") orelse @as(u32, if (target.result.os.tag == .windows) 1048576 else 4194304);
    const gc_no_end_padding = b.option(bool, "gc_no_end_padding", "Do not pad GC objects by a byte to keep them alive through pointers just past their end (default: true)") orelse true;
    const gc_thread_local_size_limit = b.option(u32, "gc_thread_local_size_limit", "Largest GC object size in bytes served from thread-local free lists: a multiple of 16 up to half the block size (default 2048 with blocks of 16384 bytes or more, else the collector's default, 384 on 64-bit targets; 0 keeps the collector's default)") orelse @as(u32, if (gc_block_size >= 16384) 2048 else 0);
    const gc_realloc_no_free = b.option(bool, "gc_realloc_no_free", "Leave a small collectable object moved by GC_realloc to the collector instead of freeing it (default: true)") orelse true;
    const gc_no_thread_local_warmup = b.option(bool, "gc_no_thread_local_warmup", "Let a new thread use its own GC free list of each size from its first allocation of that size (default: true on targets with threads)") orelse gc_enable_threads;
    const gc_thread_local_refill_blocks = b.option(u32, "gc_thread_local_refill_blocks", "Largest number of GC heap blocks that one refill of a thread-local free list takes under the allocator lock, from 1 to 32 (default 16)") orelse 16;
    const gc_disable_thp = b.option(bool, "gc_disable_thp", "Disable transparent huge pages for GC memory on Linux") orelse false;
    const max_wthreads = b.option(u16, "max_wthreads", "Most RTS worker threads, from 4 to 65535 (default 255)") orelse 255;

    if (gc_disable_thp and target.result.os.tag != .linux) {
        std.log.err("gc_disable_thp requires a Linux target", .{});
        std.process.exit(1);
    }
    // On a machine with fewer than 4 CPUs the RTS starts 4 worker threads
    if (max_wthreads < 4) {
        std.log.err("max_wthreads must be at least 4", .{});
        std.process.exit(1);
    }
    // Validate here, before the collector's own option checks, so that the
    // diagnostics name the Build.act options.
    const gc_mode_generational = gcModeGenerational(gc_mode);
    if (gc_page_hash_table_log2 > 30) {
        std.log.err("gc_page_hash_table_log2 must be between 1 and 30, or 0 for the default", .{});
        std.process.exit(1);
    }
    if (gc_block_size != 0 and (gc_block_size < 4096 or gc_block_size > 65536 or !std.math.isPowerOfTwo(gc_block_size))) {
        std.log.err("gc_block_size must be a power of two from 4096 to 65536, or 0 for the collector's 4096", .{});
        std.process.exit(1);
    }
    if (gc_block_size > 32768 and gc_mark_bit_per_object) {
        std.log.err("gc_block_size must be at most 32768 with gc_mark_bit_per_object", .{});
        std.process.exit(1);
    }
    if (gc_initial_mark_stack_size != 0) {
        if (gc_initial_mark_stack_size < 4096 or !std.math.isPowerOfTwo(gc_initial_mark_stack_size)) {
            std.log.err("gc_initial_mark_stack_size must be a power of two from 4096, or 0 for the collector's default", .{});
            std.process.exit(1);
        }
        // An entry is two pointers. The collector allocates the stack in
        // whole heap blocks.
        const entry_bytes: u64 = 2 * (target.result.ptrBitWidth() / 8);
        const block_bytes: u64 = if (gc_block_size != 0) gc_block_size else 4096;
        if ((gc_initial_mark_stack_size * entry_bytes) % block_bytes != 0) {
            std.log.err("gc_initial_mark_stack_size must fill whole heap blocks: at least {d} entries on this target", .{block_bytes / entry_bytes});
            std.process.exit(1);
        }
        // The collector computes the size of the stack in bytes in size_t.
        const max_entries = (std.math.shl(u64, 1, target.result.ptrBitWidth()) -% 1) / entry_bytes;
        if (gc_initial_mark_stack_size > max_entries) {
            std.log.err("gc_initial_mark_stack_size must be at most {d} on this target", .{std.math.floorPowerOfTwo(u64, max_entries)});
            std.process.exit(1);
        }
    }
    // The collector keeps these values in size_t.
    const max_size = std.math.shl(u64, 1, target.result.ptrBitWidth()) -% 1;
    if (gc_bytes_per_marker > max_size) {
        std.log.err("gc_bytes_per_marker must be at most {d} on this target", .{max_size});
        std.process.exit(1);
    }
    if (gc_memory_limit > max_size) {
        std.log.err("gc_memory_limit must be at most {d} on this target", .{max_size});
        std.process.exit(1);
    }
    if (gc_thread_local_size_limit != 0) {
        // Objects of more than half a block are allocated in whole blocks.
        const max_limit: u32 = (if (gc_block_size != 0) gc_block_size else 4096) / 2;
        if (gc_thread_local_size_limit % 16 != 0 or gc_thread_local_size_limit > max_limit) {
            std.log.err("gc_thread_local_size_limit must be a multiple of 16 from 16 to {d} (half the heap block size), or 0 for the collector's default", .{max_limit});
            std.process.exit(1);
        }
    }
    // The collector takes at most 32 blocks in one refill.
    if (gc_thread_local_refill_blocks < 1 or gc_thread_local_refill_blocks > 32) {
        std.log.err("gc_thread_local_refill_blocks must be from 1 to 32", .{});
        std.process.exit(1);
    }
    if (gc_mark_range_stealing and !gc_enable_threads) {
        std.log.err("gc_mark_range_stealing requires a target with threads", .{});
        std.process.exit(1);
    }
    if (gc_no_thread_local_warmup and !gc_enable_threads) {
        std.log.err("gc_no_thread_local_warmup requires a target with threads", .{});
        std.process.exit(1);
    }
    // The write barrier compiles in the block size and the number of dirty
    // bits, which the RTS checks against the collector when it starts:
    // LOG_PHT_ENTRIES of LARGE_CONFIG unless gc_page_hash_table_log2 sets it.
    const gc_log_block: u32 = std.math.log2_int(u32, if (gc_block_size != 0) gc_block_size else 4096);
    const gc_log_pht: u32 = if (gc_page_hash_table_log2 != 0) gc_page_hash_table_log2
        else if (target.result.ptrBitWidth() == 32) 20 else 21;

    const projpath_outtypes = joinPath(b.allocator, buildroot_path, "out/types");

    const dep_libbsdnt = b.dependency("libbsdnt", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libgc = b.dependency("libgc", .{
        .target = target,
        .optimize = base_optimize,
        .linkage = .static,
        .enable_threads = gc_enable_threads,
        .enable_large_config = true,
        .enable_mmap = true,
        .enable_mark_bits = gc_use_mark_bits,
        .enable_mark_bit_per_obj = gc_mark_bit_per_object,
        // The program sets the dirty bits through its write barrier
        // (rts/wbar.h): the collector's manual dirty-bit mode, which needs
        // threads.
        .dirty_tracking_backend = "manual",
        .page_hash_table_log2 = gc_page_hash_table_log2,
        .heap_growth_divisor = gc_heap_growth_divisor,
        .alloc_budget_percent = gc_alloc_budget_percent,
        .memory_limit = gc_memory_limit,
        .heap_ceiling_percent = gc_heap_ceiling_percent,
        .block_size = gc_block_size,
        .enable_mark_range_stealing = gc_mark_range_stealing,
        .bytes_per_marker = gc_bytes_per_marker,
        .initial_mark_stack_size = gc_initial_mark_stack_size,
        .enable_end_padding = !gc_no_end_padding,
        .tiny_freelists = gcTinyFreelists(target.result, gc_thread_local_size_limit),
        .disable_realloc_free = gc_realloc_no_free,
        .disable_thread_local_warmup = gc_no_thread_local_warmup,
        .tl_refill_max = gc_thread_local_refill_blocks,
        .thread_freelists_kinds = gcThreadFreelistsKinds(gc_enable_threads),
        .tl_client_kind = gc_tl_client_kind,
        .CFLAGS_EXTRA = gcCflagsExtra(target.result),
    });
    const libgc = dep_libgc.artifact("gc");
    if (enable_lto) libgc.lto = .thin;

    // acton_gc_config.h describes the collector configuration to the RTS and
    // to C extensions.
    const gc_config_files = b.addWriteFiles();
    const gc_config_h = gc_config_files.add("acton_gc_config.h", b.fmt(
        \\#ifndef ACTON_GC_CONFIG_H
        \\#define ACTON_GC_CONFIG_H
        \\#include <gc.h>
        \\#define ACTON_GC_THREADS {d}
        \\#define ACTON_GC_LOG_BLOCK {d}
        \\#define ACTON_GC_LOG_PHT {d}
        \\#define ACTON_GC_MODE_GENERATIONAL {d}
        \\#define ACTON_GC_TL_CLIENT_KIND {d}
        \\#define ACTON_GC_THREAD_FREELISTS_KINDS {d}
        \\#ifdef __cplusplus
        \\extern "C" {{
        \\#endif
        \\GC_API unsigned GC_CALL acton_gc_get_page_hash_table_log2(void);
        \\GC_API unsigned GC_CALL acton_gc_get_block_size(void);
        \\GC_API int GC_CALL acton_gc_get_mark_range_stealing(void);
        \\GC_API int GC_CALL acton_gc_get_mark_bits(void);
        \\GC_API unsigned long GC_CALL acton_gc_get_initial_mark_stack_size(void);
        \\GC_API int GC_CALL acton_gc_get_end_padding(void);
        \\GC_API unsigned GC_CALL acton_gc_get_thread_local_size_limit(void);
        \\#ifdef __cplusplus
        \\}}
        \\#endif
        \\#endif
        \\
    , .{ @intFromBool(gc_enable_threads), gc_log_block, gc_log_pht, @intFromBool(gc_mode_generational), gc_tl_client_kind, gcThreadFreelistsKinds(gc_enable_threads) }));
    // The effective settings depend on the collector defaults and its
    // configuration macros, so read them from the collector's private header,
    // compiled with the C flags of libgc itself.
    const gc_config = b.addObject(.{
        .name = "acton_gc_config",
        .root_module = b.createModule(.{
            .target = target,
            .optimize = base_optimize,
            .link_libc = true,
        }),
    });
    if (enable_lto) gc_config.lto = .thin;
    gc_config.root_module.addCSourceFile(.{
        .file = gc_config_files.add("acton_gc_config.c",
            \\#include "private/gc_priv.h"
            \\GC_API unsigned GC_CALL acton_gc_get_page_hash_table_log2(void) {
            \\    return LOG_PHT_ENTRIES;
            \\}
            \\GC_API unsigned GC_CALL acton_gc_get_block_size(void) {
            \\    return HBLKSIZE;
            \\}
            \\GC_API int GC_CALL acton_gc_get_mark_range_stealing(void) {
            \\#if defined(PARALLEL_MARK) && defined(STEAL_MARK_STACK_RANGES)
            \\    return 1;
            \\#else
            \\    return 0;
            \\#endif
            \\}
            \\// gcconfig.h selects mark bytes only with parallel marking.
            \\GC_API int GC_CALL acton_gc_get_mark_bits(void) {
            \\#ifdef USE_MARK_BYTES
            \\    return 0;
            \\#else
            \\    return 1;
            \\#endif
            \\}
            \\// The same default as in mark.c.
            \\#ifndef INITIAL_MARK_STACK_SIZE
            \\#define INITIAL_MARK_STACK_SIZE (1 * HBLKSIZE)
            \\#endif
            \\GC_API unsigned long GC_CALL acton_gc_get_initial_mark_stack_size(void) {
            \\    return INITIAL_MARK_STACK_SIZE;
            \\}
            \\GC_API int GC_CALL acton_gc_get_end_padding(void) {
            \\    return GC_get_all_interior_pointers() && !GC_get_dont_add_byte_at_end();
            \\}
            \\GC_API unsigned GC_CALL acton_gc_get_thread_local_size_limit(void) {
            \\#ifdef THREAD_LOCAL_ALLOC
            \\    return (GC_TINY_FREELISTS - 1) * GC_GRANULE_BYTES;
            \\#else
            \\    return 0;
            \\#endif
            \\}
            \\
        ),
        .flags = cSourceFlags(libgc),
    });
    gc_config.root_module.addIncludePath(dep_libgc.path("include"));

    // tlsuv links mbedtls and libuv itself, so all three get the same mode,
    // or each would be built twice.
    const dep_libmbedtls = b.dependency("libmbedtls", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libnetstring = b.dependency("libnetstring", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libtlsuv = b.dependency("libtlsuv", .{
        .target = target,
        .optimize = base_optimize,
        .http = false,
        .keychain = false,
    });

    const dep_libprotobuf_c = b.dependency("libprotobuf_c", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libutf8proc = b.dependency("libutf8proc", .{
        .target = target,
        .optimize = base_optimize,
        .BUILD_SHARED_LIBS = false,
    });

    const dep_libuv = b.dependency("libuv", .{
        .target = target,
        .optimize = base_optimize,
    });

    const dep_libyyjson = b.dependency("libyyjson", .{
        .target = target,
        .optimize = base_optimize,
    });

    // A Debug build compiles these libraries optimized, and outside macOS
    // their own build.zig then makes them ThinLTO bitcode, which every link
    // of a Debug program would compile again. Turn LTO off for them.
    // backend/build.zig, std/build.zig and builder/build.zig do the same.
    if (optimize == .debug) {
        for ([_]*std.Build.Step.Compile{
            dep_libbsdnt.artifact("bsdnt"),
            dep_libmbedtls.artifact("mbedcrypto"),
            dep_libmbedtls.artifact("mbedtls"),
            dep_libmbedtls.artifact("mbedx509"),
            dep_libnetstring.artifact("netstring"),
            dep_libprotobuf_c.artifact("protobuf-c"),
            dep_libtlsuv.artifact("tlsuv"),
            dep_libutf8proc.artifact("utf8proc"),
            dep_libuv.artifact("uv"),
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
    var root_c_files = ArrayList(*FilePath).empty;
    var decl_files = ArrayList([]const u8).empty;
    defer c_files.deinit(b.allocator);
    defer root_c_files.deinit(b.allocator);
    defer decl_files.deinit(b.allocator);
    var walker = iter_dir.walk(b.allocator) catch |err| {
        std.log.err("Error walking dir: {}", .{err});
        std.process.exit(1);
    };
    defer walker.deinit(io);

    // Find all .c files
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
            if (entry.kind == .file) {
                if (std.mem.endsWith(u8, entry.basename, ".c") and !std.mem.endsWith(u8, entry.basename, ".native.c")) {
                    const fPath = b.allocator.create(FilePath) catch |err| {
                        std.log.err("Error allocating FilePath entry: {}", .{err});
                        std.process.exit(1);
                    };
                    const full_path = joinPath(b.allocator, projpath_outtypes, entry.path);
                    const entry_dir_rel = std.fs.path.dirname(entry.path) orelse ".";
                    const dir = joinPath(b.allocator, projpath_outtypes, entry_dir_rel);
                    fPath.full_path = full_path;
                    fPath.dir = dir;
                    fPath.filename = b.allocator.dupe(u8, entry.basename) catch |err| {
                        std.log.err("Error allocating filename entry: {}", .{err});
                        std.process.exit(1);
                    };
                    const file_path = b.allocator.alloc(u8, entry.path.len + 1) catch |err| {
                        std.log.err("Error allocating file_path entry: {}", .{err});
                        std.process.exit(1);
                    };
                    file_path[0] = '/';
                    @memcpy(file_path[1..], entry.path);
                    fPath.file_path = file_path;

                    if (std.mem.endsWith(u8, entry.basename, ".root.c")) {
                        root_c_files.append(b.allocator, fPath) catch |err| {
                            std.log.err("Error appending to root .c files: {}", .{err});
                            std.process.exit(1);
                        };
                    } else {
                        // Store relative path from build root, not absolute path
                        const rel_path = b.allocator.alloc(u8, 9 + fPath.file_path.len) catch |err| {
                            std.log.err("Error allocating relative path: {}", .{err});
                            std.process.exit(1);
                        };
                        @memcpy(rel_path[0..9], "out/types");
                        @memcpy(rel_path[9..], fPath.file_path);
                        c_files.append(b.allocator, rel_path) catch |err| {
                            std.log.err("Error appending to .c files: {}", .{err});
                            std.process.exit(1);
                        };
                    }
                }
            }
        } else {
            break;
        }
    }

    const zig_files = codegen.selectSources(b, &c_files, zig_codegen);

    var flags = std.ArrayList([]const u8).empty;
    defer flags.deinit(b.allocator);
    // Acton subtyping accesses shared layouts through distinct C struct types.
    flags.append(b.allocator, "-fno-strict-aliasing") catch unreachable;
    flags.append(b.allocator, "-DUTF8PROC_STATIC") catch unreachable;

    var file_prefix_map = std.ArrayList(u8).empty;
    defer file_prefix_map.deinit(b.allocator);
    const file_prefix_path_path = std.fs.path.dirname(buildroot_path) orelse buildroot_path;
    file_prefix_map.appendSlice(b.allocator, "-ffile-prefix-map=") catch unreachable;
    file_prefix_map.appendSlice(b.allocator, file_prefix_path_path) catch unreachable;
    file_prefix_map.appendSlice(b.allocator, "/=") catch unreachable;
    flags.append(b.allocator, file_prefix_map.items) catch unreachable;
    flags.append(b.allocator, "-Wno-error=parentheses-equality") catch unreachable;
    flags.append(b.allocator, "-Wno-parentheses-equality") catch unreachable;
    // Acton subtyping shares object layouts across distinct C struct pointers.
    // Keep Clang 22's new error as a warning.
    flags.append(b.allocator, "-Wno-error=incompatible-pointer-types") catch unreachable;

    if (optimize == .debug) {
        flags.appendSlice(b.allocator, &.{
            "-DDEV",
        }) catch |err| {
            std.log.err("Error appending flags: {}", .{err});
            std.process.exit(1);
        };
    }

    if (gc_disable_thp) {
        flags.append(b.allocator, "-DACTON_GC_DISABLE_THP") catch unreachable;
    }

    if (use_db) {
        flags.append(b.allocator, "-DACTON_DB") catch unreachable;
    }

    if (!no_threads) {
        flags.appendSlice(b.allocator, &.{
            "-DACTON_THREADS",
            b.fmt("-DACTON_MAX_WTHREADS={d}", .{max_wthreads}),
        }) catch |err| {
            std.log.err("Error appending flags: {}", .{err});
            std.process.exit(1);
        };
    }

    flags.appendSlice(b.allocator, &.{
        "-fwrapv",
        // Ordinary float operations round separately, including in fast builds.
        "-ffp-contract=off",
    }) catch unreachable;

    const libActon = b.addLibrary(.{
        .name = "Acton",
        .linkage = if (shared) .dynamic else .static,
        .root_module = b.createModule(.{
            .root_source_file = b.path("__root.zig"),
            .target = target,
            .optimize = base_optimize,
        }),
    });
    if (enable_lto) libActon.lto = .thin;
    // What rts/wbar.zig needs of acton_gc_config.h
    const gc_options = b.addOptions();
    gc_options.addOption(u6, "log_block", @intCast(gc_log_block));
    gc_options.addOption(u6, "log_pht", @intCast(gc_log_pht));
    gc_options.addOption(bool, "generational", gc_mode_generational);
    libActon.root_module.addOptions("acton_gc_config", gc_options);
    // base's Zig for the Zig of a module outside base (generated.zig), with
    // the configuration of the collector that rts/wbar.zig reads. The module
    // takes its target and optimization from the compilation that imports it.
    const acton_zig = b.addModule("acton_zig", .{ .root_source_file = b.path("generated.zig") });
    acton_zig.addOptions("acton_gc_config", gc_options);
    addOwnDeclarations(b, acton_zig);
    for (c_files.items) |entry| {
        libActon.root_module.addCSourceFile(.{ .file = b.path(entry), .flags = flags.items });
    }
    addCChecks(b, libActon, gc_options, flags.items);
    for (zig_files) |entry| {
        const native = b.fmt("{s}.native.c", .{entry[0 .. entry.len - ".zig".len]});
        libActon.root_module.addCSourceFile(.{ .file = b.path(native), .flags = flags.items });
    }
    libActon.installHeadersDirectory(b.path("builtin"), "builtin", .{});

    // TODO: We should install out/types/*.h with installHeadersDirectory, but
    // it's not working, we get cache issue where out-of-date files are being
    // used. It works the first time but changes to the headers are often not
    // picked up. Iterating and installing each file separately seems to work.
    // Rather surprisingly, I don't see the same issue with the header files
    // from builtin above, but if errors were to occur, we could do the same
    // for those files as well. Obviously, this is not ideal and we should
    // investigate further, find the root cause and address it.
    libActon.installHeadersDirectory(b.path("out/types"), "out/types", .{});

    var hiter_dir = b.root.openDir(io, "out/types/", .{ .iterate = true }) catch unreachable;
    var hwalker = hiter_dir.walk(b.allocator) catch unreachable;
    defer hwalker.deinit(io);

    // Find all .h files
    while (true) {
        const next_result = hwalker.next(io) catch unreachable;
        if (next_result) |entry| {
            if (entry.kind == .file) {
                if (std.mem.endsWith(u8, entry.basename, ".h")) {
                    const file_path = std.fs.path.join(b.allocator, &.{ "out/types", entry.path }) catch unreachable;
                    libActon.installHeader(b.path(file_path), file_path);
                }
            }
        } else {
            break;
        }
    }


    libActon.installHeader(b.path("rts/common.h"), "rts/common.h");
    libActon.installHeader(b.path("rts/q.h"), "rts/q.h");
    libActon.installHeader(b.path("rts/rts.h"), "rts/rts.h");
    libActon.installHeader(b.path("rts/log.h"), "rts/log.h");
    libActon.installHeader(b.path("rts/perf.h"), "rts/perf.h");
    libActon.installHeader(b.path("rts/wbar.h"), "rts/wbar.h");

    libActon.root_module.addIncludePath(b.path("."));
    libActon.root_module.addIncludePath(dep_libtlsuv.path("include"));
    libActon.root_module.addIncludePath(gc_config_files.getDirectory());
    libActon.root_module.addObject(gc_config);
    libActon.installHeader(gc_config_h, "acton_gc_config.h");

    if (use_db) {
        const libactondb_dep = b.dependency("actondb", .{
            .target = target,
            .optimize = optimize,
            .debug_all = debug_all,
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
        });
        libActon.root_module.linkLibrary(libactondb_dep.artifact("ActonDB"));
    }

    libActon.root_module.linkLibrary(dep_libbsdnt.artifact("bsdnt"));
    libActon.root_module.linkLibrary(libgc);
    libActon.root_module.linkLibrary(dep_libmbedtls.artifact("mbedcrypto"));
    libActon.root_module.linkLibrary(dep_libmbedtls.artifact("mbedtls"));
    libActon.root_module.linkLibrary(dep_libmbedtls.artifact("mbedx509"));
    libActon.root_module.linkLibrary(dep_libnetstring.artifact("netstring"));
    libActon.root_module.linkLibrary(dep_libprotobuf_c.artifact("protobuf-c")); // TODO: remove, once telemetrify/prw is fixed
    libActon.root_module.linkLibrary(dep_libtlsuv.artifact("tlsuv"));
    libActon.root_module.linkLibrary(dep_libutf8proc.artifact("utf8proc"));
    libActon.root_module.linkLibrary(dep_libuv.artifact("uv"));
    libActon.root_module.linkLibrary(dep_libyyjson.artifact("yyjson"));

    libActon.installLibraryHeaders(dep_libbsdnt.artifact("bsdnt"));
    libActon.installLibraryHeaders(libgc);
    libActon.installLibraryHeaders(dep_libprotobuf_c.artifact("protobuf-c")); // TODO: remove, once telemetrify/prw is fixed
    libActon.installLibraryHeaders(dep_libutf8proc.artifact("utf8proc"));
    libActon.installLibraryHeaders(dep_libuv.artifact("uv"));

    libActon.root_module.link_libc = true;
    if (zig_codegen) {
        const decls = codegen.addDeclarations(b, libActon, b.path("."), decl_files.items, .empty, acton_zig, target, optimize, optimize);
        codegen.addSources(b, libActon, zig_files, b.path("."), decls, target, optimize);
    }
    if (shared) {
        // The program defines $ROOTINIT and $ROOT.
        libActon.linker_allow_shlib_undefined = true;
        // The handlers of undefined behaviour, for the C code of programs
        libActon.bundle_ubsan_rt = true;
        var modules: std.array_hash_map.Auto(*std.Build.Module, *std.Build.Module) = .empty;
        libActon.root_module = sharedModule(b, libActon.root_module, &modules);
    }
    b.installArtifact(libActon);

    const base_tests = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("tests.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    if (enable_lto) base_tests.lto = .thin;
    base_tests.root_module.addOptions("acton_gc_config", gc_options);
    base_tests.root_module.addIncludePath(b.path("."));
    base_tests.root_module.addIncludePath(gc_config_files.getDirectory());
    base_tests.root_module.linkLibrary(dep_libbsdnt.artifact("bsdnt"));
    base_tests.root_module.linkLibrary(libgc);
    base_tests.root_module.link_libc = true;
    const run_base_tests = b.addRunArtifact(base_tests);
    const test_step = b.step("test", "Run tests");
    test_step.dependOn(&run_base_tests.step);
}

// A copy of a module for the shared library: compiled as position independent
// code, and with the modules of its static libraries as imports in place of
// the libraries. The linker takes from a static library only what the shared
// library itself uses, but a C extension can call any function of the C
// libraries of base. The static libraries keep their own modules.
fn sharedModule(b: *std.Build, source: *std.Build.Module, modules: *std.array_hash_map.Auto(*std.Build.Module, *std.Build.Module)) *std.Build.Module {
    if (modules.get(source)) |module| return module;
    const module = b.allocator.create(std.Build.Module) catch @panic("OOM");
    module.init(source.owner, .{ .existing = source });
    module.pic = true;
    module.import_table = .empty;
    module.include_dirs = .empty;
    module.link_objects = .empty;
    modules.put(b.allocator, source, module) catch @panic("OOM");
    for (source.include_dirs.items) |dir| {
        // Only the headers, or zig would build the static library too.
        module.include_dirs.append(b.allocator, switch (dir) {
            .other_step => |lib| .{ .path = lib.getEmittedIncludeTree() },
            else => dir,
        }) catch @panic("OOM");
    }
    for (source.import_table.keys(), source.import_table.values()) |name, imported| {
        module.addImport(name, sharedModule(b, imported, modules));
    }
    for (source.link_objects.items, 0..) |object, i| {
        if (object == .other_step and object.other_step.kind == .lib) {
            module.addImport(b.fmt("linked_{d}", .{i}), sharedModule(b, object.other_step.root_module, modules));
        } else {
            // An object is linked whole, and Zig compiles a Zig module only
            // when another imports it: an object stays an object, compiled
            // as position independent code.
            if (object == .other_step) object.other_step.root_module.pic = true;
            module.link_objects.append(b.allocator, object) catch @panic("OOM");
        }
    }
    return module;
}

pub fn gcModeGenerational(mode: []const u8) bool {
    if (std.mem.eql(u8, mode, "generational")) return true;
    if (!std.mem.eql(u8, mode, "ordinary")) {
        std.log.err("gc_mode must be ordinary or generational", .{});
        std.process.exit(1);
    }
    return false;
}

// The collector's GC_TINY_FREELISTS for gc_thread_local_size_limit (0 keeps
// the default): one thread-local free list per granule of two pointers, from
// the list of empty objects up to the limit.
pub fn gcTinyFreelists(t: std.Target, size_limit: u32) u32 {
    if (size_limit == 0) return 0;
    return size_limit / (2 * (t.ptrBitWidth() / 8)) + 1;
}

// The collector's THREAD_FREELISTS_KINDS, the number of kinds from 0 up that
// have thread-local free lists: the predefined kinds 0 to 3, the class kind
// 4 and the count kinds 5 to 11, which the RTS makes in that order right
// after GC_INIT (base/rts/common.c checks the count). Without threads the
// collector has no thread-local free lists, and 0 keeps its default.
pub fn gcThreadFreelistsKinds(enable_threads: bool) u32 {
    return if (enable_threads) 12 else 0;
}

// The collector's GC_TL_CLIENT_KIND: kind 4, the first kind that the RTS
// makes, which GC_malloc_client_kind allocates with the kind as a constant,
// as GC_malloc allocates the normal kind. GC_malloc_client_kind1 to
// GC_malloc_client_kind7 allocate the kinds after it in the same way, the
// count kinds 5 to 11 (base/rts/common.c checks them).
pub const gc_tl_client_kind: u32 = 4;

// The collector's extra C flags. On Windows, CONSOLE_LOG makes the collector
// write its log, its warnings and the message of a fatal error to stderr, as on
// the other systems, instead of to a file named after the executable, and
// NO_MSGBOX_ON_ERROR makes a fatal error print its message without a message
// box that waits for a click.
pub fn gcCflagsExtra(t: std.Target) []const u8 {
    if (t.os.tag != .windows) return "";
    return "-DCONSOLE_LOG -DNO_MSGBOX_ON_ERROR";
}
