// env.rts: the methods of EnvRTS, which read the collector, the process and
// the worker threads of the run time system, and the worker monitor actor.
//
// __builtin__.h, which the compiler generates from __builtin__.act, declares
// what this file exports. ../c_checks.zig checks the mirrors of the
// collector, libuv and RTS structs against their headers.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");
const int = @import("int.zig");
const float = @import("float.zig");
const boolean = @import("bool.zig");
const tuple = @import("tuple.zig");
const function = @import("function.zig");

const Word = common.Word;
const Str = common.Str;
const Tuple = common.Tuple;
const List = common.List;
const Hashable = common.Hashable;
const Cont = function.Cont;
const R = function.R;
const NoneType = common.Opaque("struct B_NoneType");
const EnvRTS = common.Opaque("struct B_EnvRTS");
const Dict = common.Opaque("struct B_dict");
const DictBase = common.Opaque("struct B_dict_base");
const ListBase = common.Opaque("struct B_list_base");
const Loop = common.Opaque("uv_loop_t");
const Handle = common.Opaque("uv_handle_t");

// ACTON_GC_THREADS in acton_gc_config.h: whether the collector has threads
const gc_threads = !builtin.cpu.arch.isWasm();

// The values of C constants
pub const c_values = .{
    .{ "ACTON_GC_THREADS", @intFromBool(gc_threads) },
    .{ "GC_TIME_UNLIMITED", time_unlimited },
    .{ "GC_VDB_NONE", vdb_none },
    .{ "GC_VDB_MPROTECT", backends[0].flag },
    .{ "GC_VDB_MANUAL", backends[1].flag },
    .{ "GC_VDB_DEFAULT", backends[2].flag },
    .{ "GC_VDB_GWW", backends[3].flag },
    .{ "GC_VDB_PROC", backends[4].flag },
    .{ "GC_VDB_SOFT", backends[5].flag },
    .{ "GC_VDB_UFFDWP", backends[6].flag },
    .{ "UV_TCP", uv_tcp },
    .{ "sizeof(struct B_dict)", @sizeOf(DictStruct) },
    .{ "ACTON_GC_KIND(struct B_dict, B_dictG_GCFIELDS)", @intFromEnum(common.kindOf(DictStruct)) },
} ++ dir.c_values;

// What this file uses of C
pub const c = struct {
    pub extern fn GC_gcollect() void;
    pub extern fn GC_enable() void;
    pub extern fn GC_disable() void;
    pub extern fn GC_start_performance_measurement() void;
    pub extern fn GC_call_with_reader_lock(f: *const fn (?*anyopaque) callconv(.c) ?*anyopaque, data: ?*anyopaque, release: c_int) ?*anyopaque;
    pub extern fn GC_get_prof_stats(stats: *ProfStats, size: usize) usize;
    pub extern fn GC_get_prof_stats_unsafe(stats: *ProfStats, size: usize) usize;
    pub extern fn GC_get_time_limit_tv() Timeval;
    pub extern fn GC_get_actual_vdb() c_uint;
    pub extern fn GC_get_supported_vdbs() c_uint;
    pub extern fn GC_is_incremental_mode() c_int;
    pub extern fn GC_get_free_space_divisor() usize;
    pub extern fn GC_get_full_freq() c_int;
    pub extern fn GC_get_heap_growth_divisor() usize;
    pub extern fn GC_get_alloc_budget_percent() usize;
    pub extern fn GC_get_memory_limit() usize;
    pub extern fn GC_get_heap_ceiling_percent() usize;
    pub extern fn GC_get_realloc_no_free() c_int;
    pub extern fn GC_get_no_thread_local_warmup() c_int;
    pub extern fn GC_get_tl_refill_max() c_uint;
    pub extern fn GC_get_bytes_per_marker() usize;
    pub extern fn GC_get_full_gc_total_time() c_ulong;
    pub extern fn GC_get_stopped_mark_total_time() c_ulong;
    pub extern fn acton_gc_get_page_hash_table_log2() c_uint;
    pub extern fn acton_gc_get_block_size() c_uint;
    pub extern fn acton_gc_get_end_padding() c_int;
    pub extern fn acton_gc_get_thread_local_size_limit() c_uint;
    pub extern fn acton_gc_get_mark_range_stealing() c_int;
    pub extern fn acton_gc_get_mark_bits() c_int;
    pub extern fn acton_gc_get_initial_mark_stack_size() c_ulong;

    pub extern fn uv_resident_set_memory(rss: *usize) c_int;
    pub extern fn uv_getrusage(usage: *Rusage) c_int;
    pub extern fn uv_os_uname(system: *Utsname) c_int;
    pub extern fn uv_cpu_info(cpus: *?[*]CpuInfo, count: *c_int) c_int;
    pub extern fn uv_free_cpu_info(cpus: ?[*]CpuInfo, count: c_int) void;
    pub extern fn uv_sleep(msec: c_uint) void;
    pub extern fn uv_walk(loop: *Loop, cb: *const fn (*Handle, ?*anyopaque) callconv(.c) void, arg: ?*anyopaque) void;
    pub extern fn uv_handle_get_type(handle: *const Handle) c_uint;
    pub extern fn uv_handle_type_name(t: c_uint) [*:0]const u8;
    pub extern fn uv_handle_get_data(handle: *const Handle) ?*anyopaque;
    pub extern fn uv_is_closing(handle: *const Handle) c_int;

    pub extern fn get_uv_loop() *Loop;
    pub extern fn set_actor_affinity(wthread_id: c_int) void;
    pub extern fn rts_perf_read(sample: *PerfSample) void;
    pub extern fn rts_perf_peak_rss(bytes: *u64) bool;
    pub extern fn rts_perf_backend() [*:0]const u8;
    pub extern fn rts_perf_scope() [*:0]const u8;
    pub extern fn rts_perf_status() [*:0]const u8;
    pub extern var num_wthreads: i64;
    // The first of the MAX_WTHREADS entries of the array
    pub extern var wt_stats: WtStat;
    pub extern var WT_State_name: [4][*:0]const u8;
    pub extern var record_waits: bool;

    pub extern var B_HashableD_strG_witness: *Hashable;
    pub extern var B_HashableD_u64G_witness: *Hashable;
    pub extern var B_HashableD_intG_witness: *Hashable;
    pub extern var B_dictG_methods: common.Class;
    pub extern fn B_dictD___init__(d: *Dict, hashwit: *Hashable, wit: ?*common.Iterable, iterable: Word) ?*NoneType;
    pub extern fn B_dict_base_setitem(d: *DictBase, key: Word, value: Word) ?*NoneType;
    pub extern fn B_listG_new(wit: ?*common.Iterable, iterable: Word) *List;
    pub extern fn B_list_base_append(lst: *ListBase, elem: Word) ?*NoneType;
    pub extern fn actStrFromCString(s: [*:0]const u8) *Str;
    pub extern fn actStrFromCStringCopy(s: [*:0]const u8) *Str;
};

fn str(s: [*:0]const u8) Word {
    return c.actStrFromCString(s);
}

fn u64Box(x: anytype) Word {
    return int.boxed(@as(u64, x));
}

// struct B_dict, as dict.zig has it
const DictStruct = @import("dict.zig").Dict;

// A new empty dict, made as $NEW(B_dict, hashwit, NULL, NULL) makes it, in
// memory of the kind of a dict
fn newDict(hashwit: *Hashable) *Dict {
    const d: *Dict = @ptrCast(common.cleared(DictStruct, common.kindOf(DictStruct), &c.B_dictG_methods));
    _ = c.B_dictD___init__(d, hashwit, null, null);
    return d;
}

fn setItem(d: *Dict, key: Word, value: Word) void {
    _ = c.B_dict_base_setitem(@ptrCast(d), key, value);
}

// The collector /////////////////////////////////////////////////////////////

fn gc(_: *EnvRTS) callconv(.c) ?*NoneType {
    c.GC_gcollect();
    return null;
}

fn enableGc(_: *EnvRTS) callconv(.c) ?*NoneType {
    c.GC_enable();
    return null;
}

fn disableGc(_: *EnvRTS) callconv(.c) ?*NoneType {
    c.GC_disable();
    return null;
}

fn startGcPerformanceMeasurement(_: *EnvRTS) callconv(.c) ?*NoneType {
    c.GC_start_performance_measurement();
    return null;
}

// The start of struct GC_prof_stats_s in gc.h: the collector fills as much
// of the struct as the size it is given
pub const ProfStats = extern struct {
    heapsize_full: usize,
    free_bytes_full: usize,
    unmapped_bytes: usize,
    bytes_allocd_since_gc: usize,
    allocd_bytes_before_gc: usize,
    non_gc_bytes: usize,
    gc_no: usize,
    markers_m1: usize,

    pub const c_start = "struct GC_prof_stats_s";
};

// struct GC_timeval_s in gc.h
pub const Timeval = extern struct {
    tv_ms: c_ulong,
    tv_nsec: c_ulong,

    pub const c_name = "struct GC_timeval_s";
};

const time_unlimited = 999999;
const vdb_none = 0;

fn readStats(stats: *ProfStats) void {
    if (gc_threads)
        _ = c.GC_get_prof_stats_unsafe(stats, @sizeOf(ProfStats))
    else
        _ = c.GC_get_prof_stats(stats, @sizeOf(ProfStats));
}

// Run read with data under the reader lock of the collector, which a
// collector without threads does not have
fn withReaderLock(comptime read: fn (?*anyopaque) callconv(.c) ?*anyopaque, data: *anyopaque) void {
    if (gc_threads)
        _ = c.GC_call_with_reader_lock(read, data, 0)
    else
        _ = read(data);
}

const GcInfo = struct {
    stats: ProfStats,
    time_limit: Timeval,
    backend: c_uint,
    supported_backends: c_uint,
    incremental: c_int,
    free_space_divisor: usize,
    full_frequency: c_int,
    heap_growth_divisor: usize,
    alloc_budget_percent: usize,
    memory_limit: usize,
    heap_ceiling_percent: usize,
    realloc_no_free: c_int,
    no_thread_local_warmup: c_int,
    tl_refill_max: c_uint,
};

fn readGcInfo(data: ?*anyopaque) callconv(.c) ?*anyopaque {
    const info: *GcInfo = @ptrCast(@alignCast(data.?));
    readStats(&info.stats);
    info.time_limit = c.GC_get_time_limit_tv();
    info.backend = c.GC_get_actual_vdb();
    info.supported_backends = c.GC_get_supported_vdbs();
    info.incremental = c.GC_is_incremental_mode();
    info.free_space_divisor = c.GC_get_free_space_divisor();
    info.full_frequency = c.GC_get_full_freq();
    info.heap_growth_divisor = c.GC_get_heap_growth_divisor();
    info.alloc_budget_percent = c.GC_get_alloc_budget_percent();
    info.memory_limit = c.GC_get_memory_limit();
    info.heap_ceiling_percent = c.GC_get_heap_ceiling_percent();
    info.realloc_no_free = c.GC_get_realloc_no_free();
    info.no_thread_local_warmup = c.GC_get_no_thread_local_warmup();
    info.tl_refill_max = c.GC_get_tl_refill_max();
    return null;
}

// The dirty bit backends of the collector, GC_VDB_* in gc.h
const Backend = struct { flag: c_uint, name: [*:0]const u8 };
const backends = [_]Backend{
    .{ .flag = 0x1, .name = "mprotect" },
    .{ .flag = 0x2, .name = "manual" },
    .{ .flag = 0x4, .name = "default" },
    .{ .flag = 0x8, .name = "get_write_watch" },
    .{ .flag = 0x20, .name = "proc" },
    .{ .flag = 0x40, .name = "soft_dirty" },
    .{ .flag = 0x80, .name = "userfaultfd" },
};

fn gcInfo(_: *EnvRTS) callconv(.c) *Tuple {
    var info: GcInfo = undefined;
    withReaderLock(readGcInfo, &info);
    // The getter takes the allocator lock itself.
    const bytes_per_marker = c.GC_get_bytes_per_marker();

    // Construct Acton values only after releasing the collector lock.
    // The collector's incremental mode is generational mode, whether the
    // collector marks each collection in steps or in one stop.
    const mode: [*:0]const u8 = if (info.incremental != 0) "generational" else "ordinary";
    var backend: [*:0]const u8 = if (info.backend == vdb_none) "none" else "unknown";
    const supported = c.B_listG_new(null, null);
    for (backends) |b| {
        if (info.backend == b.flag) backend = b.name;
        if (info.supported_backends & b.flag != 0)
            _ = c.B_list_base_append(@ptrCast(supported), str(b.name));
    }
    // The warm-up and refill settings have no effect without thread-local
    // allocation, which a zero limit tells.
    const thread_local_size_limit = c.acton_gc_get_thread_local_size_limit();
    const thread_local = thread_local_size_limit != 0;
    const pause_target: Word = if (info.incremental != 0 and info.time_limit.tv_ms != time_unlimited)
        float.box(@as(f64, @floatFromInt(info.time_limit.tv_ms)) + @as(f64, @floatFromInt(info.time_limit.tv_nsec)) / 1000000.0)
    else
        null;

    return tuple.make(&.{
        str(mode),
        str(backend),
        supported,
        u64Box(c.acton_gc_get_page_hash_table_log2()),
        u64Box(c.acton_gc_get_block_size()),
        boolean.box(c.acton_gc_get_end_padding() != 0),
        u64Box(thread_local_size_limit),
        boolean.box(thread_local and info.no_thread_local_warmup != 0),
        u64Box(if (thread_local) info.tl_refill_max else 0),
        boolean.box(info.realloc_no_free != 0),
        u64Box(info.stats.markers_m1 +% 1),
        u64Box(bytes_per_marker),
        boolean.box(c.acton_gc_get_mark_range_stealing() != 0),
        boolean.box(c.acton_gc_get_mark_bits() != 0),
        u64Box(c.acton_gc_get_initial_mark_stack_size()),
        pause_target,
        u64Box(info.free_space_divisor),
        u64Box(@as(u64, @bitCast(@as(i64, info.full_frequency)))),
        u64Box(info.heap_growth_divisor),
        u64Box(info.alloc_budget_percent),
        u64Box(info.memory_limit),
        u64Box(info.heap_ceiling_percent),
    });
}

const GcStats = struct {
    heap: ProfStats,
    total_ms: u64,
    mark_ms: u64,
};

fn readGcStats(data: ?*anyopaque) callconv(.c) ?*anyopaque {
    const stats: *GcStats = @ptrCast(@alignCast(data.?));
    readStats(&stats.heap);
    stats.total_ms = c.GC_get_full_gc_total_time();
    stats.mark_ms = c.GC_get_stopped_mark_total_time();
    return null;
}

fn gcStats(_: *EnvRTS) callconv(.c) *Tuple {
    var stats: GcStats = undefined;
    withReaderLock(readGcStats, &stats);
    const heap = &stats.heap;
    return tuple.make(&.{
        u64Box(heap.heapsize_full),
        u64Box(heap.free_bytes_full),
        u64Box(heap.unmapped_bytes),
        u64Box(heap.heapsize_full -% heap.free_bytes_full),
        u64Box(heap.allocd_bytes_before_gc +% heap.bytes_allocd_since_gc),
        u64Box(heap.bytes_allocd_since_gc),
        u64Box(stats.total_ms),
        u64Box(stats.mark_ms),
        u64Box(stats.total_ms -% stats.mark_ms),
    });
}

// The process ///////////////////////////////////////////////////////////////

// uv_timeval_t in uv.h
pub const UvTimeval = extern struct {
    tv_sec: c_long,
    tv_usec: c_long,

    pub const c_name = "uv_timeval_t";
};

// uv_rusage_t in uv.h
pub const Rusage = extern struct {
    ru_utime: UvTimeval,
    ru_stime: UvTimeval,
    rest: [14]u64,

    pub const c_name = "uv_rusage_t";
    pub const c_fields = .{ .rest = [_][]const u8{ "ru_maxrss", "ru_ixrss", "ru_idrss", "ru_isrss", "ru_minflt", "ru_majflt", "ru_nswap", "ru_inblock", "ru_oublock", "ru_msgsnd", "ru_msgrcv", "ru_nsignals", "ru_nvcsw", "ru_nivcsw" } };
};

// Nanoseconds of a time of uv_getrusage, in the unsigned arithmetic of C
fn nanoseconds(t: UvTimeval) u64 {
    const sec: u64 = @bitCast(@as(i64, t.tv_sec));
    const usec: u64 = @bitCast(@as(i64, t.tv_usec));
    return sec *% 1000000000 +% usec *% 1000;
}

fn processStats(_: *EnvRTS) callconv(.c) *Tuple {
    var rss: usize = undefined;
    var peak: u64 = undefined;
    const resident: Word = if (c.uv_resident_set_memory(&rss) == 0) u64Box(rss) else null;
    const peak_rss: Word = if (c.rts_perf_peak_rss(&peak)) u64Box(peak) else null;
    var usage: Rusage = undefined;
    const available = c.uv_getrusage(&usage) == 0;
    return tuple.make(&.{
        resident,
        peak_rss,
        if (available) u64Box(nanoseconds(usage.ru_utime)) else null,
        if (available) u64Box(nanoseconds(usage.ru_stime)) else null,
    });
}

// Counting the open file descriptors: the directory with an entry for each,
// or on Windows the handles of the process
const dir = switch (builtin.os.tag) {
    .windows => struct {
        const windows = std.os.windows;

        extern "kernel32" fn GetProcessHandleCount(process: windows.HANDLE, count: *windows.DWORD) callconv(.winapi) c_int;

        const c_values = .{};

        fn countOpenFds(count: *u64) bool {
            var handles: windows.DWORD = undefined;
            if (GetProcessHandleCount(windows.GetCurrentProcess(), &handles) == 0)
                return false;
            count.* = handles;
            return true;
        }
    },
    else => struct {
        const Dir = common.Opaque("DIR");
        const darwin = builtin.os.tag.isDarwin();
        // On x86_64 the libc of macOS has opendir and readdir for the struct
        // dirent of 64-bit inode numbers under these names, as dirent.h
        // declares them
        const suffix = if (darwin and builtin.cpu.arch == .x86_64) "$INODE64" else "";
        const opendir = @extern(*const fn ([*:0]const u8) callconv(.c) ?*Dir, .{ .name = "opendir" ++ suffix });
        const readdir = @extern(*const fn (*Dir) callconv(.c) ?*Dirent, .{ .name = "readdir" ++ suffix });
        extern fn closedir(d: *Dir) c_int;
        extern fn dirfd(d: *Dir) c_int;
        extern fn atoi(s: [*:0]const u8) c_int;
        extern fn getdtablesize() c_int;
        const errno = if (darwin) struct {
            extern fn __error() *c_int;
        }.__error else struct {
            extern fn __errno_location() *c_int;
        }.__errno_location;

        // Where the name starts in struct dirent
        const name_offset = if (darwin) 21 else 19;
        const Dirent = opaque {
            fn name(e: *Dirent) [*:0]const u8 {
                return @ptrCast(@as([*]u8, @ptrCast(e)) + name_offset);
            }
        };
        const c_values = .{
            .{ "offsetof(struct dirent, d_name)", name_offset },
        };

        const fd_dir = if (builtin.os.tag == .linux) "/proc/self/fd" else "/dev/fd";

        // Leave out the descriptor that the listing itself uses
        fn countOpenFds(count: *u64) bool {
            const d = opendir(fd_dir) orelse return false;
            const own = dirfd(d);
            var n: u64 = 0;
            errno().* = 0;
            while (readdir(d)) |entry| {
                const name = entry.name();
                if (name[0] != '.' and atoi(name) != own)
                    n += 1;
            }
            const listed = errno().* == 0;
            _ = closedir(d);
            count.* = n;
            return listed;
        }
    },
};

fn fdStats(_: *EnvRTS) callconv(.c) *Tuple {
    var fds: u64 = undefined;
    const count: Word = if (dir.countOpenFds(&fds)) u64Box(fds) else null;
    // getdtablesize gives the limit the kernel enforces. On macOS that is the
    // soft RLIMIT_NOFILE capped at kern.maxfilesperproc, while getrlimit
    // reports the soft limit without the cap.
    const limit: Word = if (builtin.os.tag == .windows)
        null
    else
        u64Box(@as(u64, @bitCast(@as(i64, dir.getdtablesize()))));
    return tuple.make(&.{ count, limit });
}

// struct rts_perf_sample in rts/perf.h
pub const PerfSample = extern struct {
    cpu_available: bool,
    hardware_available: bool,
    user_ns: u64,
    system_ns: u64,
    instructions: u64,
    cycles: u64,
    instructions_enabled: u64,
    instructions_running: u64,
    cycles_enabled: u64,
    cycles_running: u64,

    pub const c_name = "struct rts_perf_sample";
};

fn perfStats(_: *EnvRTS) callconv(.c) *Tuple {
    var s: PerfSample = undefined;
    c.rts_perf_read(&s);
    return tuple.make(&.{
        if (s.cpu_available) u64Box(s.user_ns) else null,
        if (s.cpu_available) u64Box(s.system_ns) else null,
        if (s.hardware_available) u64Box(s.instructions) else null,
        if (s.hardware_available) u64Box(s.cycles) else null,
        u64Box(s.instructions_enabled),
        u64Box(s.instructions_running),
        u64Box(s.cycles_enabled),
        u64Box(s.cycles_running),
    });
}

// uv_utsname_t in uv.h
pub const Utsname = extern struct {
    sysname: [256]u8,
    release: [256]u8,
    version: [256]u8,
    machine: [256]u8,

    pub const c_name = "uv_utsname_t";
};

// The start of uv_cpu_info_t in uv.h
pub const CpuInfo = extern struct {
    model: [*:0]const u8,

    pub const c_start = "uv_cpu_info_t";
};

fn perfInfo(_: *EnvRTS) callconv(.c) *Dict {
    const info = newDict(c.B_HashableD_strG_witness);
    setItem(info, str("version"), str("1"));
    setItem(info, str("backend"), str(c.rts_perf_backend()));
    setItem(info, str("scope"), str(c.rts_perf_scope()));
    setItem(info, str("status"), str(c.rts_perf_status()));
    var system: Utsname = undefined;
    if (c.uv_os_uname(&system) == 0) {
        setItem(info, str("os"), c.actStrFromCStringCopy(@ptrCast(&system.sysname)));
        setItem(info, str("release"), c.actStrFromCStringCopy(@ptrCast(&system.release)));
        setItem(info, str("arch"), c.actStrFromCStringCopy(@ptrCast(&system.machine)));
    }
    var cpus: ?[*]CpuInfo = null;
    var count: c_int = 0;
    if (c.uv_cpu_info(&cpus, &count) == 0) {
        if (count > 0)
            setItem(info, str("cpu"), c.actStrFromCStringCopy(cpus.?[0].model));
        c.uv_free_cpu_info(cpus, count);
    }
    return info;
}

// struct timespec of time.h
pub const Timespec = extern struct {
    tv_sec: i64,
    tv_nsec: c_long,

    pub const c_name = "struct timespec";
};

extern fn nanosleep(req: *const Timespec, rem: ?*Timespec) c_int;

// Sleep in the calling worker thread
fn sleep(_: *EnvRTS, sleep_time: f64) callconv(.c) ?*NoneType {
    const st = sleep_time;
    var ts: Timespec = .{ .tv_sec = @as(c_int, @intFromFloat(st)), .tv_nsec = 0 };
    ts.tv_nsec = @intFromFloat((st - @as(f64, @as(f32, @floatFromInt(ts.tv_sec)))) * 1e9);

    // Handle overflow of nanoseconds into seconds
    if (ts.tv_nsec >= 1000000000) {
        ts.tv_sec += 1;
        ts.tv_nsec -= 1000000000;
    }

    // Use high precision nanosleep where available, otherwise fall back to
    // uv_sleep, of millisecond granularity
    if (builtin.os.tag == .linux or builtin.os.tag.isDarwin()) {
        // nanosleep returns early on a signal, with the time it did not
        // sleep in its second argument: sleep that until it completes
        while (nanosleep(&ts, &ts) != 0) {}
    } else {
        const ms = @as(u64, @bitCast(ts.tv_sec)) *% 1000 +% @as(u64, @bitCast(@as(i64, ts.tv_nsec))) / 1000000;
        c.uv_sleep(@truncate(ms));
    }
    return null;
}

// The handles of the libuv loop of the calling worker, by address, with the
// name of their type and for a TCP handle the actor that owns it
fn walkHandle(handle: *Handle, arg: ?*anyopaque) callconv(.c) void {
    const d: *Dict = @ptrCast(@alignCast(arg.?));
    const t = c.uv_handle_get_type(handle);
    // A closing handle has no actor, and its data may hold the cell of
    // io_close
    const actor: usize = if (t == uv_tcp and c.uv_is_closing(handle) == 0)
        @intFromPtr(c.uv_handle_get_data(handle))
    else
        0;
    setItem(d, u64Box(@intFromPtr(handle)), tuple.make(&.{ str(c.uv_handle_type_name(t)), u64Box(actor) }));
}

const uv_tcp = 12;

fn rtsIoHandles() callconv(.c) *Dict {
    const d = newDict(c.B_HashableD_u64G_witness);
    c.uv_walk(c.get_uv_loop(), walkHandle, d);
    return d;
}

// The workers ///////////////////////////////////////////////////////////////

// struct wt_stat in rts/rts.h, each of which has cache lines of its own
pub const WtStat = extern struct {
    idx: c_uint align(128),
    key: [10]u8,
    state: c_uint,
    stack_size: u64,
    sleeps: u64,
    conts_count: u64,
    conts_sum: u64,
    conts_100ns: u64,
    conts_1us: u64,
    conts_10us: u64,
    conts_100us: u64,
    conts_1ms: u64,
    conts_10ms: u64,
    conts_100ms: u64,
    conts_1s: u64,
    conts_10s: u64,
    conts_100s: u64,
    conts_inf: u64,
    bkeep_count: u64,
    bkeep_sum: u64,
    bkeep_100ns: u64,
    bkeep_1us: u64,
    bkeep_10us: u64,
    bkeep_100us: u64,
    bkeep_1ms: u64,
    bkeep_10ms: u64,
    bkeep_100ms: u64,
    bkeep_1s: u64,
    bkeep_10s: u64,
    bkeep_100s: u64,
    bkeep_inf: u64,
    wait_count: u64,
    wait_sum: u64,
    wait_max: u64,
    wait_1us: u64,
    wait_10us: u64,
    wait_100us: u64,
    wait_1ms: u64,
    wait_10ms: u64,
    wait_100ms: u64,
    wait_1s: u64,
    wait_inf: u64,
    steal_ops: u64,
    steal_actors: u64,
    balance_ops: u64,
    balance_actors: u64,
    balance_looks: u64,
    balance_young: u64,
    balance_stale: u64,

    pub const c_name = "struct wt_stat";
};

// The entry of worker i, from 0, the main thread, to num_wthreads
fn workerStat(i: usize) *WtStat {
    const entries: [*]WtStat = @ptrCast(&c.wt_stats);
    return &entries[i];
}

// A field that the workers write, read as WT_STAT_GET in rts/rts.h reads it
fn statGet(s: *WtStat, comptime field: []const u8) @FieldType(WtStat, field) {
    return @atomicLoad(@FieldType(WtStat, field), &@field(s, field), .monotonic);
}

fn workerInfo(_: *EnvRTS) callconv(.c) *Dict {
    const res = newDict(c.B_HashableD_intG_witness);
    var i: i64 = 0;
    while (i <= c.num_wthreads) : (i += 1) {
        const name: Word = if (i == 0) str("main") else common.c.@"$FORMAT"("Worker %lld", @as(c_longlong, i));
        const size = statGet(workerStat(@intCast(i)), "stack_size");
        setItem(res, int.boxed(i), tuple.make(&.{ name, if (size != 0) u64Box(size) else null }));
    }
    return res;
}

// The counters of struct wt_stat that worker_stats gives, in its order
const counters = std.meta.fieldNames(WtStat)[4..];

fn workerStats(_: *EnvRTS) callconv(.c) *Dict {
    const res = newDict(c.B_HashableD_intG_witness);
    var i: i64 = 0;
    while (i <= c.num_wthreads) : (i += 1) {
        const s = workerStat(@intCast(i));
        var values: [2 + counters.len]Word = undefined;
        values[0] = str(c.WT_State_name[statGet(s, "state")]);
        values[1] = boolean.box(c.record_waits);
        inline for (counters, 0..) |name, k| values[2 + k] = u64Box(statGet(s, name));
        setItem(res, int.boxed(i), tuple.make(&values));
    }
    return res;
}

// The start of struct B__RTSWorkerMonitor, which __builtin__.h generates: the
// fields of an actor, then those of the worker monitor
pub const WorkerMonitor = extern struct {
    class: *anyopaque,
    next: ?*anyopaque,
    msg: ?*anyopaque,
    msg_tail: ?*anyopaque,
    // $Lock
    msg_lock: u8,
    affinity: i64,
    outgoing: ?*anyopaque,
    newborns: ?*anyopaque,
    waitsfor: ?*anyopaque,
    consume_hd: i64,
    catcher: ?*anyopaque,
    globkey: i64,
    wthread_id: i64,

    pub const c_name = "struct B__RTSWorkerMonitor";
    pub const c_fields = .{
        .next = "$next",
        .msg = "$msg",
        .msg_tail = "$msg_tail",
        .msg_lock = "$msg_lock",
        .affinity = "$affinity",
        .outgoing = "$outgoing",
        .newborns = "$newborns",
        .waitsfor = "$waitsfor",
        .consume_hd = "$consume_hd",
        .catcher = "$catcher",
        .globkey = "$globkey",
    };
};

// Pin the worker monitor to its worker
fn workerMonitorInit(self: *WorkerMonitor, cont: ?*Cont) callconv(.c) R {
    c.set_actor_affinity(@truncate(self.wthread_id));
    return R.proceed(cont, null);
}

// What this file exports
pub const c_exports = .{
    .{ "B_EnvRTSD_gc", &gc },
    .{ "B_EnvRTSD_enable_gc", &enableGc },
    .{ "B_EnvRTSD_disable_gc", &disableGc },
    .{ "B_EnvRTSD_start_gc_performance_measurement", &startGcPerformanceMeasurement },
    .{ "B_EnvRTSD_gc_info", &gcInfo },
    .{ "B_EnvRTSD_gc_stats", &gcStats },
    .{ "B_EnvRTSD_process_stats", &processStats },
    .{ "B_EnvRTSD_fd_stats", &fdStats },
    .{ "B_EnvRTSD_perf_stats", &perfStats },
    .{ "B_EnvRTSD_perf_info", &perfInfo },
    .{ "B_EnvRTSD_sleep", &sleep },
    .{ "B__rts_io_handles", &rtsIoHandles },
    .{ "B_EnvRTSD_worker_info", &workerInfo },
    .{ "B_EnvRTSD_worker_stats", &workerStats },
    .{ "B__RTSWorkerMonitorD__initG_local", &workerMonitorInit },
};

comptime {
    common.exportAll(c_exports);
}
