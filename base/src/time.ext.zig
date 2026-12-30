// The parts of time.act in Zig: the clocks, the incarnation of the
// monotonic clock, the state of the adjustment of the real clock and the
// calendar time of a time

const std = @import("std");
const builtin = @import("builtin");
const common = @import("../builtin/common.zig");
const int = @import("../builtin/int.zig");
const tuple = @import("../builtin/tuple.zig");

const Str = common.Str;
const Tuple = common.Tuple;

const windows = builtin.os.tag == .windows;

const Loop = common.Opaque("uv_loop_t");
const Timer = common.Opaque("uv_timer_t");
const File = common.Opaque("FILE");

// uv_timespec64_t in uv.h
const Timespec = extern struct {
    sec: i64,
    nsec: i32,

    pub const c_name = "uv_timespec64_t";
    pub const c_fields = .{ .sec = "tv_sec", .nsec = "tv_nsec" };
};

// uv_clock_id in uv.h
const ClockId = enum(c_uint) { monotonic = 0, realtime = 1 };

// UV_TIMER of uv_handle_type in uv.h
const HandleType = enum(c_uint) { timer = 13 };

// The levels of rts/log.h
const log_debug = 1;
const log_warn = 3;

// The date and time fields of struct tm in time.h, all of it on Windows
const TmDate = extern struct {
    sec: c_int,
    min: c_int,
    hour: c_int,
    mday: c_int,
    mon: c_int,
    year: c_int,
    wday: c_int,
    yday: c_int,
    isdst: c_int,

    pub const c_start = "struct tm";
    pub const c_fields = .{
        .sec = "tm_sec",
        .min = "tm_min",
        .hour = "tm_hour",
        .mday = "tm_mday",
        .mon = "tm_mon",
        .year = "tm_year",
        .wday = "tm_wday",
        .yday = "tm_yday",
        .isdst = "tm_isdst",
    };
};

// struct tm in time.h
const Tm = if (windows) TmDate else extern struct {
    date: TmDate,
    gmtoff: c_long,
    zone: ?[*:0]const u8,

    pub const c_name = "struct tm";
    pub const c_fields = .{ .date = "", .gmtoff = "tm_gmtoff", .zone = "tm_zone" };
};

// The start of struct timex in sys/timex.h, the same in Linux and macOS
const Timex = if (windows) void else extern struct {
    modes: c_uint,
    offset: c_long,
    freq: c_long,
    maxerror: c_long,
    esterror: c_long,

    pub const c_start = "struct timex";
    pub const c_fields = .{
        .modes = "modes",
        .offset = "offset",
        .freq = "freq",
        .maxerror = "maxerror",
        .esterror = "esterror",
    };
};

// What differs between the systems
const sys = switch (builtin.os.tag) {
    .windows => struct {
        extern fn _localtime64_s(tm: *Tm, time: *const i64) c_int;

        const c_values = .{};

        fn readClock() void {}

        fn clockData() *Tuple {
            return ints(.{ clock_status, 0, 0 });
        }

        fn localtime(t: i64) *Tuple {
            var tm: Tm = undefined;
            const r = _localtime64_s(&tm, &t);
            if (r != 0) timeError(r);
            return withZone(tm, @constCast(&empty), 0);
        }

        fn gmtime(_: i64) *Tuple {
            return ints(.{ 0, 0, 0, 0, 0, 0, 0, 0, 0 });
        }
    },
    else => struct {
        extern fn localtime_r(time: *const c_long, tm: *Tm) ?*Tm;
        extern fn gmtime_r(time: *const c_long, tm: *Tm) ?*Tm;
        const adjust = if (builtin.os.tag == .linux) struct {
            extern fn adjtimex(tx: *Timex) c_int;
        }.adjtimex else struct {
            extern fn ntp_adjtime(tx: *Timex) c_int;
        }.ntp_adjtime;

        // Room for the whole struct timex, which adjust fills
        const timex_size = if (builtin.os.tag == .linux) 208 else 136;
        var timex: [timex_size]u8 align(@alignOf(Timex)) = @splat(0);
        const c_values = .{.{ "sizeof(struct timex)", timex_size }};

        fn readClock() void {
            clock_status = adjust(@ptrCast(&timex));
        }

        fn clockData() *Tuple {
            const tx: *const Timex = @ptrCast(&timex);
            return ints(.{ clock_status, tx.offset, tx.esterror });
        }

        fn localtime(t: i64) *Tuple {
            var tm: Tm = undefined;
            _ = localtime_r(&@as(c_long, t), &tm);
            return withZone(tm.date, c.actStrFromCStringCopy(tm.zone), tm.gmtoff);
        }

        fn gmtime(t: i64) *Tuple {
            var tm: Tm = undefined;
            _ = gmtime_r(&@as(c_long, t), &tm);
            return tuple.make(&dateFields(tm.date));
        }
    },
};

pub const c_values = .{
    .{ "UV_CLOCK_MONOTONIC", @intFromEnum(ClockId.monotonic) },
    .{ "UV_CLOCK_REALTIME", @intFromEnum(ClockId.realtime) },
    .{ "UV_TIMER", @intFromEnum(HandleType.timer) },
    .{ "LOG_DEBUG", log_debug },
    .{ "LOG_WARN", log_warn },
    .{ "sizeof(struct tm)", @sizeOf(Tm) },
} ++ sys.c_values;

pub const c = struct {
    pub extern var aux_uv_loop: *Loop;
    pub extern fn uv_clock_gettime(clock_id: ClockId, ts: *Timespec) c_int;
    pub extern fn uv_strerror_r(err: c_int, buf: [*:0]u8, buflen: usize) [*:0]u8;
    pub extern fn uv_handle_size(t: HandleType) usize;
    pub extern fn uv_timer_init(loop: *Loop, handle: *Timer) c_int;
    pub extern fn uv_timer_start(handle: *Timer, cb: *const fn (?*Timer) callconv(.c) void, timeout: u64, repeat: u64) c_int;
    pub extern fn acton_malloc_rescanned(size: usize) ?*anyopaque;
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
    pub extern fn rand() c_int;
    pub extern fn fopen(path: [*:0]const u8, mode: [*:0]const u8) ?*File;
    pub extern fn fread(ptr: *anyopaque, size: usize, n: usize, stream: *File) usize;
    pub extern fn fclose(stream: *File) c_int;
    pub extern fn actStrFromCStringCopy(str: ?[*:0]const u8) *Str;
};

const empty = common.staticStr("");

// The incarnation of the monotonic clock, whose start is arbitrary: two of
// its times compare only within one incarnation. It is the boot id of
// Linux, where the kernel has one, which stays the same for the whole boot,
// else a random number, which stays the same while the Acton node runs.
var incarnation: u64 = 0;

// The status and the data of the adjustment of the real clock, which a
// timer on the aux loop reads every 10 seconds: ntp_adjtime is about 50
// times slower than clock_gettime, and getting the time should stay cheap
var clock_status: c_int = 0;

fn box(x: anytype) common.Word {
    return int.boxed(@as(i64, x));
}

fn ints(xs: anytype) *Tuple {
    var words: [xs.len]common.Word = undefined;
    inline for (xs, 0..) |x, i| words[i] = box(x);
    return tuple.make(&words);
}

fn dateFields(tm: TmDate) [9]common.Word {
    return .{
        box(tm.year + 1900),
        box(tm.mon + 1),
        box(tm.mday),
        box(tm.hour),
        box(tm.min),
        box(tm.sec),
        box(tm.wday),
        box(tm.yday),
        box(tm.isdst),
    };
}

// The fields of a local time: the date and time, the name of the time zone
// and its offset from UTC in seconds
fn withZone(tm: TmDate, zone: *Str, gmtoff: i64) *Tuple {
    var words: [11]common.Word = undefined;
    words[0..9].* = dateFields(tm);
    words[9] = zone;
    words[10] = box(gmtoff);
    return tuple.make(&words);
}

// The first 14 hex digits of a UUID as a number, or 0 if a dash is missing
// in them
fn uuidToU64(uuid: *const [64]u8) u64 {
    var result: u64 = 0;
    for (uuid[0..16], 0..) |ch, i| {
        if (i == 8 or i == 13) {
            if (ch != '-') return 0;
        } else {
            const value = if (std.ascii.isDigit(ch)) ch - '0' else std.ascii.toUpper(ch) -% 'A' +% 10;
            result = (result << 4) | (value & 0xF);
        }
    }
    return result;
}

fn readClockData(_: ?*Timer) callconv(.c) void {
    sys.readClock();
}

fn extInit() callconv(.c) void {
    if (c.fopen("/proc/sys/kernel/random/boot_id", "r")) |boot_id| {
        var buf: [64]u8 = @splat(0);
        if (c.fread(&buf, 1, buf.len, boot_id) > 0) {
            incarnation = uuidToU64(&buf);
            c.log_log(log_debug, @src().file, @src().line, "Using Linux boot-id for clock incarnation id: %llu", @as(c_ulonglong, incarnation));
        }
        _ = c.fclose(boot_id);
    }
    if (incarnation == 0) {
        incarnation = @intCast(c.rand());
        c.log_log(log_debug, @src().file, @src().line, "Using random value for clock incarnation id: %llu", @as(c_ulonglong, incarnation));
    }
    const timer: *Timer = @ptrCast(c.acton_malloc_rescanned(c.uv_handle_size(.timer)).?);
    _ = c.uv_timer_init(c.aux_uv_loop, timer);
    _ = c.uv_timer_start(timer, readClockData, 10000, 10000);
    readClockData(null);
}

// Raises RuntimeError "Error getting time: " and the text of err, an error
// code of libuv, and logs the message as a warning
fn timeError(err: c_int) noreturn {
    @branchHint(.cold);
    const prefix = "Error getting time: ";
    var buf: [1024:0]u8 = undefined;
    @memcpy(buf[0..prefix.len], prefix);
    _ = c.uv_strerror_r(err, buf[prefix.len..].ptr, buf.len - prefix.len);
    c.log_log(log_warn, @src().file, @src().line, "%s", &buf);
    common.raiseRuntimeError(c.actStrFromCStringCopy(&buf));
}

fn clock(id: ClockId) Timespec {
    var ts: Timespec = undefined;
    const r = c.uv_clock_gettime(id, &ts);
    if (r < 0) timeError(r);
    return ts;
}

pub fn _get_incarnation() callconv(.c) i64 {
    return @bitCast(incarnation);
}

pub fn get_monotonic() callconv(.c) *Tuple {
    const ts = clock(.monotonic);
    return ints(.{ ts.sec, ts.nsec });
}

pub fn monotonic_ns() callconv(.c) i64 {
    const ts = clock(.monotonic);
    return ts.sec *% 1000000000 +% ts.nsec;
}

pub fn get_realtime() callconv(.c) *Tuple {
    const ts = clock(.realtime);
    return ints(.{ ts.sec, ts.nsec });
}

pub fn get_clock_data() callconv(.c) *Tuple {
    return sys.clockData();
}

pub fn localtime(seconds: i64) callconv(.c) *Tuple {
    return sys.localtime(seconds);
}

pub fn gmtime(seconds: i64) callconv(.c) *Tuple {
    return sys.gmtime(seconds);
}

pub const c_exports = .{
    .{ "timeQ___ext_init__", &extInit },
    .{ "timeQ__get_incarnation", &_get_incarnation },
    .{ "timeQ_get_monotonic", &get_monotonic },
    .{ "timeQ_monotonic_ns", &monotonic_ns },
    .{ "timeQ_get_realtime", &get_realtime },
    .{ "timeQ_get_clock_data", &get_clock_data },
    .{ "timeQ_localtime", &localtime },
    .{ "timeQ_gmtime", &gmtime },
};

comptime {
    common.exportAll(@This());
}
