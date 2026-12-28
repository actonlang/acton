// The parts of testing.act in Zig: the loop of a performance test, which
// runs its body in timed batches and counts what the runtime did in them

const common = @import("../builtin/common.zig");
const function = @import("../builtin/function.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Int = common.Int;
const Str = common.Str;
const Exception = common.Exception;
const Action = function.Action;
const NoneType = common.Opaque("struct B_NoneType");
const Bool = common.Opaque("struct B_bool");
const Msg = common.Opaque("struct B_Msg");
const ExceptionArg = common.Opaque("struct B_Exception");

// struct testingQ_PerfLoop in the generated testing.h
pub const PerfLoop = extern struct {
    class: *anyopaque,
    _sw: Word,
    _report_result: ?*Action,
    _remaining_ms: Word,
    _yield_scale: ?*Int,
    _phase: i64,
    _scale: i64,
    iterations: i64,
    _budget_ms: f64,
    _once: bool,
    _start_cpu_valid: bool,
    _start_hardware_valid: bool,
    _cpu_valid: bool,
    _hardware_valid: bool,
    _state: u64,
    _last_wall_ns: u64,
    _start_wall_ns: u64,
    _start_gc_ms: u64,
    _start_alloc: u64,
    _start_user_ns: u64,
    _start_system_ns: u64,
    _start_instructions: u64,
    _start_cycles: u64,
    _start_instructions_enabled: u64,
    _start_instructions_running: u64,
    _start_cycles_enabled: u64,
    _start_cycles_running: u64,
    _wall_ns: u64,
    _gc_ns: u64,
    _allocated_bytes: u64,
    _user_ns: u64,
    _system_ns: u64,
    _instructions: u64,
    _cycles: u64,
    _batch_left: u64,
    _batch_size: u64,

    pub const c_name = "struct testingQ_PerfLoop";

    pub fn claim(self: *PerfLoop) callconv(.c) *PerfLoop {
        if (@cmpxchgStrong(u64, &self._state, 0, claimed, .acq_rel, .acquire) != null)
            fail(self, "Use t.loop() once per test invocation");
        return self;
    }

    // The scale of the next iteration in out, false when the loop is done
    pub fn __next__(self: *PerfLoop, out: *Word) callconv(.c) bool {
        var state = @atomicLoad(u64, &self._state, .acquire);
        while (true) {
            if (state & claimed == 0 or state & (closed | invalid | busy) != 0)
                fail(self, "Cannot advance a closed or concurrent t.loop()");
            if (state & exhausted != 0) return false;
            state = @cmpxchgStrong(u64, &self._state, state, state | busy, .acq_rel, .acquire) orelse break;
        }
        // An iteration within a batch reuses the box of the scale and does no
        // timing
        if (state & started != 0 and self._batch_left > 0) {
            self._batch_left -= 1;
            const scale = self._yield_scale;
            _ = @atomicRmw(u64, &self._state, .And, ~busy, .release);
            out.* = scale;
            return true;
        }
        const completed: u64 = if (state & started != 0) self._batch_size else 0;
        var a: Advance = .{ .self = self, .completed = completed, .counters_valid = completed == 0 or end(self) };
        var tag: c_int = 0;
        if (c.@"$sync_try"(advance, &a, &tag)) |e| {
            _ = @atomicRmw(u64, &self._state, .Or, invalid, .monotonic);
            _ = @atomicRmw(u64, &self._state, .And, ~busy, .release);
            common.c.@"$RAISE"(e);
        }
        _ = @atomicRmw(u64, &self._state, .And, ~busy, .release);
        const scale = a.scale orelse return false;
        out.* = scale;
        return true;
    }

    pub fn close(self: *PerfLoop) callconv(.c) ?*NoneType {
        var state = @atomicLoad(u64, &self._state, .acquire);
        while (true) {
            const done = state | closed | (if (state & busy != 0) invalid else 0);
            state = @cmpxchgStrong(u64, &self._state, state, done, .acq_rel, .acquire) orelse break;
        }
        while (@atomicLoad(u64, &self._state, .acquire) & busy != 0) c.uv_sleep(0);
        return null;
    }

    pub fn _report(self: *PerfLoop, success: *Bool, exception: ?*ExceptionArg, output: *Str) callconv(.c) ?*Msg {
        _ = close(self);
        const action = self._report_result orelse fail(self, "No test result callback for this loop");
        const class: *const function.Action3Class = @ptrCast(action.class);
        return class.__asyn__.?(action, success, exception, output);
    }

    pub fn status(self: *PerfLoop) callconv(.c) i64 {
        const state = @atomicLoad(u64, &self._state, .acquire);
        if (state & invalid != 0) return 3;
        if (state & exhausted != 0) return 2;
        if (state & claimed != 0) return 1;
        return 0;
    }
};

// struct rts_perf_sample in rts/perf.h
const Sample = extern struct {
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

pub const c = struct {
    pub extern fn uv_hrtime() u64;
    pub extern fn uv_sleep(msec: c_uint) void;
    pub extern fn rts_perf_read(sample: *Sample) void;
    pub extern fn GC_get_full_gc_total_time() c_ulong;
    pub extern fn GC_get_total_bytes() usize;
    pub extern fn @"$sync_try"(body: *const fn (Word) callconv(.c) c_int, ctx: Word, tag: *c_int) ?*Exception;
    pub extern fn @"$DROP"() void;
    pub extern fn testingQ_PerfLoopD__advance(self: *PerfLoop, completed: i64) ?*Int;
};

// The bits of _state
const claimed: u64 = 1;
const started: u64 = 2;
const exhausted: u64 = 4;
const closed: u64 = 8;
const invalid: u64 = 16;
// While next works between two batches. close waits for it to end, and the
// body of a test never holds it.
const busy: u64 = 32;

fn extInit() callconv(.c) void {}

// Raises ValueError message, and marks the loop invalid unless it is closed
fn fail(self: *PerfLoop, comptime message: []const u8) noreturn {
    @branchHint(.cold);
    var state = @atomicLoad(u64, &self._state, .acquire);
    while (state & closed == 0)
        state = @cmpxchgStrong(u64, &self._state, state, state | invalid, .acq_rel, .acquire) orelse break;
    common.raise(&common.c.B_ValueErrorG_methods.class, message);
}

// Phase 0 times nothing and phase 3 also counts what the runtime does
fn start(self: *PerfLoop) void {
    if (self._phase == 0) return;
    if (self._phase != 3) {
        self._start_wall_ns = c.uv_hrtime();
        return;
    }
    var sample: Sample = undefined;
    c.rts_perf_read(&sample);
    self._start_cpu_valid = sample.cpu_available;
    self._start_hardware_valid = sample.hardware_available;
    self._start_user_ns = sample.user_ns;
    self._start_system_ns = sample.system_ns;
    self._start_instructions = sample.instructions;
    self._start_cycles = sample.cycles;
    self._start_instructions_enabled = sample.instructions_enabled;
    self._start_instructions_running = sample.instructions_running;
    self._start_cycles_enabled = sample.cycles_enabled;
    self._start_cycles_running = sample.cycles_running;
    self._start_gc_ms = c.GC_get_full_gc_total_time();
    self._start_alloc = c.GC_get_total_bytes();
    self._start_wall_ns = c.uv_hrtime();
}

// Whether a hardware counter counted for the whole batch
fn covered(start_enabled: u64, start_running: u64, enabled: u64, running: u64) bool {
    return enabled >= start_enabled and running > start_running and
        enabled - start_enabled == running - start_running;
}

// Adds the batch to the counts, false if a count of the runtime went down
fn end(self: *PerfLoop) bool {
    if (self._phase == 0) return true;
    const wall_ns = c.uv_hrtime() -% self._start_wall_ns;
    self._last_wall_ns = wall_ns;
    if (self._phase != 3) return true;
    const allocated: u64 = c.GC_get_total_bytes();
    const gc_ms: u64 = c.GC_get_full_gc_total_time();
    var sample: Sample = undefined;
    c.rts_perf_read(&sample);
    if (allocated < self._start_alloc or gc_ms < self._start_gc_ms) return false;
    self._wall_ns +%= wall_ns;
    self._gc_ns +%= (gc_ms - self._start_gc_ms) *% 1000000;
    self._allocated_bytes +%= allocated - self._start_alloc;
    if (self._start_cpu_valid and sample.cpu_available and
        sample.user_ns >= self._start_user_ns and sample.system_ns >= self._start_system_ns)
    {
        self._user_ns +%= sample.user_ns - self._start_user_ns;
        self._system_ns +%= sample.system_ns - self._start_system_ns;
    } else {
        self._cpu_valid = false;
    }
    if (self._start_hardware_valid and sample.hardware_available and
        sample.instructions >= self._start_instructions and sample.cycles >= self._start_cycles and
        covered(self._start_instructions_enabled, self._start_instructions_running, sample.instructions_enabled, sample.instructions_running) and
        covered(self._start_cycles_enabled, self._start_cycles_running, sample.cycles_enabled, sample.cycles_running))
    {
        self._instructions +%= sample.instructions - self._start_instructions;
        self._cycles +%= sample.cycles - self._start_cycles;
    } else {
        self._hardware_valid = false;
    }
    return true;
}

// The size of the next batch: about 1 ms of iterations, at most 4 times the
// last batch and 2^20
fn batch(self: *PerfLoop, completed: u64) void {
    if (self._phase < 2 or self._once) {
        self._batch_size = 1;
        return;
    }
    const duration = if (self._last_wall_ns != 0) self._last_wall_ns else 1;
    var count = completed *% 1000000 / duration;
    if (count < 1) count = 1;
    if (count > completed *% 4) count = completed *% 4;
    if (count > 1048576) count = 1048576;
    self._batch_size = count;
}

// What next hands the work between two batches, under $sync_try
const Advance = struct {
    self: *PerfLoop,
    completed: u64,
    counters_valid: bool,
    scale: ?*Int = null,
};

fn advance(ctx: Word) callconv(.c) c_int {
    const a: *Advance = @ptrCast(@alignCast(ctx));
    const self = a.self;
    if (!a.counters_valid) fail(self, "Runtime counters decreased during t.loop()");
    if (a.completed != 0) batch(self, a.completed);
    a.scale = c.testingQ_PerfLoopD__advance(self, @bitCast(a.completed));
    if (@atomicLoad(u64, &self._state, .acquire) & (closed | invalid) != 0)
        fail(self, "t.loop() completed while being advanced");
    if (a.scale) |scale| {
        wbar.store(&self._yield_scale, scale);
        self._batch_left = self._batch_size -% 1;
        start(self);
        _ = @atomicRmw(u64, &self._state, .Or, started, .release);
    } else {
        _ = @atomicRmw(u64, &self._state, .Or, exhausted, .release);
    }
    c.@"$DROP"();
    return 0;
}

pub const c_exports = .{
    .{ "testingQ___ext_init__", &extInit },
    .{ "testingQ_PerfLoopD_claim", &PerfLoop.claim },
    .{ "testingQ_PerfLoopD___next__", &PerfLoop.__next__ },
    .{ "testingQ_PerfLoopD_close", &PerfLoop.close },
    .{ "testingQ_PerfLoopD__report", &PerfLoop._report },
    .{ "testingQ_PerfLoopD_status", &PerfLoop.status },
};

comptime {
    common.exportAll(@This());
}
