// The parts of file.act in Zig: the file system of FS, the kinds of file of
// FileStat, and the open files of ReadFile and WriteFile
//
// Every uv_fs call here is synchronous (no callback): libuv runs it in the
// calling thread and keeps no pointer to the request once it returns, so the
// requests live on the stack.
//
// A raise longjmps out of the Zig frames that called it, so no defer waits in
// a function that can raise.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("../builtin/common.zig");
const env = @import("../builtin/env.zig");
const FileNotFoundError = @import("../builtin/exceptions.zig").FileNotFoundError;
const function = @import("../builtin/function.zig");

const Str = common.Str;
const Bytes = common.Bytes;
const List = common.List;
const Class = common.Class;
const Cont = function.Cont;
const R = function.R;
const Loop = env.Loop;
const FsReq = env.FsReq;
const UvBuf = env.UvBuf;
const NoneType = common.Opaque("struct B_NoneType");
const ListBase = common.Opaque("struct B_list_base");

const windows = builtin.os.tag == .windows;
const macos = builtin.os.tag == .macos;

// uv_timespec_t in uv.h
const Timespec = extern struct {
    sec: c_long,
    nsec: c_long,

    pub const c_name = "uv_timespec_t";
    pub const c_fields = .{ .sec = "tv_sec", .nsec = "tv_nsec" };

    fn seconds(t: Timespec) f64 {
        return @as(f64, @floatFromInt(t.sec)) + @as(f64, @floatFromInt(t.nsec)) / 1e9;
    }
};

// uv_stat_t in uv.h
const Stat = extern struct {
    dev: u64,
    mode: u64,
    nlink: u64,
    uid: u64,
    gid: u64,
    rdev: u64,
    ino: u64,
    size: u64,
    blksize: u64,
    blocks: u64,
    flags: u64,
    gen: u64,
    atim: Timespec,
    mtim: Timespec,
    ctim: Timespec,
    birthtim: Timespec,

    pub const c_name = "uv_stat_t";
    pub const c_fields = .{
        .dev = "st_dev",
        .mode = "st_mode",
        .nlink = "st_nlink",
        .uid = "st_uid",
        .gid = "st_gid",
        .rdev = "st_rdev",
        .ino = "st_ino",
        .size = "st_size",
        .blksize = "st_blksize",
        .blocks = "st_blocks",
        .flags = "st_flags",
        .gen = "st_gen",
        .atim = "st_atim",
        .mtim = "st_mtim",
        .ctim = "st_ctim",
        .birthtim = "st_birthtim",
    };
};

// uv_dirent_t in uv.h
const Dirent = extern struct {
    name: [*:0]const u8,
    type: c_uint,

    pub const c_name = "uv_dirent_t";
};

// Error codes of libuv, which are those of the system, negated, but on
// Windows
const uv_eof = -4095;
const uv_enoent = if (windows) -4058 else -2;
const uv_eexist = if (windows) -4075 else -17;
const uv_enobufs = if (windows) -4060 else if (macos) -55 else -105;

// The bits of the mode of a file that hold its kind, and the kinds
const mode_kind = 0o170000;
const mode_fifo = 0o010000;
const mode_char_device = 0o020000;
const mode_dir = 0o040000;
const mode_block_device = 0o060000;
const mode_file = 0o100000;
const mode_symlink = 0o120000;
const mode_socket = 0o140000;

// The flags of uv_fs_open
const open_read = 0;
const open_read_write = 2;
const open_append = if (windows or macos) 0x8 else 0x400;
const open_create = if (windows) 0x100 else if (macos) 0x200 else 0x40;
const open_truncate = if (macos) 0x400 else 0x200;

// The operations of flock
const lock_exclusive = 2;
const lock_no_wait = 4;

// LOG_WARN in rts/log.h
const log_warn = 3;

// The most that one uv_buf_t is given, in rts/io.h
const io_max_buf_len = 1 << 30;

pub const c_values = .{
    .{ "UV_EOF", uv_eof },
    .{ "UV_ENOENT", uv_enoent },
    .{ "UV_EEXIST", uv_eexist },
    .{ "UV_ENOBUFS", uv_enobufs },
    .{ "S_IFMT", mode_kind },
    .{ "S_IFIFO", mode_fifo },
    .{ "S_IFCHR", mode_char_device },
    .{ "S_IFDIR", mode_dir },
    .{ "S_IFBLK", mode_block_device },
    .{ "S_IFREG", mode_file },
    .{ "UV_FS_O_RDONLY", open_read },
    .{ "UV_FS_O_RDWR", open_read_write },
    .{ "UV_FS_O_APPEND", open_append },
    .{ "UV_FS_O_CREAT", open_create },
    .{ "UV_FS_O_TRUNC", open_truncate },
    .{ "LOG_WARN", log_warn },
    .{ "IO_MAX_BUF_LEN", io_max_buf_len },
} ++ if (windows) .{} else .{
    .{ "S_IFLNK", mode_symlink },
    .{ "S_IFSOCK", mode_socket },
    .{ "LOCK_EX", lock_exclusive },
    .{ "LOCK_NB", lock_no_wait },
};

const Callback = ?*const fn (*FsReq) callconv(.c) void;

pub const c = struct {
    pub extern var B_ValueErrorG_methods: Class;
    pub extern fn get_uv_loop() *Loop;
    pub extern fn pin_actor_affinity() void;
    pub extern fn realloc(ptr: ?*anyopaque, size: usize) ?*anyopaque;
    pub extern fn free(ptr: ?*anyopaque) void;
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
    pub extern fn actStrToCString(s: *Str, nul_error: ?*common.Opaque("struct B_ValueError")) ?[*:0]const u8;
    pub extern fn actStrFromCStringCopy(str: [*:0]const u8) *Str;
    pub extern fn B_listD_new(capacity: i64) *List;
    pub extern fn B_list_base_append(list: *ListBase, elem: common.Word) ?*NoneType;
    pub extern fn fileQ_FileStatG_new(name: *Str, dev: u64, mode: u64, nlink: u64, uid: u64, gid: u64, rdev: u64, ino: u64, size: u64, blksize: u64, blocks: u64, flags: u64, gen: u64, atime: f64, mtime: f64, ctime: f64, birthtime: f64) *FileStat;

    pub extern fn uv_strerror_r(err: c_int, buf: [*:0]u8, buflen: usize) [*:0]u8;
    pub extern fn uv_cwd(buffer: [*:0]u8, size: *usize) c_int;
    pub extern fn uv_exepath(buffer: [*:0]u8, size: *usize) c_int;
    pub extern fn uv_os_homedir(buffer: [*:0]u8, size: *usize) c_int;
    pub extern fn uv_os_tmpdir(buffer: [*:0]u8, size: *usize) c_int;
    pub extern fn uv_fs_req_cleanup(req: *FsReq) void;
    pub extern fn uv_fs_get_path(req: *const FsReq) [*:0]const u8;
    pub extern fn uv_fs_get_statbuf(req: *FsReq) *Stat;
    pub extern fn uv_fs_copyfile(loop: *Loop, req: *FsReq, path: [*:0]const u8, new_path: [*:0]const u8, flags: c_int, cb: Callback) c_int;
    pub extern fn uv_fs_mkdir(loop: *Loop, req: *FsReq, path: [*:0]const u8, mode: c_int, cb: Callback) c_int;
    pub extern fn uv_fs_mkdtemp(loop: *Loop, req: *FsReq, tpl: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_scandir(loop: *Loop, req: *FsReq, path: [*:0]const u8, flags: c_int, cb: Callback) c_int;
    pub extern fn uv_fs_scandir_next(req: *FsReq, ent: *Dirent) c_int;
    pub extern fn uv_fs_lstat(loop: *Loop, req: *FsReq, path: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_stat(loop: *Loop, req: *FsReq, path: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_rmdir(loop: *Loop, req: *FsReq, path: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_unlink(loop: *Loop, req: *FsReq, path: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_rename(loop: *Loop, req: *FsReq, path: [*:0]const u8, new_path: [*:0]const u8, cb: Callback) c_int;
    pub extern fn uv_fs_open(loop: *Loop, req: *FsReq, path: [*:0]const u8, flags: c_int, mode: c_int, cb: Callback) c_int;
    pub extern fn uv_fs_close(loop: *Loop, req: *FsReq, file: c_int, cb: Callback) c_int;
    pub extern fn uv_fs_read(loop: *Loop, req: *FsReq, file: c_int, bufs: [*]const UvBuf, nbufs: c_uint, offset: i64, cb: Callback) c_int;
    pub extern fn uv_fs_write(loop: *Loop, req: *FsReq, file: c_int, bufs: [*]const UvBuf, nbufs: c_uint, offset: i64, cb: Callback) c_int;
};

const Src = std.builtin.SourceLocation;

// Raises OSError with prefix and the text of err, an error code of libuv, and
// logs the message as a warning from src
fn raiseOSError(src: Src, prefix: []const u8, err: c_int) noreturn {
    @branchHint(.cold);
    var buf: [1024:0]u8 = undefined;
    @memcpy(buf[0..prefix.len], prefix);
    _ = c.uv_strerror_r(err, buf[prefix.len..].ptr, buf.len - prefix.len);
    c.log_log(log_warn, src.file, @intCast(src.line), "%s", &buf);
    common.raiseOSError(c.actStrFromCStringCopy(&buf));
}

// The end of request req with result r: raises OSError if it failed
fn end(req: *FsReq, r: c_int, src: Src, prefix: []const u8) void {
    c.uv_fs_req_cleanup(req);
    if (r < 0) raiseOSError(src, prefix, r);
}

// end, which raises FileNotFoundError for filename if there is no such file
fn endNamed(req: *FsReq, r: c_int, filename: *Str, src: Src, prefix: []const u8) void {
    c.uv_fs_req_cleanup(req);
    if (r == uv_enoent) FileNotFoundError.raise(filename);
    if (r < 0) raiseOSError(src, prefix, r);
}

// path as a C string; raises ValueError if there is a NUL in it, where the
// system would take the path to end
fn pathCString(path: *Str) [*:0]const u8 {
    return c.actStrToCString(path, null) orelse
        common.raise(&c.B_ValueErrorG_methods, "path contains a NUL byte");
}

// struct fileQ_FileStat in the generated file.h
pub const FileStat = extern struct {
    class: *Class,
    name: *Str,
    dev: u64,
    mode: u64,
    nlink: u64,
    uid: u64,
    gid: u64,
    rdev: u64,
    ino: u64,
    size: u64,
    blksize: u64,
    blocks: u64,
    flags: u64,
    gen: u64,
    atime: f64,
    mtime: f64,
    ctime: f64,
    birthtime: f64,

    pub const c_name = "struct fileQ_FileStat";

    fn from(name: *Str, s: *const Stat) *FileStat {
        return c.fileQ_FileStatG_new(name, s.dev, s.mode, s.nlink, s.uid, s.gid, s.rdev, s.ino, s.size, s.blksize, s.blocks, s.flags, s.gen, s.atim.seconds(), s.mtim.seconds(), s.ctim.seconds(), s.birthtim.seconds());
    }

    fn kind(self: *FileStat) u64 {
        return self.mode & mode_kind;
    }

    pub fn is_dir(self: *FileStat) callconv(.c) bool {
        return self.kind() == mode_dir;
    }

    pub fn is_file(self: *FileStat) callconv(.c) bool {
        return self.kind() == mode_file;
    }

    // TODO: tell a symbolic link, a FIFO and a socket on Windows

    pub fn is_symlink(self: *FileStat) callconv(.c) bool {
        return !windows and self.kind() == mode_symlink;
    }

    pub fn is_block_device(self: *FileStat) callconv(.c) bool {
        return self.kind() == mode_block_device;
    }

    pub fn is_char_device(self: *FileStat) callconv(.c) bool {
        return self.kind() == mode_char_device;
    }

    pub fn is_fifo(self: *FileStat) callconv(.c) bool {
        return !windows and self.kind() == mode_fifo;
    }

    pub fn is_socket(self: *FileStat) callconv(.c) bool {
        return !windows and self.kind() == mode_socket;
    }
};

// struct fileQ_FS in the generated file.h, which Zig only points to
pub const FS = opaque {
    pub const c_name = "struct fileQ_FS";

    pub fn _pin_affinityG_local(_: *FS, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        return R.proceed(cont, null);
    }

    pub fn copyfileG_local(_: *FS, cont: ?*Cont, src: *Str, dst: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_copyfile(c.get_uv_loop(), &req, pathCString(src), pathCString(dst), 0, null);
        end(&req, r, @src(), "Error copying file: ");
        return R.proceed(cont, null);
    }

    // The path that get, a function of libuv, puts in a buffer
    fn pathFrom(comptime get: *const fn ([*:0]u8, *usize) callconv(.c) c_int, src: Src, prefix: []const u8) *Str {
        var buf: [1024:0]u8 = undefined;
        var size: usize = buf.len;
        const r = get(&buf, &size);
        if (r < 0) raiseOSError(src, prefix, r);
        return c.actStrFromCStringCopy(&buf);
    }

    pub fn cwdG_local(_: *FS, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, pathFrom(&c.uv_cwd, @src(), "Error getting cwd: "));
    }

    pub fn exepathG_local(_: *FS, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, pathFrom(&c.uv_exepath, @src(), "Error getting exepath: "));
    }

    pub fn homedirG_local(_: *FS, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, pathFrom(&c.uv_os_homedir, @src(), "Error getting homedir: "));
    }

    pub fn mkdirG_local(_: *FS, cont: ?*Cont, filename: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_mkdir(c.get_uv_loop(), &req, pathCString(filename), 0o777, null);
        end(&req, if (r == uv_eexist) 0 else r, @src(), "Error creating directory: ");
        return R.proceed(cont, null);
    }

    // The directory for temporary files
    fn tmpDir() [*:0]const u8 {
        var size: usize = 128;
        while (true) {
            const buf: [*:0]u8 = @ptrCast(common.pointerFree(u8, size).ptr);
            const r = c.uv_os_tmpdir(buf, &size);
            if (r >= 0) return buf;
            // size is now the size that the path needs
            if (r != uv_enobufs) raiseOSError(@src(), "Error getting temporary directory: ", r);
        }
    }

    pub fn mktmpdirG_local(_: *FS, cont: ?*Cont, prefix: ?*Str) callconv(.c) R {
        const dir = std.mem.span(tmpDir());
        const start = if (prefix) |p| std.mem.span(pathCString(p)) else "";
        const unique = "XXXXXX";
        const buf = common.pointerFree(u8, dir.len + 1 + start.len + unique.len + 1);
        const template = std.fmt.bufPrintSentinel(buf, "{s}/{s}" ++ unique, .{ dir, start }, 0) catch unreachable;

        var req: FsReq = undefined;
        const r = c.uv_fs_mkdtemp(c.get_uv_loop(), &req, template, null);
        if (r < 0) end(&req, r, @src(), "Error creating temporary directory: ");
        // libuv puts the path in the request and not in the template
        const path = c.actStrFromCStringCopy(c.uv_fs_get_path(&req));
        c.uv_fs_req_cleanup(&req);
        return R.proceed(cont, path);
    }

    pub fn listdirG_local(_: *FS, cont: ?*Cont, path: *Str) callconv(.c) R {
        const res = c.B_listD_new(0);
        var req: FsReq = undefined;
        const r = c.uv_fs_scandir(c.get_uv_loop(), &req, pathCString(path), 0, null);
        if (r < 0) end(&req, r, @src(), "Error listing directory: ");
        var ent: Dirent = undefined;
        while (c.uv_fs_scandir_next(&req, &ent) != uv_eof)
            _ = c.B_list_base_append(@ptrCast(res), c.actStrFromCStringCopy(ent.name));
        c.uv_fs_req_cleanup(&req);
        return R.proceed(cont, res);
    }

    pub fn lstatG_local(_: *FS, cont: ?*Cont, filename: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_lstat(c.get_uv_loop(), &req, pathCString(filename), null);
        end(&req, r, @src(), "Error getting file stat: ");
        return R.proceed(cont, FileStat.from(filename, c.uv_fs_get_statbuf(&req)));
    }

    pub fn rmdirG_local(_: *FS, cont: ?*Cont, dirname: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_rmdir(c.get_uv_loop(), &req, pathCString(dirname), null);
        end(&req, if (r == uv_enoent) 0 else r, @src(), "Error removing directory: ");
        return R.proceed(cont, null);
    }

    pub fn removeG_local(_: *FS, cont: ?*Cont, filename: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_unlink(c.get_uv_loop(), &req, pathCString(filename), null);
        end(&req, r, @src(), "Error removing file: ");
        return R.proceed(cont, null);
    }

    pub fn renameG_local(_: *FS, cont: ?*Cont, src: *Str, dst: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_rename(c.get_uv_loop(), &req, pathCString(src), pathCString(dst), null);
        endNamed(&req, r, src, @src(), "Error renaming file: ");
        return R.proceed(cont, null);
    }

    pub fn statG_local(_: *FS, cont: ?*Cont, filename: *Str) callconv(.c) R {
        var req: FsReq = undefined;
        const r = c.uv_fs_stat(c.get_uv_loop(), &req, pathCString(filename), null);
        endNamed(&req, r, filename, @src(), "Error getting file stat: ");
        return R.proceed(cont, FileStat.from(filename, c.uv_fs_get_statbuf(&req)));
    }

    pub fn tmpdirG_local(_: *FS, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, c.actStrFromCStringCopy(tmpDir()));
    }
};

// Locks the open file fd, or raises OSError if another open file has the lock.
// TODO: implement on Windows
fn lockFile(fd: i64) void {
    if (windows) {
        if (std.debug.runtime_safety) @panic("file locks are not implemented on Windows");
        return;
    }
    const r = struct {
        extern fn flock(fd: c_int, operation: c_int) c_int;
    }.flock(@intCast(fd), lock_exclusive | lock_no_wait);
    if (r < 0) raiseOSError(@src(), "Error locking file: ", r);
}

fn closeFile(fd: i64) void {
    var req: FsReq = undefined;
    const r = c.uv_fs_close(c.get_uv_loop(), &req, @intCast(fd), null);
    end(&req, r, @src(), "Error closing file: ");
}

// struct fileQ_ReadFile in the generated file.h
pub const ReadFile = extern struct {
    actor: common.ActorFields,
    cap: *common.Opaque("struct fileQ_ReadFileCap"),
    filename: *Str,
    lock: bool,
    _fd: i64,

    pub const c_name = "struct fileQ_ReadFile";
    pub const c_fields = .{ .actor = "" };

    pub fn _open_fileG_local(self: *ReadFile, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        var req: FsReq = undefined;
        const r = c.uv_fs_open(c.get_uv_loop(), &req, pathCString(self.filename), open_read, 0, null);
        endNamed(&req, r, self.filename, @src(), "Error opening file for reading: ");
        self._fd = r;
        return R.proceed(cont, null);
    }

    pub fn _lock_fileG_local(self: *ReadFile, cont: ?*Cont) callconv(.c) R {
        lockFile(self._fd);
        return R.proceed(cont, null);
    }

    pub fn closeG_local(self: *ReadFile, cont: ?*Cont) callconv(.c) R {
        closeFile(self._fd);
        return R.proceed(cont, null);
    }

    pub fn readG_local(self: *ReadFile, cont: ?*Cont) callconv(.c) R {
        // What is read so far, in libc memory that doubles when it is full
        var data: ?[*]u8 = null;
        var len: usize = 0;
        var room: usize = 0;
        while (true) {
            if (len == room) {
                room = @max(4096, 2 * room);
                data = @ptrCast(c.realloc(data, room) orelse common.raiseNoMemory());
            }
            const buf: UvBuf = .{ .base = data.? + len, .len = @intCast(@min(room - len, io_max_buf_len)) };
            var req: FsReq = undefined;
            // Offset -1 reads at the current position
            const r = c.uv_fs_read(c.get_uv_loop(), &req, @intCast(self._fd), @ptrCast(&buf), 1, -1, null);
            c.uv_fs_req_cleanup(&req);
            if (r == 0) break;
            if (r < 0) {
                c.free(data);
                raiseOSError(@src(), "Error reading from file: ", r);
            }
            len += @intCast(r);
        }
        const res = common.newBytes(len);
        @memcpy(common.bytesBuffer(res), data.?[0..len]);
        c.free(data);
        return R.proceed(cont, res);
    }
};

// struct fileQ_WriteFile in the generated file.h
pub const WriteFile = extern struct {
    actor: common.ActorFields,
    cap: *common.Opaque("struct fileQ_WriteFileCap"),
    filename: *Str,
    lock: bool,
    append: bool,
    _fd: i64,

    pub const c_name = "struct fileQ_WriteFile";
    pub const c_fields = .{ .actor = "" };

    pub fn _open_fileG_local(self: *WriteFile, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        const flags: c_int = open_read_write | open_create | @as(c_int, if (self.append) open_append else open_truncate);
        var req: FsReq = undefined;
        const r = c.uv_fs_open(c.get_uv_loop(), &req, pathCString(self.filename), flags, 0o644, null);
        end(&req, r, @src(), "Error opening file for writing: ");
        self._fd = r;
        return R.proceed(cont, null);
    }

    pub fn _lock_fileG_local(self: *WriteFile, cont: ?*Cont) callconv(.c) R {
        lockFile(self._fd);
        return R.proceed(cont, null);
    }

    pub fn closeG_local(self: *WriteFile, cont: ?*Cont) callconv(.c) R {
        closeFile(self._fd);
        return R.proceed(cont, null);
    }

    pub fn writeG_local(self: *WriteFile, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        var left = common.bytesData(data);
        // Offset -1 writes at the current position, so each write continues
        // where the previous one ended. A write can write less than asked for,
        // so write until all data is written.
        while (left.len > 0) {
            const buf: UvBuf = .{ .base = @constCast(left.ptr), .len = @intCast(@min(left.len, io_max_buf_len)) };
            var req: FsReq = undefined;
            const r = c.uv_fs_write(c.get_uv_loop(), &req, @intCast(self._fd), @ptrCast(&buf), 1, -1, null);
            end(&req, r, @src(), "Error writing to file: ");
            left = left[@intCast(r)..];
        }
        return R.proceed(cont, null);
    }
};

fn extInit() callconv(.c) void {}

pub const c_exports = .{
    .{ "fileQ___ext_init__", &extInit },
    .{ "fileQ_FileStatD_is_dir", &FileStat.is_dir },
    .{ "fileQ_FileStatD_is_file", &FileStat.is_file },
    .{ "fileQ_FileStatD_is_symlink", &FileStat.is_symlink },
    .{ "fileQ_FileStatD_is_block_device", &FileStat.is_block_device },
    .{ "fileQ_FileStatD_is_char_device", &FileStat.is_char_device },
    .{ "fileQ_FileStatD_is_fifo", &FileStat.is_fifo },
    .{ "fileQ_FileStatD_is_socket", &FileStat.is_socket },
    .{ "fileQ_FSD__pin_affinityG_local", &FS._pin_affinityG_local },
    .{ "fileQ_FSD_copyfileG_local", &FS.copyfileG_local },
    .{ "fileQ_FSD_cwdG_local", &FS.cwdG_local },
    .{ "fileQ_FSD_exepathG_local", &FS.exepathG_local },
    .{ "fileQ_FSD_homedirG_local", &FS.homedirG_local },
    .{ "fileQ_FSD_mkdirG_local", &FS.mkdirG_local },
    .{ "fileQ_FSD_mktmpdirG_local", &FS.mktmpdirG_local },
    .{ "fileQ_FSD_listdirG_local", &FS.listdirG_local },
    .{ "fileQ_FSD_lstatG_local", &FS.lstatG_local },
    .{ "fileQ_FSD_removeG_local", &FS.removeG_local },
    .{ "fileQ_FSD_renameG_local", &FS.renameG_local },
    .{ "fileQ_FSD_rmdirG_local", &FS.rmdirG_local },
    .{ "fileQ_FSD_statG_local", &FS.statG_local },
    .{ "fileQ_FSD_tmpdirG_local", &FS.tmpdirG_local },
    .{ "fileQ_ReadFileD__open_fileG_local", &ReadFile._open_fileG_local },
    .{ "fileQ_ReadFileD__lock_fileG_local", &ReadFile._lock_fileG_local },
    .{ "fileQ_ReadFileD_closeG_local", &ReadFile.closeG_local },
    .{ "fileQ_ReadFileD_readG_local", &ReadFile.readG_local },
    .{ "fileQ_WriteFileD__open_fileG_local", &WriteFile._open_fileG_local },
    .{ "fileQ_WriteFileD__lock_fileG_local", &WriteFile._lock_fileG_local },
    .{ "fileQ_WriteFileD_closeG_local", &WriteFile.closeG_local },
    .{ "fileQ_WriteFileD_writeG_local", &WriteFile.writeG_local },
};

comptime {
    common.exportAll(@This());
}
