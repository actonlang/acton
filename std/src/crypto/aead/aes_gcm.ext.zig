// The NotImplemented bodies of aes_gcm.act, with AES-GCM from Zig's std. The
// output of encrypt is nonce | ciphertext | tag.

const std = @import("std");
const acton = @import("acton_zig");
const common = acton.common;

const Bytes = common.Bytes;
const Str = common.Str;
const Exception = common.Exception;
const EnvRandom = common.Opaque("struct B_EnvRandom");
const DecryptionError = common.Opaque("struct stdQ_cryptoQ_aeadQ_aes_gcmQ_DecryptionError");
const Aes128Gcm = std.crypto.aead.aes_gcm.Aes128Gcm;
const Aes256Gcm = std.crypto.aead.aes_gcm.Aes256Gcm;

const key_size = Aes256Gcm.key_length;
const nonce_size = Aes256Gcm.nonce_length;
const tag_size = Aes256Gcm.tag_length;
// GCM's 32-bit block counter allows at most 2^32 - 2 blocks of 16 bytes under
// one nonce
const max_text_size: i64 = 16 * ((1 << 32) - 2);

// What this file uses of C and of base
pub const c = struct {
    pub extern fn B_EnvRandom_fill(buf: *anyopaque, len: usize) void;
    pub extern fn actBytesCopyTo(dst: [*]u8, b: *Bytes) void;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn free(ptr: ?*anyopaque) void;
    pub extern fn stdQ_cryptoQ_aeadQ_aes_gcmQ_DecryptionErrorG_new(message: *Str) *DecryptionError;
};

fn raiseDecryptionError(comptime message: []const u8) noreturn {
    @branchHint(.cold);
    const text = comptime common.staticStr(message);
    const e = c.stdQ_cryptoQ_aeadQ_aes_gcmQ_DecryptionErrorG_new(@constCast(&text));
    common.c.@"$RAISE"(@ptrCast(@alignCast(e)));
}

fn checkKey(key: *Bytes) void {
    if (key.nbytes != 16 and key.nbytes != 32)
        common.raiseValueError(common.c.@"$FORMAT"("AES-GCM key must be 16 or 32 bytes, got %lld", @as(c_longlong, key.nbytes)));
}

// The bytes of a value, read from a copy on malloc when it is a node, which
// free releases. The copies are made after the result is allocated, and
// nothing raises between them and free, so no exception leaves one behind.
const Input = struct {
    data: []const u8,
    copy: ?*anyopaque = null,

    fn read(b: *Bytes) ?Input {
        const n: usize = @intCast(b.nbytes);
        if (b.bytes) |p| return .{ .data = p[0..n] };
        const copy = c.malloc(n) orelse return null;
        const buf: [*]u8 = @ptrCast(copy);
        c.actBytesCopyTo(buf, b);
        return .{ .data = buf[0..n], .copy = copy };
    }

    fn free(self: Input) void {
        c.free(self.copy);
    }
};

// Reads the three inputs, or frees what it read and raises MemoryError
fn readAll(values: [3]*Bytes) [3]Input {
    var inputs: [3]Input = undefined;
    for (values, 0..) |b, i| {
        inputs[i] = Input.read(b) orelse {
            for (inputs[0..i]) |input| input.free();
            common.raiseNoMemory();
        };
    }
    return inputs;
}

fn extInit() callconv(.c) void {}

// generate_key and encrypt take the EnvRandom only as the capability to draw
// random numbers. They fill keys and nonces from its generator directly
// rather than call its methods, which a subclass could override.
pub fn generate_key(rand: *EnvRandom) callconv(.c) *Bytes {
    _ = rand;
    const key = common.newBytes(key_size);
    c.B_EnvRandom_fill(common.bytesBuffer(key).ptr, key_size);
    return key;
}

pub fn encrypt(rand: *EnvRandom, key: *Bytes, plaintext: *Bytes, associated_data: *Bytes) callconv(.c) *Bytes {
    _ = rand;
    checkKey(key);
    if (plaintext.nbytes > max_text_size)
        common.raiseValueErrorText("AES-GCM plaintext must be at most 64 GiB");

    const text_len: usize = @intCast(plaintext.nbytes);
    const res = common.newBytes(nonce_size + text_len + tag_size);
    const out = common.bytesBuffer(res);
    const nonce = out[0..nonce_size];
    const ciphertext = out[nonce_size..][0..text_len];
    const tag = out[nonce_size + text_len ..][0..tag_size];
    c.B_EnvRandom_fill(nonce, nonce_size);

    const in = readAll(.{ plaintext, associated_data, key });
    defer for (in) |input| input.free();
    switch (in[2].data.len) {
        16 => Aes128Gcm.encrypt(ciphertext, tag, in[0].data, in[1].data, nonce.*, in[2].data[0..16].*),
        32 => Aes256Gcm.encrypt(ciphertext, tag, in[0].data, in[1].data, nonce.*, in[2].data[0..32].*),
        else => unreachable,
    }
    return res;
}

// The tag is checked before decrypting, so no plaintext of a ciphertext that
// fails is ever written
pub fn decrypt(key: *Bytes, ciphertext: *Bytes, associated_data: *Bytes) callconv(.c) *Bytes {
    checkKey(key);
    // A ciphertext too short to hold a nonce and a tag, or too long for GCM,
    // cannot have come from encrypt
    const text_len = ciphertext.nbytes - nonce_size - tag_size;
    if (text_len < 0 or text_len > max_text_size)
        raiseDecryptionError("AES-GCM ciphertext has invalid length");

    const res = common.newBytes(@intCast(text_len));
    const in = readAll(.{ ciphertext, associated_data, key });
    const whole = in[0].data;
    const nonce = whole[0..nonce_size];
    const text = whole[nonce_size..][0..@intCast(text_len)];
    const tag = whole[nonce_size + text.len ..][0..tag_size];
    const ok = switch (in[2].data.len) {
        16 => Aes128Gcm.decrypt(common.bytesBuffer(res), text, tag.*, in[1].data, nonce.*, in[2].data[0..16].*),
        32 => Aes256Gcm.decrypt(common.bytesBuffer(res), text, tag.*, in[1].data, nonce.*, in[2].data[0..32].*),
        else => unreachable,
    };
    for (in) |input| input.free();
    ok catch raiseDecryptionError("AES-GCM authentication failed");
    return res;
}

pub const c_exports = .{
    .{ "stdQ_cryptoQ_aeadQ_aes_gcmQ___ext_init__", &extInit },
    .{ "stdQ_cryptoQ_aeadQ_aes_gcmQ_generate_key", &generate_key },
    .{ "stdQ_cryptoQ_aeadQ_aes_gcmQ_encrypt", &encrypt },
    .{ "stdQ_cryptoQ_aeadQ_aes_gcmQ_decrypt", &decrypt },
};
