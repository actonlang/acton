// The root of the Zig tests of base (make test-base), which run without the
// runtime
test {
    _ = @import("builtin/containers_test.zig");
}
