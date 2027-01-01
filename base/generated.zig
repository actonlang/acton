// What the Zig of a module outside base, its <module>.ext.zig, takes from
// base's Zig: types and constants, the inline helpers of common and wbar,
// and the allocators of gc, which hold no state of their own. base/build.zig
// gives this file to that Zig as the module acton_zig.
//
// That Zig calls base's functions and reads base's variables by their C
// names, as extern declarations, which c_checks checks against base's
// headers. It is compiled apart from base, so a function of base's Zig
// that it called directly would be compiled into it as a copy, with copies
// of the variables that the function uses, such as a class's methods table
// or the small ints of builtin/int.zig, which are not those of base.
pub const common = @import("builtin/common.zig");
pub const wbar = @import("rts/wbar.zig");
pub const array = @import("builtin/array.zig");
pub const gc = @import("rts/gc.zig");

// For their structs, which the tests of base look into
pub const hasher = @import("builtin/hasher.zig");
pub const hash_tree = @import("builtin/hash_tree.zig");
pub const idict = @import("builtin/idict.zig");
pub const iset = @import("builtin/iset.zig");
pub const ilist = @import("builtin/ilist.zig");
pub const ilist_tree = @import("builtin/ilist_tree.zig");
pub const str = @import("builtin/str.zig");

// What the Zig that the compiler generates uses of the runtime
pub const rt = @import("rt.zig");

// The checks of what Zig shares with C, for the checks of the Zig of
// modules outside base
pub const c_checker = @import("c_checker.zig");
