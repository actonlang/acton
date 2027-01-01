// The checks of what base's Zig shares with C, which c_checker.zig writes.
// base/build.zig compiles this file to an object, copies the text out of it
// with c_checks_copy.zig and compiles the text with the C headers of base.

const checker = @import("c_checker.zig");

// For the declarations of the builtin types that rt.zig imports (build.zig)
pub const rt = @import("rt.zig");

// The files that the check covers, with their names for the messages
const files = .{
    .{ "builtin/common.zig", @import("builtin/common.zig") },
    .{ "builtin/array.zig", @import("builtin/array.zig") },
    .{ "builtin/bigint.zig", @import("builtin/bigint.zig") },
    .{ "builtin/bitarray.zig", @import("builtin/bitarray.zig") },
    .{ "builtin/bitset.zig", @import("builtin/bitset.zig") },
    .{ "builtin/env.zig", @import("builtin/env.zig") },
    .{ "builtin/env_rts.zig", @import("builtin/env_rts.zig") },
    .{ "builtin/bool.zig", @import("builtin/bool.zig") },
    .{ "builtin/builtin_functions.zig", @import("builtin/builtin_functions.zig") },
    .{ "builtin/cell.zig", @import("builtin/cell.zig") },
    .{ "builtin/class_hierarchy.zig", @import("builtin/class_hierarchy.zig") },
    .{ "builtin/complex.zig", @import("builtin/complex.zig") },
    .{ "builtin/cptr.zig", @import("builtin/cptr.zig") },
    .{ "builtin/dict.zig", @import("builtin/dict.zig") },
    .{ "builtin/exceptions.zig", @import("builtin/exceptions.zig") },
    .{ "builtin/flatdict.zig", @import("builtin/flatdict.zig") },
    .{ "builtin/float.zig", @import("builtin/float.zig") },
    .{ "builtin/function.zig", @import("builtin/function.zig") },
    .{ "builtin/hash_table.zig", @import("builtin/hash_table.zig") },
    .{ "builtin/hash_tree.zig", @import("builtin/hash_tree.zig") },
    .{ "builtin/hasher.zig", @import("builtin/hasher.zig") },
    .{ "builtin/idict.zig", @import("builtin/idict.zig") },
    .{ "builtin/ilist.zig", @import("builtin/ilist.zig") },
    .{ "builtin/ilist_tree.zig", @import("builtin/ilist_tree.zig") },
    .{ "builtin/int.zig", @import("builtin/int.zig") },
    .{ "builtin/iset.zig", @import("builtin/iset.zig") },
    .{ "builtin/iterator.zig", @import("builtin/iterator.zig") },
    .{ "builtin/list.zig", @import("builtin/list.zig") },
    .{ "builtin/none.zig", @import("builtin/none.zig") },
    .{ "builtin/process.zig", @import("builtin/process.zig") },
    .{ "builtin/range.zig", @import("builtin/range.zig") },
    .{ "builtin/registration.zig", @import("builtin/registration.zig") },
    .{ "builtin/rts.zig", @import("builtin/rts.zig") },
    .{ "builtin/serialize.zig", @import("builtin/serialize.zig") },
    .{ "builtin/set.zig", @import("builtin/set.zig") },
    .{ "builtin/slice.zig", @import("builtin/slice.zig") },
    .{ "builtin/slot_table.zig", @import("builtin/slot_table.zig") },
    .{ "builtin/staticWitnesses.zig", @import("builtin/staticWitnesses.zig") },
    .{ "builtin/str.zig", @import("builtin/str.zig") },
    .{ "builtin/str_format.zig", @import("builtin/str_format.zig") },
    .{ "builtin/str_nodes.zig", @import("builtin/str_nodes.zig") },
    .{ "builtin/tuple.zig", @import("builtin/tuple.zig") },
    .{ "builtin/uv.zig", @import("builtin/uv.zig") },
    .{ "rts/gc.zig", @import("rts/gc.zig") },
    .{ "rts/wbar.zig", @import("rts/wbar.zig") },
    .{ "rt.zig", @import("rt.zig") },
    .{ "src/file.ext.zig", @import("src/file.ext.zig") },
    .{ "src/logging.ext.zig", @import("src/logging.ext.zig") },
    .{ "src/net.ext.zig", @import("src/net.ext.zig") },
    .{ "src/testing.ext.zig", @import("src/testing.ext.zig") },
    .{ "src/time.ext.zig", @import("src/time.ext.zig") },
};

const prelude =
    \\#include "builtin/builtin.h"
    \\#include "rts/rts.h"
    \\#include "rts/io.h"
    \\#include "rts/log.h"
    \\#include "rts/perf.h"
    \\#include "builtin/env.h"
    \\#include "out/types/file.h"
    \\#include "out/types/logging.h"
    \\#include "out/types/net.h"
    \\#include "out/types/testing.h"
    \\#include "out/types/time.h"
    \\#include <acton_gc_config.h>
    \\#ifndef _WIN32
    \\#include <dirent.h>
    \\#include <sys/file.h>
    \\#include <sys/ioctl.h>
    \\#include <termios.h>
    \\#include <sys/timex.h>
    \\#endif
    \\
;

// c_checks_copy.zig copies what lies between the markers, which stand here
// and nowhere else in the object
pub export const acton_c_checks_text = ("@@ACTON-C-CHECKS-BEGIN@@\n" ++ checker.text(files, prelude) ++ "@@ACTON-C-CHECKS-END@@").*;
