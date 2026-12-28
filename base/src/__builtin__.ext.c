// The runtime is compiled as a part of __builtin__. The NotImplemented bodies
// of __builtin__.act are in the C and Zig files of ../builtin.
#include "rts/rts.c"

void B___ext_init__() {
    str_describe();
}
