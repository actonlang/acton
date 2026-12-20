/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

$Serializable $SerializableG_new() {
    return $NEW($Serializable);
}

B_NoneType $SerializableD___init__ ($Serializable self) {
    return B_None;
}

void $TableG_init_classes(struct $TableG_class classes[64], char *name, GC_mark_proc scan) {
    GC_word descr = acton_gc_scan_descriptor(scan);
    for (unsigned i = 0; i < 64; i++)
        classes[i] = (struct $TableG_class){name, descr, UINT64_C(1) << i};
}

static struct B_MemoryError $table_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");

// Allocates as acton_new allocates an object of the class kind, but a table
// can be too large for the memory there is
void *$TableG_new(size_t size, struct $TableG_class *cls) {
    void *p = acton_malloc_class(size);
    if (p == NULL)
        RAISE_EXC(&$table_allocation_failed_error);
    *(struct $TableG_class **)p = cls;
    // As in acton_new
    __asm__ __volatile__("" : : : "memory");
    return p;
}
/*
B_value B_valueG_new() {
    return $NEW(B_value);
}

B_NoneType B_valueD___init__ (B_value self) {
    return B_None;
}

B_object B_objectG_new() {
    return $NEW(B_object);
}

B_NoneType B_objectD___init__ (B_object self) {
    return B_None;
}
*/
B_str B_valueD___str__(B_value self) {
    if (!self) return B_None_str;
    return $FORMAT("<%s object at %p>", unmangle_name(self->$class->$name), self);
}

B_str B_valueD___repr__(B_value self) {
    if (!self) return B_None_str;
    return $FORMAT("<%s object at %p>", unmangle_name(self->$class->$name), self);
}

B_str B_objectD___str__(B_object self) {
    return $FORMAT("<%s object at %p>", unmangle_name(self->$class->$name), self);
}

bool B_valueD___bool__(B_value self) {
    return self != B_None;
}
bool B_objectD___bool__(B_object self) {
    return true;
}

// Inherited protocol defaults share these witness-free native workers.
B_str B_ShowD_valueD___str__(B_ShowD_value witness, B_value self) {
    return B_valueD___str__(self);
}

B_str B_ShowD_valueD___repr__(B_ShowD_value witness, B_value self) {
    return B_valueD___repr__(self);
}

bool B_BoolD_valueD___bool__(B_BoolD_value witness, B_value self) {
    return B_valueD___bool__(self);
}

B_str B_ShowD_objectD___str__(B_ShowD_object witness, B_object self) {
    return B_objectD___str__(self);
}

B_str B_ShowD_objectD___repr__(B_ShowD_object witness, B_object self) {
    return B_valueD___repr__((B_value)self);
}

bool B_BoolD_objectD___bool__(B_BoolD_object witness, B_object self) {
    return B_objectD___bool__(self);
}

struct $SerializableG_class $SerializableG_methods = {"$Serializable",0,UNASSIGNED,NULL, $SerializableD___init__,NULL,NULL};
