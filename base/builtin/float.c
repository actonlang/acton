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

#include <math.h>

static struct B_ValueError B_float_int_too_large_error =
    STATIC_EXCEPTION(B_ValueError, "float(): int value too big for type float");
static struct B_ValueError B_float_invalid_literal_error =
    STATIC_EXCEPTION(B_ValueError, "float_fromatom(): invalid str literal for type float");
static struct B_ValueError B_float_unsupported_atom_error =
    STATIC_EXCEPTION(B_ValueError, "float(): unsupported atom type");
static struct B_MemoryError B_float_allocation_failed_error =
    STATIC_EXCEPTION(B_MemoryError, "memory allocation failed");

// General methods ///////////////////////////////////////////////////////////////////////

double B_floatG_new(B_atom a) {
    if ($ISINSTANCE0(a,B_int)) return (double)((B_int)a)->val;
    if ($ISINSTANCE0(a,B_i32)) return (double)((B_i32)a)->val;
    if ($ISINSTANCE0(a,B_i16)) return (double)((B_i16)a)->val;
    if ($ISINSTANCE0(a,B_i8)) return (double)((B_i8)a)->val;
    if ($ISINSTANCE0(a,B_u64)) return (double)((B_u64)a)->val;
    if ($ISINSTANCE0(a,B_u32)) return (double)((B_u32)a)->val;
    if ($ISINSTANCE0(a,B_u16)) return (double)((B_u16)a)->val;
    if ($ISINSTANCE0(a,B_u8)) return (double)((B_u8)a)->val;
    if ($ISINSTANCE0(a,B_u1)) return (double)((B_u1)a)->val;
    if ($ISINSTANCE0(a,B_bigint)) {
        zz_struct aval = ((B_bigint)a)->val;
        if (aval.size == 0) 
            return 0.0;
        if (llabs(aval.size) > 16)
            RAISE_EXC(&B_float_int_too_large_error);
        double pow = 1.0;  
        double res = 0.0;
        for (int i = 0; i<(llabs(aval.size)); i++) {
            res += aval.n[i] * pow;
            pow *= 18446744073709551616.0; // literal is 2^64
        }
        return aval.size<0 ? -res : res;
    }
    if ($ISINSTANCE0(a,B_float)) return ((B_float)a)->val;
    if ($ISINSTANCE0(a,B_bool)) return (double)((B_bool)a)->val;
    if ($ISINSTANCE0(a,B_str)) {
        B_str s = (B_str)a;
        // sscanf takes a C string, so it parses a copy of the str with a NUL
        // after it, on the stack unless the str is long. A NUL in the str
        // ends the C string before the end of the str, so sscanf cannot
        // parse all of it and the str is no float literal.
        char small[64];
        char *cs = small;
        if (s->nbytes >= (int64_t)sizeof(small)) {
            cs = malloc((size_t)s->nbytes + 1);
            if (cs == NULL)
                RAISE_EXC(&B_float_allocation_failed_error);
        }
        memcpy(cs, s->str, (size_t)s->nbytes);
        cs[s->nbytes] = '\0';
        double x;
        int c = -1;  // sscanf only sets c if it converted a number
        int converted = sscanf(cs,"%lf%n",&x,&c) == 1 && c==s->nbytes;
        if (cs != small)
            free(cs);
        if (converted)
            return x;
        RAISE_EXC(&B_float_invalid_literal_error);
    }
    RAISE_EXC(&B_float_unsupported_atom_error);
    return 0.0;

}

B_NoneType B_floatD___init__(B_float self, B_atom a){
    self->val = B_floatG_new(a);
    return B_None;
}

void B_floatD___serialize__(B_float self, $Serial$state state) {
    $val_serialize(FLOAT_ID,&self->val,state);
}

B_float B_floatD___deserialize__(B_float self, $Serial$state state) {
    $WORD w = $val_deserialize(state);
    double x;
    memcpy(&x,&w,sizeof($WORD));
    return to$float(x);
}

bool B_float_bool(B_float x) {
    return x->val != 0.0;
}

B_str B_float_str(B_float x) {
    return $FORMAT("%g", x->val);
}

B_str B_float_repr(B_float x) {
    return $FORMAT("%g", x->val);
}

B_float to$float(double x) {
    B_float res = acton_malloc_atomic(sizeof(struct B_float));
    res->$class = &B_floatG_methods;
    res->val = x;
    return res;
}

B_float toB_float(double x) {
    B_float res = acton_malloc_atomic(sizeof(struct B_float));
    res->$class = &B_floatG_methods;
    res->val = x;
    return res;
}

double fromB_float(B_float x) {
    return x->val;
}


// B_RealFloatD_float /////////////////////////////////////////////////////////////////////////

B_float B_RealFloatD_floatD___add__(B_RealFloatD_float wit,  B_float a, B_float b) {
    return toB_float(a->val + b->val);
}  

B_float B_RealFloatD_floatD___zero__(B_RealFloatD_float wit) {
    return toB_float(0.0);
}

B_float B_RealFloatD_floatD___fromatom__(B_RealFloatD_float wit, B_atom a) {
    return toB_float(B_floatG_new(a));
}

B_complex B_RealFloatD_floatD___complex__(B_RealFloatD_float wit, B_float a) {
    return toB_complex(a->val);
}

B_float B_RealFloatD_floatD___mul__(B_RealFloatD_float wit,  B_float a, B_float b) {
    return toB_float(a->val * b->val);
}  

B_float B_RealFloatD_floatD___pow__(B_RealFloatD_float wit,  B_float a, B_float b) {
    if ( b->val < 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "int.__pow__: negative exponent %f ",b->val);
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    return toB_float(exp(b->val * log(a->val)));
}

B_float B_RealFloatD_floatD___neg__(B_RealFloatD_float wit, B_float a) {
    return toB_float(-a->val);
}

B_float B_RealFloatD_floatD___pos__(B_RealFloatD_float wit, B_float a) {
    return a;
}

$WORD B_RealFloatD_floatD_real(B_RealFloatD_float wit, B_float a, B_Real wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)a);
}

$WORD B_RealFloatD_floatD_imag(B_RealFloatD_float wit, B_float a, B_Real wit2) {
    return B_RealFloatD_floatD___zero__(wit);
}

$WORD B_RealFloatD_floatD___abs__(B_RealFloatD_float wit, B_float a, B_Real wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)to$float(fabs(a->val)));
}

B_float B_RealFloatD_floatD_conjugate(B_RealFloatD_float wit, B_float a) {
    return a;
}
double B_RealFloatD_floatD___float__ (B_RealFloatD_float wit, B_float x) {
    return x->val;
}

$WORD B_RealFloatD_floatD___trunc__ (B_RealFloatD_float wit, B_float x, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)toB_int((int64_t)trunc(x->val)));
}
  
$WORD B_RealFloatD_floatD___floor__ (B_RealFloatD_float wit, B_float x, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)toB_int((int64_t)floor(x->val)));
}
  
$WORD B_RealFloatD_floatD___ceil__ (B_RealFloatD_float wit, B_float x, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)toB_int((int64_t)ceil(x->val)));
}
  
B_float B_RealFloatD_floatD___round__ (B_RealFloatD_float wit, B_float x, B_int p) {
    double pval = p==NULL ? 0.0 : (double)p->val;
    double p10 = pow(10.0,pval);
    return toB_float(round(x->val * p10)/p10);
}
     
// B_MinusD_RealFloatD_float  ////////////////////////////////////////////////////////////////////////////////////////

 
B_float B_MinusD_RealFloatD_floatD___sub__(B_MinusD_RealFloatD_float wit,  B_float a, B_float b) {
    return toB_float(a->val - b->val);
}  

// B_DivD_float  ////////////////////////////////////////////////////////////////////////////////////////

B_float B_DivD_floatD___truediv__(B_DivD_float wit, B_float a, B_float b) {
    return toB_float(a->val / b->val);
}  

// B_OrdD_float  ////////////////////////////////////////////////////////////////////////////////////////

bool B_OrdD_floatD___eq__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val == b->val;
}

bool B_OrdD_floatD___ne__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val != b->val;
}

bool B_OrdD_floatD___lt__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val < b->val;
}

bool B_OrdD_floatD___le__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val <= b->val;
}

bool B_OrdD_floatD___gt__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val > b->val;
}

bool B_OrdD_floatD___ge__ (B_OrdD_float wit, B_float a, B_float b) {
    return a->val >= b->val;
}


// B_HashableD_float ///////////////////////////////////////////////////////////////////////////////////////////////////////

B_NoneType B_HashableD_floatD_hash(B_HashableD_float wit, B_float a, B_hasher h) {
    // Equal positive and negative zero must contribute the same bytes.
    double val = a->val == 0.0 ? 0.0 : a->val;
    zig_hash_wyhash_update(h->_hasher, (const uint8_t *)&val, sizeof(val));
    return B_None;
}

// Show/Bool protocol entry points and legacy class-method shims.
B_DEFINE_SHOW(float)
B_DEFINE_BOOL(float)
