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

#define GC_THREADS 1
#include "gc.h"

static struct B_ValueError B_bigint_base_requires_str_error =
    STATIC_EXCEPTION(B_ValueError, "integer type constructor: base argument is only allowed when converting from a str");
static struct B_ValueError B_bigint_unsupported_atom_error =
    STATIC_EXCEPTION(B_ValueError, "integer type constructor: unsupported atom type");
static struct B_NotImplementedError B_bigint_complex_not_implemented_error =
    STATIC_EXCEPTION(B_NotImplementedError, "Number.__complex__ not implemented for int");
static struct B_NotImplementedError B_bigint_real_not_implemented_error =
    STATIC_EXCEPTION(B_NotImplementedError, "Number.__real__ not implemented for int");
static struct B_NotImplementedError B_bigint_imag_not_implemented_error =
    STATIC_EXCEPTION(B_NotImplementedError, "Number.__imag__ not implemented for int");
static struct B_ZeroDivisionError B_bigint_divmod_zero_error =
    STATIC_EXCEPTION(B_ZeroDivisionError, "integer divmod: divisor is zero");
static struct B_ZeroDivisionError B_bigint_floordiv_zero_error =
    STATIC_EXCEPTION(B_ZeroDivisionError, "integer floordiv: divisor is zero");
static struct B_ZeroDivisionError B_bigint_zero_division_error =
    STATIC_EXCEPTION(B_ZeroDivisionError, "division by zero");

// General methods ///////////////////////////////////////////////////////////////////////

int64_t set_str(zz_ptr a, unsigned char *str, int64_t nbytes, B_int intbase);

// set_str of the bytes of s. A node is parsed from a malloc'd copy, which the
// handler frees if s is no integer literal. copy is assigned after the
// setjmp of $PUSH and read in the handler, thus volatile.
static void bigint_set_str(zz_ptr a, B_str s, B_int base) {
    if (s->bytes != NULL) {
        set_str(a, s->bytes, s->nbytes, base);
        return;
    }
    unsigned char *volatile copy = NULL;
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        set_str(a, (unsigned char *)actStrRead(s, &copy), s->nbytes, base);
        $DROP();
    } else {
        B_BaseException ex = $POP();
        free(copy);
        $RAISE(ex);
    }
    free(copy);
}

B_bigint malloc_bigint() {
    B_bigint res = acton_new(sizeof(struct B_bigint), &B_bigintG_methods,
                             ACTON_GC_KIND(struct B_bigint, B_bigintG_GCFIELDS));
    // BSDNT supports an empty, allocation-free value. Operations allocate
    // limbs on demand through zz_fit().
    zz_init(&res->val);
    return res;
}

static B_bigint malloc_bigint_word(uint64_t word, int64_t size) {
    B_bigint res = malloc_bigint();
    zz_fit(&res->val, 1);
    res->val.n[0] = word;
    res->val.size = size;
    return res;
}

B_bigint B_IntegralD_bigintD___lshift__(B_IntegralD_bigint wit,  B_bigint a, int64_t b);

B_bigint B_bigintG_new(B_atom a, B_int base) {
    if (base) {
        if ($ISINSTANCE0(a,B_str)) {
            B_bigint res = malloc_bigint();
            bigint_set_str(&res->val, (B_str)a, base);
            return res;
        } else {
            RAISE_EXC(&B_bigint_base_requires_str_error);
        }
    }
    if ($ISINSTANCE0(a,B_bigint)) return (B_bigint)a;
    if ($ISINSTANCE0(a,B_int)) {
        return toB_bigint(((B_int)a)->val);
    }
    if ($ISINSTANCE0(a,B_i32)) {
        return toB_bigint((int64_t)((B_i32)a)->val);
    }
    if ($ISINSTANCE0(a,B_i16)) {
        return toB_bigint((int64_t)((B_i16)a)->val);
    }
    if ($ISINSTANCE0(a,B_i8)) {
        return toB_bigint((int64_t)((B_i8)a)->val);
    }
    if ($ISINSTANCE0(a,B_u64)) {
        uint64_t v = ((B_u64)a)->val;
        if (v==0) 
            return toB_bigint(0L);
        else
            return malloc_bigint_word(v, 1);
    }
    if ($ISINSTANCE0(a,B_u32)) {
        unsigned int v = ((B_u32)a)->val;
        if (v==0) 
            return toB_bigint(0L);
        else
            return malloc_bigint_word((uint64_t)v, 1);
    }
    if ($ISINSTANCE0(a,B_u16)) {
        unsigned short v = ((B_u16)a)->val;
        if (v==0) 
            return toB_bigint(0L);
        else
            return malloc_bigint_word((uint64_t)v, 1);
    }
    if ($ISINSTANCE0(a,B_u8)) {
        unsigned char v = ((B_u8)a)->val;
        if (v==0) 
            return toB_bigint(0L);
        else
            return malloc_bigint_word((uint64_t)v, 1);
    }
    if ($ISINSTANCE0(a,B_u1)) {
        unsigned char v = ((B_u8)a)->val;
        if (v==0) 
            return toB_bigint(0L);
        else
            return malloc_bigint_word((uint64_t)v, 1);
    }
    if ($ISINSTANCE0(a,B_float)) {
        double aval = ((B_float)a)->val;
        int e;
        double m = frexp(aval,&e);
        if (e>52) {
            B_bigint c = toB_bigint((int64_t)(m*4503599627370496.0)); // (1<< 52);
            int64_t d = e-52;
            return  B_IntegralD_bigintD___lshift__(NULL,c,d);
        } else {
            int64_t al = (int64_t)aval;
            B_bigint res = toB_bigint(al);
            return res;
        }
    }
    if ($ISINSTANCE0(a,B_bool)) return toB_bigint(((B_bool)a)->val);
    if ($ISINSTANCE0(a,B_str)) {
        B_bigint res = malloc_bigint();
        bigint_set_str(&res->val, (B_str)a, base);
        return res;
    }
    RAISE_EXC(&B_bigint_unsupported_atom_error);
    return NULL;
}

B_NoneType B_bigintD___init__(B_bigint self, B_atom a, B_int base){
    self->val = B_bigintG_new(a,base)->val;
    return B_None;
}

void B_bigintD___serialize__(B_bigint self,$Serial$state state) {
    int64_t nwords = llabs(self->val.size);
    int64_t blobsize = 1 + nwords;
    $ROW row = $add_header(BIGINT_ID,blobsize,state);
    row->blob[0] = ($WORD)self->val.size;
    if (nwords > 0)
        memcpy(&row->blob[1],self->val.n,nwords*sizeof(uint64_t));
}

B_bigint B_bigintD___deserialize__(B_bigint res,$Serial$state state) {
    if (!res) {
        res = malloc_bigint();
        B_dictD_setitem(state->done, toB_int(state->row_no-1), res);
    }
    $ROW this = state->row;
    state->row = this->next;
    state->row_no++;
    int64_t size = (int64_t)(intptr_t)this->blob[0];
    int64_t nwords = llabs(size);
    // The --db restore fills a bigint that an earlier pass allocated
    ACTON_STORE(res, res->val.n, nwords > 0 ? acton_malloc_atomic(nwords*sizeof(uint64_t)) : NULL);
    res->val.size = size;
    res->val.alloc = nwords;
    if (nwords > 0)
        memcpy(res->val.n,&this->blob[1],nwords*sizeof(uint64_t));
    return res;
}

bool B_bigint_bool(B_bigint n) {
    return zz_cmpi(&n->val,0);
}

B_str B_bigint_str(B_bigint n) {
    return actStrFromCStringCopy(get_str(&n->val));
}

B_str B_bigint_repr(B_bigint n) {
    return actStrFromCStringCopy(get_str(&n->val));
}

/*
B_bigint zz$toB_bigint(zz_ptr n) {
    B_bigint res = malloc_bigint();
    res->$class = &B_bigintG_methods;
    res->val.n = n->n;
    res->val.size = n->size;
    res->val.alloc = n->alloc;
    return res;
}
*/

// B_IntegralD_bigint /////////////////////////////////////////////////////////////////////////

 
B_bigint B_IntegralD_bigintD___add__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_add(a, b);
}

B_bigint B_bigint_add(B_bigint a, B_bigint b) {
    B_bigint res = malloc_bigint();
    zz_add(&res->val,&a->val,&b->val);
    return res;
}

B_bigint B_IntegralD_bigintD___zero__(B_IntegralD_bigint wit) {
    return B_bigint_zero();
}

B_bigint B_bigint_zero(void) {
    return toB_bigint(0);
}

B_complex B_IntegralD_bigintD___complex__(B_IntegralD_bigint wit, B_bigint a) {
    return B_bigint_complex(a);
}

B_complex B_bigint_complex(B_bigint a) {
    RAISE_EXC(&B_bigint_complex_not_implemented_error);
    return NULL; // This is just to silence compiler warning, above RAISE will longjmp from here anyway
}

B_bigint B_IntegralD_bigintD___fromatom__(B_IntegralD_bigint wit, B_atom a) {
    return B_bigint_fromatom(a);
}

B_bigint B_bigint_fromatom(B_atom a) {
    return B_bigintG_new(a,NULL);
}

B_bigint B_IntegralD_bigintD___mul__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_mul(a, b);
}

B_bigint B_bigint_mul(B_bigint a, B_bigint b) {
    B_bigint res = malloc_bigint();
    zz_mul(&res->val,&a->val,&b->val);
    return res;
}  
  
B_bigint B_IntegralD_bigintD___pow__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_pow(a, b);
}

B_bigint B_bigint_pow(B_bigint a, B_bigint b) {
    zz_ptr val_b = &b->val;
    if (zz_cmpi(val_b,0) < 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "int.__pow__(): negative exponent: %s", get_str(val_b));
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    if (zz_cmpi(val_b,INT64_MAX) > 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "int.__pow__(): exponent out of range (>INT64_MAX):  %s", get_str(val_b));
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    B_bigint res = malloc_bigint();
    if (val_b->size == 0)
         zz_seti(&res->val, 1);
     else     
         zz_powi(&res->val,&a->val,val_b->n[0]); // __pow__ should have an int64 exponent in the Acton protocol
    return res;
}

B_bigint B_IntegralD_bigintD___neg__(B_IntegralD_bigint wit, B_bigint a) {
    return B_bigint_neg(a);
}

B_bigint B_bigint_neg(B_bigint a) {
    B_bigint res = malloc_bigint();
    zz_neg(&res->val,&a->val);
    return res;
}

B_bigint B_IntegralD_bigintD___pos__(B_IntegralD_bigint wit, B_bigint a) {
    return B_bigint_pos(a);
}

B_bigint B_bigint_pos(B_bigint a) {
    return a;
}

$WORD B_IntegralD_bigintD_real(B_IntegralD_bigint wit, B_bigint a, B_Real wit2) {
    return B_bigint_real(a, wit2);
}

$WORD B_bigint_real(B_bigint a, B_Real wit2) {
    RAISE_EXC(&B_bigint_real_not_implemented_error);
    return NULL; // This is just to silence compiler warning, above RAISE will longjmp from here anyway
}

$WORD B_IntegralD_bigintD_imag(B_IntegralD_bigint wit, B_bigint a, B_Real wit2) {
    return B_bigint_imag(a, wit2);
}

$WORD B_bigint_imag(B_bigint a, B_Real wit2) {
    RAISE_EXC(&B_bigint_imag_not_implemented_error);
    return NULL; // This is just to silence compiler warning, above RAISE will longjmp from here anyway
}

$WORD B_IntegralD_bigintD___abs__(B_IntegralD_bigint wit, B_bigint a, B_Real wit2) {
    return B_bigint_abs(a, wit2);
}

$WORD B_bigint_abs(B_bigint a, B_Real wit2) {
    B_bigint res = malloc_bigint();
    zz_set(&res->val,&a->val);
    res->val.size = llabs(a->val.size);
    return wit2->$class->__fromatom__(wit2,(B_atom)res);
}

B_bigint B_IntegralD_bigintD_conjugate(B_IntegralD_bigint wit, B_bigint a) {
    return B_bigint_conjugate(a);
}

B_bigint B_bigint_conjugate(B_bigint a) {
    return a;
}

double B_IntegralD_bigintD___float__(B_IntegralD_bigint wit, B_bigint n) {
    return B_bigint_float(n);
}

double B_bigint_float(B_bigint n) {
    return B_floatG_new((B_atom)n);
}

$WORD B_IntegralD_bigintD___trunc__(B_IntegralD_bigint wit, B_bigint n, B_Integral wit2) {
    return B_bigint_trunc(n, wit2);
}

$WORD B_bigint_trunc(B_bigint n, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)n);
}
  
$WORD B_IntegralD_bigintD___floor__(B_IntegralD_bigint wit, B_bigint n, B_Integral wit2) {
    return B_bigint_floor(n, wit2);
}

$WORD B_bigint_floor(B_bigint n, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)n);
}
  
$WORD B_IntegralD_bigintD___ceil__(B_IntegralD_bigint wit, B_bigint n, B_Integral wit2) {
    return B_bigint_ceil(n, wit2);
}

$WORD B_bigint_ceil(B_bigint n, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)n);
}

B_bigint B_IntegralD_bigintD___floordiv__(B_IntegralD_bigint wit, B_bigint a, B_bigint b);

B_bigint B_IntegralD_bigintD___round__(B_IntegralD_bigint wit, B_bigint n, B_int p) {
    return B_bigint_round(n, p);
}

B_bigint B_bigint_round(B_bigint n, B_int p) {
    zz_struct nval = n->val;
    if (nval.size < 0) { 
        B_bigint n1 = malloc_bigint();
        zz_neg(&n1->val,&nval);
        B_bigint res = B_bigint_round(n1, p);
        zz_neg(&res->val,&res->val);
        return res;
    }
    int64_t pval = fromB_int(p);
    if (pval>=0)
        return n;
    B_bigint p10 = B_bigint_pow(toB_bigint(10), B_bigint_neg(toB_bigint(p->val)));
    B_bigint p10half = B_bigint_floordiv(p10, toB_bigint(2));
    B_bigint n1 = B_bigint_floordiv(B_bigint_add(n, p10half), p10);
    return B_bigint_mul(n1, p10);
}
  
$WORD B_IntegralD_bigintD_numerator(B_IntegralD_bigint wit, B_bigint n, B_Integral wit2) {
    return B_bigint_numerator(n, wit2);
}

$WORD B_bigint_numerator(B_bigint n, B_Integral wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)n);
}
  
$WORD B_IntegralD_bigintD_denominator(B_IntegralD_bigint wit, B_bigint n, B_Integral wit2) {
    return B_bigint_denominator(n, wit2);
}

$WORD B_bigint_denominator(B_bigint n, B_Integral wit2) {
    B_bigint res = toB_bigint(1L);
    return wit2->$class->__fromatom__(wit2,(B_atom)res);
}
  
int64_t B_IntegralD_bigintD___int__(B_IntegralD_bigint wit, B_bigint n) {
    return B_bigint_int(n);
}

int64_t B_bigint_int(B_bigint n) {
    int64_t sz = n->val.size;
    uint64_t k = sz == 0 ? 0 : n->val.n[0];
    if (llabs(sz) > 1 || (sz==1 && k > INT64_MAX) || (sz == -1 && k > (UINT64_C(1) << 63))) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "bigint.__int__: value %s out of range for type int",get_str(&n->val));
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    return sz < 0 ? -(int64_t)(k - 1) - 1 : (int64_t)k;
}

int64_t B_IntegralD_bigintD___index__(B_IntegralD_bigint wit, B_bigint n) {
    return B_bigint_index(n);
}

int64_t B_bigint_index(B_bigint n) {
    int64_t sz = n->val.size;
    uint64_t k = sz == 0 ? 0 : n->val.n[0];
    if (llabs(sz) > 1 || (sz==1 && k > INT64_MAX) || (sz == -1 && k > (UINT64_C(1) << 63))) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "bigint.__index__: value %s out of range for type int",get_str(&n->val));
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    return sz < 0 ? -(int64_t)(k - 1) - 1 : (int64_t)k;
}

B_tuple B_IntegralD_bigintD___divmod__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_divmod(a, b);
}

B_tuple B_bigint_divmod(B_bigint a, B_bigint b) {
    if (b->val.size == 0){
        RAISE_EXC(&B_bigint_divmod_zero_error);
    }
    B_bigint q = malloc_bigint();
    B_bigint r = malloc_bigint();
    zz_divrem(&q->val,&r->val,&a->val,&b->val);
    return $NEWTUPLE(2, q, r);
}

B_bigint B_IntegralD_bigintD___floordiv__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_floordiv(a, b);
}

B_bigint B_bigint_floordiv(B_bigint a, B_bigint b) {
    if (b->val.size == 0){
        RAISE_EXC(&B_bigint_floordiv_zero_error);
    }
     B_bigint res = malloc_bigint();
    zz_div(&res->val,&a->val,&b->val);
    return res;
}

B_bigint B_IntegralD_bigintD___mod__(B_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_mod(a, b);
}

B_bigint B_bigint_mod(B_bigint a, B_bigint b) {
    if (b->val.size == 0){
        RAISE_EXC(&B_bigint_divmod_zero_error);
    }

    // bsdnt has no remainder-only operation, but its quotient need not be an
    // Acton bigint.  Keep it as a temporary zz value so % does not allocate a
    // boxed quotient and a tuple only to discard both immediately.
    zz_t q;
    zz_init(q);
    B_bigint r = malloc_bigint();
    zz_divrem(q,&r->val,&a->val,&b->val);
    zz_clear(q);
    return r;
}

B_bigint B_IntegralD_bigintD___lshift__(B_IntegralD_bigint wit, B_bigint a, int64_t b) {
    return B_bigint_lshift(a, b);
}

B_bigint B_bigint_lshift(B_bigint a, int64_t b) {
    zz_struct aval = a->val;
    int64_t ma = aval.size;
    int64_t bval = b;
    if (ma==0 || bval==0)
        return a;
    if (bval<0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "bigint.__lshift__: negative shift count: %" PRId64, bval);
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    int64_t shw = bval/64;
    int64_t shb = bval%64;
    int64_t mres = llabs(ma) + shw + (shb > 0);
    B_bigint res = malloc_bigint();
    zz_ptr rval = &res->val;
    zz_fit(rval,mres);
    word_t ci = nn_shl(rval->n, aval.n, llabs(ma), shb);
    rval->n[llabs(ma)] = ci;
    if (shw>0) {
        for (int64_t i = llabs(ma)-1+(shb>0); i >= 0; i--)
            rval->n[i+shw] = rval->n[i];
        for (int64_t i = 0; i < shw; i++)
            rval->n[i] = 0;
    }
    mres = mres - (rval->n[mres-1]==0);
    mres = ma<0? -mres:mres;
    rval->size = mres;
    return res; 
}

B_bigint B_IntegralD_bigintD___rshift__(B_IntegralD_bigint wit, B_bigint a, int64_t b) {
    return B_bigint_rshift(a, b);
}

B_bigint B_bigint_rshift(B_bigint a, int64_t b) {
    zz_struct aval = a->val;
    int64_t ma = aval.size;
    int64_t bval = b;
    if (ma==0 || bval==0)
        return a;
    if (bval<0)  {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "bigint.__rshift__: negative shift count: %" PRId64, bval);
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    B_bigint res = malloc_bigint();
    zz_ptr rval = &res->val;
    int64_t shw = bval/64;
    int64_t shb = bval%64;
    int64_t mres = llabs(ma) - shw;
    // Every limb of a is shifted out, leaving the zero malloc_bigint returns.
    if (mres <= 0)
        return res;
    zz_fit(rval,mres);
    nn_shr(rval->n, aval.n + shw, mres, shb);
    mres = mres - (rval->n[mres-1]==0);
    mres = ma<0?-mres:mres;
    res->val.size = mres;
    return res; 
}
 
B_bigint B_IntegralD_bigintD___invert__(B_IntegralD_bigint wit, B_bigint a) {
    return B_bigint_invert(a);
}

B_bigint B_bigint_invert(B_bigint a) {
    B_bigint res0 = malloc_bigint();
    B_bigint res = malloc_bigint();
    B_bigint one = toB_bigint(1);
    zz_neg(&res0->val,&a->val);
    zz_sub(&res->val,&res0->val,&one->val);
    return res;
}


// LogicalB_bigint  ////////////////////////////////////////////////////////////////////////////////////////

// Returns the next limb of the two's complement form of a value, given
// the next limb m of its magnitude (0 past the magnitude) and its sign mask
// (0 for a value >= 0, all ones for a negative value). *carry starts as the
// low bit of the sign mask and carries the +1 of ~m + 1 upwards.
static inline word_t bigint_twocompl_limb(word_t m, word_t sign, word_t *carry) {
    word_t w = (m ^ sign) + *carry;
    *carry &= m == 0;
    return w;
}

enum bigint_bitwise_op { BIGINT_AND, BIGINT_OR, BIGINT_XOR };

static inline word_t bigint_bitwise_limb(enum bigint_bitwise_op op, word_t x, word_t y) {
    return op == BIGINT_AND ? x & y : op == BIGINT_OR ? x | y : x ^ y;
}

// Applies op to the two's complement forms of a and b. Past its magnitude
// an operand's limbs are all sign bits, so a non-negative operand of & or a
// negative operand of | fixes every result limb from its size upwards. The
// result is computed over the limbs that matter plus one, so its top limb
// holds only sign bits. A negative result is negated back to a magnitude
// over the same width; that magnitude is at most 2^(64*(n-1)), so it fits,
// and normalising strips its zero top limbs. Inlined into each operator so
// that op is a constant in the loops.
static inline __attribute__((always_inline))
B_bigint bigint_bitwise(B_bigint a, B_bigint b, enum bigint_bitwise_op op) {
    int64_t as = BSDNT_ABS(a->val.size), bs = BSDNT_ABS(b->val.size);
    word_t asign = a->val.size < 0 ? ~(word_t)0 : 0;
    word_t bsign = b->val.size < 0 ? ~(word_t)0 : 0;
    int64_t n = BSDNT_MAX(as, bs);
    if (op == BIGINT_AND && !(asign && bsign))
        n = asign ? bs : bsign ? as : BSDNT_MIN(as, bs);
    if (op == BIGINT_OR && (asign || bsign))
        n = !asign ? bs : !bsign ? as : BSDNT_MIN(as, bs);
    n++;
    B_bigint res = malloc_bigint();
    zz_fit(&res->val, n);
    word_t *r = res->val.n;
    int64_t i = 0;
    if (!asign && !bsign) {
        // Non-negative operands are their own two's complement forms. Past
        // the shorter one, & gives 0 and | and ^ copy the longer one.
        const word_t *longer = as > bs ? a->val.n : b->val.n;
        for (; i < BSDNT_MIN(as, bs); i++)
            r[i] = bigint_bitwise_limb(op, a->val.n[i], b->val.n[i]);
        for (; i < n - 1; i++)
            r[i] = longer[i];
        res->val.size = nn_normalise(r, n - 1);
        return res;
    }
    word_t acarry = asign & 1, bcarry = bsign & 1;
    for (; i < BSDNT_MIN(as, bs); i++)
        r[i] = bigint_bitwise_limb(op, bigint_twocompl_limb(a->val.n[i], asign, &acarry),
                                       bigint_twocompl_limb(b->val.n[i], bsign, &bcarry));
    for (; i < n; i++)
        r[i] = bigint_bitwise_limb(op, bigint_twocompl_limb(i < as ? a->val.n[i] : 0, asign, &acarry),
                                       bigint_twocompl_limb(i < bs ? b->val.n[i] : 0, bsign, &bcarry));
    bool neg = r[n-1] != 0;
    if (neg)
        nn_neg(r, r, n);
    n = nn_normalise(r, n);
    res->val.size = neg ? -n : n;
    return res;
}

B_bigint B_LogicalD_IntegralD_bigintD___and__(B_LogicalD_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_and(a, b);
}

B_bigint B_bigint_and(B_bigint a, B_bigint b) {
    if (a->val.size == 0 || b->val.size == 0)
        return toB_bigint(0);
    return bigint_bitwise(a, b, BIGINT_AND);
}

B_bigint B_LogicalD_IntegralD_bigintD___or__(B_LogicalD_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_or(a, b);
}

B_bigint B_bigint_or(B_bigint a, B_bigint b) {
    if (b->val.size == 0) return a;
    if (a->val.size == 0) return b;
    return bigint_bitwise(a, b, BIGINT_OR);
}

B_bigint B_LogicalD_IntegralD_bigintD___xor__(B_LogicalD_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_xor(a, b);
}

B_bigint B_bigint_xor(B_bigint a, B_bigint b) {
    if (b->val.size == 0) return a;
    if (a->val.size == 0) return b;
    return bigint_bitwise(a, b, BIGINT_XOR);
}

// B_MinusD_IntegralD_bigint  ////////////////////////////////////////////////////////////////////////////////////////

B_bigint B_MinusD_IntegralD_bigintD___sub__(B_MinusD_IntegralD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_sub(a, b);
}

B_bigint B_bigint_sub(B_bigint a, B_bigint b) {
    B_bigint res = malloc_bigint();
    zz_sub(&res->val,&a->val,&b->val);
    return res;
}


// B_DivD_bigint  ////////////////////////////////////////////////////////////////////////////////////////

B_float B_DivD_bigintD___truediv__(B_DivD_bigint wit, B_bigint a, B_bigint b) {
    return toB_float(B_bigint_truediv(a, b));
}

double B_bigint_truediv(B_bigint a, B_bigint b) {
    if (zz_equal(&b->val, &toB_bigint(0)->val))
        RAISE_EXC(&B_bigint_zero_division_error);
    zz_ptr aval = &a->val;
    zz_ptr bval = &b->val;
    B_bigint ared = malloc_bigint();
    B_bigint bred = malloc_bigint();
    B_bigint q = malloc_bigint();
    B_bigint r = malloc_bigint();
    B_bigint g = malloc_bigint();
    zz_gcd(&g->val,aval,bval);
    zz_div(&ared->val,aval,&g->val);
    zz_div(&bred->val,bval,&g->val);
    zz_divrem(&q->val,&r->val,&ared->val,&bred->val);
    return (B_floatG_new((B_atom)q) +  B_floatG_new((B_atom)r)/ B_floatG_new((B_atom)bred));
}

// B_OrdD_bigint  ////////////////////////////////////////////////////////////////////////////////////////

bool B_OrdD_bigintD___eq__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_eq(a, b);
}

bool B_bigint_eq(B_bigint a, B_bigint b) {
    if (a == b)
        return true;
    return zz_equal(&a->val,&b->val);
}

bool B_OrdD_bigintD___ne__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_ne(a, b);
}

bool B_bigint_ne(B_bigint a, B_bigint b) {
    if (a == b)
        return false;
    return !zz_equal(&a->val,&b->val);
}

bool B_OrdD_bigintD___lt__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_lt(a, b);
}

bool B_bigint_lt(B_bigint a, B_bigint b) {
    return zz_cmp(&a->val,&b->val) < 0;
}

bool B_OrdD_bigintD___le__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_le(a, b);
}

bool B_bigint_le(B_bigint a, B_bigint b) {
    return zz_cmp(&a->val,&b->val) <= 0;
}

bool B_OrdD_bigintD___gt__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_gt(a, b);
}

bool B_bigint_gt(B_bigint a, B_bigint b) {
    return zz_cmp(&a->val,&b->val) > 0;
}

bool B_OrdD_bigintD___ge__(B_OrdD_bigint wit, B_bigint a, B_bigint b) {
    return B_bigint_ge(a, b);
}

bool B_bigint_ge(B_bigint a, B_bigint b) {
    return zz_cmp(&a->val,&b->val) >= 0;
}

// B_HashableD_bigint ///////////////////////////////////////////////////////////////////////////////////////////////////////

B_NoneType B_HashableD_bigintD_hash(B_HashableD_bigint wit, B_bigint a, B_hasher h) {
    return B_bigint_hash(a, h);
}

B_NoneType B_bigint_hash(B_bigint a, B_hasher h) {
    int64_t sz = a->val.size;
    uint64_t data;
    if (sz==0)
        data = 0UL;
    else
        data = a->val.n[0];
    zig_hash_wyhash_update(h->_hasher, (const uint8_t *)&data, 8);
    return B_None;
}

int64_t fromB_bigint(B_bigint n) {
    int64_t sz = n->val.size;
    if (sz==0) return 0;
    uint64_t res = n->val.n[0];
    if (llabs(sz) > 1 || (sz > 0 && res > INT64_MAX) ||
        (sz < 0 && res > (UINT64_C(1) << 63))) {
        fprintf(stderr,"internal error: overflow in converting int to bounded int\n");
        exit(1);
    }
    return sz < 0 ? -(int64_t)(res - 1) - 1 : (int64_t)res;
}
            
B_bigint toB_bigint(int64_t n) {
    if (n >= 0 && n < 256)
        return &B_bigint_strs[n];
    else
        return malloc_bigint_word(n < 0 ? UINT64_C(0) - (uint64_t)n : (uint64_t)n,
                                  n < 0 ? -1 : 1);
}

B_bigint toB_bigint2(char *str) {
    B_bigint res = malloc_bigint();
    set_str(&res->val, (unsigned char *)str, strlen(str), NULL);
    return res;
}


// Conversion to strings /////////////////////////////////////////////////////////////////////////////

// These constants match the 64-bit BSDNT limbs configured by Acton.
int WORDSIZE = 64;
int POW10INWORD = 18; // Largest power of 10 that fits in a signed 64-bit integer
unsigned char POWINWORD[37] = {0,0,62,39,31,27,24,22,20,19,18,18,17,17,16,16,15,15,15,14,14,14,14,13,13,13,13,13,13,12,12,12,12,12,12,12,12};
//POWINWORD[b] is largest power of b that fits in a signed word
double CCCC = 9.805415291306852e-2;  // log2(WORDSIZE) - log2 (POW10INWORD) - log2 (log2(10))

// n is a valid digit in base b iff digvalue[n] < b.
unsigned char digvalue[256] = {
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
     0,  1,  2,  3,  4,  5,  6,  7,  8,  9, 99, 99, 99, 99, 99, 99,
    99, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24,
    25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 99, 99, 99, 99, 99,
    99, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24,
    25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
    99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99, 99,
};


int get_str0(bool ishead, zz_ptr n, zz_ptr dens[], int d, unsigned char *res, int pos) {
    if (d >= 0) {
        zz_ptr hi = acton_malloc(sizeof(zz_struct));
        zz_ptr lo = acton_malloc(sizeof(zz_struct));
        zz_init_fit(hi,dens[d]->size);
        zz_init_fit(lo,dens[d]->size);
        zz_divrem(hi, lo, n, dens[d]);
        if (hi->size==0 && ishead) {
            return get_str0(ishead, lo, dens, d-1, res, pos);
        } else {
            int newpos = get_str0(ishead, hi, dens, d-1, res, pos);
            return get_str0(false, lo, dens, d-1, res, newpos);
        }
    } else {
        // The leading chunk can be a whole limb, up to 20 decimal digits.
        char buf[21];
        // zz_divrem does not write the limbs of a zero result, and bsdnt
        // limbs are not zeroed (atomic), so check size before reading
        sprintf(buf, "%" PRIu64, n->size == 0 ? UINT64_C(0) : n->n[0]);
        int len = strlen(buf);
        if (ishead) {
            memcpy(&res[pos], buf, len);
            return pos + len;
        } else {
            memcpy(&res[pos + POW10INWORD - len], buf, len);
            return pos + POW10INWORD;
        }
    }
}


char * get_str(zz_ptr nval) {
    // The length estimate below takes log10 of the top limb, so skip any
    // zero top limbs.
    int64_t nlen = nn_normalise(nval->n, BSDNT_ABS(nval->size));
    if (nlen == 0)
        return "0";
    zz_ptr npos = acton_malloc(sizeof(zz_struct));
    zz_init_fit(npos,nlen);
    nn_copy(npos->n, nval->n, nlen);
    npos->size = nlen;
    int is_neg_n = nval->size < 0;
    int d;
    zz_ptr *dens;
    if (nlen == 1) {
        d = 0;
        dens = NULL;
    } else {
        d = ceil(log2((double)nlen) + CCCC);  //number of squarings
        dens = acton_malloc(d * sizeof(zz_ptr));
        dens[0] = acton_malloc(sizeof(zz_struct));
        zz_init_fit(dens[0], 1);
        zz_seti(dens[0], 10); 
        zz_powi(dens[0], dens[0], POW10INWORD);
        for (int i=1; i < d; i++) {
            dens[i] = acton_malloc(sizeof(zz_struct));
            zz_init_fit(dens[i], 2 * dens[i-1]->size);
            zz_mul(dens[i], dens[i-1], dens[i-1]);
        }
    }
    // strlen is for most n one more than necessary; this is a precaution for values of n where
    // the double value ... in ceil(...) is very close to an integer. So we often waste one byte.
    int strlen = ceil(log10((float)npos->n[nlen - 1]) + (nlen - 1) * WORD_BITS * log10(2) + is_neg_n) + 2;
    char *res = acton_malloc_atomic(strlen);
    memset(res,'0', strlen);
    int pos = 0;
    if (is_neg_n) {
        res[0] = '-';
        pos++;
    }
    int newpos = get_str0(true, npos, dens, d-1, (unsigned char *)res, pos);
    res[newpos] = '\0';
    return res;
}


int64_t set_str0(zz_ptr a, unsigned char *nstr, unsigned char base, int64_t parts) {
    // assert(parts > 0);
    if (parts == 1) {
        uint64_t val = 0;
        int i = 0;
        while (i < POWINWORD[base])
            val = val * base + digvalue[nstr[i++]];
        zz_seti(a, val);
        return POWINWORD[base];
    } else {
        int64_t hi = parts/2;
        int64_t lo = parts - hi;
        zz_ptr hires = acton_malloc(sizeof(zz_struct));
        zz_ptr lores = acton_malloc(sizeof(zz_struct));
        zz_init(hires);
        zz_init(lores);
        int64_t hidigs = set_str0(hires, nstr, base, hi);
        int64_t lodigs = set_str0(lores, &nstr[hi * POWINWORD[base]], base, lo);
        zz_seti(a, base);
        zz_powi(a, a, POWINWORD[base] * lo);
        zz_mul(a, a, hires);
        zz_add(a, a, lores);
        return hidigs + lodigs;
    }
}


// The byte at i of a string of n bytes, or 0 at and past its end: 0 is no
// space, sign, prefix or digit, so it ends every scan in set_str
static inline unsigned char byte_at(const unsigned char *s, int64_t n, int64_t i) {
    return i < n ? s[i] : 0;
}

// nbytes is the length of nstr. A str can contain NUL, so the digits must
// run to the end of the data, not just to a NUL.
int64_t set_str(zz_ptr a, unsigned char *nstr, int64_t nbytes, B_int intbase) {
    int64_t pre = 0;
    int sgn = 1;
    while(isspace(byte_at(nstr, nbytes, pre))) pre++;   // should leading spaces be allowed?
    if(byte_at(nstr, nbytes, pre)=='+')
        pre++;
    else if (byte_at(nstr, nbytes, pre)=='-') {
        sgn = -1;
        pre++;
    }
    int64_t len = 0;
    int64_t pre_len = pre;
    unsigned char basefromstr = 0;
    if (byte_at(nstr, nbytes, pre)=='0') {
        pre++;
        unsigned char c = byte_at(nstr, nbytes, pre);
        if (c=='x' || c=='X') {
            basefromstr = 16; pre++; pre_len += 2;
        } else if (c=='o' || c=='O') {
            basefromstr = 8; pre++; pre_len += 2;
        } else if (c=='b' || c=='B') {
            basefromstr = 2; pre++; pre_len += 2;
        } else
            len++;
    }
    unsigned char basefrompar = 0;
    if (!intbase)
        basefrompar = 0;
    else {
        int64_t baseval = fromB_int(intbase);
        if (baseval < 2 || baseval > 36) {
            char errmsg[1024];
            snprintf(errmsg, sizeof(errmsg), "integer type constructor: base parameter %" PRId64 " is out of range (must be between 2 and 36, inclusive)", baseval);
            RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
        } else
            basefrompar = (unsigned char)baseval;
    }
    unsigned char base;
    if (basefrompar==0) 
        base = basefromstr ? basefromstr : 10;
    else if (basefromstr==0) 
        base = basefrompar;
    else if (basefromstr != basefrompar) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "integer type constructor: base specified in str (%d) is in conflict with base in parameter base (%d)", basefromstr, basefrompar);
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    } else
        base = basefromstr; // which is equal to basefrompar
    while (digvalue[byte_at(nstr, nbytes, pre)] < base) {
        len++;
        pre++;
    }
    if (len == 0 || pre != nbytes) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "integer type constructor: string \"%.*s\" cannot be interpreted as an int in base %d", (int)(nbytes < 512 ? nbytes : 512), nstr, base);
        RAISE(B_ValueError, actStrFromCStringCopy(errmsg));
    }
    nstr += pre_len;
    
    int64_t parts = len / POWINWORD[base];
    int64_t offset =  len % POWINWORD[base];
    
    if (offset == 0) {
        set_str0(a, nstr, base, parts);
    } else {
        uint64_t headval = 0;
        int64_t partdigits = 0;
        int64_t i = 0;
        while (i < offset)
            headval = headval * base + digvalue[nstr[i++]];
        if (parts > 0) {
            zz_ptr res0 = acton_malloc(sizeof(zz_struct));
            zz_init(res0);
            partdigits = set_str0(res0, &nstr[offset], base, parts);
            zz_seti(a, base);
            zz_powi(a, a, POWINWORD[base] * parts);
            zz_muli(a, a, headval);
            zz_add(a, a, res0);
        } else {
            zz_seti(a, headval);
        }
    }
    a->size *= sgn;
    return pre; // we shouldn't return chars consumed since we throw exception if whole string not consumed.
}


// gcd functions from BSDNT //////////////////////////////////
B_bigint B_gcd(B_bigint a, B_bigint b) {
    B_bigint res = malloc_bigint();
    zz_gcd(&res->val, &a->val, &b->val);
    return res;
}

B_tuple B_xgcd(B_bigint a, B_bigint b) {
    B_bigint d = malloc_bigint();
    B_bigint s = malloc_bigint();
    B_bigint t = malloc_bigint();
    zz_xgcd(&d->val, &s->val, &t->val, &a->val, &b->val);
    return $NEWTUPLE(3, d, s, t);
}
    
uint64_t B_bigint_longs[256] = { 0, 1, 2, 3, 4, 5, 6, 7, 8, 9,
                                   10, 11, 12, 13, 14, 15, 16, 17, 18, 19,
                                   20, 21, 22, 23, 24, 25, 26, 27, 28, 29,
                                   30, 31, 32, 33, 34, 35, 36, 37, 38, 39,
                                   40, 41, 42, 43, 44, 45, 46, 47, 48, 49,
                                   50, 51, 52, 53, 54, 55, 56, 57, 58, 59,
                                   60, 61, 62, 63, 64, 65, 66, 67, 68, 69,
                                   70, 71, 72, 73, 74, 75, 76, 77, 78, 79,
                                   80, 81, 82, 83, 84, 85, 86, 87, 88, 89,
                                   90, 91, 92, 93, 94, 95, 96, 97, 98, 99,
                                   100, 101, 102, 103, 104, 105, 106, 107, 108, 109,
                                   110, 111, 112, 113, 114, 115, 116, 117, 118, 119,
                                   120, 121, 122, 123, 124, 125, 126, 127, 128, 129,
                                   130, 131, 132, 133, 134, 135, 136, 137, 138, 139,
                                   140, 141, 142, 143, 144, 145, 146, 147, 148, 149,
                                   150, 151, 152, 153, 154, 155, 156, 157, 158, 159,
                                   160, 161, 162, 163, 164, 165, 166, 167, 168, 169,
                                   170, 171, 172, 173, 174, 175, 176, 177, 178, 179,
                                   180, 181, 182, 183, 184, 185, 186, 187, 188, 189,
                                   190, 191, 192, 193, 194, 195, 196, 197, 198, 199,
                                   200, 201, 202, 203, 204, 205, 206, 207, 208, 209,
                                   210, 211, 212, 213, 214, 215, 216, 217, 218, 219,
                                   220, 221, 222, 223, 224, 225, 226, 227, 228, 229,
                                   230, 231, 232, 233, 234, 235, 236, 237, 238, 239,
                                   240, 241, 242, 243, 244, 245, 246, 247, 248, 249,
                                   250, 251, 252, 253, 254, 255 };

                           
struct B_bigint B_bigint_strs[256] =
                        {{&B_bigintG_methods, B_bigint_longs, 0, 1},
                         {&B_bigintG_methods, B_bigint_longs+1, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+2, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+3, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+4, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+5, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+6, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+7, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+8, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+9, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+10, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+11, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+12, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+13, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+14, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+15, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+16, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+17, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+18, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+19, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+20, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+21, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+22, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+23, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+24, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+25, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+26, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+27, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+28, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+29, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+30, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+31, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+32, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+33, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+34, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+35, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+36, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+37, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+38, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+39, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+40, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+41, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+42, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+43, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+44, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+45, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+46, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+47, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+48, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+49, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+50, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+51, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+52, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+53, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+54, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+55, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+56, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+57, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+58, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+59, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+60, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+61, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+62, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+63, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+64, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+65, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+66, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+67, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+68, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+69, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+70, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+71, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+72, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+73, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+74, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+75, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+76, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+77, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+78, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+79, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+80, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+81, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+82, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+83, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+84, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+85, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+86, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+87, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+88, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+89, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+90, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+91, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+92, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+93, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+94, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+95, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+96, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+97, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+98, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+99, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+100, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+101, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+102, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+103, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+104, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+105, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+106, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+107, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+108, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+109, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+110, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+111, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+112, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+113, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+114, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+115, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+116, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+117, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+118, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+119, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+120, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+121, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+122, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+123, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+124, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+125, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+126, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+127, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+128, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+129, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+130, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+131, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+132, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+133, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+134, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+135, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+136, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+137, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+138, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+139, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+140, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+141, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+142, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+143, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+144, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+145, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+146, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+147, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+148, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+149, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+150, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+151, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+152, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+153, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+154, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+155, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+156, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+157, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+158, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+159, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+160, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+161, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+162, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+163, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+164, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+165, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+166, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+167, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+168, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+169, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+170, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+171, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+172, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+173, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+174, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+175, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+176, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+177, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+178, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+179, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+180, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+181, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+182, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+183, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+184, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+185, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+186, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+187, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+188, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+189, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+190, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+191, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+192, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+193, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+194, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+195, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+196, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+197, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+198, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+199, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+200, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+201, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+202, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+203, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+204, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+205, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+206, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+207, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+208, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+209, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+210, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+211, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+212, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+213, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+214, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+215, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+216, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+217, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+218, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+219, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+220, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+221, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+222, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+223, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+224, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+225, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+226, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+227, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+228, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+229, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+230, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+231, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+232, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+233, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+234, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+235, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+236, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+237, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+238, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+239, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+240, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+241, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+242, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+243, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+244, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+245, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+246, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+247, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+248, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+249, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+250, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+251, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+252, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+253, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+254, 1, 1},
                         {&B_bigintG_methods, B_bigint_longs+255, 1, 1}};

// Show/Bool protocol entry points and legacy class-method shims.
B_DEFINE_SHOW(bigint)
B_DEFINE_BOOL(bigint)
