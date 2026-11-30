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

static struct B_NotImplementedError B_complex_fromatom_not_implemented_error =
    STATIC_EXCEPTION(B_NotImplementedError, "__fromatom__ not implemented for complex");
static struct B_ZeroDivisionError B_complex_truediv_zero_error =
    STATIC_EXCEPTION(B_ZeroDivisionError, "complex truediv: divisor is zero");

B_complex toB_complex(complex double c) {
    B_complex res = acton_malloc_atomic(sizeof(struct B_complex));
    res->$class = &B_complexG_methods;
    res->val = c;
    return res;
}

B_complex B_complexG_new(B_Number wit, $WORD c) {
    B_complex self = acton_new(sizeof(struct B_complex), &B_complexG_methods, GC_I_PTRFREE);
    B_complexD___init__(self, wit, c);
    return self;
}

B_complex B_complexD_from_real_imag (B_Real wit1, B_Real wit2, $WORD real, $WORD imag) {
    double re = wit1->$class->__float__(wit1, real);
    double im = wit2->$class->__float__(wit2, imag);
    return toB_complex(re + im * _Complex_I);
}

B_NoneType B_complexD___init__(B_complex self, B_Number wit, $WORD c){
    self->val = wit->$class->__complx__(wit,c)->val;
    return B_None;
}

void B_complexD___serialize__(B_complex c,$Serial$state state) {
    $ROW row = $add_header(COMPLEX_ID,2,state);
    double re = creal(c->val);
    double im = cimag(c->val);
    memcpy(row->blob,&re,sizeof(double));
    memcpy(row->blob+1,&im,sizeof(double));
}

B_complex B_complexD___deserialize__(B_complex self, $Serial$state state) {
    $ROW this = state->row;
    state->row =this->next;
    state->row_no++;
    double re, im;
    memcpy(&re,this->blob,sizeof(double));
    memcpy(&im,this->blob+1,sizeof(double));
    return toB_complex(re + im * _Complex_I);
}

bool B_complex_bool(B_complex n) {
    return n->val != 0.0;
}

B_str B_complex_str(B_complex c) {
    return $FORMAT("%f + %f*I", creal(c->val), cimag(c->val));
}

B_str B_complex_repr(B_complex c) {
    return $FORMAT("%f + %f*I", creal(c->val), cimag(c->val));
}

// B_NumberD_complex  ////////////////////////////////////////////////////////////////////////////////////////

B_complex B_NumberD_complexD___add__(B_NumberD_complex wit, B_complex a, B_complex b) {
    return B_complex_add(a, b);
}

B_complex B_complex_add(B_complex a, B_complex b) {
    return toB_complex(a->val + b->val);
}

B_complex B_NumberD_complexD___zero__(B_NumberD_complex wit) {
    return B_complex_zero();
}

B_complex B_complex_zero(void) {
    return toB_complex(0.0);
}

B_complex B_NumberD_complexD___complex__(B_NumberD_complex wit, B_complex c) {
    return B_complex_complex(c);
}

B_complex B_complex_complex(B_complex c) {
    return c;
}

B_complex B_NumberD_complexD___mul__(B_NumberD_complex wit, B_complex a, B_complex b) {
    return B_complex_mul(a, b);
}

B_complex B_complex_mul(B_complex a, B_complex b) {
    return toB_complex(a->val * b->val);
}

B_complex B_NumberD_complexD___fromatom__(B_NumberD_complex wit, B_atom a) {
    return B_complex_fromatom(a);
}

B_complex B_complex_fromatom(B_atom a) {
    RAISE_EXC(&B_complex_fromatom_not_implemented_error);
    return B_None;
}

B_complex B_NumberD_complexD___pow__(B_NumberD_complex wit, B_complex a, B_complex b) {
    return B_complex_pow(a, b);
}

B_complex B_complex_pow(B_complex a, B_complex b) {
    return toB_complex(cpow(a->val,b->val));
}

B_complex B_NumberD_complexD___neg__(B_NumberD_complex wit, B_complex c) {
    return B_complex_neg(c);
}

B_complex B_complex_neg(B_complex c) {
    return toB_complex(-c->val);
}

B_complex B_NumberD_complexD___pos__(B_NumberD_complex wit, B_complex c) {
    return B_complex_pos(c);
}

B_complex B_complex_pos(B_complex c) {
    return c;
}

$WORD B_NumberD_complexD_real(B_NumberD_complex wit, B_complex c, B_Real wit2) {
    return B_complex_real(c, wit2);
}

$WORD B_complex_real(B_complex c, B_Real wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)to$float(creal(c->val)));
}

$WORD B_NumberD_complexD_imag(B_NumberD_complex wit, B_complex c, B_Real wit2) {
    return B_complex_imag(c, wit2);
}

$WORD B_complex_imag(B_complex c, B_Real wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)to$float(cimag(c->val)));
}

$WORD B_NumberD_complexD___abs__(B_NumberD_complex wit, B_complex c, B_Real wit2) {
    return B_complex_abs(c, wit2);
}

$WORD B_complex_abs(B_complex c, B_Real wit2) {
    return wit2->$class->__fromatom__(wit2,(B_atom)to$float(cabs(c->val)));
}

B_complex B_NumberD_complexD_conjugate(B_NumberD_complex wit, B_complex c) {
    return B_complex_conjugate(c);
}

B_complex B_complex_conjugate(B_complex c) {
    return toB_complex(conj(c->val));
}

// B_DivD_complex /////////////////////////////////////////////////////////////////////////////////////////

B_complex B_DivD_complexD___truediv__(B_DivD_complex wit, B_complex a, B_complex b) {
    return B_complex_truediv(a, b);
}

B_complex B_complex_truediv(B_complex a, B_complex b) {
    if (b->val == 0.0) {
        RAISE_EXC(&B_complex_truediv_zero_error);
    }
    return toB_complex(a->val/b->val);
}

// B_MinusD_NumberD_complex  ////////////////////////////////////////////////////////////////////////////////////////

B_complex B_MinusD_NumberD_complexD___sub__(B_MinusD_NumberD_complex wit, B_complex a, B_complex b) {
    return B_complex_sub(a, b);
}

B_complex B_complex_sub(B_complex a, B_complex b) {
    return toB_complex(a->val - b->val);
}
// B_EqD_complex  ////////////////////////////////////////////////////////////////////////////////////////

bool B_EqD_complexD___eq__(B_EqD_complex wit, B_complex a, B_complex b) {
    return B_complex_eq(a, b);
}

bool B_complex_eq(B_complex a, B_complex b) {
    return creal(a->val) == creal(b->val) && cimag(a->val) == cimag(b->val);
}

bool B_EqD_complexD___ne__(B_EqD_complex wit, B_complex a, B_complex b) {
    return B_complex_ne(a, b);
}

bool B_complex_ne(B_complex a, B_complex b) {
    return !B_complex_eq(a, b);
}


// B_HashableD_complex  ////////////////////////////////////////////////////////////////////////////////////////

B_NoneType B_HashableD_complexD_hash(B_HashableD_complex wit, B_complex a, B_hasher h) {
    return B_complex_hash(a, h);
}

B_NoneType B_complex_hash(B_complex a, B_hasher h) {
    // Complex equality treats positive and negative zero as equal in each
    // component, so their hash contributions must be identical as well.
    double parts[2];
    B_complex_hash_parts(a->val, parts);
    zig_hash_wyhash_update(h->_hasher, (const uint8_t *)parts, sizeof(parts));
    return B_None;
}

// Show/Bool protocol entry points and legacy class-method shims.
B_DEFINE_SHOW(complex)
B_DEFINE_BOOL(complex)
