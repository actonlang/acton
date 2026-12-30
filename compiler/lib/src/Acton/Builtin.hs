-- Copyright (C) 2019-2021 Data Ductus AB
--
-- Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
--
-- 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
--
-- 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
--
-- 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
--
-- THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
--

module Acton.Builtin where

import Utils
import Acton.Syntax

selfKW                              = name "self"

initKW                              = name "__init__"
fromiterKW                          = name "__fromiter__"
fromatomKW                          = name "__fromatom__"
lenKW                               = name "__len__"
enterKW                             = name "__enter__"
exitKW                              = name "__exit__"
iterKW                              = name "__iter__"
nextKW                              = name "__next__"
containsKW                          = name "__contains__"
containsnotKW                       = name "__containsnot__"
getitemKW                           = name "__getitem__"
setitemKW                           = name "__setitem__"
delitemKW                           = name "__delitem__"
getsliceKW                          = name "__getslice__"
setsliceKW                          = name "__setslice__"
delsliceKW                          = name "__delslice__"
appendKW                            = name "append"
insertKW                            = name "insert"
reverseKW                           = name "reverse"
reversedKW                          = name "__reversed__"
setAddKW                            = name "add"
discardKW                           = name "discard"
boolKW                              = name "__bool__"
strKW                               = name "__str__"
reprKW                              = name "__repr__"
serializeKW                         = name "__serialize__"
deserializeKW                       = name "__deserialize__"
cleanupKW                           = name "__cleanup__"
resumeKW                            = name "__resume__"
getAttrKW                           = name "__get_attr__"
nameKW                              = name "name"

valueKWs                            = [boolKW, strKW, reprKW]
indexedKWs                          = [getitemKW, setitemKW, delitemKW]

iaddKW                              = name "__iadd__"
zeroKW                              = name "__zero__"
isubKW                              = name "__isub__"
imulKW                              = name "__imul__"
ipowKW                              = name "__ipow__"
itruedivKW                          = name "__itruediv__"
imodKW                              = name "__imod__"
ifloordivKW                         = name "__ifloordiv__"
ilshiftKW                           = name "__ilshift__"
irshiftKW                           = name "__irshift__"
iorKW                               = name "__ior__"
ixorKW                              = name "__ixor__"
iandKW                              = name "__iand__"

incrBinopKWs                        = [iaddKW, isubKW, imulKW, ipowKW, itruedivKW, imodKW, ifloordivKW,
                                       ilshiftKW, irshiftKW, iorKW, ixorKW, iandKW]

augopKWs                            = incrBinopKWs

addKW                               = name "__add__"
subKW                               = name "__sub__"
mulKW                               = name "__mul__"
powKW                               = name "__pow__"
truedivKW                           = name "__truediv__"
modKW                               = name "__mod__"
divmodKW                            = name "__divmod__"
floordivKW                          = name "__floordiv__"
lshiftKW                            = name "__lshift__"
rshiftKW                            = name "__rshift__"
orKW                                = name "__or__"
xorKW                               = name "__xor__"
andKW                               = name "__and__"

binopKWs                            = [addKW, subKW, mulKW, powKW, truedivKW, modKW, floordivKW,
                                       lshiftKW, rshiftKW, orKW, xorKW, andKW]

posKW                               = name "__pos__"
negKW                               = name "__neg__"
invertKW                            = name "__invert__"

unopKWs                             = [posKW, negKW, invertKW]

eqKW                                = name "__eq__"
neKW                                = name "__ne__"
ltKW                                = name "__lt__"
leKW                                = name "__le__"
gtKW                                = name "__gt__"
geKW                                = name "__ge__"
isKW                                = name "__is__"
isnotKW                             = name "__isnot__"

compareKWs                          = [eqKW, neKW, ltKW, leKW, gtKW, geKW, isKW, isnotKW]
eqordKWs                            = [eqKW, neKW, ltKW, leKW, gtKW, geKW] 

nBuiltin                            = name "__builtin__"
mBuiltin                            = ModName [nBuiltin]
gBuiltin n                          = GName mBuiltin n

nActor                              = name "Actor"
nValue                              = name "value"
nAtom                               = name "atom"
nObject                             = name "object"
nInt                                = name "int"
nI32                                = name "i32"
nI16                                = name "i16"
nI8                                 = name "i8"
nU64                                = name "u64"
nU32                                = name "u32"
nU16                                = name "u16"
nU8                                 = name "u8"
nU1                                 = name "u1"
nBigint                             = name "bigint"
nFloat                              = name "float"
nComplex                            = name "complex"
nBool                               = name "bool"
nCptr                               = name "cptr"
nStr                                = name "str"
nRepr                               = name "repr"
nBytes                              = name "bytes"
nBytearray                          = name "bytearray"
nRef                                = name "Ref"
nMsg                                = name "Msg"
nBaseException                      = name "BaseException"
nException                          = name "Exception"
nStopIteration                      = name "StopIteration"
nValueError                         = name "ValueError"
---
nRange                              = name "range"
nMap                                = name "map"
nFilter                             = name "filter"
nFlatmap                            = name "flatmap"
nLen                                = name "len"
nLength                             = name "length"
nPrint                              = name "print"
nPrintn                             = name "printn"
nDict                               = name "dict"
nFlatdict                           = name "flatdict"
nIDict                              = name "idict"
nList                               = name "list"
nIList                              = name "ilist"
nArray                              = name "array"
nBitarray                           = name "bitarray"
nBitset                             = name "bitset"
nMaybe                              = name "maybe"
nJust                               = name "just"
nNothing                            = name "nothing"
nSetT                               = name "set"
nISetT                              = name "iset"
nSlice                              = name "slice"
nIterator                           = name "Iterator"
---
nISequence                          = name "ISequence"
nSequence                           = name "Sequence"
nMapping                            = name "Mapping"
nSetP                               = name "Set"
nIIndexed                           = name "IIndexed"
nMutIndexed                         = name "MutIndexed"
nIndexed                            = name "Indexed"
nISliceable                         = name "ISliceable"
nSliceable                          = name "Sliceable"
nHashable                           = name "Hashable"
nPlus                               = name "Plus"
nMinus                              = name "Minus"
nTimes                              = name "Times"
nDiv                                = name "Div"
nNumber                             = name "Number"
nReal                               = name "Real"
nRealFloat                          = name "RealFloat"
nRational                           = name "Rational"
nIntegral                           = name "Integral"
nLogical                            = name "Logical"
nEq                                 = name "Eq"
nOrd                                = name "Ord"
nIdentity                           = name "Identity"
nCollection                         = name "Collection"
nContainer                          = name "Container"
nIterable                           = name "Iterable"
nContextManager                     = name "ContextManager"
nShow                               = name "Show"
nBoolProtocol                       = name "Bool"
nArrayElement                       = name "ArrayElement"
---
nTuple                              = name "tuple"
nNoneType                           = name "NoneType"
nNone                               = name "None"
nTrue                               = name "True"
nFalse                              = name "False"

qnActor                             = gBuiltin nActor
qnValue                             = gBuiltin nValue
qnAtom                              = gBuiltin nAtom
qnObject                            = gBuiltin nObject
qnInt                               = gBuiltin nInt
qnI32                               = gBuiltin nI32
qnI16                               = gBuiltin nI16
qnI8                                = gBuiltin nI8
qnU64                               = gBuiltin nU64
qnU32                               = gBuiltin nU32
qnU16                               = gBuiltin nU16
qnU8                                = gBuiltin nU8
qnU1                                = gBuiltin nU1
qnBigint                            = gBuiltin nBigint
qnFloat                             = gBuiltin nFloat
qnComplex                           = gBuiltin nComplex
qnBool                              = gBuiltin nBool
qnCptr                              = gBuiltin nCptr
qnStr                               = gBuiltin nStr
qnRepr                              = gBuiltin nRepr
qnBytes                             = gBuiltin nBytes
qnBytearray                         = gBuiltin nBytearray
qnRef                               = gBuiltin nRef
qnMsg                               = gBuiltin nMsg
qnBaseException                     = gBuiltin nBaseException
qnException                         = gBuiltin nException
qnStopIteration                     = gBuiltin nStopIteration
qnValueError                        = gBuiltin nValueError
---
qnRange                             = gBuiltin nRange
qnMap                               = gBuiltin nMap
qnFilter                            = gBuiltin nFilter
qnFlatmap                           = gBuiltin nFlatmap
qnLen                               = gBuiltin nLen
qnPrint                             = gBuiltin nPrint
qnPrintn                            = gBuiltin nPrintn
qnDict                              = gBuiltin nDict
qnFlatdict                          = gBuiltin nFlatdict
qnIDict                             = gBuiltin nIDict
qnList                              = gBuiltin nList
qnIList                             = gBuiltin nIList
qnArray                             = gBuiltin nArray
qnBitarray                          = gBuiltin nBitarray
qnBitset                            = gBuiltin nBitset
qnMaybe                             = gBuiltin nMaybe
qnJust                              = gBuiltin nJust
qnNothing                           = gBuiltin nNothing
qnSetT                              = gBuiltin nSetT
qnISetT                             = gBuiltin nISetT
qnSlice                             = gBuiltin nSlice
qnIterator                          = gBuiltin nIterator
---
qnISequence                         = gBuiltin nISequence
qnSequence                          = gBuiltin nSequence
qnMapping                           = gBuiltin nMapping
qnSetP                              = gBuiltin nSetP
qnIIndexed                          = gBuiltin nIIndexed
qnMutIndexed                        = gBuiltin nMutIndexed
qnIndexed                           = gBuiltin nIndexed
qnISliceable                        = gBuiltin nISliceable
qnSliceable                         = gBuiltin nSliceable
qnHashable                          = gBuiltin nHashable
qnPlus                              = gBuiltin nPlus
qnMinus                             = gBuiltin nMinus
qnTimes                             = gBuiltin nTimes
qnDiv                               = gBuiltin nDiv
qnNumber                            = gBuiltin nNumber
qnReal                              = gBuiltin nReal
qnRealFloat                         = gBuiltin nRealFloat
qnRational                          = gBuiltin nRational
qnIntegral                          = gBuiltin nIntegral
qnLogical                           = gBuiltin nLogical
qnEq                                = gBuiltin nEq
qnOrd                               = gBuiltin nOrd
qnIdentity                          = gBuiltin nIdentity
qnCollection                        = gBuiltin nCollection
qnContainer                         = gBuiltin nContainer
qnIterable                          = gBuiltin nIterable
qnContextManager                    = gBuiltin nContextManager
qnShow                              = gBuiltin nShow
qnBoolProtocol                      = gBuiltin nBoolProtocol
qnArrayElement                      = gBuiltin nArrayElement
---
qnTuple                             = gBuiltin nTuple
qnNoneType                          = gBuiltin nNoneType
qnNone                              = gBuiltin nNone
qnTrue                              = gBuiltin nTrue
qnFalse                             = gBuiltin nFalse

cActor                              = TC qnActor []
tActor                              = tCon cActor
cValue                              = TC qnValue []
cAtom                               = TC qnAtom []
cObject                             = TC qnObject []
cInt                                = TC qnInt []
cI32                                = TC qnI32 []
cI16                                = TC qnI16 []
cI8                                 = TC qnI8 []
cU64                                = TC qnU64 []
cU32                                = TC qnU32 []
cU16                                = TC qnU16 []
cU8                                 = TC qnU8 []
cU1                                 = TC qnU1 []
cBigint                             = TC qnBigint []
cFloat                              = TC qnFloat []
cComplex                            = TC qnComplex []
cBool                               = TC qnBool []
cCptr                               = TC qnCptr []
cStr                                = TC qnStr []
cRepr                               = TC qnRepr []
cBytes                              = TC qnBytes []
cBytearray                          = TC qnBytearray []
cRef                                = TC qnRef []
cMsg a                              = TC qnMsg [a]
cList a                             = TC qnList [a]
cIList a                            = TC qnIList [a]
cArray a                            = TC qnArray [a]
cBitarray                           = TC qnBitarray []
cBitset                             = TC qnBitset []
cMaybe a                            = TC qnMaybe [a]
cJust a                             = TC qnJust [a]
cNothing a                          = TC qnNothing [a]
cDict a b                           = TC qnDict [a,b]
cIDict a b                          = TC qnIDict [a,b]
cSet a                              = TC qnSetT [a]
cISet a                             = TC qnISetT [a]
cSlice                              = TC qnSlice []
cRange                              = TC qnRange []
cMap a b                            = TC qnMap [a,b]
cFilter a                           = TC qnFilter [a]
cFlatmap a b                        = TC qnFlatmap [a,b]
cIterator a                         = TC qnIterator [a]
cBaseException                      = TC qnBaseException []
cException                          = TC qnException []
cStopIteration                      = TC qnStopIteration []
cValueError                         = TC qnValueError []
---
pISequence a                        = TC qnISequence [a]
pSequence a                         = TC qnSequence [a]
pMapping a b                        = TC qnMapping [a,b]
pSet a                              = TC qnSetP [a]
pIIndexed a b                       = TC qnIIndexed [a,b]
pMutIndexed a b                     = TC qnMutIndexed [a,b]
pIndexed a b                        = TC qnIndexed [a,b]
pISliceable a                       = TC qnISliceable [a]
pSliceable a                        = TC qnSliceable [a]
pHashable                           = TC qnHashable []
pPlus                               = TC qnPlus []
pMinus                              = TC qnMinus []
pTimes a                            = TC qnTimes [a]
pDiv a                              = TC qnDiv [a]
pNumber                             = TC qnNumber []
pReal                               = TC qnReal []
pRealFloat                          = TC qnRealFloat []
pRational                           = TC qnRational []
pIntegral                           = TC qnIntegral []
pLogical                            = TC qnLogical []
pEq                                 = TC qnEq []
pOrd                                = TC qnOrd []
pIdentity                           = TC qnIdentity []
pCollection a                       = TC qnCollection [a]
pContainer a                        = TC qnContainer [a]
pIterable a                         = TC qnIterable [a]
pContextManager                     = TC qnContextManager []
pShow                               = TC qnShow []
pBoolProtocol                       = TC qnBoolProtocol []

tValue                              = tCon cValue
tAtom                               = tCon cAtom
tObject                             = tCon cObject
tInt                                = tCon cInt
tI32                                = tCon cI32
tI16                                = tCon cI16
tI8                                 = tCon cI8
tU64                                = tCon cU64
tU32                                = tCon cU32
tU16                                = tCon cU16
tU8                                 = tCon cU8
tU1                                 = tCon cU1
fixedIntegralTypes                  = [tInt, tI32, tI16, tI8, tU64, tU32, tU16, tU8, tU1]
tBigint                             = tCon cBigint
tFloat                              = tCon cFloat
tComplex                            = tCon cComplex
tBool                               = tCon cBool
tCptr                               = tCon cCptr
tStr                                = tCon cStr
tBytes                              = tCon cBytes
tBytearray                          = tCon cBytearray
tRef                                = tCon cRef
tMsg a                              = tCon (cMsg a)
tList a                             = tCon (cList a)
tIList a                            = tCon (cIList a)
tArray a                            = tCon (cArray a)
tBitarray                           = tCon cBitarray
tBitset                             = tCon cBitset
tMaybe a                            = tCon (cMaybe a)
tJust a                             = tCon (cJust a)
tNothing a                          = tCon (cNothing a)
tDict a b                           = tCon (cDict a b)
tFlatdict a b                       = tCon (TC qnFlatdict [a,b])
tIDict a b                          = tCon (cIDict a b)
tSet a                              = tCon (cSet a)
tISet a                             = tCon (cISet a)
tSlice                              = tCon cSlice
tRange                              = tCon cRange
tMap a b                            = tCon (cMap a b)
tFilter a                           = tCon (cFilter a)
tFlatmap a b                        = tCon (cFlatmap a b)
tIterator a                         = tCon (cIterator a)
tBaseException                      = tCon cBaseException
tException                          = tCon cException
tStopIteration                      = tCon cStopIteration
tValueError                         = tCon cValueError

---

tSequenceW self a                   = tCon (TC qnSequence [self,a])
tMappingW self a b                  = tCon (TC qnMapping [self, a, b])
tSetW self a                        = tCon (TC qnSetP [self, a])
tCollectionW self a                 = tCon (TC qnCollection [self, a])
tHashableW self                     = tCon (TC qnHashable [self])

witSequenceList                     = gBuiltin (Derived nSequence nList)
witSetSet                           = gBuiltin (Derived nSetP nSetT)
witMappingDict                      = gBuiltin (Derived nMapping nDict)
witIterableIterator                 = gBuiltin (Derived nIterable nIterator)
