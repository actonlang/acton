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

module Acton.Prim where

import Utils
import Pretty
import Acton.Syntax
import Acton.Builtin
import Acton.Names
import Acton.NameInfo

nPrim               = name "$"
mPrim               = ModName [nPrim]
gPrim s             = GName mPrim (name s)

primKW s            = name ("$" ++ s)

primProc            = gPrim "proc"
primAction          = gPrim "action"
primMut             = gPrim "mut"
primPure            = gPrim "pure"

cProc r t           = TC primProc [r,t]
cAction r t         = TC primAction [r,t]
cMut r t            = TC primMut [r,t]
cPure r t           = TC primPure [r,t]

attr_call_          = name "__call__"
attr_asyn_          = name "__asyn__"
attr_eval_          = name "__eval__"

primR               = gPrim "R"
primCont            = gPrim "Cont"

primPureToAction    = gPrim "PURE_TO_ACTION"
primCompleted       = gPrim "COMPLETED"

primASYNCf          = gPrim "ASYNCf"
primAFTERf          = gPrim "AFTERf"
primAFTER_NOWf      = gPrim "AFTER_NOWf"
primAWAITf          = gPrim "AWAITf"

primASYNCc          = gPrim "ASYNCc"
primAFTERc          = gPrim "AFTERc"
primAFTER_NOWc      = gPrim "AFTER_NOWc"
primAWAITc          = gPrim "AWAITc"

primASYNC           = gPrim "ASYNC"
primAFTER           = gPrim "AFTER"
primAFTER_NOW       = gPrim "AFTER_NOW"
primAWAIT           = gPrim "AWAIT"

primPUSH_Cc         = gPrim "PUSH_Cc"
primPUSHF_Cc        = gPrim "PUSHF_Cc"
primPUSH_C          = gPrim "PUSH_C"
primPUSHF_C         = gPrim "PUSHF_C"
primPOP_C           = gPrim "POP_C"
primDROP_C          = gPrim "DROP_C"

primPUSH            = gPrim "PUSH"
primPUSHF           = gPrim "PUSHF"
primPOP             = gPrim "POP"
primDROP            = gPrim "DROP"
primRAISE           = gPrim "RAISE"
primExceptionShow   = gPrim "exceptionShow"
primLengthValue     = gPrim "LENGTH_VALUE"

-- Retain the type until inference has selected a literal or an enclosing
-- length parameter. Normalization turns the expression into an int.
eLengthValue t      = eCall (tApp (eQVar primLengthValue) [t]) []

lengthParamName v   = Internal Witness (packText ("length_" ++ nstr (tvname v))) 0
lengthFieldName n   = Derived n (name "stored")

primSEQ             = gPrim "SEQ"
primBRK             = gPrim "BRK"
primCNT             = gPrim "CNT"
primRET             = gPrim "RET"

tSEQ                = tCon $ TC primSEQ []
tBRK                = tCon $ TC primBRK []
tCNT                = tCon $ TC primCNT []
tRET                = tCon $ TC primRET []

primASSERT          = gPrim "ASSERT"
primNEWACTOR        = gPrim "NEWACTOR"
primInstallFinalizer = gPrim "InstallFinalizer"
primConstructionBegin = gPrim "ConstructionBegin"
primConstructionEnter = gPrim "ConstructionEnter"
primConstructionEnd = gPrim "ConstructionEnd"
primConstructionAbort = gPrim "ConstructionAbort"
primConstructionStartup = gPrim "ConstructionStartup"


attr_finalizer      = name "GCfinalizer"

primISINSTANCE      = gPrim "ISINSTANCE"
primISINSTANCE0     = gPrim "ISINSTANCE0"
primCONSTCONT       = gPrim "CONSTCONT"
primCAST            = gPrim "CAST"

eCAST t t' e        = eCall (tApp (eQVar primCAST) [t,t']) [e]

primFORMAT          = gPrim "FORMAT"

primRContc          = gPrim "R_CONTc"
primRCont           = gPrim "R_CONT"

primRFail           = gPrim "R_FAIL"

primEqOpt           = gPrim "EqOpt"
primShowOpt         = gPrim "ShowOpt"
primBoolOpt         = gPrim "BoolOpt"
primEqTuple         = gPrim "EqTuple"
primOrdTuple        = gPrim "OrdTuple"
primHashableTuple   = gPrim "HashableTuple"
primShowTuple       = gPrim "ShowTuple"
primShowTupleJoin   = gPrim "ShowTupleJoin"
primBoolTuple       = gPrim "BoolTuple"

primIdentityActor   = gPrim "IdentityActor"

primWEqNone         = gPrim "wEqNone"
primWShowNone       = gPrim "wShowNone"
primWBoolNone       = gPrim "wBoolNone"

witIntegralInt      = GName mPrim $ Derived (deriveQ qnIntegral) $ Derived (deriveQ qnInt) suffixWitness
witIntegralBigint  = GName mPrim $ Derived (deriveQ qnIntegral) $ Derived (deriveQ qnBigint) suffixWitness

primISNOTNONE       = gPrim "ISNOTNONE"
primISNOTNONE0      = gPrim "ISNOTNONE0"
primISNONE          = gPrim "ISNONE"
primISNONE0         = gPrim "ISNONE0"

primSKIPRESc        = gPrim "SKIPRESc"
primSKIPRES         = gPrim "SKIPRES"

primCell            = gPrim "Cell"
tCell t             = tCon $ TC primCell [t]

cellKW              = name "cell"

tR                  = tCon $ TC primR []
tCont t             = tCon $ TC primCont [t]

primWrappedP        = gPrim "Wrapped"
pWrapped x          = TC primWrappedP [x]
primUnwrappedP      = gPrim "Unwrapped"
pUnwrapped x        = TC primUnwrappedP [x]
primUnwrapped_P     = gPrim "Unwrapped_"
pUnwrapped_ x       = TC primUnwrapped_P [x]

callProtocols       = [primWrappedP, primUnwrappedP, primUnwrapped_P]

primWrappedC        = gPrim "WrappedC"
tWrapped s x        = tCon $ TC primWrappedC [s,x]

attrVal             = name "val"
attrWrap            = name "wrap"
attrUnwrap          = name "unwrap"
attrUnwrap_         = name "unwrap_"

primWrapProc        = gPrim "wWrapProc"
primWrapAction      = gPrim "wWrapAction"
primWrapMut         = gPrim "wWrapMut"
primWrapPure        = gPrim "wWrapPure"
primWrapCom         = gPrim "wWrapCom"

primUnwrapProc      = gPrim "wUnwrapProc"
primUnwrapAction    = gPrim "wUnwrapAction"
primUnwrapMut       = gPrim "wUnwrapMut"
primUnwrapCom       = gPrim "wUnwrapCom"
primUnwrapPure      = gPrim "wUnwrapPure"

primUnwrap_Proc     = gPrim "wUnwrap_Proc"
primUnwrap_Action   = gPrim "wUnwrap_Action"
primUnwrap_Mut      = gPrim "wUnwrap_Mut"
primUnwrap_Com      = gPrim "wUnwrap_Com"
primUnwrap_Pure     = gPrim "wUnwrap_Pure"

wrapWitnesses       = [primWrapAction, primWrapProc, primWrapMut, primWrapCom, primWrapPure]
unwrapWitnesses     = [primUnwrapAction, primUnwrapProc, primUnwrapMut, primUnwrapCom, primUnwrapPure]
unwrap_Witnesses    = [primUnwrap_Action, primUnwrap_Proc, primUnwrap_Mut, primUnwrap_Com, primUnwrap_Pure]
callWitnesses       = wrapWitnesses ++ unwrapWitnesses ++ unwrap_Witnesses

primWRAP            = gPrim "WRAP"

primMkSet           = gPrim "mkSet"
primMkDict          = gPrim "mkDict"
primAnnot           = gPrim "annot"

primRaiseValueError = gPrim "raiseValueError"

annot t_ann ann t e = eCall (tApp (eQVar primAnnot) [t_ann, t]) [ann, e]

unAnnot t_ann (Call _ (TApp _ (Var _ n) [t,_]) (PosArg w (PosArg e PosNil)) KwdNil)
  | n == primAnnot && t == t_ann    = (w, e)

primEnv             = [     (noq primPureToAction, NDef scPureToAction NoDec Nothing),
                            (noq primCompleted,    NDef scCompleted NoDec Nothing),
                            (noq primASYNCf,        NDef scASYNCf NoDec Nothing),
                            (noq primAFTERf,        NDef scAFTERf NoDec Nothing),
                            (noq primAFTER_NOWf,    NDef scAFTERf NoDec Nothing),
                            (noq primAWAITf,        NDef scAWAITf NoDec Nothing),

                            (noq primASYNCc,        NDef scASYNCc NoDec Nothing),
                            (noq primAFTERc,        NDef scAFTERc NoDec Nothing),
                            (noq primAFTER_NOWc,    NDef scAFTERc NoDec Nothing),
                            (noq primAWAITc,        NDef scAWAITc NoDec Nothing),

                            (noq primASYNC,         NDef scASYNC NoDec Nothing),
                            (noq primAFTER,         NDef scAFTER NoDec Nothing),
                            (noq primAFTER_NOW,     NDef scAFTER NoDec Nothing),
                            (noq primAWAIT,         NDef scAWAIT NoDec Nothing),

                            (noq primPUSH_Cc,       NDef scPUSH_Cc NoDec Nothing),
                            (noq primPUSHF_Cc,      NDef scPUSHF_Cc NoDec Nothing),
                            (noq primPUSH_C,        NDef scPUSH_C NoDec Nothing),
                            (noq primPUSHF_C,       NDef scPUSHF_C NoDec Nothing),
                            (noq primPOP_C,         NDef scPOP_C NoDec Nothing),
                            (noq primDROP_C,        NDef scDROP_C NoDec Nothing),

                            (noq primPUSH,          NDef scPUSH NoDec Nothing),
                            (noq primPUSHF,         NDef scPUSHF NoDec Nothing),
                            (noq primPOP,           NDef scPOP NoDec Nothing),
                            (noq primDROP,          NDef scDROP NoDec Nothing),
                            (noq primRAISE,         NDef scRAISE NoDec Nothing),
                            (noq primExceptionShow, NDef scExceptionShow NoDec Nothing),
                            (noq primLengthValue,   NDef scLengthValue NoDec Nothing),

                            (noq primSEQ,           clSEQ),
                            (noq primBRK,           clBRK),
                            (noq primCNT,           clCNT),
                            (noq primRET,           clRET),

                            (noq primASSERT,        NDef scASSERT NoDec Nothing),
                            (noq primNEWACTOR,      NDef scNEWACTOR NoDec Nothing),
                            (noq primInstallFinalizer, NDef scGCfinalizer NoDec Nothing),
                            (noq primConstructionBegin, NDef (monotype $ tFun0 [] tActor) NoDec Nothing),
                            (noq primConstructionEnter, NDef (monotype $ tFun0 [tActor] tNone) NoDec Nothing),
                            (noq primConstructionEnd, NDef (monotype $ tFun0 [tActor] tNone) NoDec Nothing),
                            (noq primConstructionAbort, NDef (monotype $ tFun0 [tActor,tBaseException] tNone) NoDec Nothing),
                            (noq primConstructionStartup, NDef scConstructionStartup NoDec Nothing),


                            (noq primISINSTANCE,    NDef scISINSTANCE NoDec Nothing),
                            (noq primISINSTANCE0,   NDef scISINSTANCE NoDec Nothing),
                            (noq primCAST,          NDef scCAST NoDec Nothing),
                            (noq primCONSTCONT,     NDef scCONSTCONT NoDec Nothing),

                            (noq primFORMAT,        NDef scFORMAT NoDec Nothing),

                            (noq primProc,          clProc),
                            (noq primAction,        clAction),
                            (noq primMut,           clMut),
                            (noq primPure,          clPure),

                            (noq primR,             clR),
                            (noq primCont,          clCont),

                            (noq primCell,          clCell),

                            (noq primRContc,        NDef scRContc NoDec Nothing),
                            (noq primRCont,         NDef scRCont NoDec Nothing),
                            (noq primRFail,         NDef scRFail NoDec Nothing),

                            (noq primEqOpt,         clEqOpt),
                            (noq primShowOpt,       clOptWit qnShow),
                            (noq primBoolOpt,       clOptWit qnBoolProtocol),
                            (noq primEqTuple,       clEqTuple),
                            (noq primOrdTuple,      clOrdTuple),
                            (noq primHashableTuple, clHashableTuple),
                            (noq primShowTuple,     clTupleWit qnShow),
                            (noq primShowTupleJoin, NDef scShowTupleJoin NoDec Nothing),
                            (noq primBoolTuple,     clBoolTuple),
                            (noq primIdentityActor, clIdentityActor),

                            (noq primWEqNone,       NVar tEqNone),
                            (noq primWShowNone,     NVar (tCon $ TC qnShow [tNone])),
                            (noq primWBoolNone,     NVar (tCon $ TC qnBoolProtocol [tNone])),
                            (noq witIntegralInt,    NVar tIntegralInt),

                            (noq primISNOTNONE,     NDef scISNOTNONE NoDec Nothing),
                            (noq primISNONE,        NDef scISNONE NoDec Nothing),
                            (noq primISNOTNONE0,    NDef scISNOTNONE NoDec Nothing),
                            (noq primISNONE0,       NDef scISNONE NoDec Nothing),

                            (noq primSKIPRESc,      NDef scSKIPRESc NoDec Nothing),
                            (noq primSKIPRES,       NDef scSKIPRES NoDec Nothing),

                            (noq primWrappedP,      prWrapped),
                            (noq primUnwrappedP,    prUnwrapped),
                            (noq primUnwrapped_P,   prUnwrapped_),
                            (noq primWrappedC,      clWrapped),

                            (noq primWRAP,          NDef scWRAP NoDec Nothing),

                            (noq primMkSet,         NDef scMkSet NoDec Nothing),
                            (noq primMkDict,        NDef scMkDict NoDec Nothing),
                            (noq primAnnot,         NDef scAnnot NoDec Nothing),
                            (noq primRaiseValueError,NDef scRaiseValueError NoDec Nothing)
                      ]

--  class $Cont[T] (value): pass
--      __call__    : proc(T) -> $R
clCont              = NClass [qbind t] (leftpath [cValue]) te NoDec Nothing
  where te          = [ (attr_call_, NSig (monotype $ tFun fxProc (posRow (tVar t) posNil) kwdNil tR) NoDec Nothing) ]
        t           = TV KType (name "T")

--  class $proc[R,T] (value):
--      __call__    : proc($Cont[T], *R) -> $R
clProc              = NClass [qbind r, qbind t] (leftpath [cValue]) te NoDec Nothing
  where te          = [ (attr_call_, NSig (monotype $ tFun fxProc (posRow (tVar t) (tVar r)) kwdNil tR) NoDec Nothing) ]
        r           = TV PRow (name "R")
        t           = TV KType (name "T")

--  class $action[R,T] (value):
--      __asyn__    : action(*R) -> T
clAction            = NClass [qbind r, qbind t] (leftpath [cValue]) te NoDec Nothing
  where te          = [ (attr_asyn_, NSig (monotype $ tFun fxAction (tVar r) kwdNil (tVar t)) NoDec Nothing) ]
        r           = TV PRow (name "R")
        t           = TV KType (name "T")


--  class $mut[R,T] ($proc[R,T], value):
--      __eval__    : mut(*R) -> T
clMut               = NClass [qbind r, qbind t] (leftpath [ cProc (tVar r) (tVar t), cValue]) te NoDec Nothing
  where te          = [ (attr_eval_, NSig (monotype $ tFun fxMut (tVar r) kwdNil (tVar t)) NoDec Nothing) ]
        r           = TV PRow (name "R")
        t           = TV KType (name "T")

--  class $pure[R,T] ($mut[R,T], $proc[R,T], value):
--      __eval__    : pure(*R) -> T
clPure              = NClass [qbind r, qbind t] (leftpath [ cMut (tVar r) (tVar t), cProc (tVar r) (tVar t), cValue]) te NoDec Nothing
  where te          = [ (attr_eval_, NSig (monotype $ tFun fxPure (tVar r) kwdNil (tVar t)) NoDec Nothing) ]
        r           = TV PRow (name "R")
        t           = TV KType (name "T")

--  class $Cell[A] (object, value):
--      cell        : A
--      __init__    : (A) -> None
clCell              = NClass [qbind a] (leftpath [cObject, cValue]) te NoDec Nothing
  where te          = [ (cellKW, NSig (monotype $ tVar a) Property Nothing),
                        (initKW, NDef (monotype $ tFun fxPure (posRow (tVar a) posNil) kwdNil tNone) NoDec Nothing) ]
        a           = TV KType (name "A")


--  class $SEQ (BaseException, value):
--      __init__ : () -> None
clSEQ               = NClass [] (leftpath [cBaseException, cValue]) te NoDec Nothing
  where te          = [ (initKW, NSig (monotype $ tFun fxPure posNil kwdNil tNone) NoDec Nothing) ]

--  class $BRK (BaseException, value):
--      __init__ : () -> None
clBRK               = NClass [] (leftpath [cBaseException, cValue]) te NoDec Nothing
  where te          = [ (initKW, NSig (monotype $ tFun fxPure posNil kwdNil tNone) NoDec Nothing) ]

--  class $CNT (BaseException, value):
--      __init__ : () -> None
clCNT               = NClass [] (leftpath [cBaseException, cValue]) te NoDec Nothing
  where te          = [ (initKW, NSig (monotype $ tFun fxPure posNil kwdNil tNone) NoDec Nothing) ]

--  class $RET (BaseException, value):
--      @property
--      val      : value
--      __init__ : (value) -> None
clRET               = NClass [] (leftpath [cBaseException, cValue]) te NoDec Nothing
  where te          = [ (attrVal, NSig (monotype tValue) Property Nothing),
                        (initKW,  NSig (monotype $ tFun fxPure (posRow tValue posNil) kwdNil tNone) NoDec Nothing) ]


--  class $R (): pass
clR                 = NClass [] [] [] NoDec Nothing

-- Generic function adapter, eliminated by Transform before code generation.
scPureToAction      = tSchema (map qbind [a,b,c]) $ tFun0 [fun fxPure] (fun fxAction)
  where fun fx      = tFun fx (tVar a) (tVar b) (tVar c)
        a           = TV PRow (name "A")
        b           = TV KRow (name "B")
        c           = TV KType (name "C")

-- $COMPLETED : [C] => action(C) -> C
-- The source result is C; the action calling convention returns Msg[C].
scCompleted         = tSchema [qbind c] $ tFun fxAction (posRow (tVar c) posNil) kwdNil (tVar c)
  where c           = TV KType (name "C")

--  $ASYNCf         : [A] => action(B_Actor, proc()->A) -> A
scASYNCf            = tSchema [qbind a] tASYNC
  where tASYNC      = tFun fxAction (posRow tActor $ posRow tFun' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tFun'       = tFun fxProc posNil kwdNil (tVar a)

--  $AFTERf         : [A] => action(int, proc()->A) -> A
scAFTERf            = tSchema [qbind a] tAFTER
  where tAFTER      = tFun fxAction (posRow tFloat $ posRow tFun' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tFun'       = tFun fxProc posNil kwdNil (tVar a)

--  $AWAITf         : [A] => proc(Msg[A]) -> A
scAWAITf            = tSchema [qbind a] tAWAIT
  where tAWAIT      = tFun fxProc (posRow (tMsg $ tVar a) posNil) kwdNil (tVar a)
        a           = TV KType $ name "T"


--  $ASYNCc         : [A] => action(B_Actor, proc(proc(A)->$R)->$R) -> A
scASYNCc            = tSchema [qbind a] tASYNC
  where tASYNC      = tFun fxAction (posRow tActor $ posRow tCont' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tCont'      = tFun fxProc (posRow tCont'' posNil) kwdNil tR
        tCont''     = tFun fxProc (posRow (tVar a) posNil) kwdNil tR

--  $AFTERc         : [A] => action(int, proc(proc(A)->$R)->$R) -> A
scAFTERc            = tSchema [qbind a] tAFTER
  where tAFTER      = tFun fxAction (posRow tFloat $ posRow tCont' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tCont'      = tFun fxProc (posRow tCont'' posNil) kwdNil tR
        tCont''     = tFun fxProc (posRow (tVar a) posNil) kwdNil tR

--  $AWAITc         : [A] => proc(proc(A)->$R, Msg[A]) -> $R
scAWAITc            = tSchema [qbind a] tAWAIT
  where tAWAIT      = tFun fxProc (posRow tCont' $ posRow (tMsg $ tVar a) posNil) kwdNil tR
        a           = TV KType $ name "A"
        tCont'      = tFun fxProc (posRow (tVar a) posNil) kwdNil tR


--  $ASYNC          : [A] => action(B_Actor, $Cont[$Cont[A]]) -> A
scASYNC             = tSchema [qbind a] tASYNC
  where tASYNC      = tFun fxAction (posRow tActor $ posRow tCont' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tCont'      = tCont tCont''
        tCont''     = tCont (tVar a)

--  $AFTER          : [A] => action(int, $Cont[$Cont[A]]) -> A
scAFTER             = tSchema [qbind a] tAFTER
  where tAFTER      = tFun fxAction (posRow tFloat $ posRow tCont' posNil) kwdNil (tVar a)
        a           = TV KType $ name "A"
        tCont'      = tCont tCont''
        tCont''     = tCont (tVar a)

--  $AWAIT          : [A] => proc($Cont[A], Msg[A]) -> $R
scAWAIT             = tSchema [qbind a] tAWAIT
  where tAWAIT      = tFun fxProc (posRow tCont' $ posRow (tMsg $ tVar a) posNil) kwdNil tR
        a           = TV KType $ name "A"
        tCont'      = tCont (tVar a)



--  $PUSH_Cc        : pure (proc(bool)->$R) -> None
scPUSH_Cc           = tSchema [] tPUSH_C
  where tPUSH_C     = tFun fxPure (posRow tCont' posNil) kwdNil tNone
        tCont'      = tFun fxProc (posRow tBool posNil) kwdNil tR

--  $PUSH_FCc       : pure (proc(bool)->$R) -> None
scPUSHF_Cc          = tSchema [] tPUSHF_C
  where tPUSHF_C    = tFun fxPure (posRow tCont' posNil) kwdNil tNone
        tCont'      = tFun fxProc (posRow tBool posNil) kwdNil tR

--  $PUSH_C         : pure ($Cont[bool]) -> None
scPUSH_C            = tSchema [] tPUSH_C
  where tPUSH_C     = tFun fxPure (posRow (tCont tBool) posNil) kwdNil tNone

--  $PUSHF_C        : pure ($Cont[bool]) -> None
scPUSHF_C           = tSchema [] tPUSHF_C
  where tPUSHF_C    = tFun fxPure (posRow (tCont tBool) posNil) kwdNil tNone

--  $POP_C          : pure () -> BaseExceptiom
scPOP_C             = tSchema [] tPOP_C
  where tPOP_C      = tFun fxPure posNil kwdNil tBaseException

--  $DROP_C         : pure () -> None
scDROP_C            = tSchema [] tDROP_C
  where tDROP_C     = tFun fxPure posNil kwdNil tNone

--  $PUSH           : () -> bool
scPUSH              = tSchema [] tPUSH
  where tPUSH       = tFun fxPure posNil kwdNil tBool

--  $PUSHF          : () -> bool
scPUSHF             = tSchema [] tPUSHF
  where tPUSHF      = tFun fxPure posNil kwdNil tBool

--  $POP            : () -> BaseException
scPOP               = tSchema [] tPOP
  where tPOP        = tFun fxPure posNil kwdNil tBaseException

--  $DROP           : () -> None
scDROP              = tSchema [] tDROP
  where tDROP       = tFun fxPure posNil kwdNil tNone

--  $RAISE          : [A] => (BaseException) -> A   (never returns)
scRAISE             = tSchema [qbind a] tRAISE
  where tRAISE      = tFun fxPure (posRow tBaseException posNil) kwdNil (tVar a)
        a           = TV KType (name "A")

scLengthValue       = tSchema [qbind (TV KLength (name "N"))] (tFun fxPure posNil kwdNil tInt)

-- Keep diagnostic evidence on the exception, across erased catches and awaits.
scExceptionShow     = tSchema [QBind a [cBaseException]] $
                        tFun fxPure (posRow (tCon $ TC qnShow [tVar a]) $ posRow (tVar a) posNil) kwdNil (tVar a)
  where a           = TV KType $ name "A"


--  $ASSERT         : pure (bool, ?str) -> None
scASSERT            = tSchema [] tASSERT
  where tASSERT     = tFun fxPure (posRow tBool $ posRow (tOpt tStr) posNil) kwdNil tNone

--  $NEWACTOR       : [A(B_Actor)] => pure () -> A
scNEWACTOR          = tSchema [QBind a [cActor]] tNEWACTOR
  where tNEWACTOR   = tFun fxPure posNil kwdNil (tVar a)
        a           = TV KType $ name "A"

-- ConstructionStartup : com(Actor) -> None
scConstructionStartup = monotype $ tFun fxCom (posRow tActor posNil) kwdNil tNone

--  $GCfinalizer    : [A(B_Actor)] => pure (A) -> None
scGCfinalizer       = tSchema [QBind a [cActor]] tGCfin
  where tGCfin      = tFun fxPure (posRow (tVar a) posNil) kwdNil tNone
        a           = TV KType $ name "A"

--  $ISINSTANCE     : pure (struct, _) -> bool
scISINSTANCE        = tSchema [] tISINSTANCE
  where tISINSTANCE = tFun fxPure (posRow tValue $ posRow tWild posNil) kwdNil tNone

--  $CAST           : [A, B] => (A) -> B
scCAST              = tSchema [qbind a, qbind b] tCAST
  where tCAST       = tFun fxPure (posRow (tVar a) posNil) kwdNil (tVar b)
        a           = TV KType $ name "A"
        b           = TV KType $ name "B"

--  $CONSTCONT      : [A] => (A, $Cont[A]) -> $Cont[tNone]
scCONSTCONT         = tSchema [qbind a] tCONSTCONT
  where tCONSTCONT  = tFun fxPure (posRow (tVar a) $ posRow tCont' posNil) kwdNil tCont''
        tCont'      = tCont (tVar a)
        tCont''     = tCont tNone
        a           = TV KType $ name "A"

--  $FORMAT         : [P] => (str, (*P)) -> str
scFORMAT            = tSchema [qbind p] tFORMAT
  where tFORMAT     = tFun fxPure (posRow tStr $ posRow (tTuple (tVar p) kwdNil) posNil) kwdNil tStr
        p           = TV KType $ name "P"

--  $R_CONTc        : [A] => proc(proc(A)->$R, A) -> $R
scRContc            = tSchema [qbind a] tRCont
  where tRCont      = tFun fxProc (posRow tCont' $ posRow (tVar a) posNil) kwdNil tR
        tCont'      = tFun fxProc (posRow (tVar a) posNil) kwdNil tR
        a           = TV KType $ name "A"

--  $R_CONT         : [A] => proc($Cont[A], A) -> $R
scRCont             = tSchema [qbind a] tRCont
  where tRCont      = tFun fxProc (posRow tCont' $ posRow (tVar a) posNil) kwdNil tR
        tCont'      = tCont (tVar a)
        a           = TV KType $ name "A"

--  $R_FAIL         : proc(BaseException) -> $R
scRFail             = tSchema [] tRFail
  where tRFail      = tFun fxProc (posRow tBaseException posNil) kwdNil tR


-- Optional witnesses capture the corresponding witness for the present value.
clEqOpt             = clOptWit qnEq
clOptWit qn         = NClass [qbind a] (leftpath [TC qn [tOpt $ tVar a]]) clTEnv NoDec Nothing
  where clTEnv      = [ (initKW, NDef scInit NoDec Nothing) ]
        scInit      = tSchema [] $ tFun fxPure (posRow (tCon $ TC qn [tVar a]) posNil) kwdNil tNone
        a           = TV KType (name "A")

--  class $EqTuple[W,P,K] (Eq[(*P,**K)]): pass, likewise for Ord, Hashable and Show.
--  W is the row of component witnesses for (*P,**K), passed to __init__ as one tuple
clEqTuple           = clTupleWit qnEq
clOrdTuple          = clTupleWit qnOrd
clHashableTuple     = clTupleWit qnHashable

-- Internal composition of structural tuple evidence. Solver supplies the
-- concatenated result type; all three types are tuples, with no new class or
-- serialization representation required by this operation.
scShowTupleJoin     = tSchema (map qbind [a,b,c]) $ tFun fxPure
                        (foldr posRow posNil [showOf a, showOf b]) kwdNil (showOf c)
  where a = TV KType (name "A")
        b = TV KType (name "B")
        c = TV KType (name "C")
        showOf v = tCon $ TC qnShow [tVar v]

clTupleWit qn       = NClass [qbind w, qbind p, qbind k] (leftpath [TC qn [tTuple (tVar p) (tVar k)]]) clTEnv NoDec Nothing
  where clTEnv      = [ (initKW, NDef scInit NoDec Nothing) ]
        scInit      = tSchema [] $ tFun fxPure (posRow (tTuple (tVar w) kwdNil) posNil) kwdNil tNone
        w           = TV PRow (name "W")
        p           = TV PRow (name "P")
        k           = TV KRow (name "K")

-- Tuple truth depends only on size. No component evidence is needed, even for
-- open rows; the native constructor returns one stateless singleton witness.
clBoolTuple         = NClass [qbind p, qbind k] (leftpath [TC qnBoolProtocol [tTuple (tVar p) (tVar k)]]) clTEnv NoDec Nothing
  where clTEnv      = [ (initKW, NDef (tSchema [] $ tFun fxPure posNil kwdNil tNone) NoDec Nothing) ]
        p           = TV PRow (name "P")
        k           = TV KRow (name "K")

optionalWits        :: [(QName, QName)]
optionalWits        = [ (qnEq, primEqOpt), (qnShow, primShowOpt), (qnBoolProtocol, primBoolOpt) ]

noneWits            :: [(QName, QName)]
noneWits            = [ (qnEq, primWEqNone), (qnShow, primWShowNone), (qnBoolProtocol, primWBoolNone) ]

-- The protocols the solver can derive for a closed tuple type, by structural
-- induction over its components, and the prim witness classes implementing them.
tupleWits           :: [(QName, QName)]
tupleWits           = [ (qnEq, primEqTuple), (qnOrd, primOrdTuple), (qnHashable, primHashableTuple), (qnShow, primShowTuple) ]

tupleProtos         :: [PCon]
tupleProtos         = pBoolProtocol : [ TC n [] | (n,_) <- tupleWits ]

--  class $IdentityActor (Identity[B_Actor]): pass
clIdentityActor     = NClass [] (leftpath [TC qnIdentity [tActor]]) [] NoDec Nothing           -- methods not modelled

--  w$EqNone        : Eq[None]
tEqNone             = tCon $ TC qnEq [tNone]

--  $Integral$Int$witness : Integral[int]
tIntegralInt        = tCon $ TC qnIntegral [tInt]

--  $Integral$Bigint$witness : Integral[bigint]
tIntegralBigint     = tCon $ TC qnIntegral [tBigint]


--  $ISNOTNONE      : [A] => pure (?A) -> bool
scISNOTNONE         = tSchema [qbind a] tISNOTNONE
  where tISNOTNONE  = tFun fxPure (posRow (tOpt $ tVar a) posNil) kwdNil tBool
        a           = TV KType (name "A")

--  $ISNONE         : [A] => pure (?A) -> bool
scISNONE            = tSchema [qbind a] tISNONE
  where tISNONE     = tFun fxPure (posRow (tOpt $ tVar a) posNil) kwdNil tBool
        a           = TV KType (name "A")

--  $SKIPRESc       : [A] => pure(proc(None)->$R) -> proc(A)->$R
scSKIPRESc          = tSchema [qbind a] tSKIPRES
  where tSKIPRES    = tFun fxPure (posRow tCont' posNil) kwdNil tCont''
        tCont'      = tFun fxProc (posRow tNone posNil) kwdNil tR
        tCont''     = tFun fxProc (posRow (tVar a) posNil) kwdNil tR
        a           = TV KType $ name "A"

--  $SKIPRES        : [X,A] => pure($Cont[None]) -> $Cont[A]
scSKIPRES           = tSchema [qbind a] tSKIPRES
  where tSKIPRES    = tFun fxPure (posRow tCont' posNil) kwdNil tCont''
        tCont'      = tCont tNone
        tCont''     = tCont (tVar a)
        a           = TV KType $ name "A"


--  $MkSet          : [A] => (Hashable[A], set[A]) -> set[A]
scMkSet             = tSchema [qbind a] tMkSet
  where tMkSet      = tFun fxPure (posRow tHashableA (posRow (tSet (tVar a)) posNil)) kwdNil (tSet (tVar a))
        tHashableA  = tCon (TC qnHashable [tVar a])
        a           = TV KType $ name "A"

--  $MkDict         : [A] => (Hashable[A], dict[A]) -> dict[A]
scMkDict            = tSchema [qbind a, qbind b] tMkDict
  where tMkDict     = tFun fxPure (posRow tHashableA (posRow (tDict (tVar a) (tVar b)) posNil)) kwdNil (tDict (tVar a)(tVar b))
        tHashableA  = tCon (TC qnHashable [tVar a])
        a           = TV KType $ name "A"
        b           = TV KType $ name "B"

--  $annot : [A,B] => (A,B) -> B
scAnnot             = tSchema [qbind a, qbind b] tAnnot
  where tAnnot      = tFun fxPure (posRow (tVar a) (posRow (tVar b) posNil)) kwdNil (tVar b)
        a           = TV KType $ name "A"
        b           = TV KType $ name "B"

scRaiseValueError   = tSchema [qbind a] tRaiseValErr
  where tRaiseValErr= tFun fxPure (posRow tStr posNil) kwdNil (tVar a)
        a           = TV KType (name "A")
        
--  $WRAP           : [A,B,C] => (B_Actor, proc(*A,**B)->C) -> action(*A,**B)->C
scWRAP              = tSchema [qbind a, qbind b, qbind c] tWRAP
  where tWRAP       = tFun0 [tActor, abcFun fxProc] (abcFun fxAction)
        abcFun fx   = tFun fx (tVar a) (tVar b) (tVar c)
        a           = TV KType (name "A")
        b           = TV KType (name "B")
        c           = TV KType (name "C")

-- $Wrapped[X].wrap : [A,B,C] => (Actor, X(*A,**B)->C) -> Self(*A,**B)->C
prWrapped           = NProto [qbind x] [] [(attrWrap, NSig sc Static Nothing)] Nothing
  where sc          = tSchema [qbind a, qbind b, qbind c] $
                        tFun0 [tActor, tFun (tVar x) (tVar a) (tVar b) (tVar c)]
                              (tFun (tVar fxSelf) (tVar a) (tVar b) (tVar c))
        x           = TV KFX (name "X")
        a           = TV PRow (name "A")
        b           = TV KRow (name "B")
        c           = TV KType (name "C")

-- $Unwrapped[X].unwrap : [A,B,C] => (Self(*A,**B)->C) -> X(*A,**B)->C
prUnwrapped         = NProto [qbind x] [] [(attrUnwrap, NSig sc Static Nothing)] Nothing
  where sc          = tSchema [qbind a, qbind b, qbind c] $
                        tFun0 [tFun (tVar fxSelf) (tVar a) (tVar b) (tVar c)]
                              (tFun (tVar x) (tVar a) (tVar b) (tVar c))
        x           = TV KFX (name "X")
        a           = TV PRow (name "A")
        b           = TV KRow (name "B")
        c           = TV KType (name "C")

-- $Unwrapped_[X].unwrap_ : [A,B,C] => (Self(*A,**B)->C) -> X(*A,**B)->Msg[C]
-- Transform may erase the Msg promise for non-actions, since the compiler only
-- introduces unwrap_ at discarded calls.
prUnwrapped_        = NProto [qbind x] [] [(attrUnwrap_, NSig sc Static Nothing)] Nothing
  where sc          = tSchema [qbind a, qbind b, qbind c] $
                        tFun0 [tFun (tVar fxSelf) (tVar a) (tVar b) (tVar c)]
                              (tFun (tVar x) (tVar a) (tVar b) (tMsg $ tVar c))
        x           = TV KFX (name "X")
        a           = TV PRow (name "A")
        b           = TV KRow (name "B")
        c           = TV KType (name "C")

clWrapped           = NClass [qbind s, qbind x] []
                        [(attrWrap, NDef sc NoDec Nothing)] NoDec Nothing
  where sc          = tSchema [qbind a, qbind b, qbind c] $
                        tFun0 [tActor, tFun (tVar x) (tVar a) (tVar b) (tVar c)]
                              (tFun (tVar s) (tVar a) (tVar b) (tVar c))
        s           = TV KFX (name "S")
        x           = TV KFX (name "X")
        a           = TV PRow (name "A")
        b           = TV KRow (name "B")
        c           = TV KType (name "C")

primWits            =
    [ WInst [] fxAction (pWrapped fxProc)    primWrapAction    [Left (noQ "_")]
    , WInst [] fxProc   (pWrapped fxProc)    primWrapProc      [Left (noQ "_")]
    , WInst [] fxMut    (pWrapped fxMut)     primWrapMut       [Left (noQ "_")]
    , WInst [] fxCom    (pWrapped fxCom)     primWrapCom       [Left (noQ "_")]
    , WInst [] fxPure   (pWrapped fxPure)    primWrapPure      [Left (noQ "_")]

    , WInst [] fxAction (pUnwrapped fxProc)  primUnwrapAction  [Left (noQ "_")]
    , WInst [] fxProc   (pUnwrapped fxProc)  primUnwrapProc    [Left (noQ "_")]
    , WInst [] fxMut    (pUnwrapped fxMut)   primUnwrapMut     [Left (noQ "_")]
    , WInst [] fxCom    (pUnwrapped fxCom)   primUnwrapCom     [Left (noQ "_")]
    , WInst [] fxPure   (pUnwrapped fxPure)  primUnwrapPure    [Left (noQ "_")]

    , WInst [] fxAction (pUnwrapped_ fxCom)  primUnwrap_Action [Left (noQ "_")]
    , WInst [] fxProc   (pUnwrapped_ fxProc) primUnwrap_Proc   [Left (noQ "_")]
    , WInst [] fxMut    (pUnwrapped_ fxMut)  primUnwrap_Mut    [Left (noQ "_")]
    , WInst [] fxCom    (pUnwrapped_ fxCom)  primUnwrap_Com    [Left (noQ "_")]
    , WInst [] fxPure   (pUnwrapped_ fxPure) primUnwrap_Pure   [Left (noQ "_")]
    ]


isPUSH (Call _ (Var _ x) _ _)   = x `elem` [primPUSH,primPUSHF]
isPUSH _                        = False

isPUSHF (Call _ (Var _ x) _ _)  = x == primPUSHF
isPUSHF _                       = False

isRAISE (Call _ (TApp _ (Var _ x) _) _ _) = x == primRAISE
isRAISE (Call _ (Var _ x) _ _)  = x == primRAISE
isRAISE _                       = False
