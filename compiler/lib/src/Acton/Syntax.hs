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

{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, FlexibleContexts, DeriveGeneric, DeriveAnyClass #-}
module Acton.Syntax where

import Utils
import qualified Data.Binary
import Data.Persist (Persist)
import qualified Data.Persist
import qualified Data.Set
import qualified Data.HashMap.Strict as M
import qualified Data.Hashable
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Short (ShortText)
import qualified Data.Text.Short as TS
import Data.Char
import Data.Word (Word8)
import Numeric (readHex, readOct)
import GHC.Generics (Generic)
import Control.DeepSeq
import Prelude hiding((<>))

version :: [Int]
version = [0,55]

data Module     = Module        { modname::ModName, imps::[Import], mdoc::Maybe String, mbody::Suite } deriving (Eq,Show,Generic,NFData)

data Import     = Import        { iloc::SrcLoc, moduls::[ModuleItem] }
                | FromImport    { iloc::SrcLoc, modul::ModName, items::[ImportItem] }
                | FromImportAll { iloc::SrcLoc, modul::ModName }
                deriving (Show,Read,NFData,Generic)

type Suite      = [Stmt]

data Stmt       = Expr          { sloc::SrcLoc, expr::Expr }
                | Assign        { sloc::SrcLoc, patterns::[Pattern], expr::Expr }
                | MutAssign     { sloc::SrcLoc, target::Target, expr::Expr }
                | AugAssign     { sloc::SrcLoc, target::Target, aop::Aug, expr::Expr }
                | Assert        { sloc::SrcLoc, expr::Expr, optExpr::Maybe Expr }
                | Pass          { sloc::SrcLoc }
                | Delete        { sloc::SrcLoc, target::Target }
                | Return        { sloc::SrcLoc, optExpr::Maybe Expr }
                | Break         { sloc::SrcLoc }
                | Continue      { sloc::SrcLoc }
                | If            { sloc::SrcLoc, branches::[Branch], els::Suite }
                | While         { sloc::SrcLoc, expr::Expr, body::Suite, els::Suite }
                | For           { sloc::SrcLoc, pattern::Pattern, expr::Expr, body::Suite, els::Suite }
                | Try           { sloc::SrcLoc, body::Suite, handlers::[Handler], els::Suite, finally::Suite }
                | With          { sloc::SrcLoc, witems::[WithItem], body::Suite }
                | Data          { sloc::SrcLoc, mbpat::Maybe Pattern, dsuite::Suite }
                | VarAssign     { sloc::SrcLoc, patterns::[Pattern], expr::Expr }
                | After         { sloc::SrcLoc, fromNow::Bool, expr::Expr, expr2::Expr }
                | Signature     { sloc::SrcLoc, vars::[Name], typ::TSchema, dec::Deco }
                | Decl          { sloc::SrcLoc, decls::[Decl] }
                deriving (Show,Read,NFData,Generic)

data ActorKind = Abstract | Concrete deriving (Eq,Show,Read,NFData,Generic)

-- Hidden initializer parameters may be added without making an actor concrete.
data ActorParams p k = ActorParams ActorKind p k deriving (Eq,Show,Read,NFData,Generic)

mapActorParams :: (p -> p') -> (k -> k') -> ActorParams p k -> ActorParams p' k'
mapActorParams f g (ActorParams a p k) = ActorParams a (f p) (g k)

data Decl       = Def           { dloc::SrcLoc, dname:: Name, qbinds::QBinds, pos::PosPar, kwd::KwdPar, ann::Maybe Type, dbody::Suite, deco::Deco, dfx::TFX, ddoc::Maybe String }
                | Actor         { dloc::SrcLoc, dname:: Name, qbinds::QBinds, actorParams::ActorParams PosPar KwdPar, bounds::[TCon], actorInit::Maybe Expr, dbody::Suite, deco::Deco, ddoc::Maybe String }
                | Class         { dloc::SrcLoc, dname:: Name, qbinds::QBinds, bounds::[TCon], dbody::Suite, deco::Deco, ddoc::Maybe String }
                | Protocol      { dloc::SrcLoc, dname:: Name, qbinds::QBinds, bounds::[PCon], dbody::Suite, ddoc::Maybe String }
                | Typedef       { dloc::SrcLoc, dname:: Name, qbinds::QBinds, texp::Type, ddoc::Maybe String }
                | Extension     { dloc::SrcLoc, qbinds::QBinds, tycon::TCon, bounds::[PCon], dbody::Suite, ddoc::Maybe String }
                deriving (Show,Read,NFData,Generic)

data Expr       = Var           { eloc::SrcLoc, var::QName }
                | Int           { eloc::SrcLoc, ival::Integer, lexeme::String }
                | Float         { eloc::SrcLoc, dval::Double, lexeme::String }
                | Imaginary     { eloc::SrcLoc, dval::Double, lexeme::String }
                | Bool          { eloc::SrcLoc, bval::Bool }
                | None          { eloc::SrcLoc }
                | NotImplemented{ eloc::SrcLoc }
                | Ellipsis      { eloc::SrcLoc }
                | Strings       { eloc::SrcLoc, sval::[String] }
                | BStrings      { eloc::SrcLoc, sval::[String] }
                | Embed         { eloc::SrcLoc, epath::String, efile::Maybe (Integer, String) }  -- size and SHA-256 of the file, Nothing from the parser
                | Call          { eloc::SrcLoc, fun::Expr, pargs::PosArg, kargs::KwdArg }
                | Let           { eloc::SrcLoc, suit::Suite, exp1::Expr }
                | TApp          { eloc::SrcLoc, fun::Expr, targs::[Type] }
                | Async         { eloc::SrcLoc, exp1::Expr }
                | Await         { eloc::SrcLoc, exp1::Expr }
                | Index         { eloc::SrcLoc, exp1::Expr, index::Expr }
                | Slice         { eloc::SrcLoc, exp1::Expr, slice::Sliz }
                | Cond          { eloc::SrcLoc, exp1::Expr, cond::Expr, exp2::Expr }
                | IsInstance    { eloc::SrcLoc, exp1::Expr, classref::QName }
                | BinOp         { eloc::SrcLoc, exp1::Expr, bop::Binary, exp2::Expr }
                | CompOp        { eloc::SrcLoc, exp1::Expr, ops::[OpArg] }
                | UnOp          { eloc::SrcLoc, uop::Unary, exp1::Expr }
                | Dot           { eloc::SrcLoc, exp1::Expr, attr::Name }
                | Rest          { eloc::SrcLoc, exp1::Expr, attr::Name }
                | DotI          { eloc::SrcLoc, exp1::Expr, ival::Integer }
                | RestI         { eloc::SrcLoc, exp1::Expr, ival::Integer }
                | Opt           { eloc::SrcLoc, exp1::Expr, optVal::Bool }
                | OptChain      { eloc::SrcLoc, exp1::Expr }
                | Lambda        { eloc::SrcLoc, ppar::PosPar, kpar::KwdPar, exp1::Expr, efx::TFX }
                | Yield         { eloc::SrcLoc, yexp1::Maybe Expr }
                | YieldFrom     { eloc::SrcLoc, yfrom::Expr }
                | Tuple         { eloc::SrcLoc, pargs::PosArg, kargs::KwdArg }
                | List          { eloc::SrcLoc, elems::[Elem] }
                | ListComp      { eloc::SrcLoc, elem1::Elem, comp::Comp }
                | Dict          { eloc::SrcLoc, assocs::[Assoc] }
                | DictComp      { eloc::SrcLoc, assoc1::Assoc, comp::Comp }
                | Set           { eloc::SrcLoc, elems::[Elem] }
                | SetComp       { eloc::SrcLoc, elem1::Elem, comp::Comp }
                | GeneratorExpr { eloc::SrcLoc, elem1::Elem, comp::Comp }
                | Paren         { eloc::SrcLoc, exp1::Expr }
                | Box           { tp :: Type, exp1 :: Expr }
                | UnBox         { tp :: Type, exp1 :: Expr }
                | Raise         { eloc::SrcLoc, exp1::Expr, tp::Type } -- inferred result type; never returns
                deriving (Show,Read,NFData,Generic)

data Pattern    = PWild         { ploc::SrcLoc, pann::Maybe Type }
                | PVar          { ploc::SrcLoc, pn::Name, pann::Maybe Type }
                | PParen        { ploc::SrcLoc, pat::Pattern }
                | PTuple        { ploc::SrcLoc, ppat::PosPat, kpat::KwdPat}
                | PList         { ploc::SrcLoc, pats::[Pattern], ptail::Maybe Pattern }
                | PData         { ploc::SrcLoc, pn::Name, pixs::[Expr] }
                deriving (Show,Read,NFData,Generic)

type Target     = Expr

data Prefix     = Globvar | Xistvar | Tempvar | Witness | NormPass | CPSPass | LLiftPass | BoxPass
                deriving (Eq,Ord,Show,Read,Enum,Generic,NFData)

-- The text of a name is UTF-8 in one array.
data Name       = Name SrcLoc !ShortText | Derived Name Name | Internal Prefix !ShortText Int deriving (Generic,NFData)

nloc (Name l _) = l
nloc _          = NoLoc

-- The text a name is rendered as.  Derived names join their parts with D_,
-- except before an Internal part.  Internal names are a prefix letter, _,
-- the counter unless it is 0, and the text.
nameText :: Name -> ShortText
nameText (Name _ t)         = t
nameText n                  = TS.concat (pieces n [])
  where pieces (Name _ t) r         = t : r
        pieces (Derived a b) r
          | Internal{} <- b         = pieces a (pieces b r)
          | otherwise               = pieces a (derivedSep : pieces b r)
        pieces (Internal p t i) r
          | i == 0                  = prefixText p : t : r
          | otherwise               = prefixText p : packText (show i) : t : r

derivedSep :: ShortText
derivedSep                  = packText "D_"

prefixText :: Prefix -> ShortText
prefixText Globvar          = packText "G_"
prefixText Xistvar          = packText "E_"
prefixText Tempvar          = packText "V_"
prefixText Witness          = packText "W_"
prefixText NormPass         = packText "N_"
prefixText CPSPass          = packText "C_"
prefixText LLiftPass        = packText "L_"
prefixText BoxPass          = packText "U_"

nstr :: Name -> String
nstr                        = TS.toString . nameText

-- | A String as ShortText.  TS.pack and TS.fromString encode through
-- GHC.Foreign, which costs pinned buffers and several copies per call.
-- Text's pack is a pure UTF-8 encoder and fromText takes its array.
packText :: String -> ShortText
packText s                  = TS.fromText (T.pack s)

name :: String -> Name
name s          = Name NoLoc (packText s)

nWild           = name "_"

globalName s    = Internal Globvar (packText s) 0

globalNames s   = map (Internal Globvar t) [1..]
  where t       = packText s


data ModName    = ModName [Name] deriving (Show,Read,Eq,Generic,NFData)

modName ss      = ModName (map name ss)

modPath (ModName ns) = map nstr ns

-- | A module name as dotted text, such as foo.bar.baz.
modNameToString :: ModName -> String
modNameToString m = intercalate "." (modPath m)

-- | The names of a dotted text: foo.bar.baz has the names foo, bar and baz.
dottedNames :: String -> [String]
dottedNames s   = case break (== '.') s of
                    (n, [])     -> [n]
                    (n, _:rest) -> n : dottedNames rest

-- | The module name written as dotted text: foo.bar.baz is the module foo.bar.baz.
dottedModName :: String -> ModName
dottedModName   = modName . dottedNames

modCat (ModName ns) n = ModName (ns++[n])

-- Components compare as their rendered text.
instance Ord ModName where
    compare (ModName a) (ModName b) = go a b
      where go (x:xs) (y:ys)        = case compare (nameText x) (nameText y) of
                                        EQ -> go xs ys
                                        o  -> o
            go [] []                = EQ
            go [] _                 = LT
            go _ []                 = GT

instance Data.Hashable.Hashable ModName where
    hashWithSalt s (ModName ns) = Data.Hashable.hashWithSalt s ns

data QName      = QName { mname::ModName, noq::Name } | NoQ { noq::Name } | GName { mname::ModName, noq::Name } deriving (Show,Read,Eq,Ord,Generic,NFData)

instance Data.Hashable.Hashable QName where
    hashWithSalt s (QName m n) = s `Data.Hashable.hashWithSalt` (0 :: Int) `Data.Hashable.hashWithSalt` m `Data.Hashable.hashWithSalt` n
    hashWithSalt s (NoQ n)    = s `Data.Hashable.hashWithSalt` (1 :: Int) `Data.Hashable.hashWithSalt` n
    hashWithSalt s (GName m n) = s `Data.Hashable.hashWithSalt` (2 :: Int) `Data.Hashable.hashWithSalt` m `Data.Hashable.hashWithSalt` n

qName ss s      = QName (modName ss) (name s)

noQ s           = NoQ (name s)


data ModuleItem = ModuleItem ModName (Maybe ModName) deriving (Show,Eq,Read,NFData,Generic)
data ImportItem = ImportItem Name (Maybe Name) deriving (Show,Eq,Read,NFData,Generic)
data Branch     = Branch Expr Suite deriving (Show,Eq,Read,NFData,Generic)
data Handler    = Handler Except Suite deriving (Show,Eq,Read,NFData,Generic)
data Except     = ExceptAll SrcLoc | Except SrcLoc QName | ExceptAs SrcLoc QName Name deriving (Show,Read,NFData,Generic)

data Elem       = Elem Expr | Star Expr deriving (Show,Eq,Read,NFData,Generic)
data Assoc      = Assoc Expr Expr | StarStar Expr deriving (Show,Eq,Read,NFData,Generic)

data PosPar     = PosPar Name (Maybe Type) (Maybe Expr) PosPar | PosSTAR Name (Maybe Type) | PosNIL deriving (Show,Eq,Read,NFData,Generic)
data KwdPar     = KwdPar Name (Maybe Type) (Maybe Expr) KwdPar | KwdSTAR Name (Maybe Type) | KwdNIL deriving (Show,Eq,Read,NFData,Generic)

data PosArg     = PosArg Expr PosArg | PosStar Expr | PosNil deriving (Show,NFData,Eq,Read,Generic)
data KwdArg     = KwdArg Name Expr KwdArg | KwdStar Expr | KwdNil deriving (Show,Eq,Read,NFData,Generic)

data PosPat     = PosPat Pattern PosPat | PosPatStar Pattern | PosPatNil deriving (Show,Eq,Read,NFData,Generic)
data KwdPat     = KwdPat Name Pattern KwdPat | KwdPatStar Pattern | KwdPatNil deriving (Show,Eq,Read,NFData,Generic)

data OpArg      = OpArg Comparison Expr deriving (Eq,Show,Read,NFData,Generic)
data Sliz       = Sliz SrcLoc (Maybe Expr) (Maybe Expr) (Maybe Expr) deriving (Show,Read,NFData,Generic)
data Comp       = CompFor SrcLoc Pattern Expr Comp | CompIf SrcLoc Expr Comp | NoComp deriving (Show,Read,NFData,Generic)
data WithItem   = WithItem Expr (Maybe Pattern) deriving (Show,Eq,Read,NFData,Generic)


data Unary      = Not|UPlus|UMinus|BNot deriving (Show,Eq,Read,NFData,Generic)
data Binary     = Or|And|Plus|Minus|Mult|Pow|Div|Mod|EuDiv|BOr|BXor|BAnd|ShiftL|ShiftR deriving (Show,Read,Eq,NFData,Generic)
data Aug        = PlusA|MinusA|MultA|PowA|DivA|ModA|EuDivA|BOrA|BXorA|BAndA|ShiftLA|ShiftRA deriving (Show,Eq,Read,NFData,Generic)
data Comparison = Eq|NEq|LtGt|Lt|Gt|GE|LE|In|NotIn|Is|IsNot deriving (Show,Eq,Read,NFData,Generic)

data Deco       = NoDec | Property | Static | Final deriving (Eq,Show,Read,Generic,NFData)

data Kind       = KType | KProto | KFX | PRow | KRow | KFun [Kind] Kind | KUni Int | KWild | KLength deriving (Eq,Ord,Show,Read,Generic,NFData)

data TSchema    = TSchema { scloc::SrcLoc, scbind::QBinds, sctype::Type } deriving (Show,Read,Generic,NFData)

data TVar       = TV { tvkind::Kind, tvname::Name } -- the Name is an uppercase letter, optionally followed by digits.
                deriving (Show,Read,Generic,NFData)

data TUni       = UV { uvkind::Kind, uvlevel::Int, uvid::Int }
                deriving (Show,Read,Generic,NFData)

univar k l i    = UV k l i
unitoken i      = UV KWild 0 (-(i*2))
uniwild k l i   = UV k l (-(i*2+1))

data TCon       = TC { tcname::QName, tcargs::[Type] } deriving (Eq,Show,Read,Generic,NFData)

data FX         = FXPure | FXMut | FXProc | FXAction | FXCom deriving (Eq,Show,Read,Generic,NFData)

data QBind      = QBind TVar [TCon] deriving (Eq,Show,Read,Generic,NFData)

type QBinds     = [QBind]

type PCon       = TCon
type CCon       = TCon

type KUni       = Int

-- Keep the written expression for signatures and a separate expansion template
-- whose free names retain their definition-site bindings. The template is
-- inferred afresh whenever a caller omits the argument.
data DefaultSpec = DfltExpr { dexpr::Expr, dsource::Expr }
                 deriving (Show,Read,Generic,NFData)

data Type       = TUni      { tloc::SrcLoc, uvar::TUni }
                | TVar      { tloc::SrcLoc, tvar::TVar }
                | TCon      { tloc::SrcLoc, tcon::TCon }
                | TFun      { tloc::SrcLoc, effect::TFX, posrow::PosRow, kwdrow::KwdRow, restype::Type }
                | TTuple    { tloc::SrcLoc, posrow::PosRow, kwdrow::KwdRow }
                | TOpt      { tloc::SrcLoc, opttype::Type }
                | TNone     { tloc::SrcLoc }
                | TWild     { tloc::SrcLoc }
                | TNil      { tloc::SrcLoc, rkind::Kind }
                | TRow      { tloc::SrcLoc, rkind::Kind, label::Name, rtype::Type,
                              dflt::Maybe DefaultSpec, rtail::TRow }
                | TStar     { tloc::SrcLoc, rkind::Kind, rtail::TRow }
                | TFX       { tloc::SrcLoc, tfx::FX }
                | TUnboxed  { tloc::SrcLoc, utp::Type }
                | TLength   { tloc::SrcLoc, lengthValue::Integer }
                deriving (Show,Read,Generic,NFData)

type TFX        = Type
type PosRow     = Type
type KwdRow     = Type
type TRow       = Type


leftpath tcs    = [ (map Left ns, tc) | (ns,tc) <- nss `zip` tcs ]
  where nss     = tail $ inits $ map tcname tcs

mkBody []       = [Pass NoLoc]
mkBody b        = b

sDef n p t b fx = sDecl [Def NoLoc n [] p KwdNIL (Just t) b NoDec fx Nothing]
sReturn e       = Return NoLoc (Just e)
sAssign p e     = Assign NoLoc [p] e
sMutAssign t e  = MutAssign NoLoc t e
eRaise e        = Raise NoLoc e tWild
sRaise e        = sExpr (eRaise e)
sExpr e         = Expr NoLoc e
sDecl ds        = Decl NoLoc ds
sIf bs els      = If NoLoc bs els
sIf1 e b els    = sIf [Branch e b] els
sNotImpl        = Expr NoLoc eNotImpl
sPass           = Pass NoLoc
sBreak          = Break NoLoc
sContinue       = Continue NoLoc

-- | A statement that is made out of something at l, for those that have no
-- place of their own. A declaration gives its place to what it declares.
atLoc                   :: SrcLoc -> Stmt -> Stmt
atLoc l (Decl NoLoc ds) = Decl l [ if dloc d == NoLoc then d{ dloc = l } else d | d <- ds ]
atLoc l s
  | sloc s == NoLoc     = s{ sloc = l }
  | otherwise           = s

handler qn b    = Handler (Except NoLoc qn) b

tApp e []       = e
tApp e ts       = TApp NoLoc e ts

eCall e es      = Call NoLoc e (posarg es) KwdNil
eCallVar c es   = eCall (eVar c) es
eCallV c es     = eCall (Var NoLoc c) es
eCallP e as     = Call NoLoc e as KwdNil
eTuple es       = Tuple NoLoc (posarg es) KwdNil
eTupleP args    = Tuple NoLoc args KwdNil
eTupleK args    = Tuple NoLoc PosNil args
eQVar n         = Var NoLoc n
eVar n          = Var NoLoc (NoQ n)
eDot e n        = Dot NoLoc e n
eDotI e i       = DotI NoLoc e i
eNone           = None NoLoc
eCond e b e'    = Cond NoLoc e b e'
eInt n          = Int NoLoc n (show n)
eBool b         = Bool NoLoc b
eBinOp e o e'   = BinOp NoLoc e o e'
eLambda nts e   = Lambda NoLoc (pospar nts) KwdNIL e fxPure
eLambda' nts e  = Lambda NoLoc (pospar nts) KwdNIL e fxProc
eLet ss e       = Let NoLoc ss e
eAsync e        = Async NoLoc e
eAwait e        = Await NoLoc e
eNotImpl        = NotImplemented NoLoc
eIsInstance x n = IsInstance NoLoc (eVar x) n

pospar nts      = foldr (\(n,t) p -> PosPar n (Just t) Nothing p) PosNIL nts
pospar' ns      = foldr (\n p -> PosPar n Nothing Nothing p) PosNIL ns

pospars (PosPar n (Just t) _ p)
                = (n,t) : pospars p
pospars PosNIL  = []
pospars' (PosPar n _ _ p)
                = n : pospars' p
pospars' PosNIL = []

parameterDefaults :: PosPar -> KwdPar -> [(Name,Expr)]
parameterDefaults p k = posDefaults p ++ kwdDefaults k
  where posDefaults (PosPar n _ (Just e) rest) = (n,e) : posDefaults rest
        posDefaults (PosPar _ _ Nothing rest) = posDefaults rest
        posDefaults _ = []
        kwdDefaults (KwdPar n _ (Just e) rest) = (n,e) : kwdDefaults rest
        kwdDefaults (KwdPar _ _ Nothing rest) = kwdDefaults rest
        kwdDefaults _ = []

posarg es       = foldr PosArg PosNil es

-- Separate explicit arguments from their optional expansion tails.
splitPosArgs :: PosArg -> ([Expr], Maybe Expr)
splitPosArgs (PosArg e p) = let (es,star) = splitPosArgs p in (e:es,star)
splitPosArgs (PosStar e) = ([],Just e)
splitPosArgs PosNil = ([],Nothing)

splitKwdArgs :: KwdArg -> ([(Name,Expr)], Maybe Expr)
splitKwdArgs (KwdArg n e k) = let (es,star) = splitKwdArgs k in ((n,e):es,star)
splitKwdArgs (KwdStar e) = ([],Just e)
splitKwdArgs KwdNil = ([],Nothing)

posargs :: PosArg -> [Expr]
posargs p = let (es,star) = splitPosArgs p in es ++ maybe [] (:[]) star

-- Named arguments only; splitKwdArgs also returns any **kwargs expansion.
kwdargs :: KwdArg -> [(Name,Expr)]
kwdargs = fst . splitKwdArgs

selfPar Def{pos=PosPar x _ _ _} = Just x
selfPar Def{kwd=KwdPar x _ _ _} = Just x
selfPar _                       = Nothing

pVar n t        = PVar NoLoc n (Just t)
pVar' n         = PVar NoLoc n Nothing

monotype t      = TSchema NoLoc [] t
tSchema q t     = TSchema NoLoc q t

qbind v         = QBind v []
qbound q        = [ tv | QBind tv _ <- q ]

tVar v          = TVar NoLoc v
tUni v          = TUni NoLoc v
tCon c          = TCon NoLoc c
tFun fx p k t   = TFun NoLoc fx p k t
tTuple p k      = TTuple NoLoc p k
tTupleP p       = TTuple NoLoc p kwdNil
tTupleK k       = TTuple NoLoc posNil k
tUnit           = tTuple posNil kwdNil
tOpt t@TOpt{}   = t
tOpt t          = TOpt NoLoc t
tNone           = TNone NoLoc
tWild           = TWild NoLoc
tNil k          = TNil NoLoc k
tRow k n t      = TRow NoLoc k n t Nothing
tDefRow k n t d = TRow NoLoc k n t (Just d)
tStar k         = TStar NoLoc k
tTFX fx         = TFX NoLoc fx

tCon0 n q       = tCon $ TC n [ tVar tv | QBind tv _ <- q ]

tFun0 ps t      = tFun fxPure (foldr posRow posNil ps) kwdNil t

tSelf           = TVar NoLoc tvSelf
tvSelf          = TV KType nSelf
nSelf           = name "Self"

fxSelf          = TV KFX nSelf

fxPure          = tTFX FXPure
fxMut           = tTFX FXMut
fxProc          = tTFX FXProc
fxAction        = tTFX FXAction
fxCom           = tTFX FXCom
fxWild          = tWild

fxFun fx1 fx2   = tFun fxPure (posRow (tF0 fx1) posNil) kwdNil (tF0 fx2)
  where tF0 fx  = tFun fx posNil kwdNil tNone

posNil          = tNil PRow
posRow          = tRow PRow nWild
posStar         = tStar PRow
posStar'        = posStar . maybe tWild tVar

kwdNil          = tNil KRow
kwdRow          = tRow KRow
kwdStar         = tStar KRow
kwdStar'        = kwdStar . maybe tWild tVar

prowOf (PosPar n a d p) = row d (case a of Just t -> t; _ -> tWild) (prowOf p)
  where row Nothing t r = posRow t r
        row (Just e) t r= tDefRow PRow n t (DfltExpr e e) r
prowOf (PosSTAR n a)    = posStar (case a of Just (TTuple _ r _) -> r; _ -> tWild)
--prowOf (PosSTAR n a)    = (case a of Just (TTuple _ r _) -> r; _ -> tWild)
prowOf PosNIL           = posNil

krowOf (KwdPar n a d k) = row d (case a of Just t -> t; _ -> tWild) (krowOf k)
  where row Nothing t r = kwdRow n t r
        row (Just e) t r= tDefRow KRow n t (DfltExpr e e) r
krowOf (KwdSTAR n a)    = kwdStar (case a of Just (TTuple _ _ r) -> r; _ -> tWild)
--krowOf (KwdSTAR n a)    = (case a of Just (TTuple _ _ r) -> r; _ -> tWild)
krowOf KwdNIL           = kwdNil

pArg (PosPar n a _ p)   = PosArg (eVar n) (pArg p)
pArg (PosSTAR n a)      = PosStar (eVar n)
pArg PosNIL             = PosNil

kArg (KwdPar n a _ p)   = KwdArg n (eVar n) (kArg p)
kArg (KwdSTAR n a)      = KwdStar (eVar n)
kArg KwdNIL             = KwdNil

chop 0 _                = PosNIL
chop i (PosPar n a d p) = PosPar n a d (chop (i-1) p)
chop _ p                = p

arity (TRow _ _ _ _ _ r)= 1 + arity r
arity _                 = 0

pPar ns (TRow _ PRow n t _ p)
                        = PosPar (head ns) (Just t) Nothing (pPar (tail ns) p)
pPar ns (TNil _ PRow)   = PosNIL
pPar ns (TStar _ PRow r)= PosSTAR (head ns) (Just $ tTupleP r)

kPar kw (TRow _ KRow n t _ r)
                        = KwdPar n (Just t) Nothing (kPar kw r)
kPar kw (TNil _ KRow)   = KwdNIL
kPar kw (TStar _ KRow r)= KwdSTAR kw (Just $ tTupleK r)

-- The runtime components of a tuple with rows p and k: one component per row entry,
-- with a star tail bundled as one nested tuple, or Nothing if a row tail is still open.
-- Must mirror the component layout Normalizer.joinRow establishes in generated code.
tupleComponents p k     = (++) <$> comps p <*> comps k
  where comps (TRow _ _ _ t _ r)
                        = (t :) <$> comps r
        comps (TStar _ PRow r)
                        = Just [tTupleP r]
        comps (TStar _ KRow r)
                        = Just [tTupleK r]
        comps (TNil _ _)= Just []
        comps _         = Nothing

tRowLoc t@TRow{}        = getLoc [tloc t, loc (rtype t)]

defaultExpr (DfltExpr _ e) = e

tvarSupply              = [ TV KType $ name (c:tl) | tl <- "" : map show [1..], c <- "ABCDEFGHIJKLMNOPQRSTUVW" ]

fxSupply                = [ TV KType $ name (c:tl) | tl <- "" : map show [1..], c <- "XYZ" ]

tvarSupplyMap vs avoid  = map setk (vs `zip` (tvarSupply \\ avoid))
  where setk (v,v')     = (v, tVar $ v'{ tvkind = tvkind v })


type Substitution       = [(TVar,Type)]

instance Data.Hashable.Hashable Name where
    hashWithSalt s (Name _ t)       = Data.Hashable.hashWithSalt s t
    hashWithSalt s (Derived  n1 n2) = s `Data.Hashable.hashWithSalt` n1 `Data.Hashable.hashWithSalt` n2
    hashWithSalt s (Internal pre t n) = s `Data.Hashable.hashWithSalt` (fromEnum pre) `Data.Hashable.hashWithSalt` t `Data.Hashable.hashWithSalt` n


-- Finding type leaves -----

class Leaves a where
    leaves                  :: a -> [Type]

instance (Leaves a) => Leaves [a] where
    leaves                  = concatMap leaves

instance (Leaves a) => Leaves (Name,a) where
    leaves (n,x)            = leaves x

instance Leaves QBind where
    leaves (QBind tv ps)    = tVar tv : leaves ps

instance Leaves TSchema where
    leaves (TSchema _ q t)  = leaves q ++ leaves t

instance Leaves Type where
    leaves t@TCon{}         = [t]
    leaves t@TVar{}         = [t]
    leaves t@TUni{}         = [t]
    leaves t@TFX{}          = [t]
    leaves t@TLength{}      = [t]
    leaves (TFun _ x p k t) = leaves [x,p,k,t]
    leaves (TTuple _ p k)   = leaves [p,k]
    leaves (TOpt _ t)       = leaves t
    leaves (TRow _ _ _ t _ r) = leaves [t,r]
    leaves (TStar _ _ r)    = leaves r
    leaves _                = []

instance Leaves TCon where
    leaves tc               = [tCon tc]

instance Leaves TVar where
    leaves tv               = [tVar tv]


instance Data.Binary.Binary Prefix
instance Persist Prefix
-- The bytes the Generic instance gave when the text fields were Strings: a
-- tag byte, then the fields, with the text as a character count and UTF-8.
-- Testing.hashDeps hashes this encoding.
instance Data.Binary.Binary Name where
    put (Name l t)          = Data.Binary.putWord8 0 >> Data.Binary.put l >> Data.Binary.put (TS.toString t)
    put (Derived a b)       = Data.Binary.putWord8 1 >> Data.Binary.put a >> Data.Binary.put b
    put (Internal p t i)    = Data.Binary.putWord8 2 >> Data.Binary.put p >> Data.Binary.put (TS.toString t) >> Data.Binary.put i
    get                     = do tag <- Data.Binary.getWord8
                                 case tag of
                                   0 -> Name <$> Data.Binary.get <*> (packText <$> Data.Binary.get)
                                   1 -> Derived <$> Data.Binary.get <*> Data.Binary.get
                                   2 -> Internal <$> Data.Binary.get <*> (packText <$> Data.Binary.get) <*> Data.Binary.get
                                   _ -> fail ("Binary Name: unknown tag " ++ show tag)

instance Persist ShortText where
    put t                   = Data.Persist.put (TS.toShortByteString t)
    get                     = do b <- Data.Persist.get
                                 maybe (fail "Persist ShortText: invalid UTF-8") pure (TS.fromShortByteString b)

instance Persist Name
instance Data.Binary.Binary ModName
instance Persist ModName
instance Data.Binary.Binary QName
instance Persist QName
instance Data.Binary.Binary Deco
instance Persist Deco
instance Data.Binary.Binary TSchema
instance Persist TSchema
instance Data.Binary.Binary TVar
instance Persist TVar
instance Data.Binary.Binary TUni
instance Persist TUni
instance Data.Binary.Binary TCon
instance Persist TCon
instance Data.Binary.Binary QBind
instance Persist QBind
instance Data.Binary.Binary DefaultSpec
instance Persist DefaultSpec
instance Data.Binary.Binary Type
instance Persist Type
instance Data.Binary.Binary Kind
instance Persist Kind
instance Data.Binary.Binary FX
instance Persist FX
instance Data.Binary.Binary Expr
instance Persist Expr
instance Data.Binary.Binary Stmt
instance Persist Stmt
instance Data.Binary.Binary ActorKind
instance Persist ActorKind
instance (Data.Binary.Binary p, Data.Binary.Binary k) => Data.Binary.Binary (ActorParams p k)
instance (Persist p, Persist k) => Persist (ActorParams p k)
instance Data.Binary.Binary Decl
instance Persist Decl
instance Data.Binary.Binary Branch
instance Persist Branch
instance Data.Binary.Binary Handler
instance Persist Handler
instance Data.Binary.Binary Except
instance Persist Except
instance Data.Binary.Binary Elem
instance Persist Elem
instance Data.Binary.Binary Assoc
instance Persist Assoc
instance Data.Binary.Binary Pattern
instance Persist Pattern
instance Data.Binary.Binary PosPar
instance Persist PosPar
instance Data.Binary.Binary KwdPar
instance Persist KwdPar
instance Data.Binary.Binary PosArg
instance Persist PosArg
instance Data.Binary.Binary KwdArg
instance Persist KwdArg
instance Data.Binary.Binary PosPat
instance Persist PosPat
instance Data.Binary.Binary KwdPat
instance Persist KwdPat
instance Data.Binary.Binary OpArg
instance Persist OpArg
instance Data.Binary.Binary Sliz
instance Persist Sliz
instance Data.Binary.Binary Comp
instance Persist Comp
instance Data.Binary.Binary WithItem
instance Persist WithItem
instance Data.Binary.Binary Unary
instance Persist Unary
instance Data.Binary.Binary Binary
instance Persist Binary
instance Data.Binary.Binary Aug
instance Persist Aug
instance Data.Binary.Binary Comparison
instance Persist Comparison
instance Data.Binary.Binary Module
instance Persist Module
instance Data.Binary.Binary Import
instance Persist Import
instance Data.Binary.Binary ModuleItem
instance Persist ModuleItem
instance Data.Binary.Binary ImportItem
instance Persist ImportItem


-- Locations ----------------

instance HasLoc Import where
    loc                 = iloc

instance HasLoc Stmt where
    loc                 = sloc

instance HasLoc Decl where
    loc                 = dloc

instance HasLoc Expr where
    loc                 = eloc

instance HasLoc Name where
    loc                 = nloc

instance HasLoc ModName where
    loc (ModName ns)    = loc ns

instance HasLoc QName where
    loc (QName m n)     = loc m `upto` loc n
    loc (NoQ n)         = loc n
    loc (GName m n)     = loc m `upto` loc n

instance HasLoc Elem where
    loc (Elem e)        = loc e
    loc (Star e)        = loc e

instance HasLoc Assoc where
    loc (Assoc k v)     = loc k `upto` loc v
    loc (StarStar e)    = loc e

instance HasLoc Pattern where
    loc                 = ploc

instance HasLoc TSchema where
    loc (TSchema l _ _) = l

instance HasLoc TVar where
    loc (TV _ v)        = loc v

instance HasLoc TUni where
    loc (UV _ _ v)      = NoLoc

instance HasLoc TCon where
    loc (TC c ts)       = loc c `upto` loc ts

instance HasLoc Type where
    loc                 = tloc

instance HasLoc PosArg where
      loc (PosArg e p) = loc e  `upto` loc p
      loc (PosStar e)  = loc e
      loc PosNil       = NoLoc

instance HasLoc KwdArg where
      loc (KwdArg n e k) = loc n `upto` loc k
      loc (KwdStar e)    = loc e
      loc KwdNil         = NoLoc

instance HasLoc PosPar where
    loc (PosPar n _ _ _) = loc n
    loc (PosSTAR n _)    = loc n
    loc _                = NoLoc

instance HasLoc KwdPar where
    loc (KwdPar n _ _ _) = loc n
    loc (KwdSTAR n _)    = loc n
    loc _                = NoLoc


-- Eq -------------------------

instance Eq Import where
    x@Import{}          ==  y@Import{}          = moduls x == moduls y
    x@FromImport{}      ==  y@FromImport{}      = modul x == modul y && items x == items y
    x@FromImportAll{}   ==  y@FromImportAll{}   = modul x == modul y
    _                   ==  _                   = False

instance Eq Stmt where
    x@Expr{}            ==  y@Expr{}            = expr x == expr y
    x@Assign{}          ==  y@Assign{}          = patterns x == patterns y && expr x == expr y
    x@MutAssign{}       ==  y@MutAssign{}       = target x == target y && expr x == expr y
    x@AugAssign{}       ==  y@AugAssign{}       = target x == target y && aop x == aop y && expr x == expr y
    x@Assert{}          ==  y@Assert{}          = expr x == expr y && optExpr x == optExpr y
    x@Pass{}            ==  y@Pass{}            = True
    x@Delete{}          ==  y@Delete{}          = target x == target y
    x@Return{}          ==  y@Return{}          = optExpr x == optExpr y
    x@Break{}           ==  y@Break{}           = True
    x@Continue{}        ==  y@Continue{}        = True
    x@If{}              ==  y@If{}              = branches x == branches y && els x == els y
    x@While{}           ==  y@While{}           = expr x == expr y && body x == body y && els x == els y
    x@For{}             ==  y@For{}             = pattern x == pattern y && expr x == expr y && body x == body y
                                                  && els x == els y
    x@Try{}             ==  y@Try{}             = body x == body y && handlers x == handlers y && els x == els y
                                                  && finally x == finally y
    x@With{}            ==  y@With{}            = witems x == witems y && body x == body y
    x@Data{}            ==  y@Data{}            = mbpat x == mbpat y && dsuite x == dsuite y
    x@VarAssign{}       ==  y@VarAssign{}       = patterns x == patterns y && expr x == expr y
    x@After{}           ==  y@After{}           = fromNow x == fromNow y && expr x == expr y && expr2 x == expr2 y
    x@Decl{}            ==  y@Decl{}            = decls x == decls y
    x@Signature{}       ==  y@Signature{}       = vars x == vars y && typ x == typ y && dec x == dec y
    _                   ==  _                   = False

instance Eq Decl where
    Def _ n1 q1 p1 k1 a1 b1 m1 d1 doc1   ==  Def _ n2 q2 p2 k2 a2 b2 m2 d2 doc2
                                                                    = n1==n2 && q1==q2 && p1==p2 && k1==k2 && a1==a2 && b1==b2 && d1==d2 && m1==m2 && doc1==doc2
    Actor _ n1 q1 ps1 us1 ini1 b1 f1 doc1  ==  Actor _ n2 q2 ps2 us2 ini2 b2 f2 doc2   = n1 == n2 && q1 == q2 && ps1 == ps2 && us1 == us2 && ini1 == ini2 && b1 == b2 && f1 == f2 && doc1 == doc2
    Class _ n1 q1 a1 b1 f1 doc1          ==  Class _ n2 q2 a2 b2 f2 doc2      = n1 == n2 && q1 == q2 && a1 == a2 && b1 == b2 && f1 == f2 && doc1 == doc2
    Protocol _ n1 q1 a1 b1 doc1          ==  Protocol _ n2 q2 a2 b2 doc2      = n1 == n2 && q1 == q2 && a1 == a2 && b1 == b2 && doc1 == doc2
    Typedef _ n1 q1 t1 doc1              ==  Typedef _ n2 q2 t2 doc2          = n1 == n2 && q1 == q2 && t1 == t2 && doc1 == doc2
    Extension _ q1 c1 a1 b1 doc1         ==  Extension _ q2 c2 a2 b2 doc2     = q1 == q2 && c1 == c2 && a1 == a2 && b1 == b2 && doc1 == doc2
    _                               == _                            = False

instance Eq Expr where
    x@Raise{}           ==  y@Raise{}           = exp1 x == exp1 y && tp x == tp y
    x@Var{}             ==  y@Var{}             = var x == var y
    x@Int{}             ==  y@Int{}             = lexeme x == lexeme y
    x@Float{}           ==  y@Float{}           = lexeme x == lexeme y
    x@Imaginary{}       ==  y@Imaginary{}       = lexeme x == lexeme y
    x@Bool{}            ==  y@Bool{}            = bval x == bval y
    x@None{}            ==  y@None{}            = True
    x@NotImplemented{}  ==  y@NotImplemented{}  = True
    x@Ellipsis{}        ==  y@Ellipsis{}        = True
    x@Strings{}         ==  y@Strings{}         = sval x == sval y
    x@BStrings{}        ==  y@BStrings{}        = sval x == sval y
    x@Embed{}           ==  y@Embed{}           = epath x == epath y && efile x == efile y
    x@Call{}            ==  y@Call{}            = fun x == fun y && pargs x == pargs y && kargs x == kargs y
    x@TApp{}            ==  y@TApp{}            = fun x == fun y && targs x == targs y
    x@Let{}             ==  y@Let{}             = suit x == suit y && exp1 x == exp1 y
    x@Async{}           ==  y@Async{}           = exp1 x == exp1 y
    x@Await{}           ==  y@Await{}           = exp1 x == exp1 y
    x@Index{}           ==  y@Index{}           = exp1 x == exp1 y && index x == index y
    x@Slice{}           ==  y@Slice{}           = exp1 x == exp1 y && slice x == slice y
    x@Cond{}            ==  y@Cond{}            = exp1 x == exp1 y && cond x == cond y && exp2 x == exp2 y
    x@IsInstance{}      ==  y@IsInstance{}      = exp1 x == exp1 y && classref x == classref y
    x@BinOp{}           ==  y@BinOp{}           = exp1 x == exp1 y && bop x == bop y && exp2 x == exp2 y
    x@CompOp{}          ==  y@CompOp{}          = exp1 x == exp1 y && ops x == ops y
    x@UnOp{}            ==  y@UnOp{}            = uop x == uop y && exp1 x == exp1 y
    x@Dot{}             ==  y@Dot{}             = exp1 x == exp1 y && attr x == attr y
    x@Rest{}            ==  y@Rest{}            = exp1 x == exp1 y && attr x == attr y
    x@DotI{}            ==  y@DotI{}            = exp1 x == exp1 y && ival x == ival y
    x@RestI{}           ==  y@RestI{}           = exp1 x == exp1 y && ival x == ival y
    x@Opt{}             ==  y@Opt{}             = exp1 x == exp1 y && optVal x == optVal y
    x@OptChain{}        ==  y@OptChain{}        = exp1 x == exp1 y
    x@Lambda{}          ==  y@Lambda{}          = ppar x == ppar y && kpar x == kpar y && exp1 x == exp1 y && efx x == efx y
    x@Yield{}           ==  y@Yield{}           = yexp1 x == yexp1 y
    x@YieldFrom{}       ==  y@YieldFrom{}       = yfrom x == yfrom y
    x@Tuple{}           ==  y@Tuple{}           = pargs x == pargs y && kargs x == kargs y
    x@List{}            ==  y@List{}            = elems x == elems y
    x@ListComp{}        ==  y@ListComp{}        = elem1 x == elem1 y && comp x == comp y
    x@Dict{}            ==  y@Dict{}            = assocs x == assocs y
    x@DictComp{}        ==  y@DictComp{}        = assoc1 x == assoc1 y && comp x == comp y
    x@Set{}             ==  y@Set{}             = elems x == elems y
    x@SetComp{}         ==  y@SetComp{}         = elem1 x == elem1 y && comp x == comp y
    x@GeneratorExpr{}   ==  y@GeneratorExpr{}   = elem1 x == elem1 y && comp x == comp y
    x@Paren{}           ==  y                   = exp1 x == y
    x                   ==  y@Paren{}           = x == exp1 y
    _                   ==  _                   = False

instance Eq Name where
    Name _ s1           == Name _ s2            = s1 == s2
    Derived n1 s1       == Derived n2 s2        = n1 == n2 && s1 == s2
    Internal p1 s1 i1   == Internal p2 s2 i2    = p1 == p2 && s1 == s2 && i1 == i2
    _                   == _                    = False

-- Texts compare by their UTF-8 bytes, which orders them by code point.
-- Generated modules have long names that share most of their prefix, so Map
-- and Set operations keyed by Name spend their time here.
instance Ord Name where
    compare (Name _ s1) (Name _ s2)                 = compare s1 s2
    compare (Derived n1 s1) (Derived n2 s2)         = case compare n1 n2 of
                                                        EQ -> compare s1 s2
                                                        o  -> o
    compare (Internal p1 s1 i1) (Internal p2 s2 i2) = case compare p1 p2 of
                                                        EQ -> case compare s1 s2 of
                                                                EQ -> compare i1 i2
                                                                o  -> o
                                                        o  -> o
    compare Name{} _                                = LT
    compare _ Name{}                                = GT
    compare Derived{} Internal{}                    = LT
    compare Internal{} Derived{}                    = GT

instance Eq Except where
    ExceptAll _         ==  ExceptAll _         = True
    Except _ x1         ==  Except _ x2         = x1 == x2
    ExceptAs _ x1 n1    ==  ExceptAs _ x2 n2    = x1 == x2 && n1 == n2
    _                   ==  _                   = False

instance Eq Sliz where
    Sliz _ a1 b1 c1     ==  Sliz _ a2 b2 c2     = a1 == a2 && b1 == b2 && c1 == c2

instance Eq Comp where
    CompFor _ p1 e1 c1  ==  CompFor _ p2 e2 c2  = p1 == p2 && e1 == e2 && c1 == c2
    CompIf _ e1 c1      ==  CompIf _ e2 c2      = e1 == e2 && c1 == c2
    NoComp              ==  NoComp              = True
    _                   ==  _                   = False

instance Eq Pattern where
    PWild _ a1          == PWild _ a2           = a1 == a2
    PVar _ n1 a1        == PVar _ n2 a2         = n1 == n2 && a1 == a2
    PTuple _ p1 k1      == PTuple _ p2 k2       = p1 == p2 && k1 == k2
    PList _ ps1 p1      == PList _ ps2 p2       = ps1 == ps2 && p1 == p2
    PData _ n1 ix1      == PData _ n2 ix2       = n1 == n2 && ix1 == ix2
    PParen _ p1         == p2                   = p1 == p2
    p1                  == PParen _ p2          = p1 == p2
    _                   == _                    = False

instance Eq TSchema where
    TSchema _ q1 t1     == TSchema _ q2 t2      = q1 == q2 && t1 == t2

instance Eq TVar where
    TV k1 v1            == TV k2 v2             = v1 == v2

instance Eq TUni where
    UV _ _ i1           == UV _ _ i2            = i1 == i2

instance Ord TVar where
    TV _ v1             <= TV _ v2              = v1 <= v2

instance Ord TUni where
    UV _ _ i1           <= UV _ _ i2            = i1 <= i2

instance Eq Type where
    TUni _ u1           == TUni _ u2            = u1 == u2
    TVar _ v1           == TVar _ v2            = v1 == v2
    TCon _ c1           == TCon _ c2            = c1 == c2
    TFun _ e1 p1 r1 t1  == TFun _ e2 p2 r2 t2   = e1 == e2 && p1 == p2 && r1 == r2 && t1 == t2
    TTuple _ p1 r1      == TTuple _ p2 r2       = p1 == p2 && r1 == r2
    TOpt _ t1           == TOpt _ t2            = t1 == t2
    TNone _             == TNone _              = True
    TWild _             == TWild _              = True
    TNil _ k1           == TNil _ k2            = k1 == k2
    -- Whether an argument may be omitted is part of the callable type.  The
    -- particular default expression is declaration metadata, however, and
    -- must not participate in structural equality.
    TRow _ k1 n1 t1 d1 r1 == TRow _ k2 n2 t2 d2 r2
                                                = k1 == k2 && n1 == n2 && isJust d1 == isJust d2
                                                  && t1 == t2 && r1 == r2
    TStar _ k1 r1       == TStar _ k2 r2        = k1 == k2 && r1 == r2
    TFX _ fx1           == TFX _ fx2            = fx1 == fx2
    TUnboxed _ t1       == TUnboxed _ t2        = t1 == t2
    TLength _ n1        == TLength _ n2         = n1 == n2
    _                   == _                    = False

-- Show & Read ----------------

-- The output the derived instance gave when the text fields were Strings.
instance Show Name where
    showsPrec d (Name l t)          = showParen (d >= 11) $ showString "Name " . showsPrec 11 l
                                      . showChar ' ' . showsPrec 11 (TS.toString t)
    showsPrec d (Derived a b)       = showParen (d >= 11) $ showString "Derived " . showsPrec 11 a
                                      . showChar ' ' . showsPrec 11 b
    showsPrec d (Internal p t i)    = showParen (d >= 11) $ showString "Internal " . showsPrec 11 p
                                      . showChar ' ' . showsPrec 11 (TS.toString t)
                                      . showChar ' ' . showsPrec 11 i

instance Read Name where
    readsPrec p str     = [ (name s, str') | (s,str') <- readsPrec p str ]


-- Helpers ------------------

-- | The modules a module imports, in order.
importsOf                           :: Module -> [ModName]
importsOf                           = importedModules . imps

-- | The modules an import list names, in order.
importedModules                     :: [Import] -> [ModName]
importedModules                     = concatMap named
  where
    named (Import _ moduleItems)    = [ mn | ModuleItem mn _ <- moduleItems ]
    named (FromImport _ mn _)       = [mn]
    named (FromImportAll _ mn)      = [mn]

mTesting, mTestRunner               :: ModName
mTesting                            = ModName [name "testing"]
mTestRunner                         = ModName [name "std", name "testing", name "runner"]

-- | A module that imports testing is a test module: test discovery gives it
-- a test_main actor that calls std.testing.runner.test_runner.
importsTesting                      :: [Import] -> Bool
importsTesting                      = elem (Import NoLoc [ModuleItem mTesting Nothing])

-- | The imports of a module, with std.testing.runner added to a test module.
withTestRunner                      :: [Import] -> [Import]
withTestRunner is
  | importsTesting is && runner `notElem` is
                                    = is ++ [runner]
  | otherwise                       = is
  where runner                      = Import NoLoc [ModuleItem mTestRunner Nothing]

unop op e                           = UnOp l0 op e
binop e1 op e2                      = BinOp l0 e1 op e2
cmp e1 op e2                        = CompOp l0 e1 [OpArg op e2]

mkStringLit s                       = Strings l0 ['\'' : s ++ "\'"]

-- | The bytes denoted by one fragment of a string or bytes literal, as the
-- parser keeps it in sval (escapes still written out). \xHH and octal escapes
-- denote single bytes; \u and \U escapes and all other characters denote their
-- UTF-8 encoding. Nothing if an escape is malformed or not a Unicode scalar value.
literalBytes :: String -> Maybe [Word8]
literalBytes = decode
  where
    decode [] = Just []
    decode ('\\':'x':rest) = number 2 readHex (Just . pure . fromIntegral) rest
    decode ('\\':'u':rest) = number 4 readHex unicode rest
    decode ('\\':'U':rest) = number 8 readHex unicode rest
    decode ('\\':c:rest)
      | isOctDigit c = number (length (takeWhile isOctDigit (take 3 (c:rest)))) readOct
          (Just . pure . fromIntegral) (c:rest)
      | Just value <- lookup c (zip "abfnrtv\\\"'" "\a\b\f\n\r\t\v\\\"'") =
          (fromIntegral (ord value) :) <$> decode rest
    decode ('\\':_) = Nothing
    decode (c:rest) = (utf8 c ++) <$> decode rest
    number count reader encode rest = do
      let (digits, after) = splitAt count rest
      case reader digits of
        [(value, "")] | length digits == count -> do
          bytes <- encode value
          (bytes ++) <$> decode after
        _ -> Nothing
    unicode value
      | isScalarValue value = Just (utf8 (chr value))
      | otherwise = Nothing
    utf8 = BS.unpack . TE.encodeUtf8 . T.singleton

-- | The number of characters that bytes decode to as UTF-8, or Nothing if they
-- are not valid UTF-8.
utf8Chars :: [Word8] -> Maybe Int
utf8Chars bs = either (const Nothing) (Just . T.length) (TE.decodeUtf8' (BS.pack bs))

-- | Whether a code point may appear in a str: Unicode minus the UTF-16 surrogates.
isScalarValue :: Int -> Bool
isScalarValue value                 = value <= 0x10ffff && not (value >= 0xd800 && value <= 0xdfff)

isIdent s@(c:cs)                    = isAlpha c && all isAlphaNum cs && not (isKeyword s)
  where isAlpha c                   = c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c == '_'
        isAlphaNum c                = isAlpha c || c `elem` ['0'..'9']

isKeyword x                         = x `Data.Set.member` rws
  where rws                         = Data.Set.fromDistinctAscList [
                                        "False","None","NotImplemented","Self","True","after","and","as",
                                        "assert","async","await","break","continue","def","del","elif","else",
                                        "embed","except","finally","for","if","in","is","isinstance",
                                        "lambda","not","or","pass","raise","return","try",
                                        "var","while","with","yield","_"
                                        -- The following are soft keywords and not included in the above list:
                                        -- "action","actor","class","com","extension","from","import",
                                        -- "mut","proc","protocol","pure","type"
                                      ]

isSig Signature{}                   = True
isSig _                             = False

isDecl Decl{}                       = True
isDecl _                            = False

-- Names in a dotted selection, in source order. Qualification is checked
-- separately by callers that have a name environment.
dotChain :: Expr -> Maybe [Name]
dotChain = fmap reverse . chain
  where chain (Var _ (NoQ n)) = Just [n]
        chain (Dot _ e n) = (n:) <$> chain e
        chain _ = Nothing

isQVar (Var _ n)                    = Just n
isQVar (TApp _ e _)                 = isQVar e
isQVar e                            = Nothing

isVar e                             = case isQVar e of Just (NoQ n) -> Just n; _ -> Nothing

hasNotImpl ss                       = any isNotImpl ss

-- Check for __cleanup__ method on actor
hasCleanup ss                       = any isCleanup ss

isCleanup (Def _ n _ _ _ _ _ _ _ _) = n == name "__cleanup__"

declbody Typedef{}                  = []
declbody d                          = dbody d

isNotImpl (Expr _ e)                = e == eNotImpl
isNotImpl (Assign _ _ e)            = e == eNotImpl
isNotImpl (Decl _ ds)               = any (hasNotImpl . declbody) ds
isNotImpl _                         = False

notImplBody b                       = not $ null $ notImpls b

notImpls b                          = [ e | Expr _ e <- b, e == eNotImpl ]

isUnivar TUni{}                     = True
isUnivar _                          = False

singlePosArg (PosArg _ PosNil)      = True
singlePosArg _                      = False

singlePosPat (PosPat _ PosPatNil)   = True
singlePosPat _                      = False

posParHead (PosPar a b c _)         = (a,b,c)
posArgHead (PosArg a _)             = a
