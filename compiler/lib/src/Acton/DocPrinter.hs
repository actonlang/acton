-- Copyright (C) 2019-2025 Data Ductus AB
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

{-# LANGUAGE FlexibleInstances #-}
module Acton.DocPrinter
    ( -- * Main documentation functions
      printAsciiDoc
    , printMdDoc
    , printHtmlDoc
    , generateDocIndex
    ) where

import Utils
import Acton.Printer (Pretty(..), Doc, render, text, (<+>), ($+$), (<>), blank, vcat, empty,
                      nest, brackets, parens, colon, comma, punctuate, commaList, isEmpty, hcat)
import Acton.Syntax
import Acton.Builtin (qnList, qnDict, qnSetT)
import Acton.NameInfo
import Acton.Names (extensionName)
import Control.Applicative ((<|>))
import Prelude hiding ((<>))
import Data.Ord (comparing)
import Data.Char (isDigit)
import qualified Data.Text.Short as TS
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import System.FilePath ((</>), (<.>), joinPath)

type DocTEnv = Map.Map Name NameInfo

-- What a constraint on one of the operator protocols lets a generic type do.
protocolExample :: TCon -> String
protocolExample (TC (NoQ (Name _ t)) _)
  | Just example <- lookup (TS.toString t) operatorExamples
                                    = example
protocolExample _                   = "protocol methods"

operatorExamples :: [(String, String)]
operatorExamples                    = [ ("Plus", "+ operator"), ("Minus", "- operator"), ("Times", "* operator")
                                      , ("Divide", "/ operator"), ("Eq", "== operator"), ("Ord", "< > operators")
                                      , ("Hash", "hash function") ]

-- Preserve TEnv's left-to-right lookup semantics when signatures and defs share a name.
docTEnv :: TEnv -> DocTEnv
docTEnv = foldr (uncurry Map.insert) Map.empty


-- | Generate documentation from a module in Markdown format with types
docModuleWithTypes :: NModule -> Module -> Doc
docModuleWithTypes (NModule _ tenv mdocstring) (Module qn _ _ stmts) =
    -- Use module docstring from NModule
    let moduleDocstring = mdocstring
        (title, restDoc) = case moduleDocstring of
            Just ds -> splitDocstring ds
            Nothing -> ("", Nothing)
        header = if null title
                 then text "#" <+> pretty qn
                 else text "#" <+> text "`" <> pretty qn <> text "`:" <+> text title
        bodyDoc = case restDoc of
            Just body -> blank $+$ text body $+$ blank
            Nothing -> empty
    in header $+$ bodyDoc $+$ blank $+$ docTopLevelWithTypes (localNames qn tenv) stmts

-- | Split docstring into first line (title) and rest
splitDocstring :: String -> (String, Maybe String)
splitDocstring s =
    let ls = lines s
    in case ls of
        [] -> ("", Nothing)
        [l] -> (l, Nothing)
        (l:rest) ->
            let remainder = dropWhile null rest  -- Skip blank lines after title
            in if null remainder
               then (l, Nothing)
               else (l, Just $ unlines remainder)


-- | Extract and document top-level definitions with types
docTopLevelWithTypes :: TEnv -> Suite -> Doc
docTopLevelWithTypes tenv stmts =
    let docs = concatMap (extractTopLevelWithTypes tenv) stmts
        separated = case docs of
            [] -> []
            [d] -> [d]
            (d:ds) -> d : map (blank $+$ blank $+$) ds
    in vcat separated


-- | Extract documentation-worthy top-level statements with types
extractTopLevelWithTypes :: TEnv -> Stmt -> [Doc]
extractTopLevelWithTypes tenv (Decl _ decls) = map (docDeclWithTypes tenv) decls
extractTopLevelWithTypes tenv (With _ _ body) = concatMap (extractTopLevelWithTypes tenv) body
extractTopLevelWithTypes _ _ = []

-- | Extract docstring from NameInfo
extractNameDocstring :: NameInfo -> Maybe String
extractNameDocstring (NDef _ _ mdoc) = mdoc
extractNameDocstring (NSig _ _ mdoc) = mdoc
extractNameDocstring (NAct _ _ _ _ _ mdoc) = mdoc
extractNameDocstring (NClass _ _ _ _ mdoc) = mdoc
extractNameDocstring (NProto _ _ _ mdoc) = mdoc
extractNameDocstring (NType _ _ mdoc) = mdoc
extractNameDocstring (NExt _ _ _ _ _ mdoc) = mdoc
extractNameDocstring _ = Nothing

-- | Document a declaration in Markdown format with types
docDeclWithTypes :: TEnv -> Decl -> Doc
docDeclWithTypes tenv (Def _ n q p k a b d x ddoc) =
    let -- Look up inferred type information
        (inferredType, qConstraints, mdocstring) = case lookup n tenv of
            Just info@(NDef schema _ _) -> (Just schema, getQBindsFromSchema schema, extractNameDocstring info)
            Just info@(NSig schema _ _) -> (Just schema, getQBindsFromSchema schema, extractNameDocstring info)
            _ -> (Nothing, [], Nothing)

        -- Create a mapping from ugly type vars to nice generic names
        uglyTypeVarsFromQBinds = collectUglyTypeVars qConstraints
        uglyTypeVarsFromType = case inferredType of
            Just (TSchema _ _ t) -> collectUglyTypeVarsFromType t
            _ -> []
        allUglyTypeVars = nub (uglyTypeVarsFromQBinds ++ uglyTypeVarsFromType)
        typeVarMapping = createTypeVarMapping allUglyTypeVars

        -- Process the type information with cleanup
        (paramsWithTypes, retType, cleanedQ) = case inferredType of
            Just (TSchema _ qConstraints (TFun _ _ posRow kwdRow resType)) ->
                let cleanPosRow = cleanupTypeVars typeVarMapping posRow
                    cleanKwdRow = cleanupTypeVars typeVarMapping kwdRow
                    cleanRetType = cleanupTypeVars typeVarMapping resType
                    typedP = typedPosPars cleanPosRow p
                    typedK = typedKwdPars cleanKwdRow k
                    cleanConstraints = shownQBinds (cleanupQBinds typeVarMapping qConstraints) typedP typedK (Just cleanRetType)
                in (docParamsWithTypes typedP typedK, Just cleanRetType, if null q then cleanConstraints else q)
            _ -> (docParamsWithTypes p k, a, q)

        -- Use docstring from AST declaration
        docstr = case mdocstring of
            Just ds -> Just ds
            Nothing -> ddoc

        -- Use cleaned up constraints for generics display
        genericsDoc = if null cleanedQ
                      then empty
                      else docGenericsMarkdown cleanedQ

        header = text "##" <+> text "`" <> pretty n <> text "`" <> genericsDoc <> paramsWithTypes <>
                 docRetTypeFormatted retType
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
    in header $+$ docstrDoc

docDeclWithTypes tenv (Actor _ n q (ActorParams a p k) us ini b deco ddoc) =
    let mdocstring = case lookup n tenv of
            Just info -> extractNameDocstring info
            _ -> Nothing
        -- Use docstring from AST declaration
        docstr = case mdocstring of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text "##" <+> text ("*" ++ declKeyword deco "actor" ++ "*") <+> text "`" <> pretty n <> text "`" <> docGenerics q <> (if a == Abstract then empty else docParamsWithTypes p k)
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
        members = docActorBodyWithTypes (memberTEnv (lookup n tenv)) b
    in header $+$ docstrDoc $+$
       (if isEmpty members then empty else blank $+$ members)

docDeclWithTypes tenv (Class _ n q a b deco ddoc) =
    let mdocstring = case lookup n tenv of
            Just info -> extractNameDocstring info
            _ -> Nothing
        -- Use docstring from AST declaration
        docstr = case mdocstring of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text "##" <+> text ("*" ++ declKeyword deco "class" ++ "*") <+> text "`" <> pretty n <> text "`" <> docGenerics q <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
        methods = docClassBodyWithTypes (memberTEnv (lookup n tenv)) b
    in header $+$ docstrDoc $+$
       (if isEmpty methods then empty else blank $+$ methods)

docDeclWithTypes tenv (Protocol _ n q a b ddoc) =
    let mdocstring = case lookup n tenv of
            Just info -> extractNameDocstring info
            _ -> Nothing
        -- Fall back to extracting from body if not in TEnv
        docstr = case mdocstring of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text "##" <+> text "*protocol*" <+> text "`" <> pretty n <> text "`" <> docGenerics q <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
        methods = docProtocolBodyWithTypes (memberTEnv (lookup n tenv)) b
    in header $+$ docstrDoc $+$
       (if isEmpty methods then empty else blank $+$ methods)

docDeclWithTypes tenv (Typedef _ n q t ddoc) =
    let (targetType, mdocstring) = case lookup n tenv of
            Just info@(NType _ t' _) -> (t', extractNameDocstring info)
            Just info -> (t, extractNameDocstring info)
            _ -> (t, Nothing)
        docstr = case mdocstring of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text "##" <+> text "*type*" <+> text "`" <> pretty n <> text "`" <>
                 docGenerics q <+> text "=" <+> pretty targetType
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
    in header $+$ docstrDoc

docDeclWithTypes tenv (Extension _ q c a b ddoc) =
    -- Use docstring from AST declaration
    let docstr = ddoc
        header = text "##" <+> text "*extension*" <+> text "`" <> pretty c <> text "`" <> docGenerics q <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> blank $+$ text ds
            Nothing -> empty
    in header $+$ docstrDoc

-- | Helper functions for Markdown generation
docGenerics :: QBinds -> Doc
docGenerics [] = empty
docGenerics q = brackets (commaList q)

-- | Document generics for Markdown format
docGenericsMarkdown :: QBinds -> Doc
docGenericsMarkdown [] = empty
docGenericsMarkdown qbs = brackets $ hcat $ punctuate comma $ map renderQBind qbs
  where
    renderQBind (QBind tv []) = pretty (tvname tv)
    renderQBind (QBind tv constraints) =
        pretty (tvname tv) <> parens (hcat $ punctuate comma $ map pretty constraints)

docRetTypeFormatted :: Maybe Type -> Doc
docRetTypeFormatted Nothing = empty
docRetTypeFormatted (Just t) = text " → " <> text "*" <> pretty (SimplifiedType t) <> text "*"

docAncestors :: Pretty a => [a] -> Doc
docAncestors [] = empty
docAncestors as = parens (commaList as)

-- | The keyword that starts the header of a class or actor, after @final when
-- no class or actor can derive from it
declKeyword :: Deco -> String -> String
declKeyword Final kw = "@final " ++ kw
declKeyword _ kw = kw

-- | Format parameters with italicized types
docParamsWithTypes :: PosPar -> KwdPar -> Doc
docParamsWithTypes p k = parens $ docPosParFormatted p <> docKwdParSep p k <> docKwdParFormatted k
  where
    docKwdParSep PosNIL KwdNIL = empty
    docKwdParSep PosNIL _ = empty
    docKwdParSep _ KwdNIL = empty
    docKwdParSep _ _ = text ", "

docPosParFormatted :: PosPar -> Doc
docPosParFormatted PosNIL = empty
docPosParFormatted (PosPar n t e p) =
    let param = pretty n <> formatType t <> formatDefault e
    in case p of
        PosNIL -> param
        _ -> param <> comma <+> docPosParFormatted p
docPosParFormatted (PosSTAR n t) = text "*" <> pretty n <> formatType t

docKwdParFormatted :: KwdPar -> Doc
docKwdParFormatted KwdNIL = empty
docKwdParFormatted (KwdPar n t e k) =
    let param = pretty n <> formatType t <> formatDefault e
    in case k of
        KwdNIL -> param
        _ -> param <> comma <+> docKwdParFormatted k
docKwdParFormatted (KwdSTAR n t) = text "**" <> pretty n <> formatType t

formatType :: Maybe Type -> Doc
formatType Nothing = empty
formatType (Just t) = colon <+> text "*" <> pretty (SimplifiedType t) <> text "*"

formatDefault :: Maybe Expr -> Doc
formatDefault Nothing = empty
formatDefault (Just e) = text " = " <> pretty e



-- | Document class body with types - its attributes and methods in Markdown,
-- with the types they have among the names of the class
docClassBodyWithTypes :: TEnv -> Suite -> Doc
docClassBodyWithTypes te stmts =
    let (attrs, methods) = partitionClassMembersWithTypes te stmts
        attrsDoc = if null attrs
                   then empty
                   else text "**Attributes:**" $+$ blank $+$ vcat (punctuate blank attrs)
        methodsDoc = if null methods
                     then empty
                     else text "**Methods:**" $+$ blank $+$ vcat (punctuate blank methods)
    in case (isEmpty attrsDoc, isEmpty methodsDoc) of
        (True, True) -> empty
        (False, True) -> attrsDoc
        (True, False) -> methodsDoc
        (False, False) -> attrsDoc $+$ blank $+$ methodsDoc

-- | Document actor body with types - its constants, attributes and methods in
-- Markdown, with the types they have among the names of the actor
docActorBodyWithTypes :: TEnv -> Suite -> Doc
docActorBodyWithTypes te stmts =
    let (publics, internals, _) = extractActorMembers stmts
        methods = [docMethodWithTypes te d | Decl _ ds <- stmts, d@Def{} <- ds]
        section _ [] = []
        section title docs = [text ("**" ++ title ++ ":**") $+$ blank $+$ vcat docs]
    in vcat $ intersperse blank $
           section "Public Constants" (map (docAttrMarkdown . attrType te) publics) ++
           section "Internal Attributes" (map (docAttrMarkdown . attrType te) internals) ++
           section "Methods" methods

-- | Document protocol body with types - its method signatures in Markdown, with
-- the types they have among the names of the protocol
docProtocolBodyWithTypes :: TEnv -> Suite -> Doc
docProtocolBodyWithTypes te stmts =
    let methods = concatMap (extractMethodsWithTypes te) stmts
    in if null methods
       then empty
       else text "**Methods:**" $+$ blank $+$ vcat (punctuate blank methods)


-- | Partition class members into attributes and methods with types
partitionClassMembersWithTypes :: TEnv -> Suite -> ([Doc], [Doc])
partitionClassMembersWithTypes te stmts = foldl partition ([], []) stmts
  where
    partition (attrs, methods) (Signature _ vs sc d) = (attrs ++ [docAttribute vs sc], methods)
    partition (attrs, methods) (Decl _ decls) = (attrs, methods ++ map (docMethodWithTypes te) decls)
    partition acc _ = acc

-- | Extract method documentation from statements with types
extractMethodsWithTypes :: TEnv -> Stmt -> [Doc]
extractMethodsWithTypes te (Decl _ decls) = map (docMethodWithTypes te) decls
extractMethodsWithTypes _ (Signature _ vs sc d) = [docMethodSignature vs sc]
extractMethodsWithTypes _ _ = []

-- | Document an attribute in Markdown
docAttribute :: [Name] -> TSchema -> Doc
docAttribute vs (TSchema _ _ t) =
    text "-" <+> text "`" <> commaList vs <> text "`:" <+> text "*" <> pretty (SimplifiedType t) <> text "*"

-- | Document an attribute in Markdown, with its type when it is known
docAttrMarkdown :: (Name, Maybe Type) -> Doc
docAttrMarkdown (n, mt) = text "-" <+> text "`" <> pretty n <> text "`" <> formatType mt


-- | Document a method signature in Markdown
docMethodSignature :: [Name] -> TSchema -> Doc
docMethodSignature vs (TSchema _ _ t) =
    text "-" <+> text "`" <> commaList vs <> text "`:" <+> text "*" <> pretty (SimplifiedType t) <> text "*"

-- | Document a method in Markdown with types
docMethodWithTypes :: TEnv -> Decl -> Doc
docMethodWithTypes tenv (Def _ n q p k a b _ _ ddoc) =
    let (paramsWithTypes, retType) = case lookup n tenv of
            Just (NDef (TSchema _ _ (TFun _ _ posRow kwdRow resType)) _ _) ->
                (docParamsWithTypes (typedPosPars posRow p) (typedKwdPars kwdRow k), Just resType)
            Just (NSig (TSchema _ _ (TFun _ _ posRow kwdRow resType)) _ _) ->
                (docParamsWithTypes (typedPosPars posRow p) (typedKwdPars kwdRow k), Just resType)
            _ -> (docParamsWithTypes p k, a)
        -- As in the terminal output, a method that returns None shows no return type
        shownRetType = case retType of
            Just (TNone _) -> Nothing
            _ -> retType
        signature = text "-" <+> text "`" <> pretty n <> text "`" <> docGenerics q <> paramsWithTypes <>
                    docRetTypeFormatted shownRetType
        docstr = case ddoc of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
    in signature $+$
       (if isEmpty docstr then empty else blank $+$ docstr)
docMethodWithTypes _ _ = empty

-- | Print documentation as Markdown with type information
printMdDoc :: NModule -> Module -> String
printMdDoc nmod m = render (docModuleWithTypes nmod m)

-- | Print documentation as ASCII with optional styling and type information
-- Parameters:
--   useStyle: Enable ANSI control codes (bold + color)
--   tenv: Type environment for enhanced type information
--   module: The module to document
printAsciiDoc :: Bool -> NModule -> Module -> String
printAsciiDoc useStyle nmod m =
    render (docModuleAsciiUnified useStyle nmod m) ++ "\n"


-- Terminal formatting codes
bold, underline, reset :: Bool -> String
bold True = "\ESC[1m"
bold False = ""
underline True = "\ESC[4m"
underline False = ""
reset True = "\ESC[0m"
reset False = ""

-- Color codes (only when color is enabled)
cyan, yellow, green :: Bool -> String
cyan True = "\ESC[36m"
cyan False = ""
yellow True = "\ESC[33m"
yellow False = ""
green True = "\ESC[32m"
green False = ""

-- | Generate ASCII documentation from a module with unified style and type handling
docModuleAsciiUnified :: Bool -> NModule -> Module -> Doc
docModuleAsciiUnified useStyle (NModule _ tenv mdocstring) (Module qn _ _ stmts) =
    -- Use module docstring from NModule
    let moduleDocstring = mdocstring
        (title, restDoc) = case moduleDocstring of
            Just ds -> splitDocstring ds
            Nothing -> ("", Nothing)
        -- Module header with visual emphasis
        header = text (bold useStyle) <> pretty qn <> text (reset useStyle) <>
                 (if null title then empty else text " - " <> text title)
        bodyDoc = case restDoc of
            Just body -> blank $+$ text body $+$ blank
            Nothing -> empty
    in header $+$ bodyDoc $+$ blank $+$ docTopLevelAsciiUnified useStyle (localNames qn tenv) stmts

-- | Document top-level definitions with unified style and type handling
docTopLevelAsciiUnified :: Bool -> TEnv -> Suite -> Doc
docTopLevelAsciiUnified useStyle tenv stmts =
    let docs = concatMap (extractTopLevelUnified useStyle tenv) stmts
        separated = case docs of
            [] -> []
            [d] -> [d]
            (d:ds) -> d : map (blank $+$) ds
    in vcat separated

-- | Extract and document top-level declarations with unified handling
extractTopLevelUnified :: Bool -> TEnv -> Stmt -> [Doc]
extractTopLevelUnified useStyle tenv (Decl _ decls) = map (docDeclUnified useStyle tenv) decls
extractTopLevelUnified useStyle tenv (With _ _ body) = concatMap (extractTopLevelUnified useStyle tenv) body
extractTopLevelUnified _ _ _ = []







-- | Extract QBinds from a type schema
getQBindsFromSchema :: TSchema -> QBinds
getQBindsFromSchema (TSchema _ qb _) = qb

-- | Collect all ugly type variable names from QBinds
collectUglyTypeVars :: QBinds -> [Name]
collectUglyTypeVars qbs = [tvname tv | QBind tv _ <- qbs, isUglyName (tvname tv)]
  where
    isUglyName n = let name = nstr n
                   in length name > 2 && elem '_' name && all isDigit (drop 2 name)

-- | Collect all ugly type variable names from a Type
collectUglyTypeVarsFromType :: Type -> [Name]
collectUglyTypeVarsFromType (TVar _ tv) =
    let name = tvname tv
    in if isUglyName name then [name] else []
  where
    isUglyName n = let nameStr = nstr n
                   in length nameStr > 2 && elem '_' nameStr && all isDigit (drop 2 nameStr)
collectUglyTypeVarsFromType (TFun _ _ posRow kwdRow resType) =
    collectUglyTypeVarsFromType posRow ++ collectUglyTypeVarsFromType kwdRow ++ collectUglyTypeVarsFromType resType
collectUglyTypeVarsFromType (TCon _ (TC _ ts)) = concatMap collectUglyTypeVarsFromType ts
collectUglyTypeVarsFromType (TRow _ _ _ t _ rest) = collectUglyTypeVarsFromType t ++ collectUglyTypeVarsFromType rest
collectUglyTypeVarsFromType (TTuple _ posRow kwdRow) = collectUglyTypeVarsFromType posRow ++ collectUglyTypeVarsFromType kwdRow
collectUglyTypeVarsFromType (TOpt _ t) = collectUglyTypeVarsFromType t
collectUglyTypeVarsFromType _ = []

-- | Create a mapping from ugly names to nice generic names (A, B, C...)
createTypeVarMapping :: [Name] -> [(Name, Name)]
createTypeVarMapping uglyNames = zip uglyNames niceNames
  where
    niceNames = [name [c] | c <- ['A'..'Z']]

-- | Replace ugly type vars with nice names in a type
cleanupTypeVars :: [(Name, Name)] -> Type -> Type
cleanupTypeVars mapping (TVar l tv) =
    case lookup (tvname tv) mapping of
        Just niceName -> TVar l (TV (tvkind tv) niceName)
        Nothing -> TVar l tv
cleanupTypeVars mapping (TFun l fx posRow kwdRow resType) =
    TFun l fx (cleanupTypeVars mapping posRow) (cleanupTypeVars mapping kwdRow) (cleanupTypeVars mapping resType)
cleanupTypeVars mapping (TCon l (TC qn ts)) =
    TCon l (TC qn (map (cleanupTypeVars mapping) ts))
cleanupTypeVars mapping (TRow l k n t d rest) =
    TRow l k n (cleanupTypeVars mapping t) d (cleanupTypeVars mapping rest)
cleanupTypeVars mapping (TTuple l posRow kwdRow) =
    TTuple l (cleanupTypeVars mapping posRow) (cleanupTypeVars mapping kwdRow)
cleanupTypeVars mapping (TOpt l t) =
    TOpt l (cleanupTypeVars mapping t)
cleanupTypeVars _ t = t

-- | Replace ugly type vars with nice names in QBinds
cleanupQBinds :: [(Name, Name)] -> [QBind] -> [QBind]
cleanupQBinds mapping = map cleanupQBind
  where
    cleanupQBind (QBind tv tcons) =
        case lookup (tvname tv) mapping of
            Just niceName -> QBind (TV (tvkind tv) niceName) (map (cleanupTCon mapping) tcons)
            Nothing -> QBind tv (map (cleanupTCon mapping) tcons)

    cleanupTCon :: [(Name, Name)] -> TCon -> TCon
    cleanupTCon mapping (TC qn ts) = TC qn (map (cleanupTypeVars mapping) ts)

-- | Document a declaration with unified style and type handling
docDeclUnified :: Bool -> TEnv -> Decl -> Doc
docDeclUnified useStyle tenv decl@(Def _ n q p k a b d x ddoc) =
    -- Look up inferred type information
    let (inferredType, qConstraints, docstringFromTEnv) = case lookup n tenv of
            Just info@(NDef schema _ _) -> (Just schema, getQBindsFromSchema schema, extractNameDocstring info)
            Just info@(NSig schema _ _) -> (Just schema, getQBindsFromSchema schema, extractNameDocstring info)
            _ -> (Nothing, [], Nothing)

        -- Create a mapping from ugly type vars to nice generic names
        uglyTypeVarsFromQBinds = collectUglyTypeVars qConstraints
        uglyTypeVarsFromType = case inferredType of
            Just (TSchema _ _ t) -> collectUglyTypeVarsFromType t
            _ -> []
        allUglyTypeVars = nub (uglyTypeVarsFromQBinds ++ uglyTypeVarsFromType)
        typeVarMapping = createTypeVarMapping allUglyTypeVars

        -- Transform the inferred types using the mapping
        (paramsWithTypes, retType) = case inferredType of
            Just (TSchema _ _ (TFun _ _ posRow kwdRow resType)) ->
                let cleanPosRow = cleanupTypeVars typeVarMapping posRow
                    cleanKwdRow = cleanupTypeVars typeVarMapping kwdRow
                    cleanRetType = cleanupTypeVars typeVarMapping resType
                in (docParamsStyledWithRows useStyle cleanPosRow cleanKwdRow p k, Just cleanRetType)
            _ -> (docParamsStyledAscii useStyle useStyle p k, a)

        -- Use docstring from AST declaration
        docstr = case docstringFromTEnv of
            Just ds -> Just ds
            Nothing -> ddoc

        -- Show generics if we have them (either explicit or inferred)
        allGenerics = if null q && not (null typeVarMapping)
                      then map snd typeVarMapping  -- Use the nice names from mapping
                      else map (\(QBind tv _) -> tvname tv) q
        genericsDoc = if null allGenerics
                      then empty
                      else brackets $ hcat $ punctuate comma $ map pretty allGenerics

        header = text (bold useStyle) <> pretty n <> text (reset useStyle) <>
                 genericsDoc <> paramsWithTypes <> docRetTypeStyled useStyle useStyle retType
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc)

docDeclUnified useStyle tenv (Actor _ n q (ActorParams a p k) us ini b deco ddoc) =
    let (paramsWithTypes, docstringFromTEnv) = case lookup n tenv of
            Just info@(NAct _ (ActorParams _ posRow kwdRow) us _ _ mdoc) ->
                (docParamsStyledWithRows useStyle posRow kwdRow p k, mdoc)
            _ -> (docParamsStyledAscii useStyle useStyle p k, Nothing)
        -- Use docstring from AST declaration
        docstr = case docstringFromTEnv of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text (cyan useStyle ++ declKeyword deco "actor" ++ reset useStyle) <+>
                 text (bold useStyle) <> pretty n <> text (reset useStyle) <>
                 docGenerics q <> (if a == Abstract then empty else paramsWithTypes)
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
        te = memberTEnv (lookup n tenv)
        (publics, internals, methods) = extractActorMembers b
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc) $+$
       docMembersUnified useStyle "Public Constants:" (map (docAttrUnified . attrType te) publics) $+$
       docMembersUnified useStyle "Internal Attributes:" (map (docAttrUnified . attrType te) internals) $+$
       docMembersUnified useStyle "Methods:" (map (docMethodUnified useStyle te) methods)

docDeclUnified useStyle tenv (Class _ n q a b deco ddoc) =
    let docstringFromTEnv = case lookup n tenv of
            Just info -> extractNameDocstring info
            _ -> Nothing
        -- Always get docstring from either TEnv or AST
        docstr = case docstringFromTEnv of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text (cyan useStyle ++ declKeyword deco "class" ++ reset useStyle) <+>
                 text (bold useStyle) <> pretty n <> text (reset useStyle) <>
                 docGenerics q <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
        te = memberTEnv (lookup n tenv)
        (attrs, methods) = extractClassMembers b
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc) $+$
       docMembersUnified useStyle "Attributes:" (map (docAttrUnified . attrType te) attrs) $+$
       docMembersUnified useStyle "Methods:" (map (docMethodUnified useStyle te) methods)

docDeclUnified useStyle tenv (Protocol _ n q a b ddoc) =
    let docstringFromTEnv = case lookup n tenv of
            Just info -> extractNameDocstring info
            _ -> Nothing
        -- Always get docstring from either TEnv or AST
        docstr = case docstringFromTEnv of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text (cyan useStyle ++ "protocol" ++ reset useStyle) <+>
                 text (bold useStyle) <> pretty n <> text (reset useStyle) <>
                 docGenerics q <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
        -- Document protocol methods
        methods = extractProtocolMethods b
        methodsDoc = if null methods then empty else
            blank $+$ nest 2 (text (yellow useStyle ++ "Methods:" ++ reset useStyle)) $+$
            vcat (intersperse blank [nest 4 (docProtocolMethod meth) | meth <- methods])
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc) $+$ methodsDoc
  where
    -- Document a protocol method
    docProtocolMethod :: (Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String) -> Doc
    docProtocolMethod (methodName, q, p, k, retType, docstr) =
        -- Protocol methods are just signatures
        let header = pretty methodName <> text ":" <+>
                     case retType of
                         Just t -> pretty (SimplifiedType t)
                         Nothing -> text "()"
            docstrDoc = case docstr of
                Just ds -> nest 2 (text ds)
                Nothing -> empty
        in header $+$ (if isEmpty docstrDoc then empty else docstrDoc)

docDeclUnified useStyle tenv (Typedef _ n q t ddoc) =
    let (targetType, docstringFromTEnv) = case lookup n tenv of
            Just info@(NType _ t' _) -> (t', extractNameDocstring info)
            Just info -> (t, extractNameDocstring info)
            _ -> (t, Nothing)
        docstr = case docstringFromTEnv of
            Just ds -> Just ds
            Nothing -> ddoc
        header = text (cyan useStyle ++ "type" ++ reset useStyle) <+>
                 text (bold useStyle) <> pretty n <> text (reset useStyle) <>
                 docGenerics q <+> text "=" <+> pretty targetType
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc)

docDeclUnified useStyle tenv (Extension _ q c a b ddoc) =
    -- Get docstring from AST
    let docstr = ddoc
        header = text (cyan useStyle ++ "extension" ++ reset useStyle) <+>
                 pretty c <> docAncestors a
        docstrDoc = case docstr of
            Just ds -> nest 2 (text ds)
            Nothing -> empty
    in header $+$ (if isEmpty docstrDoc then empty else docstrDoc)

-- | The names inside a class, actor, protocol or extension
memberTEnv :: Maybe NameInfo -> TEnv
memberTEnv (Just (NClass _ _ te _ _)) = te
memberTEnv (Just (NAct _ _ _ te _ _)) = te
memberTEnv (Just (NProto _ _ te _)) = te
memberTEnv (Just (NExt _ _ _ te _ _)) = te
memberTEnv _ = []

-- | The names of a module with the module's own classes, protocols and actors
-- in their types written without the module name, as the module writes them
localNames :: ModName -> TEnv -> TEnv
localNames m = map (fmap info)
  where
    info (NVar t) = NVar (ty t)
    info (NSVar t) = NSVar (ty t)
    info (NDef sc dec doc) = NDef (schema sc) dec doc
    info (NSig sc dec doc) = NSig (schema sc) dec doc
    info (NAct q ps us te dec doc) = NAct (qbinds q) (mapActorParams ty ty ps) (wtcons us) (localNames m te) dec doc
    info (NClass q us te dec doc) = NClass (qbinds q) (wtcons us) (localNames m te) dec doc
    info (NProto q us te doc) = NProto (qbinds q) (wtcons us) (localNames m te) doc
    info (NType q t doc) = NType (qbinds q) (ty t) doc
    info (NExt q c us te ns doc) = NExt (qbinds q) (tcon c) (wtcons us) (localNames m te) ns doc
    info i = i
    schema (TSchema l q t) = TSchema l (qbinds q) (ty t)
    qbinds q = [ QBind v (map tcon ps) | QBind v ps <- q ]
    wtcons = map (fmap tcon)
    tcon (TC n ts) = TC (qname n) (map ty ts)
    qname (GName m' n) | m' == m = NoQ n
    qname n = n
    ty (TCon l c) = TCon l (tcon c)
    ty (TFun l fx p k t) = TFun l (ty fx) (ty p) (ty k) (ty t)
    ty (TTuple l p k) = TTuple l (ty p) (ty k)
    ty (TOpt l t) = TOpt l (ty t)
    ty (TRow l k n t d r) = TRow l k n (ty t) d (ty r)
    ty (TStar l k r) = TStar l k (ty r)
    ty t = t

-- | Positional parameters with the types that the type checker gave them in
-- place of their annotations. A positional row has no names, so parameters and
-- row entries are paired by position. The type of an instance method has no
-- self, so the row can have one entry fewer than the parameters, and they are
-- paired from the end.
typedPosPars :: PosRow -> PosPar -> PosPar
typedPosPars posRow p = fill (replicate (np - nt) Nothing ++ map Just (drop (nt - np) ts)) p
  where
    ts = rowTypes posRow
    nt = length ts
    np = count p
    rowTypes (TRow _ _ _ t _ r) = t : rowTypes r
    rowTypes _ = []
    count (PosPar _ _ _ p') = 1 + count p'
    count _ = 0
    fill (it : its) (PosPar n t e p') = PosPar n (it <|> t) e (fill its p')
    fill _ p' = p'

-- | Keyword parameters with the types that the type checker gave them in place
-- of their annotations, found by name in the keyword row
typedKwdPars :: KwdRow -> KwdPar -> KwdPar
typedKwdPars kwdRow (KwdPar n t e k) = KwdPar n (extractParamTypeFromKwdRow (nstr n) kwdRow <|> t) e (typedKwdPars kwdRow k)
typedKwdPars _ k = k

-- | The quantifiers that the signature of a function shows: those of the type
-- variables in the printed types of its parameters and its result, and those
-- that their constraints need. Rows after * and ** are not printed, so a type
-- variable that only such a row has is left out.
shownQBinds :: QBinds -> PosPar -> KwdPar -> Maybe Type -> QBinds
shownQBinds q p k ret = [ b | b@(QBind v _) <- q, v `elem` vs ]
  where
    vs = grow (concatMap shown (catMaybes (posTypes p ++ kwdTypes k ++ [ret])))
    posTypes (PosPar _ t _ p') = t : posTypes p'
    posTypes (PosSTAR _ t) = [t]
    posTypes PosNIL = []
    kwdTypes (KwdPar _ t _ k') = t : kwdTypes k'
    kwdTypes (KwdSTAR _ t) = [t]
    kwdTypes KwdNIL = []
    grow ws
      | null new = ws
      | otherwise = grow (ws ++ new)
      where new = nub [ w | QBind v ps <- q, v `elem` ws, TC _ ts <- ps, w <- concatMap shown ts, w `notElem` ws ]
    shown (TVar _ v) = [v]
    shown (TCon _ (TC _ ts')) = concatMap shown ts'
    shown (TFun _ _ p' k' t) = shown p' ++ shown k' ++ shown t
    shown (TTuple _ p' k') = shown p' ++ shown k'
    shown (TOpt _ t) = shown t
    shown (TRow _ _ _ t _ r) = shown t ++ shown r
    shown _ = []

-- | An attribute with its annotation, or else with the type it has among the
-- names of its class or actor
attrType :: TEnv -> (Name, Maybe Type) -> (Name, Maybe Type)
attrType te (n, Nothing) = (n, case lookup n te of
                                   Just (NVar t) -> Just t
                                   Just (NSVar t) -> Just t
                                   Just (NSig sc _ _) -> Just (sctype sc)
                                   _ -> Nothing)
attrType _ attr = attr

-- | A titled list of the attributes or methods of a class or actor
docMembersUnified :: Bool -> String -> [Doc] -> Doc
docMembersUnified _ _ [] = empty
docMembersUnified useStyle title members =
    blank $+$ nest 2 (text (yellow useStyle ++ title ++ reset useStyle)) $+$
    vcat (map (nest 4) members)

-- | Document a single attribute
docAttrUnified :: (Name, Maybe Type) -> Doc
docAttrUnified (name, mtype) =
    pretty name <>
    case mtype of
        Just t -> text ": " <> pretty (SimplifiedType t)
        Nothing -> empty

-- | Document a method signature, with the types it has among the names of its
-- class or actor
docMethodUnified :: Bool -> TEnv -> (Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String) -> Doc
docMethodUnified useStyle te (methodName, q, p, k, retType, docstr) =
    let (paramsWithTypes, inferredRetType) =
            case lookup methodName te >>= extractTypeFromNameInfo of
                Just (TFun _ _ posRow kwdRow resType) ->
                    (docParamsStyledWithRows useStyle posRow kwdRow p k, Just resType)
                _ -> (docParamsStyledAscii useStyle useStyle p k, retType)
        -- Don't show return type for __init__ methods or methods that return None
        showRetType = case inferredRetType of
                      Just (TNone _) -> empty
                      Just t -> if nstr methodName == "__init__"
                                then empty
                                else docRetTypeStyled useStyle useStyle (Just t)
                      Nothing -> empty
        header = text (bold useStyle) <> pretty methodName <> text (reset useStyle) <>
                 docGenerics q <> paramsWithTypes <> showRetType
        docstrDoc = case docstr of
            Just ds -> text ds
            Nothing -> empty
    in header $+$ (if isEmpty docstrDoc then empty else nest 2 docstrDoc)
  where
    extractTypeFromNameInfo :: NameInfo -> Maybe Type
    extractTypeFromNameInfo (NDef (TSchema _ _ t) _ _) = Just t
    extractTypeFromNameInfo (NSig (TSchema _ _ t) _ _) = Just t
    extractTypeFromNameInfo _ = Nothing


-- | Document a declaration with man-page visual style and types

-- | Format parameters with visual styling
docParamsStyledAscii :: Bool -> Bool -> PosPar -> KwdPar -> Doc
docParamsStyledAscii useBold useColor p k = parens $ docPosParStyled useBold useColor p <> docKwdParSepAscii p k <> docKwdParStyled useBold useColor k

docPosParStyled :: Bool -> Bool -> PosPar -> Doc
docPosParStyled _ _ PosNIL = empty
docPosParStyled useBold useColor (PosPar n t e p) =
    let param = pretty n <> formatTypeStyled useBold useColor t <> formatDefault e
    in case p of
        PosNIL -> param
        _ -> param <> comma <+> docPosParStyled useBold useColor p
docPosParStyled useBold useColor (PosSTAR n t) = text "*" <> pretty n <> formatTypeStyled useBold useColor t

docKwdParStyled :: Bool -> Bool -> KwdPar -> Doc
docKwdParStyled _ _ KwdNIL = empty
docKwdParStyled useBold useColor (KwdPar n t e k) =
    let param = pretty n <> formatTypeStyled useBold useColor t <> formatDefault e
    in case k of
        KwdNIL -> param
        _ -> param <> comma <+> docKwdParStyled useBold useColor k
docKwdParStyled useBold useColor (KwdSTAR n t) = text "**" <> pretty n <> formatTypeStyled useBold useColor t

formatTypeStyled :: Bool -> Bool -> Maybe Type -> Doc
formatTypeStyled _ _ Nothing = empty
formatTypeStyled useBold useColor (Just t) =
    if useColor
    then colon <+> text (green True) <> pretty (SimplifiedType t) <> text (reset True)
    else colon <+> text (underline useBold) <> pretty (SimplifiedType t) <> text (reset useBold)

-- | Format parameters with visual styling, with the types that the type checker
-- gave them in the rows, or else their annotations
docParamsStyledWithRows :: Bool -> PosRow -> KwdRow -> PosPar -> KwdPar -> Doc
docParamsStyledWithRows useStyle posRow kwdRow p k =
    docParamsStyledAscii useStyle useStyle (typedPosPars posRow p) (typedKwdPars kwdRow k)

docRetTypeStyled :: Bool -> Bool -> Maybe Type -> Doc
docRetTypeStyled _ _ Nothing = empty
docRetTypeStyled useBold useColor (Just t) =
    if useColor
    then text " -> " <> text (green True) <> pretty (SimplifiedType t) <> text (reset True)
    else text " -> " <> text (underline useBold) <> pretty (SimplifiedType t) <> text (reset useBold)

docKwdParSepAscii :: PosPar -> KwdPar -> Doc
docKwdParSepAscii PosNIL KwdNIL = empty
docKwdParSepAscii PosNIL _ = empty
docKwdParSepAscii _ KwdNIL = empty
docKwdParSepAscii _ _ = text ", "

-- | Print documentation as HTML with type information
printHtmlDoc :: NModule -> Module -> String
printHtmlDoc nmod m = unlines
        [ "<!DOCTYPE html>"
        , "<html lang=\"en\">"
        , "<head>"
        , "  <meta charset=\"UTF-8\">"
        , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">"
        , "  <title>" ++ moduleTitle m ++ "</title>"
        , "  <style>"
        , htmlStyles
        , "  </style>"
        , "  <script>"
        , htmlScript
        , "  </script>"
        , "</head>"
        , "<body>"
        , "  <div class=\"container\">"
        , render (docModuleHtmlWithTypes nmod m)
        , "  </div>"
        , "</body>"
        , "</html>"
        ]

-- | Get module title for HTML
moduleTitle :: Module -> String
moduleTitle (Module qn _ _ _) = render (pretty qn)

-- | CSS styles for HTML documentation
htmlStyles :: String
htmlStyles = unlines
    [ "    /* Light theme colors (default) */"
    , "    :root {"
    , "      --text-primary: #24292e;"
    , "      --text-secondary: #6a737d;"
    , "      --text-link: #0366d6;"
    , "      --bg-primary: #ffffff;"
    , "      --bg-secondary: #f6f8fa;"
    , "      --border: #e1e4e8;"
    , "      --code-bg: #f6f8fa;"
    , "      --type-color: #6f42c1;"
    , "      --keyword-color: #d73a49;"
    , "      --generic-color: #e36209;"
    , "      --generic-hover: #fb8532;"
    , "      --shadow: rgba(27, 31, 35, 0.04);"
    , "      --shadow-medium: rgba(27, 31, 35, 0.12);"
    , "    }"
    , "    "
    , "    /* Dark theme colors (activated by OS preference) */"
    , "    @media (prefers-color-scheme: dark) {"
    , "      :root {"
    , "        --text-primary: #c9d1d9;"
    , "        --text-secondary: #8b949e;"
    , "        --text-link: #58a6ff;"
    , "        --bg-primary: #0d1117;"
    , "        --bg-secondary: #161b22;"
    , "        --border: #30363d;"
    , "        --code-bg: #161b22;"
    , "        --type-color: #d2a8ff;"
    , "        --keyword-color: #ff7b72;"
    , "        --generic-color: #ffa657;"
    , "        --generic-hover: #ffb77c;"
    , "        --shadow: rgba(0, 0, 0, 0.3);"
    , "        --shadow-medium: rgba(0, 0, 0, 0.5);"
    , "      }"
    , "    }"
    , "    "
    , "    * { box-sizing: border-box; }"
    , "    "
    , "    body {"
    , "      font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif;"
    , "      font-size: 16px;"
    , "      line-height: 1.5;"
    , "      color: var(--text-primary);"
    , "      background: var(--bg-primary);"
    , "      margin: 0;"
    , "      padding: 0;"
    , "    }"
    , "    "
    , "    .container {"
    , "      max-width: 960px;"
    , "      margin: 0 auto;"
    , "      padding: 2rem;"
    , "    }"
    , "    "
    , "    /* Typography */"
    , "    h1 {"
    , "      font-size: 2rem;"
    , "      font-weight: 600;"
    , "      margin: 0 0 1rem 0;"
    , "      padding-bottom: 0.3rem;"
    , "      border-bottom: 1px solid var(--border);"
    , "    }"
    , "    "
    , "    h2 {"
    , "      font-size: 1.25rem;"
    , "      font-weight: 600;"
    , "      margin: 2.5rem 0 1rem 0;"
    , "    }"
    , "    "
    , "    h3 {"
    , "      font-size: 1rem;"
    , "      font-weight: 600;"
    , "      color: var(--text-secondary);"
    , "      margin: 1.5rem 0 0.5rem 0;"
    , "      text-transform: uppercase;"
    , "      letter-spacing: 0.02em;"
    , "    }"
    , "    "
    , "    /* Indent ATTRIBUTES/METHODS headers under classes/actors */"
    , "    .declaration-block h3 {"
    , "      margin-left: 2rem;"
    , "    }"
    , "    "
    , "    p {"
    , "      margin: 0 0 1rem 0;"
    , "    }"
    , "    "
    , "    /* Code */"
    , "    code {"
    , "      font-family: 'SF Mono', Monaco, Consolas, 'Liberation Mono', 'Courier New', monospace;"
    , "      font-size: 0.875em;"
    , "      background: var(--code-bg);"
    , "      padding: 0.2em 0.4em;"
    , "      border-radius: 3px;"
    , "      border: 1px solid var(--border);"
    , "    }"
    , "    "
    , "    h2 code {"
    , "      background: none;"
    , "      padding: 0;"
    , "      font-size: 1em;"
    , "      border: none;"
    , "    }"
    , "    "
    , "    /* Type coloring */"
    , "    .type {"
    , "      color: var(--type-color);"
    , "    }"
    , "    "
    , "    /* Type links */"
    , "    .type-link {"
    , "      color: var(--type-color);"
    , "      text-decoration: none;"
    , "      border-bottom: 1px dotted var(--type-color);"
    , "    }"
    , "    "
    , "    .type-link:hover {"
    , "      text-decoration: none;"
    , "      border-bottom: 1px solid var(--type-color);"
    , "    }"
    , "    "
    , "    .keyword {"
    , "      color: var(--keyword-color);"
    , "      font-weight: 500;"
    , "      font-size: 1rem;"
    , "    }"
    , "    "
    , "    .param-name {"
    , "      font-weight: 500;"
    , "    }"
    , "    "
    , "    .default-value {"
    , "      color: var(--text-secondary);"
    , "    }"
    , "    "
    , "    /* Generic type parameters */"
    , "    .generic-type {"
    , "      color: var(--generic-color);"
    , "      cursor: pointer;"
    , "      transition: color 0.2s ease;"
    , "      position: relative;"
    , "      display: inline-block;"
    , "    }"
    , "    "
    , "    .generic-type:hover,"
    , "    .generic-type.highlight {"
    , "      color: var(--generic-hover);"
    , "      text-decoration: underline;"
    , "      text-decoration-style: dotted;"
    , "    }"
    , "    "
    , "    /* Tooltip for generic types - default position below */"
    , "    .generic-type[data-tooltip]:hover::after {"
    , "      content: attr(data-tooltip);"
    , "      display: block;"
    , "      position: absolute;"
    , "      top: 100%;"
    , "      left: 50%;"
    , "      transform: translateX(-50%);"
    , "      margin-top: 5px;"
    , "      padding: 8px 12px;"
    , "      background-color: rgba(0, 0, 0, 0.8);"
    , "      color: white;"
    , "      font-size: 0.75rem;"
    , "      font-weight: normal;"
    , "      white-space: pre-wrap;"
    , "      max-width: 700px;"
    , "      min-width: 200px;"
    , "      text-align: left;"
    , "      border-radius: 4px;"
    , "      pointer-events: none;"
    , "      opacity: 0;"
    , "      animation: fadeIn 0.2s ease-in-out forwards;"
    , "      z-index: 1000;"
    , "    }"
    , "    "
    , "    /* Tooltip positioned above when not near top */"
    , "    .generic-type[data-tooltip]:not(.tooltip-below):hover::after {"
    , "      top: auto;"
    , "      bottom: 100%;"
    , "      margin-top: 0;"
    , "      margin-bottom: 5px;"
    , "    }"
    , "    "
    , "    @keyframes fadeIn {"
    , "      from { opacity: 0; }"
    , "      to { opacity: 1; }"
    , "    }"
    , "    "
    , "    /* Documentation strings */"
    , "    .docstring {"
    , "      color: var(--text-secondary);"
    , "      margin: 0.5rem 0 1.5rem 0;"
    , "      padding-left: 1rem;"
    , "    }"
    , "    "
    , "    .module-doc {"
    , "      margin: 1rem 0 2rem 0;"
    , "      color: var(--text-primary);"
    , "      font-size: 1.1rem;"
    , "      line-height: 1.6;"
    , "    }"
    , "    "
    , "    /* Sections */"
    , "    .section {"
    , "      margin: 1.5rem 0;"
    , "      padding-left: 2rem;"
    , "    }"
    , "    "
    , "    /* Lists */"
    , "    ul {"
    , "      list-style: none;"
    , "      padding: 0;"
    , "      margin: 0;"
    , "    }"
    , "    "
    , "    li {"
    , "      margin: 0.5rem 0;"
    , "    }"
    , "    "
    , "    /* Attribute items */"
    , "    .attribute-item {"
    , "      margin: 0.5rem 0;"
    , "      padding-left: 1rem;"
    , "      border-left: 3px solid var(--border);"
    , "    }"
    , "    "
    , "    .attribute-item code {"
    , "      background: none;"
    , "      padding: 0;"
    , "      border: none;"
    , "    }"
    , "    "
    , "    /* Method items */"
    , "    .method-item {"
    , "      margin: 1rem 0;"
    , "    }"
    , "    "
    , "    .method-signature {"
    , "      font-family: 'SF Mono', Monaco, Consolas, monospace;"
    , "      font-size: 0.875rem;"
    , "      padding-left: 1rem;"
    , "      border-left: 3px solid var(--border);"
    , "    }"
    , "    "
    , "    .method-signature code {"
    , "      background: none;"
    , "      padding: 0;"
    , "      border: none;"
    , "    }"
    , "    "
    , "    .method-doc {"
    , "      color: var(--text-secondary);"
    , "      margin: 0.25rem 0 0 1.5rem;"
    , "      font-size: 0.875rem;"
    , "    }"
    , "    "
    , "    /* Attributes and methods sections */"
    , "    .attributes, .methods {"
    , "      margin: 1.5rem 0 1.5rem 2rem;"
    , "    }"
    , "    "
    , "    /* Declaration blocks - no visual boxes, just spacing */"
    , "    .declaration-block {"
    , "      margin: 2rem 0;"
    , "    }"
    , "    "
    , "    /* Module index styles */"
    , "    .module-list {"
    , "      list-style: none;"
    , "      padding: 0;"
    , "      margin: 0;"
    , "    }"
    , "    "
    , "    .module-item {"
    , "      margin: 0.5rem 0;"
    , "      padding: 0.75rem 1rem;"
    , "      background: var(--bg-secondary);"
    , "      border-radius: 6px;"
    , "      border: 1px solid var(--border);"
    , "      transition: all 0.2s ease;"
    , "    }"
    , "    "
    , "    .module-item:hover {"
    , "      border-color: var(--text-link);"
    , "      transform: translateY(-1px);"
    , "    }"
    , "    "
    , "    .module-link {"
    , "      text-decoration: none;"
    , "      color: var(--text-link);"
    , "      font-weight: 500;"
    , "      display: block;"
    , "    }"
    , "    "
    , "    .module-path {"
    , "      font-family: 'SF Mono', Monaco, Consolas, monospace;"
    , "      font-size: 0.875rem;"
    , "    }"
    , "    "
    , "    .module-doc {"
    , "      color: var(--text-secondary);"
    , "      font-size: 0.875rem;"
    , "      margin-top: 0.25rem;"
    , "    }"
    , "    "
    , "    /* Smooth transitions for theme changes */"
    , "    * {"
    , "      transition: background-color 0.3s ease, color 0.3s ease, border-color 0.3s ease;"
    , "    }"
    , "    "
    , "    /* Responsive */"
    , "    @media (max-width: 768px) {"
    , "      .container {"
    , "        padding: 1rem;"
    , "      }"
    , "      h1 {"
    , "        font-size: 1.75rem;"
    , "      }"
    , "      h2 {"
    , "        font-size: 1.25rem;"
    , "      }"
    , "    }"
    ]

-- | JavaScript for generic type hover effects
htmlScript :: String
htmlScript = unlines
    [ "    document.addEventListener('DOMContentLoaded', function() {"
    , "      const genericTypes = document.querySelectorAll('.generic-type');"
    , "      "
    , "      genericTypes.forEach(function(elem) {"
    , "        elem.addEventListener('mouseenter', function() {"
    , "          const typeName = elem.getAttribute('data-generic');"
    , "          "
    , "          // Check if tooltip would go off-screen at the top"
    , "          const rect = elem.getBoundingClientRect();"
    , "          const tooltipHeight = 200; // Approximate height"
    , "          if (rect.top < tooltipHeight) {"
    , "            elem.classList.add('tooltip-below');"
    , "          } else {"
    , "            elem.classList.remove('tooltip-below');"
    , "          }"
    , "          "
    , "          // Get the scope attribute - all generic types should have this"
    , "          const scope = elem.getAttribute('data-scope');"
    , "          "
    , "          // Only highlight elements with same type name AND same scope"
    , "          document.querySelectorAll('.generic-type[data-generic=\"' + typeName + '\"][data-scope=\"' + scope + '\"]').forEach(function(t) {"
    , "            t.classList.add('highlight');"
    , "          });"
    , "        });"
    , "        "
    , "        elem.addEventListener('mouseleave', function() {"
    , "          const typeName = elem.getAttribute('data-generic');"
    , "          document.querySelectorAll('.generic-type[data-generic=\"' + typeName + '\"].highlight').forEach(function(t) {"
    , "            t.classList.remove('highlight');"
    , "          });"
    , "        });"
    , "      });"
    , "    });"
    ]


-- | Generate HTML documentation from a module with type information
docModuleHtmlWithTypes :: NModule -> Module -> Doc
docModuleHtmlWithTypes (NModule _ tenv mdocstring) (Module modName _ _ stmts) =
    -- Use module docstring from NModule
    let tenvMap = docTEnv (localNames modName tenv)
        moduleDocstring = mdocstring
        (title, restDoc) = case moduleDocstring of
            Just ds -> splitDocstring ds
            Nothing -> ("", Nothing)
        header = text "<h1>" <> text (render (pretty modName)) <>
                 (if null title then empty else text " - " <> text (htmlEscape title)) <> text "</h1>"
        bodyDoc = case restDoc of
            Just body -> text "<div class=\"module-doc\">" <> text (nl2br $ htmlEscape body) <> text "</div>"
            Nothing -> empty
        -- Collect class info from both local module and type environment
        classInfos = collectClassInfos modName tenvMap stmts
    in header $+$ bodyDoc $+$ docTopLevelHtmlWithTypesAndClassInfo tenvMap modName classInfos stmts
  where
    nl2br = intercalate "<br>" . lines

-- | Collect class information from local module and imported modules
collectClassInfos :: ModName -> DocTEnv -> Suite -> Set ClassInfo
collectClassInfos currentModule tenv stmts =
    let localClasses = Set.map (\n -> ClassInfo n currentModule True) (collectClassNames stmts)
        importedClasses = Map.foldrWithKey addClassInfo Set.empty tenv
    in Set.union localClasses importedClasses
  where
    addClassInfo n NClass{} = Set.insert (ClassInfo n currentModule False)  -- Mark as imported
    addClassInfo _ _        = id

-- | Collect all class names defined in the module
collectClassNames :: Suite -> Set Name
collectClassNames stmts = Set.fromList $ concatMap extractClassNames stmts
  where
    extractClassNames :: Stmt -> [Name]
    extractClassNames (Decl _ decls) = concatMap extractClassNamesFromDecl decls
    extractClassNames (With _ _ body) = concatMap extractClassNames body
    extractClassNames _ = []

    extractClassNamesFromDecl :: Decl -> [Name]
    extractClassNamesFromDecl (Class _ n _ _ _ _ _) = [n]
    extractClassNamesFromDecl _ = []

-- | Data type to track class locations for cross-module linking
data ClassInfo = ClassInfo
    { ciName :: Name
    , ciModule :: ModName
    , ciIsLocal :: Bool  -- True if in current module
    } deriving (Eq, Ord, Show)

-- | Compute relative path between two module paths
computeRelativeModulePath :: ModName -> ModName -> String
computeRelativeModulePath currentModule targetModule =
    let currentPath = modPath currentModule
        targetPath = modPath targetModule
        -- Number of directories to go up from current module
        -- For modules in the root (length 1), we don't go up any levels
        -- For nested modules, we go up (length - 1) levels
        upLevels = if length currentPath > 1 then length currentPath - 1 else 0
        prefix = concat (replicate upLevels "../")
        targetFile = if null targetPath
                     then "index.html"  -- Root module
                     else intercalate "/" targetPath ++ ".html"
    in if upLevels == 0 then targetFile else prefix ++ targetFile

-- | Extract and document top-level definitions in HTML with types and class info
docTopLevelHtmlWithTypesAndClassInfo :: DocTEnv -> ModName -> Set ClassInfo -> Suite -> Doc
docTopLevelHtmlWithTypesAndClassInfo tenv currentModule classInfos stmts =
    let docs = concatMap (extractTopLevelHtmlWithTypesAndClassInfo tenv currentModule classInfos) stmts
        separated = case docs of
            [] -> []
            [d] -> [d]
            (d:ds) -> d : map (blank $+$) ds
    in vcat separated

-- | Extract documentation-worthy top-level statements for HTML with types and class info
extractTopLevelHtmlWithTypesAndClassInfo :: DocTEnv -> ModName -> Set ClassInfo -> Stmt -> [Doc]
extractTopLevelHtmlWithTypesAndClassInfo tenv currentModule classInfos (Decl _ decls) =
    map (docDeclHtmlWithTypesAndClassInfo tenv currentModule classInfos) decls
extractTopLevelHtmlWithTypesAndClassInfo tenv currentModule classInfos (With _ _ body) =
    concatMap (extractTopLevelHtmlWithTypesAndClassInfo tenv currentModule classInfos) body
extractTopLevelHtmlWithTypesAndClassInfo _ _ _ _ = []

-- | Escape HTML special characters
htmlEscape :: String -> String
htmlEscape [] = []
htmlEscape ('<':xs) = "&lt;" ++ htmlEscape xs
htmlEscape ('>':xs) = "&gt;" ++ htmlEscape xs
htmlEscape ('&':xs) = "&amp;" ++ htmlEscape xs
htmlEscape ('"':xs) = "&quot;" ++ htmlEscape xs
htmlEscape ('\'':xs) = "&#39;" ++ htmlEscape xs
htmlEscape (x:xs) = x : htmlEscape xs

-- | Extract generic type names from QBinds
extractGenerics :: QBinds -> Set Name
extractGenerics binds = Set.fromList [tvname tv | QBind tv _ <- binds]

-- | Check if a parameter name is a witness parameter
isWitnessParam :: Name -> Bool
isWitnessParam n = case nstr n of
    'W':'_':rest -> all isDigit rest && not (null rest)
    _ -> False
  where
    isDigit c = c >= '0' && c <= '9'

-- | Simplify a qualified name by removing builtin module prefix
simplifyQName :: QName -> QName
simplifyQName (GName m n) | modPath m == ["__builtin__"] = NoQ n
simplifyQName qn = qn

-- | Wrapper for simplified type pretty printing
newtype SimplifiedType = SimplifiedType Type

instance Pretty SimplifiedType where
    pretty (SimplifiedType t) = prettySimplifiedType t

prettyDefaultSpec :: DefaultSpec -> Doc
prettyDefaultSpec (DfltExpr source _) = text " = " <> pretty source

renderDefaultSpec :: DefaultSpec -> String
renderDefaultSpec (DfltExpr source _) = " = " ++ render (pretty source)

-- | Pretty print a type with simplified qualified names
prettySimplifiedType :: Type -> Doc
prettySimplifiedType (TVar _ tv) = pretty tv
prettySimplifiedType (TCon _ tc) = prettySimplifiedTCon tc
prettySimplifiedType (TFun _ _ posrow kwdrow restype) =
    let args = prettySimplifiedFunArgs posrow kwdrow
    in if isEmpty args
       then prettySimplifiedType restype
       else args <+> text "->" <+> prettySimplifiedType restype
prettySimplifiedType (TTuple _ posrow kwdrow) =
    parens (prettySimplifiedTupleArgs posrow kwdrow)
prettySimplifiedType (TOpt _ t) = text "?" <> prettySimplifiedType t
prettySimplifiedType (TNone _) = text "None"
prettySimplifiedType (TLength _ n) = pretty n
prettySimplifiedType (TWild _) = text "_"
prettySimplifiedType (TNil _ _) = empty
prettySimplifiedType (TRow _ _ label rtype d rtail) =
    pretty label <> colon <+> prettySimplifiedType rtype <> maybe empty prettyDefaultSpec d <>
    case rtail of
        TNil _ _ -> empty
        _ -> comma <+> prettySimplifiedType rtail
prettySimplifiedType (TStar _ _ rtail) = text "*" <> prettySimplifiedType rtail
prettySimplifiedType (TFX _ fx) = pretty fx

prettySimplifiedTCon :: TCon -> Doc
prettySimplifiedTCon (TC qn ts)
    | qn == qnList && length ts == 1 = text "list" <> brackets (prettySimplifiedType (head ts))
    | qn == qnDict && length ts == 2 = text "dict" <> brackets (prettySimplifiedType (head ts) <> comma <+> prettySimplifiedType (ts !! 1))
    | qn == qnSetT && length ts == 1 = text "set" <> brackets (prettySimplifiedType (head ts))
    | otherwise = pretty (simplifyQName qn) <>
        if null ts then empty else brackets (hcat $ punctuate comma [pretty (SimplifiedType t) | t <- ts])
  where
    hcat [] = empty
    hcat [x] = x
    hcat (x:xs) = x <> hcat xs

prettySimplifiedFunArgs :: PosRow -> KwdRow -> Doc
prettySimplifiedFunArgs posrow kwdrow =
    let posArgs = prettySimplifiedPosRow posrow
        kwdArgs = prettySimplifiedKwdRow kwdrow
    in case (isEmpty posArgs, isEmpty kwdArgs) of
        (True, True) -> empty
        (False, True) -> parens posArgs
        (True, False) -> parens kwdArgs
        (False, False) -> parens (posArgs <> comma <+> kwdArgs)

prettySimplifiedTupleArgs :: PosRow -> KwdRow -> Doc
prettySimplifiedTupleArgs posrow kwdrow =
    let posArgs = prettySimplifiedPosRow posrow
        kwdArgs = prettySimplifiedKwdRow kwdrow
    in case (isEmpty posArgs, isEmpty kwdArgs) of
        (True, True) -> empty
        (False, True) -> posArgs
        (True, False) -> kwdArgs
        (False, False) -> posArgs <> comma <+> kwdArgs

prettySimplifiedPosRow :: PosRow -> Doc
prettySimplifiedPosRow (TNil _ _) = empty
prettySimplifiedPosRow (TRow _ _ _ rtype Nothing rtail) =
    prettySimplifiedType rtype <>
    case rtail of
        TNil _ _ -> empty
        _ -> comma <+> prettySimplifiedPosRow rtail
prettySimplifiedPosRow (TRow _ _ label rtype (Just d) rtail) =
    pretty label <> colon <+> prettySimplifiedType rtype <> prettyDefaultSpec d <>
    case rtail of
        TNil _ _ -> empty
        _ -> comma <+> prettySimplifiedPosRow rtail
prettySimplifiedPosRow (TStar _ _ _) = text "*args"
prettySimplifiedPosRow t = prettySimplifiedType t

prettySimplifiedKwdRow :: KwdRow -> Doc
prettySimplifiedKwdRow (TNil _ _) = empty
prettySimplifiedKwdRow (TRow _ _ label rtype d rtail) =
    pretty label <> colon <+> prettySimplifiedType rtype <> maybe empty prettyDefaultSpec d <>
    case rtail of
        TNil _ _ -> empty
        _ -> comma <+> prettySimplifiedKwdRow rtail
prettySimplifiedKwdRow (TStar _ _ _) = text "**kwargs"
prettySimplifiedKwdRow t = prettySimplifiedType t

-- | Render type with generic type highlighting, constraints and class links (with current module for relative paths)
renderTypeWithGenericsConstraintsAndClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> Type -> String
renderTypeWithGenericsConstraintsAndClassesAndModule currentModule generics constraints classNames t =
    renderTypeHtmlWithClassesAndModule currentModule generics constraints classNames t
  where
    renderTypeHtmlWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> Type -> String
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TVar _ tv)
        | Set.member (tvname tv) gens =
            let nameStr = render (pretty (tvname tv))
                -- Find constraints for this type variable
                tvConstraints = [preds | QBind qtv preds <- cons, tvname qtv == tvname tv]
                tooltip = case tvConstraints of
                    [] -> "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                          nameStr ++ "s must be the same type."
                    (preds:_) -> if null preds
                        then "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                             nameStr ++ "s must be the same type."
                        else "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                             nameStr ++ "s must be the same type.\n\n" ++ nameStr ++ " must support:\n" ++
                             concatMap formatPredAsListItem preds
                formatPredAsListItem p = "  • " ++ formatConstraintNameLocal p ++ " protocol (" ++ protocolExample p ++ ")\n"
                formatConstraintNameLocal (TC qn _) = render . pretty . simplifyQName $ qn
            in "<span class=\"generic-type\" data-generic=\"" ++ nameStr ++
               "\" data-tooltip=\"" ++ tooltip ++ "\">" ++ nameStr ++ "</span>"
        | otherwise =
            let simplified = render (pretty (SimplifiedType (TVar NoLoc tv)))
            in if simplified == render (pretty (tvname tv))
               then simplified  -- Already simplified
               else simplified
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TCon _ tc) =
        renderTConHtmlSimplifiedWithClassesAndModule curMod gens cons classes tc
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TFun _ _ posrow kwdrow restype) =
        let args = renderFunArgsWithClassesAndModule curMod gens cons classes posrow kwdrow
        in if null args
           then renderTypeHtmlWithClassesAndModule curMod gens cons classes restype
           else args ++ " -> " ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes restype
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TTuple _ posrow kwdrow) =
        "(" ++ renderTupleArgsWithClassesAndModule curMod gens cons classes posrow kwdrow ++ ")"
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TOpt _ t) =
        "?" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes t
    renderTypeHtmlWithClassesAndModule _ gens _ _ (TNone _) = "None"
    renderTypeHtmlWithClassesAndModule _ gens _ _ (TWild _) = "_"
    renderTypeHtmlWithClassesAndModule _ gens _ _ (TNil _ _) = ""
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TRow _ _ label rtype d rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtype ++ maybe "" renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtail
    renderTypeHtmlWithClassesAndModule curMod gens cons classes (TStar _ _ rtail) =
        "*" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtail
    renderTypeHtmlWithClassesAndModule _ gens _ _ (TFX _ fx) = render (pretty fx)
    renderTypeHtmlWithClassesAndModule curMod gens _ classes t =
        render (pretty (SimplifiedType t))  -- Fallback for any other type

    renderTConHtmlSimplifiedWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> TCon -> String
    renderTConHtmlSimplifiedWithClassesAndModule curMod gens cons classes (TC qn ts)
        | qn == qnList && length ts == 1 = "[" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes (head ts) ++ "]"
        | qn == qnDict && length ts == 2 =
            "{" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes (head ts) ++ ": " ++
            renderTypeHtmlWithClassesAndModule curMod gens cons classes (ts !! 1) ++ "}"
        | qn == qnSetT && length ts == 1 = "{" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes (head ts) ++ "}"
        | otherwise =
            let simpleName = simplifyQName qn
                nameStr = render (pretty simpleName)
                -- Generate link based on qualified name with relative paths
                linkStr = case qn of
                    NoQ n -> if Set.member n classes
                            then "<a href=\"#class-" ++ nameStr ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
                            else nameStr
                    QName m n ->
                        -- This is a qualified name from another module
                        let relativePath = computeRelativeModulePath curMod m
                            url = relativePath ++ "#class-" ++ render (pretty n)
                        in "<a href=\"" ++ url ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
                    GName m n ->
                        -- Global name (e.g., from __builtin__)
                        let modPathList = modPath m
                        in if modPathList == ["__builtin__"]
                           then nameStr  -- Don't link builtin types
                           else
                               let relativePath = computeRelativeModulePath curMod m
                                   url = relativePath ++ "#class-" ++ render (pretty n)
                               in "<a href=\"" ++ url ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
            in linkStr ++ if null ts then "" else "[" ++ intercalate ", " (map (renderTypeHtmlWithClassesAndModule curMod gens cons classes) ts) ++ "]"

    renderFunArgsWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> PosRow -> KwdRow -> String
    renderFunArgsWithClassesAndModule curMod gens cons classes posrow kwdrow =
        let posArgs = renderPosRowWithClassesAndModule curMod gens cons classes posrow
            kwdArgs = renderKwdRowWithClassesAndModule curMod gens cons classes kwdrow
        in case (posArgs, kwdArgs) of
            ("", "") -> ""
            (p, "") -> "(" ++ p ++ ")"
            ("", k) -> "(" ++ k ++ ")"
            (p, k) -> "(" ++ p ++ ", " ++ k ++ ")"

    renderTupleArgsWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> PosRow -> KwdRow -> String
    renderTupleArgsWithClassesAndModule curMod gens cons classes posrow kwdrow =
        let posArgs = renderPosRowWithClassesAndModule curMod gens cons classes posrow
            kwdArgs = renderKwdRowWithClassesAndModule curMod gens cons classes kwdrow
        in case (posArgs, kwdArgs) of
            ("", "") -> ""
            (p, "") -> p
            ("", k) -> k
            (p, k) -> p ++ ", " ++ k

    renderPosRowWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> PosRow -> String
    renderPosRowWithClassesAndModule _ _ _ _ (TNil _ _) = ""
    renderPosRowWithClassesAndModule curMod gens cons classes (TRow _ _ _ rtype Nothing rtail) =
        renderTypeHtmlWithClassesAndModule curMod gens cons classes rtype ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderPosRowWithClassesAndModule curMod gens cons classes rtail
    renderPosRowWithClassesAndModule curMod gens cons classes (TRow _ _ label rtype (Just d) rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtype ++ renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderPosRowWithClassesAndModule curMod gens cons classes rtail
    renderPosRowWithClassesAndModule _ _ _ _ (TStar _ _ _) = "*args"
    renderPosRowWithClassesAndModule curMod gens cons classes t = renderTypeHtmlWithClassesAndModule curMod gens cons classes t

    renderKwdRowWithClassesAndModule :: ModName -> Set Name -> QBinds -> Set Name -> KwdRow -> String
    renderKwdRowWithClassesAndModule _ _ _ _ (TNil _ _) = ""
    renderKwdRowWithClassesAndModule curMod gens cons classes (TRow _ _ label rtype Nothing rtail) =
        render (pretty label) ++ "=" ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtype ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderKwdRowWithClassesAndModule curMod gens cons classes rtail
    renderKwdRowWithClassesAndModule curMod gens cons classes (TRow _ _ label rtype (Just d) rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesAndModule curMod gens cons classes rtype ++ renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderKwdRowWithClassesAndModule curMod gens cons classes rtail
    renderKwdRowWithClassesAndModule _ _ _ _ (TStar _ _ _) = "**kwargs"
    renderKwdRowWithClassesAndModule curMod gens cons classes t = renderTypeHtmlWithClassesAndModule curMod gens cons classes t

-- | Render type with generic type highlighting, constraints, class links and scope
renderTypeWithGenericsConstraintsClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> Type -> String
renderTypeWithGenericsConstraintsClassesModuleAndScope currentModule generics constraints classNames scope t =
    renderTypeHtmlWithClassesModuleAndScope currentModule generics constraints classNames scope t
  where
    renderTypeHtmlWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> Type -> String
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TVar _ tv)
        | Set.member (tvname tv) gens =
            let nameStr = render (pretty (tvname tv))
                -- Find constraints for this type variable
                tvConstraints = [preds | QBind qtv preds <- cons, tvname qtv == tvname tv]
                tooltip = case tvConstraints of
                    [] -> "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                          nameStr ++ "s must be the same type."
                    (preds:_) -> if null preds
                        then "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                             nameStr ++ "s must be the same type."
                        else "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                             nameStr ++ "s must be the same type.\n\n" ++ nameStr ++ " must support:\n" ++
                             concatMap formatPredAsListItem preds
                formatPredAsListItem p = "  • " ++ formatConstraintNameLocal p ++ " protocol (" ++ protocolExample p ++ ")\n"
                formatConstraintNameLocal (TC qn _) = render . pretty . simplifyQName $ qn
            in "<span class=\"generic-type\" data-generic=\"" ++ nameStr ++
               "\" data-scope=\"" ++ scope ++
               "\" data-tooltip=\"" ++ tooltip ++ "\">" ++ nameStr ++ "</span>"
        | otherwise =
            let simplified = render (pretty (SimplifiedType (TVar NoLoc tv)))
            in if simplified == render (pretty (tvname tv))
               then simplified  -- Already simplified
               else simplified
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TCon _ tc) =
        renderTConHtmlSimplifiedWithClassesModuleAndScope curMod gens cons classes scope tc
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TFun _ _ posrow kwdrow restype) =
        let args = renderFunArgsWithClassesModuleAndScope curMod gens cons classes scope posrow kwdrow
        in if null args
           then renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope restype
           else args ++ " -> " ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope restype
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TTuple _ posrow kwdrow) =
        "(" ++ renderTupleArgsWithClassesModuleAndScope curMod gens cons classes scope posrow kwdrow ++ ")"
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TOpt _ t) =
        "?" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope t
    renderTypeHtmlWithClassesModuleAndScope _ _ _ _ _ (TNone _) = "None"
    renderTypeHtmlWithClassesModuleAndScope _ _ _ _ _ (TWild _) = "_"
    renderTypeHtmlWithClassesModuleAndScope _ _ _ _ _ (TNil _ _) = ""
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TRow _ _ label rtype d rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtype ++ maybe "" renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (TStar _ _ rtail) =
        "*" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderTypeHtmlWithClassesModuleAndScope _ _ _ _ _ (TFX _ fx) = render (pretty fx)
    renderTypeHtmlWithClassesModuleAndScope curMod gens _ classes scope t =
        render (pretty (SimplifiedType t))  -- Fallback for any other type

    renderTConHtmlSimplifiedWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> TCon -> String
    renderTConHtmlSimplifiedWithClassesModuleAndScope curMod gens cons classes scope (TC qn ts)
        | qn == qnList && length ts == 1 = "[" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (head ts) ++ "]"
        | qn == qnDict && length ts == 2 =
            "{" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (head ts) ++ ": " ++
            renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (ts !! 1) ++ "}"
        | qn == qnSetT && length ts == 1 = "{" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope (head ts) ++ "}"
        | otherwise =
            let simpleName = simplifyQName qn
                nameStr = render (pretty simpleName)
                -- Generate link based on qualified name with relative paths
                linkStr = case qn of
                    NoQ n -> if Set.member n classes
                            then "<a href=\"#class-" ++ nameStr ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
                            else nameStr
                    QName m n ->
                        -- This is a qualified name from another module
                        let relativePath = computeRelativeModulePath curMod m
                            url = relativePath ++ "#class-" ++ render (pretty n)
                        in "<a href=\"" ++ url ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
                    GName m n ->
                        -- Global name (e.g., from __builtin__)
                        let modPathList = modPath m
                        in if modPathList == ["__builtin__"]
                           then nameStr  -- Don't link builtin types
                           else
                               let relativePath = computeRelativeModulePath curMod m
                                   url = relativePath ++ "#class-" ++ render (pretty n)
                               in "<a href=\"" ++ url ++ "\" class=\"type-link\">" ++ nameStr ++ "</a>"
            in linkStr ++ if null ts then "" else "[" ++ intercalate ", " (map (renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope) ts) ++ "]"

    renderFunArgsWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> PosRow -> KwdRow -> String
    renderFunArgsWithClassesModuleAndScope curMod gens cons classes scope posrow kwdrow =
        let posArgs = renderPosRowWithClassesModuleAndScope curMod gens cons classes scope posrow
            kwdArgs = renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope kwdrow
        in case (posArgs, kwdArgs) of
            ("", "") -> ""
            (p, "") -> "(" ++ p ++ ")"
            ("", k) -> "(" ++ k ++ ")"
            (p, k) -> "(" ++ p ++ ", " ++ k ++ ")"

    renderTupleArgsWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> PosRow -> KwdRow -> String
    renderTupleArgsWithClassesModuleAndScope curMod gens cons classes scope posrow kwdrow =
        let posArgs = renderPosRowWithClassesModuleAndScope curMod gens cons classes scope posrow
            kwdArgs = renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope kwdrow
        in case (posArgs, kwdArgs) of
            ("", "") -> ""
            (p, "") -> p
            ("", k) -> k
            (p, k) -> p ++ ", " ++ k

    renderPosRowWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> PosRow -> String
    renderPosRowWithClassesModuleAndScope _ _ _ _ _ (TNil _ _) = ""
    renderPosRowWithClassesModuleAndScope curMod gens cons classes scope (TRow _ _ _ rtype Nothing rtail) =
        renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtype ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderPosRowWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderPosRowWithClassesModuleAndScope curMod gens cons classes scope (TRow _ _ label rtype (Just d) rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtype ++ renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderPosRowWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderPosRowWithClassesModuleAndScope _ _ _ _ _ (TStar _ _ _) = "*args"
    renderPosRowWithClassesModuleAndScope curMod gens cons classes scope t = renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope t

    renderKwdRowWithClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> KwdRow -> String
    renderKwdRowWithClassesModuleAndScope _ _ _ _ _ (TNil _ _) = ""
    renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope (TRow _ _ label rtype Nothing rtail) =
        render (pretty label) ++ "=" ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtype ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope (TRow _ _ label rtype (Just d) rtail) =
        render (pretty label) ++ ": " ++ renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope rtype ++ renderDefaultSpec d ++
        case rtail of
            TNil _ _ -> ""
            _ -> ", " ++ renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope rtail
    renderKwdRowWithClassesModuleAndScope _ _ _ _ _ (TStar _ _ _) = "**kwargs"
    renderKwdRowWithClassesModuleAndScope curMod gens cons classes scope t = renderTypeHtmlWithClassesModuleAndScope curMod gens cons classes scope t

-- Extract parameter type from keyword row
extractParamTypeFromKwdRow :: String -> Type -> Maybe Type
extractParamTypeFromKwdRow _ (TNil _ _) = Nothing
extractParamTypeFromKwdRow name (TRow _ _ n t _ rest)
    | nstr n == name = Just t
    | otherwise = extractParamTypeFromKwdRow name rest
extractParamTypeFromKwdRow _ _ = Nothing

-- | Document a declaration in HTML format with type information and class links
-- | Document a declaration in HTML with types and class info for cross-module linking
docDeclHtmlWithTypesAndClassInfo :: DocTEnv -> ModName -> Set ClassInfo -> Decl -> Doc
docDeclHtmlWithTypesAndClassInfo tenv currentModule classInfos decl =
    let classNames = Set.map ciName $ Set.filter ciIsLocal classInfos
    in docDeclHtmlWithTypesAndClassesAndModule tenv currentModule classNames decl

-- | Document a declaration in HTML with module context for proper cross-module links
docDeclHtmlWithTypesAndClassesAndModule :: DocTEnv -> ModName -> Set Name -> Decl -> Doc
docDeclHtmlWithTypesAndClassesAndModule tenv currentModule classNames decl =
    -- Update all type rendering to use the module-aware version
    case decl of
        Def _ n q p k a b d x ddoc -> docDefHtmlWithModule tenv currentModule classNames n q p k a b d ddoc
        Actor _ n q (ActorParams a p k) us ini b deco ddoc -> docActorHtmlWithModule tenv currentModule classNames n q a p k b deco ddoc
        Class _ n q a b deco ddoc ->
            let wtcons = map (\tc -> ([], tc)) a  -- PCon is just a type alias for TCon
            in docClassHtmlWithModule tenv currentModule classNames n q wtcons b deco ddoc
        Protocol _ n q a b ddoc ->
            let wtcons = map (\pc -> ([], pc)) a
            in docProtocolHtmlWithModule tenv currentModule classNames n q wtcons b ddoc
        Typedef _ n q t ddoc -> docTypedefHtmlWithModule tenv currentModule classNames n q t ddoc
        Extension _ q c a b ddoc ->
            let wtcons = map (\pc -> ([], pc)) a
            in docExtensionHtmlWithModule tenv currentModule classNames q c wtcons b ddoc
  where
    docTypedefHtmlWithModule tenv curMod classNames n q t ddoc =
        let generics = extractGenerics q
            (targetType, mdocstring) = case Map.lookup n tenv of
                Just info@(NType _ t' _) -> (t', extractNameDocstring info)
                Just info -> (t, extractNameDocstring info)
                _ -> (t, ddoc)
            header = text "<h2 class=\"type-context\"><span class=\"keyword\">type</span> <code>" <> pretty n <> text "</code>" <>
                     docGenericsHtmlWithHighlight generics q <> text " = <span class=\"type\">" <>
                     text (renderTypeWithGenericsConstraintsAndClassesAndModule curMod generics [] classNames targetType) <>
                     text "</span></h2>"
            docstr = case mdocstring of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
        in header $+$ docstr
      where
        nl2br = intercalate "<br>" . lines

    docDefHtmlWithModule tenv curMod classNames n q p k a b d ddoc =
        let explicitGenerics = extractGenerics q
            funcScope = "def-" ++ nstr n
            -- Look up inferred type information
            (inferredType, qConstraints) = case Map.lookup n tenv of
                Just (NDef schema _ _) -> (Just schema, getQBindsFromSchema schema)
                Just (NSig schema _ _) -> (Just schema, getQBindsFromSchema schema)
                _ -> (Nothing, [])

            -- Create a mapping from ugly type vars to nice generic names
            uglyTypeVarsFromQBinds = collectUglyTypeVars qConstraints
            uglyTypeVarsFromType = case inferredType of
                Just (TSchema _ _ t) -> collectUglyTypeVarsFromType t
                _ -> []
            allUglyTypeVars = nub (uglyTypeVarsFromQBinds ++ uglyTypeVarsFromType)
            typeVarMapping = createTypeVarMapping allUglyTypeVars

            -- Process the type information with cleanup
            (paramsWithTypes, inferredRetType, constraints, allGenerics) = case inferredType of
                Just (TSchema _ qConstraints (TFun _ _ posRow kwdRow retType)) ->
                    let cleanPosRow = cleanupTypeVars typeVarMapping posRow
                        cleanKwdRow = cleanupTypeVars typeVarMapping kwdRow
                        cleanRetType = cleanupTypeVars typeVarMapping retType
                        cleanConstraints = shownQBinds (cleanupQBinds typeVarMapping qConstraints)
                                                       (typedPosPars cleanPosRow p) (typedKwdPars cleanKwdRow k) (Just cleanRetType)
                        inferredGenerics = extractGenerics cleanConstraints
                        mappedGenerics = if null q && not (null typeVarMapping)
                                         then Set.fromList (map snd typeVarMapping)
                                         else explicitGenerics
                        combinedGenerics = Set.union mappedGenerics inferredGenerics
                    in (enrichParamsWithTypesHtmlAndClassesModuleAndScope curMod combinedGenerics cleanConstraints classNames funcScope cleanPosRow cleanKwdRow p k, Just cleanRetType, cleanConstraints, combinedGenerics)
                _ -> (docParamsHtmlWithGenericsAndClassesModuleAndScope curMod explicitGenerics classNames funcScope p k, a, [], explicitGenerics)

            -- Use inferred return type if available, otherwise use annotation
            actualRetType = case inferredRetType of
                Just t -> docRetTypeHtmlWithGenericsConstraintsAndClassesModuleAndScope curMod allGenerics constraints classNames funcScope (Just t)
                Nothing -> docRetTypeHtmlWithGenericsConstraintsAndClassesModuleAndScope curMod allGenerics constraints classNames funcScope a

            -- Format constraints if present, or generics if no constraints
            (constraintsDoc, genericsDoc) = if null constraints
                then (empty, docGenericsHtmlWithHighlightAndScope allGenerics funcScope q)
                else (docConstraintsHtmlWithScope allGenerics funcScope constraints <> text " => ", empty)

            header = text "<h2 class=\"type-context\"><code>" <> pretty n <> text "</code>" <>
                     constraintsDoc <> genericsDoc <> paramsWithTypes <> actualRetType <> text "</h2>"
            docstr = case ddoc of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
        in header $+$ docstr

    docActorHtmlWithModule tenv curMod classNames n q a p k b deco ddoc =
        let explicitGenerics = extractGenerics q
            -- Look up inferred type information for actors
            (paramsWithTypes, allGenerics, constraints) = case Map.lookup n tenv of
                Just (NAct qConstraints (ActorParams _ posRow kwdRow) us _ _ _) ->
                    let inferredGenerics = extractGenerics qConstraints
                        combinedGenerics = Set.union explicitGenerics inferredGenerics
                    in (enrichParamsWithTypesHtmlAndClassesModule curMod combinedGenerics qConstraints classNames posRow kwdRow p k, combinedGenerics, qConstraints)
                _ -> (docParamsHtmlWithGenericsAndClassesModule curMod explicitGenerics classNames p k, explicitGenerics, [])

            -- Always use docConstraintsHtml for rich tooltips - it handles both constrained and unconstrained generics
            genericsDoc = if null q && null constraints
                         then empty  -- No generics at all
                         else if null constraints
                              then docConstraintsHtml allGenerics q
                              else docConstraintsHtml allGenerics constraints
            header = text "<h2 class=\"type-context\"><span class=\"keyword\">" <> text (declKeyword deco "actor") <> text "</span> <code>" <> pretty n <> text "</code>" <>
                     genericsDoc <> (if a == Abstract then empty else paramsWithTypes) <> text "</h2>"
            docstr = case ddoc of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
            -- Process actor body to extract public constants, internal attributes and methods
            body = docActorBodyHtmlWithGenericsTypesAndClassesModule (memberTEnv (Map.lookup n tenv)) curMod allGenerics classNames b
        in text "<div class=\"declaration-block\">" $+$
           header $+$ docstr $+$
           (if isEmpty body then empty else blank $+$ body) $+$
           text "</div>"

    docClassHtmlWithModule tenv curMod classNames n q a b deco ddoc =
        let generics = extractGenerics q
            -- Always use docConstraintsHtml for rich tooltips - it handles both constrained and unconstrained generics
            classScope = "class-" ++ nstr n
            genericsDoc = if null q
                         then empty  -- No generics at all
                         else docConstraintsHtmlWithScope generics classScope q
            header = text "<h2 id=\"class-" <> text (nstr n) <> text "\" class=\"type-context\"><span class=\"keyword\">" <> text (declKeyword deco "class") <> text "</span> <code>" <> pretty n <> text "</code>" <>
                     genericsDoc <> docAncestorsHtmlWithGenericsAndClassesModule curMod generics classNames a <> text "</h2>"
            docstr = case ddoc of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
            methods = docClassBodyHtmlWithGenericsTypesAndClassesModule (memberTEnv (Map.lookup n tenv)) curMod generics classNames b
        in text "<div class=\"declaration-block\">" $+$
           header $+$ docstr $+$
           (if isEmpty methods then empty else blank $+$ methods) $+$
           text "</div>"

    docProtocolHtmlWithModule tenv curMod classNames n q a b ddoc =
        let generics = extractGenerics q
            -- Always use docConstraintsHtml for rich tooltips - it handles both constrained and unconstrained generics
            protocolScope = "protocol-" ++ nstr n
            genericsDoc = if null q
                         then empty  -- No generics at all
                         else docConstraintsHtmlWithScope generics protocolScope q
            header = text "<h2 class=\"type-context\"><span class=\"keyword\">protocol</span> <code>" <> pretty n <> text "</code>" <>
                     genericsDoc <> docAncestorsHtmlWithGenericsAndClassesModule curMod generics classNames a <> text "</h2>"
            docstr = case ddoc of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
            methods = docProtocolBodyHtmlWithGenericsTypesAndClassesModule (memberTEnv (Map.lookup n tenv)) curMod generics classNames b
        in text "<div class=\"declaration-block\">" $+$
           header $+$ docstr $+$
           (if isEmpty methods then empty else blank $+$ methods) $+$
           text "</div>"

    docExtensionHtmlWithModule tenv curMod classNames q c a b ddoc =
        let generics = extractGenerics q
            -- Always use docConstraintsHtml for rich tooltips - it handles both constrained and unconstrained generics
            genericsDoc = if null q
                         then empty  -- No generics at all
                         else docConstraintsHtml generics q
            header = text "<h2 class=\"type-context\"><span class=\"keyword\">extension</span> <code>" <> pretty c <> text "</code>" <>
                     genericsDoc <> docAncestorsHtmlWithGenericsAndClassesModule curMod generics classNames a <> text "</h2>"
            docstr = case ddoc of
                Just ds -> text "<div class=\"docstring\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
                Nothing -> empty
            te = memberTEnv (Map.lookup (extensionName (map snd a) c) tenv)
            methods = docClassBodyHtmlWithGenericsTypesAndClassesModule te curMod generics classNames b
        in text "<div class=\"declaration-block\">" $+$
           header $+$ docstr $+$
           (if isEmpty methods then empty else blank $+$ methods) $+$
           text "</div>"

    nl2br = intercalate "<br>" . lines

-- | Parameters in HTML, with the types that the type checker gave them in the
-- rows, or else their annotations
enrichParamsWithTypesHtmlAndClassesModule :: ModName -> Set Name -> QBinds -> Set Name -> PosRow -> KwdRow -> PosPar -> KwdPar -> Doc
enrichParamsWithTypesHtmlAndClassesModule curMod generics constraints classNames posRow kwdRow p k =
    text "(" <> enrichPosParamsHtmlModule curMod generics constraints classNames (typedPosPars posRow p) <>
    docKwdParSepHtml p k <>
    enrichKwdParamsHtmlModule curMod generics constraints classNames (typedKwdPars kwdRow k) <> text ")"

-- | Parameters in HTML as above, with scope for generic type highlighting
enrichParamsWithTypesHtmlAndClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> PosRow -> KwdRow -> PosPar -> KwdPar -> Doc
enrichParamsWithTypesHtmlAndClassesModuleAndScope curMod generics constraints classNames scope posRow kwdRow p k =
    text "(" <> enrichPosParamsHtmlModuleAndScope curMod generics constraints classNames scope (typedPosPars posRow p) <>
    docKwdParSepHtml p k <>
    enrichKwdParamsHtmlModuleAndScope curMod generics constraints classNames scope (typedKwdPars kwdRow k) <> text ")"

enrichPosParamsHtmlModule :: ModName -> Set Name -> QBinds -> Set Name -> PosPar -> Doc
enrichPosParamsHtmlModule _ _ _ _ PosNIL = empty
enrichPosParamsHtmlModule curMod generics constraints classNames (PosPar n t e p) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModule curMod generics constraints classNames t <>
                formatDefaultHtml e
        nextParams = enrichPosParamsHtmlModule curMod generics constraints classNames p
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams
enrichPosParamsHtmlModule curMod generics constraints classNames (PosSTAR n t) =
    text "*<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModule curMod generics constraints classNames t

enrichKwdParamsHtmlModule :: ModName -> Set Name -> QBinds -> Set Name -> KwdPar -> Doc
enrichKwdParamsHtmlModule _ _ _ _ KwdNIL = empty
enrichKwdParamsHtmlModule curMod generics constraints classNames (KwdPar n t e k) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModule curMod generics constraints classNames t <>
                formatDefaultHtml e
        nextParams = enrichKwdParamsHtmlModule curMod generics constraints classNames k
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams
enrichKwdParamsHtmlModule curMod generics constraints classNames (KwdSTAR n t) =
    text "**<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModule curMod generics constraints classNames t

-- | Positional parameters in HTML with scope
enrichPosParamsHtmlModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> PosPar -> Doc
enrichPosParamsHtmlModuleAndScope _ _ _ _ _ PosNIL = empty
enrichPosParamsHtmlModuleAndScope curMod generics constraints classNames scope (PosSTAR n t) =
    text "*<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModuleAndScope curMod generics constraints classNames scope t
enrichPosParamsHtmlModuleAndScope curMod generics constraints classNames scope (PosPar n t e p) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModuleAndScope curMod generics constraints classNames scope t <>
                formatDefaultHtml e
        nextParams = enrichPosParamsHtmlModuleAndScope curMod generics constraints classNames scope p
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams

-- | Keyword parameters in HTML with scope
enrichKwdParamsHtmlModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> KwdPar -> Doc
enrichKwdParamsHtmlModuleAndScope _ _ _ _ _ KwdNIL = empty
enrichKwdParamsHtmlModuleAndScope curMod generics constraints classNames scope (KwdSTAR n t) =
    text "**<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModuleAndScope curMod generics constraints classNames scope t
enrichKwdParamsHtmlModuleAndScope curMod generics constraints classNames scope (KwdPar n t e k) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModuleAndScope curMod generics constraints classNames scope t <>
                formatDefaultHtml e
        nextParams = enrichKwdParamsHtmlModuleAndScope curMod generics constraints classNames scope k
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams

formatTypeHtmlModule :: ModName -> Set Name -> QBinds -> Set Name -> Maybe Type -> Doc
formatTypeHtmlModule _ _ _ _ Nothing = empty
formatTypeHtmlModule curMod generics constraints classNames (Just t) =
    text ": <span class=\"type\">" <> text (renderTypeWithGenericsConstraintsAndClassesAndModule curMod generics constraints classNames t) <> text "</span>"

formatTypeHtmlModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> Maybe Type -> Doc
formatTypeHtmlModuleAndScope _ _ _ _ _ Nothing = empty
formatTypeHtmlModuleAndScope curMod generics constraints classNames scope (Just t) =
    text ": <span class=\"type\">" <> text (renderTypeWithGenericsConstraintsClassesModuleAndScope curMod generics constraints classNames scope t) <> text "</span>"

docParamsHtmlWithGenericsAndClassesModule :: ModName -> Set Name -> Set Name -> PosPar -> KwdPar -> Doc
docParamsHtmlWithGenericsAndClassesModule _ _ _ PosNIL KwdNIL = text "()"
docParamsHtmlWithGenericsAndClassesModule curMod generics classNames p k =
    text "(" <> docPosParamsHtmlWithGenericsAndClassesModule curMod generics classNames p <>
    docKwdParSepHtml p k <>
    docKwdParamsHtmlWithGenericsAndClassesModule curMod generics classNames k <> text ")"

docPosParamsHtmlWithGenericsAndClassesModule :: ModName -> Set Name -> Set Name -> PosPar -> Doc
docPosParamsHtmlWithGenericsAndClassesModule _ _ _ PosNIL = empty
docPosParamsHtmlWithGenericsAndClassesModule curMod generics classNames (PosPar n t e p) =
    -- Skip witness parameters
    if isWitnessParam n
    then docPosParamsHtmlWithGenericsAndClassesModule curMod generics classNames p
    else
        let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                    formatTypeHtmlModule curMod generics [] classNames t <>
                    formatDefaultHtml e
            nextParams = docPosParamsHtmlWithGenericsAndClassesModule curMod generics classNames p
        in if isEmpty nextParams
           then param
           else param <> text ", " <> nextParams
docPosParamsHtmlWithGenericsAndClassesModule curMod generics classNames (PosSTAR n t) =
    text "*<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModule curMod generics [] classNames t

docKwdParamsHtmlWithGenericsAndClassesModule :: ModName -> Set Name -> Set Name -> KwdPar -> Doc
docKwdParamsHtmlWithGenericsAndClassesModule _ _ _ KwdNIL = empty
docKwdParamsHtmlWithGenericsAndClassesModule curMod generics classNames (KwdPar n t e k) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModule curMod generics [] classNames t <>
                formatDefaultHtml e
        nextParams = docKwdParamsHtmlWithGenericsAndClassesModule curMod generics classNames k
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams
docKwdParamsHtmlWithGenericsAndClassesModule curMod generics classNames (KwdSTAR n t) =
    text "**<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModule curMod generics [] classNames t

-- | Document parameters with scope for generic type highlighting
docParamsHtmlWithGenericsAndClassesModuleAndScope :: ModName -> Set Name -> Set Name -> String -> PosPar -> KwdPar -> Doc
docParamsHtmlWithGenericsAndClassesModuleAndScope _ _ _ _ PosNIL KwdNIL = text "()"
docParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope p k =
    text "(" <> docPosParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope p <>
    docKwdParSepHtml p k <>
    docKwdParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope k <> text ")"

docPosParamsHtmlWithGenericsAndClassesModuleAndScope :: ModName -> Set Name -> Set Name -> String -> PosPar -> Doc
docPosParamsHtmlWithGenericsAndClassesModuleAndScope _ _ _ _ PosNIL = empty
docPosParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope (PosPar n t e p) =
    -- Skip witness parameters
    if isWitnessParam n
    then docPosParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope p
    else
        let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                    formatTypeHtmlModuleAndScope curMod generics [] classNames scope t <>
                    formatDefaultHtml e
            nextParams = docPosParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope p
        in if isEmpty nextParams
           then param
           else param <> text ", " <> nextParams
docPosParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope (PosSTAR n t) =
    text "*<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModuleAndScope curMod generics [] classNames scope t

docKwdParamsHtmlWithGenericsAndClassesModuleAndScope :: ModName -> Set Name -> Set Name -> String -> KwdPar -> Doc
docKwdParamsHtmlWithGenericsAndClassesModuleAndScope _ _ _ _ KwdNIL = empty
docKwdParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope (KwdPar n t e k) =
    let param = text "<span class=\"param-name\">" <> pretty n <> text "</span>" <>
                formatTypeHtmlModuleAndScope curMod generics [] classNames scope t <>
                formatDefaultHtml e
        nextParams = docKwdParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope k
    in if isEmpty nextParams
       then param
       else param <> text ", " <> nextParams
docKwdParamsHtmlWithGenericsAndClassesModuleAndScope curMod generics classNames scope (KwdSTAR n t) =
    text "**<span class=\"param-name\">" <> pretty n <> text "</span>" <>
    formatTypeHtmlModuleAndScope curMod generics [] classNames scope t

docRetTypeHtmlWithGenericsConstraintsAndClassesModule :: ModName -> Set Name -> QBinds -> Set Name -> Maybe Type -> Doc
docRetTypeHtmlWithGenericsConstraintsAndClassesModule _ _ _ _ Nothing = empty
docRetTypeHtmlWithGenericsConstraintsAndClassesModule curMod generics constraints classNames (Just t) =
    text " → <span class=\"type\">" <> text (renderTypeWithGenericsConstraintsAndClassesAndModule curMod generics constraints classNames t) <> text "</span>"

-- | Document return type in HTML format with scope
docRetTypeHtmlWithGenericsConstraintsAndClassesModuleAndScope :: ModName -> Set Name -> QBinds -> Set Name -> String -> Maybe Type -> Doc
docRetTypeHtmlWithGenericsConstraintsAndClassesModuleAndScope _ _ _ _ _ Nothing = empty
docRetTypeHtmlWithGenericsConstraintsAndClassesModuleAndScope curMod generics constraints classNames scope (Just t) =
    text " → <span class=\"type\">" <> text (renderTypeWithGenericsConstraintsClassesModuleAndScope curMod generics constraints classNames scope t) <> text "</span>"

docAncestorsHtmlWithGenericsAndClassesModule :: ModName -> Set Name -> Set Name -> [WTCon] -> Doc
docAncestorsHtmlWithGenericsAndClassesModule _ _ _ [] = empty
docAncestorsHtmlWithGenericsAndClassesModule curMod generics classNames (a:_) =
    let (_, tc) = a
    in text "(<span class=\"type\">" <> text (renderTypeWithGenericsConstraintsAndClassesAndModule curMod generics [] classNames (TCon NoLoc tc)) <> text "</span>)"

-- | Extract class members (attributes and methods) from a class body
extractClassMembers :: Suite -> ([(Name, Maybe Type)], [(Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String)])
extractClassMembers stmts = foldr extractMember ([], []) stmts
  where
    extractMember (Assign _ [PVar _ n _] _) (attrs, methods) = ((n, Nothing) : attrs, methods)
    extractMember (VarAssign _ [PVar _ n ann] _) (attrs, methods) = ((n, ann) : attrs, methods)
    extractMember (Signature _ [n] (TSchema _ _ t) _) (attrs, methods) =
        case t of
            TFun {} -> (attrs, methods)  -- Function signatures are handled separately
            _ -> ((n, Just t) : attrs, methods)
    extractMember (Decl _ decls) (attrs, methods) =
        foldr extractDeclMember (attrs, methods) decls
    extractMember _ acc = acc

    extractDeclMember (Def _ n q p k ret body _ _ ddoc) (attrs, methods) =
        (attrs, (n, q, p, k, ret, ddoc) : methods)
    extractDeclMember _ acc = acc

-- | Extract actor members (public constants, internal attributes, and methods) from an actor body
extractActorMembers :: Suite -> ([(Name, Maybe Type)], [(Name, Maybe Type)], [(Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String)])
extractActorMembers stmts = foldr extractMember ([], [], []) stmts
  where
    extractMember (Assign _ [PVar _ n ann] _) (publics, internals, methods) = ((n, ann) : publics, internals, methods)
    extractMember (VarAssign _ [PVar _ n ann] _) (publics, internals, methods) = (publics, (n, ann) : internals, methods)
    extractMember (Signature _ [n] (TSchema _ _ t) _) (publics, internals, methods) =
        case t of
            TFun {} -> (publics, internals, methods)  -- Function signatures are handled separately
            _ -> ((n, Just t) : publics, internals, methods)  -- Type signatures for public constants
    extractMember (Decl _ decls) (publics, internals, methods) =
        foldr extractDeclMember (publics, internals, methods) decls
    extractMember _ acc = acc

    extractDeclMember (Def _ n q p k ret body _ _ ddoc) (publics, internals, methods) =
        (publics, internals, (n, q, p, k, ret, ddoc) : methods)
    extractDeclMember _ acc = acc

-- | Extract protocol methods from a protocol body
extractProtocolMethods :: Suite -> [(Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String)]
extractProtocolMethods stmts = foldr extractMethod [] stmts
  where
    extractMethod (Decl _ decls) methods = foldr extractDeclMethod methods decls
    extractMethod (Signature _ names (TSchema _ q t) _) methods =
        case t of
            TFun _ _ posRow kwdRow retType ->
                -- Convert signature to method format
                let (p, k) = rowsToParams posRow kwdRow
                in [(n, q, p, k, Just retType, Nothing) | n <- names] ++ methods
            _ -> [(n, q, PosNIL, KwdNIL, Just t, Nothing) | n <- names] ++ methods  -- Non-function signatures
    extractMethod _ methods = methods

    extractDeclMethod (Def _ n q p k ret body _ _ ddoc) methods =
        (n, q, p, k, ret, ddoc) : methods
    extractDeclMethod _ methods = methods

    -- Convert rows to parameters for protocol methods
    rowsToParams :: PosRow -> KwdRow -> (PosPar, KwdPar)
    rowsToParams posRow kwdRow = (PosNIL, KwdNIL)  -- Simplified for now

-- | The attributes and methods of a class or extension in HTML, with the types
-- they have among its names
docClassBodyHtmlWithGenericsTypesAndClassesModule :: TEnv -> ModName -> Set Name -> Set Name -> Suite -> Doc
docClassBodyHtmlWithGenericsTypesAndClassesModule te curMod generics classNames body =
    let (attrs, methods) = extractClassMembers body
        attrDocs = if null attrs then empty else
                   text "<h3>Attributes</h3>" $+$
                   text "<div class=\"attributes\">" $+$
                   vcat (map (docAttributeHtmlWithGenericsAndClassesModule curMod generics classNames . attrType te) attrs) $+$
                   text "</div>"
        methodDocs = if null methods then empty else
                     text "<h3>Methods</h3>" $+$
                     text "<div class=\"methods\">" $+$
                     vcat (map (docMethodHtmlWithGenericsTypesAndClassesModule te curMod generics classNames) methods) $+$
                     text "</div>"
    in attrDocs $+$ (if isEmpty attrDocs || isEmpty methodDocs then empty else blank) $+$ methodDocs

-- | The methods of a protocol in HTML, with the types they have among its names
docProtocolBodyHtmlWithGenericsTypesAndClassesModule :: TEnv -> ModName -> Set Name -> Set Name -> Suite -> Doc
docProtocolBodyHtmlWithGenericsTypesAndClassesModule te curMod generics classNames body =
    let methods = extractProtocolMethods body
        methodDocs = if null methods then empty else
                     text "<h3>Required Methods</h3>" $+$
                     text "<div class=\"methods\">" $+$
                     vcat (map (docMethodHtmlWithGenericsTypesAndClassesModule te curMod generics classNames) methods) $+$
                     text "</div>"
    in methodDocs

docAttributeHtmlWithGenericsAndClassesModule :: ModName -> Set Name -> Set Name -> (Name, Maybe Type) -> Doc
docAttributeHtmlWithGenericsAndClassesModule curMod generics classNames (n, t) =
    text "<div class=\"attribute-item\"><code>" <> pretty n <> text "</code>" <>
    formatTypeHtmlModule curMod generics [] classNames t <> text "</div>"

-- | The constants, attributes and methods of an actor in HTML, with the types
-- they have among its names
docActorBodyHtmlWithGenericsTypesAndClassesModule :: TEnv -> ModName -> Set Name -> Set Name -> Suite -> Doc
docActorBodyHtmlWithGenericsTypesAndClassesModule te curMod generics classNames body =
    let (publics, internals, methods) = extractActorMembers body
        attrDoc = docAttributeHtmlWithGenericsAndClassesModule curMod generics classNames . attrType te
        publicDocs = if null publics then empty else
                     text "<h3>Public Constants</h3>" $+$
                     text "<div class=\"attributes\">" $+$
                     vcat (map attrDoc publics) $+$
                     text "</div>"
        internalDocs = if null internals then empty else
                       text "<h3>Internal Attributes</h3>" $+$
                       text "<div class=\"attributes\">" $+$
                       vcat (map attrDoc internals) $+$
                       text "</div>"
        methodDocs = if null methods then empty else
                     text "<h3>Methods</h3>" $+$
                     text "<div class=\"methods\">" $+$
                     vcat (map (docMethodHtmlWithGenericsTypesAndClassesModule te curMod generics classNames) methods) $+$
                     text "</div>"
    in publicDocs $+$ internalDocs $+$ methodDocs

-- | A method in HTML, with the type it has among the names of its class, actor,
-- protocol or extension
docMethodHtmlWithGenericsTypesAndClassesModule :: TEnv -> ModName -> Set Name -> Set Name -> (Name, QBinds, PosPar, KwdPar, Maybe Type, Maybe String) -> Doc
docMethodHtmlWithGenericsTypesAndClassesModule te curMod generics classNames (n, q, p, k, ret, docstr) =
    let nl2br = intercalate "<br>" . lines
        inferredParams = case lookup n te of
            Just (NDef (TSchema _ _ (TFun _ _ posRow kwdRow retType)) _ _) ->
                (enrichParamsWithTypesHtmlAndClassesModule curMod generics [] classNames posRow kwdRow p k, Just retType)
            Just (NSig (TSchema _ _ (TFun _ _ posRow kwdRow retType)) _ _) ->
                (enrichParamsWithTypesHtmlAndClassesModule curMod generics [] classNames posRow kwdRow p k, Just retType)
            _ -> (docParamsHtmlWithGenericsAndClassesModule curMod generics classNames p k, ret)
        (params, inferredRetType) = inferredParams
        -- As in the terminal and Markdown output, a method that returns None
        -- shows no return type
        retType = case inferredRetType of
            Just (TNone _) -> Nothing
            _ -> inferredRetType
        -- Extract method-specific generics
        methodGenerics = extractGenerics q
        allGenerics = Set.union generics methodGenerics
        genericsDoc = if null q
                     then empty
                     else docConstraintsHtml methodGenerics q
        methodSig = text "<div class=\"method-item\">" $+$
                    text "<div class=\"method-signature\"><code>" <> pretty n <> text "</code>" <>
                    genericsDoc <> params <> docRetTypeHtmlWithGenericsConstraintsAndClassesModule curMod allGenerics [] classNames retType <> text "</div>"
        methodDoc = case docstr of
            Just ds -> text "<div class=\"method-doc\">" <> text (nl2br $ htmlEscape ds) <> text "</div>"
            Nothing -> empty
    in methodSig $+$ methodDoc $+$ text "</div>"

-- | Render generics with highlighting for HTML
docGenericsHtmlWithHighlight :: Set Name -> QBinds -> Doc
docGenericsHtmlWithHighlight generics q = docGenericsHtmlWithHighlightAndScope generics "" q

-- | Render generics with highlighting and scope for HTML
docGenericsHtmlWithHighlightAndScope :: Set Name -> String -> QBinds -> Doc
docGenericsHtmlWithHighlightAndScope _ _ [] = empty
docGenericsHtmlWithHighlightAndScope generics scope q =
    let renderGeneric (QBind tv _) =
            let name = tvname tv
                nameStr = render (pretty name)
            in if Set.member name generics
               then text $ "<span class=\"generic-type\" data-generic=\"" ++ nameStr ++
                          "\" data-scope=\"" ++ scope ++
                          "\" data-tooltip=\"Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                          nameStr ++ "s must be the same type.\">" ++ nameStr ++ "</span>"
               else text nameStr
        genericsDoc = punctuate (text ", ") (map renderGeneric q)
    in text "[" <> hcat genericsDoc <> text "]"

-- | Document type constraints in HTML format
docConstraintsHtml :: Set Name -> QBinds -> Doc
docConstraintsHtml generics constraints = docConstraintsHtmlWithScope generics "" constraints

-- | Document type constraints in HTML format with scope
docConstraintsHtmlWithScope :: Set Name -> String -> QBinds -> Doc
docConstraintsHtmlWithScope _ _ [] = empty
docConstraintsHtmlWithScope generics scope constraints =
    let renderConstraint (QBind tv preds) =
            let name = tvname tv
                nameStr = render (pretty name)
                tooltip = if null preds
                    then "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                         nameStr ++ "s must be the same type."
                    else "Generic type " ++ nameStr ++ "\n\nThis is a placeholder for any type.\nAll " ++
                         nameStr ++ "s must be the same type.\n\n" ++ nameStr ++ " must support:\n" ++
                         concatMap (\p -> "  • " ++ formatConstraintName p ++ " protocol (" ++ protocolExample p ++ ")\n") preds
                nameDoc = if Set.member name generics
                    then text $ "<span class=\"generic-type\" data-generic=\"" ++ nameStr ++
                               "\" data-scope=\"" ++ scope ++
                               "\" data-tooltip=\"" ++ tooltip ++ "\">" ++ nameStr ++ "</span>"
                    else text nameStr
                formatConstraintName (TC qn _) = render . pretty . simplifyQName $ qn
                -- Format predicates/constraints
                predsDoc = if null preds
                    then empty
                    else text "(" <> hcat (punctuate (text ", ") (map formatConstraint preds)) <> text ")"
                formatConstraint (TC qn _) = text . render . pretty . simplifyQName $ qn
            in nameDoc <> predsDoc
        constraintsDoc = punctuate (text ", ") (map renderConstraint constraints)
    in text "[" <> hcat constraintsDoc <> text "]"

docKwdParSepHtml :: PosPar -> KwdPar -> Doc
docKwdParSepHtml PosNIL KwdNIL = empty
docKwdParSepHtml PosNIL _ = empty
docKwdParSepHtml _ KwdNIL = empty
docKwdParSepHtml _ _ = text ", "

formatDefaultHtml :: Maybe Expr -> Doc
formatDefaultHtml Nothing = empty
formatDefaultHtml (Just e) = text " = <span class=\"default-value\">" <> pretty e <> text "</span>"

-- | Generate HTML documentation index for a list of modules.
-- The Bool marks whether a module page was generated.
generateDocIndex :: FilePath -> [(ModName, Maybe String, Bool)] -> IO ()
generateDocIndex docDir tasks = do
    let indexFile = docDir </> "index.html"
        sortedTasks = sortBy (comparing (\(mn,_,_) -> modNameToString mn)) tasks
        moduleEntries = concatMap generateModuleEntry sortedTasks
        indexHtml = unlines $
            [ "<!DOCTYPE html>"
            , "<html lang=\"en\">"
            , "<head>"
            , "  <meta charset=\"UTF-8\">"
            , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">"
            , "  <title>Acton Documentation Index</title>"
            , "  <style>"
            , htmlStyles
            , "  </style>"
            , "</head>"
            , "<body>"
            , "  <div class=\"container\">"
            , "    <h1>Acton Project Documentation</h1>"
            , "    <p>Documentation for all modules in this project.</p>"
            , "    <ul class=\"module-list\">"
            ] ++ moduleEntries ++
            [ "    </ul>"
            , "  </div>"
            , "</body>"
            , "</html>"
            ]
    writeFileUtf8Atomic indexFile indexHtml
  where
    generateModuleEntry :: (ModName, Maybe String, Bool) -> [String]
    generateModuleEntry (mn, mDoc, hasPage) =
        let modPaths = modPath mn  -- Use different name to avoid shadowing
            modName = modNameToString mn
            htmlFile = if null modPaths
                       then "unnamed.html"
                       else joinPath (init modPaths) </> last modPaths <.> "html"
            docString = maybe "" (takeWhile (/= '\n')) mDoc
            docLines =
              [ "          <span class=\"module-path\">" ++ modName ++ "</span>"
              , "          <div class=\"module-doc\">" ++ htmlEscape docString ++ "</div>"
              ]
        in if hasPage
             then [ "      <li class=\"module-item\">"
                  , "        <a href=\"" ++ htmlFile ++ "\" class=\"module-link\">"
                  ] ++ docLines ++
                  [ "        </a>"
                  , "      </li>"
                  ]
             else [ "      <li class=\"module-item\">"
                  , "        <div class=\"module-link\">"
                  ] ++ docLines ++
                  [ "          <div class=\"module-doc\">Documentation skipped for large module.</div>"
                  , "        </div>"
                  , "      </li>"
                  ]
