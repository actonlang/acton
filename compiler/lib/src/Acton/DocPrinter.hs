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

module Acton.DocPrinter
    ( printAsciiDoc
    , printTerminalDoc
    , TerminalStyle(..)
    , terminalStyle
    , printMdDoc
    , printHtmlDoc
    , printProjectHtmlDoc
    , generateDocIndex
    ) where

import Acton.Builtin (mBuiltin)
import Acton.NameInfo
import Acton.Names (dname', isInternal)
import Acton.Printer ()
import Acton.Syntax
import Utils
import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isDigit, toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.FilePath ((</>))

-- All three formats walk the same declarations, signatures and types. Only
-- the presentation of tokens, headings and member lists differs.
data Format = Terminal TerminalStyle | Markdown | Html

printAsciiDoc :: Bool -> NModule -> Module -> String
printAsciiDoc color = printTerminalDoc (if color then Ansi else Plain)

printTerminalDoc :: TerminalStyle -> NModule -> Module -> String
printTerminalDoc = renderModule . Terminal

printMdDoc :: NModule -> Module -> String
printMdDoc = renderModule Markdown

printHtmlDoc :: NModule -> Module -> String
printHtmlDoc = renderModule Html

-- A project's HTML pages can only link to modules in the same doc tree.
printProjectHtmlDoc :: Set.Set ModName -> NModule -> Module -> String
printProjectHtmlDoc targets = renderModuleWithLinks (`Set.member` targets) Html

-- Keep the terminal's own palette unless it advertises both true colour
-- and a known background. COLORFGBG's last field is the background index.
data TerminalStyle = Plain | Ansi | Light | Dark deriving (Eq, Show)

terminalStyle :: Maybe String -> Maybe String -> TerminalStyle
terminalStyle (Just capability) (Just colors)
  | map toLower capability `elem` ["truecolor", "24bit"] =
      case reverse (takeWhile (/= ';') (reverse colors)) of
        "0"  -> Dark
        "8"  -> Dark
        "7"  -> Light
        "15" -> Light
        _    -> Ansi
terminalStyle _ _ = Ansi

data Role = Keyword | TypeName | Generic

-- The same colours are used by the page stylesheet and true-colour terminals.
rgb :: TerminalStyle -> Role -> [Int]
rgb Dark Keyword  = [255, 142, 145]
rgb Dark TypeName = [201, 173, 255]
rgb Dark Generic  = [255, 191, 105]
rgb _ Keyword     = [174, 35, 54]
rgb _ TypeName    = [99, 60, 164]
rgb _ Generic     = [140, 74, 0]

sgr :: String -> String -> String
sgr code s = "\ESC[" ++ code ++ "m" ++ s ++ "\ESC[0m"

colorize :: TerminalStyle -> Role -> String -> String
colorize Plain _        = id
colorize Ansi Keyword  = sgr "31"
colorize Ansi TypeName = sgr "35"
colorize Ansi Generic  = sgr "1;33"
colorize theme role    = sgr (intercalate ";" ("38":"2":map show (rgb theme role)))

bold :: TerminalStyle -> String -> String
bold Plain = id
bold _ = sgr "1"

htmlEscape :: String -> String
htmlEscape = concatMap escape
  where escape '<' = "&lt;"
        escape '>' = "&gt;"
        escape '&' = "&amp;"
        escape '"' = "&quot;"
        escape '\'' = "&#39;"
        escape c = [c]

literal :: Format -> String -> String
literal Html = htmlEscape
literal Markdown = markdownEscape
literal (Terminal _) = id

-- Escape source tokens before adding markup. Otherwise [T](object) is a
-- link and *args can start emphasis. Intraword underscores are already
-- literal in Markdown, so keep names such as new_value readable in source.
markdownEscape :: String -> String
markdownEscape [] = ""
markdownEscape (x:'_':y:rest) | isAlphaNum x && isAlphaNum y = x : '_' : markdownEscape (y:rest)
markdownEscape (c:rest)
  | c `elem` "\\`*_[]<>&~" = '\\' : c : markdownEscape rest
  | otherwise = c : markdownEscape rest

markdownType :: String -> String
markdownType s = "*" ++ markdownEscape s ++ "*"

codeSpan :: String -> String
codeSpan s = fence ++ pad ++ s ++ pad ++ fence
  where fence = replicate (1 + maximum (0 : [length t | t@('`':_) <- group s])) '`'
        pad = if "`" `isPrefixOf` s || "`" `isSuffixOf` s then " " else ""

identifier :: Format -> Name -> String
identifier Html n = "<code>" ++ htmlEscape (prstr n) ++ "</code>"
identifier (Terminal style) n = bold style (prstr n)
identifier Markdown n = codeSpan (prstr n)

keyword :: Format -> String -> String
keyword Html s = "<span class=\"keyword\">" ++ s ++ "</span>"
keyword (Terminal style) s = colorize style Keyword s
keyword Markdown s = s

indent :: Int -> String -> String
indent n = intercalate "\n" . map prefix . lines
  where prefix "" = ""
        prefix line = replicate n ' ' ++ line

blocks :: [String] -> String
blocks = intercalate "\n\n" . filter (not . null)

commaList :: [String] -> String
commaList = intercalate ", "

enclose :: Format -> Char -> Char -> [String] -> String
enclose _ _ _ [] = ""
enclose fmt l r xs = literal fmt [l] ++ commaList xs ++ literal fmt [r]

-- The names in scope include outer generics when we enter a method. Each
-- occurrence carries the scope of its binder, including in constraints.
data Binding = Binding { owner :: String, displayVar :: TVar, constraints :: [TCon] }
data Context = Context
    { format :: Format
    , current :: ModName
    , linkModule :: ModName -> Bool
    , localTypes :: Set.Set Name
    , aliases :: Map.Map ModName ModName
    , imported :: Map.Map Name (ModName, Name)
    , generics :: Map.Map TVar Binding
    }

bind :: Context -> String -> QBinds -> Context
bind ctx scope qs = ctx { generics = Map.union locals (generics ctx) }
  where
    locals = Map.fromList [(v, Binding scope (fromMaybe v (lookup v renames)) ps) | QBind v ps <- qs]
    -- Generated variables must not capture a written A (or an outer A).
    generated = filter (isInternal . tvname) (qbound qs)
    avoid = qbound qs ++ map displayVar (Map.elems (generics ctx))
    renames = [(v, w) | (v, TVar _ w) <- tvarSupplyMap generated avoid]

renderVariable :: Context -> TVar -> String
renderVariable ctx v = case (format ctx, binding) of
    (Markdown, _) -> markdownType label
    (_, Nothing) -> literal (format ctx) label
    (Terminal style, _) -> colorize style Generic label
    (Html, Just b) -> "<span class=\"generic-type\" tabindex=\"0\" data-generic=\"" ++ htmlEscape label
                   ++ "\" data-scope=\"" ++ htmlEscape (owner b)
                   ++ "\" data-tooltip=\"" ++ htmlEscape (genericTooltip ctx label (constraints b))
                   ++ "\">" ++ htmlEscape label ++ "</span>"
  where
    binding = Map.lookup v (generics ctx)
    label = prstr (maybe v displayVar binding)

genericTooltip :: Context -> String -> [TCon] -> String
genericTooltip ctx label ps = intercalate "\n" $
    ["Generic type " ++ label, "Each highlighted " ++ label ++ " stands for the same type."] ++
    [ "Requires " ++ commaList (map describe ps) | not (null ps) ]
  where
    describe tc = renderCon ctx { format = Terminal Plain } tc ++
                  maybe "" (\op -> " (" ++ op ++ ")") (lookup (nstr (noq (tcname tc))) examples)
    examples = [("Plus", "+"), ("Minus", "-"), ("Times", "*"), ("Divide", "/"),
                ("Eq", "=="), ("Ord", "< >"), ("Hash", "hash function")]

renderBinds :: Context -> QBinds -> String
renderBinds ctx qs = enclose fmt '[' ']'
    [renderVariable ctx v ++ enclose fmt '(' ')' (map (renderCon ctx) ps) | QBind v ps <- qs]
  where fmt = format ctx

-- Keep the historical #class- fragment for links into existing docs. A type
-- reference can name an actor, protocol or alias as well as a class.
typeId :: Name -> String
typeId n = "class-" ++ nstr n

moduleFile :: ModName -> String
moduleFile mn = intercalate "/" (modPath mn) ++ ".html"

typeLink :: Context -> QName -> Maybe String
typeLink ctx qn = case qn of
    NoQ n | Set.member n (localTypes ctx) -> Just ('#' : typeId n)
          | otherwise -> uncurry link =<< Map.lookup n (imported ctx)
    QName m n -> link (Map.findWithDefault m m (aliases ctx)) n
    GName m n | m == mBuiltin -> Nothing
              | otherwise -> link m n
  where
    link m n | m == current ctx = Just ('#' : typeId n)
             | linkModule ctx m = Just (prefix ++ moduleFile m ++ "#" ++ typeId n)
             | otherwise = Nothing
    prefix = concat (replicate (length (modPath (current ctx)) - 1) "../")

typeLabel :: Context -> QName -> String
typeLabel ctx (GName m n) | m == current ctx || m == mBuiltin = prstr n
typeLabel _ qn = prstr qn

renderName :: Context -> QName -> String
renderName ctx qn = case format ctx of
    Terminal style -> colorize style TypeName label
    Markdown -> markdownType label
    Html -> case typeLink ctx qn of
        Just ref -> "<a class=\"type-link\" href=\"" ++ htmlEscape ref ++ "\">" ++ htmlEscape label ++ "</a>"
        Nothing -> "<span class=\"type\">" ++ htmlEscape label ++ "</span>"
  where label = typeLabel ctx qn

renderCon :: Context -> TCon -> String
renderCon ctx (TC n args) = renderName ctx n ++ renderTypeArgs ctx args

renderTypeArgs :: Context -> [Type] -> String
renderTypeArgs ctx = enclose (format ctx) '[' ']' . map (renderType ctx)

arrow :: Format -> String
arrow (Terminal _) = " -> "
arrow _ = " → "

renderType :: Context -> Type -> String
renderType ctx t = case t of
    TVar _ v -> renderVariable ctx v
    TCon _ c -> renderCon ctx c
    TFun _ _ p k r -> args p k ++ arrow fmt ++ ty r
    TTuple _ (TRow _ _ _ u Nothing TNil{}) TNil{} -> "(" ++ ty u ++ ",)"
    TTuple _ p k -> args p k
    TOpt _ u -> '?' : ty u
    TUnboxed _ u -> "UNBOXED " ++ ty u
    TRow{} -> commaList (row (rkind t == KRow) t)
    TStar{} -> commaList (row (rkind t == KRow) t)
    TNil{} -> ""
    _ -> literal fmt (prstr t)
  where
    fmt = format ctx
    ty = renderType ctx
    args p k = "(" ++ commaList (row False p ++ row True k) ++ ")"
    row _ TNil{} = []
    row kw (TStar _ _ _) = [literal fmt (if kw then "**kwargs" else "*args")]
    row kw (TRow _ _ n u d rest) =
        let prefix = if kw || isJust d then literal fmt (prstr n) ++ ": " else ""
        in (prefix ++ ty u ++ renderDefault fmt (defaultExpr <$> d)) : row kw rest
    row _ u = [ty u]

renderDefault :: Format -> Maybe Expr -> String
renderDefault fmt = maybe "" (\e -> " = " ++ literal fmt (prstr e))

-- Prefer the source spelling, especially for protocol annotations: the
-- checker can turn Iterable[A] into a fresh B constrained by Iterable[A].
-- Use the checked interface to fill in missing types.
annotation :: Maybe Type -> Maybe Type -> Maybe Type
annotation (Just TWild{}) inferred = inferred <|> Just tWild
annotation written inferred = written <|> inferred

data Parameter = Parameter String Name (Maybe Type) (Maybe Expr)

parameters :: PosPar -> KwdPar -> PosRow -> KwdRow -> [Parameter]
parameters p k pr kr = map fill params
  where
    params = positional p ++ keywords k
    positional (PosPar n t d rest) = Parameter "" n t d : positional rest
    positional (PosSTAR n t) = [Parameter "*" n t Nothing]
    positional PosNIL = []
    keywords (KwdPar n t d rest) = Parameter "" n t d : keywords rest
    keywords (KwdSTAR n t) = [Parameter "**" n t Nothing]
    keywords KwdNIL = []

    -- A protocol's positional signature can describe a method with named
    -- parameters. Match checked keyword entries first. Pair the remaining
    -- parameters from the end because the method type omits self.
    entries (TRow _ _ n t _ rest) = (n, t) : entries rest
    entries _ = []
    named = entries kr
    unnamed = [n | Parameter "" n _ _ <- params, isNothing (lookup n named)]
    types = named ++ zip (reverse unnamed) (reverse (map snd (entries pr)))
    fill (Parameter "" n t d) = Parameter "" n (annotation t (lookup n types)) d
    fill star = star

renderParams :: Context -> [Parameter] -> String
renderParams ctx ps = "(" ++ commaList (map param ps) ++ ")"
  where
    fmt = format ctx
    param (Parameter prefix n t d) = literal fmt prefix ++ label n ++ renderAnnotation ctx t ++ renderDefault fmt d
    label n = case fmt of
        Html -> "<span class=\"param-name\">" ++ htmlEscape (prstr n) ++ "</span>"
        _ -> literal fmt (prstr n)

renderAnnotation :: Context -> Maybe Type -> String
renderAnnotation ctx = maybe "" (\t -> ": " ++ renderType ctx t)

-- Keep all written binders and just those inferred binders that appear
-- in a visible type or one of its constraints. Effects and the row hidden
-- by *args or **kwargs do not introduce stray generics.
shownQBinds :: Context -> QBinds -> QBinds -> [Parameter] -> Maybe Type -> QBinds
shownQBinds ctx written inferred params result =
    written ++ [b | b@(QBind v _) <- inferred, v `elem` used, local v] ++
    [QBind v [] | v <- used, local v, v `notElem` qbound inferred]
  where
    -- acton build simplifies the interface for display. It drops the
    -- binders of unconstrained generics but keeps their uses in the types.
    local v = v /= tvSelf && v `notElem` qbound written && Map.notMember v (generics ctx)
    types = [t | Parameter _ _ (Just t) _ <- params] ++ maybeToList result
    used = grow (nub (qbound written ++ concatMap shown types))
    grow vs = case nub [w | QBind v ps <- written ++ inferred, v `elem` vs,
                            TC _ ts <- ps, w <- concatMap shown ts, w `notElem` vs] of
        [] -> vs
        more -> grow (vs ++ more)
    shown (TVar _ v) = [v]
    shown (TCon _ (TC _ ts)) = concatMap shown ts
    shown (TFun _ _ p k r) = shown p ++ shown k ++ shown r
    shown (TTuple _ p k) = shown p ++ shown k
    shown (TRow _ _ _ t _ r) = shown t ++ shown r
    shown (TOpt _ t) = shown t
    shown (TUnboxed _ t) = shown t
    shown _ = []

type DocTEnv = Map.Map Name NameInfo

-- Preserve left-to-right lookup when a signature and definition share a name.
docTEnv :: TEnv -> DocTEnv
docTEnv = foldr (uncurry Map.insert) Map.empty

memberEnv :: Maybe NameInfo -> DocTEnv
memberEnv (Just (NClass _ _ te _ _)) = docTEnv te
memberEnv (Just (NAct _ _ _ te _ _)) = docTEnv te
memberEnv (Just (NProto _ _ te _)) = docTEnv te
memberEnv (Just (NExt _ _ _ te _ _)) = docTEnv te
memberEnv _ = Map.empty

function :: Context -> DocTEnv -> String -> Decl -> String
function outer env scope decl = identifier fmt (dname decl) ++ renderBinds ctx qs ++ renderParams ctx params ++ result
  where
    fmt = format outer
    (inferred, pr, kr, ret) = case Map.lookup (dname decl) env of
        Just (NDef sc _ _) -> signature sc
        Just (NSig sc _ _) -> signature sc
        _ -> fallback
    signature (TSchema _ q (TFun _ _ p k r)) = (q, p, k, Just r)
    signature _ = fallback
    fallback = ([], posNil, kwdNil, Nothing)
    params = parameters (pos decl) (kwd decl) pr kr
    rt = annotation (ann decl) ret
    qs = shownQBinds outer (qbinds decl) inferred params rt
    ctx = bind outer scope qs
    result = case rt of
        Nothing -> ""
        Just TNone{} -> ""
        Just t -> arrow fmt ++ renderType ctx t

-- A section is a list of signatures and optional descriptions. Only
-- members present in the source are listed, never inherited or synthetic
-- entries in the checked interface.
type Member = (String, Maybe String)
type Section = (String, [Member])

members :: Context -> DocTEnv -> String -> Bool -> Suite -> [Section]
members ctx env scope actor body = attrs ++ [("Methods", concatMap methods body)]
  where
    fmt = format ctx
    attrs | actor = [("Public Constants", public), ("Internal Attributes", internal)]
          | otherwise = [("Attributes", public ++ internal)]
    public = concatMap fields body
    internal = [field n t | VarAssign _ [PVar _ n t] _ <- body]
    fields (Assign _ [PVar _ n t] _) = [field n t]
    fields (Signature _ ns (TSchema _ _ t) _) | not (isFunction t) = [field n (Just t) | n <- ns]
    fields _ = []
    isFunction TFun{} = True
    isFunction _ = False
    field n t = (fieldName n ++ renderAnnotation ctx (annotation t (fieldType n)), Nothing)
    fieldName n = case fmt of
        Markdown -> "**" ++ identifier fmt n ++ "**"
        _ -> identifier fmt n
    fieldType n = case Map.lookup n env of
        Just (NVar t) -> Just t
        Just (NSVar t) -> Just t
        Just (NSig sc _ _) -> Just (sctype sc)
        _ -> Nothing
    -- Protocol signatures without a body show the whole function type,
    -- including () for a zero-argument method. A default implementation
    -- adds parameter names and a docstring and needs only one listing.
    defined = Set.fromList [dname d | Decl _ ds <- body, d@Def{} <- ds]
    methodScope n = scope ++ "." ++ nstr n
    methods (Decl _ ds) = [(function ctx env (methodScope (dname d)) d, ddoc d) | d@Def{} <- ds]
    methods (Signature _ ns (TSchema _ q t@TFun{}) _) =
        [(identifier fmt n ++ renderBinds inner q ++ ": " ++ renderType inner t, Nothing)
         | n <- ns, Set.notMember n defined, let inner = bind ctx (methodScope n) q]
    methods _ = []

declarations :: Suite -> [Decl]
declarations = concatMap extract
  where extract (Decl _ ds) = ds
        extract (With _ _ ss) = declarations ss
        extract _ = []

renderDecl :: Context -> DocTEnv -> Decl -> String
renderDecl outer tenv d = declaration fmt scope header (ddoc d) sections
  where
    fmt = format outer
    n = dname' d
    info = Map.lookup n tenv
    scope = case d of
        Def{} -> "def-" ++ nstr n
        Extension{} -> "extension-" ++ nstr n
        _ -> typeId n
    (q, args) = case d of
        Actor{actorParams=ActorParams kind p k} ->
            let (iq, pr, kr) = case info of
                    Just (NAct qs (ActorParams _ r s) _ _ _ _) -> (qs, r, s)
                    _ -> ([], posNil, kwdNil)
                params = parameters p k pr kr
            in (shownQBinds outer (qbinds d) iq params Nothing,
                if kind == Abstract then "" else renderParams ctx params)
        _ -> (qbinds d, "")
    ctx = bind outer scope q
    named kind = keyword fmt kind ++ " " ++ identifier fmt n ++ renderBinds ctx q
    decorated Final kind = case fmt of
        Html -> "<span class=\"decorator\">@final</span>\n" ++ named kind
        _ -> named ("@final " ++ kind)
    decorated _ kind = named kind
    ancestors = enclose fmt '(' ')' . map (renderCon ctx)
    header = case d of
        Def{} -> function outer tenv scope d
        Class{deco=dec, bounds=cs} -> decorated dec "class" ++ ancestors cs
        Protocol{bounds=cs} -> named "protocol" ++ ancestors cs
        Typedef{texp=t} -> named "type" ++ " = " ++ renderType ctx t
        Actor{deco=dec, bounds=cs} -> decorated dec "actor" ++ args ++
            if null cs then "" else literal fmt " < " ++ commaList (map (renderCon ctx) cs)
        Extension{tycon=c, bounds=cs} ->
            let name = case fmt of
                    Markdown -> codeSpan (typeLabel ctx (tcname c))
                    _ -> renderName ctx (tcname c)
                target | tcargs c == map tVar (qbound q) = name ++ renderBinds ctx q
                       | null q = name ++ renderTypeArgs ctx (tcargs c)
                       | otherwise = renderBinds ctx q ++ literal fmt " => " ++ renderCon ctx c
            in keyword fmt "extension" ++ " " ++ target ++ ancestors cs
    sections = case d of
        Def{} -> []
        Typedef{} -> []
        Actor{} -> sectionList True
        _ -> sectionList False
    sectionList isActor = members ctx (memberEnv info) scope isActor (dbody d)

-- Layout -----------------------------------------------------------------

declaration :: Format -> String -> String -> Maybe String -> [Section] -> String
declaration fmt scope header doc sections = blocks (intro : map section nonempty)
  where
    nonempty = filter (not . null . snd) sections
    intro = case fmt of
        Terminal _ -> header ++ maybe "" (("\n" ++) . indent 2) doc
        Markdown -> blocks ["## " ++ header, maybe "" markdownDoc doc]
        Html -> "<h2 id=\"" ++ htmlEscape scope ++ "\" class=\"type-context\">" ++ header ++ "</h2>"
             ++ maybe "" (htmlDoc "docstring") doc
    section (title, items) = case fmt of
        Terminal style -> indent 2 (bold style (title ++ ":") ++ "\n" ++ indent 2 (intercalate "\n" (map item items)))
          where item (sig, ds) = sig ++ maybe "" (("\n" ++) . indent 2) ds
        Markdown
          | title == "Methods" -> blocks [blocks ["### " ++ sig, maybe "" markdownDoc ds] | (sig, ds) <- items]
          | otherwise -> blocks ["**" ++ label ++ "**", intercalate "\n" ["- " ++ sig | (sig, _) <- items]]
          where label = take 1 title ++ map toLower (drop 1 title)
        Html -> "<h3>" ++ title ++ "</h3>\n<div class=\"" ++ groupClass ++ "\">\n"
             ++ intercalate "\n" (map item items) ++ "\n</div>"
          where
            groupClass = if title == "Methods" then "methods" else "attributes"
            item (sig, ds)
              | title == "Methods" = "<div class=\"method-item\">\n<div class=\"method-signature\">" ++ sig ++ "</div>"
                                   ++ maybe "" (htmlDoc "method-doc") ds ++ "\n</div>"
              | otherwise = "<div class=\"attribute-item\">" ++ sig ++ "</div>"

renderModule :: Format -> NModule -> Module -> String
renderModule = renderModuleWithLinks (const True)

renderModuleWithLinks :: (ModName -> Bool) -> Format -> NModule -> Module -> String
renderModuleWithLinks link fmt (NModule _ te moduleDoc) (Module mn imports _ stmts) = case fmt of
    Terminal style -> blocks (titled (bold style label) " - " : body : entries) ++ "\n"
    Markdown -> blocks (titled ("# " ++ codeSpan label) ": " : markdownDoc body : entries) ++ "\n"
    Html -> htmlPage label $ unlines $
        [ "<h1>" ++ htmlEscape (titled label " - ") ++ "</h1>"
        , htmlDoc "module-doc" body
        ] ++ ["<section class=\"declaration-block\">\n" ++ e ++ "\n</section>" | e <- entries]
  where
    label = prstr mn
    (title, body) = case maybe [] lines moduleDoc of
        [] -> ("", "")
        first:rest -> (first, intercalate "\n" (dropWhile null rest))
    titled prefix separator = prefix ++ if null title then "" else separator ++ title
    ds = declarations stmts
    entries = map (renderDecl ctx (docTEnv te)) ds
    ctx = Context fmt mn link types modules names Map.empty
    types = Set.fromList [dname d | d <- ds, isType d]
    isType Def{} = False
    isType Extension{} = False
    isType _ = True
    modules = Map.fromList [(fromMaybe m a, m) | Import _ ms <- imports, ModuleItem m a <- ms]
    names = Map.fromList [(fromMaybe n a, (m,n)) | FromImport _ m ns <- imports, ImportItem n a <- ns]

-- Acton docstrings often start an indented example immediately after
-- "Examples:". Markdown needs a blank line there to start a code block.
exampleLines :: String -> [String]
exampleLines = separate . lines
  where
    separate (l:next:rest)
      | map toLower l `elem` ["example:", "examples:"], "    " `isPrefixOf` next =
          l : "" : separate (next:rest)
    separate (l:rest) = l : separate rest
    separate [] = []

markdownDoc :: String -> String
markdownDoc = intercalate "\n" . exampleLines

htmlDoc :: String -> String -> String
htmlDoc _ "" = ""
htmlDoc cls s = "\n<div class=\"" ++ cls ++ "\">" ++ intercalate "\n" (renderBlocks (exampleLines s)) ++ "</div>"
  where
    -- Keep examples together across blank lines. Only a new paragraph
    -- can start an indented example. A fence can interrupt prose.
    renderBlocks [] = []
    renderBlocks ("":ls) = renderBlocks ls
    renderBlocks (l:ls)
      | fence l, (code, _:rest) <- break (== "```") ls =
          pre code : renderBlocks rest
      | indented l =
          let (more, rest) = span (\line -> null line || indented line) ls
          in pre (map (drop 4) (dropWhileEnd null (l:more))) : renderBlocks rest
      | otherwise =
          let (more, rest) = break (\line -> null line || fence line) ls
          in paragraph (l:more) : renderBlocks rest
    pre code = "<pre>" ++ htmlEscape (intercalate "\n" code) ++ "</pre>"
    fence = isPrefixOf "```"
    indented = isPrefixOf "    "

    -- Preserve the layout of argument descriptions and diagrams. In
    -- ordinary prose, join source wraps but keep list items separate.
    paragraph ls
      | any indented ls = rows ls
      | otherwise = case reflow ls of
          [line] -> "<p>" ++ htmlEscape line ++ "</p>"
          items -> rows items
    rows ls = "<p class=\"lines\">" ++ htmlEscape (intercalate "\n" ls) ++ "</p>"
    reflow [] = []
    reflow (l:ls) =
        let continues line = not (listItem line) && (not (listItem l) || " " `isPrefixOf` line)
            (more, rest) = span continues ls
        in unwords (l : map (dropWhile (== ' ')) more) : reflow rest
    listItem line = case dropWhile (== ' ') line of
        c:' ':_ -> c `elem` "-*+"
        text -> case span isDigit text of
            (_:_, '.':' ':_) -> True
            _ -> False

-- | The Bool marks whether a module page was generated.
generateDocIndex :: FilePath -> [(ModName, Maybe String, Bool)] -> IO ()
generateDocIndex docDir tasks =
    writeFileUtf8Atomic (docDir </> "index.html") $ htmlPage "Acton Documentation Index" $ unlines $
        [ "<h1>Acton Project Documentation</h1>"
        , "<ul class=\"module-list\">"
        ] ++ map entry (sortOn (\(mn,_,_) -> modNameToString mn) tasks) ++ ["</ul>"]
  where
    entry (mn, doc, hasPage) = "<li class=\"module-item\">" ++ content ++ "</li>"
      where
        label = "<span class=\"module-path\">" ++ htmlEscape (modNameToString mn) ++ "</span>"
             ++ maybe "" (htmlDoc "module-doc" . takeWhile (/= '\n')) doc
        content | hasPage = "<a href=\"" ++ htmlEscape (moduleFile mn) ++ "\" class=\"module-link\">" ++ label ++ "</a>"
                | otherwise = "<div class=\"module-link\">" ++ label
                           ++ htmlDoc "module-doc" "Documentation skipped for large module." ++ "</div>"

htmlPage :: String -> String -> String
htmlPage title content = unlines
    [ "<!DOCTYPE html>"
    , "<html lang=\"en\">"
    , "<head>"
    , "<meta charset=\"UTF-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">"
    , "<title>" ++ htmlEscape title ++ "</title>"
    , "<style>"
    , htmlStyles
    , "</style>"
    , "</head>"
    , "<body>"
    , "<main class=\"container\">"
    , content
    , "</main>"
    , "<script>"
    , htmlScript
    , "</script>"
    , "</body>"
    , "</html>"
    ]

htmlStyles :: String
htmlStyles = unlines
    [ ":root {"
    , "  color-scheme: light dark;"
    , "  --text: #24292e; --muted: #485564; --link: #0959ac;"
    , "  --bg: #fff; --panel: #f6f8fa; --line: #d9e0e7; --highlight: #ffdf9e;"
    , palette Light
    , "}"
    , "@media (prefers-color-scheme: dark) {"
    , "  :root {"
    , "    --text: #d7dfe7; --muted: #acb8c5; --link: #7fc1ff;"
    , "    --bg: #0d1117; --panel: #161b22; --line: #303b48; --highlight: #543614;"
    , palette Dark
    , "  }"
    , "}"
    , "* { box-sizing: border-box; }"
    , "body { margin: 0; color: var(--text); background: var(--bg); font: 1rem/1.6 system-ui, sans-serif; }"
    , ".container { max-width: 62rem; margin: auto; padding: clamp(1rem, 4vw, 2.5rem); overflow-wrap: anywhere; }"
    , "h1 { margin: 0 0 1rem; font-size: clamp(1.45rem, 4vw, 2rem); line-height: 1.3; }"
    , "h2 { font-size: 1.13rem; margin: 0; scroll-margin-top: 1rem; }"
    , "h2:target { background: var(--highlight); }"
    , "h3 { font-size: 1rem; margin: 1.25rem 0 .45rem; }"
    , "code, h2, .method-signature, .attributes, .module-path { font-family: ui-monospace, monospace; }"
    , "h2, .method-signature, .attributes { font-weight: 400; }"
    , "code, .module-path { font-weight: 650; }"
    , ".declaration-block { margin: 1.6rem 0; padding-top: 1.4rem; border-top: 1px solid var(--line); }"
    , ".module-doc, .docstring { margin-top: .6rem; }"
    , "p { margin: 0; }"
    , "p:not(:first-child), pre:not(:first-child) { margin-top: .85rem; }"
    , "pre, p.lines { white-space: pre-wrap; tab-size: 4; }"
    , "pre { font: .94rem/1.5 ui-monospace, monospace; margin: 0; padding: 1rem;"
    , "  border-radius: .4rem; background: var(--panel); }"
    , ".attributes, .methods { padding-left: 1rem; border-left: 2px solid var(--line); }"
    , ".attribute-item + .attribute-item { margin-top: .25rem; }"
    , ".method-item + .method-item { margin-top: 1rem; }"
    , ".method-signature { background: var(--panel); padding: .35rem .65rem; border-radius: .35rem; }"
    , ".method-doc { margin: .4rem .65rem 0; color: var(--muted); }"
    , ".decorator { display: block; font-size: .875rem; color: var(--muted); }"
    , ".keyword { color: var(--keyword); font-weight: 600; }"
    , ".type, .type-link { color: var(--type); }"
    , ".type-link { text-underline-offset: .17em; }"
    , ".type-link:hover { color: var(--link); }"
    , ".generic-type { color: var(--generic); font-weight: 650; cursor: help; }"
    , ".highlight { background: var(--highlight); box-shadow: 0 0 0 .13em var(--highlight); border-radius: 2px; }"
    , "[role=tooltip] { position: fixed; z-index: 1; pointer-events: none; white-space: pre-wrap;"
    , "  width: max-content; max-width: min(23rem, 100vw - 1rem); overflow-wrap: anywhere; padding: .65rem .85rem;"
    , "  border-radius: .5rem; border: 1px solid var(--line); background: var(--panel);"
    , "  font-size: .9rem; box-shadow: 0 4px 20px #0002; }"
    , ".module-list { list-style: none; padding: 0; }"
    , ".module-item { border-top: 1px solid var(--line); }"
    , ".module-link { display: block; padding: 1rem; color: var(--text); text-decoration: none; }"
    , "a.module-link .module-path { color: var(--link); }"
    , ".module-link .module-doc { margin: .25rem 0 0; color: var(--muted); }"
    , "a.module-link:hover { background: var(--panel); }"
    ]
  where
    palette theme = "  " ++ property "keyword" Keyword ++ property "type" TypeName ++ property "generic" Generic
      where property key role = "--" ++ key ++ ": rgb(" ++ commaList (map show (rgb theme role)) ++ ");"

-- Match actual binder identities rather than interpolating names into CSS
-- selectors. There is only one tooltip, even for deeply nested signatures.
htmlScript :: String
htmlScript = unlines
    [ "const tip = document.createElement('div');"
    , "tip.setAttribute('role', 'tooltip');"
    , "tip.id = 'generic-tooltip';"
    , "tip.hidden = true;"
    , "document.body.append(tip);"
    , "let active;"
    , "function hide() {"
    , "  if (!active) return;"
    , "  tip.hidden = true;"
    , "  active.removeAttribute('aria-describedby');"
    , "  for (const token of active.closest('section').querySelectorAll('.highlight'))"
    , "    token.classList.remove('highlight');"
    , "  active = null;"
    , "}"
    , "function show(event) {"
    , "  hide();"
    , "  const token = event.currentTarget;"
    , "  for (const other of token.closest('section').querySelectorAll('.generic-type')) {"
    , "    if (other.dataset.scope === token.dataset.scope && other.dataset.generic === token.dataset.generic)"
    , "      other.classList.add('highlight');"
    , "  }"
    , "  tip.textContent = token.dataset.tooltip;"
    , "  tip.hidden = false;"
    , "  token.setAttribute('aria-describedby', tip.id);"
    , "  active = token;"
    , "  place();"
    , "}"
    , "function place() {"
    , "  if (!active) return;"
    , "  const rect = active.getBoundingClientRect();"
    , "  if (rect.bottom < 0 || rect.top > innerHeight) return hide();"
    , "  const left = Math.min(rect.left, document.documentElement.clientWidth - tip.offsetWidth - 8);"
    , "  const above = rect.top - tip.offsetHeight - 8;"
    , "  tip.style.left = Math.max(8, left) + 'px';"
    , "  tip.style.top = (above >= 8 ? above : rect.bottom + 8) + 'px';"
    , "}"
    , "for (const token of document.querySelectorAll('.generic-type')) {"
    , "  token.addEventListener('mouseenter', show);"
    , "  token.addEventListener('mouseleave', hide);"
    , "  token.addEventListener('focus', show);"
    , "  token.addEventListener('blur', hide);"
    , "}"
    , "window.addEventListener('scroll', place);"
    , "window.addEventListener('resize', place);"
    , "document.addEventListener('keydown', e => { if (e.key === 'Escape') hide(); });"
    ]
