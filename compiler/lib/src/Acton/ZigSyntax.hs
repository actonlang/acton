-- | The syntax of the Zig that CodeGenZig generates, and its text.
--
-- A file is a list of declarations. The generator says what they hold, and
-- leaves to this module what follows from the code around a name:
--
-- - whether a local variable is a var or a const, and whether a parameter
--   needs a copy, as Zig has no parameters that change
-- - what becomes of a variable or a parameter that nothing uses, which Zig
--   does not take
-- - the names of what the compiler made up, and of the imported modules
-- - which operands stand in parentheses
--
-- For that it looks at the statements after a variable before it writes the
-- variable, and at the names of the whole file before it writes the file.
--
-- With the text of a file come the places in the Acton source that its lines
-- come from.
module Acton.ZigSyntax where

import Control.Monad (mfilter)
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.List (dropWhileEnd, foldl', intercalate, isPrefixOf, partition, tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Utils (SrcLoc(..))

-- | A name. One that holds a $ is made up by the compiler, so that no name of
-- Acton equals it, and gets a plain name that nothing else in its file has.
type Ident                          = String

-- | An expression. Zig has types, and what leaves a block, among them.
data Expr                           = Id Ident                              -- a variable or a declaration
                                    | Lit String                            -- what Zig knows by itself: a number, a string, null, i64
                                    | Module String                         -- the namespace of another module
                                    | Own                                   -- the namespace of the file
                                    | Dot Expr Ident
                                    | Unwrap Expr                           -- e.?
                                    | Deref Expr                            -- e.*
                                    | Index Expr Expr
                                    | Slice Expr Expr Expr                  -- e[from..to]
                                    | Call Expr [Expr]
                                    | Addr Expr                             -- &e
                                    | Prefix String Expr                    -- !e, ?*T
                                    | Op String [Expr]                      -- two operands, or more of the same operator
                                    | If Expr Expr Expr
                                    | Enum Ident                            -- .name
                                    | Fields (Maybe Expr) [(Ident,Expr)]    -- T{ .name = e } or .{ .name = e }
                                    | Items [Expr]                          -- .{ e, e } or .{e}
                                    | Rows Expr [Expr]                      -- T{ e, e }, each on a line of its own
                                    | FnType [Expr] Expr                    -- a function with the calling convention of C
                                    | Struct String [Decl]                  -- a type, with the words in front of its members
                                    | Bits [Ident]                          -- a word with a bool for each name
                                    | Block (Maybe Ident) [Stmt]
                                    | Break (Maybe Ident) (Maybe Expr)
                                    | Continue
                                    | Return (Maybe Expr)
                                    deriving (Eq)

data Stmt                           = Local Ident (Maybe Expr) Expr         -- a variable, its type and what it starts with
                                    | Set [Expr] Expr                       -- one target, or the parts of a tuple
                                    | Discard Expr                          -- _ = e
                                    | Do Expr
                                    | When [(Expr,Maybe Ident,[Stmt])] [Stmt]
                                                                            -- if and else if, each with the name of the value in its optional
                                    | Guard Expr Stmt                       -- if (e) s
                                    | While Expr (Maybe Ident) (Maybe Ident) [Stmt]
                                                                            -- the name of its value, and of what each round adds 1 to
                                    | For [(Expr,Bool,Ident)] Stmt          -- the name of each item, or (True) of its address
                                    | Switch Expr [(Expr,Maybe Ident,Expr)]
                                    | Line SrcLoc                           -- where those after it come from, and as the first in a
                                                                            -- function also the function itself
                                    deriving (Eq)

data Decl                           = Const Bool Ident Expr                 -- whether it is pub
                                    | Var Ident Expr Expr
                                    | Object Ident Expr [(Ident,Expr)]      -- a constant of a struct type, by its fields
                                    | Field Ident Expr
                                    | Fn String Ident [(Ident,Expr)] Bool Expr [Stmt]
                                                                            -- the words in front, the parameters, whether C calls it, its result
                                    | Extern Ident [Expr] Expr              -- a function of C
                                    | Comptime [Stmt]
                                    | Export Expr String                    -- gives a declaration a symbol
                                    | This                                  -- the namespace of the file, if the file names it
                                    | Imports                               -- the modules that the file names
                                    deriving (Eq)

-- Short forms -----------------------------------------------------------------

infixl 9 .>, .?., .$, .?$

(.>), (.?.)                         :: Expr -> Ident -> Expr
(.>)                                = Dot
e .?. x                             = Dot (Unwrap e) x

(.$), (.?$)                         :: Expr -> [Expr] -> Expr
(.$)                                = Call
f .?$ es                            = Call (Unwrap f) es

-- A name of the runtime
rt                                  :: Ident -> Expr
rt x                                = Id "rt" .> x

-- A function of Zig itself: at "as" is @as
at                                  :: String -> [Expr] -> Expr
at f                                = Call (Lit ('@' : f))

asType                              :: Expr -> Expr -> Expr
asType t e                          = at "as" [t, e]

ptrCast, cast, refTo                :: Expr -> Expr
ptrCast e                           = at "ptrCast" [e]
cast e                              = ptrCast (at "alignCast" [e])
-- A reference to an object of struct t: null is None
refTo                               = Prefix "?*"

binary                              :: String -> Expr -> Expr -> Expr
binary o a b                        = Op o [a, b]

num                                 :: (Show a) => a -> Expr
num                                 = Lit . show

string                              :: String -> Expr
string s                            = Lit ("\"" ++ s ++ "\"")

nil, void                           :: Expr
nil                                 = Lit "null"
void                                = Lit "void"

set                                 :: Expr -> Expr -> Stmt
set x e                             = Set [x] e

ret                                 :: Expr -> Stmt
ret                                 = Do . Return . Just

-- The value of e after the statements ss, by a block with a label
valueOf                             :: Ident -> [Stmt] -> Expr -> Expr
valueOf l ss e                      = Block (Just l) (ss ++ [Do (Break (Just l) (Just e))])

-- Names in code ---------------------------------------------------------------

-- | What code does with a name. Zig lets no name hide another, so that a name
-- means the same variable in all of the code that can see it.
data Mention                        = Declares Ident
                                    | Uses Ident
                                    | Changes Ident                         -- or takes the address of
                                    | Member Ident
                                    | Imported String
                                    | OwnName
                                    | Called                                -- calls a function by its name

inExpr                              :: Expr -> [Mention]
inExpr e                            = case e of
                                        Id x -> [Uses x]
                                        Lit _ -> []
                                        Module m -> [Imported m]
                                        Own -> [OwnName]
                                        Dot a x -> Member x : inExpr a
                                        Unwrap a -> inExpr a
                                        Deref a -> inExpr a
                                        Index a i -> inExpr a ++ inExpr i
                                        Slice a i j -> concatMap inExpr [a,i,j]
                                        Call f es -> [ Called | named f ] ++ steps f ++ concatMap inExpr (f:es)
                                        Addr a -> [ Changes x | Just x <- [addressed a] ] ++ inExpr a
                                        Prefix _ a -> inExpr a
                                        Op _ es -> concatMap inExpr es
                                        If a b c -> concatMap inExpr [a,b,c]
                                        Enum _ -> []
                                        Fields t fs -> maybe [] inExpr t ++ concat [ Member x : inExpr a | (x,a) <- fs ]
                                        Items es -> concatMap inExpr es
                                        Rows t es -> concatMap inExpr (t:es)
                                        FnType ts t -> Called : concatMap inExpr (t:ts)
                                        Struct _ ds -> concatMap inDecl ds
                                        Bits xs -> map Member xs
                                        Block _ ss -> inSuite ss
                                        Break _ a -> maybe [] inExpr a
                                        Continue -> []
                                        Return a -> maybe [] inExpr a
  where named Id{}                  = True
        named Lit{}                 = True
        named Dot{}                 = True
        named _                     = False
        -- The functions that set a range up or take a step in a list
        steps (Dot (Id x) f)
          | f `elem` ["init","next","nextNumber"] = [Changes x]
        steps _                     = []

-- The variable that holds a itself: what a pointer in a variable leads to is
-- not in the variable
addressed                           :: Expr -> Maybe Ident
addressed (Id x)                    = Just x
addressed (Dot a _)                 = addressed a
addressed (Index a _)               = addressed a
addressed _                         = Nothing

inStmt                              :: Stmt -> [Mention]
inStmt s                            = case s of
                                        Local x t e -> Declares x : maybe [] inExpr t ++ inExpr e
                                        Set xs e -> [ Changes x | Just x <- map stored xs ] ++ concatMap inExpr xs ++ inExpr e
                                        Discard e -> inExpr e
                                        Do e -> inExpr e
                                        When bs els -> concat [ map Declares (maybe [] pure x) ++ inExpr e ++ inSuite b | (e,x,b) <- bs ] ++ inSuite els
                                        Guard e b -> inExpr e ++ inStmt b
                                        While e x i b -> map Declares (maybe [] pure x) ++ map Changes (maybe [] pure i) ++ inExpr e ++ inSuite b
                                        For xs b -> concat [ Declares x : inExpr e | (e,_,x) <- xs ] ++ inStmt b
                                        Switch e ps -> inExpr e ++ concat [ map Declares (maybe [] pure x) ++ inExpr b | (_,x,b) <- ps ]
                                        Line _ -> []
  where stored (Id x)               = Just x
        stored (Dot a _)            = stored a
        stored _                    = Nothing

inDecl                              :: Decl -> [Mention]
inDecl d                            = case d of
                                        Const _ x e -> Declares x : inExpr e
                                        Var x t e -> Declares x : inExpr t ++ inExpr e
                                        Object x t fs -> Declares x : inExpr t ++ concat [ Member f : inExpr e | (f,e) <- fs ]
                                        Field x t -> Member x : inExpr t
                                        Fn _ x ps _ t b -> let (ms, _) = settle b
                                                               after = foldl' note Map.empty ms
                                                           in Declares x : concat [ Declares p : [ Declares (original p) | changed after p ] ++ inExpr a | (p,a) <- ps ] ++
                                                              inExpr t ++ ms
                                        Extern x ts t -> Declares x : concatMap inExpr (t:ts)
                                        Comptime ss -> inSuite ss
                                        Export e _ -> inExpr e
                                        This -> []
                                        Imports -> []

inSuite                             :: [Stmt] -> [Mention]
inSuite                             = fst . settle

-- | The variables that code uses, and whether it changes them
type Use                            = Map.Map Ident Bool

note                                :: Use -> Mention -> Use
note use (Uses x)                   = Map.insertWith (||) x False use
note use (Changes x)                = Map.insert x True use
note use _                          = use

used, changed                       :: Use -> Ident -> Bool
used use x                          = x `Map.member` use
changed use x                       = Map.findWithDefault False x use

-- | The statements of a block, each with the use that those after it make of
-- variables, and all that is in them. A variable that is not used goes, if
-- nothing happens when its value is computed. A block at the end needs no
-- braces.
settle                              :: [Stmt] -> ([Mention], [(Stmt,Use)])
settle ss                           = (concat mentions, rows)
  where (mentions, rows, _)         = foldr step ([], [], Map.empty) (open ss)
        step (Local x _ e) (ms, r, after)
          | not (used after x), effectless e
                                    = (ms, r, after)
        step (Line _) (ms, [], after) = (ms, [], after)
        step s (ms, r, after)       = let m = inStmt s in (m : ms, (s,after) : r, foldl' note after m)
        open xs
          | (b, Do (Block Nothing inner)) : _ <- [ (init xs, last xs) | not (null xs) ]
                                    = open (b ++ inner)
          | otherwise               = xs

-- | Whether nothing but its value comes from computing e
effectless                          :: Expr -> Bool
effectless e                        = case e of
                                        Id _ -> True
                                        Lit _ -> True
                                        Dot a _ -> effectless a
                                        Unwrap a -> effectless a
                                        Deref a -> effectless a
                                        Index a i -> effectless a && effectless i
                                        Addr a -> effectless a
                                        Prefix _ a -> effectless a
                                        Op _ es -> all effectless es
                                        If a b c -> all effectless [a,b,c]
                                        Module _ -> True
                                        Own -> True
                                        Call (Lit f) es -> f `elem` ["@as","@ptrCast","@alignCast","@intCast","@bitCast","@floatFromInt","@mulAdd"] && all effectless es
                                        _ -> False

-- | The names of the members that the statements use
members                             :: [Stmt] -> Set.Set Ident
members ss                          = Set.fromList [ x | Member x <- inSuite ss ]

-- The parameter that x, which the function changes, is a copy of
original                            :: Ident -> Ident
original x                          = x ++ "$par"

-- Names in the text -----------------------------------------------------------

-- | The spelling of the names that the compiler made up, and of the modules
data Names                          = Names { plain :: Map.Map Ident String, modules :: Map.Map String String }

ownName                             :: Ident
ownName                             = "$$module"

builtinModule                       :: String
builtinModule                       = "__builtin__"

-- | The names for a file with the declarations ds. The names of a file that
-- others read, its declaration file (shared), stay what they are. A module has
-- the last part of its name, or more of it where another module or a name of
-- the file has that one.
namesFor                            :: Bool -> [Decl] -> Names
namesFor shared ds                  = Names { plain = made, modules = Map.fromList ([ (m, "B") | m <- imports, m == builtinModule ] ++ aliases) }
  where mentions                    = concatMap inDecl ds
        idents                      = Set.fromList (concat [ [ x | Uses x <- [m] ] ++ [ x | Changes x <- [m] ] ++ [ x | Declares x <- [m] ] | m <- mentions ])
        everything                  = idents `Set.union` Set.fromList [ x | Member x <- mentions ]
        ownNames                    = [ ownName | OwnName <- take 1 [ m | m@OwnName <- mentions ] ]
        made                        = fst $ foldl' choose (Map.empty, everything) (ownNames ++ [ x | not shared, x <- Set.toAscList everything, '$' `elem` x ])
        choose (m, taken) x         = (Map.insert x a m, Set.insert a taken)
          where a                   = head [ n | n <- iterate (++ "_") (base x), n `Set.notMember` taken, unreserved n ]
        base x                      = case dropWhileEnd (== '_') [ if c == '$' then '_' else c | c <- dropWhile (== '$') x ] of
                                        n@(c:_) | not (isDigit c) -> n
                                        n -> '_' : n
        imports                     = Set.toAscList (Set.fromList [ m | Imported m <- mentions ])
        aliases                     = go (Set.map (\x -> Map.findWithDefault x x made) idents) (filter (/= builtinModule) imports)
          where go _ []             = []
                go taken (m:ms)     = (m, a) : go (Set.insert a taken) ms
                  where a           = head [ x | x <- candidates m, unreserved x, x `Set.notMember` taken ]
        candidates m                = map (intercalate "_") (drop 1 (reverse (tails parts))) ++ [ intercalate "_" parts ++ replicate n '_' | n <- [1..] ]
          where parts               = map word (splitDots m)
        word x                      = case map (\c -> if isAscii c && isAlphaNum c then c else '_') x of
                                        x'@(c:_) | isDigit c -> '_' : x'
                                        x' -> x'
        splitDots s                 = case break (== '.') s of
                                        (a, _:b) -> a : splitDots b
                                        (a, [])  -> [a]

unreserved                          :: String -> Bool
unreserved x                        = x `Set.notMember` keywords && not (primitive x)

-- A variable or a declaration, and a member
ident, member                       :: Names -> Ident -> String
ident ns x
  | Just n <- Map.lookup x (plain ns) = n
  | primitive x                     = quoted x
  | otherwise                       = spelled x
member ns x
  | "$" `isPrefixOf` x, Just n <- Map.lookup x (plain ns)
                                    = n
  | otherwise                       = spelled x

spelled, quoted                     :: Ident -> String
spelled x
  | x `Set.member` keywords || x == "_" || all isDigit (take 1 x) || any (`notElem` '_' : ['0'..'9'] ++ ['A'..'Z'] ++ ['a'..'z']) x
                                    = quoted x
  | otherwise                       = x
quoted x                            = "@\"" ++ x ++ "\""

-- | The words that Zig does not take as a name
keywords                            :: Set.Set String
keywords                            = Set.fromList
                                      [ "addrspace", "align", "allowzero", "and", "anyframe", "anytype",
                                        "asm", "async", "await", "bitpack", "break", "callconv", "catch", "comptime",
                                        "const", "continue", "defer", "else", "enum", "errdefer", "error",
                                        "export", "extern", "false", "fn", "for", "if", "inline",
                                        "linksection", "noalias", "noinline", "nosuspend", "null", "opaque",
                                        "or", "orelse", "packed", "pub", "resume", "return", "struct",
                                        "suspend", "switch", "test", "threadlocal", "true", "try", "type",
                                        "undefined", "union", "unreachable", "usingnamespace", "var",
                                        "volatile", "while" ]

-- | The names of Zig's own types, which a declaration can only take quoted and
-- a local variable not at all
primitive                           :: String -> Bool
primitive s                         = s `elem` ["bool", "usize", "isize", "void", "noreturn", "type", "anyerror",
                                                "anyopaque", "anyframe", "f16", "f32", "f64", "f80", "f128",
                                                "c_int", "c_uint", "c_long", "c_ulong", "c_short", "c_ushort", "c_char",
                                                "c_longlong", "c_ulonglong", "c_longdouble", "comptime_int",
                                                "comptime_float"]
                                      || sized s
  where sized (c:ds)                = c `elem` "iu" && not (null ds) && all isDigit ds
        sized []                    = False

-- Text ------------------------------------------------------------------------

-- | The Zig file of a module. It imports other modules by their names, as
-- base/codegen.zig sets it up.
moduleFile                          :: [Decl] -> File
moduleFile                          = file False

-- | The declaration file of a module, which finds the other modules in
-- acton_decls
declarationFile                     :: [Decl] -> File
declarationFile                     = file True

file                                :: Bool -> [Decl] -> File
file shared ds                      = written (decls ns 0 (concatMap header ds) . (if null (exports ds) then id else newline . foldr (.) id (map (decl ns 0) (exports ds))))
  where ns                          = namesFor shared ds
        header This                 = [ Const False ownName (at "This" []) | ownName `Map.member` plain ns ]
        header Imports              = [ Const False a (imported m) | (m,a) <- uncurry (++) (partition ((== builtinModule) . fst) (Map.toAscList (modules ns))) ]
        header d                    = [d]
        imported m
          | not shared, m `notElem` ["std","root","builtin"]
                                    = at "import" [string m]
          | otherwise               = Dot (at "import" [string "acton_decls"]) m

-- | The exports among ds and in their structs, which come at the end of a file
exports                             :: [Decl] -> [Decl]
exports ds                          = concatMap found ds
  where found d@Export{}            = [d]
        found (Const _ _ (Struct _ ms)) = exports ms
        found _                     = []

-- | The text of a file, and for each of its lines the place in the source that
-- it comes from
data File                           = File { text :: String, places :: [SrcLoc] }

-- | What a file is written of
data Piece                          = Str String                            -- without a line break
                                    | Newline
                                    | Place SrcLoc                          -- of the lines from here on
                                    | Enter                                 -- what sets a place up to the matching Leave
                                    | Leave                                 -- does so only for the lines between them

type Text                           = [Piece] -> [Piece]

written                             :: Text -> File
written t                           = File { text = concatMap chars pieces, places = go NoLoc [] pieces }
  where pieces                      = t []
        chars (Str s)               = s
        chars Newline               = "\n"
        chars _                     = ""
        go l ls (p : ps)            = case p of
                                        Str _ -> go l ls ps
                                        Newline -> l : go l ls ps
                                        Place l' -> go l' ls ps
                                        Enter -> go l (l:ls) ps
                                        Leave -> go (head ls) (tail ls) ps
        go _ _ []                   = []

str                                 :: String -> Text
str s                               = (Str s :)

newline                             :: Text
newline                             = (Newline :)

place                               :: SrcLoc -> Text
place l                             = (Place l :)

within                              :: Text -> Text
within t                            = (Enter :) . t . (Leave :)

sepBy                               :: String -> [Text] -> Text
sepBy _ []                          = id
sepBy s ts                          = foldr1 (\a b -> a . str s . b) ts

line                                :: Int -> Text -> Text
line ind t                          = str (replicate ind ' ') . t . newline

-- Lines in braces, where ind is the indentation of the line with the braces
braced                              :: Int -> Text -> Text
braced ind t                        = str "{" . within (newline . t) . str (replicate ind ' ') . str "}"

-- | The declarations but for the exports, with an empty line around each that
-- has several lines
decls                               :: Names -> Int -> [Decl] -> Text
decls ns ind ds                     = go False [ (tall d, decl ns ind d) | d <- ds, not (isExport d) ]
  where go _ []                     = id
        go _ [(_,t)]                = t
        go _ ((a,t) : r@((b,_) : _)) = t . (if a || b then newline else id) . go b r
        tall Fn{}                   = True
        tall (Const _ _ Struct{})   = True
        tall (Const _ _ Rows{})     = True
        tall Object{}               = True
        tall Comptime{}             = True
        tall _                      = False
        isExport Export{}           = True
        isExport _                  = False

decl                                :: Names -> Int -> Decl -> Text
decl ns ind d                       = case d of
                                        Const pub x e -> line ind (str (if pub then "pub const " else "const ") . name x . str " = " . whole e . str ";")
                                        Var x t e -> line ind (str "var " . name x . str ": " . whole t . str " = " . whole e . str ";")
                                        Object x t fs -> line ind (str "const " . name x . str ": " . whole t . str " = .{") .
                                                         foldr (.) id [ line (ind+4) (str "." . str (member ns f) . str " = " . whole e . str ",") | (f,e) <- fs ] .
                                                         line ind (str "};")
                                        Field x t -> line ind (str (member ns x) . str ": " . whole t . str ",")
                                        Fn before x ps c t b -> function ns ind before x ps c t b
                                        Extern x ts t -> line ind (str "extern fn " . name x . str "(" . list ts . str ") callconv(.c) " . whole t . str ";")
                                        Comptime ss -> line ind (str "comptime " . block ns ind ss)
                                        Export e x -> line ind (str "comptime { @export(&" . whole e . str ", .{ .name = " . whole (string x) . str " }); }")
                                        This -> id
                                        Imports -> id
  where name                        = str . ident ns
        whole                       = expr ns ind 0
        list                        = sepBy ", " . map whole

function                            :: Names -> Int -> String -> Ident -> [(Ident,Expr)] -> Bool -> Expr -> [Stmt] -> Text
function ns ind before x ps c t b   = within (foldr (.) id [ place l | Line l <- take 1 b ] .
                                              line ind (str before . str "fn " . name x . str "(" . sepBy ", " (map parameter ps) . str ")" .
                                                        str (if c then " callconv(.c) " else " ") . expr ns ind 0 t . str " {") .
                                              budget .
                                              foldr (.) id [ line (ind+4) (str "var " . name p . str " = " . name (original p) . str ";") | (p,_) <- ps, changed after p ] .
                                              suite ns (ind+4) b .
                                              line ind (str "}"))
  where name                        = str . ident ns
        mentions                    = inSuite b
        after                       = foldl' note Map.empty mentions
        parameter (p,a)             = (if changed after p then name (original p) else if used after p then name p else str "_") . str ": " . expr ns ind 0 a
        -- Zig stops at 1000 branches in the code that it runs while it
        -- compiles one function, and counts each call of an inline function,
        -- also those that such a function calls, as one
        budget
          | calls > 30              = line (ind+4) (str "@setEvalBranchQuota(" . str (show (1000 + 30 * calls)) . str ");")
          | otherwise               = id
        calls                       = length [ () | Called <- mentions ]

suite                               :: Names -> Int -> [Stmt] -> Text
suite ns ind ss                     = foldr (.) id [ stmt ns ind after s | (s,after) <- snd (settle ss) ]

block                               :: Names -> Int -> [Stmt] -> Text
block ns ind ss
  | null (snd (settle ss))          = str "{}"
  | otherwise                       = braced ind (suite ns (ind+4) ss)

-- | Statement s, with the use that those after it make of variables
stmt                                :: Names -> Int -> Use -> Stmt -> Text
stmt ns ind after s                 = case s of
                                        Local x t e -> local x t e
                                        Line l -> place l
                                        Do e@Block{} -> put (whole e)
                                        Switch e ps -> put (str "switch (" . whole e . str ") " . braced ind (foldr (.) id (map prong ps)))
                                        When bs els -> put (sepBy " else " [ condition "if" e . capture x . block ns ind b | (e,x,b) <- bs ] .
                                                            (if null (snd (settle els)) then id else str " else " . block ns ind els))
                                        While e x i b -> put (condition "while" e . capture x . maybe id (\n -> str ": (" . name n . str " += 1) ") i . block ns ind b)
                                        _ -> put (simple s . str ";")
  where put                         = line ind
        name                        = str . ident ns
        whole                       = expr ns ind 0
        condition w e               = str w . str " (" . whole e . str ") "
        capture                     = maybe id (\x -> str "|" . (if named x then name x else str "_") . str "| ")
        -- An arm of a switch has no name for a value that it does not use
        prong (p,x,e)               = line (ind+4) (whole p . str " => " . capture (mfilter named x) . expr ns (ind+4) 0 e . str ",")
        named x                     = used (foldl' note Map.empty (inStmt s)) x
        -- Those on one line, without the semicolon
        simple (Set xs e)           = sepBy ", " (map whole xs) . str " = " . whole e
        simple (Discard e)          = str "_ = " . whole e
        simple (Do e)               = whole e
        simple (Guard e b)          = condition "if" e . simple b
        simple (For xs b)           = str "for (" . sepBy ", " [ whole e | (e,_,_) <- xs ] . str ") |" .
                                      sepBy ", " [ (if p then str "*" else id) . name x | (_,p,x) <- xs ] . str "| " . simple b
        simple _                    = error "Internal error: ZigSyntax.simple"
        -- Zig would know the value of a const that is null while it compiles,
        -- and refuse to use it as an object even where the program never gets
        -- to
        local x t e
          | not (used after x), Nothing <- t
                                    = put (str "_ = " . whole e . str ";")
          | otherwise               = put (str (if variable then "var " else "const ") . name x . maybe id (\a -> str ": " . whole a) t . str " = " . whole e . str ";") .
                                      (if used after x && not (variable && not (changed after x)) then id else put (str "_ = &" . name x . str ";"))
          where variable            = changed after x || e == nil

-- | An expression in a place that takes one without parentheses if its level is
-- need or more: 0 for a whole one, which ends where the place does
expr                                :: Names -> Int -> Int -> Expr -> Text
expr ns ind need e
  | level e < need                  = str "(" . bare . str ")"
  | otherwise                       = bare
  where whole                       = expr ns ind 0
        operand                     = expr ns ind chain
        list                        = sepBy ", " . map whole
        braces []                   = str "{}"
        braces ts                   = str "{ " . sepBy ", " ts . str " }"
        bare                        = case e of
                                        Id x -> str (ident ns x)
                                        Lit s -> str s
                                        Module m -> str (Map.findWithDefault (error ("Internal error: ZigSyntax: module " ++ m)) m (modules ns))
                                        Own -> str (Map.findWithDefault (spelled ownName) ownName (plain ns))
                                        Dot a x -> operand a . str "." . str (member ns x)
                                        Unwrap a -> operand a . str ".?"
                                        Deref a -> operand a . str ".*"
                                        Index a i -> operand a . str "[" . whole i . str "]"
                                        Slice a i j -> operand a . str "[" . whole i . str ".." . whole j . str "]"
                                        Call f es -> operand f . str "(" . list es . str ")"
                                        Addr a -> str "&" . expr ns ind prefix a
                                        Prefix p a -> str p . expr ns ind prefix a
                                        Op o es -> sepBy (" " ++ o ++ " ") (zipWith (side o) [0 :: Int ..] es)
                                        If a b c -> str "if (" . whole a . str ") " . expr ns ind 1 b . str " else " . whole c
                                        Enum x -> str "." . str (member ns x)
                                        Fields t fs -> maybe (str ".") whole t . braces [ str "." . str (member ns x) . str " = " . whole a | (x,a) <- fs ]
                                        Items [e] -> str ".{" . whole e . str "}"
                                        Items es -> str "." . braces (map whole es)
                                        Rows t es -> whole t . braced ind (foldr (.) id [ line (ind+4) (expr ns (ind+4) 0 a . str ",") | a <- es ])
                                        FnType ts t -> str "fn (" . list ts . str ") callconv(.c) " . whole t
                                        Struct w ds -> str w . str " " . braced ind (decls ns (ind+4) ds)
                                        Bits xs -> str "bitpack struct(u64) " . braces ([ str (member ns x) . str ": bool = false" | x <- xs ] ++
                                                                                      [ str "_: u" . str (show (64 - length xs)) . str " = 0" | length xs < 64 ])
                                        Block l ss -> maybe id (\x -> str x . str ": ") l . block ns ind ss
                                        Break l a -> str "break" . maybe id (\x -> str " :" . str x) l . maybe id (\x -> str " " . whole x) a
                                        Continue -> str "continue"
                                        Return a -> str "return" . maybe id (\x -> str " " . whole x) a
        side o i a
          | o `elem` ["orelse","catch"], i > 0
                                    = whole a
          | otherwise               = expr ns ind (inside o i a) a

-- How strongly the parts of an expression hold together
level                               :: Expr -> Int
level e                             = case e of
                                        If{} -> 0
                                        Block{} -> 0
                                        Op{} -> 1
                                        FnType{} -> prefix
                                        Prefix{} -> prefix
                                        Addr{} -> prefix
                                        _ -> chain

prefix, chain                       :: Int
prefix                              = 2
chain                               = 3

-- The level that operand i of operator o needs to stand without parentheses.
-- Zig refuses most mixes of operators without them. It allows those on bits in
-- a comparison, but few know their place among the others.
inside                              :: String -> Int -> Expr -> Int
inside o i (Op o' _)
  | o == o', o `elem` ["and","or"]  = 1
  | Just r <- rank o, Just r' <- rank o', r' > r || r' == r && r >= 2 && i == 0 && "%" `notElem` [o,o']
                                    = 1
  | otherwise                       = chain
inside _ _ _                        = 1

-- The place of an operator in the order that Zig has for some
rank                                :: String -> Maybe Int
rank o
  | o `elem` ["and","or"]           = Just 0
  | o `elem` ["==","!=","<",">","<=",">="] = Just 1
  | o `elem` ["+","-","+%","-%","++"] = Just 2
  | o `elem` ["*","/","%","*%"]     = Just 3
  | otherwise                       = Nothing
