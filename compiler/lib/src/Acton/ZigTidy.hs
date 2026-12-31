-- | The last pass over the text of a generated Zig file. Zig takes no local
-- that its code never uses, no var that nothing changes and no assignment to
-- a parameter, and the generator knows none of that while it writes a
-- declaration: it copies every parameter p$par to a var p and discards the
-- address of every var. This pass reads each function once it is whole and
-- leaves what its variables need:
--
-- - a var that nothing changes becomes a const, unless it starts as null: Zig
--   would know its value while it compiles, and refuse to use it as an object
--   even where the program never gets to
-- - a parameter that nothing changes is used as it is
-- - a discard goes where the variable is used
-- - the value of a const that nothing uses is computed and dropped
--
-- It also drops parentheses and braces that change nothing, puts the exports at
-- the end of the file, and lets Zig compile functions of any size.
module Acton.ZigTidy (tidy, plainNames, importModules, zigKeywords, zigPrimitive) where

import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, isSuffixOf, partition, tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

tidy                                :: String -> String
tidy src                            = unlines (spaced (map function (chunks rest)) ++ [""] ++ exports)
  where (exported, rest)            = partition (("comptime { @export(" `isPrefixOf`) . dropWhile isSpace) (lines src)
        exports                     = map (dropWhile isSpace) exported

-- The lines of the chunks, with an empty one around each function and struct
spaced                              :: [[String]] -> [String]
spaced                              = go ""
  where go _ []                     = []
        go before (c:cs)
          | null c                  = go before cs
          | apart                   = "" : c ++ go (last c) cs
          | otherwise               = c ++ go (last c) cs
          where apart               = not ("{" `isSuffixOf` before || null before) && not (closes (head c)) &&
                                      (length c > 1 || opens (head c) || closes before)
        opens l                     = "extern struct {" `isSuffixOf` l
        closes l                    = dropWhile isSpace l `elem` ["}", "};"]

-- The lines of the file, those of each function together
chunks []                           = []
chunks (l:ls)
  | (indent, h) <- span isSpace l, "fn " `isPrefixOf` h
                                    = let (body, rest) = break (== indent ++ "}") ls in (l : body ++ take 1 rest) : chunks (drop 1 rest)
  | otherwise                       = [l] : chunks ls

function ls@(l:_:_)
  | "fn " `isPrefixOf` dropWhile isSpace l
                                    = concatMap budget $ merge $ filter (not . all isSpace) $ lines $ concatMap (text . unnumber) $ bare $ rewrite $ number toks
  where toks                        = tokens (unlines ls)
        calls                       = length [ () | (Id _, Sym "(") <- zip toks (drop 1 toks) ]
        -- Zig stops at 1000 branches in the code that it runs while it
        -- compiles one function, and counts each call of an inline function,
        -- also those that such a function calls, as one
        budget h
          | calls > 30, "fn " `isPrefixOf` h' || "pub fn " `isPrefixOf` h', "{" `isSuffixOf` h
                                    = [h, indent ++ "    @setEvalBranchQuota(" ++ show (1000 + 30 * calls) ++ ");"]
          | otherwise               = [h]
          where (indent, h')        = span isSpace h
function ls                         = ls

-- A block at the end of another one needs no braces: the names in it differ
-- from all that the outer block has, as Zig lets no name hide another
merge                               :: [String] -> [String]
merge (l:ls)
  | (indent@(_:_), "{") <- span isSpace l,
    (inner, end:rest@(r:_)) <- break (== indent ++ "}") ls,
    all ((indent ++ "    ") `isPrefixOf`) inner,
    (drop 4 indent ++ "}") `isPrefixOf` r
                                    = merge (map (drop 4) inner ++ rest)
  | otherwise                       = l : merge ls
merge []                            = []

-- Tokens ---------------------------------------------------------------------

data Tok                            = Id String | Sym String | Lit String | Sp String deriving (Eq, Show)

text (Id s)                         = s
text (Sym s)                        = s
text (Lit s)                        = s
text (Sp s)                         = s

tokens                              :: String -> [Tok]
tokens []                           = []
tokens s@(c:cs)
  | isSpace c                       = let (a,b) = span isSpace s in Sp a : tokens b
  | "//" `isPrefixOf` s             = let (a,b) = break (== '\n') s in Sp a : tokens b
  | "@\"" `isPrefixOf` s            = let (a,b) = string (drop 1 cs) in Id ("@\"" ++ a) : tokens b
  | c == '"'                        = let (a,b) = string cs in Lit ('"' : a) : tokens b
  | c == '\''                       = let (a,b) = char cs in Lit ('\'' : a) : tokens b
  | isAlpha c || c `elem` "_@"      = let (a,b) = span ident cs in Id (c : a) : tokens b
  | isDigit c                       = let (a,b) = number cs in Lit (c : a) : tokens b
  | op:_ <- filter (`isPrefixOf` s) operators
                                    = Sym op : tokens (drop (length op) s)
  | otherwise                       = Sym [c] : tokens cs
  where ident x                     = isAlphaNum x || x == '_'
        string ('\\':x:xs)          = let (a,b) = string xs in ('\\':x:a, b)
        string ('"':xs)             = ("\"", xs)
        string (x:xs)               = let (a,b) = string xs in (x:a, b)
        string []                   = ([], [])
        char ('\\':x:xs)            = let (a,b) = char xs in ('\\':x:a, b)
        char ('\'':xs)              = ("'", xs)
        char (x:xs)                 = let (a,b) = char xs in (x:a, b)
        char []                     = ([], [])
        -- 1.5e-3, but not the range 0..
        number (x:y:xs)
          | x `elem` "eE", y `elem` "+-"
                                    = let (a,b) = number xs in (x:y:a, b)
          | x == '.', isDigit y     = let (a,b) = number xs in (x:y:a, b)
        number (x:xs)
          | isAlphaNum x || x == '_' = let (a,b) = number xs in (x:a, b)
        number xs                   = ([], xs)

operators                           = [ "+%=", "-%=", "*%=", "<<=", ">>=", "==", "!=", "<=", ">=", "=>", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=",
                                        "+%", "-%", "*%", "<<", ">>", ".*", ".?", "..", "||", "++" ]

assignments                         = [ "=", "+%=", "-%=", "*%=", "<<=", ">>=", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=" ]

-- Variables ------------------------------------------------------------------

-- Two blocks of a function can each have a variable of the same name. This
-- puts the number of its declaration after the name of a variable, up to the
-- end of the block, so that each is a variable of its own.
number                              :: [Tok] -> [Tok]
number                              = go 0 [Map.empty] Nothing
  where go                          :: Int -> [Map.Map String String] -> Maybe Tok -> [Tok] -> [Tok]
        go n vars before (t@Sp{} : ts) = t : go n vars before ts
        go n vars@(v:_) _ (t@(Sym "{") : ts)
                                    = t : go n (v:vars) (Just t) ts
        go n (_:vars@(_:_)) _ (t@(Sym "}") : ts)
                                    = t : go n vars (Just t) ts
        go n (v:vars) _ (Id k : sp@Sp{} : Id x : ts)
          | k `elem` ["var", "const"] = let x' = x ++ '\0' : show n in Id k : sp : Id x' : go (n+1) (Map.insert x x' v : vars) (Just (Id x')) ts
        go n vars@(v:_) before (Id x : ts)
          | before /= Just (Sym "."), Just x' <- Map.lookup x v
                                    = Id x' : go n vars (Just (Id x')) ts
        go n vars _ (t:ts)          = t : go n vars (Just t) ts
        go _ _ _ []                 = []

unnumber                            :: Tok -> Tok
unnumber (Id x)                     = Id (takeWhile (/= '\0') x)
unnumber t                          = t

-- What a function does with a name: the declarations of a var of that name,
-- the others (const, capture), the uses, and whether one changes it or takes
-- its address
data Use                            = Use !Int !Int !Int !Bool

instance Semigroup Use where
    Use a b c d <> Use a' b' c' d'  = Use (a+a') (b+b') (c+c') (d || d')

uses                                :: [Tok] -> Map.Map String Use
uses toks                           = Map.fromListWith (flip (<>)) (go [] toks)
  where -- before: the last tokens that are no space, the last one first
        go before (Sp _ : ts)       = go before ts
        go before (t@(Id x) : ts)
          | Sym "." : _ <- before   = go (t:before) ts
          | Id "var" : _ <- before  = (x, Use 1 0 0 False) : go (t:before) ts
          | Id "const" : _ <- before = (x, Use 0 1 0 False) : go (t:before) ts
          | Sym "|" : Sym ")" : _ <- before
                                    = (x, Use 0 1 0 False) : go (t:before) ts
          | Sym "&" : Sym "=" : Id "_" : _ <- before
                                    = go (t:before) ts
          | otherwise               = (x, Use 0 0 1 (address before || changed (next ts))) : go (t:before) ts
        go before (t:ts)            = go (t:before) ts
        go _ []                     = []
        next                        = dropWhile space
        space Sp{}                  = True
        space _                     = False
        -- & after an operand is the operator
        address (Sym "&" : t : _)   = not (operand t)
        address _                   = False
        operand (Id "return")       = False
        operand Id{}                = True
        operand Lit{}               = True
        operand (Sym s)             = s `elem` [")", "]", ".*", ".?"]
        operand Sp{}                = False
        -- An assignment to the variable or to a field of it, or a call of
        -- the function that sets a range up or takes a step in a list
        changed (Sym s : _)
          | s `elem` assignments    = True
        changed (Sym "." : ts)
          | Id f : ts' <- next ts, f `elem` ["init", "next"], Sym "(" : _ <- next ts'
                                    = True
          | Id _ : ts' <- next ts   = changed (next ts')
        changed _                   = False

rewrite                             :: [Tok] -> [Tok]
rewrite toks                        = go toks
  where table                       = uses toks
        alone x                     = case Map.lookup x table of
                                        Just (Use 1 0 _ _) -> True
                                        _                  -> False
        used x                      = case Map.lookup x table of
                                        Just (Use _ _ n _) -> n > 0
                                        _                  -> False
        constant x                  = case Map.lookup x table of
                                        Just (Use _ _ _ c) -> not c
                                        _                  -> False
        -- The parameters that take the names of their copies
        renamed                     = Map.fromList [ (p, if used x then x else "_") | (p,x) <- originals toks ]
        originals (Id "var" : Sp _ : Id x : Sp _ : Sym "=" : Sp _ : Id p : Sym ";" : ts)
          | "$par\"" `isSuffixOf` p, alone x, constant x
                                    = (p,x) : originals ts
        originals (_:ts)            = originals ts
        originals []                = []
        -- The variables that need no discard
        settled x                   = alone x && (used x || x `Set.member` parameters) && not (x `Set.member` nulls && constant x)
        -- Those that start as null
        nulls                       = Set.fromList (starts toks)
        starts (Id "var" : Sp _ : Id x : Sym ":" : ts)
          | (d, rest) <- break (== Sym ";") ts, [Sym "=", Sp " ", Id "null"] `isSuffixOf` d
                                    = x : starts rest
        starts (_:ts)               = starts ts
        starts []                   = []
        parameters                  = Set.fromList [ x | (_,x) <- originals toks ]
        -- The variables that a loop counts with
        counters                    = Set.fromList (counted toks)
        counted (Id x : Sp _ : Sym "+=" : Sp _ : Lit "1" : Sym ")" : ts)
                                    = x : counted ts
        counted (_:ts)              = counted ts
        counted []                  = []
        go (Id "var" : Sp _ : Id x : Sp _ : Sym "=" : Sp _ : Id p : Sym ";" : ts)
          | Map.member p renamed    = go ts
        -- The number of a round that the loop has no use for
        go (Id "var" : Sp _ : Id x : Sym ":" : ts)
          | alone x, not (used x), x `Set.notMember` parameters,
            (_, Sym "=" : Sp _ : Id y : Sym ";" : Sp _ : Id "_" : Sp _ : Sym "=" : Sp _ : Sym "&" : Id x' : Sym ";" : rest) <- break (== Sym "=") ts,
            x == x', y `Set.member` counters
                                    = go rest
        go (Id "var" : sp@(Sp _) : t@(Id x) : ts)
          | alone x, constant x, x `Set.notMember` nulls
                                    = Id "const" : sp : t : go ts
        go (Id "const" : Sp _ : Id x : sp@(Sp _) : Sym "=" : ts)
          | not (used x)            = Id "_" : sp : Sym "=" : go ts
        go (Id "_" : Sp _ : Sym "=" : Sp _ : Sym "&" : Id x : Sym ";" : ts)
          | settled x               = go ts
        go (Id p : ts)
          | Just x <- Map.lookup p renamed = Id x : go ts
        go (Sym ")" : sp@(Sp _) : Sym "|" : Id x : Sym "|" : ts)
          | not (used x)            = Sym ")" : sp : Sym "|" : Id "_" : Sym "|" : go ts
        go (t:ts)                   = t : go ts
        go []                       = []

-- Names ----------------------------------------------------------------------

-- | Gives the names that the compiler made up, which hold a $ so that no name
-- of Acton equals them, a plain name that nothing else in the Zig file of a
-- module has. Only the names of the file's own declarations and members do:
-- the symbols are text, and the members of another file keep theirs. which
-- picks the names, for a file whose other names are known elsewhere.
plainNames                          :: (String -> Bool) -> String -> String
plainNames which src                = concatMap text (go Nothing toks)
  where toks                        = tokens src
        used                        = Set.fromList [ x | Id x <- toks ]
        plain                       = fst $ foldl choose (Map.empty, used) [ x | x <- Set.toAscList used, "@\"" `isPrefixOf` x, '$' `elem` x, which x ]
        choose (m, inUse) x         = (Map.insert x a m, Set.insert a inUse)
          where a                   = head [ n | n <- iterate (++ "_") (base x), n `Set.notMember` inUse, reservedFree n ]
        base x                      = case dropWhileEnd (== '_') [ if c == '$' then '_' else c | c <- dropWhile (== '$') (init (drop 2 x)) ] of
                                        n@(c:_) | not (isDigit c) -> n
                                        n -> '_' : n
        go _ []                     = []
        go before (t@(Id x) : ts)
          | Just n <- Map.lookup x plain, before /= Just (Sym ".") || "@\"$" `isPrefixOf` x
                                    = Id n : go (Just t) ts
        go before (t@Sp{} : ts)     = t : go before ts
        go _ (t:ts)                 = t : go (Just t) ts

reservedFree                        :: String -> Bool
reservedFree x                      = x `Set.notMember` zigKeywords && not (zigPrimitive x)

-- Modules --------------------------------------------------------------------

-- | Imports the modules that a Zig file names, as D.@"shop.pricing", at the
-- start of the file and gives each a name of its own there: the last part of
-- its name, or more of it where another module or a name of the file has that
-- one. The Zig file of a module can import the others by their names (direct),
-- as base/codegen.zig sets it up, and a declaration file finds them in
-- acton_decls.
importModules                       :: Bool -> String -> String
importModules direct src            = concatMap text $ header $ rename Nothing toks
  where toks                        = tokens src
        used                        = Set.toAscList $ Set.fromList [ m | Id "D" : Sym "." : Id q : _ <- tails toks, Just m <- [moduleName q], m /= builtin ]
        builtin                     = "__builtin__"
        moduleName q
          | "@\"" `isPrefixOf` q    = Just (init (drop 2 q))
          | otherwise               = Nothing
        -- The names that the file declares or uses, but for members
        taken                       = Set.fromList (names Nothing toks)
        names before (Sp _ : ts)    = names before ts
        names before (t@(Id x) : ts)
          | before /= Just (Sym ".") = x : names (Just t) ts
        names _ (t:ts)              = names (Just t) ts
        names _ []                  = []
        aliases                     = go taken used
          where go _ []             = []
                go inUse (m:ms)     = (m, a) : go (Set.insert a inUse) ms
                  where a           = head [ x | x <- candidates m, reservedFree x, x `Set.notMember` inUse ]
        candidates m                = map (intercalate "_") (drop 1 (reverse (tails parts))) ++ [ intercalate "_" parts ++ replicate n '_' | n <- [1..] ]
          where parts               = map identifier (splitDots m)
        identifier x                = case map (\c -> if isAscii c && isAlphaNum c then c else '_') x of
                                        x'@(c:_) | isDigit c -> '_' : x'
                                        x' -> x'
        splitDots s                 = case break (== '.') s of
                                        (a, _:b) -> a : splitDots b
                                        (a, [])  -> [a]
        rename before (Id "D" : Sym "." : Id q : ts)
          | before /= Just (Sym "."), Just m <- moduleName q
                                    = Id (maybe q id (lookup m ((builtin, builtin) : aliases))) : rename (Just (Id q)) ts
        rename _ (t:ts)             = t : rename (Just t) ts
        rename _ []                 = []
        -- The import of D becomes those of the modules
        header (Id "const" : Sp _ : Id "D" : ts)
                                    = header (dropWhile space (drop 1 (dropWhile (/= Sym ";") ts)))
        header (Id "const" : Sp a : Id "B" : Sp b : Sym "=" : Sp c : Id _ : Sym ";" : ts)
                                    = line builtin "B" ++ concat [ Sp "\n" : line m a' | (m,a') <- aliases ] ++ ts
          where line m x            = [Id "const", Sp a, Id x, Sp b, Sym "=", Sp c, Lit (imported m), Sym ";"]
        header (t:ts)               = t : header ts
        header []                   = []
        space Sp{}                  = True
        space _                     = False
        imported m
          | direct, m `notElem` ["std", "root", "builtin"]
                                    = "@import(\"" ++ m ++ "\")"
          | otherwise               = "@import(\"acton_decls\").@\"" ++ m ++ "\""

-- | The words that Zig does not take as a name
zigKeywords                         = Set.fromList
                                      [ "addrspace", "align", "allowzero", "and", "anyframe", "anytype",
                                        "asm", "async", "await", "bitpack", "break", "callconv", "catch", "comptime",
                                        "const", "continue", "defer", "else", "enum", "errdefer", "error",
                                        "export", "extern", "false", "fn", "for", "if", "inline",
                                        "linksection", "noalias", "noinline", "nosuspend", "null", "opaque",
                                        "or", "orelse", "packed", "pub", "resume", "return", "struct",
                                        "suspend", "switch", "test", "threadlocal", "true", "try", "type",
                                        "undefined", "union", "unreachable", "usingnamespace", "var",
                                        "volatile", "while" ]

-- The primitive names of Zig that a declaration can only take quoted, and
-- that no local variable can take
zigPrimitive s                      = s `elem` ["bool", "usize", "isize", "void", "noreturn", "type", "anyerror",
                                                "anyopaque", "anyframe", "f16", "f32", "f64", "f80", "f128",
                                                "c_int", "c_uint", "c_long", "c_ulong", "c_short", "c_ushort", "c_char",
                                                "c_longlong", "c_ulonglong", "c_longdouble", "comptime_int",
                                                "comptime_float"]
                                      || intLike s
  where intLike ('i':ds)            = not (null ds) && all isDigit ds
        intLike ('u':ds)            = not (null ds) && all isDigit ds
        intLike _                   = False

-- Parentheses ----------------------------------------------------------------

-- No parentheses around the whole of a condition, a value to store, a result
-- or an argument, nor around a name with its fields, calls and indexes
bare                                :: [Tok] -> [Tok]
bare                                = go (Sym ";")
  where -- before: the last token that is no space
        go before (t@Sp{} : ts)     = t : go before ts
        go before (Sym "(" : ts)
          | opens before, (inner, rest) <- group ts,
            chain (0 :: Int) inner || whole before (dropWhile space rest)
                                    = go before (inner ++ rest)
        go _ (t:ts)                 = t : go t ts
        go _ []                     = []
        space Sp{}                  = True
        space _                     = False
        -- Whether a parenthesis after the token holds an expression, and not
        -- the arguments of a call, a condition or a list of parameters
        opens (Id k)                = k `elem` ["and", "or", "orelse", "else", "return", "catch"]
        opens (Sym s)               = s `notElem` [")", "]", "}", ".", ".*", ".?", "|"]
        opens _                     = False
        whole (Sym "=") (Sym ";" : _) = True
        whole (Id "return") (Sym ";" : _) = True
        whole (Sym b) (Sym a : _)   = b `elem` ["(", ","] && a `elem` [")", ","]
        whole _ _                   = False
        chain 0 (Id k : _)
          | k `elem` ["if", "switch", "and", "or", "orelse", "else"]
                                    = False
        chain 0 (Sp _ : _)          = False
        chain n (Sym s : ts)
          | s `elem` ["(", "[", "{"] = chain (n+1) ts
          | s `elem` [")", "]", "}"] = chain (n-1) ts
          | n == 0, s `notElem` [".", ".*", ".?"]
                                    = False
        chain n (_:ts)              = chain n ts
        chain _ []                  = True

-- The tokens up to the parenthesis that closes an open one, and those after it
group                               :: [Tok] -> ([Tok], [Tok])
group                               = go (0 :: Int)
  where go 0 (Sym ")" : ts)         = ([], ts)
        go n (t:ts)                 = let (a,b) = go (n + depth t) ts in (t:a, b)
        go _ []                     = ([], [])
        depth (Sym "(")             = 1
        depth (Sym ")")             = -1
        depth _                     = 0
