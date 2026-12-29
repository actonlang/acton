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

{-# LANGUAGE FlexibleInstances #-}
-- -fno-full-laziness keeps parser subexpressions from floating into shared
-- CAFs, which concurrent parses can apply while one of them is being claimed;
-- the remaining CAFs are evaluated up front, see Note [Parser warm-up].
{-# OPTIONS_GHC -fno-warn-orphans -fno-full-laziness #-}
module Acton.Parser
  ( module Acton.Parser
  , CustomParseError(..)
  ) where

import qualified Control.Monad.Trans.State.Strict as St
import qualified Control.Exception
import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Concurrent.Chan
import Control.Concurrent.MVar
import Control.Concurrent.QSem
import Control.Monad (replicateM, replicateM_, void, when, join, forM_, foldM, foldM_, unless)
import Control.DeepSeq (NFData, rnf)
import Data.IORef
import Data.List (isPrefixOf, elemIndex)
import Data.Maybe (fromMaybe)
import Data.Void
import Data.Char
import qualified Data.List.NonEmpty as N
import qualified Data.Set as Set
import Data.Graph (SCC(..), stronglyConnComp)
import GHC.Conc (getNumCapabilities)
import Numeric
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Error
import Text.Megaparsec.Pos (mkPos)
--import Control.Monad.Combinators.Expr
import Text_Megaparsec_Expr
import qualified Text.Megaparsec.Char.Lexer as L
import qualified Text.Megaparsec.Debug as D
import qualified Data.List.NonEmpty
import qualified Acton.Syntax as S
import qualified Acton.Builtin as Builtin
import Acton.Embed (pathProblem)
import qualified Acton.Names as Names
import Utils
import Debug.Trace
import System.IO.Unsafe

-- Custom error types for better structured error handling
data CustomParseError = TypeVariableNameError String  -- Name that looks like type variable
                      | EmbedAsName  -- The reserved word embed in the place of a name
                      | EmbedForm  -- The word embed before parentheses that hold other than one path in double quotes
                      | EmbedPath String  -- A path that embed cannot take, with the message of Acton.Embed.pathProblem
                      | InvalidFormatSpecifier String
                      | MissingClosingQuote String  -- String is the quote type (e.g., "\"\"\"" or "'")
                      | TooManyQuotesError String
                      | InvalidModuleStatement
                      | InvalidActorAssignmentPattern
                      | DuplicateActorAssignment String
                      | InvalidTopLevelAssignmentPattern
                      | DuplicateTopLevelAssignment String
                      | MisplacedImport
                      | CyclicTypedef [String]
                      | MixedIndentation Indentation
                      -- String interpolation errors
                      | EmptyInterpolationExpression
                      | MissingExpressionBeforeFormat
                      | UnclosedInterpolationBrace
                      | EmptyFormatSpecifierError
                      | TabInFormatSpecifier
                      | NewlineInFormatSpecifier
                      | InvalidCharInFormatSpecifier Char
                      | MissingFormatPrecisionDigits
                      -- Escape sequence errors
                      | IncompleteHexEscape String  -- String is the 1 char found
                      | OctalEscapeOutOfRange
                      | IncompleteUnicodeEscape Int Int  -- expected, found
                      | InvalidUnicodeEscape String  -- the code point, as U+XXXX
                      | NonAsciiInBytesLiteral
                      | InvalidUtf8InStrLiteral
                      | UnknownEscapeSequence
                      -- General fallback
                      | OtherError String
                      deriving (Eq, Ord, Show)

instance ShowErrorComponent CustomParseError where
  showErrorComponent (TypeVariableNameError name) = "Invalid name (reserved for type variables)"
  showErrorComponent EmbedAsName = "embed is a reserved word and cannot be a name"
  showErrorComponent EmbedForm = "embed takes one path in double quotes, as in embed(\"web/index.html\")"
  showErrorComponent (EmbedPath problem) = problem
  showErrorComponent (InvalidFormatSpecifier spec) = "Invalid format specifier" ++ if null spec then "" else ": " ++ spec
  showErrorComponent (MissingClosingQuote quote) = "missing closing " ++ quote
  showErrorComponent (TooManyQuotesError quote) = "too many quote characters"
  showErrorComponent InvalidModuleStatement =
    "Only declarations and assignments are allowed at the module top level"
  showErrorComponent InvalidActorAssignmentPattern =
    "Actor-body assignments must bind at least one name"
  showErrorComponent (DuplicateActorAssignment name) =
    "Actor-body name '" ++ name ++ "' cannot be initialized more than once"
  showErrorComponent InvalidTopLevelAssignmentPattern =
    "Module top-level assignments must bind at least one name"
  showErrorComponent (DuplicateTopLevelAssignment name) =
    "Module top-level name '" ++ name ++ "' cannot be assigned more than once"
  showErrorComponent MisplacedImport =
    "Import statements must appear at the beginning of a module, preceded only by a possible docstring"
  showErrorComponent (CyclicTypedef names) =
    "Type definitions " ++ show names ++ " are cyclically dependent"
  showErrorComponent (MixedIndentation _) = "Tabs and spaces cannot be mixed in indentation within a file"
  -- String interpolation errors
  showErrorComponent EmptyInterpolationExpression = "Empty expression in string interpolation"
  showErrorComponent MissingExpressionBeforeFormat = "Missing expression before format specifier"
  showErrorComponent UnclosedInterpolationBrace = "missing closing '}' for expression"
  showErrorComponent EmptyFormatSpecifierError = "Empty format specifier after ':'"
  showErrorComponent TabInFormatSpecifier = "Tab character not allowed in format specifier"
  showErrorComponent NewlineInFormatSpecifier = "Newline not allowed in format specifier"
  showErrorComponent (InvalidCharInFormatSpecifier c) = "Invalid character '" ++ [c] ++ "' in format specifier"
  showErrorComponent MissingFormatPrecisionDigits = "Expected digits after '.' in format specifier"
  -- Escape sequence errors
  showErrorComponent (IncompleteHexEscape n) = "\"\\x\" must be followed by two hexadecimal digits"
  showErrorComponent OctalEscapeOutOfRange = "octal escape sequence out of range"
  showErrorComponent (IncompleteUnicodeEscape expected found) =
    "Incomplete universal character name (" ++ show expected ++ " hex digits needed)"
  showErrorComponent (InvalidUnicodeEscape cp) = cp ++ " is not a valid Unicode character"
  showErrorComponent NonAsciiInBytesLiteral = "Only ASCII chars allowed in bytes literal"
  showErrorComponent InvalidUtf8InStrLiteral = "str literal is not valid UTF-8"
  showErrorComponent UnknownEscapeSequence = "unknown escape sequence in string/bytes literal"
  -- General fallback
  showErrorComponent (OtherError msg) = msg

-- Context errors -------------------------------------------------------------------------------

tr :: Show a => String -> Parser a -> Parser a
tr msg p = do
  r <-  observing p
  case r of
     Left err -> trace ("failure "++msg ++": "++show err) (parseError err)
     Right ok -> trace ("success "++msg++": "++show ok) (return ok)

makeReport ps src = errReport (map setSpan ps) src
  where setSpan (loc, msg) = (extractSrcSpan loc src, msg)

--- Main parsing and error message functions ------------------------------------------------------

parseModule :: S.ModName -> String -> String -> Maybe (Int -> Int -> IO ()) -> IO S.Module
parseModule qn fileName fileContent mReportProgress = do
    warmUpParser
    let contentWithNewline = addFinalNewline fileContent
    (is, mdoc, bodyStart) <-
      case runParser (St.evalStateT module_header_with_offset initState) fileName contentWithNewline of
        Left err -> Control.Exception.throwIO err
        Right h  -> return h
    parsed <- parseTopLevelChunks fileName contentWithNewline bodyStart mReportProgress
    let suite = regroupTopDecls (concat parsed)
    case runParser (St.evalStateT (checkModuleBindings suite) initState) fileName contentWithNewline of
      Left err -> Control.Exception.throwIO err
      Right () -> do
        reportFinalParseProgress contentWithNewline mReportProgress
        return $ S.Module qn is mdoc suite

parseModuleSerial :: S.ModName -> String -> String -> Maybe (Int -> Int -> IO ()) -> IO S.Module
parseModuleSerial qn fileName fileContent mReportProgress = do
    warmUpParser
    let contentWithNewline = addFinalNewline fileContent
    st <- parserStateWithProgress contentWithNewline mReportProgress
    case runParser (St.evalStateT file_input st) fileName contentWithNewline of
        Left err -> Control.Exception.throw err
        Right (i,mdoc,s) -> return $ S.Module qn i mdoc s

-- | Parse the text of a Build.act.  It has the syntax of a module, and an
-- attribute may also be written .*, which gives Dot with the name * at the
-- location of that one character.
parseBuildFile :: String -> IO S.Module
parseBuildFile content = do
    warmUpParser
    case runParser (St.evalStateT file_input initState { psBuildAct = True }) "Build.act" (addFinalNewline content) of
      Left err            -> Control.Exception.throwIO err
      Right (is, mdoc, s) -> return (S.Module (S.ModName []) is mdoc s)

parseModuleImports :: String -> String -> IO [S.Import]
parseModuleImports fileName fileContent = fst <$> parseModuleHeader fileName fileContent

parseModuleHeader :: String -> String -> IO ([S.Import], Maybe String)
parseModuleHeader fileName fileContent = do
    warmUpParser
    let contentWithNewline = addFinalNewline fileContent
    case runParser (St.evalStateT import_input initState) fileName contentWithNewline of
        Left err -> Control.Exception.throw err
        Right res -> return res

parseExpression :: String -> String -> IO S.Expr
parseExpression fileName fileContent = do
    warmUpParser
    let contentWithNewline = addFinalNewline fileContent
    case runParser (St.evalStateT (rhs <* sc2 <* eof) initState) fileName contentWithNewline of
        Left err -> Control.Exception.throw err
        Right res -> return res

-- | A type, as the language server reads one from a completion context.
-- Nothing when the text does not parse as a type.
parseTypeMaybe :: String -> Maybe S.Type
parseTypeMaybe raw =
    parserWarmUp `seq`
    case runParser (St.evalStateT (ttype <* eof) initState) "" raw of
        Left _ -> Nothing
        Right typ -> Just typ

addFinalNewline :: String -> String
addFinalNewline s
    | null s || last s == '\n' = s
    | otherwise = s ++ "\n"

-- parseTest file = snd (unsafePerformIO (do cont <- readFile file; parseModule (S.modName ["test"]) file cont))

parseTestStr p str = warmUpParser >>
                     case runParser (St.evalStateT p initState) "" str of
                         Left err -> putStrLn (errorBundlePretty err)
                         Right t  -> print t

extractSrcSpan :: SrcLoc -> String -> SrcSpan
extractSrcSpan loc src = parserWarmUp `seq` srcSpanAt loc src

-- | extractSrcSpan without the warm-up, for the warm-up itself.
srcSpanAt :: SrcLoc -> String -> SrcSpan
srcSpanAt NoLoc src = SpanEmpty
srcSpanAt (Loc l r) src = sp
  where Right sp = runParser (St.evalStateT (extractP l r) initState) "" src
        extractP :: Int -> Int -> Parser SrcSpan
        extractP l r = do
            setOffset l
            SourcePos f srow scol <- getSourcePos
            setOffset r
            SourcePos _ erow ecol <- getSourcePos
            if srow == erow
                then if scol == ecol
                    then return $ SpanPoint f (unPos srow) (unPos scol)
                    else return $ SpanCoLinear f (unPos srow) (unPos scol) (unPos ecol - 1)
                else return $ SpanMultiLine f (unPos srow) (unPos scol) (unPos erow) (unPos ecol - 1)


-- Parser warm-up -----------------------------------------------------------

-- Note [Parser warm-up]
-- ~~~~~~~~~~~~~~~~~~~~~
-- Most parsers in this module are CAFs whose values are functions, and they
-- are applied through GHC's generic apply code (the stg_ap_* stubs that
-- utils/genapply generates).  When R1 is an IND_STATIC, that code loads the
-- indirectee with no ordering against its earlier plain load of the info
-- pointer; the RTS's own IND_STATIC entry code has an ACQUIRE_FENCE at the
-- same point.  The first thread to evaluate a CAF claims it in lockCAF, which
-- stores the indirectee and then IND_STATIC as the info pointer.  On arm64 a
-- thread that applies the same CAF at that moment can load the new info
-- pointer together with the old indirectee, which is NULL in a static
-- closure, and then applies a NULL closure: a segfault at address 0 in
-- stg_ap_p_info, stg_ap_pppppp_info and their siblings.
--
-- The chunked parser makes this likely.  Its workers start together and
-- apply the same parser CAFs for the first time at the same moment, in the
-- first parse of a module in every process.  -fno-full-laziness keeps parser
-- subexpressions out of CAFs, but the top-level parsers and the static
-- operator tables remain CAFs.
--
-- So every parsing entry point first evaluates parserWarmUp.  On one thread,
-- it runs the parsers of those entry points, the chunked parser over a sample
-- that covers the grammar and the others over shorter texts and some parse
-- errors, which claims and evaluates the parser CAFs there.  parserWarmUp is
-- a CAF too, but it is only evaluated, never applied, and evaluation goes
-- through the fenced entry code: a thread that finds it under evaluation
-- waits on its blackhole, and afterwards sees every CAF the warm-up
-- evaluated; the chunk workers are started after it.  A parse error in the
-- sample would leave CAFs cold, so test_lib checks that the sample parses.
--
-- A failed warm-up leaves some CAFs cold but must not fail the compiler, so
-- its exception is dropped.  An exception thrown out of the evaluation of a
-- CAF is kept in it and thrown again at every later evaluation.  A cancel
-- that reached the warm-up would reach the handler as well, which throws it
-- again: every later parse in the process would be cancelled.  So the
-- warm-up runs uninterruptibly, and a cancel arrives when it ends.  GHC
-- delivers that cancel the way it delivers any asynchronous exception, which
-- suspends the CAF's evaluation instead of keeping the exception, and the
-- next thread that evaluates the CAF resumes it.

-- | Evaluated before any parse; see Note [Parser warm-up].
parserWarmUp :: ()
parserWarmUp = unsafePerformIO (Control.Exception.uninterruptibleMask_ (void (trySync runParserWarmUp)))
{-# NOINLINE parserWarmUp #-}

warmUpParser :: IO ()
warmUpParser = void (Control.Exception.evaluate parserWarmUp)

-- | The parsers of every entry point, on this thread: the chunked parser
-- over the sample, its chunks one after the other, the other entry points
-- over shorter texts, and some parse errors.  Throws when the sample does
-- not parse.
runParserWarmUp :: IO ()
runParserWarmUp = do
    let file = "parser-warm-up.act"
        parse :: NFData a => Parser a -> String -> IO a
        parse p text =
            either Control.Exception.throwIO (\r -> r <$ Control.Exception.evaluate (rnf r))
              (runParser (St.evalStateT p initState) file text)
        -- parseModule's steps, with the chunks parsed in turn on this thread
        chunked text = do
            (is, mdoc, bodyStart) <- parse module_header_with_offset text
            chunksRef <- newIORef []
            scanned <- scanTopLevelChunks text bodyStart (\chunk -> modifyIORef' chunksRef (chunk :))
            either Control.Exception.throwIO return scanned
            chunks <- reverse <$> readIORef chunksRef
            parsed <- mapM (parseTopLevelChunk file text) chunks >>= collectParsedChunks
            let suite = regroupTopDecls (concat parsed)
            parse (checkModuleBindings suite) text
            Control.Exception.evaluate (rnf (S.Module (S.modName ["warm"]) is mdoc suite))
    chunked parserWarmUpSample
    -- parseModuleSerial, whose statements are the ones the chunks parsed
    _ <- parse file_input "\"\"\"Docs.\"\"\"\nimport math\n\nanswer = 1\n\ndef get():\n    return answer\n"
    -- parseModuleHeader, parseExpression, parseTypeMaybe and extractSrcSpan
    _ <- parse import_input parserWarmUpSample
    _ <- parse (rhs <* sc2 <* eof) "[x for x in xs if x > 0], await async f(1)\n"
    _ <- parse (ttype <* eof) "dict[str, (int, ?list[A]) -> bool]"
    _ <- Control.Exception.evaluate (srcSpanAt (Loc 0 (length "\"\"\"A sample")) parserWarmUpSample)
    -- Parse errors reach parsers and exceptions of their own.
    mapM_ (trySync . chunked) parserWarmUpErrors
    mapM_ (trySync . parse file_input) parserWarmUpErrors

-- | Texts with parse errors, for the warm-up.
parserWarmUpErrors :: [String]
parserWarmUpErrors =
    [ "import\n"
    , "def f(:\n    pass\n"
    , "class Box:\npass\n"
    , "  answer = 1\n"
    , "items = (1,\n"
    , "text = f\"{\"\n"
    , "def g():\n    return 1\n      return 2\n"
    , "def h():\n    if True:\n\treturn 1\n"
    , "def k():\n    actor inner():\n        pass\n"
    , "answer = 1\nanswer = 2\n"
    , "text = \"\"\"unterminated\n"
    ]

-- | Source that covers the grammar, for the warm-up; see Note [Parser warm-up].
parserWarmUpSample :: String
parserWarmUpSample = unlines
    [ "\"\"\"A sample that exercises the grammar.\"\"\""
    , "import math"
    , "import testing as t"
    , "from a.b import c, d as e"
    , ""
    , "limit: int = 1"
    , "var_y = [1, 2.5, -3, 0x1f, 1e3, True, False, None, \"s\", 'q', b\"b\", r\"r\", rb\"x\", \"\"\"doc\"\"\"]"
    , ""
    , "def f[A(Eq), B](a: A, b: ?B, *args: (int, str), **kw: (k: int, m: str)) -> (int, str) -> bool:"
    , "    \"\"\"Docstring.\"\"\""
    , "    x = a if b is not None else a"
    , "    y = [i * 2 for i in range(10) if i % 2 == 0]"
    , "    s = {k2: v for k2, v in kw.items()}"
    , "    u = {i for i in args}"
    , "    g = lambda m, n=1: m + n"
    , "    h = lambda: None"
    , "    o = x.y?.z?.w if isinstance(x, int) else not x"
    , "    v = (1 + 2 - 3 * 4 / 5 // 6 % 7) ** 2 << 1 >> 1 & 3 | 4 ^ 5"
    , "    c = 1 < 2 <= 3 > 0 >= 0 == 0 != 1 and True or False"
    , "    c2 = a in args and a not in args and a is a and a is not b"
    , "    l = args[1:2] + args[::2] + args[1:] + args[:-1]"
    , "    m = f\"{x} and {y:>10} {{literal}} {x:.2f}\""
    , "    n = \"%d %s\" % (1, \"x\")"
    , "    d = {\"a\": 1, \"b\": 2}"
    , "    st = {1, 2}"
    , "    tp = (a=1, b=\"x\")"
    , "    esc = \"\\n\\t\\x41\\u00e5\\\\\" + tp.b"
    , "    for (k3, v3) in d.items():"
    , "        if k3 == \"a\": pass"
    , "    del l[0]"
    , "    assert x, \"message\""
    , "    x += 1"
    , "    x -= 1"
    , "    x *= 2"
    , "    x //= 2"
    , "    x |= 1"
    , "    pass"
    , "    return lambda q: q > 0"
    , ""
    , "proc def pf(x: int) -> None:"
    , "    for i in range(x):"
    , "        if i == 1:"
    , "            continue"
    , "        elif i == 2:"
    , "            break"
    , "        else:"
    , "            pass"
    , "    else:"
    , "        pass"
    , "    while x > 0:"
    , "        x -= 1"
    , "    else:"
    , "        x = 0"
    , "    try:"
    , "        raise ValueError(\"bad\")"
    , "    except ValueError as e:"
    , "        print(e)"
    , "    except Exception:"
    , "        pass"
    , "    else:"
    , "        pass"
    , "    finally:"
    , "        pass"
    , "    with open(\"x\") as fh:"
    , "        pass"
    , ""
    , "mut def mf(x: int, y: int=1) -> int: return x + y"
    , "pure def puref(x: int) -> int: return x"
    , ""
    , "class Point[T](object):"
    , "    \"\"\"A class.\"\"\""
    , "    x: T"
    , "    y: T"
    , "    @property"
    , "    norm: int"
    , "    def __init__(self, x: T, y: T) -> None:"
    , "        self.x = x"
    , "        self.y = y"
    , "    @staticmethod"
    , "    def origin() -> Point[int]:"
    , "        return Point(0, 0)"
    , ""
    , "protocol Shape:"
    , "    area : () -> float"
    , "    name : (str, ?int) -> str"
    , "    @staticmethod"
    , "    same : (Self, Self) -> bool"
    , ""
    , "extension Point[T] (Shape):"
    , "    def area(self) -> float:"
    , "        return 0.0"
    , "    def name(self, s: str, n: ?int) -> str:"
    , "        return s"
    , "    @staticmethod"
    , "    def same(a: Point[T], b: Point[T]) -> bool:"
    , "        return True"
    , ""
    , "actor Counter(env: Env, start: int):"
    , "    \"\"\"An actor.\"\"\""
    , "    var count = start"
    , "    var items: list[int] = []"
    , "    def increment(n: int) -> int:"
    , "        count += n"
    , "        return count"
    , "    action def tick() -> None:"
    , "        after 1: tick()"
    , "    action def __startup__():"
    , "        print(count)"
    , "        env.exit(0)"
    , ""
    , "actor main(env):"
    , "    c = Counter(env, 1)"
    , "    def gen():"
    , "        yield 1"
    , "    action def __startup__():"
    , "        r = c.increment(2)"
    , "        a = async c.increment(3)"
    , "        b = await async c.increment(4)"
    , "        env.exit(0)"
    , ""
    , "type Pair[A] = (A, A)"
    , "type Named = (name: str, size: int)"
    , ""
    , "def kw(x: int, y: str) -> (x: int, y: str):"
    , "    return (x=x, y=y)"
    , ""
    , "def schemed(f: (int, label: str) -> bool, g: (int, *A) -> None) -> None:"
    , "    pass"
    , ""
    , "protocol Sized[A] (Shape):"
    , "    size : () -> int"
    , "    pick : [B(Eq)] => (A, B) -> B"
    , ""
    , "extension [A(Eq)] => list[A] (Sized[A]):"
    , "    def size(self) -> int:"
    , "        return 0"
    , "    def area(self) -> float:"
    , "        return 0.0"
    , "    def name(self, s: str, n: ?int) -> str:"
    , "        return s"
    , "    def pick(self, a, b):"
    , "        return b"
    ]


-- Parser state -----------------------------------------------------------

data ParserState = ParserState
  { psContexts :: [CTX]
  , psProgress :: Maybe ParseProgressReporter
  , psIndentation :: !Indentation
  , psBuildAct :: Bool                  -- the text is a Build.act, where an attribute may be written .*
  }

data ParseProgressReporter = ParseProgressReporter
  { pprTotal :: Int
  , pprLastPercent :: IORef Int
  , pprReport :: Int -> Int -> IO ()
  }

type Parser = St.StateT ParserState (Parsec CustomParseError String)

pushCtx ctx st = st { psContexts = ctx : psContexts st }
popCtx st      = st { psContexts = tail (psContexts st) }
getCtxs        = psContexts

initState        = ParserState [] Nothing noIndentation False

parserStateWithProgress :: String -> Maybe (Int -> Int -> IO ()) -> IO ParserState
parserStateWithProgress contentWithNewline mReportProgress =
    case mReportProgress of
      Nothing -> return initState
      Just reportProgress -> do
        lastPercent <- newIORef 0
        return initState { psProgress = Just (ParseProgressReporter (length contentWithNewline) lastPercent reportProgress) }

reportFinalParseProgress :: String -> Maybe (Int -> Int -> IO ()) -> IO ()
reportFinalParseProgress contentWithNewline mReportProgress =
    case mReportProgress of
      Nothing -> return ()
      Just reportProgress ->
        let total = length contentWithNewline
        in reportProgress total total

reportParseProgress :: Parser ()
reportParseProgress = do
    st <- St.get
    case psProgress st of
      Nothing -> return ()
      Just p -> do
        off <- getOffset
        emitParseProgressUnsafe p off `seq` return ()

-- The reporter is installed only when parseModule receives one and emits
-- monotonic percent updates at successful statement/import boundaries.
emitParseProgressUnsafe :: ParseProgressReporter -> Int -> ()
emitParseProgressUnsafe p off = unsafePerformIO (emitParseProgress p off)
{-# NOINLINE emitParseProgressUnsafe #-}

emitParseProgress :: ParseProgressReporter -> Int -> IO ()
emitParseProgress p off = do
    let total = pprTotal p
        completed = max 0 (min total off)
        percent
          | total <= 0 = 100
          | otherwise = max 0 (min 100 ((completed * 100) `div` total))
    prev <- readIORef (pprLastPercent p)
    let shouldReport = percent > prev
    when shouldReport $
      writeIORef (pprLastPercent p) percent
    when shouldReport (pprReport p completed total)

-- Parser contexts ---------------------------------------------------------

data CTX = TOP | PAR | IF | SEQ | LOOP | DATA | DEF | CLASS | PROTO | EXT | ACTOR deriving (Show,Eq)

withCtx ctx = between (St.modify (pushCtx ctx)) (St.modify popCtx)

ifCtx accept ignore yes no = do
    cs <- St.gets getCtxs
    case filter (`notElem` ignore) cs of
        c:_ | c `elem` accept -> yes
        _                     -> no

ifNotCtx avoid ignore yes no = do
    cs <- St.gets getCtxs
    case filter (`notElem` ignore) cs of
        c:_ | c `elem` avoid -> no
        _  -> yes

-- onlyIn s            = fail ("statement only allowed inside " ++ s)
-- notIn s             = fail ("statement not allowed inside " ++ s)
success             = return ()

contextError                    :: ContextError -> [(SrcLoc, String)]
contextError err                = [(loc err, ctxMsg err)]

data ContextError   = OnlyTopLevel SrcLoc String
                    | OnlyInActor SrcLoc String
                    | OnlyInLoop SrcLoc String
                    | OnlyInClassProtoExt SrcLoc String
                    | OnlyInClass SrcLoc String
                    | OnlyInFunction SrcLoc String
                    | OnlyInFunctionOrActor SrcLoc String
                    | NotInClassProtoExt SrcLoc String
                    | NotInData SrcLoc String
                    deriving (Show, Eq)

instance Control.Exception.Exception ContextError

instance HasLoc ContextError where
  loc (OnlyTopLevel l _) = l
  loc (OnlyInActor l _) = l
  loc (OnlyInLoop l _) = l
  loc (OnlyInClassProtoExt l _) = l
  loc (OnlyInClass l _) = l
  loc (OnlyInFunction l _) = l
  loc (OnlyInFunctionOrActor l _) = l
  loc (NotInClassProtoExt l _) = l
  loc (NotInData l _) = l


ctxMsg (OnlyTopLevel loc str)          = str ++ " declaration only allowed on the module top level"
ctxMsg (OnlyInActor loc str)           = str ++ " statement only allowed inside an actor body"
ctxMsg (OnlyInLoop loc str)            = str ++ " statement only allowed inside a loop"
ctxMsg (OnlyInClassProtoExt loc str)   = str ++ " decoration only allowed inside a class, protocol or extension"
ctxMsg (OnlyInClass loc str)           = str ++ " decoration only allowed inside a class"
ctxMsg (OnlyInFunction loc str)        = str ++ " statement only allowed inside a function"
ctxMsg (OnlyInFunctionOrActor loc str) = str ++ " statement only allowed inside a function or actor"
ctxMsg (NotInClassProtoExt loc str)    = str ++ " statement not allowed inside a class, protocol or extension"
ctxMsg (NotInData loc str)             = str ++ " statement not allowed inside a data tree"

assertTop loc str       = ifCtx [TOP]                   []                  success (Control.Exception.throw $ OnlyTopLevel loc str)
assertActBody loc str   = ifCtx [ACTOR]                 []                  success (Control.Exception.throw $ OnlyInActor loc str)
assertLoop loc str      = ifCtx [LOOP]                  [IF,SEQ]            success (Control.Exception.throw $ OnlyInLoop loc str)
assertDecl loc str      = ifCtx [CLASS,PROTO,EXT]       []                  success (Control.Exception.throw $ OnlyInClassProtoExt loc str)
assertClass loc str     = ifCtx [CLASS]                 []                  success (Control.Exception.throw $ OnlyInClass loc str)
assertDef loc str       = ifCtx [DEF]                   [IF,SEQ,LOOP]       success (Control.Exception.throw $ OnlyInFunction loc str)
assertDefAct loc str    = ifCtx [DEF,ACTOR]             [IF,SEQ,LOOP]       success (Control.Exception.throw $ OnlyInFunctionOrActor loc str)
assertNotDecl loc str   = ifNotCtx [CLASS,PROTO,EXT]    [IF]                success (Control.Exception.throw $ NotInClassProtoExt loc str)
assertNotData loc str   = ifNotCtx [DATA]               [IF,SEQ,LOOP]       success (Control.Exception.throw $ NotInData loc str)

ifPar                   = ifCtx [PAR]                   []

--- Indentation error -------------------------------------------------------

data IndentationError  = IndentationError SrcLoc deriving (Show, Eq)

instance Control.Exception.Exception IndentationError

instance HasLoc IndentationError where
   loc (IndentationError l) = l

indentationError     :: IndentationError -> [(SrcLoc, String)]
indentationError err = [(loc err, "Too much indentation")]

-- Parser Exceptions --------------------------------------------------------

data CustomParseException = CustomParseException SrcLoc CustomParseError deriving (Show, Eq)

instance Control.Exception.Exception CustomParseException

parseException :: SrcLoc -> CustomParseError -> a
parseException loc customErr = Control.Exception.throw $ CustomParseException loc customErr

data ChunkScanError = ChunkScanError SrcLoc String deriving (Show, Eq)

instance Control.Exception.Exception ChunkScanError

--- Whitespace consumers ----------------------------------------------------

-- First structural space and tab offsets. Each chunk records its own summary;
-- merging summaries does not depend on parser state or worker completion order.
data Indentation = Indentation !(Maybe Int) !(Maybe Int) deriving (Eq, Ord, Show)

noIndentation :: Indentation
noIndentation = Indentation Nothing Nothing

mergeIndentation :: Indentation -> Indentation -> Indentation
mergeIndentation (Indentation s t) (Indentation s' t') =
    Indentation (first s s') (first t t')
  where first Nothing b = b
        first a Nothing = a
        first (Just a) (Just b) = let off = min a b in off `seq` Just off

indentationAt :: Int -> String -> Indentation
indentationAt off [] = noIndentation
indentationAt off (' ':ws) = Indentation (Just off) (((off + 1) +) <$> elemIndex '\t' ws)
indentationAt off ('\t':ws) = Indentation (((off + 1) +) <$> elemIndex ' ' ws) (Just off)
indentationAt off (_:ws) = indentationAt (off + 1) ws

checkIndentation :: Monad m => Indentation -> m ()
checkIndentation ind@(Indentation (Just s) (Just t)) =
    let off = max s t
    in parseException (Loc off (off + 1)) (MixedIndentation ind)
checkIndentation _ = return ()

-- Whitespace at structural line boundaries. Ignore blank/comment-only lines;
-- continuation whitespace and string contents never pass through this parser.
scn :: Parser ()
scn = do
    off <- getOffset
    ws <- takeWhileP Nothing (\c -> isSpace c && c /= '\n')
    next <- optional (lookAhead anySingle)
    case next of
      Just '\n' -> anySingle *> scn
      Just '#'  -> L.skipLineComment "#" *> scn
      Nothing   -> return ()
      _         -> do
        st <- St.get
        let ind = mergeIndentation (psIndentation st) (indentationAt off ws)
        checkIndentation ind
        St.put st { psIndentation = ind }

-- Whitespace consumer, which *does not* consume newlines
-- but accepts line joining.
-- This is used outside parentheses/brackets/braces
sc1 :: Parser ()
sc1 = void $ do
  sc0
  optional (char '\\' *> eol *> sc0) <?> ""
  where sc0 = L.space (void $ takeWhile1P Nothing f) lineCmnt empty
        f x = x == ' ' || x == '\t'
        lineCmnt  = L.skipLineComment "#"

-- Whitespace consumer, which *does* consume also newlines.
-- Used inside parentheses/brackets/braces
sc2 :: Parser ()
sc2 = L.space space1 (L.skipLineComment "#") empty

currSC =  ifPar sc2 sc1


--- Adding position info to a parser ------------------------------------------

-- fetching the start column of a construct
withPos :: Parser a -> Parser (Pos,a)
withPos p = do
          c <- L.indentLevel
--          SourcePos f r c <- getSourcePos
          a <- p
--          getSourcePos
          return (c,a)

-- forcing a construct to start in prescribed column
atPos :: Pos -> Parser a -> Parser a
atPos p a = do
         p2 <- L.indentLevel
         if p2==p then a else L.incorrectIndent EQ p p2

withLoc :: Parser a -> Parser (SrcLoc,a)
withLoc p = do
          off1 <- getOffset
          a  <- p
          off2 <- getOffset
          return (Loc off1 off2, a)

class AddLoc a where
  addLoc :: Parser a -> Parser a

instance AddLoc S.Import where
  addLoc p = do
         (l,stmt) <- withLoc p
         return stmt{S.iloc = l}

instance AddLoc S.Stmt where
  addLoc p = do
         (l,stmt) <- withLoc p
         return stmt{S.sloc = l}

instance AddLoc S.Decl where
  addLoc p = do
         (l,stmt) <- withLoc p
         return stmt{S.dloc = l}

instance AddLoc S.Expr where
  addLoc p = do
         (l,expr) <- withLoc p
         return expr{S.eloc = l}

instance AddLoc S.Name where
  addLoc p = do
         (l,name) <- withLoc p
         case name of
             S.Name _ n -> return (S.Name l n)
             _          -> return name

instance AddLoc S.Except where
  addLoc p = do
         (l,exc) <- withLoc p
         case exc of
           S.ExceptAll _ -> return (S.ExceptAll l)
           S.Except _ e -> return (S.Except l e)
           S.ExceptAs _ e nm -> return (S.ExceptAs l e nm)

instance AddLoc S.Sliz where
  addLoc p = do
          (l,i) <- withLoc p
          case i of
            S.Sliz _ e1 e2 e3 -> return (S.Sliz l e1 e2 e3)

instance AddLoc S.Comp where
  addLoc p = do
          (l,cmp) <- withLoc p
          case cmp of
             S.CompFor _ t e c -> return (S.CompFor l t e c)
             S.CompIf _ e c -> return (S.CompIf l e c)
             S.NoComp -> return S.NoComp

instance AddLoc S.TSchema where
  addLoc p = do
          (l, S.TSchema _ q t) <- withLoc p
          return $ S.TSchema l q t

instance AddLoc S.Type where
  addLoc p = do
          (l,ct) <- withLoc p
          return ct{S.tloc = l}

instance AddLoc S.Pattern where
  addLoc p = do
         (l,pat) <- withLoc p
         return pat{S.ploc = l}


rwordLoc :: String -> Parser SrcLoc
rwordLoc word = do
          off <- getOffset
          rword word
          return $ Loc off (off+length word)

locate (Loc l _) = setOffset l

--- Functions recognizing lexical items ----------------------------------------

lexeme:: Parser a -> Parser a
lexeme p = p <* currSC

symbol :: String -> Parser String
symbol str = lexeme (string str)

newline1 :: Parser [S.Stmt]
newline1 = const [] <$> (eol *> scn)


--- START OF STRING PARSING --------------------------------------------------------

{-

The following principles for bytes and string literals are implemented by the following parse functions and
the transformations in Acton.Normalize

Literal syntax is as in subsections 2.4.1 and 2.4.2 in the Python Language Reference, version 3.10.4,
except that only the following prefixes are allowed:
- no prefix: string literal with interpolation
- prefix 'f': string literal with interpolation. the f prefix is optional and
  has no effect, it is supported as a convenience for users coming from Python
- prefix 'r': raw string literal with no interpolation
- prefix 'b': plain bytes literal
- prefix 'rb': raw bytes literals

Thus we disallow
- upper case versions of the above prefixes (for no particular reason other than the opinion that it is not an
  unreasonable burden on the programmer to have to stick to lower case prefixes). For similar reasons we disallow
  prefix 'br' and thus just form a raw literal by prefixing a plain literal with 'r'.)
- the 'u' prefix which only exists in Python for legacy reasons.

Prefix sequences are also as in subsection 2.4.1 with the following exceptions
- unrecognized escape sequences (like \p or \z or any other sequence not listed in the table of 2.4.1)
  are disallowed (unlike Python where they are allowed but the language reference declares that they will
  become illegal in a future Python version.).
- universal character names \uxxxx and \Uxxxxxxxx are unrecognized in bytes literals.
- \x must be followed by exactly two hex digits (unlike in C). To avoid a compilation error in the
  generated C code, e.g. the string "\x12a" is changed to "\x12" "a" so that the 'a' is not interpreted by
  the C compiler as a third hexadecimal digit in the \x... sequence. Note that C allows sequences of string
  literals which are concatenated during C compilation.

-}

strings :: Parser S.Expr
strings = addLoc $
       bytesLiteral
       <|>
       utf8StrLiteral rawStringLiteral
       <|>
       utf8StrLiteral fstringLiteral  -- Explicit f"..." syntax, with interpolation
       <|>
       utf8StrLiteral stringLiteral -- "" strings - all strings support interpolation

-- | A str literal, whose text must be valid UTF-8. \xHH and octal escapes write
-- single bytes (see literalBytes), so their bytes together must form valid
-- UTF-8 characters, also across adjacent literals, which are joined first.
utf8StrLiteral :: Parser S.Expr -> Parser S.Expr
utf8StrLiteral p = do
    (loc, e) <- withLoc p
    case text e of
      Just ss | Just bs <- concat <$> mapM S.literalBytes ss, Nothing <- S.utf8Chars bs
        -> parseException loc InvalidUtf8InStrLiteral
      _ -> return e
  where text (S.Strings _ ss)                     = Just ss
        text (S.BinOp _ (S.Strings _ ss) S.Mod _) = Just ss
        text _                                    = Nothing

-- We use this `some` construct because Acton allows multiple adjacent strings
-- to be effectively concatenated together without specifying any explicit
-- operator. This is allowed in Python, and we have inherited this behavior.
-- It's weird though, so we might want to change it in the future.
-- For example, in Acton / Python, the following is valid:
--   s = "Hello, " "world!"
-- This will be parsed as a single string literal, not two separate ones.

bytesLiteral :: Parser S.Expr
bytesLiteral = S.BStrings NoLoc . concat <$> some bytesLiteralCombo

-- | b"" and rb""
bytesLiteralCombo :: Parser [String]
bytesLiteralCombo = plainbytesLiteral <|> rawbytesLiteral <?> "bytes literal"

-- | Raw string literals (r"...") that don't support interpolation
rawStringLiteral :: Parser S.Expr
rawStringLiteral = S.Strings NoLoc . concat <$> some rawstrLiteral <?> "string literal"

-- Docstrings use normal escape handling, without interpolation.
docstringLiteral :: Parser String
docstringLiteral = do
    parts <- some (plainstrLiteral <|> rawstrLiteral) <?> "docstring"
    return (cleanDocstring (unescapeString (concatMap concat parts)))

-- The line beside the opening quotes starts at a different column. Remove
-- the common margin of the remaining lines, preserving relative indentation
-- (e.g. code examples) and blank lines inside the docstring.
cleanDocstring :: String -> String
cleanDocstring input = case lines input of
    [] -> ""
    first:rest -> intercalate "\n" $ trim (dropWhile isSpace first : map dedent rest)
      where
        margin = case [length (takeWhile isSpace l) | l <- rest, not (all isSpace l)] of
            [] -> 0
            widths -> minimum widths
        dedent l | all isSpace l = ""
                 | otherwise = drop margin l
        trim = dropWhileEnd null . dropWhile null

-- Explicit f-string syntax (f"...") - kept for compatibility
-- Note: Regular strings ("...") also support interpolation via the unified parser
fstringLiteral :: Parser S.Expr
fstringLiteral = concatStringLiterals singleFstring <?> "string literal"
  where
    -- Parse a single f-string
    singleFstring =
         try (parseInterpolatedString "f\"\"\"" "\"\"\"" (parseTextPart "\"" True True))
      <|> try (parseInterpolatedString "f'''" "'''" (parseTextPart "'" True True))
      <|> try (parseInterpolatedString "f\"" "\"" (parseTextPart "\"" False False))
      <|> parseInterpolatedString "f'" "'" (parseTextPart "'" False False)

-- | Normal strings in Acton support interpolation
-- This means literal { and } must be escaped as {{ and }}
stringLiteral :: Parser S.Expr
stringLiteral = concatStringLiterals singleInterpolatedString <?> "string literal"
  where
    -- Parse a single string
    singleInterpolatedString =
         try (parseInterpolatedString "\"\"\"" "\"\"\"" (parseTextPart "\"" True True))
      <|> try (parseInterpolatedString "'''" "'''" (parseTextPart "'" True True))
      <|> try (parseInterpolatedString "\"" "\"" (parseTextPart "\"" False False))
      <|> parseInterpolatedString "'" "'" (parseTextPart "'" False False)

-- | Helper function to concatenate multiple adjacent string literals
-- Supports both regular strings and f-strings with the same logic
concatStringLiterals :: Parser S.Expr -> Parser S.Expr
concatStringLiterals singleStringParser = do
    -- Parse one or more consecutive string literals which are concatenated into a single string
    -- like: a = 'foo' 'bar' or a = f'foo' f'bar'
    parts <- some singleStringParser
    -- Combine all parts into a single expression
    case parts of
        [single] -> return single  -- Single string, return as-is
        multiple -> do
            -- Multiple strings need to be concatenated
            -- We need to combine all the format strings and collect all expressions
            let (formatParts, exprLists) = unzip $ map extractParts multiple
                combinedFormat = concat formatParts
                combinedExprs = concat exprLists

            if null combinedExprs
                then return $ S.Strings NoLoc [combinedFormat]
                else return $ S.BinOp NoLoc
                               (S.Strings NoLoc [combinedFormat])
                               S.Mod
                               (if length combinedExprs == 1
                                 then head combinedExprs
                                 else S.Tuple NoLoc (foldr S.PosArg S.PosNil combinedExprs) S.KwdNil)
  where
    -- Extract format string and expressions from each part
    extractParts :: S.Expr -> (String, [S.Expr])
    extractParts (S.Strings _ ss) = (concat ss, [])
    extractParts (S.BinOp _ (S.Strings _ [fmt]) S.Mod expr) =
        case expr of
            S.Tuple _ args _ -> (fmt, tupleToList args)
            e -> (fmt, [e])
    extractParts _ = ("", [])  -- Should not happen

    -- Convert tuple arguments to list
    tupleToList :: S.PosArg -> [S.Expr]
    tupleToList S.PosNil = []
    tupleToList (S.PosArg e rest) = e : tupleToList rest


-- | Parts of an interpolated string
data StringPart
  = TextPart String      -- ^ Regular text content
  | ExprPart S.Expr String  -- ^ Expression with format specifier
  deriving Show

-- | Convert f-string parts to a format string with specifiers
buildFormatString :: [StringPart] -> String
buildFormatString [] = ""
buildFormatString (TextPart s : rest) = s ++ buildFormatString rest
buildFormatString (ExprPart _ fmt : rest) = "%" ++ fmt ++ buildFormatString rest

-- | Parse a string with optional interpolation expressions
-- Both regular strings and f-strings support interpolation in Acton
-- i.e. "{foo}" and f"{foo}" are equivalent
parseInterpolatedString :: String -> String -> (Int -> Parser StringPart) -> Parser S.Expr
parseInterpolatedString startQuote endQuote textPartParser = lexeme $ do
  startLoc <- getOffset
  try $ string startQuote
  let startQuoteCharOffset = startLoc + (length startQuote - length endQuote)
  let stringPart = choice [
          -- Escaped braces - handle these BEFORE expression parsing
          try (string "{{" >> return (TextPart "{")),
          try (string "}}" >> return (TextPart "}")),
          -- Expression parts (now without the notFollowedBy check)
          try exprPart,
          -- Regular text
          textPartParser startQuoteCharOffset
        ]
  parts <- many stringPart
  string endQuote <|> do
    -- If we couldn't parse the closing quote, check why
    currentPos <- getOffset
    nextChar <- lookAhead (optional anySingle)
    let isMultiline = length endQuote == 3  -- Triple quotes indicate multiline strings
    case nextChar of
      Nothing ->
        if isMultiline
        then parseException (Loc (startLoc - length startQuote) startLoc) $ MissingClosingQuote endQuote
        else fail $ "string at position " ++ show startLoc ++ " is not closed"
      _ -> fail $ "missing closing " ++ endQuote

  -- Check if we found any expressions
  let exprs = [e | ExprPart e _ <- parts]

  if null exprs
    then do
      -- No expressions found, create a regular string
      let textContent = concat [s | TextPart s <- parts]
      -- Apply hex splitting to handle cases like "\x48ello" -> ["\x48", "ello"]
      return $ S.Strings NoLoc (hexSplitString textContent)
    else do
      -- Found expressions, create interpolated string format
      let formatStr = buildFormatString parts
          result = S.BinOp NoLoc
                    (S.Strings NoLoc [formatStr])
                    S.Mod
                    (if length exprs == 1
                      then head exprs
                      else S.Tuple NoLoc (foldr S.PosArg S.PosNil exprs) S.KwdNil)
      return result

-- | Create a text part parser for given quote style
parseTextPart :: String -> Bool -> Bool -> Int -> Parser StringPart
parseTextPart quoteStr isTriple handleNewlines startOfString = do
  chunks <- some $ choice [
      -- Use existing escape sequence parsers with better error handling
      try (char '\\' >> choice [
          -- Escaped quotes - handle quote-specific escaping
          try (string quoteStr >> return quoteStr),

          -- Use existing escape parsers for consistency and better error messages
          try hexEscape,
          try univ1Escape,
          try univ2Escape,
          try octEscape,
          try singleCharEscape,
          try newlineEscape,

          -- Handle unknown escape sequences with proper error
          anyC >>= \c -> unknownEscape (return c)
        ]),

      -- Handle newlines in triple-quoted strings
      if handleNewlines
        then try (string "\n" >> return "\\n")
        else empty,

      -- Handle quotes in triple-quoted strings
      if isTriple
        then try (do
                -- When we see a quote char, check if it's part of closing sequence
                c <- char (head quoteStr)
                quotes <- lookAhead $ many (char (head quoteStr))
                let totalQuotes = 1 + length quotes
                case totalQuotes of
                  -- 1-2 quotes: always consume as content
                  1 -> return [c]
                  2 -> char (head quoteStr) >> return [c, head quoteStr]
                  -- 3 quotes exactly: this is the closing sequence, stop
                  3 -> empty
                  -- 4 quotes: consume 1, leave 3 for closing
                  4 -> return [c]
                  -- 5 quotes: consume 2, leave 3 for closing
                  5 -> char (head quoteStr) >> return [c, head quoteStr]
                  -- 6+ quotes: this is an error
                  _ -> do
                    curPos <- getOffset
                    let startPos = curPos - 1
                        endPos   = startPos + totalQuotes
                    parseException (Loc (startPos) endPos) (TooManyQuotesError quoteStr)
                    )
        else empty,

      -- Any other character not in braces or quotes
      if not isTriple
        then do
          -- Check for newline in single-line string
          nextChar <- lookAhead (optional (char '\n'))
          case nextChar of
            Just _ -> do
              pos <- getOffset
              parseException (Loc startOfString pos) $ MissingClosingQuote quoteStr
            Nothing -> do
              (loc, c) <- withLoc $ noneOf ("{}" ++ quoteStr ++ "\n")
              return [c]
        else
          (:[]) <$> noneOf ("{}" ++ quoteStr)
    ]

  -- Concatenate chunks
  return (TextPart (concat chunks))


-- | Parse an expression in braces with optional format specifier
exprPart :: Parser StringPart
exprPart = do
    openLoc <- getOffset
    char '{'
    -- Allow for spaces around the expression
    many (char ' ')

    -- Check for empty expression or immediate colon
    closeLoc <- getOffset
    nextChar <- lookAhead (optional (oneOf "}:"))
    case nextChar of
        Just '}' -> parseException (Loc closeLoc closeLoc) EmptyInterpolationExpression
        Just ':' -> parseException (Loc closeLoc closeLoc) MissingExpressionBeforeFormat
        _ -> return ()

    -- Parse the expression - now allowing interpolated strings since f-prefix is optional
    parsedExpr <- expr <?> "expression"

    -- Allow spaces before format specifier or closing brace
    many (char ' ')

    -- Check for optional format specifier
    formatInfo <- (char ':' *> formatSpec) <|> do
        closeBraceLoc <- getOffset
        char '}' <|> parseException (Loc (openLoc + 1) (closeBraceLoc)) UnclosedInterpolationBrace
        return ("s", False, Nothing, Nothing, False, Nothing)

    let (fmt, isZeroPad, precisionInfo, typeSpecInfo, isCenterAlign, widthInfo) = formatInfo

    -- Apply formatting logic
    finalExpr <-
        if isCenterAlign && widthInfo /= Nothing
        then do
            -- Handle center alignment by using str.center() method
            let widthExpr = case widthInfo of
                                Just w -> S.Int NoLoc (read w) w
                                Nothing -> S.Int NoLoc 0 "0"
                -- First convert the expression to a string
                strExpr = interpolatedStr parsedExpr
                -- Then call the center method on the string
                centerMethod = S.Dot NoLoc strExpr (S.name "center")
                -- Call center(width)
                centeredExpr = S.Call NoLoc centerMethod (S.PosArg widthExpr S.PosNil) S.KwdNil
            return centeredExpr
        -- Handle float format specifiers directly
        else if isZeroPad || (precisionInfo /= Nothing)
        then
            -- For formatting with a type specifier (like .2f), pass the raw expression
            -- This allows printf to apply the format directly to the value
            return parsedExpr
        -- For normal formatting, convert to str
        else return $ interpolatedStr parsedExpr

    return $ ExprPart finalExpr fmt

-- | The str of an interpolated expression: Show's __str__, which gives a str
-- itself, where str(e) would copy a slice that shares another str's bytes
-- before the formatter copies it again
interpolatedStr :: S.Expr -> S.Expr
interpolatedStr e = S.Call NoLoc (S.Dot NoLoc (S.Var NoLoc (S.NoQ (S.name "Show"))) (S.name "__str__")) (S.PosArg e S.PosNil) S.KwdNil

-- | Parse format specifier after the colon (colon is already consumed)
formatSpec :: Parser (String, Bool, Maybe String, Maybe Char, Bool, Maybe String)  -- Returns (format, isZeroPadded, precision, typeSpec, isCenterAlign, width)
formatSpec = do
    specLoc <- getOffset
    -- Allow spaces at the beginning
    many (char ' ')

    -- Check if there's any content before trying to parse
    beforeParseLoc <- getOffset
    nextChar <- lookAhead (optional anySingle)
    case nextChar of
        Just '}' -> parseException (Loc specLoc beforeParseLoc) EmptyFormatSpecifierError
        _ -> return ()

    -- Try to parse fill character and alignment
    -- First, check if we have an invalid character at the start
    firstChar <- lookAhead (optional anySingle)
    _ <- case firstChar of
        Just c | c `notElem` "<>^+-#0123456789.} " && c /= '\t' && c /= '\n' -> do
            -- Check if this might be a fill character followed by alignment
            secondChar <- lookAhead (optional (anySingle >> anySingle))
            case secondChar of
                Just a | a `elem` "<>^" -> return ()  -- Valid fill+align pattern
                _ -> do
                    -- Record position before consuming
                    badCharPos <- getOffset
                    -- Consume the character to advance position
                    _ <- anySingle
                    parseException (Loc badCharPos (badCharPos + 1)) $
                         InvalidCharInFormatSpecifier c
        Just '\t' -> do
            tabPos <- getOffset
            _ <- anySingle
            parseException (Loc tabPos (tabPos + 1)) TabInFormatSpecifier
        Just '\n' -> do
            nlPos <- getOffset
            _ <- anySingle
            parseException (Loc nlPos (nlPos + 1)) NewlineInFormatSpecifier
        _ -> return ()

    mbFillAlign <- optional $ try (do
        -- Try to parse fill + alignment (strict validation)
        try (do
            f <- anySingle
            a <- oneOf "<>^" <?> "alignment character (<, >, or ^)"
            return (f, Just a)
          ) <|> do
            a <- oneOf "<>^" <?> "alignment character (<, >, or ^)"
            return (' ', Just a)
      )

    let (fill, align) = fromMaybe (' ', Nothing) mbFillAlign

    -- Optional sign
    _sign <- optional $ oneOf "+-"

    -- Optional # (alternate form)
    _alternate <- optional $ char '#'

    -- Optional zero padding (0 flag)
    zeroPad <- optional $ char '0'

    -- Optional width
    width <- optional $ some digitChar

    -- Optional precision
    precision <- optional $ do
        char '.'
        digitLoc <- getOffset
        digits <- optional $ some digitChar
        case digits of
            Nothing -> parseException (Loc digitLoc digitLoc) MissingFormatPrecisionDigits
            Just d -> return d

    -- Optional type specifier
    typeLoc <- getOffset
    typeSpec <- optional (oneOf "fdeEgGnoxX%bos" <?> "type specifier")

    -- Allow spaces before closing brace
    many (char ' ')

    -- Check for any remaining invalid characters
    invalidCharLoc <- getOffset
    invalidChar <- lookAhead (optional (noneOf "}"))
    case invalidChar of
        Just c ->
            if c == '\t'
            then parseException (Loc invalidCharLoc invalidCharLoc) TabInFormatSpecifier
            else if c == '\n'
            then parseException (Loc invalidCharLoc invalidCharLoc) NewlineInFormatSpecifier
            else parseException (Loc invalidCharLoc invalidCharLoc) $ InvalidCharInFormatSpecifier c
        Nothing -> return ()

    -- Check if we parsed nothing meaningful (this should be rare now)
    endLoc <- getOffset
    when (align == Nothing && _sign == Nothing && zeroPad == Nothing &&
          width == Nothing && precision == Nothing && typeSpec == Nothing &&
          beforeParseLoc == endLoc) $
        parseException (Loc specLoc endLoc) $ InvalidFormatSpecifier ""

    -- Consume the closing brace
    char '}' <?> "closing brace '}' after format specifier"

    -- Determine various format properties
    let isZeroPadding = zeroPad == Just '0' && width /= Nothing
        isCenterAlign = align == Just '^'

    -- Convert to printf format
    let fmt = case (precision, typeSpec) of
            -- Float with precision and width (e.g., 10.2f becomes %10.2f for printf)
            (Just p, Just 'f') -> case (zeroPad, width) of
                (Just '0', Just w) -> "0" ++ w ++ "." ++ p ++ "f"  -- Zero-padded float
                (_, Just w) -> w ++ "." ++ p ++ "f"               -- Regular float with width
                (_, Nothing) -> "." ++ p ++ "f"                   -- Just precision, no width
            -- Default to float if precision specified but no type
            (Just p, _) -> case (zeroPad, width) of
                (Just '0', Just w) -> "0" ++ w ++ "." ++ p ++ "f"
                (_, Just w) -> w ++ "." ++ p ++ "f"
                (_, Nothing) -> "." ++ p ++ "f"
            -- Float without precision
            (Nothing, Just 'f') -> "f"
            -- Other formats based on alignment and width
            (Nothing, _) -> case (zeroPad, align, width) of
                -- Zero padding with width (for numbers) - use integer format
                (Just '0', _, Just w) -> "0" ++ w ++ "d"
                -- Left-aligned with width
                (_, Just '<', Just w) -> "-" ++ w ++ "s"
                -- Right-aligned with width
                (_, Just '>', Just w) -> w ++ "s"
                -- Center-aligned with width
                (_, Just '^', Just w) -> "s"  -- Width handled separately in expr processing
                -- Just width, no alignment
                (_, Nothing, Just w) -> w ++ "s"
                -- Default case
                _ -> "s"

    return (fmt, isZeroPadding, precision, typeSpec, isCenterAlign, width)

-- Split string when hex escape is followed by hex digit (to prevent C compiler issues)
-- Only splits if the string contains actual hex escapes (not literal \x patterns)
hexSplitString :: String -> [String]
hexSplitString "" = [""]
hexSplitString s
  | hasActualHexEscapes s = filter (not . null) $ reverse $ map reverse $ process s [] []
  | otherwise = [s]  -- No splitting needed for raw strings or strings without hex escapes
  where
    -- Check if string has actual hex escapes (single backslash followed by x and hex digits)
    -- Raw strings produce \\x patterns (double backslashes) which should NOT be split
    hasActualHexEscapes [] = False
    hasActualHexEscapes ('\\':'\\':'x':rest) = hasActualHexEscapes rest  -- Skip \\x pattern (raw string)
    hasActualHexEscapes ('\\':'x':h1:h2:rest)
      | isHex h1 && isHex h2 = True
      | otherwise = hasActualHexEscapes rest
    hasActualHexEscapes (_:rest) = hasActualHexEscapes rest

    process [] acc chunks = acc : chunks
    process ('\\':'x':h1:h2:rest) acc chunks
      | isHex h1 && isHex h2 && (not (null rest) && isHex (head rest)) =
          -- Next char is hex, split here - complete current chunk with hex escape
          let completedChunk = h2:h1:'x':'\\':acc
          in process rest [] (completedChunk : chunks)
      | isHex h1 && isHex h2 =
          -- Valid hex escape, continue accumulating
          process rest (h2:h1:'x':'\\':acc) chunks
      | otherwise =
          -- Invalid hex escape, keep as-is
          process (h1:h2:rest) ('x':'\\':acc) chunks
    process (c:cs) acc chunks = process cs (c:acc) chunks
    isHex c = c `elem` "0123456789abcdefABCDEF"


newlineEscape =  "" <$ newline
singleCharEscape =  (\c -> '\\':c:[]) <$> (oneOf ("\'\"\\abfnrtv"))
hexEscape = do
      char 'x'
      (loc,cs) <- withLoc (count' 0 2 hexDigitChar)
      if length cs == 2
       then return ("\\x" ++ cs)
       else parseException loc $ IncompleteHexEscape cs
-- Kept as three digits, so that when adjacent literals are joined a digit
-- following "\0" cannot become part of the escape.
octEscape = do
       (loc,cs) <- withLoc (count' 1 3 octDigitChar)
       if length cs == 3 && head cs > '3'
          then  parseException loc OctalEscapeOutOfRange
          else return ("\\" ++ replicate (3 - length cs) '0' ++ cs)
univ1Escape = univEscape 'u' 4
univ2Escape = univEscape 'U' 8
univEscape c n = do
      char c
      (loc,cs) <- withLoc (count' 0 n hexDigitChar)
      let value = fst (head (readHex cs))
          hex   = map toUpper (showHex value "")
      if length cs < n
        then parseException loc $ IncompleteUnicodeEscape n (length cs)
        else if S.isScalarValue value
          then return ('\\' : c : cs)
          else parseException loc $ InvalidUnicodeEscape ("U+" ++ replicate (4 - length hex) '0' ++ hex)

asciiC   = do
      (loc,c) <- withLoc anySingle
      if c == '\n'
         then parseException loc (MissingClosingQuote "\"")
         else if isAscii c
              then return [c]
              else parseException loc NonAsciiInBytesLiteral

anyC  = do
      (loc,c) <- withLoc anySingle
      if c == '\n'
         then parseException loc (MissingClosingQuote "\"")
         else return [c]

unknownEscape charParser = do
         (loc,c) <- withLoc charParser
         parseException loc UnknownEscapeSequence

plainLiteral charParser prefix tailEscapes = stringTempl "\"\"\"" longItem esc prefix
                                          <|> stringTempl "'''" longItem esc prefix
                                          <|> stringTempl "\"" charParser esc prefix
                                          <|> stringTempl "'" charParser esc prefix
    where longItem = ("\\n" <$ newline) <|> charParser  -- newlines allowed in triple-quoted literals
          esc =  newlineEscape <|> singleCharEscape <|> hexEscape <|> octEscape <|> tailEscapes

plainbytesLiteral = plainLiteral asciiC "b" (unknownEscape asciiC)

plainstrLiteral = plainLiteral anyC "" ( univ1Escape <|> univ2Escape <|> unknownEscape anyC)

rawLiteral charParser prefix = stringTempl "\"\"\"" longItem esc prefix
              <|> stringTempl "'''" longItem esc prefix
              <|> stringTempl "\"" charParser esc prefix
              <|> stringTempl "'"  charParser  esc prefix
   where longItem =  ("\\n" <$ newline) <|> charParser
         esc = newlineEscapeRaw <|> singleCharEscapeRaw <|> generalEscapeRaw
         newlineEscapeRaw = "\\\\\\n" <$ newline
         singleCharEscapeRaw = (\c -> "\\\\\\" ++ [c]) <$> (oneOf ("\'\""))
         generalEscapeRaw = return "\\\\"

rawbytesLiteral = rawLiteral asciiC "rb"

rawstrLiteral = rawLiteral ((:[]) <$> anySingle) "r"

stringTempl :: String -> Parser String -> Parser String -> String -> Parser [String]
stringTempl q single esc prefix = do
    startLoc <- getOffset
    _ <- string (prefix++q)
    -- For single-quoted strings, guard against newline before closing quote
    let startQuoteOffset = startLoc + length prefix
        guardedSingle = if length q == 1
                        then do
                          -- If the next char is a newline, treat as unclosed string
                          mb <- lookAhead (optional anySingle)
                          case mb of
                            Just '\n' -> do
                              pos <- getOffset
                              parseException (Loc startQuoteOffset pos) (MissingClosingQuote q)
                            _ -> single
                        else single
    content <- manyTillEsc guardedSingle esc (string q <?> closingQuoteError startLoc q)
    currSC  -- Apply lexeme whitespace consumption
    return $ hexSplitString . concat $ content
  where
    closingQuoteError startLoc quote
      | quote `elem` ["\"\"\"", "'''"] = "closing triple quote " ++ quote ++ " for string starting at position " ++ show startLoc
      | otherwise = "closing quote " ++ quote ++ " for string"

manyTillEsc, someTillEsc :: Parser String -> Parser String -> Parser String -> Parser [String]
manyTillEsc p esc end =  (const [] <$> end) <|> (someTillEsc p esc end)

someTillEsc p esc end = do
    a <- (char '\\' *> esc) <|> p
    b <- manyTillEsc p esc end
    return $ a : b

--- END OF STRING PARSING --------------------------------------------------------

-- Reserved words, other symbols and names ----------------------------------------------------------

rword :: String -> Parser ()
rword w = (lexeme . try) (string w *> notFollowedBy (alphaNumChar <|> char '_'))

comma     = symbol "," <?> "comma"
colon     = symbol ":"
semicolon = symbol ";"
equals    = (lexeme . try) (string "=" <* notFollowedBy (oneOf "=>"))    -- not the start of "==" or "=>"
star      = symbol "*"
starstar  = symbol "**"
dot       = symbol "."
arrow     = symbol "->"
fatarrow  = symbol "=>"
qmark     = symbol "?"
vbar      = symbol "|"

-- Parser for operator that is a prefix of another operator
-- Slightly hackish; depends on the (presently true) fact that chars in argument to oneOf are
-- the only chars that can follow directly after the prefix operator in a longer operator name.
opPref :: String -> Parser String
opPref op = (lexeme . try) (string op <* notFollowedBy (oneOf "<>=/*"))

singleStar = (lexeme . try) (char '*' <* notFollowedBy (char '*'))

identifier :: Parser String
identifier = (lexeme . try) $ do
    off <- getOffset
    c <-  satisfy (\c -> isAlpha c || c=='_') <?> "identifier"
    cs <- hidden (takeWhileP Nothing (\c -> isAlphaNum c || c=='_'))
    let x = c:cs
    -- embed is read as a name, and the error is kept with the parse state. An
    -- alternative of the grammar that fails takes the error back with it, and
    -- a parse that keeps the name reports it. Each other reserved word fails
    -- here, on the way to its own statement or expression.
    if x == "embed"
      then x <$ registerParseError (FancyError off (Set.fromList [ErrorCustom EmbedAsName]))
      else if S.isKeyword x
        then parseError (TrivialError off (Just (Tokens (N.fromList x))) (Set.fromList [Label (N.fromList "identifier")]))
        else return x

name, escname, tvarname :: Parser S.Name
name = do off <- getOffset
          x <- identifier
          if isUpper (head x) && all isDigit (tail x)
            then parseError (FancyError off (Set.fromList [ErrorCustom (TypeVariableNameError x)]))
            else return $ S.Name (Loc off (off+length x)) (S.packText x)

escname = name <|> addLoc (S.Name NoLoc . S.packText . head <$> plainstrLiteral)  -- Assumes an escname cannot contain hex escape sequences

tvarname = do off <- getOffset
              x <- identifier
              if isUpper (head x) && all isDigit (tail x)
               then return $ S.Name (Loc off (off+length x)) (S.packText x)
               else parseError (TrivialError off (Just (Tokens (N.fromList x))) (Set.fromList [Label (N.fromList ("type variable (upper case letter optionally followed by digits)"))]))

module_name :: Parser S.ModName
module_name = do
  n <- name
  ns <- many (dot *> escname)
  return $ S.ModName (n:ns)

qual_name :: Parser S.QName
qual_name = do
  n <- name
  ns <- many (dot *> escname)
  case n:ns of
    [n] -> return $ S.NoQ n
    ns' -> return $ S.QName (S.ModName (init ns')) (last ns')


-- recognizers for numbers are used directly in function atom below.

--- Helper functions for parenthesised forms -----------------------------------

parens, brackets, braces :: Parser a -> Parser a
parens p = withCtx PAR (L.symbol sc2 "(" *> p <* (char ')' <?> "closing ')'")) <* currSC

brackets p = withCtx PAR (L.symbol sc2 "[" *> p <* (char ']' <?> "closing ']'")) <* currSC

braces p = withCtx PAR (L.symbol sc2 "{" *> p <* (char '}' <?> "closing '}'")) <* currSC

--- Top-level parsers ------------------------------------------------------------

file_input :: Parser ([S.Import], Maybe String, S.Suite)
file_input = do
    (is, mbDocstring) <- import_input
    s <- regroupTopDecls <$> withCtx TOP top_suite
    checkModuleBindings s
    eof
    return (is, mbDocstring, s)

import_input :: Parser ([S.Import], Maybe String)
import_input = do
    (is, mbDocstring, _) <- module_header_with_offset
    return (is, mbDocstring)

module_header_with_offset :: Parser ([S.Import], Maybe String, Int)
module_header_with_offset = scn *> do
    mbDocstring <- optional (try (L.nonIndented scn docstringLiteral <* eol <* scn))
    is <- imports
    off <- getOffset
    return (is, mbDocstring, off)

imports :: Parser [S.Import]
imports = S.withTestRunner <$> many (L.nonIndented scn import_stmt <* eol <* scn <* reportParseProgress)

top_suite :: Parser S.Suite
top_suite = concat <$> (many (L.nonIndented scn (module_stmt <* reportParseProgress) <|> (newline1 <* reportParseProgress)))

-- These are binding/dependency checks, not a statement-shape whitelist.
-- module_stmt defines the module grammar for both parser entry points.
checkModuleBindings :: S.Suite -> Parser ()
checkModuleBindings ss = do
    checkBindingNames InvalidTopLevelAssignmentPattern DuplicateTopLevelAssignment
      [pats | S.Assign _ pats _ <- ss]
    forM_ [ds | S.Decl _ ds <- ss] $ \ds -> do
      let cycles = [map S.dname ds | CyclicSCC ds <- stronglyConnComp
                     [(d, S.dname d, Names.free d) | d@S.Typedef{} <- ds]]
      unless (null cycles) $ parseException (loc ds) (CyclicTypedef $ map S.nstr $ head cycles)

checkActorBindings :: S.Suite -> Parser ()
checkActorBindings ss = checkBindingNames InvalidActorAssignmentPattern DuplicateActorAssignment
    (concatMap bindings ss)
  where
    bindings (S.Assign _ pats _) = [pats]
    bindings (S.VarAssign _ pats _) = [pats]
    bindings _ = []

checkBindingNames :: CustomParseError -> (String -> CustomParseError) -> [[S.Pattern]] -> Parser ()
checkBindingNames empty duplicate = foldM_ addAssignment Set.empty
  where
    addAssignment seen pats
      | null names = parseException (loc pats) empty
      | otherwise = foldM addName seen names
      where names = Names.bound pats
    addName seen n
      | n `Set.member` seen = parseException (loc n) (duplicate $ S.nstr n)
      | otherwise = return $ Set.insert n seen

data SourceSpan = SourceSpan !Int !Int deriving (Eq, Show)

data TopLevelChunk = TopLevelChunk
  { chunkSpan  :: !SourceSpan
  , chunkInput :: String
  , chunkLine  :: !Int
  } deriving (Eq, Show)

data ScanMode = ScanString
  { scanQuote       :: Char
  , scanTriple      :: Bool
  , scanInterpolate :: Bool
  , scanInterpDepth :: Int
  } deriving (Eq, Show)

data ChunkScanState = ChunkScanState
  { scanActiveStart :: Maybe Int
  , scanActiveInput :: Maybe String
  , scanActiveLine  :: Maybe Int
  , scanDepth       :: Int
  , scanModes       :: [ScanMode]
  , scanAtLineStart :: Bool
  , scanLine        :: Int
  , scanContinued   :: Bool
  , scanBackslash   :: Bool
  , scanPrev1       :: Maybe Char
  , scanPrev2       :: Maybe Char
  , scanDecorator   :: Bool
  } deriving (Eq, Show)

scanTopLevelChunks :: String -> Int -> (TopLevelChunk -> IO ()) -> IO (Either ChunkScanError ())
scanTopLevelChunks src start emit
  | start < 0 || start > length src = return (Left (ChunkScanError NoLoc "invalid module body offset"))
  | otherwise = go start (drop start src) initScan
  where
    initScan = ChunkScanState
      { scanActiveStart = Nothing
      , scanActiveInput = Nothing
      , scanActiveLine = Nothing
      , scanDepth = 0
      , scanModes = []
      , scanAtLineStart = start == 0 || charBefore start == Just '\n'
      , scanLine = startLine
      , scanContinued = False
      , scanBackslash = False
      , scanPrev1 = charBefore start
      , scanPrev2 = if start >= 2 then Just (src !! (start - 2)) else Nothing
      , scanDecorator = False
      }

    charBefore 0 = Nothing
    charBefore n = Just (src !! (n - 1))

    startLine = 1 + length (filter (== '\n') (take start src))

    go i [] st = do
      emitOpenChunk i st
      return (Right ())
    -- A decorator line and the statement it decorates are one chunk
    go i xs@(c:_) st
      | startsBoundary c st =
          let st' = st { scanDecorator = c == '@' }
          in if scanDecorator st
               then scanCode i xs st'
               else openChunk i xs st' >>= scanCode i xs
      | scanActiveStart st == Nothing
        && null (scanModes st)
        && scanDepth st == 0
        && not (isTriviaStart c) =
          return (Left (ChunkScanError (Loc i (i + 1)) "non-top-level text before first chunk"))
      | otherwise =
          scanStep i xs st

    startsBoundary c st =
      scanAtLineStart st &&
      not (scanContinued st) &&
      scanDepth st == 0 &&
      null (scanModes st) &&
      not (isTriviaStart c)

    isTriviaStart c = c == '\n' || c == '\r' || c == ' ' || c == '\t' || c == '#'

    openChunk i xs st = do
      emitOpenChunk i st
      return st
        { scanActiveStart = Just i
        , scanActiveInput = Just xs
        , scanActiveLine = Just (scanLine st)
        }

    emitOpenChunk i st =
      case scanActiveStart st of
        Just s
          | s < i ->
              emit (TopLevelChunk (SourceSpan s i)
                                    (fromMaybe [] (scanActiveInput st))
                                    (fromMaybe (scanLine st) (scanActiveLine st)))
        _ -> return ()

    scanStep i xs st =
      case scanModes st of
        [] -> scanCode i xs st
        _  -> scanString i xs st

    scanCode i xs@(c:_) st
      | c == '#' =
          skipComment i xs st { scanBackslash = False }
      | Just (mode, qlen) <- stringStartMode xs st =
          let (_, rest, st') = consumeMany False qlen i xs st
          in go (i + qlen) rest st' { scanModes = mode : scanModes st', scanBackslash = False }
      | c `elem` "([{" =
          let (_, rest, st') = consumeMany True 1 i xs st { scanDepth = scanDepth st + 1 }
          in go (i + 1) rest st'
      | c `elem` ")]}" =
          let depth' = max 0 (scanDepth st - 1)
              (_, rest, st') = consumeMany True 1 i xs st { scanDepth = depth' }
          in go (i + 1) rest st'
      | otherwise =
          let (_, rest, st') = consumeMany True 1 i xs st
          in go (i + 1) rest st'

    scanString i [] st = go i [] st
    scanString i xs@(c:_) st =
      case scanModes st of
        [] -> scanCode i xs st
        mode:rest
          | scanInterpDepth mode == 0 -> scanStringText i xs mode rest st
          | otherwise                 -> scanInterpolation i xs mode rest st

    scanStringText i xs@(c:_) mode rest st
      | c == '\\' =
          let n = case xs of
                _:_:_ -> 2
                _     -> 1
              (_, xs', st') = consumeMany False n i xs st
          in go (i + n) xs' st'
      | scanInterpolate mode && startsWith "{{" xs =
          let (_, xs', st') = consumeMany False 2 i xs st
          in go (i + 2) xs' st'
      | scanInterpolate mode && startsWith "}}" xs =
          let (_, xs', st') = consumeMany False 2 i xs st
          in go (i + 2) xs' st'
      | scanInterpolate mode && c == '{' =
          let mode' = mode { scanInterpDepth = 1 }
              (_, xs', st') = consumeMany False 1 i xs st { scanModes = mode' : rest }
          in go (i + 1) xs' st'
      | Just n <- tripleInterpolatedQuoteText xs mode =
          let (_, xs', st') = consumeMany False n i xs st
          in go (i + n) xs' st'
      | closesString xs mode =
          let n = if scanTriple mode then 3 else 1
              (_, xs', st') = consumeMany False n i xs st { scanModes = rest }
          in go (i + n) xs' st'
      | otherwise =
          let (_, xs', st') = consumeMany False 1 i xs st
          in go (i + 1) xs' st'

    scanInterpolation i xs@(c:_) mode rest st
      | c == '#' =
          skipComment i xs st
      | Just (nested, qlen) <- stringStartMode xs st =
          let (_, xs', st') = consumeMany False qlen i xs st
          in go (i + qlen) xs' st' { scanModes = nested : scanModes st' }
      | c == '{' =
          let mode' = mode { scanInterpDepth = scanInterpDepth mode + 1 }
              (_, xs', st') = consumeMany False 1 i xs st { scanModes = mode' : rest }
          in go (i + 1) xs' st'
      | c == '}' =
          let depth' = scanInterpDepth mode - 1
              modes' = if depth' == 0 then mode { scanInterpDepth = 0 } : rest
                                      else mode { scanInterpDepth = depth' } : rest
              (_, xs', st') = consumeMany False 1 i xs st { scanModes = modes' }
          in go (i + 1) xs' st'
      | otherwise =
          let (_, xs', st') = consumeMany False 1 i xs st
          in go (i + 1) xs' st'

    stringStartMode xs@(q:_) st
      | q == '"' || q == '\'' =
          let triple = startsWith [q, q, q] xs
              raw = scanPrev1 st == Just 'r' ||
                    (scanPrev2 st == Just 'r' && scanPrev1 st == Just 'b')
              bytes = scanPrev1 st == Just 'b' ||
                      (scanPrev2 st == Just 'r' && scanPrev1 st == Just 'b')
              interpolate = not raw && not bytes
              qlen = if triple then 3 else 1
          in Just (ScanString q triple interpolate 0, qlen)
      | otherwise = Nothing
    stringStartMode [] _ = Nothing

    closesString xs mode
      | scanTriple mode = startsWith (replicate 3 (scanQuote mode)) xs
      | otherwise = case xs of
          c:_ -> c == scanQuote mode
          []  -> False

    tripleInterpolatedQuoteText xs mode
      | scanTriple mode && scanInterpolate mode =
          case quoteRunLength (scanQuote mode) xs of
            4 -> Just 1
            5 -> Just 2
            _ -> Nothing
      | otherwise = Nothing

    quoteRunLength q = length . takeWhile (== q)

    startsWith prefix xs = prefix `isPrefixOf` xs

    skipComment i [] st = go i [] st
    skipComment i xs@(c:_) st
      | c == '\n' =
          let (_, xs', st') = consumeMany False 1 i xs st
          in go (i + 1) xs' st'
      | otherwise =
          let (_, xs', st') = consumeMany False 1 i xs st
          in skipComment (i + 1) xs' st'

    consumeMany _ 0 i xs st = (i, xs, st)
    consumeMany track n i (c:cs) st =
      let st' = advance track c st
      in consumeMany track (n - 1) (i + 1) cs st'
    consumeMany _ _ i [] st = (i, [], st)

    advance track c st =
      let stPrev = st { scanPrev2 = scanPrev1 st, scanPrev1 = Just c }
      in if c == '\n'
           then stPrev
             { scanAtLineStart = True
             , scanLine = scanLine st + 1
             , scanContinued = scanBackslash st
             , scanBackslash = False
             }
           else stPrev
             { scanAtLineStart = False
             , scanContinued = False
             , scanBackslash =
                 if track && c /= ' ' && c /= '\t' && c /= '\r'
                   then c == '\\'
                   else scanBackslash st
             }

parseTopLevelChunk :: String -> String -> TopLevelChunk -> IO (Either Control.Exception.SomeException ([S.Stmt], Indentation))
parseTopLevelChunk fileName fileContent chunk = trySync $ do
  parsed <- Control.Exception.evaluate $
    runParser (St.runStateT (top_chunk_input fileName chunk) initState) fileName fileContent
  case parsed of
    Left bundle -> Control.Exception.throwIO bundle
    Right (stmts, st) -> (stmts, psIndentation st) <$ Control.Exception.evaluate (rnf stmts)

data ChunkProgressEvent = ChunkProgressDone Int | ChunkProgressStop

data ChunkProgress = ChunkProgress (Chan ChunkProgressEvent) (Async ())

parseTopLevelChunks :: String -> String -> Int -> Maybe (Int -> Int -> IO ()) -> IO [[S.Stmt]]
parseTopLevelChunks fileName fileContent bodyStart mReportProgress = do
  ncap <- getNumCapabilities
  let nworkers = max 1 ncap
  withChunkProgress mReportProgress (length fileContent) bodyStart $ \progress -> do
    let window = max 1 (10 * nworkers)
    slots <- newQSem window
    workQ <- newChan
    resultsRef <- newIORef []
    workers <- replicateM nworkers (async (worker slots workQ progress))
    let stopWorkers = replicateM_ nworkers (writeChan workQ Nothing) >> mapM_ wait workers
        run = do
          scanResult <- scanTopLevelChunks fileContent bodyStart $ \chunk -> do
            waitQSem slots
            result <- newEmptyMVar
            modifyIORef' resultsRef (result :)
            writeChan workQ (Just (chunk, result))
          case scanResult of
            Left err -> Control.Exception.throwIO err
            Right () -> do
              stopWorkers
              finishChunkProgress progress
              results <- mapM readMVar . reverse =<< readIORef resultsRef
              collectParsedChunks results
    run `Control.Exception.finally` mapM_ cancel workers
  where
    worker slots workQ progress = do
      job <- readChan workQ
      case job of
        Nothing -> return ()
        Just (chunk, result) -> do
          Control.Exception.finally
            (runWorker chunk result progress)
            (signalQSem slots)
          worker slots workQ progress

    runWorker chunk result progress = Control.Exception.mask $ \restore -> do
      parsed <- Control.Exception.try (restore (parseTopLevelChunk fileName fileContent chunk))
      case parsed of
        Left err -> do
          putMVar result (Left err)
          when (isAsyncException err) (Control.Exception.throwIO err)
        Right chunkResult -> do
          putMVar result chunkResult
          reportChunkDone progress chunk

collectParsedChunks :: [Either Control.Exception.SomeException ([S.Stmt], Indentation)] -> IO [[S.Stmt]]
collectParsedChunks = go noIndentation []
  where
    go _ acc [] = return (reverse acc)
    go ind acc (Right (stmts, ind') : rest) = do
      let merged = mergeIndentation ind ind'
      checkIndentation merged
      go merged (stmts : acc) rest
    go ind _ (Left err : _) = do
      -- A preceding chunk can make the first indentation in this failed chunk
      -- the offending one, rather than the later local conflict.
      case Control.Exception.fromException err of
        Just (CustomParseException _ (MixedIndentation ind')) ->
          checkIndentation (mergeIndentation ind ind')
        _ -> return ()
      Control.Exception.throwIO err

withChunkProgress :: Maybe (Int -> Int -> IO ()) -> Int -> Int -> (Maybe ChunkProgress -> IO a) -> IO a
withChunkProgress mReportProgress total done0 action = do
  progress <- startChunkProgress mReportProgress total done0
  action progress `Control.Exception.finally` cancelChunkProgress progress

startChunkProgress :: Maybe (Int -> Int -> IO ()) -> Int -> Int -> IO (Maybe ChunkProgress)
startChunkProgress Nothing _ _ = return Nothing
startChunkProgress (Just reportProgress) total done0 = do
  progressQ <- newChan
  progressA <- async $ do
    lastPercent <- emit done0 0
    loop done0 lastPercent progressQ
  return (Just (ChunkProgress progressQ progressA))
  where
    loop done lastPercent progressQ = do
      event <- readChan progressQ
      case event of
        ChunkProgressDone n -> do
          let done' = min total (done + n)
          lastPercent' <- emit done' lastPercent
          loop done' lastPercent' progressQ
        ChunkProgressStop -> return ()

    emit done lastPercent = do
      let completed
            | total <= 1 = 0
            | otherwise  = max 0 (min (total - 1) done)
          percent
            | total <= 0 = 100
            | otherwise  = max 0 (min 99 ((completed * 100) `div` total))
      if percent > lastPercent
        then reportProgress completed total >> return percent
        else return lastPercent

finishChunkProgress :: Maybe ChunkProgress -> IO ()
finishChunkProgress Nothing = return ()
finishChunkProgress (Just (ChunkProgress progressQ progressA)) =
  writeChan progressQ ChunkProgressStop >> wait progressA

cancelChunkProgress :: Maybe ChunkProgress -> IO ()
cancelChunkProgress Nothing = return ()
cancelChunkProgress (Just (ChunkProgress _ progressA)) = cancel progressA

reportChunkDone :: Maybe ChunkProgress -> TopLevelChunk -> IO ()
reportChunkDone Nothing _ = return ()
reportChunkDone (Just (ChunkProgress progressQ _)) chunk =
  writeChan progressQ (ChunkProgressDone (topLevelChunkLength chunk))

topLevelChunkLength :: TopLevelChunk -> Int
topLevelChunkLength chunk =
  let SourceSpan start end = chunkSpan chunk
  in end - start

top_chunk_input :: String -> TopLevelChunk -> Parser [S.Stmt]
top_chunk_input fileName chunk = do
  state <- getParserState
  let SourceSpan start end = chunkSpan chunk
      input = chunkInput chunk
      startPosState = (statePosState state)
        { pstateSourcePos = SourcePos fileName (mkPos (chunkLine chunk)) (mkPos 1)
        , pstateInput = input
        , pstateOffset = start
        , pstateLinePrefix = ""
        }
  let chunkState = state
        { stateInput = input
        , stateOffset = start
        , statePosState = startPosState
        }
  setParserState chunkState
  ss <- withCtx TOP (L.nonIndented scn module_stmt)
  scn
  off <- getOffset
  if off == end
    then return ss
    else fail ("chunk parser stopped at offset " ++ show off ++ ", expected " ++ show end)

regroupTopDecls :: S.Suite -> S.Suite
regroupTopDecls = go []
  where
    go [] [] = []
    go ds [] = flush ds
    go ds (S.Decl _ ds' : rest) = go (ds ++ ds') rest
    go ds (stmt : rest) = flush ds ++ stmt : go [] rest

    flush [] = []
    flush ds = [ S.Decl (loc group) group | group <- Names.splitDeclGroup ds ]

-- Row parsers ----------------------------------------------------------------------

-- non-empty positional row without trailing comma
posItems:: (a -> b -> b) -> (c -> b) -> b -> Parser a -> Parser c -> Parser b
posItems fCons fStar fNil item staritem =
           fStar <$> (star *> staritem)
        <|>
           do e <- item
              es <- many (try (comma *> item))
              mbe <- optional (try (comma *> star *> staritem))
              let tail = maybe fNil fStar mbe
              return (foldr fCons tail (e:es))

--non-empty kwd row with optional trailing comma
kwdItems:: (a -> b -> b) -> (c -> b) -> b -> Parser a -> Parser c -> Parser b
kwdItems fCons fStar fNil item staritem =
          fStar <$> (starstar *> staritem <* optional comma)
        <|>
          do b <- item
             bs <- many (try (comma *> item))
             mbe <- optional (try (comma *> optional ((starstar *> staritem) <* optional comma )))
             let tail = maybe fNil (maybe fNil fStar) mbe
             return (foldr fCons tail (b:bs))

-- parameter list consisting of posItems followed by kwdItems
-- Unfortunately, the parser below does not make use of posItems
funItems :: (a1 -> t1 -> t1) -> (a -> t1) -> t1 -> Parser a1 -> Parser a -> Parser t -> t -> Parser (Either (t1,t) a1)
funItems posCons posStar posNil positem posstaritem kwdItems kwdNil =
            do i <- singleStar *> posstaritem
               mbc <- optional comma
               case mbc of
                  Just _ -> do k <- kwdItems
                               return  (Left (posStar i, k))
                           <|>
                               return  (Left (posStar i, kwdNil))
                  Nothing ->  return  (Left (posStar i, kwdNil))
           <|>
            try (do k <- kwdItems; return (Left (posNil, k)))
           <|>
             do i <- positem
                mbc <- optional comma
                case mbc of
                   Just _ -> do r <- funItems posCons posStar posNil positem posstaritem kwdItems kwdNil
                                case r of
                                   Left (p,k) -> return (Left (posCons i p, k))
                                   Right p -> return (Left (posCons i (posCons p posNil),kwdNil))
                             <|> return (Left (posCons i posNil, kwdNil))
                   Nothing -> return (Right i)
            <|>
               do optional comma; return (Left (posNil, kwdNil))

tuple_or_single posItems headItems singleHead tup =
      do pa <- posItems
         mbc <- optional comma
         return (f pa mbc)
    where f pa mbc
            | singleHead pa = maybe (headItems pa) (const (tup pa)) mbc
            | otherwise  = tup pa


-- Patterns ------------------------------------------------------------------------------------

pospat :: Parser S.PosPat
pospat = posItems S.PosPat S.PosPatStar S.PosPatNil apat apat

kwdpat :: Parser S.KwdPat
kwdpat = kwdItems (uncurry S.KwdPat) S.KwdPatStar S.KwdPatNil kpat apat
     where kpat = do v <- name
                     equals
                     p <- apat
                     return (v,p)

gen_pattern = do r <- funItems  S.PosPat S.PosPatStar S.PosPatNil apat apat (fail "No kwdpat") S.KwdPatNil
                 case r of
                   Left (p,k) -> return $ S.PTuple NoLoc p k
                   Right p -> return p

gen_pattern1 = do r <- funItems  S.PosPat S.PosPatStar S.PosPatNil apat apat kwdpat S.KwdPatNil
                  case r of
                    Left (p,k) -> return $ S.PTuple NoLoc p k
                    Right p -> return p

pelems ::Parser ([S.Pattern], Maybe S.Pattern)
pelems = do
    p <- apat
    ps <- many (try (comma *> apat))
    mbp <- optional (comma *> star *> apat)
    return (p:ps, mbp)

apat :: Parser S.Pattern
apat = addLoc (
            (try $ rword "_" *> (S.PWild NoLoc <$> optannot))
        <|>
            (try $ S.PVar NoLoc <$> name <*> optannot)
        <|>
            ((try . parens) $ return $ S.PParen NoLoc (S.PTuple NoLoc S.PosPatNil S.KwdPatNil))
        <|>
            ((try . parens) $ S.PParen NoLoc <$> gen_pattern1)
        <|>
            (brackets $ (maybe (S.PList NoLoc [] Nothing) (\(ps,mbp)-> S.PList NoLoc ps mbp)) <$> optional pelems)
        )
  where  -- datapat = S.PData NoLoc <$> escname <*> many (brackets exprlist)
        optannot = try (Just <$> (colon *> ttype)) <|> return Nothing

-- Targets -------------------------------------------------------------------------------------

target :: Parser S.Target
target = try $ do
            tmp <- atom_expr
            case tmp of
                S.Var _ (S.NoQ n) -> return tmp
                S.Dot _ e n       -> return tmp
                S.Index _ e ix    -> return tmp
                S.Slice _ e sl    -> return tmp
                _                 -> locate (loc tmp) >> fail ("illegal target: " ++ show tmp)

------------------------------------------------------------------------------------------------
-- Statements ----------------------------------------------------------------------------------
------------------------------------------------------------------------------------------------

-- Source-level declarative grammars. Shared ASTs remain Suites; only these
-- productions decide which statement forms can enter each kind of body.
module_stmt :: Parser S.Suite
module_stmt =
       try ((:[]) <$> (signature <* newline1))
  <|> ((\d -> [S.Decl (loc d) [d]]) <$> decl)
  <|> simpleStatements binding_stmt
  <|> bad_import
  <|> (lookAhead anySingle *> (getOffset >>= \o -> parseException (Loc o o) InvalidModuleStatement))
  <?> "module declaration, signature or binding"

class_stmt :: Parser S.Suite
class_stmt = try ((:[]) <$> (signature <* newline1))
         <|> def_group
         <|> simpleStatements class_small_stmt
         <?> "class signature or method"

class_small_stmt :: Parser S.Stmt
class_small_stmt = pass_stmt <|> addLoc (S.Expr NoLoc . S.NotImplemented <$> rwordLoc "NotImplemented")

actor_stmt :: Parser S.Suite
actor_stmt = try ((:[]) <$> (signature <* newline1))
                <|> def_group
                <|> simpleStatements actor_declaration
                <?> "actor binding, signature or method"

actor_declaration :: Parser S.Stmt
actor_declaration = var_binding <|> binding_stmt <|> class_small_stmt
  where var_binding = addLoc $ rword "var" *> (S.VarAssign NoLoc <$> some (try assign) <*> exprlist)

binding_stmt :: Parser S.Stmt
binding_stmt = addLoc $ S.Assign NoLoc <$> some (try assign) <*> exprlist

simpleStatements :: Parser S.Stmt -> Parser S.Suite
simpleStatements item = (item `sepEndBy1` semicolon) <* newline1

stmt :: Parser [S.Stmt]
stmt = ((:[]) <$> compound_stmt)  <|> try ((:[]) <$> (signature <* newline1)) <|> def_group <|> simple_stmt <?> "statement"

simple_stmt :: Parser [S.Stmt]
simple_stmt = simpleStatements small_stmt <?> "simple statement"

bad_import = do i <- rwordLoc "import" <|> rwordLoc "from"
                parseException (loc i) MisplacedImport

--- Small statements ---------------------------------------------------------------------------------

small_stmt :: Parser S.Stmt
small_stmt = del_stmt <|> pass_stmt <|> flow_stmt <|> assert_stmt <|> after_stmt  <|> expr_stmt

expr_stmt :: Parser S.Stmt
expr_stmt = addLoc $ do
            o <- getOffset
            S.Assign NoLoc <$> some (try assign) <*> rhs                                 -- Single variable lhs matches here
             <|> (do t <- target
                     ((S.AugAssign NoLoc t <$> augassign <*> rhs) <* assertNotData (Loc o o) "augmented assignment")
                       <|> (S.MutAssign NoLoc t <$> (equals *> rhs)))                    -- and not here
             <|> (((S.Expr NoLoc <$> rhs) <* assertNotData (Loc o o) "call") <?> "expression statement")
   where augassign :: Parser S.Aug
         augassign = augops
          where augops = S.PlusA   <$ symbol "+="
                     <|> S.MinusA  <$ symbol "-="
                     <|> S.MultA   <$ symbol "*="
                     <|> S.DivA    <$ symbol "/="
                     <|> S.ModA    <$ symbol "%="
                     <|> S.BAndA   <$ symbol "&="
                     <|> S.BOrA    <$ symbol "|="
                     <|> S.BXorA   <$ symbol "^="
                     <|> S.ShiftLA <$ symbol "<<="
                     <|> S.ShiftRA <$ symbol ">>="
                     <|> S.PowA    <$ symbol "**="
                     <|> S.EuDivA  <$ symbol "//="

assign :: Parser S.Pattern
assign = gen_pattern <* equals

rhs :: Parser S.Expr
rhs = yield_expr <|> exprlist

trysome p = do x <- p; rest [x]
  where rest xs = (try p >>= \x -> rest (x:xs)) <|> return (reverse xs)

after_stmt :: Parser S.Stmt
after_stmt = addLoc $ do
                l <- rwordLoc "after"
                assertDefAct l "after"
                -- 'now' is a soft keyword: it only measures the delay from the current time when a delay
                -- expression and ':' follow it, so 'after now: f()' still reads a variable named now
                (now,e) <- try ((,) True <$> (rword "now" *> expr) <* colon) <|> ((,) False <$> expr <* colon)
                e' <- expr
                return $ S.After NoLoc now e e'


del_stmt = addLoc $ do
            l <- rwordLoc "del"
            assertNotData l "del"
            S.Delete NoLoc <$> target

pass_stmt =  S.Pass <$> rwordLoc "pass"

flow_stmt = break_stmt <|>  continue_stmt <|>  return_stmt <|>  yield_stmt

break_stmt =  do l <- rwordLoc "break"
                 assertLoop l "break"
                 return (S.Break l)

continue_stmt =  do l <- rwordLoc "continue"
                    assertLoop l "continue"
                    return (S.Continue l)

return_stmt = addLoc $ do    -- the notFollowedBy colon here is to avoid confusion with data_stmt return case
                l <- rwordLoc "return" <* notFollowedBy colon
                assertDef l "return"
                S.Return NoLoc <$> optional exprlist

yield_stmt = yield_expr >>= \e -> return $ S.Expr (S.eloc e) e


import_stmt = import_name <|> import_from <?> "import statement"
   where import_name = addLoc $ do
                rword "import"
                S.Import NoLoc <$> module_item `sepBy1` comma

         module_item = do
                dn <- module_name
                S.ModuleItem dn <$> optional (rword "as" *> module_name)

         import_from = addLoc $ do
                rword "from"
                mn <- module_name
                rword "import"
                is <- import_items
                case is of
                   [] -> return $ S.FromImportAll NoLoc mn
                   _  -> return $ S.FromImport NoLoc mn is

         import_items = ([] <$ star)   -- Note: [] means all...
                     <|> parens import_as_names
                     <|> import_as_names
         import_as_name = S.ImportItem <$> name <*> optional (rword "as" *> name)
         import_as_names = (:) <$> import_as_name <*> commaList import_as_name

-- global_stmt: 'global' NAME (',' NAME)*
-- nonlocal_stmt: 'nonlocal' NAME (',' NAME)*
-- assert_stmt: 'assert' expr [',' expr]

assert_stmt = addLoc (rword "assert" >> S.Assert NoLoc <$> expr <*> optional (comma *> expr))

signature :: Parser S.Stmt
signature = addLoc (do dec <- decorator True; (ns,t) <- tsig; return $ S.Signature NoLoc ns t dec)
   where tsig = do v <- name
                   vs <- commaList name
                   colon
                   t <- tschema
                   return (v:vs,t)

-- Declaration groups ------------------------------------------------------------------


decl :: Parser S.Decl
decl = funcdef <|> classactordef <|> protodef <|> typedef <|> extdef

def_group :: Parser [S.Stmt]
def_group = do p <- L.indentLevel
               g <- some (atPos p funcdef)
               return [ S.Decl (loc ds) ds | ds <- Names.splitDeclGroup g ]

decorator :: Bool -> Parser S.Deco
decorator sig = decorated $ if sig then property <|> static else static
   where property = do l <- rwordLoc "@property"
                       assertClass l "@property"
                       newline1
                       return S.Property
         static   = do l <-rwordLoc "@staticmethod" <|> rwordLoc "@static"
                       assertDecl l "@static"
                       newline1
                       return S.Static

-- The decoration of a class or an actor: only @final
classDecorator :: Parser S.Deco
classDecorator = decorated $ rword "@final" *> newline1 *> return S.Final

-- A decoration line, or none, at the indentation of what it decorates
decorated :: Parser S.Deco -> Parser S.Deco
decorated decoration = do
       p <- L.indentLevel
       d <- decoration <|> return S.NoDec
       p1 <- L.indentLevel
       if (p /= p1)
         then fail "Decorated statement must have same indentation as decoration"
         else return d


funcdef :: Parser S.Decl
funcdef =  addLoc $ do
              (p,(deco,fx,l)) <- withPos (((,,) <$> decorator False <*> optional (try (effect <* lookAhead (rword "def"))) <*> rwordLoc "def"))
              assertNotData l "def"
              n <- name
              q <- optbinds
              (ppar,kpar) <- params
              t <- optional (arrow *> ttype)
              (ss, docstring) <- function_suite p
              return $ S.Def NoLoc n q ppar kpar t ss deco (maybe S.tWild id fx) docstring

params :: Parser (S.PosPar, S.KwdPar)
params = try ((\k ->(S.PosNIL,k)) <$> parens (kwdpar True))
         <|> parens (funpars True)

binds :: Parser S.QBinds
binds = brackets (do b <- qbind; bs <- many (comma *> qbind); return (b:bs))

optbinds :: Parser S.QBinds
optbinds = binds <|> return []

actordef deco = addLoc $ do
                (s,l) <- withPos (rwordLoc "actor")
                assertTop l "actor"
                nm <- name <?> "actor name"
                q <- optbinds
                ps <- optional params
                (bases,ini) <- option ([],Nothing) (opPref "<" *> actor_bases)
                (ss, docstring) <- actor_suite s
                checkActorBindings ss
                let pars = case ps of
                        Nothing -> S.ActorParams S.Abstract S.PosNIL S.KwdNIL
                        Just (p,k) -> S.ActorParams S.Concrete p k
                return $ S.Actor NoLoc nm q pars bases ini ss deco docstring

actor_bases :: Parser ([S.TCon],Maybe S.Expr)
actor_bases = parens (option ([],Nothing) bases) <|> bases
  where bases = do c <- tcon
                   args <- optional callargs
                   cs <- commaList tcon
                   return (c:cs, fmap (\(p,k) -> S.Call NoLoc (S.eQVar $ S.tcname c) p k) args)

-- classactordef: ['@final' NEWLINE] (classdef | actordef)
-- classdef: 'class' NAME ['(' [arglist] ')'] ':' suite
-- protodef: 'class' NAME ['(' [arglist] ')'] ':' suite
-- extdef: 'class' NAME ['(' [arglist] ')'] ':' suite

classactordef = addLoc $ do
                  deco <- classDecorator
                  classdef deco <|> actordef deco
classdef deco = classdefGen "class" name CLASS (\l n q cs ss -> S.Class l n q cs ss deco)
protodef    = classdefGen "protocol" name PROTO S.Protocol
--extdef      = classdefGen "extension" qual_name EXT S.Extension

classdefGen k pname ctx con = addLoc $ do
                (s,l) <- withPos (rwordLoc k)
                assertTop l k
                nm <- pname
                q <- optbinds
                cs <- optbounds
                (ss, docstring) <- class_suite ctx s
                return $ con NoLoc nm q cs ss docstring

typedef = addLoc $ do
                (s,l) <- withPos (rwordLoc "type")
                assertTop l "type"
                nm <- name
                q <- optbinds
                equals
                t <- ttype
                return $ S.Typedef NoLoc nm q t Nothing

extdef = addLoc $ do
                (s,l) <- withPos (rwordLoc "extension")
                assertTop l "extension"
                (q,c) <- try head1 <|> try head2 <|> head3
                cs <- optbounds
                (ss, docstring) <- class_suite EXT s
                return $ S.Extension NoLoc q c cs ss docstring
  where head1 = do q <- binds
                   fatarrow
                   c <- tcon
                   return (q, c)
        head2 = do c <- tcon
                   return ([], c)
        head3 = do n <- qual_name
                   q <- binds
                   return (q, S.TC n [ S.tVar v | S.QBind v _ <- q ])

-- Compound statements -------------------------------------------------------------------------

compound_stmt :: Parser S.Stmt
compound_stmt =  if_stmt <|> while_stmt <|> for_stmt <|> try_stmt <|> with_stmt -- <|> data_stmt


else_part p = atPos p (rword "else" *> suite SEQ p)

if_stmt = addLoc $ do
             (p,_) <- withPos (rword "if")
             b <- branch p
             bs <- many (atPos p (rword "elif" *> branch p))
             S.If NoLoc (b:bs) . maybe [] id <$>  optional (else_part p)

branch p = S.Branch <$> expr <*> suite IF p

while_stmt = addLoc $ do
                 (p,l) <- withPos (rwordLoc "while")
                 assertNotDecl l "while"
                 e <- expr
                 ss1 <- suite LOOP p
                 S.While NoLoc e ss1 . maybe [] id <$>  optional (else_part p)

for_stmt = addLoc $ do
                 (p,l) <- withPos (rwordLoc "for")
                 assertNotDecl l "for"
                 pat <- gen_pattern
                 rword "in"
                 e <- exprlist
                 ss <- suite LOOP p
                 S.For NoLoc pat e ss . maybe [] id <$> optional (else_part p)

except :: Parser S.Except
except = addLoc $ do
             rword "except"
             mbx <- optional ((,) <$> qual_name <*> optional (rword "as" *> name))
             return (maybe (S.ExceptAll NoLoc) (\(x,mbn) -> maybe (S.Except NoLoc x) (S.ExceptAs NoLoc x) mbn) mbx)

try_stmt = addLoc $ do
                (p,l) <- withPos (rwordLoc "try")
                assertNotData l "try"
                assertNotDecl l "try"
                ss <- suite SEQ p
                do
                    hs <- some (handler p)
                    mbe <- optional (else_part p)
                    S.Try NoLoc ss hs (maybe [] id mbe) . maybe [] id <$>  optional (finally_part p)
                   <|>
                    S.Try NoLoc ss [] [] <$> finally_part p
  where handler :: Pos -> Parser S.Handler
        handler p = atPos p $ do
                        exc <- except
                        S.Handler exc <$> suite SEQ p
        finally_part p = atPos p $ do
                        rword "finally"
                        suite SEQ p

with_stmt = addLoc $ do
                (s,l) <- withPos (rwordLoc "with")
                assertNotData l "with"
                assertNotDecl l "with"
                S.With NoLoc <$> (with_item `sepBy1` comma) <*> suite SEQ s
  where with_item = S.WithItem <$> expr <*> optional (rword "as" *> gen_pattern)


data_stmt = addLoc $
           do (s,pat) <- withPos gen_pattern
              S.Data NoLoc (Just pat) <$> suite DATA s
        <|>
           do (s,l) <- withPos (rwordLoc "return")
              assertDef l "data"
              S.Data NoLoc Nothing <$> suite DATA s

-- Layout and docstring handling are shared, while callers supply the
-- actual grammar. Compound executable suites always use function statements.
data BodyGrammar = BodyGrammar
    { bodyStatement :: Parser S.Suite
    , bodySmallStatement :: Parser S.Stmt
    }

function_suite :: Pos -> Parser (S.Suite, Maybe String)
function_suite = suiteWithDocstring DEF (BodyGrammar stmt small_stmt)

class_suite :: CTX -> Pos -> Parser (S.Suite, Maybe String)
class_suite ctx = suiteWithDocstring ctx (BodyGrammar class_stmt class_small_stmt)

actor_suite :: Pos -> Parser (S.Suite, Maybe String)
actor_suite = suiteWithDocstring ACTOR (BodyGrammar actor_stmt actor_declaration)

suiteWithDocstring :: CTX -> BodyGrammar -> Pos -> Parser (S.Suite, Maybe String)
suiteWithDocstring c grammar p = do
    withCtx c colon
    withCtx c (indentSuiteWithDocstring grammar p <|>
      (simple_stmt_with_docstring (bodySmallStatement grammar) <* reportParseProgress))

suite :: CTX -> Pos -> Parser S.Suite
suite c p = do
    withCtx c colon
    withCtx c (indentSuite <|> (simple_stmt <* reportParseProgress))
  where
    indentSuite = do
      newline1
      p1 <- L.indentGuard sc1 GT p
      (++) <$> stmtAtIndent stmt p1 <*> suiteRest stmt p1

indentSuiteWithDocstring :: BodyGrammar -> Pos -> Parser (S.Suite, Maybe String)
indentSuiteWithDocstring grammar p = do
    newline1
    p1 <- L.indentGuard sc1 GT p
    (firstStmts, mbDoc) <- stmtAtIndent (stmtWithDocstring grammar) p1
    rest <- suiteRest (bodyStatement grammar) p1
    return (firstStmts ++ rest, mbDoc)

-- Only dedentation or EOF ends a suite. A malformed item at the body's
-- indentation must fail here, not silently terminate an enclosing declaration.
suiteRest :: Parser S.Suite -> Pos -> Parser S.Suite
suiteRest item p = do
    end <- optional $ lookAhead eof
    case end of
      Just _ -> return []
      Nothing -> do
        next <- L.indentLevel
        if next < p then return []
        else (++) <$> stmtAtIndent item p <*> suiteRest item p

stmtAtIndent :: Parser a -> Pos -> Parser a
stmtAtIndent item p1 = do
    p2 <- L.indentLevel
    case compare p1 p2 of
        LT -> do o <- getOffset
                 Control.Exception.throw $ IndentationError (Loc o o)
        EQ -> item <* reportParseProgress
        GT -> L.incorrectIndent GT p2 p1

stmtWithDocstring :: BodyGrammar -> Parser (S.Suite, Maybe String)
stmtWithDocstring grammar = docline <|> ((\ss -> (ss, Nothing)) <$> bodyStatement grammar)
  where
    docline = do
      (doc, _) <- try docstringSmallStmt
      rest <- many (try (semicolon *> bodySmallStatement grammar))
      optional semicolon
      newline1
      return (rest, doc)

simple_stmt_with_docstring :: Parser S.Stmt -> Parser (S.Suite, Maybe String)
simple_stmt_with_docstring small = do
    (mbDoc, firstStmts) <- try docstringSmallStmt <|> ((\s -> (Nothing, [s])) <$> small)
    rest <- many (try (semicolon *> small))
    optional semicolon
    newline1
    return (firstStmts ++ rest, mbDoc)

docstringSmallStmt :: Parser (Maybe String, S.Suite)
docstringSmallStmt = do
    doc <- docstringLiteral
    _ <- lookAhead (void (char ';') <|> void eol <|> eof)
    return (Just doc, [])


unescapeString :: String -> String
unescapeString [] = []
unescapeString ('\\':'n':xs) = '\n' : unescapeString xs
unescapeString ('\\':'t':xs) = '\t' : unescapeString xs
unescapeString ('\\':'r':xs) = '\r' : unescapeString xs
unescapeString ('\\':'\\':xs) = '\\' : unescapeString xs
unescapeString ('\\':'"':xs) = '"' : unescapeString xs
unescapeString ('\\':'\'':xs) = '\'' : unescapeString xs
unescapeString (x:xs) = x : unescapeString xs

------------------------------------------------------------------------------------------------
--- Expressions ----------------------------------------------------------------
------------------------------------------------------------------------------------------------

-- The most general form of expression
expr :: Parser S.Expr
expr =  raise_expr
       <|> lambdef
       <|>
        do
          e1 <- or_expr
          mbp <- optional if_part
          case mbp of
            Nothing -> return e1
            Just (c,e2) -> return $ S.Cond (S.eloc e1) e1 c e2
   where if_part = (,) <$> (rword "if" *> or_expr) <*> (rword "else" *> expr) <?> "if clause"

-- Non-empty list of comma-separated expressions.
-- If more than one expr, build a tuple.
-- if only one, leave as it is unless there is a trailing comma when we build a one-element tuple.
exprlist :: Parser S.Expr
exprlist = addLoc $ tuple_or_single posarg S.posArgHead S.singlePosArg (\p -> S.Tuple NoLoc p S.KwdNil)


-- As with lambda, raise has low precedence. In particular, the existing
-- `raise first if condition else second` raises the selected exception.
raise_expr = raiseExpr expr

raiseExpr operand = addLoc $ rword "raise" *> (S.Raise NoLoc <$> operand <*> pure S.tWild)

expr_nocond = raiseExpr expr_nocond <|> lambdef_nocond <|> or_expr

lambdefGen t = addLoc $ do
            fx <- optional effect
            rword "lambda"
            (ppar,kpar) <- funpars False
            colon
            S.Lambda NoLoc ppar kpar <$> t <*> return (maybe S.tWild id fx)

lambdef = try $ lambdefGen expr
lambdef_nocond = try $ lambdefGen expr_nocond

-- Logical expressions ------------------------------------------------------------------

-- The intermediate levels between or_expr and comparison, i.e. expressions involving and, or and not,
-- are handled by makeExprParser from Text.Megaparsec.Expr 6.4.0,  here Text_Megaparsec_Expr

-- Three auxiliary functions used in building tables for makeExprParser
binary name op = InfixL $ do
                name
                return $ \e1 e2 ->  S.BinOp (S.eloc e1 `upto` S.eloc e2) e1 op e2

unop name op = do
                (lop, _) <- withLoc name
                return $ \e ->
                  case (op, e) of
                    (S.UMinus, i@S.Int{}) ->
                      let el = lop `upto` S.eloc i
                      in i{ S.eloc = el
                          , S.ival = negate (S.ival i)
                          , S.lexeme = '-' : S.lexeme i }
                    -- TODO: should loc cover operator + operand here??
                    _ -> S.UnOp (S.eloc e) op e

prefix name op = Prefix (unop name op)

or_expr = makeExprParser comparison btable

btable :: [[Operator Parser S.Expr]]
btable = [ [ prefix (rwordLoc "not") S.Not]
         , [ binary (rwordLoc "and") S.And]
         , [ binary (rwordLoc "or") S.Or] ]

comparison = addLoc (do
  e <- arithexpr
  ps <- many (do
                 op <- comp_op
                 S.OpArg op <$> arithexpr)
  case ps of
        [] -> return e
        _  -> return $ S.CompOp NoLoc e ps) <?> "relational expression"
   where comp_op = S.Lt <$ opPref "<"
                <|> S.Gt <$ opPref ">"
                <|> S.Eq <$ symbol "=="
                <|> S.GE <$ symbol ">="
                <|> S.LE <$ symbol "<="
                <|> S.LtGt <$ symbol "<>"
                <|> S.NEq <$ symbol "!="
                <|> S.In <$ symbol "in"
                <|> S.NotIn <$ (symbol "not" *> symbol "in")
                <|> S.IsNot <$ try (symbol "is" *> symbol "not")
                <|> S.Is <$ (symbol "is")
                <?> "operator"

star_expr :: Parser S.Elem
star_expr = S.Star <$> (star *> arithexpr)

-- Arithmetic expressions ----------------------------------------------------------
-- Again, everything between arithexpr and factor is handled by makeExprParser

arithexpr :: Parser S.Expr
arithexpr = makeExprParser factor table

table :: [[Operator Parser S.Expr]]
table = [ [ binary (opPref "*") S.Mult, binary (opPref "/") S.Div,
            binary (opPref "//") S.EuDiv, binary (opPref "%") S.Mod]
        , [ binary (opPref "+") S.Plus, binary (opPref "-") S.Minus]
        , [ binary (opPref "<<") S.ShiftL, binary (opPref ">>") S.ShiftR]
        , [ binary (opPref "&") S.BAnd]
        , [ binary (opPref "^") S.BXor]
        , [ binary (opPref "|") S.BOr]
        ]

factor :: Parser S.Expr
factor = (((unop (opPref "+") S.UPlus <|> unop (opPref "-") S.UMinus <|> unop (opPref "~") S.BNot) <?> "unary operator") <*> factor)
        <|> power

power = addLoc $ do
           ae <- atom_expr
           mbe <- optional expo
           return (maybe ae (S.BinOp NoLoc ae S.Pow) mbe)
  where expo = do opPref "**"
                  factor
                <?> "operator"

isinstance = addLoc $ do
                rword "isinstance"
                (e,c) <- parens ((,) <$> expr <* comma <*> qual_name)
                return $ S.IsInstance NoLoc e c

-- embed("path"): the word and, in parentheses, one path in double quotes. The
-- characters between the quotes are the path as written, on one line. The
-- word before anything but a parenthesis is left to the parser of a name,
-- which reports it.
embed :: Parser S.Expr
embed = do
          off <- getOffset
          try (rword "embed" *> lookAhead (char '('))
          form <- optional (try (withCtx PAR (L.symbol sc2 "(" *> withLoc path <* sc2 <* char ')')))
          end <- getOffset
          currSC
          case form of
            Nothing -> parseException (Loc off (off + length "embed")) EmbedForm
            Just (l,p) -> case pathProblem p of
                            Just problem -> parseException l (EmbedPath problem)
                            Nothing -> return $ S.Embed (Loc off end) p Nothing
  where path = char '"' *> takeWhileP Nothing (\c -> c /= '"' && c /= '\n') <* char '"'

-- recurring pattern below
commaList p = many (try (comma *> p)) <* optional comma

data ChainKind = COpt | CCall | COther deriving Eq

atom_expr = do
              await <- optional $ withLoc $ rword "await" *> return (S.Await NoLoc)
              async <- optional $ withLoc $ rword "async" *> return (S.Async NoLoc)
              a <- atom
              ts <- many trailer
              let (outerOpt,e) = foldapp async a ts
                  e' = maybe e (app e) await
              return $ if outerOpt then wrapOptChain e' else e'
              <?> "atomic expression"
  where app a (l,f) = (f a){S.eloc = exprLoc a `upto` l}
        appChain a (l,_,f) = app a (l,f)
        exprLoc S.OptChain{S.exp1=e} = exprLoc e
        exprLoc e = S.eloc e
        wrapOptChain e = S.OptChain (loc e) e

        foldapp async e = finish . go async False False e
          where closeChain True e = wrapOptChain e
                closeChain False e = e

                go async preAsyncOpt outerOpt e [] = (async,preAsyncOpt,outerOpt,e)
                go (Just a) preAsyncOpt outerOpt e (t@(_,kind,_):ts)
                  | kind == CCall =
                      let e' = appChain (app (closeChain preAsyncOpt e) a) t
                      in go Nothing False outerOpt e' ts
                go async preAsyncOpt outerOpt e (t@(_,kind,_):ts)
                  | kind == COpt =
                      case async of
                        Just _ ->
                          let e' = appChain (closeChain preAsyncOpt e) t
                          in go async True outerOpt e' ts
                        Nothing ->
                          let e' = appChain (closeChain outerOpt e) t
                          in go async preAsyncOpt True e' ts
                go async preAsyncOpt outerOpt e (t:ts) =
                      go async preAsyncOpt outerOpt (appChain e t) ts

                finish (Just a,preAsyncOpt,outerOpt,e) =
                  (outerOpt, app (closeChain preAsyncOpt e) a)
                finish (Nothing,_,outerOpt,e) = (outerOpt,e)
        
        atom :: Parser S.Expr
        atom =  embed
               <|>
                addLoc (try strings
               <|>
                 ((try . parens) $ return $ S.Paren NoLoc (S.Tuple NoLoc S.PosNil S.KwdNil))
               <|>
                 ((try . parens) $ S.Paren NoLoc <$> yield_expr)
               <|>
                 ((try . parens) genexpmaker)
               <|>
                 (parens $ S.Paren NoLoc <$> expr_or_tuplemaker)
               <|>
                 (brackets $ do
                             mbe <- optional listmaker
                             return $ maybe (S.List NoLoc []) id mbe)
               <|>
                 (braces $ do
                             mbe <- optional dictorsetmaker
                             return $ maybe (S.Dict NoLoc []) id mbe)
               <|> var
               <|> isinstance
               <|> (try ((\f -> S.Imaginary NoLoc f (show f ++ "j")) <$> lexeme (L.float <* string "j")))
               <|> (try ((\f -> S.Float NoLoc f (show f)) <$> lexeme L.float))
               <|> (\i -> S.Int NoLoc i ("0o"++showOct i "")) <$> (string "0o" *> lexeme L.octal)
               <|> (\i -> S.Int NoLoc i ("0x"++showHex i "")) <$> (string "0x" *> lexeme L.hexadecimal)
               <|> (\i -> S.Int NoLoc i (show i)) <$> (lexeme L.decimal)
               <|> (S.Ellipsis <$> rwordLoc "...")
               <|> (S.None <$>  rwordLoc "None")
               <|> (S.NotImplemented  <$>  rwordLoc "NotImplemented")
               <|> (\l -> S.Bool l True) <$> rwordLoc "True"
               <|> (\l -> S.Bool l False) <$> rwordLoc "False")

        expr_or_tuplemaker              = do r <- funItems S.PosArg S.PosStar S.PosNil expr expr kwdarg S.KwdNil
                                             case r of
                                                Left (p,k) -> return (S.Tuple NoLoc p k)
                                                Right e -> return e


        -- common pattern in functions building lists, sets and dictionaries
        maker constr constrComp p = do
                   (l,a) <- withLoc p
                   (constrComp l a <$> comp_for) <|> ((\as -> (constr l (a:as))) <$> commaList p)

        -- exprlist_comp version used in  brackets, building a list
        listmaker = maker S.List S.ListComp elem
           where elem = (S.Elem <$> expr) <|> star_expr

        dictorsetmaker :: Parser S.Expr
        dictorsetmaker = (try $ maker S.Dict S.DictComp assoc)
                            <|> maker S.Set S.SetComp elem
             where elem = (S.Elem <$> expr) <|> star_expr
                   assoc = (S.Assoc <$> expr) <*> (colon *> expr)
                        <|>
                           (S.StarStar <$> (starstar *> arithexpr))

        genexpmaker :: Parser S.Expr
        genexpmaker = S.GeneratorExpr NoLoc <$> (S.Elem <$> expr) <*> comp_for

        var = do nm <- name
                 let v = S.Var (S.nloc nm) (S.NoQ nm)
                 -- A type-variable name is never a term index. Keep e.g.
                 -- length[0]() as an index until we know what length denotes.
                 let applyLength = do
                         (l,t) <- withLoc (brackets (addLoc (S.TVar NoLoc <$> tvar)))
                         parens (pure ())
                         return (S.Call NoLoc (S.TApp (S.nloc nm `upto` l) v [t]) S.PosNil S.KwdNil)
                 if nm == Builtin.nLength then try applyLength <|> pure v else pure v

        trailer :: Parser (SrcLoc,ChainKind,S.Expr -> S.Expr)
        trailer = do
                     (l,(kind,f)) <- withLoc (
                         (do
                            (l,_) <- withLoc(symbol "?")
                            return (COpt,\a -> S.Opt (loc a `upto` l) a True))
                        <|>
                          (do
                            (l,_) <- withLoc(opPref "!")
                            return (COpt,\a -> S.Opt (loc a `upto` l) a False))
                        <|>
                         (do
                           f <- brackets sliceOrIndex
                           return (COther,f))
                       <|>
                         (do
                            (ps,ks) <- callargs
                            return (CCall,\a -> S.Call (loc a `upto` loc ks) a ps ks))
                        <|>
                         (do
                            dot
                            f <- try intdot <|> iddot <|> strdot <|> stardot
                            return (COther,f))
                        <?> "call arguments, slice/index expression")
                     return (l,kind,f)

           where iddot  = do
                        mb <- optional (opPref "~")
                        nm <- name
                        return (\a -> maybe (S.Dot (loc a `upto` loc nm) a nm) (const $ S.Rest (loc a `upto` loc nm) a nm) mb)
                 intdot  = do
                        mb <- optional (opPref "~")
                        (l,i) <- withLoc $ lexeme L.decimal
                        return (\a -> maybe (S.DotI (loc a `upto` l) a i) (const $ S.RestI (loc a `upto` l) a i) mb)
                 strdot = do
                        (l,ss) <- withLoc plainstrLiteral
                        return (\a -> S.Dot (loc a `upto` l) a (S.Name l (S.packText (head ss))))
                 -- The attribute .* of a Build.act.  In any other text it
                 -- matches nothing.
                 stardot = do
                        ok <- St.gets psBuildAct
                        if not ok then empty else do
                          off <- getOffset
                          _ <- singleStar
                          let l = Loc off (off+1)
                          return (\a -> S.Dot (loc a `upto` l) a (S.Name l (S.packText "*")))

                 -- Parse slice or index: try slice first since it can start with expr
                 sliceOrIndex = try sliceParser <|> indexParser

                 -- Parse slice notation: [start]:[stop][:[step]]
                 sliceParser  = do
                     start <- optional expr
                     colon
                     stop <- optional expr
                     step <- optional (colon *> optional expr)
                     return (\a -> S.Slice NoLoc a (S.Sliz NoLoc start stop (join step)))

                 -- Parse index: single expr or comma-separated exprs (tuple)
                 indexParser  = do
                     es <- expr `sepBy1` comma
                     return (\a -> S.Index NoLoc a (if length es == 1 then head es else S.eTuple es))


comp_iter, comp_for, comp_if :: Parser S.Comp
comp_iter = comp_for <|> comp_if

comp_for = addLoc (do
            rword "for"
            pat <- gen_pattern
            rword "in"
            e <- or_expr
            S.CompFor NoLoc pat e . maybe S.NoComp id <$> optional comp_iter)

comp_if = addLoc $ do
            rword "if"
            e <- expr_nocond
            S.CompIf NoLoc e . maybe S.NoComp id <$> optional comp_iter

yield_expr = addLoc $ do
             l <- rwordLoc "yield"
             assertDef l "yield"
             (S.YieldFrom NoLoc <$> (rword "from" *> expr)
              <|> S.Yield NoLoc <$> optional exprlist)


--- Params ---------------------------------------------------------------------

parm :: Bool -> Parser (S.Name, Maybe S.Type, Maybe S.Expr)
parm ann = do n <- name
              mbt <- if ann then optional (colon *> ttype) else return Nothing
              mbe <- optional (equals *> expr)
              return (n, mbt, mbe)

pstar :: Bool -> Parser S.Type -> Parser (S.Name, Maybe S.Type)
pstar ann startype = do n <- name
                        mbt <- if ann then optional (colon *> startype) else return Nothing
                        return (n, mbt)

pstartype :: Parser S.Type
pstartype = parens (S.TTuple NoLoc <$> (posrow <|> return S.posNil) <*> return S.kwdNil <* optional comma)

kstartype :: Parser S.Type
kstartype = parens (S.TTuple NoLoc S.posNil <$> (kwdrow <|> return S.kwdNil) <* optional comma)

pospar :: Bool -> Parser S.PosPar
pospar ann = posItems (\(n,t,e) par -> S.PosPar n t e par) (uncurry S.PosSTAR) S.PosNIL (parm ann) (pstar ann pstartype)

kwdpar :: Bool -> Parser S.KwdPar
kwdpar ann = kwdItems (\(n,t,e) par -> S.KwdPar n t e par) (uncurry S.KwdSTAR) S.KwdNIL (parm ann) (pstar ann kstartype)

funpars :: Bool -> Parser (S.PosPar, S.KwdPar)
funpars ann =   (\(n,mbt) -> (S.PosNIL,S.KwdSTAR n mbt)) <$> (starstar *> pstar ann kstartype <* optional comma)
            <|> do ps <- pospar ann
                   mbmbks <- optional (comma *> optional (kwdpar ann))
                   return (maybe (ps,S.KwdNIL) (maybe (ps,S.KwdNIL) (\ks -> (ps,ks))) mbmbks)
            <|> return (S.PosNIL,S.KwdNIL)

--- Args -----------------------------------------------------------------------

-- Position/Keyword lists of expr's.
-- posarg is used in exprlist to build the general form of comma-separated expressions

kwdbind :: Parser (S.Name, S.Expr)
kwdbind = do v <- escname
             equals
             e <- expr
             return (v,e)

posarg :: Parser S.PosArg
posarg = posItems S.PosArg S.PosStar S.PosNil expr expr

kwdarg :: Parser S.KwdArg
kwdarg = kwdItems (uncurry S.KwdArg) S.KwdStar S.KwdNil kwdbind expr

-- A generator expression may omit its own parentheses when it is the
-- sole argument of a call. A following comma remains an error.
callargs :: Parser (S.PosArg, S.KwdArg)
callargs = parens (try soleGeneratorArg <|> funargs)
  where soleGeneratorArg = do
            e <- addLoc (S.GeneratorExpr NoLoc <$> (S.Elem <$> expr) <*> comp_for)
            return (S.PosArg e S.PosNil, S.KwdNil)

funargs :: Parser (S.PosArg, S.KwdArg)
funargs = do r <- funItems S.PosArg S.PosStar S.PosNil expr expr kwdarg S.KwdNil
             case r of
               Left p -> return p
               Right t -> return (S.PosArg t S.PosNil, S.KwdNil)

--- Types ----------------------------------------------------------------------

effect  :: Parser S.Type
effect  = addLoc $
            rword "_" *> return (S.TWild NoLoc)
        <|> rword "proc" *> return S.fxProc
        <|> rword "mut" *> return S.fxMut
        <|> rword "pure" *> return S.fxPure
        <|> rword "action" *> return S.fxAction
        <|> rword "com" *> return S.fxCom

posrow :: Parser S.PosRow
posrow = posItems S.posRow S.posStar' S.posNil ttype (optional tvar)

kwdrow :: Parser S.KwdRow
kwdrow = kwdItems (uncurry S.kwdRow) S.kwdStar' S.kwdNil tsig1 (optional tvar)
   where tsig1 = do v <- name
                    colon
                    t <- ttype
                    return (v,t)

funrows :: Parser (S.PosRow, S.KwdRow)
funrows = do r <- funItems pos S.posStar' S.posNil item (optional tvar) keywords S.kwdNil
             case r of
               Left p -> return p
               Right t -> return (pos t S.posNil, S.kwdNil)
  where item = do t <- ttype
                  e <- optional (equals *> expr)
                  return (t, fmap (\e -> S.DfltExpr e e) e)
        pos (t,d) = S.TRow NoLoc S.PRow S.nWild t d
        kwd (n,(t,d)) = S.TRow NoLoc S.KRow n t d
        keywords = kwdItems kwd S.kwdStar' S.kwdNil
                     ((,) <$> (name <* colon) <*> item) (optional tvar)

tcon :: Parser S.TCon
tcon =  do n <- qual_name
           args <- optional (brackets (do t <- ttype
                                          ts <- commaList ttype
                                          return (t:ts)))
           return $ S.TC n (maybe [] id args)

tvar :: Parser S.TVar
tvar = S.TV S.KWild <$> try tvarname

qbind :: Parser S.QBind
qbind = S.QBind <$> tvar <*> optbounds

optbounds :: Parser [S.TCon]
optbounds = do bounds <- optional (parens (optional ((:) <$> tcon <*> commaList tcon)))
               return $ maybe [] (maybe [] id) bounds

tschema :: Parser S.TSchema
tschema = addLoc $
            do
                bs <- brackets (do n <- qbind
                                   ns <- commaList qbind
                                   return (n:ns))
                fatarrow
                t <- ttype
                return (S.tSchema bs t)
            <|>
            (S.monotype <$> ttype)

ttype :: Parser S.Type
ttype    =  addLoc (
            rword "None" *> return (S.TNone NoLoc)
        <|> (S.TVar NoLoc . S.TV S.KType) <$> (S.Name <$> rwordLoc "Self" <*> return (S.packText "Self"))
        <|> S.TOpt NoLoc <$> (qmark *> ttype)
        <|> try (do mbfx <- optional effect
                    (p,k) <- parens funrows
                    arrow
                    t <- ttype
                    return (S.TFun NoLoc (maybe S.fxPure id mbfx) p k t))
        <|> try (do r <- parens (funItems S.posRow S.posStar' S.posNil ttype (optional tvar) kwdrow S.kwdNil)
                    case r of
                      Left (p,k) -> return (S.TTuple NoLoc p k)
                      Right t -> return t)
        <|> parens (return (S.TTuple NoLoc S.posNil S.kwdNil))
        <|> try (S.TVar NoLoc <$> tvar)
        <|> rword "_" *> return (S.TWild NoLoc)
        <|> S.TLength NoLoc <$> lexeme L.decimal
        <|> S.TCon NoLoc <$> tcon)
        <?> "type"
