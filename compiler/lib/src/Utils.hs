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

{-# LANGUAGE DeriveDataTypeable, DeriveGeneric, DeriveAnyClass #-}
module Utils(module Utils, module SrcLocation, module Data.List, module Data.Maybe, module Debug.Trace) where

import Debug.Trace
import Data.List hiding ((\\))
import Data.Maybe
import qualified Data.Map as Map
import qualified Data.Binary
import Data.Persist (Persist)
import Control.Concurrent (modifyMVar_, myThreadId, newMVar, throwTo)
import Control.Monad (when)
import qualified Control.Exception
import Data.Typeable
import GHC.Generics (Generic)
import SrcLocation
import Pretty
import Control.DeepSeq
import Prelude hiding((<>))
import System.Directory (renameFile, removeFile)
import System.Clock (Clock(Monotonic), TimeSpec, getTime)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (IOMode(ReadMode), openFile, openTempFile, hGetContents, hSetEncoding, utf8, hPutStr, hClose)
import System.Exit (ExitCode(ExitFailure), exitWith)
import System.IO.Error (catchIOError)
import System.Posix.Signals (Handler(CatchOnce), installHandler, sigTERM)

data SrcLoc                     = Loc Int Int | NoLoc deriving (Eq,Ord,Show,Read,Generic,NFData)

instance Persist SrcLoc

instance Data.Binary.Binary SrcLoc where
    put NoLoc                    = Data.Binary.put False
    put (Loc l r)                = Data.Binary.put True >> Data.Binary.put l >> Data.Binary.put r
    get                          = do
        hasLoc <- Data.Binary.get
        if hasLoc
            then Loc <$> Data.Binary.get <*> Data.Binary.get
            else return NoLoc

instance Pretty SrcLoc where
    pretty (Loc l r)            = pretty l <> text "-" <> pretty r
    pretty NoLoc                = text "??"

Loc i _ `upto` Loc _ j          = Loc i j
NoLoc `upto` l                  = l
l `upto` NoLoc                  = l

locAfter (Loc _ j)              = Loc j j

getLoc []                       = NoLoc
getLoc (NoLoc : ls)             = getLoc ls
getLoc (l : _)                  = l
                                    
class HasLoc a where
    loc                         :: a -> SrcLoc

instance HasLoc SrcLoc where
    loc                         = id

instance HasLoc a => HasLoc [a] where
    loc                         = foldl (\l x -> l `upto` loc x) NoLoc

instance HasLoc a => HasLoc (Maybe a) where
    loc                         = maybe NoLoc loc

instance (HasLoc a, HasLoc b) => HasLoc (a,b) where
    loc (a,b)                   = loc a `upto` loc b

xs \\ ys                        = [ x | x <- xs, x `notElem` ys ]       -- remove *all* occurrences of xs elements from ys

-- Every occurrence of an element after its first, grouped per element in order of first occurrence
duplicates                      :: Ord a => [a] -> [a]
duplicates xs                   = concat [ reverse (later Map.! x) | x <- reverse firsts ]
  where (firsts,later)          = foldl' add ([], Map.empty) xs
        add (fs,m) x
          | Map.member x m      = (fs, Map.adjust (x:) x m)
          | otherwise           = (x:fs, Map.insert x [] m)

chunksOf                        :: Int -> [a] -> [[a]]
chunksOf _ []                   = []
chunksOf n xs                   = pre : chunksOf n post
  where (pre,post)              = splitAt n xs

dom                             = map fst

rng                             = map snd

kvs `exclude` ks                = filter ((`notElem` ks) . fst) kvs

kvs `restrict` ks               = filter ((`elem` ks) . fst) kvs

mapFst f xs                     = [ (f a, b) | (a,b) <- xs ]

mapSnd f xs                     = [ (a, f b) | (a,b) <- xs ]

catLeft xs                      = [ x | Left x <- xs ]

catRight xs                     = [ x | Right x <- xs ]

l0                              = NoLoc

ignore t                        = return ()

prstr x                         = render (pretty x)

prstrs xs                       = render (hsep $ punctuate comma (map pretty xs))

prcat xs                        = render (vcat $ (map pretty xs))

traceF f x                      = trace (f x) x

tr s f x                        = trace (s ++ ": " ++ prstr x) $ f x

ptrace doc                      = trace (render doc)

ptraceM doc                     = traceM (render doc)

ptraceF f                       = traceF (render . f)

head_ tag []                    = error ("Prelude.head: empty list (" ++ show tag ++ ")")
head_ tag xs                    = head xs

errSep                          =  '\n' : concat (replicate 40 "- ") ++ "\n"

errReport ((SpanCoLinear file row start end,msg) : ps) src
                                = unlines ["",line2,line3,line4,msg] ++ errReport ps src
  where rowstr                  = show row
        --line1                   = file ++ " "++show row++":"++show start++"-"++show end
        line2                   = replicate (length rowstr+1) ' '++"|"
        line3                   = rowstr ++ " |" ++ lines(src)!!!(row-1)
        line4                   = replicate (length rowstr+1) ' '++"|"++replicate (start-1) ' '++replicate (end-start+1) '^'
errReport ((SpanMultiLine file srow scol erow ecol,msg) : ps) src
                                = unlines (line2:quote++(if erow-srow<=2 then [] else [replicate (length erowstr) ' ' ++ " | ..."])++[line2,msg]) ++ errReport ps src
  where erowstr                 = show erow
        --line1                   = file ++ " "++show srow++":"++show scol++"-"++show erow++":"++show ecol
        line2                   = replicate (length erowstr+1) ' '++"|"
        pad n                   = replicate (length erowstr - length nstr) ' ' ++ nstr
          where nstr            = show n
        quote                   = map line [srow..minimum [srow+2,erow,length ls]]
        ls                      = lines src
        line n                  = pad n ++ " |" ++ ls!!!(n-1)
errReport ((SpanPoint file row col,msg) : ps) src
                                = unlines [line2,line3,line4,msg] ++ errReport ps src
  where rowstr                  = show row
        --line1                   = file ++ " "++show row++":"++show col
        line2                   = replicate (length rowstr+1) ' '++"|"
        line3                   = rowstr ++ " |" ++ lines src!!!(row-1)
        line4                   = replicate (length rowstr+1) ' '++"|"++replicate (col-1) ' '++"^"
errReport ((SpanEmpty,msg) : ps) src = '\n' : msg ++ errReport ps src
errReport [] _                  = errSep

lst !!! ix | ix >= length lst   = lst !! 0
           | otherwise          = lst !! ix

---------------------------------

data GeneralError               = InternalErr SrcLoc Doc
                                | NotYet SrcLoc Doc
                                deriving (Eq,Show,Typeable)

instance Control.Exception.Exception GeneralError

instance HasLoc GeneralError where
    loc (InternalErr l doc)     = l
    loc (NotYet l doc)          = l

internal loc x                  = Control.Exception.throw $ InternalErr loc (pretty x)
notYet loc x                    = Control.Exception.throw $ NotYet loc (pretty x)

generalError err                = [(loc err,render (expl err))]
  where
    expl (InternalErr _ doc)    = text "(internal)" <+> doc
    expl (NotYet _ doc)         = text "Not yet supported:" <+> doc

iff True m                      = m >> return ()
iff False _                     = return ()

-- | Write a UTF-8 text file atomically (temp file + rename).
-- Keeps readers from observing partial writes of generated artifacts.
writeFileUtf8Atomic :: FilePath -> String -> IO ()
writeFileUtf8Atomic path contents =
    Control.Exception.bracketOnError
      (openTempFile dir template)
      (\(tmp, h) -> do
          catchIOError (hClose h) (\_ -> return ())
          catchIOError (removeFile tmp) (\_ -> return ()))
      (\(tmp, h) -> do
          hSetEncoding h utf8
          hPutStr h contents
          hClose h
          renameFile tmp path)
  where
    dir = takeDirectory path
    template = takeFileName path ++ ".tmp"

-- | Read a UTF-8 text file without altering newlines or encoding.
readFileUtf8 :: FilePath -> IO String
readFileUtf8 path = do
    h <- openFile path ReadMode
    hSetEncoding h utf8
    hGetContents h

-- | Run an action and return its synchronous exception as Left. An
-- asynchronous exception, such as a cancel, is rethrown, so the thread
-- receiving it still stops.
trySync                         :: IO a -> IO (Either Control.Exception.SomeException a)
trySync m                       = do r <- Control.Exception.try m
                                     case r of
                                       Left err | isAsyncException err -> Control.Exception.throwIO err
                                       _ -> return r

-- | True when the exception's type is under SomeAsyncException, such as the
-- AsyncCancelled that cancel throws, ThreadKilled or UserInterrupt. A
-- handler that catches every exception must rethrow these.
isAsyncException                :: Control.Exception.SomeException -> Bool
isAsyncException err            = isJust (Control.Exception.fromException err :: Maybe Control.Exception.SomeAsyncException)

-- | What a SIGTERM throws to the thread that runs exitOnSigTerm. It is an
-- asynchronous exception, so trySync passes it on, as it does a cancel.
data SigTerm                    = SigTerm deriving Show

instance Control.Exception.Exception SigTerm where
    toException                 = Control.Exception.asyncExceptionToException
    fromException               = Control.Exception.asyncExceptionFromException

-- | Run an action that a SIGTERM ends as a cancel would, and then exit with
-- status 143, which a shell reports for a process that SIGTERM ended. The
-- handler takes one signal: a second SIGTERM ends the process at once. The
-- RTS runs the handler in a thread of its own, which can start after the
-- release of the bracket has put the previous handler back. The handler and
-- that release share a lock, and the handler throws only if the release has
-- not taken it yet, so no SigTerm reaches the thread after exitOnSigTerm has
-- returned. A SIGTERM whose handler starts that late is lost.
exitOnSigTerm                   :: IO a -> IO a
exitOnSigTerm action            = do
    owner <- myThreadId
    open <- newMVar True
    let onSigTerm               = modifyMVar_ open (\o -> False <$ when o (throwTo owner SigTerm))
        close previous          = installHandler sigTERM previous Nothing >> modifyMVar_ open (const (return False))
    Control.Exception.bracket (installHandler sigTERM (CatchOnce onSigTerm) Nothing)
                              close
                              (const action)
      `Control.Exception.catch` \SigTerm -> exitWith (ExitFailure 143)

-- | Run an action and measure its duration on the monotonic clock.
timed                           :: IO a -> IO (a, TimeSpec)
timed m                         = do t0 <- getTime Monotonic
                                     r <- m
                                     t1 <- getTime Monotonic
                                     return (r, t1 - t0)
