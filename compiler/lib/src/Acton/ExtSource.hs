{-# LANGUAGE ScopedTypeVariables #-}
{-|
The hand-written code of a module's NotImplemented bodies lives next to its
source, in C in an .ext.c or in Zig in an .ext.zig, never in both.  The
generated .c includes the .ext.c.  The build compiles the .ext.zig and links
it with the module's .c.  The generated header copies the contents of the
optional .ext.h so callers can inline wrappers, and the C of the module can
name what the Zig defines.
The compiler follows project includes and imports and folds the
content of all of them into the module's recorded source hash and into the
impl hashes of its NotImplemented names (Acton.Compile, Acton.Hashing), so
that an edit of any of them counts as an edit of the module: its generated .c
gets a new tag, which Zig always notices, and the tests that use those names
run again.  Zig's own cache cannot stand in for this.  The cache of a whole
library learns the files a C file includes only when it compiles that file,
and forgets them when a build reuses the file's object, so an edit of only
an included file would reuse the old library.

The files an .ext.c includes are found by text and resolved the way clang
resolves them for the include path that builder/build.zig sets up: a quoted
name next to the including file, then any name in the project root, which is
the first -I.  A file that clang finds elsewhere belongs to a dependency or
to the compiler, and changes only together with them.  Two kinds of project
file stay out of reach: one that only a header outside the project includes,
through the project root on the include path, and one that a directive names
through a macro in a scratch build, whose source directory may hold
anything.  The files an .ext.zig imports are found by text too: the
operand of every @import and @embedFile that names a file, next to the
importing file, as Zig resolves it.
-}
module Acton.ExtSource
  ( extSourceFile
  , extZigFile
  , extSourceOwner
  , extHeaderFile
  , ExtLang(..)
  , ExtSource(..)
  , readExtSource
  , readExtHeader
  , readExtLang
  , CRef(..)
  , cFileRefs
  , zigFileRefs
  , resolveCRef
  , resolveZigRef
  , extIncludedFiles
  , zigImportedFiles
  , extClosureHash
  , zigClosureHash
  ) where

import Acton.Builtin (mBuiltin)
import Acton.Project (Paths(..), collapseDots, isActFile, isInterfaceCopy, isScratchFile, isUnder, throwProjectError)
import qualified Acton.Syntax as A

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Binary (encode)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isSpace)
import Data.List (isSuffixOf)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath.Posix
import System.IO.Error (isDoesNotExistError)

-- | The .ext.c next to a module's source.
extSourceFile :: FilePath -> FilePath
extSourceFile file = dropExtension file <.> "ext.c"

-- | The .ext.zig next to a module's source, in place of an .ext.c.
extZigFile :: FilePath -> FilePath
extZigFile file = dropExtension file <.> "ext.zig"

-- | Optional inline definitions alongside the .ext.c or .ext.zig.
extHeaderFile :: FilePath -> FilePath
extHeaderFile file = dropExtension file <.> "ext.h"

-- | Every extension file belongs to the same Acton module.
extSourceOwner :: FilePath -> Maybe FilePath
extSourceOwner path
  | any matches [".ext.c", ".ext.h", ".ext.zig"] = Just (dropExtension (dropExtension path) <.> "act")
  | otherwise                                   = Nothing
  where name = takeFileName path
        matches suffix = suffix `isSuffixOf` name && length name > length suffix

-- | The language of a module's NotImplemented bodies: C in its .ext.c, which
-- the generated .c includes, or Zig in its .ext.zig, which the build
-- compiles on its own.
data ExtLang = ExtC | ExtZig deriving (Eq, Show)

-- | Carry the exact header we hashed through to code generation.
data ExtSource = ExtSource
  { extHash   :: B.ByteString
  , extHeader :: Maybe String
  , extLang   :: ExtLang
  }

readOptional :: FilePath -> IO (Maybe B.ByteString)
readOptional path = do
    res <- try (B.readFile path)
    case res of
      Right bytes -> return (Just bytes)
      Left err
        | isDoesNotExistError err -> return Nothing
        | otherwise               -> throwIO err

readExtHeader :: FilePath -> IO (Maybe String)
readExtHeader file = fmap (T.unpack . TE.decodeUtf8) <$> readOptional (extHeaderFile file)

-- | The language of the extension of a module that has NotImplemented
-- bodies, from the files next to its source: Zig when it has an .ext.zig
-- and no .ext.c.  readExtSource refuses a module with both.
readExtLang :: FilePath -> IO ExtLang
readExtLang file = do
    hasC   <- doesFileExist (extSourceFile file)
    hasZig <- doesFileExist (extZigFile file)
    return (if hasZig && not hasC then ExtZig else ExtC)

-- | A module with NotImplemented still needs the .ext.c or .ext.zig for
-- __ext_init__.  Preserve the existing hash of an .ext.c when there is no
-- header.  The generated .c of __builtin__ also includes builtin/builtin.c
-- (Acton.CodeGen).  A module with both an .ext.c and an .ext.zig is refused:
-- its bodies are in one or the other.
readExtSource :: Paths -> A.ModName -> FilePath -> IO (Maybe ExtSource)
readExtSource paths mn file = do
    cBytes   <- readOptional c
    zigBytes <- readOptional z
    case (cBytes, zigBytes) of
      (Just _, Just _)  -> throwProjectError ("The module " ++ file ++ " has both " ++ takeFileName c ++ " and " ++ takeFileName z
                                              ++ ": its NotImplemented bodies are in one of them, in C or in Zig.")
      (Just bytes, _)   -> Just <$> (load ExtC =<< hashC bytes)
      (_, Just bytes)   -> Just <$> (load ExtZig =<< hashZig bytes)
      (Nothing, Nothing) -> return Nothing
  where c = extSourceFile file
        z = extZigFile file
        h = extHeaderFile file
        extra = [ CRef False "builtin/builtin.c" True | mn == mBuiltin ]
        hashC bytes = extClosureHash (SHA256.hash bytes) <$> extIncludedFiles paths c bytes extra
        hashZig bytes = zigClosureHash (SHA256.hash bytes) <$> zigImportedFiles paths z bytes
        load lang srcHash = do
          header <- readOptional h
          case header of
            Nothing -> return (ExtSource srcHash Nothing lang)
            Just body -> do
              hHash <- extClosureHash (SHA256.hash body) <$> extIncludedFiles paths h body []
              let combined = SHA256.hash (BL.toStrict (encode ("ext.h" :: String, srcHash, hHash)))
              return (ExtSource combined (Just (T.unpack (TE.decodeUtf8 body))) lang)

-- | A reference from C code to another file.  A quoted name is looked up
-- next to the referring file first.  The references of a file that only
-- #embed reads are not followed: it holds data.
data CRef = CRef
  { crQuoted :: Bool
  , crName   :: FilePath
  , crFollow :: Bool
  } deriving (Eq, Show)

-- | The files that C code refers to, found by text: the operand of every
-- #include, #include_next, #import and #embed directive and of every
-- __has_include and __has_include_next.  The lines are read as clang's
-- preprocessor reads them, continued lines joined and comments removed
-- (preprocessorText), but conditionals are not interpreted, so every file
-- that clang includes is among the references.  The flag is set when a
-- directive or a __has_include names its file through a macro, which only
-- the preprocessor can expand.
cFileRefs :: B.ByteString -> ([CRef], Bool)
cFileRefs bytes = foldr addLine ([], False) (B.lines (preprocessorText bytes))
  where
    addLine line (refs, computed) =
      let (direct, macro)  = directive line
          (probes, macro') = hasInclude line
      in (maybe id (:) direct (probes ++ refs), computed || macro || macro')

    directive line = case B.uncons (B.dropWhile isSpace line) of
      Just ('#', rest) ->
        let (word, operand) = B.span isIdent (B.dropWhile isSpace rest)
            arg             = B.dropWhile isSpace operand
        in if word `elem` map B.pack ["include", "include_next", "import", "embed"]
             then case operandOf arg of
                    Just (quoted, name) -> (Just (CRef quoted name (word /= B.pack "embed")), False)
                    Nothing             -> (Nothing, not (B.null arg))
             else (Nothing, False)
      _ -> (Nothing, False)

    hasInclude line = case B.breakSubstring keyword line of
      (_, rest)
        | B.null rest -> ([], False)
        | otherwise   ->
            let after          = B.drop (B.length keyword) rest
                after'         = fromMaybe after (B.stripPrefix (B.pack "_next") after)
                (found, macro) = case B.uncons (B.dropWhile isSpace after') of
                                   Just ('(', inner) -> case operandOf (B.dropWhile isSpace inner) of
                                                          Just (quoted, name) -> ([CRef quoted name True], False)
                                                          Nothing             -> ([], True)
                                   _                 -> ([], False)
                (more, macro') = hasInclude after'
            in (found ++ more, macro || macro')
    keyword = B.pack "__has_include"

    operandOf arg = case B.uncons arg of
      Just ('"', rest) -> close True '"' rest
      Just ('<', rest) -> close False '>' rest
      _                -> Nothing
    close quoted end rest =
      let (name, after) = B.break (== end) rest
      in if B.null after || B.null name then Nothing else Just (quoted, decode name)
    decode = T.unpack . TE.decodeUtf8With TE.lenientDecode

    isIdent c = isAlphaNum c || c == '_'

-- | C code as clang's preprocessor reads its lines: carriage returns
-- dropped, lines that end in a backslash joined with the next, and each
-- comment replaced by a space and the line breaks inside it.  String and
-- character literals are kept as they are, so that a comment marker inside
-- one is no comment; an unterminated one ends with its line.
preprocessorText :: B.ByteString -> B.ByteString
preprocessorText = BL.toStrict . BB.toLazyByteString . code . joinContinued . B.filter (/= '\r')
  where
    joinContinued text = case B.breakSubstring (B.pack "\\\n") text of
      (before, rest)
        | B.null rest -> before
        | otherwise   -> before <> joinContinued (B.drop 2 rest)

    code text = case B.findIndex (`elem` "/\"'") text of
      Nothing -> BB.byteString text
      Just i  -> let (before, rest) = B.splitAt i text in BB.byteString before <> special rest

    special text
      | B.pack "//" `B.isPrefixOf` text = BB.char7 ' ' <> code (B.dropWhile (/= '\n') text)
      | B.pack "/*" `B.isPrefixOf` text =
          let (body, rest) = B.breakSubstring (B.pack "*/") (B.drop 2 text)
              breaks       = BB.byteString (B.filter (== '\n') body)
          in if B.null rest then BB.char7 ' ' <> breaks else BB.char7 ' ' <> breaks <> code (B.drop 2 rest)
      | otherwise = case B.head text of
          '/'   -> BB.char7 '/' <> code (B.drop 1 text)
          quote -> let n = literalLength quote text in BB.byteString (B.take n text) <> code (B.drop n text)

    -- The length of the literal that 'text' starts with, its quotes
    -- included.
    literalLength quote text = go 1
      where go i = case B.findIndex (\c -> c == quote || c == '\\' || c == '\n') (B.drop i text) of
                     Nothing -> B.length text
                     Just j  -> case B.index text (i + j) of
                                  '\\' -> go (i + j + 2)
                                  '\n'  -> i + j
                                  _     -> i + j + 1

-- | The files that Zig code names: the operand of every @import that names
-- a file, a path that ends in .zig or .zon, and of every @embedFile, whose
-- file holds data, so its references are not followed.  An @import of a
-- module, such as std, names no file.  A line comment is skipped, and so is
-- a line of a multiline string literal.  The flag is set when an @embedFile
-- names its file through an expression, which only the Zig compiler can
-- evaluate: an @import takes a string literal only.
zigFileRefs :: B.ByteString -> ([CRef], Bool)
zigFileRefs bytes = foldr addLine ([], False) (B.lines (B.filter (/= '\r') bytes))
  where
    addLine line acc@(refs, computed)
      | B.pack "\\\\" `B.isPrefixOf` B.dropWhile isSpace line = acc
      | otherwise = let (found, computed') = builtins (code line)
                    in (found ++ refs, computed || computed')

    builtins text = case B.breakSubstring (B.pack "@") text of
      (_, rest)
        | B.null rest -> ([], False)
        | otherwise   ->
            let (name, after)   = B.span isIdent (B.drop 1 rest)
                arg             = B.dropWhile isSpace after
                (more, macro)   = builtins (B.drop 1 rest)
                literal         = case B.uncons arg of
                                    Just ('(', inner) -> stringOperand (B.dropWhile isSpace inner)
                                    _                 -> Nothing
                isCall          = B.pack "(" `B.isPrefixOf` arg
            in case B.unpack name of
                 "import"    | Just path <- literal, any (`isSuffixOf` path) [".zig", ".zon"]
                             -> (CRef True path (".zig" `isSuffixOf` path) : more, macro)
                 "embedFile" | Just path <- literal -> (CRef True path False : more, macro)
                             | isCall               -> (more, True)
                 _           -> (more, macro)

    stringOperand arg = case B.uncons arg of
      Just ('"', rest) -> let (path, after) = B.break (\c -> c == '"' || c == '\\') rest
                          in if B.pack "\"" `B.isPrefixOf` after && not (B.null path) then Just (decode path) else Nothing
      _                -> Nothing

    -- The line up to a comment, outside string and character literals
    code line = go 0
      where go i = case B.findIndex (`elem` "/\"'") (B.drop i line) of
                     Nothing -> line
                     Just j  -> let k = i + j in case B.index line k of
                                  '/' | B.pack "//" `B.isPrefixOf` B.drop k line -> B.take k line
                                      | otherwise                              -> go (k + 1)
                                  quote -> go (closing quote (k + 1))
            closing quote k = case B.findIndex (\c -> c == quote || c == '\\') (B.drop k line) of
                                Nothing -> B.length line
                                Just j  -> if B.index line (k + j) == '\\' then closing quote (k + j + 2) else k + j + 1

    decode = T.unpack . TE.decodeUtf8With TE.lenientDecode
    isIdent c = isAlphaNum c || c == '_'

-- | The file that Zig reads for a reference from the file 'importer': its
-- path next to the importer.  Nothing when there is no such file.
resolveZigRef :: FilePath -> CRef -> IO (Maybe FilePath)
resolveZigRef importer ref = do
    let path = takeDirectory importer </> crName ref
    exists <- doesFileExist path
    return (if exists then Just path else Nothing)

-- | The file that clang reads for a reference from the file 'includer',
-- among the places inside the project that the builder lets it search: for
-- a quoted name the includer's directory, then for any name the project
-- root, which builder/build.zig passes as the first -I, before the include
-- trees of dependencies and of the compiler.  Nothing when clang looks
-- further or finds nothing.  As in clang, the includer's directory comes
-- from its path as found, not resolved through symbolic links.
resolveCRef :: FilePath -> FilePath -> CRef -> IO (Maybe FilePath)
resolveCRef root includer ref = firstFile candidates
  where
    name = crName ref
    candidates
      | isAbsolute name = [name]
      | crQuoted ref    = [takeDirectory includer </> name, root </> name]
      | otherwise       = [root </> name]
    firstFile []       = return Nothing
    firstFile (p : ps) = do exists <- doesFileExist p
                            if exists then return (Just p) else firstFile ps

-- | The project files that an .ext.c reaches through its references and
-- theirs, with their content hashes, sorted by their paths relative to the
-- project, or to the source directory in a scratch build, whose project is
-- a temporary directory.  A file is in the project when the path that
-- clang reads it by, or the file it resolves to, lies there, so that a file
-- reached through a linked directory counts.  A file outside belongs to the
-- compiler or a dependency.  A file under out/ is generated: a module's own
-- header carries the tag that this hash decides, so it must not feed back
-- into it, and another module's header changes with that module's code.
-- When a reference names its file through a macro, every other file under
-- the source directory counts, since any of them may be the one, except in
-- a scratch build.
extIncludedFiles :: Paths -> FilePath -> B.ByteString -> [CRef] -> IO [(FilePath, B.ByteString)]
extIncludedFiles paths = reachedFiles cFileRefs (resolveCRef (projPath paths)) paths

-- | The project files that an .ext.zig reaches through its imports and
-- embeds and theirs, as extIncludedFiles finds those of an .ext.c.
zigImportedFiles :: Paths -> FilePath -> B.ByteString -> IO [(FilePath, B.ByteString)]
zigImportedFiles paths file bytes = reachedFiles zigFileRefs resolveZigRef paths file bytes []

-- | The project files that the file 'ext' reaches, given how a file of its
-- language refers to others ('refsOf') and which file a reference reads
-- ('resolve').
reachedFiles :: (B.ByteString -> ([CRef], Bool)) -> (FilePath -> CRef -> IO (Maybe FilePath))
             -> Paths -> FilePath -> B.ByteString -> [CRef] -> IO [(FilePath, B.ByteString)]
reachedFiles refsOf resolve paths ext bytes extra = do
    let region = clean (if isTmp paths then srcDir paths else projPath paths)
        out    = clean (projOut paths)
    regionC <- canonical region
    outC    <- canonical out
    selfC   <- canonical ext
    let inside path canon = (clean path `isUnder` region || canon `isUnder` regionC)
                            && not (clean path `isUnder` out || canon `isUnder` outC)
        key path canon
          | clean path `isUnder` region = makeRelative region (clean path)
          | otherwise                   = makeRelative regionC canon
        (refs, computed) = refsOf bytes
        go _ found anyComputed [] = return (found, anyComputed)
        go seen found anyComputed ((_, []) : queue) = go seen found anyComputed queue
        go seen found anyComputed ((includer, ref : refs') : queue) = do
          resolved <- resolve includer ref
          next     <- case resolved of
                        Nothing   -> return Nothing
                        Just path -> do
                          canon <- canonical path
                          if not (inside path canon) || S.member canon seen
                            then return Nothing
                            else fmap ((,,) path canon) <$> readMaybe path
          let rest = (includer, refs') : queue
          case next of
            Nothing                     -> go seen found anyComputed rest
            Just (path, canon, content) -> do
              let (refs'', computed') = refsOf content
                  follow              = crFollow ref
              go (S.insert canon seen) (M.insert (key path canon) (SHA256.hash content) found)
                 (anyComputed || (follow && computed'))
                 (if follow then rest ++ [(path, refs'')] else rest)
    (found, anyComputed) <- go (S.singleton selfC) M.empty computed [(ext, refs ++ extra)]
    others <- if anyComputed && not (isTmp paths)
                then do
                  files   <- sourceFiles S.empty (clean (srcDir paths))
                  entries <- forM files $ \file -> do
                               canon <- canonical file
                               if canon == selfC || not (inside file canon)
                                 then return Nothing
                                 else fmap (\content -> (key file canon, SHA256.hash content)) <$> readMaybe file
                  return (M.fromList (catMaybes entries))
                else return M.empty
    return (M.toAscList (M.union found others))
  where
    clean = collapseDots . normalise

    canonical :: FilePath -> IO FilePath
    canonical path = either (\(_ :: IOException) -> clean path) id <$> try (canonicalizePath path)

    readMaybe :: FilePath -> IO (Maybe B.ByteString)
    readMaybe path = either (\(_ :: IOException) -> Nothing) Just <$> try (B.readFile path)

    -- Every file under a directory that may hold C: no Acton source, nothing
    -- that an editor leaves next to the files it saves and no --tydb copy.
    -- A linked directory is followed unless it leads back to a directory on
    -- the way to it, and an entry that cannot be read, or is gone by the
    -- time it is looked at, is left out.
    sourceFiles visited dir = do
      dirC <- canonical dir
      if S.member dirC visited then return [] else do
        names <- either (\(_ :: IOException) -> []) id <$> try (listDirectory dir)
        let kept = [ dir </> name | name <- names, not (isScratchFile name), not (isInterfaceCopy (dir </> name)) ]
        kinds <- forM kept $ \path -> do
          isDir  <- doesDirectoryExist path
          isFile <- doesFileExist path
          return (path, isDir, isFile)
        nested <- concat <$> mapM (sourceFiles (S.insert dirC visited)) [ path | (path, True, _) <- kinds ]
        return ([ path | (path, False, True) <- kinds, not (isActFile path) ] ++ nested)

-- | The hash of an .ext.c, given its own content hash, together with the
-- project files it reaches.  An .ext.c that reaches none keeps its own
-- content hash.
extClosureHash :: B.ByteString -> [(FilePath, B.ByteString)] -> B.ByteString
extClosureHash own []      = own
extClosureHash own entries = SHA256.hash (BL.toStrict (encode ("ext.c includes" :: String, own, entries)))

-- | The hash of an .ext.zig, given its own content hash, together with the
-- project files it reaches.  It never equals the hash of an .ext.c.
zigClosureHash :: B.ByteString -> [(FilePath, B.ByteString)] -> B.ByteString
zigClosureHash own entries = SHA256.hash (BL.toStrict (encode ("ext.zig imports" :: String, own, entries)))
