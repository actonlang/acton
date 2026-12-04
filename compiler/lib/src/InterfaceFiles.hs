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

{-# LANGUAGE DeriveGeneric, ScopedTypeVariables #-}
-- Acton Interface (.tydb) Files
--
-- Purpose
-- - Cache compiled module information so later builds can avoid unnecessary
--   work by reading a small header instead of decoding large structures.
-- - If a .tydb cannot be decoded or the version mismatches, the caller must
--   treat the module as out-of-date and recompile from source.
--
-- On-disk layout
-- A .tydb is an LMDB directory environment (containing data.mdb and lock.mdb)
-- holding a single unnamed database. Each field below is one key; values are
-- encoded with persist. The persist format is used as a trusted local cache
-- encoding, not as a stable cross-machine interchange format. Where the old
-- .ty format wrote one blob in a fixed order, here every field is an
-- independently addressable key.
--
--   Module-level keys (one each):
--     "version"        :: [Int]                       -- Acton.Syntax.version
--     "compiler"       :: String                      -- the build of the compiler that wrote it
--                                                     --   (GlobalOptions.compilerIdentity)
--     "meta"           :: ( Maybe SourceFileMeta      -- cached source stat metadata (Nothing for an
--                                                     --   editor overlay or a module with an .ext.c)
--                         , ByteString                -- moduleSrcBytesHash: SHA-256 of raw source,
--                                                     --   combined with that of its .ext.c, and of the
--                                                     --   files it includes, if any (Acton.ExtSource),
--                                                     --   and with the paths and SHA-256 of its
--                                                     --   embedded files, if any
--                         , ByteString                -- modulePubHash: structural hash of public NameInfo
--                                                     --   (doc-free) + imports' pub hashes
--                         , ByteString )              -- moduleImplHash: structural hash of per-name impl hashes
--     "embeds"         :: [EmbeddedFile]              -- each file that an embed expression names, once,
--                                                     --   sorted by path, with the stat taken before its
--                                                     --   content was read
--     "imports"        :: [(A.ModName, ByteString)]   -- dependency module and pub hash used
--     "source-imports" :: [(A.ModName, Maybe A.ModName)]
--                                                     -- each import as the source writes it, with the
--                                                     --   module of the build that it named, if any
--     "deps"           :: [DepModuleInfo]              -- dependency modules with pub/impl hashes
--     "roots"          :: [A.Name]                    -- root actors (e.g. main or test_main)
--     "tests"          :: [String]                    -- discovered test names
--     "doc"            :: Maybe String                -- module docstring
--     "name-count"     :: Int                         -- number of NameInfo entries (see name-order)
--     "public-names"   :: [A.Name]                    -- public top-level names, in TEnv order
--     "constructors"   :: [A.Name]                    -- public class/protocol/actor names
--     "actors"         :: [A.Name]                    -- public actor names
--     "stmt-count"     :: Int                         -- number of typed top-level statements
--     "stmt-has-not-impl" :: Bool                     -- any statement contains NotImplemented
--     "escape-summaries" :: EscapeSummaries          -- escape summaries of top-level functions and actors
--     "module-header"  :: (A.ModName, Imports, Maybe String)
--                                                     -- typed module name, imports, docstring
--
--   Per-name keys (NameInfo / TEnv, one set per name):
--     "name-order/<NNN>"   :: ByteString              -- name-key suffix, in TEnv order (NNN = padIndex)
--     "name-info/<suffix>" :: (A.Name, I.NameInfo)    -- the name and its type/name environment entry
--     "name-hash/<suffix>" :: NameHashInfo            -- per-name src/pub/impl hashes + local deps
--                                                     -- + owned statement indexes
--
--   Per-dependency keys:
--     "deps/<module>"          :: [DepNameInfo]        -- dependency names with pub/impl hashes
--     "deps/<module>/<suffix>" :: DepUsers             -- local names that use one dependency name
--
--   Per-extension keys:
--     "ext-by-class/<suffix>"       :: (A.Name, [A.Name]) -- class name to extension names
--     "ext-by-protocol/<suffix>"    :: (A.Name, [A.Name]) -- protocol name to extension names
--
--   Per-query index keys:
--     "con-attr/<suffix>"     :: [A.Name]             -- class/actor names declaring an attribute
--     "proto-attr/<suffix>"   :: [A.Name]             -- protocol names declaring an attribute
--     "descendants/<suffix>"  :: [A.Name]             -- class/protocol names below a constructor
--     "ext-proto/<suffix>"    :: [A.Name]             -- extension names implementing a protocol
--     "ext-type/<suffix>"     :: [A.Name]             -- extension names for a type/class
--
--   Per-statement keys (typed Module body):
--     "stmt/<NNN>"     :: A.Stmt                      -- one typed top-level statement (NNN = padIndex)
--
-- <suffix> encodes the semantic name: "p/<text>" for plain safe names (used as
-- the key verbatim) or "h/<sha256hex>" for long or unsafe names. See nameKeySuffix.
--
-- Rationale for the keyed layout
-- - Keep the small validity/header fields (version, meta, dependency hashes, roots, tests,
--   doc, name-hashes) as their own keys so callers can validate and reuse a cache
--   entry, or do freshness/dependency checks, without decoding the large NameInfo
--   and typed Module sections (readHeaderSummary vs readFile).
-- - Store NameInfo and the typed module body as explicitly-ordered entries
--   (name-order/... and stmt/...) rather than relying on LMDB cursor order, so a
--   full read reconstructs the exact original ordering -- and so later work can
--   move from full reconstruction to selective per-name lookup without changing
--   the outer cache boundary.

module InterfaceFiles
  ( NameHashInfo(..)
  , EscapeSummaries
  , DepModuleInfo(..)
  , DepNameInfo(..)
  , DepUsers(..)
  , SourceFileMeta(..)
  , EmbeddedFile(..)
  , StoredModule(..)
  , HeaderSummary(..)
  , TyCacheInvalid(..)
  , InterfaceDB
  , interfaceExt
  , interfacePath
  , interfaceExists
  , interfaceModifiedTime
  , interfaceModifiedTimeNs
  , posixNanoseconds
  , copyInterface
  , listInterfaceDirsRecursive
  , registerSystemTypeRoots
  , keyNameInfo
  , keyNameHash
  , readDepNames
  , readDepUsers
  , readNameHashMaybe
  , readModuleHashesMaybe
  , readNameHashesMaybe
  , readFile
  , readModuleIface
  , readNameHashes
  , readStmtHasNotImpl
  , readHeaderSummary
  , tryReadHeaderSummary
  , readFailureText
  , readExtensionsByClass
  , readExtensionsByProtocol
  , readFileMaybe
  , openInterfaceDB
  , openInterfaceDBMaybe
  , readInterfaceDBModuleInfo
  , readInterfaceDBNameInfoMaybe
  , readInterfaceDBPublicNames
  , readInterfaceDBConstructors
  , readInterfaceDBActors
  , readInterfaceDBConAttr
  , readInterfaceDBProtoAttr
  , readInterfaceDBDescendants
  , readInterfaceDBExtByProto
  , readInterfaceDBExtByType
  , readInterfaceDBEscapeSummaries
  , readSelectedModule
  , TyDbWriteProgress(..)
  , writeFile
  , writeFileWithProgress
  , writeFileWithVersion
  , updateSourceMeta
  , updateEmbeds
  , updateImplRefresh
  ) where

import Prelude hiding (readFile, writeFile)
import Control.DeepSeq (NFData, rnf)
import qualified Control.Exception as E
import Control.Concurrent (getNumCapabilities, runInBoundThread, threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B
import Data.Char (toLower)
import qualified Data.List
import qualified Data.Set
import Data.List (foldl')
import qualified Data.HashMap.Strict as HashMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Persist as Persist
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Short as TS
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime)
import qualified Database.LMDB.Raw as LMDB
import qualified Acton.Syntax as A
import qualified Acton.NameInfo as I
import Acton.Names (isPublicName)
import qualified Acton.Names as Names
import Utils (SrcLoc(NoLoc), chunksOf, trySync)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek)
import GHC.Generics (Generic)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, getModificationTime, listDirectory, removeFile, removePathForcibly, renameDirectory)
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath ((</>), addTrailingPathSeparator, dropExtension, normalise, takeDirectory, takeExtension, takeFileName)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (deviceID, fileAccess, fileID, getFileStatus, modificationTimeHiRes, setFileMode)
import System.Posix.Process (getProcessID)

data NameHashInfo = NameHashInfo
  { nhName     :: A.Name
  , nhSrcHash  :: BS.ByteString
  , nhPubHash  :: BS.ByteString
  , nhImplHash :: BS.ByteString
  -- The name's OWN contribution to nhImplHash, before combining with the
  -- hashes of its local and external deps. Storing it lets an impl-hash
  -- refresh recombine hashes from rows alone -- no re-read of the typed
  -- module, no re-parse and no dependency re-walk.
  , nhOwnImplHash :: BS.ByteString
  , nhPubLocalDeps  :: [A.Name]
  , nhImplLocalDeps :: [A.Name]
  , nhPubDeps  :: [(A.QName, BS.ByteString)]
  , nhImplDeps :: [(A.QName, BS.ByteString)]
  , nhStmtIndices :: [Int]
  } deriving (Show, Eq, Generic)

instance Persist.Persist NameHashInfo
instance NFData NameHashInfo

-- | Internal parameter escape summaries of a module's top-level functions
-- and actors.  The path is the one-element path of the function (for
-- example @[f]@).  The Boolean is True for MayEscape and False for
-- NoEscape.  Compile.hs folds each function's escape bits into that
-- name's public hash.
type EscapeSummaries = [([A.Name], [(A.Name, Bool)])]

data DepModuleInfo = DepModuleInfo
  { dmiModule   :: A.ModName
  , dmiPubHash  :: BS.ByteString
  , dmiImplHash :: BS.ByteString
  } deriving (Show, Eq, Generic)

instance Persist.Persist DepModuleInfo
instance NFData DepModuleInfo

data DepNameInfo = DepNameInfo
  { dniName     :: A.Name
  , dniPubHash  :: BS.ByteString
  , dniImplHash :: BS.ByteString
  } deriving (Show, Eq, Generic)

instance Persist.Persist DepNameInfo
instance NFData DepNameInfo

data DepUsers = DepUsers
  { duPubUsers  :: [A.Name]
  , duImplUsers :: [A.Name]
  } deriving (Show, Eq, Generic)

instance Persist.Persist DepUsers
instance NFData DepUsers

emptyDepUsers :: DepUsers
emptyDepUsers = DepUsers [] []

data ExtensionIndex = ExtensionIndex
  { extByClass      :: Map.Map A.Name [A.Name]
  , extByProtocol   :: Map.Map A.Name [A.Name]
  } deriving (Show, Eq)

data SourceFileMeta = SourceFileMeta
  { sfmMTimeNs :: Integer
  , sfmCTimeNs :: Integer
  , sfmSize    :: Integer
  , sfmDevice  :: Maybe Integer
  , sfmInode   :: Maybe Integer
  } deriving (Show, Eq, Generic)

instance Persist.Persist SourceFileMeta
instance NFData SourceFileMeta

-- | A file that an embed expression of a module names: its path as written,
-- the size and the SHA-256 of its content, as 64 hexadecimal digits, and the
-- stat of the file, taken before the content was read.
data EmbeddedFile = EmbeddedFile
  { embeddedPath   :: FilePath
  , embeddedSize   :: Integer
  , embeddedSha256 :: String
  , embeddedStat   :: SourceFileMeta
  } deriving (Show, Eq, Generic)

instance Persist.Persist EmbeddedFile
instance NFData EmbeddedFile

data TyDbWriteProgress = TyDbWriteProgress
  { tyDbWriteProgressLabel :: String
  , tyDbWriteProgressRatio :: Double
  } deriving (Show, Eq)

-- | The module-level keys, every name's interface and own hashes, and the
-- typed module of a .tydb, as readFile decodes them.  The escape summaries
-- and the dependency rows are not part of it.
data StoredModule = StoredModule
  { storedInterface     :: I.NModule                      -- the typed module's imports, every NameInfo in TEnv order, and the docstring
  , storedTyped         :: A.Module
  , storedCompiler      :: String                         -- the build of the compiler that wrote it
  , storedSourceMeta    :: Maybe SourceFileMeta
  , storedSourceHash    :: BS.ByteString
  , storedPubHash       :: BS.ByteString
  , storedImplHash      :: BS.ByteString
  , storedEmbeds        :: [EmbeddedFile]
  , storedImports       :: [(A.ModName, BS.ByteString)]
  , storedSourceImports :: [(A.ModName, Maybe A.ModName)] -- each import as written, with the module of the build that it named
  , storedDepModules    :: [DepModuleInfo]
  , storedNames         :: [NameHashInfo]                 -- nhPubDeps and nhImplDeps empty: those live in the deps rows
  , storedRoots         :: [A.Name]
  , storedTests         :: [String]
  , storedDoc           :: Maybe String
  } deriving (Show, Eq)

-- | The small module-level keys of a .tydb, which readHeaderSummary decodes
-- without touching any per-name or per-statement row, and the modification
-- time of the .tydb when they were read, in POSIX nanoseconds.  A stat that
-- the header records is trusted only for a file that is older than that.
data HeaderSummary = HeaderSummary
  { summaryModified   :: Integer
  , summaryCompiler   :: String                           -- the build of the compiler that wrote it
  , summarySourceMeta :: Maybe SourceFileMeta
  , summarySourceHash :: BS.ByteString
  , summaryPubHash    :: BS.ByteString
  , summaryImplHash   :: BS.ByteString
  , summaryEmbeds     :: [EmbeddedFile]
  , summaryImports    :: [(A.ModName, BS.ByteString)]
  , summarySourceImports :: [(A.ModName, Maybe A.ModName)]  -- each import as written, with the module of the build that it named
  , summaryDepModules :: [DepModuleInfo]
  , summaryNameCount  :: Int
  , summaryRoots      :: [A.Name]
  , summaryTests      :: [String]
  , summaryDoc        :: Maybe String
  } deriving (Show, Eq)

type TyMeta =
  ( Maybe SourceFileMeta
  , BS.ByteString
  , BS.ByteString
  , BS.ByteString
  )

-- | A handle for selective per-name and per-index lookups in one module's
-- .tydb: the version is validated once at open, and each lookup runs a short
-- read transaction on the shared per-path environment.
newtype InterfaceDB = InterfaceDB FilePath

instance Show InterfaceDB where
    show (InterfaceDB path) = "InterfaceDB " ++ path

-- Note: tests are stored in the header to support listing without compiling
--       or executing test binaries.

interfaceExt :: String
interfaceExt = ".tydb"

interfacePath :: FilePath -> A.ModName -> FilePath
interfacePath root mn = foldl (</>) root (A.modPath mn) ++ interfaceExt

dataFilePath :: FilePath -> FilePath
dataFilePath path = path </> "data.mdb"

lockFilePath :: FilePath -> FilePath
lockFilePath path = path </> "lock.mdb"

-- The raw LMDB binding can race when several threads open environments at once.
lmdbOpenLock :: MVar ()
{-# NOINLINE lmdbOpenLock #-}
lmdbOpenLock = unsafePerformIO (newMVar ())

-- LMDB does not support opening the same environment twice in one process.
-- Exclusive users (writers, env copies) serialize on a per-path lock and own
-- the only environment while they run. Readers share one cached read-only
-- environment per path, tracked in sharedEnvs with an active-reader count;
-- exclusive users retire the cached environment and wait for its readers to
-- drain before opening their own, so the process never holds two
-- environments for one path.
interfaceLocks :: MVar (Map.Map FilePath (MVar ()))
{-# NOINLINE interfaceLocks #-}
interfaceLocks = unsafePerformIO (newMVar Map.empty)

systemTypeRoots :: MVar [FilePath]
{-# NOINLINE systemTypeRoots #-}
systemTypeRoots = unsafePerformIO (newMVar [])

registerSystemTypeRoots :: [FilePath] -> IO ()
registerSystemTypeRoots roots =
    modifyMVar systemTypeRoots $ \old ->
      return (foldl' addRoot old (map normalise roots), ())
  where
    addRoot acc root
      | root `elem` acc = acc
      | otherwise       = root : acc

data SharedEnv = SharedEnv
  { seEnv :: LMDB.MDB_env
  , seIdent :: Maybe (Integer, Integer)
  , seReaders :: Int
  , seRetiring :: Bool
  }

data SharedEnvClaim = Claimed SharedEnv | Retiring | Absent

-- Identify the data file behind a path, so a cached environment whose file
-- was removed and recreated (a new inode) is not mistaken for current.
envFileIdent :: FilePath -> IO (Maybe (Integer, Integer))
envFileIdent path =
    (do st <- getFileStatus (dataFilePath path)
        return (Just (fromIntegral (deviceID st), fromIntegral (fileID st))))
      `E.catch` \e -> if isDoesNotExistError e then return Nothing else E.throwIO e

sharedEnvs :: MVar (Map.Map FilePath SharedEnv)
{-# NOINLINE sharedEnvs #-}
sharedEnvs = unsafePerformIO (newMVar Map.empty)

traceTydbReads :: Bool
traceTydbReads =
    unsafePerformIO $ maybe False (not . null) <$> lookupEnv "ACTON_TYDB_TRACE_READS"
{-# NOINLINE traceTydbReads #-}

traceTydbRead :: String -> FilePath -> String -> IO ()
traceTydbRead op path detail =
    when traceTydbReads $
      hPutStrLn stderr (unwords ["tydb-read", op, path, detail])

interfaceExists :: FilePath -> IO Bool
interfaceExists = doesDirectoryExist

interfaceModifiedTime :: FilePath -> IO UTCTime
interfaceModifiedTime path = getModificationTime (dataFilePath path)

interfaceModifiedTimeNs :: FilePath -> IO Integer
interfaceModifiedTimeNs path = do
    st <- getFileStatus (dataFilePath path)
    return (posixNanoseconds (modificationTimeHiRes st))

-- | A POSIX time in whole nanoseconds, rounded down.  Stored source metadata
-- is compared with == against a fresh stat, and modification times are
-- ordered against the .tydb's, so every such time is converted by this one
-- function.
posixNanoseconds :: POSIXTime -> Integer
posixNanoseconds t = floor (toRational t * 1000000000)

-- | Copy the environment at src to dst. LMDB's copy writes the meta pages
-- first and the data pages after them, so a copy made at dst itself would be
-- a cut-short data.mdb while it runs, and for good if it is interrupted (a
-- full volume, a kill); see checkDataFileLength. The copy is made in a new
-- directory next to dst and renamed into place, so dst is either whole or
-- absent. When the rename fails because another build put its copy at dst
-- meanwhile, that copy stays.
copyInterface :: FilePath -> FilePath -> IO ()
copyInterface src dst =
    E.bracketOnError (newCopyDirectory dst) removeQuietly $ \tmp -> do
      mapSize <- readMapSize src
      runInLmdbThread $
        withEnv src True mapSize $ \env ->
          LMDB.mdb_env_copy env tmp
      setReadableInterfacePermissions tmp
      removeQuietly dst
      renameDirectory tmp dst `E.catch` \err -> do
        installed <- doesDirectoryExist dst
        unless installed $ E.throwIO (err :: E.IOException)
        removeQuietly tmp
  where
    removeQuietly path = removePathForcibly path `E.catch` \(_ :: E.IOException) -> return ()

-- | A new, empty directory next to an interface copy at path, to make the
-- copy in. Its name ends in interfaceExt like the copy's own, so the watch
-- and the .ext.c include scan skip it as they skip the copy
-- (Acton.Project.isInterfaceCopy). It is hidden, so a copy that a kill
-- leaves behind stays out of listings, and it holds a character that no
-- module name does, so it is never the copy of a module.
newCopyDirectory :: FilePath -> IO FilePath
newCopyDirectory path = do
    createDirectoryIfMissing True (takeDirectory path)
    pid <- getProcessID
    let attempt :: Int -> IO FilePath
        attempt n = do
          let name = "." ++ takeFileName (dropExtension path) ++ ".copy-" ++ show pid ++ "-" ++ show n ++ interfaceExt
              dir = takeDirectory path </> name
          created <- E.try (createDirectory dir)
          case created of
            Right () -> return dir
            Left err
              | isAlreadyExistsError err -> attempt (n + 1)
              | otherwise -> E.throwIO err
    attempt 0

listInterfaceDirsRecursive :: FilePath -> IO [FilePath]
listInterfaceDirsRecursive root = do
    entries <- listDirectory root
    fmap concat $ forM entries $ \entry -> do
      let path = root </> entry
      isDir <- doesDirectoryExist path
      if not isDir
        then return []
        else if takeExtension path == interfaceExt
               then return [path]
               else listInterfaceDirsRecursive path

-- | A .tydb cache entry that is absent, stale, or structurally unusable -- a
-- genuine cache miss that should trigger recompilation. Deliberately distinct
-- from a transient or environmental failure to read the cache (e.g. a
-- concurrent LMDB error): those must propagate rather than be silently mistaken
-- for "interface missing", which is what produced misleading
-- "not found or unreadable" diagnostics.
newtype TyCacheInvalid = TyCacheInvalid String deriving Show

instance E.Exception TyCacheInvalid

versionMismatch :: [Int] -> IO a
versionMismatch vs =
    E.throwIO (TyCacheInvalid (".tydb version mismatch: file has " ++ show vs ++ ", expected " ++ show A.version))

decodeStrict :: Persist.Persist a => String -> BS.ByteString -> IO a
decodeStrict label bs =
    case Persist.decode bs of
      Left err -> E.throwIO (TyCacheInvalid ("Failed to decode .tydb " ++ label ++ ": " ++ err))
      Right v -> return v

encodeStrict :: Persist.Persist a => a -> BS.ByteString
encodeStrict = Persist.encode

key :: String -> BS.ByteString
key = B.pack

keyVersion, keyCompiler, keyMeta, keyEmbeds, keyImports, keySourceImports, keyDeps, keyRoots, keyTests, keyDoc, keyNameCount, keyPublicNames, keyConstructors, keyActors, keyStmtCount, keyStmtHasNotImpl, keyEscapeSummaries, keyModuleHeader :: BS.ByteString
keyVersion      = key "version"
keyCompiler     = key "compiler"
keyMeta         = key "meta"
keyEmbeds       = key "embeds"
keyImports      = key "imports"
keySourceImports = key "source-imports"
keyDeps         = key "deps"
keyRoots        = key "roots"
keyTests        = key "tests"
keyDoc          = key "doc"
keyNameCount    = key "name-count"
keyPublicNames  = key "public-names"
keyConstructors = key "constructors"
keyActors       = key "actors"
keyStmtCount    = key "stmt-count"
keyStmtHasNotImpl = key "stmt-has-not-impl"
keyEscapeSummaries = key "escape-summaries"
keyModuleHeader = key "module-header"

padIndex :: Int -> String
padIndex i =
    let s = show i
    in replicate (12 - length s) '0' ++ s

plainNameKeyLimit :: Int
plainNameKeyLimit = 400

plainKeyRaw :: BS.ByteString -> Bool
plainKeyRaw raw =
    BS.length raw <= plainNameKeyLimit && BS.all safe raw
  where
    safe w =
        w > 32 && w < 127 && w /= 47

safeKeySuffix :: BS.ByteString -> BS.ByteString
safeKeySuffix raw =
    if plainKeyRaw raw
      then B.concat [key "p/", raw]
      else B.concat [key "h/", Base16.encode (SHA256.hash raw)]

nameKeySuffix :: A.Name -> BS.ByteString
nameKeySuffix n =
    safeKeySuffix (TS.toByteString (A.nameText n))

moduleKeySuffix :: A.ModName -> BS.ByteString
moduleKeySuffix mn =
    let raw = TE.encodeUtf8 (T.pack (A.modNameToString mn))
    in if plainKeyRaw raw
         then raw
         else B.concat [key "h/", Base16.encode (SHA256.hash raw)]

keyNameInfo :: A.Name -> BS.ByteString
keyNameInfo n = B.concat [key "name-info/", nameKeySuffix n]

keyNameInfoSuffix :: BS.ByteString -> BS.ByteString
keyNameInfoSuffix suffix = B.concat [key "name-info/", suffix]

keyNameOrder :: Int -> BS.ByteString
keyNameOrder i = B.pack ("name-order/" ++ padIndex i)

keyNameHashPrefix :: BS.ByteString
keyNameHashPrefix = key "name-hash/"

keyNameHash :: A.Name -> BS.ByteString
keyNameHash n = B.concat [keyNameHashPrefix, nameKeySuffix n]

keyDepModule :: A.ModName -> BS.ByteString
keyDepModule mn = B.concat [key "deps/", moduleKeySuffix mn]

keyDepName :: A.ModName -> A.Name -> BS.ByteString
keyDepName mn n = B.concat [keyDepModule mn, key "/", nameKeySuffix n]

keyExtByClassPrefix, keyExtByProtocolPrefix :: BS.ByteString
keyExtByClassPrefix      = key "ext-by-class/"
keyExtByProtocolPrefix   = key "ext-by-protocol/"

keyExtByClass :: A.Name -> BS.ByteString
keyExtByClass n = B.concat [keyExtByClassPrefix, nameKeySuffix n]

keyExtByProtocol :: A.Name -> BS.ByteString
keyExtByProtocol n = B.concat [keyExtByProtocolPrefix, nameKeySuffix n]

keyStmt :: Int -> BS.ByteString
keyStmt i = B.pack ("stmt/" ++ padIndex i)

keyConAttr :: A.Name -> BS.ByteString
keyConAttr n = B.concat [key "con-attr/", nameKeySuffix n]

keyProtoAttr :: A.Name -> BS.ByteString
keyProtoAttr n = B.concat [key "proto-attr/", nameKeySuffix n]

keyDescendants :: A.QName -> BS.ByteString
keyDescendants qn = B.concat [key "descendants/", qNameKeySuffix qn]

keyExtProto :: A.QName -> BS.ByteString
keyExtProto qn = B.concat [key "ext-proto/", qNameKeySuffix qn]

keyExtType :: A.QName -> BS.ByteString
keyExtType qn = B.concat [key "ext-type/", qNameKeySuffix qn]

-- QName keys hash a location-free encoding so the same semantic name always
-- maps to the same key regardless of where it occurred in the source.
qNameKeySuffix :: A.QName -> BS.ByteString
qNameKeySuffix qn = Base16.encode (SHA256.hash (encodeStrict (stripQNameKeyLocs qn)))

stripQNameKeyLocs :: A.QName -> A.QName
stripQNameKeyLocs (A.QName m n) = A.QName (stripModNameKeyLocs m) (stripNameKeyLocs n)
stripQNameKeyLocs (A.NoQ n)     = A.NoQ (stripNameKeyLocs n)
stripQNameKeyLocs (A.GName m n) = A.GName (stripModNameKeyLocs m) (stripNameKeyLocs n)

stripModNameKeyLocs :: A.ModName -> A.ModName
stripModNameKeyLocs (A.ModName ns) = A.ModName (map stripNameKeyLocs ns)

stripNameKeyLocs :: A.Name -> A.Name
stripNameKeyLocs (A.Name _ s)     = A.Name NoLoc s
stripNameKeyLocs (A.Derived n n') = A.Derived (stripNameKeyLocs n) (stripNameKeyLocs n')
stripNameKeyLocs n@A.Internal{}   = n

withVal :: BS.ByteString -> (LMDB.MDB_val -> IO a) -> IO a
withVal bs f =
    BS.useAsCStringLen bs $ \(ptr, len) ->
      f (LMDB.MDB_val (fromIntegral len) (castPtr ptr))

copyVal :: LMDB.MDB_val -> IO BS.ByteString
copyVal (LMDB.MDB_val len ptr) =
    BS.packCStringLen (castPtr ptr, fromIntegral len)

withEnv :: FilePath -> Bool -> Int -> (LMDB.MDB_env -> IO a) -> IO a
withEnv path readOnly mapSize action = do
    cpath <- canonicalizePath path
    withInterfaceLockC cpath $ do
      evictSharedEnv cpath
      E.bracket (openEnvWithRetry path readOnly mapSize) LMDB.mdb_env_close action

openEnvWithRetry :: FilePath -> Bool -> Int -> IO LMDB.MDB_env
openEnvWithRetry path readOnly mapSize =
    withMVar lmdbOpenLock $ \_ -> openWithRetry lmdbTransientMaxAttempts
  where
    -- Concurrent opens of the same env race on lock.mdb setup, which surfaces as
    -- a transient OS-level mdb_env_open failure (e.g. ENOENT) that resolves on
    -- retry. LMDB-semantic failures (corruption, version mismatch) are not
    -- transient and propagate immediately to the cache-miss / recompile path.
    openWithRetry attempt = do
      env <- LMDB.mdb_env_create
      let configure = do LMDB.mdb_env_set_mapsize env mapSize
                         openEnv env
                         checkDataFileLength path env
      r <- E.try (configure `E.onException` LMDB.mdb_env_close env)
      case r of
        Right () -> return env
        Left (err :: LMDB.LMDB_Error)
          | attempt > 1 && isTransientLmdbOsError err ->
              threadDelay lmdbTransientRetryDelayUs >> openWithRetry (attempt - 1)
          | otherwise -> E.throwIO err
    openEnv env
      | readOnly  = do
          flags <- readOnlyOpenFlags path
          LMDB.mdb_env_open env path flags
      | otherwise = LMDB.mdb_env_open env path []

-- | Fail with MDB_CORRUPTED when data.mdb ends before the last page that its
-- newest meta page names.
--
-- LMDB maps the file up to that last page whatever the file's length, and a
-- read of a mapped page past the end of the file raises SIGBUS ("FS pagein
-- error"), which kills the process: every build that opens such a .tydb dies
-- with exit status 138 and no message. A data.mdb that LMDB wrote always
-- reaches its last page: a commit writes its pages before the meta page that
-- names them, and only the page merges of a delete leave pages below the
-- last one unwritten, while the .tydb writers here only clear and put. A
-- shorter file was cut by something else: a copy that was interrupted, or
-- that is still running, or a truncation. As MDB_CORRUPTED it is a cache miss
-- to readers (isTyCacheMiss) and is replaced by the writer (writeEntries),
-- before any read of the missing pages. A data.mdb that is gone by the time
-- of the check was replaced by another build; the environment keeps the file
-- it opened, as it did before this check.
checkDataFileLength :: FilePath -> LMDB.MDB_env -> IO ()
checkDataFileLength path env = do
    info <- LMDB.mdb_env_info env
    stat <- LMDB.mdb_env_stat env
    let needed = (toInteger (LMDB.me_last_pgno info) + 1) * toInteger (LMDB.ms_psize stat)
    size <- E.try (getFileSize (dataFilePath path))
    case size of
      Left err
        | isDoesNotExistError err -> return ()
        | otherwise -> E.throwIO err
      Right actual ->
        when (actual < needed) $
          E.throwIO LMDB.LMDB_Error
            { LMDB.e_context = "mdb_env_open"
            , LMDB.e_description = dataFilePath path ++ " is cut short: " ++ show actual
                                     ++ " bytes, but its last page ends at byte " ++ show needed
            , LMDB.e_code = Right LMDB.MDB_CORRUPTED
            }

-- A transient LMDB failure is an OS-level error (Either Left, a raw errno) from
-- lock-table setup/use under concurrent readers. LMDB-semantic errors (Either
-- Right MDB_*) are not transient and must not be retried.
isTransientLmdbOsError :: LMDB.LMDB_Error -> Bool
isTransientLmdbOsError err =
    case LMDB.e_code err of
      Left _  -> True
      Right _ -> False

-- Choose read-only open flags. Project and dependency caches may be rewritten
-- by a concurrent acton process, so they MUST keep LMDB's lock table for
-- reader/writer safety (the lock.mdb open race there is handled by retrying the
-- open). Selected Acton system type roots are immutable runtime input, so
-- bundled base/std interfaces are read without lock-table state.
readOnlyOpenFlags :: FilePath -> IO [LMDB.MDB_EnvFlag]
readOnlyOpenFlags path = do
    noLock <- isUnderImmutableInterfaceRoot path
    return $ if noLock
               then [LMDB.MDB_RDONLY, LMDB.MDB_NOLOCK]
               else [LMDB.MDB_RDONLY]

actonDistributionRoot :: FilePath
{-# NOINLINE actonDistributionRoot #-}
actonDistributionRoot =
    unsafePerformIO $ do
      exe <- getExecutablePath
      canonicalizePath (takeDirectory exe </> "..")

isUnderImmutableInterfaceRoot :: FilePath -> IO Bool
isUnderImmutableInterfaceRoot path = do
    cpath <- canonicalizePath path
    roots <- withMVar systemTypeRoots return
    return (any (`containsPath` cpath) (actonDistributionRoot : roots))
  where
    containsPath root child =
      let rootDir = addTrailingPathSeparator root
      in child == root || rootDir `Data.List.isPrefixOf` child

lmdbTransientMaxAttempts :: Int
lmdbTransientMaxAttempts = 10

lmdbTransientRetryDelayUs :: Int
lmdbTransientRetryDelayUs = 20000

withInterfaceLock :: FilePath -> IO a -> IO a
withInterfaceLock path action = do
    cpath <- canonicalizePath path
    withInterfaceLockC cpath action

withInterfaceLockC :: FilePath -> IO a -> IO a
withInterfaceLockC cpath action = do
    lock <- modifyMVar interfaceLocks $ \locks ->
      case Map.lookup cpath locks of
        Just lock -> return (locks, lock)
        Nothing -> do
          lock <- newMVar ()
          return (Map.insert cpath lock locks, lock)
    withMVar lock $ \_ -> action

-- Claim the shared read environment for a path, opening it on first use. The
-- open runs under the per-path lock so it cannot race an exclusive user; a
-- retiring entry is waited out, since its last reader closes it.
acquireSharedEnv :: FilePath -> FilePath -> IO LMDB.MDB_env
acquireSharedEnv cpath path = do
    ident <- envFileIdent path
    claim <- claimSharedEnv cpath
    case claim of
      Claimed se
        | seIdent se == ident -> return (seEnv se)
        | otherwise -> do
            -- The file behind the cached environment was replaced.
            retireSharedEnv cpath
            releaseSharedEnv cpath
            acquireSharedEnv cpath path
      Retiring -> threadDelay lmdbTransientRetryDelayUs >> acquireSharedEnv cpath path
      Absent -> do
        mopened <- withInterfaceLockC cpath $ do
          claim' <- claimSharedEnv cpath
          case claim' of
            Claimed se -> return (Just (seEnv se))
            Retiring -> return Nothing
            Absent -> do
              -- The binding adds MDB_NOTLS implicitly, so reader slots follow
              -- transactions rather than the transient bound threads they run
              -- on.
              mapSize <- readMapSize path
              env <- openEnvWithRetry path True mapSize
              ident' <- envFileIdent path
              modifyMVar_ sharedEnvs (return . Map.insert cpath (SharedEnv env ident' 1 False))
              return (Just env)
        case mopened of
          Just env -> return env
          Nothing -> threadDelay lmdbTransientRetryDelayUs >> acquireSharedEnv cpath path

claimSharedEnv :: FilePath -> IO SharedEnvClaim
claimSharedEnv cpath =
    modifyMVar sharedEnvs $ \envs ->
      case Map.lookup cpath envs of
        Just se | not (seRetiring se) ->
          return (Map.insert cpath se{ seReaders = seReaders se + 1 } envs, Claimed se)
        Just _ -> return (envs, Retiring)
        Nothing -> return (envs, Absent)

releaseSharedEnv :: FilePath -> IO ()
releaseSharedEnv cpath = do
    mclose <- modifyMVar sharedEnvs $ \envs ->
      case Map.lookup cpath envs of
        Just se
          | seReaders se <= 1 && seRetiring se -> return (Map.delete cpath envs, Just (seEnv se))
          | otherwise -> return (Map.insert cpath se{ seReaders = seReaders se - 1 } envs, Nothing)
        Nothing -> return (envs, Nothing)
    mapM_ LMDB.mdb_env_close mclose

-- Mark the shared environment stale (e.g. the map was grown by another
-- process); the last reader closes it and the next acquire reopens.
retireSharedEnv :: FilePath -> IO ()
retireSharedEnv cpath = do
    mclose <- modifyMVar sharedEnvs $ \envs ->
      case Map.lookup cpath envs of
        Just se
          | seReaders se <= 0 -> return (Map.delete cpath envs, Just (seEnv se))
          | otherwise -> return (Map.insert cpath se{ seRetiring = True } envs, Nothing)
        Nothing -> return (envs, Nothing)
    mapM_ LMDB.mdb_env_close mclose

-- Exclusive users call this under the per-path lock: retire the shared
-- environment and wait until its active readers have drained and closed it.
evictSharedEnv :: FilePath -> IO ()
evictSharedEnv cpath = do
    retireSharedEnv cpath
    waitGone
  where
    waitGone = do
      gone <- withMVar sharedEnvs (return . Map.notMember cpath)
      unless gone (threadDelay lmdbTransientRetryDelayUs >> waitGone)

withReadTxn :: FilePath -> (LMDB.MDB_txn -> LMDB.MDB_dbi -> IO a) -> IO a
withReadTxn path action = do
    -- A genuinely absent data file is a cache miss, not an environmental error:
    -- surface it as TyCacheInvalid so readFileMaybe/readNameHashesMaybe report
    -- a miss instead of letting mdb_env_open raise a raw "No such file or
    -- directory".
    exists <- doesFileExist (dataFilePath path)
    unless exists $
      E.throwIO (TyCacheInvalid ("Missing .tydb data file: " ++ dataFilePath path))
    cpath <- canonicalizePath path
    -- mdb_txn_begin can hit a transient lock-table OS error, and another
    -- process may have grown the map since the shared environment was opened;
    -- both retire the cached environment and retry with a fresh one.  An
    -- invalid entry names the file, which a version or a decode error does
    -- not.
    (runInLmdbThread $ readTxnWithRetry lmdbTransientMaxAttempts cpath)
      `E.catch` \(TyCacheInvalid msg) -> E.throwIO (TyCacheInvalid (path ++ ": " ++ msg))
  where
    readTxnWithRetry attempt cpath = do
      env <- acquireSharedEnv cpath path
      res <- (E.try $
               E.bracket (LMDB.mdb_txn_begin env Nothing True) LMDB.mdb_txn_abort $ \txn -> do
                 dbi <- LMDB.mdb_dbi_open txn Nothing []
                 action txn dbi)
             `E.onException` releaseSharedEnv cpath
      case res of
        Right x -> releaseSharedEnv cpath >> return x
        Left (err :: LMDB.LMDB_Error)
          | attempt > 1 && (isTransientLmdbOsError err || isMapResized err) -> do
              retireSharedEnv cpath
              releaseSharedEnv cpath
              threadDelay lmdbTransientRetryDelayUs
              readTxnWithRetry (attempt - 1) cpath
          | otherwise -> releaseSharedEnv cpath >> E.throwIO err

isMapResized :: LMDB.LMDB_Error -> Bool
isMapResized err =
    case LMDB.e_code err of
      Right LMDB.MDB_MAP_RESIZED -> True
      _ -> False

withWriteTxn :: FilePath -> Int -> (LMDB.MDB_txn -> LMDB.MDB_dbi -> IO a) -> IO a
withWriteTxn path mapSize action =
    runInLmdbThread $
      withEnv path False mapSize $ \env ->
        E.mask $ \restore -> do
          txn <- LMDB.mdb_txn_begin env Nothing False
          r <- restore (LMDB.mdb_dbi_open txn Nothing [] >>= action txn) `E.onException` LMDB.mdb_txn_abort txn
          LMDB.mdb_txn_commit txn
          return r

openInterfaceDB :: FilePath -> IO InterfaceDB
openInterfaceDB path = do
    withReadTxn path validateVersion
    return (InterfaceDB path)

-- | Like openInterfaceDB, but treats a missing, corrupt, or version-mismatched
-- cache as a miss, mirroring readFileMaybe.
openInterfaceDBMaybe :: FilePath -> IO (Maybe InterfaceDB)
openInterfaceDBMaybe = readTyMaybe openInterfaceDB

withInterfaceDBReadTxn :: InterfaceDB -> (LMDB.MDB_txn -> LMDB.MDB_dbi -> IO a) -> IO a
withInterfaceDBReadTxn (InterfaceDB path) action = withReadTxn path action

-- The raw LMDB binding requires transaction setup from a bound thread; this
-- applies to reads too because of its Haskell-side lock guard.
runInLmdbThread :: IO a -> IO a
runInLmdbThread = runInBoundThread

readMapSize :: FilePath -> IO Int
readMapSize path = do
    exists <- doesFileExist (dataFilePath path)
    if exists
      then max minMapSize . fromIntegral <$> getFileSize (dataFilePath path)
      else return minMapSize

minMapSize :: Int
minMapSize = 1024 * 1024

entryMapSize :: [(BS.ByteString, BS.ByteString)] -> IO Int
entryMapSize entries = do
    let payload = sum [ BS.length k + BS.length v | (k, v) <- entries ]
        wanted = max minMapSize (payload * 4 + minMapSize)
    return (nextPowerOfTwo wanted)

nextPowerOfTwo :: Int -> Int
nextPowerOfTwo n = go minMapSize
  where
    go x | x >= n = x
         | otherwise = go (x * 2)

getValue :: Persist.Persist a => String -> LMDB.MDB_txn -> LMDB.MDB_dbi -> BS.ByteString -> IO a
getValue label txn dbi k = do
    mv <- withVal k (LMDB.mdb_get txn dbi)
    case mv of
      Nothing -> E.throwIO (TyCacheInvalid ("Missing .tydb key: " ++ label))
      Just v -> copyVal v >>= decodeStrict label

getMaybeValue :: Persist.Persist a => String -> LMDB.MDB_txn -> LMDB.MDB_dbi -> BS.ByteString -> IO (Maybe a)
getMaybeValue label txn dbi k = do
    mv <- withVal k (LMDB.mdb_get txn dbi)
    case mv of
      Nothing -> return Nothing
      Just v -> Just <$> (copyVal v >>= decodeStrict label)

getValuesWithPrefix :: LMDB.MDB_txn -> LMDB.MDB_dbi -> BS.ByteString -> IO [BS.ByteString]
getValuesWithPrefix txn dbi prefix =
    E.bracket (LMDB.mdb_cursor_open txn dbi) LMDB.mdb_cursor_close $ \cursor ->
      withVal prefix $ \start ->
        withVal BS.empty $ \empty ->
          LMDB.withKVPtrs start empty $ \kp vp -> do
            found <- LMDB.mdb_cursor_get LMDB.MDB_SET_RANGE cursor kp vp
            go cursor kp vp found
  where
    go _ _ _ False = return []
    go cursor kp vp True = do
      k <- peek kp >>= copyVal
      if not (prefix `BS.isPrefixOf` k)
        then return []
        else do
          v <- peek vp >>= copyVal
          found <- LMDB.mdb_cursor_get LMDB.MDB_NEXT cursor kp vp
          (v :) <$> go cursor kp vp found

putValue :: LMDB.MDB_txn -> LMDB.MDB_dbi -> BS.ByteString -> BS.ByteString -> IO ()
putValue txn dbi k v =
    withVal k $ \kv ->
      withVal v $ \vv -> do
        _ <- LMDB.mdb_put (LMDB.compileWriteFlags []) txn dbi kv vv
        return ()

isMapFull :: E.SomeException -> Bool
isMapFull err =
    case E.fromException err of
      Just LMDB.LMDB_Error{ LMDB.e_code = Right LMDB.MDB_MAP_FULL } -> True
      _ -> False

isCorruptEnv :: E.SomeException -> Bool
isCorruptEnv err =
    case E.fromException err of
      Just LMDB.LMDB_Error{ LMDB.e_code = Right code } ->
        code `elem` [ LMDB.MDB_PAGE_NOTFOUND
                    , LMDB.MDB_CORRUPTED
                    , LMDB.MDB_PANIC
                    , LMDB.MDB_VERSION_MISMATCH
                    , LMDB.MDB_INVALID
                    ]
      _ -> False

writeEntries :: FilePath -> [(BS.ByteString, BS.ByteString)] -> IO ()
writeEntries = writeEntriesWithProgress (\_ -> return ())

writeEntriesWithProgress :: (Double -> IO ()) -> FilePath -> [(BS.ByteString, BS.ByteString)] -> IO ()
writeEntriesWithProgress onProgress path entries = do
    fileExists <- doesFileExist path
    when fileExists (removeFile path)
    createDirectoryIfMissing True path
    entrySize <- entryMapSize entries >>= E.evaluate
    existingSize <- readMapSize path
    go False (max entrySize existingSize)
  where
    go replaced size = do
      res <- E.try $ withWriteTxn path size $ \txn dbi -> do
        LMDB.mdb_clear txn dbi
        putEntries txn dbi
      case res of
        Right () -> return ()
        Left err | isMapFull err -> go replaced (size * 2)
        Left err | isCorruptEnv err && not replaced -> do
          removePathForcibly path
          createDirectoryIfMissing True path
          go True size
        Left (err :: E.SomeException) -> E.throwIO err
    putEntries txn dbi = do
      let total = length entries
          step = max 1 (total `div` 20)
      if total <= 0
        then onProgress 1
        else forM_ (zip [(1 :: Int)..] entries) $ \(i, (k, v)) -> do
          putValue txn dbi k v
          when (i == total || i `mod` step == 0) $
            onProgress (fromIntegral i / fromIntegral total)

setReadableInterfacePermissions :: FilePath -> IO ()
setReadableInterfacePermissions path = do
    setFileMode path 0o755
    setFileMode (dataFilePath path) 0o644
    optional (setFileMode (lockFilePath path) 0o644)
  where
    optional :: IO () -> IO ()
    optional action =
        action `E.catch` \err ->
          if isDoesNotExistError err
            then return ()
            else E.throwIO (err :: E.IOException)

validateVersion :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO ()
validateVersion txn dbi = do
    vs <- getValue "version" txn dbi keyVersion
    unless (vs == A.version) (versionMismatch vs)

readMeta :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO TyMeta
readMeta txn dbi = do
    validateVersion txn dbi
    getValue "meta" txn dbi keyMeta

readModuleHashes :: FilePath -> IO (BS.ByteString, BS.ByteString, BS.ByteString)
readModuleHashes f =
    withReadTxn f $ \txn dbi -> do
      (_sourceMeta, moduleSrcBytesHash, modulePubHash, moduleImplHash) <- readMeta txn dbi
      traceTydbRead "module-hashes" f "meta"
      return (moduleSrcBytesHash, modulePubHash, moduleImplHash)

readNameEntries :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO ([(A.Name, I.NameInfo)], [NameHashInfo])
readNameEntries txn dbi = do
    te <- readNameInfoEntries txn dbi
    nameHashes <- readNameHashEntries txn dbi
    return (te, nameHashes)

readNameInfoEntries :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO [(A.Name, I.NameInfo)]
readNameInfoEntries txn dbi = do
    nameCount <- getValue "name-count" txn dbi keyNameCount
    forM [0 .. nameCount - 1] $ \i -> do
      suffix <- getValue ("name-order " ++ show i) txn dbi (keyNameOrder i)
      getValue ("name-info " ++ show i) txn dbi (keyNameInfoSuffix suffix)

readNameInfoEntryMaybe :: LMDB.MDB_txn -> LMDB.MDB_dbi -> A.Name -> IO (Maybe (A.Name, I.NameInfo))
readNameInfoEntryMaybe txn dbi n =
    getMaybeValue ("name-info " ++ A.nstr n) txn dbi (keyNameInfo n)

readNameInfoEntriesByNames :: LMDB.MDB_txn -> LMDB.MDB_dbi -> [A.Name] -> IO I.TEnv
readNameInfoEntriesByNames txn dbi ns =
    forM ns $ \n ->
      getValue ("name-info " ++ A.nstr n) txn dbi (keyNameInfo n)

readInterfaceDBModuleInfo :: InterfaceDB -> IO ([A.ModName], Maybe String)
readInterfaceDBModuleInfo db =
    withInterfaceDBReadTxn db $ \txn dbi -> do
      (_, timps, _) <- readModuleHeader txn dbi
      doc <- getValue "doc" txn dbi keyDoc
      return (A.importedModules timps, doc)

-- | Read the module's escape summaries.  Every .tydb that passes the
-- version check has the row.  A missing row reads as no summaries, which
-- makes every call into the module unknown.
readInterfaceDBEscapeSummaries :: InterfaceDB -> IO EscapeSummaries
readInterfaceDBEscapeSummaries db =
    withInterfaceDBReadTxn db $ \txn dbi -> do
      summaries <- getMaybeValue "escape-summaries" txn dbi keyEscapeSummaries
      return $ case summaries of
        Nothing -> []
        Just ss -> ss

readInterfaceDBNameInfoMaybe :: InterfaceDB -> A.Name -> IO (Maybe (A.Name, I.NameInfo))
readInterfaceDBNameInfoMaybe db@(InterfaceDB path) n = do
    mi <- withInterfaceDBReadTxn db $ \txn dbi ->
            readNameInfoEntryMaybe txn dbi n
    traceTydbRead (case mi of Just _ -> "name-hit"; Nothing -> "name-miss") path (A.nstr n)
    return mi

readInterfaceDBPublicNames :: InterfaceDB -> IO [A.Name]
readInterfaceDBPublicNames db@(InterfaceDB path) = do
    ns <- withInterfaceDBReadTxn db $ \txn dbi ->
            getValue "public-names" txn dbi keyPublicNames
    traceTydbRead "public-names" path (show (length ns))
    return ns

readInterfaceDBConstructors :: InterfaceDB -> IO I.TEnv
readInterfaceDBConstructors db@(InterfaceDB path) = do
    te <- withInterfaceDBReadTxn db $ \txn dbi -> do
            ns <- getValue "constructors" txn dbi keyConstructors
            readNameInfoEntriesByNames txn dbi ns
    traceTydbRead "constructors" path (show (length te))
    return te

readInterfaceDBActors :: InterfaceDB -> IO I.TEnv
readInterfaceDBActors db@(InterfaceDB path) = do
    te <- withInterfaceDBReadTxn db $ \txn dbi -> do
            ns <- getValue "actors" txn dbi keyActors
            readNameInfoEntriesByNames txn dbi ns
    traceTydbRead "actors" path (show (length te))
    return te

readInterfaceDBConAttr :: InterfaceDB -> A.Name -> IO I.TEnv
readInterfaceDBConAttr db n =
    readTEnvIndex db ("con-attr " ++ A.nstr n) (keyConAttr n)

readInterfaceDBProtoAttr :: InterfaceDB -> A.Name -> IO I.TEnv
readInterfaceDBProtoAttr db n =
    readTEnvIndex db ("proto-attr " ++ A.nstr n) (keyProtoAttr n)

readInterfaceDBDescendants :: InterfaceDB -> A.QName -> IO I.TEnv
readInterfaceDBDescendants db qn =
    readTEnvIndex db ("descendants " ++ show qn) (keyDescendants qn)

readInterfaceDBExtByProto :: InterfaceDB -> A.QName -> IO I.TEnv
readInterfaceDBExtByProto db qn =
    readTEnvIndex db ("ext-proto " ++ show qn) (keyExtProto qn)

readInterfaceDBExtByType :: InterfaceDB -> A.QName -> IO I.TEnv
readInterfaceDBExtByType db qn =
    readTEnvIndex db ("ext-type " ++ show qn) (keyExtType qn)

readTEnvIndex :: InterfaceDB -> String -> BS.ByteString -> IO I.TEnv
readTEnvIndex db@(InterfaceDB path) label k = do
    te <- withInterfaceDBReadTxn db $ \txn dbi -> do
            ns <- maybe [] id <$> getMaybeValue label txn dbi k
            readNameInfoEntriesByNames txn dbi ns
    traceTydbRead "index" path (label ++ " " ++ show (length te))
    return te

readNameHashEntries :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO [NameHashInfo]
readNameHashEntries txn dbi = do
    vals <- getValuesWithPrefix txn dbi keyNameHashPrefix
    infos <- forM (zip [0..] vals) $ \(i, v) ->
      decodeStrict ("name-hash " ++ show (i :: Int)) v
    return (Data.List.sortOn (A.nameText . nhName) infos)

readStmtEntries :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO [A.Stmt]
readStmtEntries txn dbi = do
    count <- getValue "stmt-count" txn dbi keyStmtCount
    forM [0 .. count - 1] $ \i ->
      getValue ("stmt " ++ show i) txn dbi (keyStmt i)

-- | The typed module's name, its imports and its docstring.
readModuleHeader :: LMDB.MDB_txn -> LMDB.MDB_dbi -> IO (A.ModName, [A.Import], Maybe String)
readModuleHeader txn dbi = getValue "module-header" txn dbi keyModuleHeader

-- | Reconstruct a typed module containing only the statements owned by the
-- selected names. Returns Nothing when the cache predates statement
-- ownership, when ownership is missing for a selected name, or when the
-- module contains NotImplemented hooks, whose native-extension pairing needs
-- the whole module.  The compiler defers the back passes of no module with
-- NotImplemented hooks, and a .tydb of its own version always records
-- statement ownership, so its caller treats Nothing as a corrupt .tydb.
readSelectedModule :: FilePath -> [NameHashInfo] -> Set.Set A.Name -> IO (Maybe A.Module)
readSelectedModule f nameHashes selected =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      (tmn, timps, tdoc) <- readModuleHeader txn dbi
      mHasNotImpl <- getMaybeValue "stmt-has-not-impl" txn dbi keyStmtHasNotImpl
      case mHasNotImpl of
        Nothing -> do
          traceTydbRead "stmt-index-miss" f "stmt-has-not-impl"
          return Nothing
        Just True -> do
          traceTydbRead "stmt-fallback" f "not-impl"
          return Nothing
        Just False -> do
          let names = Set.toList selected
              stmtMap = Map.fromList [ (nhName nh, nhStmtIndices nh) | nh <- nameHashes ]
              owners = [ (n, Map.lookup n stmtMap) | n <- names ]
              unusable = [ n | (n, mis) <- owners, maybe True null mis ]
          if not (null unusable)
            then do
              traceTydbRead "stmt-index-miss" f (Data.List.intercalate "," (map A.nstr unusable))
              return Nothing
            else do
              -- Selected names can cover most of a large module; dedup the
              -- pooled statement indices with an IntSet (O(n log n)) rather than
              -- Data.List.nub (O(n^2)). toAscList also yields them sorted.
              let indices = IntSet.toAscList $ IntSet.fromList $ concat [ is | (_, Just is) <- owners ]
              stmts <- forM indices $ \i ->
                getValue ("stmt " ++ show i) txn dbi (keyStmt i)
              traceTydbRead "stmts" f ("selected " ++ show (length names) ++ " -> " ++ show (length stmts))
              return $ Just (A.Module tmn timps tdoc stmts)

emptyExtensionIndex :: ExtensionIndex
emptyExtensionIndex =
    ExtensionIndex
      { extByClass = Map.empty
      , extByProtocol = Map.empty
      }

extensionIndexFromNameInfo :: A.ModName -> I.NModule -> ExtensionIndex
extensionIndexFromNameInfo mn (I.NModule _ te _) =
    foldl addExt emptyExtensionIndex te
  where
    addExt acc (ext, I.NExt _ c ps _ _ _) =
      let cls = localQName (A.tcname c)
          protos = [ p | (_, pcon) <- ps, Just p <- [localQName (A.tcname pcon)] ]
          withClass =
            case cls of
              Nothing -> acc
              Just n -> acc { extByClass = insertMany n [ext] (extByClass acc) }
          withProtos =
            foldl
              (\idx p -> idx { extByProtocol = insertMany p [ext] (extByProtocol idx) })
              withClass
              protos
      in withProtos
    addExt acc _ = acc

    localQName qn =
      case qn of
        A.NoQ n -> Just n
        A.QName m n | m == mn -> Just n
        A.GName m n | m == mn -> Just n
        _ -> Nothing

    insertMany n exts =
      Map.insertWith unionNames n (sortNames exts)

    unionNames xs ys = sortNames (xs ++ ys)
    sortNames = Data.List.sortOn A.nameText . Data.List.nub

extensionIndexEntries :: ExtensionIndex -> [(BS.ByteString, BS.ByteString)]
extensionIndexEntries index =
    [ (keyExtByClass n, encodeStrict (n, exts))
    | (n, exts) <- Map.toList (extByClass index)
    ]
    ++
    [ (keyExtByProtocol n, encodeStrict (n, exts))
    | (n, exts) <- Map.toList (extByProtocol index)
    ]

forceEntries :: [(BS.ByteString, BS.ByteString)] -> IO [(BS.ByteString, BS.ByteString)]
forceEntries entries = do
    E.evaluate (rnf entries)
    return entries

entryEncodeChunkMin :: Int
entryEncodeChunkMin = 256

entryChunks :: Int -> [a] -> [[a]]
entryChunks _ [] = []
entryChunks caps xs =
    chunksOf chunkSize xs
  where
    n = length xs
    jobs = min caps ((n + entryEncodeChunkMin - 1) `div` entryEncodeChunkMin)
    chunkSize = max 1 ((n + jobs - 1) `div` jobs)

parallelEntries :: (String -> IO ()) -> String -> (a -> [(BS.ByteString, BS.ByteString)]) -> [[a]] -> IO [(BS.ByteString, BS.ByteString)]
parallelEntries mark label mk chunks =
    concat <$> mapConcurrently encodeChunk chunks
  where
    encodeChunk chunk = do
      entries <- forceEntries (concatMap mk chunk)
      mark label
      return entries

stripExternalDeps :: NameHashInfo -> NameHashInfo
stripExternalDeps nh =
    nh { nhPubDeps = [], nhImplDeps = [] }

depIndexEntries :: [DepModuleInfo] -> [NameHashInfo] -> [(BS.ByteString, BS.ByteString)]
depIndexEntries depModules nameHashes =
    (keyDeps, encodeStrict depModules)
    : [ (keyDepModule mn, encodeStrict infos)
      | (mn, infos) <- moduleRows
      ]
    ++
    [ (keyDepName mn n, encodeStrict users)
    | ((mn, n), users) <- userRows
    ]
  where
    moduleNameKey (A.ModName ns) = map A.nameText ns
    nameKey = A.nameText
    sortModRows = Data.List.sortOn (moduleNameKey . fst)
    sortNameInfos = Data.List.sortOn (nameKey . dniName)
    sortUserRows = Data.List.sortOn (\((mn, n), _) -> (moduleNameKey mn, nameKey n))

    depTarget qn =
      case qn of
        A.GName m n -> Just (m, n)
        A.QName m n -> Just (m, n)
        A.NoQ{} -> Nothing

    addDep isPub owner acc (qn, h) =
      case depTarget qn of
        Nothing -> acc
        Just key' -> Map.alter (Just . addToEntry) key' acc
      where
        addToEntry Nothing =
          if isPub
            then (Just h, Nothing, [owner], [])
            else (Nothing, Just h, [], [owner])
        addToEntry (Just (pubH, implH, pubUsers, implUsers)) =
          if isPub
            then let us = consUser owner pubUsers in us `seq` (Just h, implH, us, implUsers)
            else let us = consUser owner implUsers in us `seq` (pubH, Just h, pubUsers, us)

    -- Users are collected as lists, newest first.  The owners arrive one
    -- name at a time, so a repeat of the same owner is always at the head.
    consUser owner us@(u:_) | u == owner = us
    consUser owner us = owner : us

    depMap =
      foldl' addInfo Map.empty nameHashes

    addInfo acc nh =
      let owner = nhName nh
          withPub = foldl' (addDep True owner) acc (nhPubDeps nh)
      in foldl' (addDep False owner) withPub (nhImplDeps nh)

    depNameInfo ((mn, n), (pubH, implH, _pubUsers, _implUsers)) =
      (mn, DepNameInfo n (maybe BS.empty id pubH) (maybe BS.empty id implH))

    moduleRows =
      [ (mn, sortNameInfos infos)
      | (mn, infos) <-
          sortModRows $
          Map.toList $
          Map.fromListWith (++)
            [ (mn, [info])
            | entry <- Map.toList depMap
            , let (mn, info) = depNameInfo entry
            ]
      ]

    -- The lists are in reverse arrival order, which is nameText order.  For
    -- plain names that is Ord Name order, so Set.fromList builds the set in
    -- one pass instead of comparing each owner against the whole set.
    cleanNames = Data.List.sortOn nameKey . Set.toList . Set.fromList . reverse

    userRows =
      sortUserRows
        [ (key', DepUsers (cleanNames pubUsers) (cleanNames implUsers))
        | (key', (_pubH, _implH, pubUsers, implUsers)) <- Map.toList depMap
        ]

-- Narrow per-module query indexes, so dependent modules can answer solver and
-- environment queries (attribute owners, descendants, extensions) without
-- enumerating the whole public interface.
data QueryIndexes = QueryIndexes
  { qiPublicNames :: [A.Name]
  , qiConstructors :: [A.Name]
  , qiActors :: [A.Name]
  , qiConAttrs :: Map.Map A.Name [A.Name]
  , qiProtoAttrs :: Map.Map A.Name [A.Name]
  , qiDescendants :: Map.Map A.QName [A.Name]
  , qiExtProtos :: Map.Map A.QName [A.Name]
  , qiExtTypes :: Map.Map A.QName [A.Name]
  }

queryIndexes :: I.NModule -> QueryIndexes
queryIndexes (I.NModule _ te _) = QueryIndexes (map fst pte) cons actors conattrs protoattrs descendants extprotos exttypes
  where pte                    = filter (isPublicName . fst) te
        cons                   = [ n | (n, i) <- pte, isCons i ]
        actors                 = [ n | (n, I.NAct{}) <- pte ]
        conattrs               = indexMap [ (a, n) | (n, i) <- pte, isCon i, a <- attrs i ]
        protoattrs             = indexMap [ (a, n) | (n, i@I.NProto{}) <- pte, a <- attrs i ]
        descendants            = indexMap [ (A.tcname c, n) | (n, i) <- pte, (_, c) <- ancestry i ]
        extprotos              = indexMap [ (A.tcname p, n) | (n, I.NExt _ _ ps _ _ _) <- pte, (_, p) <- ps ]
        exttypes               = indexMap [ (A.tcname c, n) | (n, I.NExt _ c _ _ _ _) <- pte ]
        isCons I.NClass{}      = True
        isCons I.NProto{}      = True
        isCons I.NAct{}        = True
        isCons I.NType{}       = True
        isCons _               = False
        isCon I.NClass{}       = True
        isCon I.NAct{}         = True
        isCon _                = False
        attrs (I.NClass _ _ te' _) = map fst te'
        attrs (I.NProto _ _ te' _) = map fst te'
        attrs (I.NAct _ _ _ te' _) = map fst te'
        attrs _                = []
        ancestry (I.NClass _ us _ _) = us
        ancestry (I.NAct _ _ us _ _) = us
        ancestry (I.NProto _ us _ _) = us
        ancestry _             = []

indexMap :: Ord k => [(k, A.Name)] -> Map.Map k [A.Name]
indexMap xs = Map.fromListWith (++) [ (k, [v]) | (k, v) <- reverse xs ]

queryIndexEntries :: I.NModule -> [(BS.ByteString, BS.ByteString)]
queryIndexEntries nmod =
    [ (keyPublicNames, encodeStrict (qiPublicNames ix))
    , (keyConstructors, encodeStrict (qiConstructors ix))
    , (keyActors, encodeStrict (qiActors ix))
    ]
    ++ [ (keyConAttr n, encodeStrict ns) | (n, ns) <- Map.toList (qiConAttrs ix) ]
    ++ [ (keyProtoAttr n, encodeStrict ns) | (n, ns) <- Map.toList (qiProtoAttrs ix) ]
    ++ [ (keyDescendants qn, encodeStrict ns) | (qn, ns) <- Map.toList (qiDescendants ix) ]
    ++ [ (keyExtProto qn, encodeStrict ns) | (qn, ns) <- Map.toList (qiExtProtos ix) ]
    ++ [ (keyExtType qn, encodeStrict ns) | (qn, ns) <- Map.toList (qiExtTypes ix) ]
  where ix = queryIndexes nmod

-- Statement ownership: each top-level name records the indexes of the typed
-- statements that declare it, so a statement-selective reader can fetch just
-- the stmt/<NNN> rows for a selected name set.
addStmtIndices :: [A.Stmt] -> [NameHashInfo] -> [NameHashInfo]
addStmtIndices body nameHashes =
    [ nh { nhStmtIndices = HashMap.lookupDefault [] (nhName nh) owners }
    | nh <- nameHashes
    ]
  where
    owners = HashMap.map (Data.List.sort . Data.List.nub) $
             HashMap.fromListWith (++) [ (n, [i]) | (i, stmt) <- zip [0..] body, n <- stmtTopNames stmt ]

stmtTopNames :: A.Stmt -> [A.Name]
stmtTopNames stmt =
    case stmt of
      A.Decl _ ds          -> [ Names.dname' d | d <- ds ]
      A.Signature _ ns _ _ -> ns
      A.Assign _ ps _      -> Data.List.nub (Names.bound ps)
      A.VarAssign _ ps _   -> Data.List.nub (Names.bound ps)
      _                    -> []

interfaceEntries :: (String -> Double -> IO ()) -> [Int] -> String -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Maybe SourceFileMeta -> [EmbeddedFile] -> [(A.ModName, BS.ByteString)] -> [(A.ModName, Maybe A.ModName)] -> [DepModuleInfo] -> [NameHashInfo] -> EscapeSummaries -> [A.Name] -> [String] -> Maybe String -> I.NModule -> A.Module -> IO [(BS.ByteString, BS.ByteString)]
interfaceEntries onProgress version compiler moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps sourceImps depModules nameHashes escapeSummaries roots tests mdoc nmod tchecked = do
    caps <- getNumCapabilities
    let header =
          [ (keyVersion, encodeStrict version)
          , (keyCompiler, encodeStrict compiler)
          , (keyMeta, encodeStrict (sourceMeta, moduleSrcBytesHash, modulePubHash, moduleImplHash))
          , (keyEmbeds, encodeStrict embeds)
          , (keyImports, encodeStrict imps)
          , (keySourceImports, encodeStrict sourceImps)
          , (keyRoots, encodeStrict roots)
          , (keyTests, encodeStrict tests)
          , (keyDoc, encodeStrict mdoc)
          , (keyNameCount, encodeStrict (length te))
          , (keyStmtCount, encodeStrict (length body))
          , (keyStmtHasNotImpl, encodeStrict (A.hasNotImpl body))
          , (keyEscapeSummaries, encodeStrict escapeSummaries)
          , (keyModuleHeader, encodeStrict (tmn, timps, tdoc))
          ]
        nameChunks = entryChunks caps (zip [0..] te)
        nameHashChunks = entryChunks caps (addStmtIndices body nameHashes)
        stmtChunks = entryChunks caps (zip [0..] body)
        totalPrep = 4 + length nameChunks + length nameHashChunks + length stmtChunks
    prepDone <- newIORef (0 :: Int)
    let mark label = do
          done <- atomicModifyIORef' prepDone $ \n ->
            let n' = n + 1 in (n', n')
          onProgress label (fromIntegral done / fromIntegral totalPrep)
    onProgress "Preparing .tydb" 0
    headerEntries <- forceEntries header
    mark "Preparing .tydb header"
    depEntries <- forceEntries (depIndexEntries depModules nameHashes)
    mark "Preparing .tydb deps"
    queryEntries <- forceEntries (queryIndexEntries nmod)
    mark "Preparing .tydb query indexes"
    nameEntries <- parallelEntries mark "Preparing .tydb names" nameInfoEntries nameChunks
    nameHashEntries <- parallelEntries mark "Preparing .tydb hashes" nameHashEntry nameHashChunks
    extEntries <- forceEntries (extensionIndexEntries (extensionIndexFromNameInfo tmn nmod))
    mark "Preparing .tydb extensions"
    stmtEntries <- parallelEntries mark "Preparing .tydb statements" stmtEntry stmtChunks
    return (headerEntries ++ depEntries ++ queryEntries ++ nameEntries ++ nameHashEntries ++ extEntries ++ stmtEntries)
  where
    I.NModule _ te _ = nmod
    A.Module tmn timps tdoc body = tchecked
    nameInfoEntries (i, (n, info)) =
      [ (keyNameOrder i, encodeStrict suffix)
      , (keyNameInfoSuffix suffix, encodeStrict (n, info))
      ]
      where
        suffix = nameKeySuffix n
    nameHashEntry nh = [(keyNameHash (nhName nh), encodeStrict (stripExternalDeps nh))]
    stmtEntry (i, stmt) = [(keyStmt i, encodeStrict stmt)]

-- | Write a .tydb of the current interface version that names no build of
-- the compiler and records no imports of a source, as tests that read it
-- back write it.
writeFile :: FilePath -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Maybe SourceFileMeta -> [EmbeddedFile] -> [(A.ModName, BS.ByteString)] -> [DepModuleInfo] -> [NameHashInfo] -> EscapeSummaries -> [A.Name] -> [String] -> Maybe String -> I.NModule -> A.Module -> IO ()
writeFile f moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps =
    writeFileWithVersion A.version "" f moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps []

-- | Update only the cached source-file metadata in the header, leaving every
-- other row (name hashes, dep index rows, statements) untouched. Rewriting the
-- whole file for a pure metadata drift would be both wasteful (the module
-- content is unchanged; the file can be gigabytes) and LOSSY: a full write
-- re-derives the dependency index rows from the per-name hashes, whose external
-- deps are stripped on disk, so the rewritten rows would silently lose their
-- users and hashes -- degrading later per-name change detection.
updateSourceMeta :: FilePath -> Maybe SourceFileMeta -> IO ()
updateSourceMeta f sourceMeta = do
    size <- readMapSize f
    withWriteTxn f size $ \txn dbi -> do
      validateVersion txn dbi
      (_oldMeta, srcH, pubH, implH) <- readMeta txn dbi
      putValue txn dbi keyMeta (encodeStrict (sourceMeta, srcH, pubH, implH))

-- | Update only the row of the embedded files, leaving every other row
-- untouched, as updateSourceMeta does for the stat of the source: a file
-- that was written again with the same content has another stat.
updateEmbeds :: FilePath -> [EmbeddedFile] -> IO ()
updateEmbeds f embeds = do
    extra <- entryMapSize [row]
    size <- readMapSize f
    withWriteTxn f (size + extra) $ \txn dbi -> do
      validateVersion txn dbi
      uncurry (putValue txn dbi) row
  where
    row = (keyEmbeds, encodeStrict embeds)

-- | Apply an impl-hash refresh surgically: update the meta row, upsert the
-- dependency index rows and rewrite only the per-name rows whose stored
-- encoding actually changed. Everything else (module header, statements,
-- imports, roots, tests, doc) is left untouched. An impl refresh changes
-- hashes, never content, so rewriting the whole file -- gigabytes for large
-- generated modules -- is pure waste. The dep index row KEYS are stable here
-- (the module's own source is unchanged, so it depends on the same names);
-- only hash values inside the rows move, hence upserting is complete.
updateImplRefresh :: FilePath -> BS.ByteString -> [DepModuleInfo] -> [NameHashInfo] -> IO ()
updateImplRefresh f moduleImplHash depModules nameHashes = do
    extra <- entryMapSize (depEntries ++ nameEntries)
    existing <- readMapSize f
    go (existing + extra)
  where
    depEntries = depIndexEntries depModules nameHashes
    nameEntries = [ (keyNameHash (nhName nh), encodeStrict (stripExternalDeps nh)) | nh <- nameHashes ]
    go size = do
      res <- E.try $ withWriteTxn f size $ \txn dbi -> do
        validateVersion txn dbi
        (oldMeta, srcH, pubH, _oldImplH) <- readMeta txn dbi
        putValue txn dbi keyMeta (encodeStrict (oldMeta :: Maybe SourceFileMeta, srcH, pubH, moduleImplHash))
        mapM_ (uncurry (putValueIfChanged txn dbi)) depEntries
        mapM_ (uncurry (putValueIfChanged txn dbi)) nameEntries
      case res of
        Right () -> return ()
        Left err | isMapFull err -> go (size * 2)
        Left (err :: E.SomeException) -> E.throwIO err

-- | Write a row only when its bytes differ from what is stored, keeping
-- surgical updates from touching (and growing) unchanged pages.
putValueIfChanged :: LMDB.MDB_txn -> LMDB.MDB_dbi -> BS.ByteString -> BS.ByteString -> IO ()
putValueIfChanged txn dbi k v = do
    mOld <- withVal k (LMDB.mdb_get txn dbi)
    changed <- case mOld of
      Nothing -> return True
      Just old -> (/= v) <$> copyVal old
    when changed (putValue txn dbi k v)

-- | Write a .tydb of the given interface version, recording the given build
-- of the compiler as the one that wrote it.
writeFileWithVersion :: [Int] -> String -> FilePath -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Maybe SourceFileMeta -> [EmbeddedFile] -> [(A.ModName, BS.ByteString)] -> [(A.ModName, Maybe A.ModName)] -> [DepModuleInfo] -> [NameHashInfo] -> EscapeSummaries -> [A.Name] -> [String] -> Maybe String -> I.NModule -> A.Module -> IO ()
writeFileWithVersion version compiler f moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps sourceImps depModules nameHashes escapeSummaries roots tests mdoc nmod tchecked =
    writeFileWithProgress (\_ -> return ()) version compiler f moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps sourceImps depModules nameHashes escapeSummaries roots tests mdoc nmod tchecked

writeFileWithProgress :: (TyDbWriteProgress -> IO ()) -> [Int] -> String -> FilePath -> BS.ByteString -> BS.ByteString -> BS.ByteString -> Maybe SourceFileMeta -> [EmbeddedFile] -> [(A.ModName, BS.ByteString)] -> [(A.ModName, Maybe A.ModName)] -> [DepModuleInfo] -> [NameHashInfo] -> EscapeSummaries -> [A.Name] -> [String] -> Maybe String -> I.NModule -> A.Module -> IO ()
writeFileWithProgress onProgress version compiler f moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps sourceImps depModules nameHashes escapeSummaries roots tests mdoc nmod tchecked = do
    entries <- interfaceEntries prepProgress version compiler moduleSrcBytesHash modulePubHash moduleImplHash sourceMeta embeds imps sourceImps depModules nameHashes escapeSummaries roots tests mdoc nmod tchecked
    writeProgress 0
    writeEntriesWithProgress writeProgress f entries
  where
    prepShare = 0.80
    writeShare = 0.20
    prepProgress label frac =
      onProgress (TyDbWriteProgress label (prepShare * max 0 (min 1 frac)))
    writeProgress frac =
      onProgress (TyDbWriteProgress "Writing .tydb" (prepShare + writeShare * max 0 (min 1 frac)))

readFile :: FilePath -> IO StoredModule
readFile f =
    withReadTxn f $ \txn dbi -> do
      (sourceMeta, moduleSrcBytesHash, modulePubHash, moduleImplHash) <- readMeta txn dbi
      compiler <- getValue "compiler" txn dbi keyCompiler
      embeds <- getValue "embeds" txn dbi keyEmbeds
      imps <- getValue "imports" txn dbi keyImports
      writtenImps <- getValue "source-imports" txn dbi keySourceImports
      depModules <- getValue "deps" txn dbi keyDeps
      roots <- getValue "roots" txn dbi keyRoots
      tests <- getValue "tests" txn dbi keyTests
      mdoc <- getValue "doc" txn dbi keyDoc
      (te, nameHashes) <- readNameEntries txn dbi
      (tmn, timps, tdoc) <- readModuleHeader txn dbi
      stmts <- readStmtEntries txn dbi
      traceTydbRead "all" f ("names " ++ show (length te) ++ " stmts " ++ show (length stmts))
      let tmod = A.Module tmn timps tdoc stmts
          sourceImps = A.importsOf tmod
      return StoredModule
        { storedInterface     = I.NModule sourceImps te mdoc
        , storedTyped         = tmod
        , storedCompiler      = compiler
        , storedSourceMeta    = sourceMeta
        , storedSourceHash    = moduleSrcBytesHash
        , storedPubHash       = modulePubHash
        , storedImplHash      = moduleImplHash
        , storedEmbeds        = embeds
        , storedImports       = imps
        , storedSourceImports = writtenImps
        , storedDepModules    = depModules
        , storedNames         = nameHashes
        , storedRoots         = roots
        , storedTests         = tests
        , storedDoc           = mdoc
        }

-- | Read whether the module contains NotImplemented statements (implemented
-- by a hand-written .ext.c); such modules are rendered whole, never DBP'd.
readStmtHasNotImpl :: FilePath -> IO Bool
readStmtHasNotImpl f =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      mv <- getMaybeValue "stmt-has-not-impl" txn dbi keyStmtHasNotImpl
      traceTydbRead "stmt-has-not-impl" f (show mv)
      return (maybe False id mv)

-- | Read every per-name hash row of a module (its own rows, not a
-- dependency's) without touching the interface or statement rows.
readNameHashes :: FilePath -> IO [NameHashInfo]
readNameHashes f =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      nameHashes <- readNameHashEntries txn dbi
      traceTydbRead "name-hash-all" f (show (length nameHashes))
      return nameHashes

-- | Read a module's interface (imports and name infos) without decoding the
-- typed statement rows -- for consumers that only need the NModule, an eager
-- readFile pays for deserializing the entire typed module.
readModuleIface :: FilePath -> IO I.NModule
readModuleIface f =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      mdoc <- getValue "doc" txn dbi keyDoc
      (te, _nameHashes) <- readNameEntries txn dbi
      (_, timps, _) <- readModuleHeader txn dbi
      traceTydbRead "iface" f ("names " ++ show (length te))
      return (I.NModule (A.importedModules timps) te mdoc)

-- | A .tydb's header summary. It decodes no NameInfo entry, per-name hash
-- row or typed statement, so its cost does not grow with the module's size.
readHeaderSummary :: FilePath -> IO HeaderSummary
readHeaderSummary f =
    withReadTxn f $ \txn dbi -> do
      modified <- interfaceModifiedTimeNs f
      (sourceMeta, moduleSrcBytesHash, modulePubHash, moduleImplHash) <- readMeta txn dbi
      compiler <- getValue "compiler" txn dbi keyCompiler
      embeds <- getValue "embeds" txn dbi keyEmbeds
      imps <- getValue "imports" txn dbi keyImports
      depModules <- getValue "deps" txn dbi keyDeps
      roots <- getValue "roots" txn dbi keyRoots
      tests <- getValue "tests" txn dbi keyTests
      sourceImps <- getValue "source-imports" txn dbi keySourceImports
      doc <- getValue "doc" txn dbi keyDoc
      nameCount <- getValue "name-count" txn dbi keyNameCount
      traceTydbRead "header" f "cached"
      return HeaderSummary
        { summaryModified   = modified
        , summaryCompiler   = compiler
        , summarySourceMeta = sourceMeta
        , summarySourceHash = moduleSrcBytesHash
        , summaryPubHash    = modulePubHash
        , summaryImplHash   = moduleImplHash
        , summaryEmbeds     = embeds
        , summaryImports    = imps
        , summarySourceImports = sourceImps
        , summaryDepModules = depModules
        , summaryNameCount  = nameCount
        , summaryRoots      = roots
        , summaryTests      = tests
        , summaryDoc        = doc
        }

-- | The header summary of a .tydb, or Nothing when the read throws a
-- synchronous exception, a missing .tydb included. An asynchronous
-- exception propagates.
tryReadHeaderSummary :: FilePath -> IO (Maybe HeaderSummary)
tryReadHeaderSummary f = either (const Nothing) Just <$> trySync (readHeaderSummary f)

-- | A failure to read a .tydb as one line of text, which names the .tydb:
-- the message of a cache miss, the description of an LMDB error, else the
-- exception as it shows.
readFailureText :: E.SomeException -> String
readFailureText err
  | Just (TyCacheInvalid msg) <- E.fromException err   = lowerFirst msg
  | Just (e :: LMDB.LMDB_Error) <- E.fromException err = ".tydb unreadable: " ++ LMDB.e_description e
  | otherwise                                          = ".tydb unreadable: " ++ E.displayException err
  where
    lowerFirst (c:cs) = toLower c : cs
    lowerFirst []     = []

readDepNames :: FilePath -> A.ModName -> IO [DepNameInfo]
readDepNames f mn =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      mDeps <- getMaybeValue ("deps/" ++ A.modNameToString mn) txn dbi (keyDepModule mn)
      let deps = maybe [] id mDeps
      traceTydbRead "dep-names" f (A.modNameToString mn ++ " " ++ show (length deps))
      return deps

readDepUsers :: FilePath -> A.ModName -> A.Name -> IO DepUsers
readDepUsers f mn n =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      mUsers <- getMaybeValue ("deps/" ++ A.modNameToString mn ++ "/" ++ A.nstr n) txn dbi (keyDepName mn n)
      traceTydbRead "dep-users" f (A.modNameToString mn ++ "." ++ A.nstr n)
      return (maybe emptyDepUsers id mUsers)

readNameHash :: FilePath -> A.Name -> IO (Maybe NameHashInfo)
readNameHash f n =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      mInfo <- getMaybeValue ("name-hash/" ++ A.nstr n) txn dbi (keyNameHash n)
      traceTydbRead (case mInfo of { Just _ -> "name-hash"; Nothing -> "name-hash-miss" }) f (A.nstr n)
      return mInfo

readNameHashMaybe :: FilePath -> A.Name -> IO (Maybe NameHashInfo)
readNameHashMaybe f n =
    readNameHash f n `E.catch` tyCacheMiss

readModuleHashesMaybe :: FilePath -> IO (Maybe (BS.ByteString, BS.ByteString, BS.ByteString))
readModuleHashesMaybe =
    readTyMaybe readModuleHashes

readNameHashesMaybe :: FilePath -> IO (Maybe [NameHashInfo])
readNameHashesMaybe =
    readTyMaybe readNameHashes

readExtensionsByClass :: FilePath -> A.Name -> IO [A.Name]
readExtensionsByClass f n =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      entry <- getMaybeValue "ext-by-class" txn dbi (keyExtByClass n) :: IO (Maybe (A.Name, [A.Name]))
      return $ case entry of
        Nothing -> []
        Just (_, exts) -> exts

readExtensionsByProtocol :: FilePath -> A.Name -> IO [A.Name]
readExtensionsByProtocol f n =
    withReadTxn f $ \txn dbi -> do
      validateVersion txn dbi
      entry <- getMaybeValue "ext-by-protocol" txn dbi (keyExtByProtocol n) :: IO (Maybe (A.Name, [A.Name]))
      return $ case entry of
        Nothing -> []
        Just (_, exts) -> exts

-- Interface files are caches for most callers. If a file is missing,
-- unreadable, corrupt, or from a different compiler interface version, the
-- cache entry is not usable.
readFileMaybe :: FilePath -> IO (Maybe StoredModule)
readFileMaybe = readTyMaybe readFile

readTyMaybe :: (FilePath -> IO a) -> FilePath -> IO (Maybe a)
readTyMaybe readTy f = (Just <$> readTy f) `E.catch` tyCacheMiss

tyCacheMiss :: E.SomeException -> IO (Maybe a)
tyCacheMiss err
  | Just (_ :: E.SomeAsyncException) <- E.fromException err = E.throwIO err
  | isTyCacheMiss err = return Nothing
  | otherwise = E.throwIO err

-- A read failure counts as a cache miss only when the entry is genuinely absent
-- or structurally unusable, in which case the caller recompiles from source
-- (which overwrites a corrupt entry, see writeEntries). Transient or
-- environmental errors are NOT misses: they propagate so the real cause is
-- surfaced instead of being silently reported as "interface missing".
isTyCacheMiss :: E.SomeException -> Bool
isTyCacheMiss err
  | Just (_ :: TyCacheInvalid) <- E.fromException err = True
  | Just (ioe :: E.IOException) <- E.fromException err = isDoesNotExistError ioe
  | isCorruptEnv err = True
  | otherwise = False
