-- | Helpers for the tests that write a project into a temporary directory
-- and run acton in it.
module TestProjects
  ( buildAct
  , overrideFiles
  , writeFiles
  , withProject
  , ownHome
  , runActon
  , succeeds
  , fails
  , runBinary
  , readFileStrict
  , replace
  ) where

import Control.Monad
import System.Directory
import System.Environment (getEnvironment)
import System.Exit
import System.FilePath
import System.IO.Temp (withSystemTempDirectory)
import System.Process

import qualified Acton.Fingerprint as Fingerprint
import Test.Tasty.HUnit

-- | A Build.act with a name, the fingerprint of the name, and more lines.
buildAct :: String -> [String] -> String
buildAct name rest = unlines (
    [ "name = \"" ++ name ++ "\""
    , "fingerprint = " ++ Fingerprint.formatFingerprint (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
    ] ++ rest)

-- | The files with those of the same path replaced, and the rest added.
overrideFiles :: [(FilePath, String)] -> [(FilePath, String)] -> [(FilePath, String)]
overrideFiles base files = [ f | f@(path, _) <- base, path `notElem` map fst files ] ++ files

-- | Write files below a directory.  An empty content removes the file.
writeFiles :: FilePath -> [(FilePath, String)] -> IO ()
writeFiles root files = forM_ files $ \(path, content) -> do
    createDirectoryIfMissing True (takeDirectory (root </> path))
    if null content then removePathForcibly (root </> path) else writeFile (root </> path) content

-- | Run a test with the compiler and a project of the given files in a
-- temporary directory.
withProject :: String -> [(FilePath, String)] -> (FilePath -> FilePath -> IO a) -> IO a
withProject name files test =
    withSystemTempDirectory ("acton-project-" ++ name) $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      let proj = tmp </> name
      writeFiles proj files
      test acton proj

-- | The environment of the test process with HOME set to a new home directory
-- below 'dir', whose Zig caches are links to those of the user's home
-- directory.  With empty caches, a build compiles base and all its C
-- libraries, and zig a part of itself.
ownHome :: FilePath -> IO [(String, String)]
ownHome dir = do
    user <- getHomeDirectory
    let home = dir </> "home"
    createDirectoryIfMissing True (home </> ".cache/acton")
    forM_ ["zig-global-cache", "zig-local-cache"] $ \cache -> do
      let shared = user </> ".cache/acton" </> cache
      createDirectoryIfMissing True shared
      createDirectoryLink shared (home </> ".cache/acton" </> cache)
    environment <- getEnvironment
    return (("HOME", home) : filter ((/= "HOME") . fst) environment)

-- | Run acton in a project and return its exit code and what it printed.
runActon :: FilePath -> FilePath -> [String] -> IO (ExitCode, String)
runActon acton proj args = do
    (code, out, err) <- readCreateProcessWithExitCode (proc acton (args ++ ["--color", "never"])) { cwd = Just proj } ""
    return (code, out ++ err)

succeeds :: String -> FilePath -> FilePath -> [String] -> IO String
succeeds label acton proj args = do
    (code, out) <- runActon acton proj args
    assertEqual (label ++ ": acton " ++ unwords args ++ "\n" ++ out) ExitSuccess code
    return out

fails :: String -> FilePath -> FilePath -> [String] -> IO String
fails label acton proj args = do
    (code, out) <- runActon acton proj args
    assertBool (label ++ ": acton " ++ unwords args ++ " should fail\n" ++ out) (code /= ExitSuccess)
    return out

runBinary :: FilePath -> IO String
runBinary binary = do
    (code, out, err) <- readCreateProcessWithExitCode (proc binary []) ""
    assertEqual (binary ++ "\n" ++ err) ExitSuccess code
    return out

readFileStrict :: FilePath -> IO String
readFileStrict file = do
    content <- readFile file
    length content `seq` return content

-- | Replace every occurrence of a text.
replace :: String -> String -> String -> String
replace old new = go
  where
    go [] = []
    go text@(c : rest)
      | take (length old) text == old = new ++ go (drop (length old) text)
      | otherwise                     = c : go rest
