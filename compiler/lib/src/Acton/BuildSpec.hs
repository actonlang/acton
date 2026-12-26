{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
module Acton.BuildSpec
  ( PkgDep(..)
  , ZigDep(..)
  , Library(..)
  , DerivedEntry(..)
  , derivedLabel
  , derivedFileLabel
  , derivedNamesText
  , derivedModules
  , derivedBelow
  , derivedCovers
  , derivedArgLiteral
  , buildOptionString
  , reservedBuildOption
  , Generator(..)
  , generatorOrder
  , isGeneratorName
  , BuildSpec(..)
  , concreteDependencies
  , checkSubdir
  , encodeBuildSpecJSON
  , renderBuildAct
  , parseBuildAct
  , parseBuildActDetailed
  , BuildSpecParseError(..)
  , renderBuildSpecParseError
  , updateBuildActFromJSON
  ) where

import GHC.Generics (Generic)
import Data.Aeson (FromJSON(..), ToJSON(..), (.:), (.:?), (.=))
import qualified Data.Aeson as Ae
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import Data.Map (Map)
import qualified Data.Set as Set
import Data.Char (ord, isAlpha, isAlphaNum, isAscii, isSpace, toLower)
import Data.Maybe (catMaybes, fromMaybe, isNothing, listToMaybe, mapMaybe)
import qualified Data.List as L
import Data.Foldable (toList)
import qualified Data.Scientific as Sci
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (showHex)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows

import Control.Applicative ((<|>))
import Control.Monad (foldM, void, when)
import qualified Acton.Fingerprint as Fingerprint
import qualified Acton.Parser as AP
import qualified Acton.Syntax as S
import qualified Data.Text.Short as TS
import qualified Acton.Printer as Pr
import Utils (SrcLoc(..), trySync)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as K

-- Acton build configuration data model

-- We use this to specify various bits of information for an Acton project. The
-- canonical way is to have a Build.act file, for example:
--
-- name = "myproject"
--
-- dependencies = {
--   "http2": (repo_url="https://github.com/actonlang/http2", repo_ref="v1.2.3"),
--   "local": (path="deps/local-lib")
-- }
--
-- zig_dependencies = {
--   "zlib": (url="https://example.com/zlib.tar.gz", hash="sha256:deadbeef...", artifacts=["z"]),
--   "ssl": (path="/opt/zig/ssl", options={"with_tls": "true"})
-- }
--

data PkgDep = PkgDep
  { url       :: Maybe String
  , hash      :: Maybe String
  , path      :: Maybe String
  , repo_url  :: Maybe String
  , repo_ref  :: Maybe String
  , follows   :: Maybe String
  , subdir    :: Maybe String
  } deriving (Eq, Show, Generic)

instance FromJSON PkgDep where
  parseJSON = Ae.withObject "PkgDep" $ \o -> do
    f <- if KM.member "follows" o then Just <$> o .: "follows" else pure Nothing
    case f of
      Just ref -> either fail pure (checkFollows ref (map K.toString (KM.keys o)))
      Nothing -> pure ()
    s <- if KM.member "subdir" o then Just <$> o .: "subdir" else pure Nothing
    mapM_ (either fail pure . checkSubdir) s
    PkgDep <$> o .:? "url"
           <*> o .:? "hash"
           <*> o .:? "path"
           <*> o .:? "repo_url"
           <*> o .:? "repo_ref"
           <*> pure f
           <*> pure s

instance ToJSON PkgDep where
  toJSON (PkgDep u h p ru rr f s) = Ae.object $ catMaybes
    [ ("url"      .=) <$> u
    , ("hash"     .=) <$> h
    , ("path"     .=) <$> p
    , ("repo_url" .=) <$> ru
    , ("repo_ref" .=) <$> rr
    , ("follows"  .=) <$> f
    , ("subdir"   .=) <$> s
    ]

data ZigDep = ZigDep
  { zurl      :: Maybe String
  , zhash     :: Maybe String
  , zpath     :: Maybe String
  , options   :: Map String String
  , artifacts :: [String]
  } deriving (Eq, Show, Generic)

instance FromJSON ZigDep where
  parseJSON = Ae.withObject "ZigDep" $ \o ->
    ZigDep <$> o .:? "url"
           <*> o .:? "hash"
           <*> o .:? "path"
           <*> (o .:? "options" Ae..!= Map.empty)
           <*> (o .:? "artifacts" Ae..!= [])

instance ToJSON ZigDep where
  toJSON (ZigDep u h p opts arts) = Ae.object $
    catMaybes [ ("url"  .=) <$> u
              , ("hash" .=) <$> h
              , ("path" .=) <$> p
              ] ++
    [ "options"   .= opts
    , "artifacts" .= arts
    ]

data Library = Library
  { libModules :: [String]
  , libLinkage :: String
  } deriving (Eq, Show, Generic)

instance FromJSON Library where
  parseJSON = Ae.withObject "Library" $ \o ->
    Library <$> (o .:? "modules" Ae..!= [])
            <*> (o .:? "linkage" Ae..!= "static")

instance ToJSON Library where
  toJSON (Library mods link) = Ae.object
    [ "modules" .= mods
    , "linkage" .= link
    ]

-- | An entry of the derived_modules table: its names, as they are written,
-- the function, the input paths and the arguments.  The names say which
-- modules the function gives.  A name is a module name, dotted as an import
-- statement writes it, or a dotted name followed by .*, which stands for
-- every module below that name: a.b.* stands for a.b.c and a.b.c.d, and not
-- for a.b.  The order in which the names are written has no meaning.  The
-- function is a dotted module name followed by the function's name.  Input
-- paths are relative to the project root, with / between the components.
-- The arguments are the keyword arguments of the call of the function, by
-- parameter name.  Each is a literal: a string, a number, a bool, None, a
-- list, or a dict with strings as keys, held as the JSON value of the same
-- kind.  A JSON object has no order of its keys, and 'derivedArgLiteral'
-- writes the keys of a dict in sorted order.
data DerivedEntry = DerivedEntry
  { derivedNames    :: Set.Set String
  , derivedFunction :: String
  , derivedInputs   :: [String]
  , derivedArgs     :: Map String Ae.Value
  } deriving (Eq, Show, Generic)

instance FromJSON DerivedEntry where
  parseJSON = Ae.withObject "DerivedEntry" $ \o -> do
    names <- either fail pure . derivedNameSet =<< o .: "names"
    either fail pure (checkEntryFields (derivedNamesText names) (filter (/= "names") (map K.toString (KM.keys o))))
    entry <- DerivedEntry names <$> o .: "function"
                                <*> (o .:? "inputs" Ae..!= [])
                                <*> (o .:? "args" Ae..!= Map.empty)
    either fail (const (pure entry)) (checkDerivedEntry entry)

instance ToJSON DerivedEntry where
  toJSON (DerivedEntry names fn ins args) = Ae.object
    [ "names"    .= names
    , "function" .= fn
    , "inputs"   .= ins
    , "args"     .= args
    ]

-- | The name of an entry in the lines and messages of Acton.Derive: the
-- smallest of its names as written, compared by code point, so a.b comes
-- before a.b.* and a.b.* before a.b.c.
derivedLabel :: DerivedEntry -> String
derivedLabel = Set.findMin . derivedNames

-- | The label of an entry in the name of a file or of a module: a final *
-- is written all.  No two entries have the same, since 'checkDerivedEntries'
-- refuses a.b.all next to a.b.*.
derivedFileLabel :: DerivedEntry -> String
derivedFileLabel entry = maybe label (++ ".all") (belowName label)
  where label = derivedLabel entry

-- | The names of an entry on one line: one name as it is, several in
-- braces, in sorted order.  The messages about the derived_modules table
-- name an entry this way.
derivedNamesText :: Set.Set String -> String
derivedNamesText names = case Set.toList names of
  [n] -> n
  ns  -> "{" ++ L.intercalate ", " ns ++ "}"

-- | The names of an entry as they are written, as a set.  A name that is
-- written twice is an error.
derivedNameSet :: [String] -> Either String (Set.Set String)
derivedNameSet names
  | n : _ <- names L.\\ Set.toList set = Left ("the entry " ++ derivedNamesText set ++ " names " ++ namedText n ++ " twice")
  | otherwise                         = Right set
  where set = Set.fromList names

-- | The name before the .* of a name that ends with .*, Nothing for a
-- module name.
belowName :: String -> Maybe String
belowName name = reverse <$> L.stripPrefix "*." (reverse name)

-- | A name of an entry without the .* that it may end with.
withoutStar :: String -> String
withoutStar name = fromMaybe name (belowName name)

-- | The module names of an entry.
derivedModules :: DerivedEntry -> Set.Set String
derivedModules = Set.filter (isNothing . belowName) . derivedNames

-- | The names that an entry has with .*, without the .*.
derivedBelow :: DerivedEntry -> [String]
derivedBelow = mapMaybe belowName . Set.toList . derivedNames

-- | Whether the module 'name' is below 'above': a.b.c is below a.b, and
-- a.b and a.bc are not.
isBelow :: String -> String -> Bool
isBelow name above = S.dottedNames above `L.isPrefixOf` init (S.dottedNames name)

-- | Whether an entry names a module: with a module name, or with a name
-- that ends with .* and that the module is below.
derivedCovers :: DerivedEntry -> String -> Bool
derivedCovers entry name = Set.member name (derivedNames entry) || any (name `isBelow`) (derivedBelow entry)

-- | What a name of an entry names, as a message writes it.
namedText :: String -> String
namedText name = maybe ("the module " ++ name) ("the modules below " ++) (belowName name)

-- | What two names both name, Nothing when no module is named by both.
-- Two names name twice when they are equal, when one is p.* and the other
-- is a module name below p, or when one is p.* and the other is q.* with q
-- below p.  a.b and a.b.* name no module twice.  The second text is the
-- reason, which a message puts last, and is empty for equal names.
namedTwice :: String -> String -> Maybe (String, String)
namedTwice a b
  | a == b                                           = Just (namedText a, "")
  | Just p <- belowName a, withoutStar b `isBelow` p = Just (namedText b, standsFor a p)
  | Just p <- belowName b, withoutStar a `isBelow` p = Just (namedText a, standsFor b p)
  | otherwise                                        = Nothing
  where standsFor name p = ": " ++ name ++ " stands for every module below " ++ p ++ ", at any depth"

-- | The leading names of a name of an entry: a, a.b and a.b.c for a.b.c,
-- and a and a.b for a.b.*.
leadingNames :: String -> [String]
leadingNames = map (L.intercalate ".") . drop 1 . L.inits . S.dottedNames . withoutStar

-- | The names that end with .* and name what a name names: a.* for a.b and
-- for a.b.*, and a.* and a.b.* for a.b.c.
coveringNames :: String -> [String]
coveringNames name = [ p ++ ".*" | p <- leadingNames name, withoutStar name `isBelow` p ]

-- | The first two names with leading names that differ and are equal when
-- the case of letters is ignored, each followed by its leading name.  A
-- file system that ignores the case of letters has one file or directory
-- for both leading names.
caseClash :: [String] -> Maybe ((String, String), (String, String))
caseClash = go Map.empty
  where
    -- 'seen' has the leading names of the names so far by their lower-case
    -- form, each with the first name that it is from.
    go _ []                = Nothing
    go seen (name : rest)  =
      case [ (earlier, (name, leading)) | leading <- leadings, Just earlier <- [Map.lookup (lower leading) seen], snd earlier /= leading ] of
        clash : _ -> Just clash
        []        -> go (Map.union seen (Map.fromList [ (lower leading, (name, leading)) | leading <- leadings ])) rest
      where leadings = leadingNames name
    lower = map toLower

-- | An argument of an entry as an Acton literal.  A number without a
-- fraction is an integer literal, which a float parameter accepts too.
derivedArgLiteral :: Ae.Value -> String
derivedArgLiteral (Ae.String s) = buildOptionString (T.unpack s)
derivedArgLiteral (Ae.Number n) = either show show (Sci.floatingOrInteger n :: Either Double Integer)
derivedArgLiteral (Ae.Bool b)   = if b then "True" else "False"
derivedArgLiteral Ae.Null       = "None"
derivedArgLiteral (Ae.Array vs) = "[" ++ L.intercalate ", " (map derivedArgLiteral (toList vs)) ++ "]"
derivedArgLiteral (Ae.Object o) =
  "{" ++ L.intercalate ", " [ buildOptionString (K.toString k) ++ ": " ++ derivedArgLiteral v | (k, v) <- KM.toAscList o ] ++ "}"

-- | An entry of the generators table: the actor that acton build starts
-- for the generator when it is named on the command line, a description
-- for the help of acton build, and the paths of the files that the actor
-- reads and writes.  The actor is a dotted module name followed by the
-- actor's name.  The inputs are the files of the project that the actor
-- reads and does not write, and the outputs are the files that it writes.
-- A path is relative to the project root, with / between the components,
-- and names a file or a directory.  The order of the paths has no meaning.
data Generator = Generator
  { generatorActor       :: String
  , generatorDescription :: Maybe String
  , generatorInputs      :: [String]
  , generatorOutputs     :: [String]
  } deriving (Eq, Show, Generic)

instance ToJSON Generator where
  toJSON (Generator actor description ins outs) = Ae.object $
    [ "actor"   .= actor
    , "inputs"  .= ins
    , "outputs" .= outs
    ] ++ catMaybes [ ("description" .=) <$> description ]

-- | The generators of the JSON form of a Build.act: the object generators
-- has the fields of each generator by its name.  A generator is read
-- together with its name, which a message about it gives.
generatorsFromJSON :: Ae.Object -> Parser (Map String Generator)
generatorsFromJSON o = do
  gens <- Map.traverseWithKey generator =<< o .:? "generators" Ae..!= Map.empty
  either fail (const (pure gens)) (checkGenerators gens)
  where
    generator name = Ae.withObject "Generator" $ \g -> do
      either fail pure (checkGeneratorFields name (map K.toString (KM.keys g)))
      Generator <$> g .:? "actor" Ae..!= "" <*> g .:? "description" <*> g .:? "inputs" Ae..!= [] <*> g .:? "outputs" Ae..!= []

data BuildSpec = BuildSpec
  { specName         :: String
  , specDescription  :: Maybe String
  , fingerprint      :: String
  , dependencies     :: Map String PkgDep
  , zig_dependencies :: Map String ZigDep
  , libraries        :: Map String Library
  , build_options    :: Map String String
  , derived_modules  :: [DerivedEntry]         -- in the order of the table
  , generators       :: Map String Generator
  } deriving (Eq, Show, Generic)

-- | Dependencies that contribute a source to project selection.
concreteDependencies :: BuildSpec -> Map String PkgDep
concreteDependencies = Map.filter (isNothing . follows) . dependencies

data BuildSpecParseError
  = ParseError String
  | MissingProjectName
  | MissingFingerprint String
  | InvalidFingerprint String String
  | InvalidDependency String String
  | UnsupportedOptions String
  | UnsupportedOptionValue String String
  | InvalidBuildOptions
  | InvalidBuildOption String String
  | InvalidDerivedModules Int String      -- the line in Build.act, 0 when unknown
  | InvalidGenerators Int String          -- the line in Build.act, 0 when unknown
  deriving (Eq, Show)

renderBuildSpecParseError :: BuildSpecParseError -> String
renderBuildSpecParseError err =
  case err of
    ParseError msg -> msg
    MissingProjectName -> "Missing project name (add: name = \"my_project\")"
    MissingFingerprint _ -> "Missing fingerprint (add: fingerprint = 0x1234abcd5678ef00)"
    InvalidFingerprint name raw ->
      "Invalid fingerprint " ++ raw ++ " (project name: " ++ show name ++ "). "
      ++ "Expected an unquoted 64-bit hex fingerprint like "
      ++ "0x1234abcd5678ef00"
    InvalidDependency dep msg ->
      "Invalid dependency " ++ show dep ++ ": " ++ msg
    UnsupportedOptions dep ->
      "Unsupported options for zig dependency " ++ show dep ++ ". "
      ++ "Expected a dict of plain string literals"
    UnsupportedOptionValue dep key ->
      "Unsupported value for option " ++ show key ++ " of zig dependency "
      ++ show dep ++ ". Option values must be plain string literals; "
      ++ "write literal braces escaped as {{ and }}"
    InvalidBuildOptions ->
      "Invalid build_options. Expected a dict of plain string literals"
    InvalidBuildOption key msg ->
      "Invalid build option " ++ show key ++ ": " ++ msg
    InvalidDerivedModules line msg ->
      "Invalid derived_modules" ++ atLine line ++ ": " ++ msg
    InvalidGenerators line msg ->
      "Invalid generators" ++ atLine line ++ ": " ++ msg
  where atLine line = if line > 0 then " at line " ++ show line else ""

instance FromJSON BuildSpec where
  parseJSON = Ae.withObject "BuildSpec" $ \o -> do
    nm   <- o .: "name"
    desc <- o .:? "description"
    fp   <- o .: "fingerprint"
    deps <- o .:? "dependencies"     Ae..!= Map.empty
    zig  <- o .:? "zig_dependencies" Ae..!= Map.empty
    libs <- o .:? "libraries"        Ae..!= Map.empty
    opts <- if KM.member "build_options" o then o .: "build_options" else pure Map.empty
    checkedOpts <- either (fail . renderBuildSpecParseError) pure (checkBuildOptions opts)
    derived <- o .:? "derived_modules" Ae..!= []
    either fail pure (checkDerivedEntries derived)
    gens <- generatorsFromJSON o
    return (BuildSpec nm desc fp deps zig libs checkedOpts derived gens)

instance ToJSON BuildSpec where
  toJSON (BuildSpec nm desc fp deps zig libs opts derived gens) = Ae.object $
    [ "name"            .= nm
    , "fingerprint"     .= fp
    , "dependencies"    .= deps
    , "zig_dependencies" .= zig
    , "libraries"       .= libs
    , "build_options"   .= opts
    , "derived_modules" .= derived
    , "generators"      .= gens
    ] ++ catMaybes [ ("description" .=) <$> desc ]

-- Render an Acton Build.act file from BuildSpec
-- Example:
-- dependencies = {
--   "http2": (repo_url="https://github.com/...", hash="..."),
-- }
-- zig_dependencies = {
--   "zlib": (url="...", hash="...", options={"opt":"val"}, artifacts=["z"]),
-- }

renderBuildAct :: BuildSpec -> String
renderBuildAct (BuildSpec nm mdesc fp deps zdeps libs opts derived gens) = unlines $
  [ "# Autogenerated from BuildSpec (acton)"
  , "# Edit this file to update your project configuration."
  , ""
  , "name = " ++ actStr nm
  ]
  ++ maybe [] (\d -> ["description = " ++ actStr d]) mdesc
  ++ [ "fingerprint = " ++ renderFingerprint fp
     , ""
     , renderBlockText "dependencies" deps (Map.keys deps) renderPkgTuple
     , ""
     , ""
     , renderBlockText "libraries" libs (Map.keys libs) renderLibraryTuple
     , ""
     , ""
     , renderBlockText "zig_dependencies" zdeps (Map.keys zdeps) renderZigTuple
     , ""
     ]
  ++ (if Map.null opts then [] else [renderBlockText "build_options" opts (Map.keys opts) buildOptionString, ""])
  ++ (if null derived then [] else [renderDerivedBlock derived, ""])
  ++ (if Map.null gens then [] else [renderBlockText "generators" gens (Map.keys gens) renderGeneratorTuple, ""])

updateBuildActFromJSON :: String -> BL.ByteString -> Either String String
updateBuildActFromJSON content json = do
  modAST <- parseModuleForSpec content
  currSpec <- case extractSpecFromModule content modAST of
                Left err -> Left (renderBuildSpecParseError err)
                Right spec -> Right spec
  val <- Ae.eitherDecode' json
  case val of
    Ae.Object obj -> do
      patch <- case Ae.fromJSON val of
                 Ae.Error e   -> Left e
                 Ae.Success s -> Right s
      let depsPresent = KM.member "dependencies" obj
          zigPresent  = KM.member "zig_dependencies" obj
          libsPresent = KM.member "libraries" obj
          optsPresent = KM.member "build_options" obj
          derivedPresent = KM.member "derived_modules" obj
          gensPresent = KM.member "generators" obj
          namePresent = KM.member "name" obj
          descPresent = KM.member "description" obj
          fpPresent   = KM.member "fingerprint" obj
      name' <- if namePresent then requireField "name" (patchName patch) else Right (specName currSpec)
      fp' <- if fpPresent
               then do
                 fpVal <- requireField "fingerprint" (patchFingerprint patch)
                 validatePatchFingerprint fpVal
               else Right (fingerprint currSpec)
      desc' <- if descPresent then requireField "description" (patchDescription patch) else Right (specDescription currSpec)
      let deps' = if depsPresent then patchDependencies patch else dependencies currSpec
          zigs' = if zigPresent  then patchZigDependencies patch else zig_dependencies currSpec
          libs' = if libsPresent then patchLibraries patch else libraries currSpec
          opts' = if optsPresent then patchBuildOptions patch else build_options currSpec
          derived' = if derivedPresent then patchDerivedModules patch else derived_modules currSpec
          gens' = if gensPresent then patchGenerators patch else generators currSpec
          merged = currSpec { specName = name'
                            , specDescription = desc'
                            , fingerprint = fp'
                            , dependencies = deps'
                            , zig_dependencies = zigs'
                            , libraries = libs'
                            , build_options = opts'
                            , derived_modules = derived'
                            , generators = gens' }
      content1 <- applyTopLevelPatches content modAST merged namePresent descPresent fpPresent
      modAST1 <- parseModuleForSpec content1
      let bodyOffsets = Map.fromList
            [ (lbl, off)
            | (lbl, _, _) <- blockRenderers
            , Just off <- [findBodyOffsetsFromAST content1 lbl modAST1]
            ]
          content2 = spliceManyWithBodyOffsets content1 blockRenderers merged bodyOffsets
      Right content2
    _ -> Left "Expected top-level JSON object for BuildSpec"
  where
    requireField label mval =
      case mval of
        Just v  -> Right v
        Nothing -> Left ("Expected '" ++ label ++ "' to be present and non-null in JSON")

    validatePatchFingerprint fp =
      case Fingerprint.parseFingerprint fp of
        Just _  -> Right fp
        Nothing -> Left ("Expected 'fingerprint' to be a 64-bit hex literal "
                         ++ "like 0x1234abcd5678ef00")

applyTopLevelPatches :: String -> S.Module -> BuildSpec -> Bool -> Bool -> Bool -> Either String String
applyTopLevelPatches content modAST spec namePresent descPresent fpPresent = do
  nameRepl <- if namePresent
    then case findAssignExprOffsetsFromAST "name" modAST of
           Just (s,e) -> Right (Just (s,e, actStr (specName spec)))
           Nothing -> Left "Missing name assignment in Build.act"
    else Right Nothing
  fpRepl <- if fpPresent
    then case findAssignExprOffsetsFromAST "fingerprint" modAST of
           Just (s,e) -> Right (Just (s,e, renderFingerprint (fingerprint spec)))
           Nothing -> Left "Missing fingerprint assignment in Build.act"
    else Right Nothing
  descRepls <- if descPresent
    then case specDescription spec of
           Just descVal ->
             case findAssignExprOffsetsFromAST "description" modAST of
               Just (s,e) -> Right [(s,e, actStr descVal)]
               Nothing ->
                 case findAssignStmtOffsetsFromAST "name" modAST of
                   Just (_,e) ->
                     let pos = insertAfterLine content e
                     in Right [(pos,pos, "description = " ++ actStr descVal ++ "\n")]
                   Nothing -> Left "Missing name assignment in Build.act"
           Nothing ->
             case findAssignStmtOffsetsFromAST "description" modAST of
               Just (s,e) ->
                 let e' = extendToLineEnd content e
                 in Right [(s,e', "")]
               Nothing -> Right []
    else Right []
  let replacements = catMaybes [nameRepl, fpRepl] ++ descRepls
  Right (applyReplacements content replacements)

applyReplacements :: String -> [(Int,Int,String)] -> String
applyReplacements content reps =
  let sorted = L.sortBy (\(s1,_,_) (s2,_,_) -> compare s2 s1) reps
  in L.foldl' (\acc (s,e,r) -> take s acc ++ r ++ drop e acc) content sorted

insertAfterLine :: String -> Int -> Int
insertAfterLine content end =
  extendToLineEnd content end

extendToLineEnd :: String -> Int -> Int
extendToLineEnd content end =
  case L.elemIndex '\n' (drop end content) of
    Nothing -> length content
    Just off -> end + off + 1

-- JSON encoding helper

encodeBuildSpecJSON :: BuildSpec -> BL.ByteString
encodeBuildSpecJSON = Ae.encode

parseBuildAct :: String -> Either String (BuildSpec, Maybe (Int,Int), Maybe (Int,Int))
parseBuildAct content =
  case parseBuildActDetailed content of
    Left err -> Left (renderBuildSpecParseError err)
    Right res -> Right res

parseBuildActDetailed :: String -> Either BuildSpecParseError (BuildSpec, Maybe (Int,Int), Maybe (Int,Int))
parseBuildActDetailed content = do
  -- Parse with Acton parser and extract BuildSpec from AST
  modAST <- case parseModuleForSpec content of
              Left err -> Left (ParseError err)
              Right m -> Right m
  specFromAST <- extractSpecFromModule content modAST
  -- Compute body offsets using AST locations
  let mDepsOff = findBodyOffsetsFromAST content "dependencies" modAST
      mZigsOff = findBodyOffsetsFromAST content "zig_dependencies" modAST
  Right (specFromAST, mDepsOff, mZigsOff)

srcLocToPair :: SrcLoc -> Maybe (Int,Int)
srcLocToPair NoLoc     = Nothing
srcLocToPair (Loc s e) = Just (s,e)

patternVarName :: S.Pattern -> Maybe String
patternVarName (S.PVar _ (S.Name _ v) _) = Just (TS.toString v)
patternVarName (S.PParen _ p)            = patternVarName p
patternVarName _                         = Nothing

findAssignStmtOffsetsFromAST :: String -> S.Module -> Maybe (Int,Int)
findAssignStmtOffsetsFromAST varName (S.Module _ _ _ stmts) =
  case firstAssign stmts of
    Just loc -> srcLocToPair loc
    Nothing  -> Nothing
  where
    firstAssign [] = Nothing
    firstAssign (S.Assign loc pats _ : rest)
      | varName `elem` mapMaybe patternVarName pats = Just loc
      | otherwise = firstAssign rest
    firstAssign (_:rest) = firstAssign rest

findAssignExprOffsetsFromAST :: String -> S.Module -> Maybe (Int,Int)
findAssignExprOffsetsFromAST varName (S.Module _ _ _ stmts) =
  case firstAssign stmts of
    Just expr -> srcLocToPair (S.eloc expr)
    Nothing   -> Nothing
  where
    firstAssign [] = Nothing
    firstAssign (S.Assign _ pats expr : rest)
      | varName `elem` mapMaybe patternVarName pats = Just expr
      | otherwise = firstAssign rest
    firstAssign (_:rest) = firstAssign rest

-- Find the inner-body offsets (start,end) between braces of the dict assigned
-- to a given top-level variable, using AST locations only. The returned range
-- is the content between '{' and '}', excluding the braces themselves.
findBodyOffsetsFromAST :: String -> String -> S.Module -> Maybe (Int,Int)
findBodyOffsetsFromAST content varName (S.Module _ _ _ stmts) =
  case firstDictLoc stmts of
    Just (s,e) -> braceBody content s e
    Nothing    -> Nothing
  where
    firstDictLoc [] = Nothing
    firstDictLoc (S.Assign _ [S.PVar _ (S.Name _ v) _] (S.Dict l _) : rest)
      | TS.toString v == varName = srcLocToPair l <|> firstDictLoc rest
    firstDictLoc (_:rest) = firstDictLoc rest
    -- Given a range [s,e) covering the dict, return the inner body [s+1,e-1].
    -- We assume the Acton parser locates the Dict to start at '{' and end
    -- just after '}'. If that is not the case, we conservatively return Nothing.
    braceBody txt s e =
      let n = length txt
      in if s >= 0 && e <= n && s+1 <= e-1 && txt !! s == '{' && txt !! (e-1) == '}'
           then Just (s+1, e-1)
           else Nothing
    
-- Parse build.act using the real Acton parser.  What the parser throws is a
-- parse error.  An asynchronous exception is not: a cancel that arrives
-- during the parse must stop the thread, as it stops any other work of a
-- run.
parseModuleForSpec :: String -> Either String S.Module
parseModuleForSpec content =
  case unsafePerformIO (trySync (AP.parseBuildFile content)) of
    Left e  -> Left (show e)
    Right m -> Right m

-- Extract the build configuration from the AST of the Build.act text
-- 'content', which gives an error its line.
extractSpecFromModule :: String -> S.Module -> Either BuildSpecParseError BuildSpec
extractSpecFromModule content (S.Module _ _ _ stmts) = do
  (mname, mdesc, mfp, mfpErr, deps, zigs, libs, opts, derived, gens) <-
        foldM step (Nothing, Nothing, Nothing, Nothing, Map.empty, Map.empty, Map.empty, Map.empty, [], Map.empty) stmts
  case (mname, mfp, mfpErr) of
       (Nothing, _, _) -> Left MissingProjectName
       (Just name, Nothing, Just raw) -> Left (InvalidFingerprint name raw)
       (Just name, Nothing, Nothing) -> Left (MissingFingerprint name)
       (Just name, Just fp, _) ->
         Right BuildSpec { specName = name
                         , specDescription = mdesc
                         , fingerprint = fp
                         , dependencies = deps
                         , zig_dependencies = zigs
                         , libraries = libs
                         , build_options = opts
                         , derived_modules = derived
                         , generators = gens
                         }
  where
    lineOf (Loc start _) = 1 + length (filter (== '\n') (take start content))
    lineOf NoLoc         = 0
    step (mname, mdesc, mfp, mfpErr, deps, zigs, libs, opts, derived, gens) stmt = case stmt of
      S.Assign _ pats expr -> do
        let names = mapMaybe patternVarName pats
            mname' = if "name" `elem` names
                       then exprToSimpleString expr <|> mname
                       else mname
            mdesc' = if "description" `elem` names
                       then exprToSimpleString expr <|> mdesc
                       else mdesc
            (mfp', mfpErr') =
              if "fingerprint" `elem` names
                then case exprToFingerprint expr of
                       Just fp -> (Just fp, Nothing)
                       Nothing -> (mfp, if isNothing mfp
                                          then mfpErr <|> Just (renderExpr expr)
                                          else mfpErr)
                else (mfp, mfpErr)
            libs'  = if "libraries" `elem` names
                       then fromMaybe libs (exprToLibraries expr)
                       else libs
        deps' <- if "dependencies" `elem` names
                   then fromMaybe deps <$> exprToPkgDeps expr
                   else Right deps
        zigs' <- if "zig_dependencies" `elem` names
                   then fromMaybe zigs <$> exprToZigDeps expr
                   else Right zigs
        opts' <- if "build_options" `elem` names
                   then exprToBuildOptions expr
                   else Right opts
        derived' <- if "derived_modules" `elem` names
                      then exprToDerivedModules lineOf expr
                      else Right derived
        gens' <- if "generators" `elem` names
                   then exprToGenerators lineOf expr
                   else Right gens
        Right (mname', mdesc', mfp', mfpErr', deps', zigs', libs', opts', derived', gens')
      _ -> Right (mname, mdesc, mfp, mfpErr, deps, zigs, libs, opts, derived, gens)


data BuildSpecPatch = BuildSpecPatch
  { patchName :: Maybe String
  , patchDescription :: Maybe (Maybe String)
  , patchFingerprint :: Maybe String
  , patchDependencies :: Map.Map String PkgDep
  , patchZigDependencies :: Map.Map String ZigDep
  , patchLibraries :: Map.Map String Library
  , patchBuildOptions :: Map.Map String String
  , patchDerivedModules :: [DerivedEntry]
  , patchGenerators :: Map.Map String Generator
  } deriving (Eq, Show)

instance FromJSON BuildSpecPatch where
  parseJSON = Ae.withObject "BuildSpecPatch" $ \o -> do
    let hasName = KM.member "name" o
        hasDesc = KM.member "description" o
        hasFp = KM.member "fingerprint" o
    name <- if hasName then Just <$> o .: "name" else pure Nothing
    desc <- if hasDesc then Just <$> o .:? "description" else pure Nothing
    fp <- if hasFp then Just <$> o .: "fingerprint" else pure Nothing
    deps <- o .:? "dependencies"     Ae..!= Map.empty
    zigs <- o .:? "zig_dependencies" Ae..!= Map.empty
    libs <- o .:? "libraries"        Ae..!= Map.empty
    opts <- if KM.member "build_options" o then o .: "build_options" else pure Map.empty
    checkedOpts <- either (fail . renderBuildSpecParseError) pure (checkBuildOptions opts)
    derived <- o .:? "derived_modules" Ae..!= []
    either fail pure (checkDerivedEntries derived)
    gens <- generatorsFromJSON o
    pure (BuildSpecPatch name desc fp deps zigs libs checkedOpts derived gens)



-- Generic block rendering and splicing -------------------------------------------------

-- Order here defines append order for missing blocks.
type BlockDef = (String, BuildSpec -> [String], BuildSpec -> String)

blockRenderers :: [BlockDef]
blockRenderers =
  [ ( "dependencies"
    , \spec -> Map.keys (dependencies spec)
    , \spec -> renderBlockText "dependencies" (dependencies spec) (Map.keys (dependencies spec)) renderPkgTuple
    )
  , ( "libraries"
    , \spec -> Map.keys (libraries spec)
    , \spec -> renderBlockText "libraries" (libraries spec) (Map.keys (libraries spec)) renderLibraryTuple
    )
  , ( "zig_dependencies"
    , \spec -> Map.keys (zig_dependencies spec)
    , \spec -> renderBlockText "zig_dependencies" (zig_dependencies spec) (Map.keys (zig_dependencies spec)) renderZigTuple
    )
  , ( "build_options"
    , \spec -> Map.keys (build_options spec)
    , \spec -> renderBlockText "build_options" (build_options spec) (Map.keys (build_options spec)) buildOptionString
    )
  , ( "derived_modules"
    , \spec -> map derivedLabel (derived_modules spec)
    , \spec -> renderDerivedBlock (derived_modules spec)
    )
  , ( "generators"
    , \spec -> Map.keys (generators spec)
    , \spec -> renderBlockText "generators" (generators spec) (Map.keys (generators spec)) renderGeneratorTuple
    )
  ]

-- Splice multiple blocks by label using precomputed inner-body offsets.
-- Replaces present blocks in-place (preserving surrounding text) and appends
-- any missing non-empty blocks at the end in declared order.
spliceManyWithBodyOffsets :: String -> [BlockDef] -> BuildSpec -> Map.Map String (Int,Int) -> String
spliceManyWithBodyOffsets content defs spec bodyOffsets =
  let reps = [ (s,e, (if s < length content && content !! s == '\n' then "\n" else "") ++ renderInner lbl)
             | (lbl,_,_) <- defs
             , Just (s,e) <- [Map.lookup lbl bodyOffsets]
             ]
      missing = [ renderFull lbl
                | (lbl, keysFn, _) <- defs
                , Map.notMember lbl bodyOffsets
                , not (null (keysFn spec))
                ]
      replaced = applyReplacements' content (L.sortOn (\(s,_,_) -> s) reps)
      appended = if null missing then replaced else appendBlocks' replaced missing
  in appended
  where
    renderInner lbl = case lookup lbl [(l, keysFn) | (l, keysFn, _renderer) <- defs] of
                        Just keysFn -> renderInnerBlock lbl (keysFn spec)
                        Nothing     -> ""
    renderFull lbl = case lookup lbl [(l, renderer) | (l, _keysFn, renderer) <- defs] of
                       Just renderer -> renderer spec
                       Nothing       -> ""
    renderInnerBlock lbl keys
      | lbl == "dependencies"     = renderInnerText (dependencies spec) keys renderPkgTuple
      | lbl == "libraries"        = renderInnerText (libraries spec) keys renderLibraryTuple
      | lbl == "zig_dependencies" = renderInnerText (zig_dependencies spec) keys renderZigTuple
      | lbl == "build_options"     = renderInnerText (build_options spec) keys buildOptionString
      | lbl == "derived_modules"   = unlines (renderDerivedLines (derived_modules spec))
      | lbl == "generators"        = renderInnerText (generators spec) keys renderGeneratorTuple
      | otherwise = ""

-- Render only the inner lines of a dict block, no label/braces
renderInnerText :: Map String v -> [String] -> (v -> String) -> String
renderInnerText m keys renderTuple =
  let total = length keys
      comma i = if i < total then "," else ""
      lines' = [ "    " ++ actStr k ++ ": " ++ renderTuple (m Map.! k) ++ comma i
               | (i,k) <- zip [1..] keys ]
  in unlines lines'

    -- Local helpers (replacements and append)
applyReplacements' :: String -> [(Int,Int,String)] -> String
applyReplacements' txt reps =
  let go pos acc [] = acc ++ drop pos txt
      go pos acc ((s,e,newT):xs) =
        let pre = take (s - pos) (drop pos txt)
        in go e (acc ++ pre ++ newT) xs
  in go 0 "" reps

appendBlocks' :: String -> [String] -> String
appendBlocks' txt blks =
  let base = if lastLineEndsNewline' txt then txt else txt ++ "\n"
  in base ++ L.intercalate "\n" blks

lastLineEndsNewline' :: String -> Bool
lastLineEndsNewline' s = not (null s) && last s == '\n'

-- Rendering helpers

-- Acton strings interpolate on '{', so literal braces must be written
-- escaped as '{{' and '}}' or the value is reparsed as interpolation.
escapeBraces :: String -> String
escapeBraces = concatMap esc
  where esc '{' = "{{"
        esc '}' = "}}"
        esc c   = [c]

-- Render a string as an Acton string literal that parses back to the same
-- value (quotes and backslashes via show, braces via escapeBraces)
actStr :: String -> String
actStr = show . escapeBraces

renderBlockText :: String -> Map String v -> [String] -> (v -> String) -> String
renderBlockText label m keys renderTuple =
  let lines' = [ "  " ++ actStr k ++ ": " ++ renderTuple (m Map.! k) ++ comma i
               | (i,k) <- zip [1..] keys ]
  in unlines $ [label ++ " = {"] ++ lines' ++ ["}"]
  where
    comma i = if i < length keys then "," else ""

renderExpr :: S.Expr -> String
renderExpr e = Pr.render (Pr.pretty e)

-- Turn a PkgDep into a multi-line parenthesized key=value tuple string, e.g.:
-- (
--     key1="val1",
--     key2="val2"
-- )
--
-- A value is written with buildOptionString, so that a character outside
-- ASCII is written as itself.  tupleToPkg reads path back with
-- buildOptionLiteral, which gives the path that was written.
renderPkgTuple :: PkgDep -> String
renderPkgTuple (PkgDep u h p ru rr f s) =
  let fields = catMaybes
        [ (,) "repo_url" <$> ru
        , (,) "repo_ref" <$> rr
        , (,) "url" <$> u
        , (,) "hash" <$> h
        , (,) "subdir" <$> s
        , (,) "path" <$> p
        , (,) "follows" <$> f
        ]
  in case fields of
       [] -> "()"
       _  ->
         let total = length fields
             fieldLines = [ "        " ++ k ++ "=" ++ buildOptionString v ++ comma i
                          | (i, (k,v)) <- zip [1..] fields ]
             comma i = if i < total then "," else ""
         in "(\n" ++ L.intercalate "\n" fieldLines ++ "\n    )"

-- Turn a ZigDep into a multi-line parenthesized key=value tuple string
renderZigTuple :: ZigDep -> String
renderZigTuple (ZigDep u h p opts arts) =
  let optExpr = if Map.null opts then Nothing else Just (mkOptions opts)
      artExpr = if null arts then Nothing else Just (mkList arts)
      fields = catMaybes
        [ fmap (\x -> ("url", mkStr x)) u
        , fmap (\x -> ("hash", mkStr x)) h
        , fmap (\x -> ("path", mkStr x)) p
        , fmap (\x -> ("options", x)) optExpr
        , fmap (\x -> ("artifacts", x)) artExpr
        ]
  in case fields of
       [] -> "()"
       _  ->
         let total = length fields
             fieldLines = [ "        " ++ k ++ "=" ++ renderExpr v ++ comma i
                          | (i, (k,v)) <- zip [1..] fields ]
             comma i = if i < total then "," else ""
         in "(\n" ++ L.intercalate "\n" fieldLines ++ "\n    )"

renderLibraryTuple :: Library -> String
renderLibraryTuple (Library mods link) =
  let fields = [ ("modules", mkList mods)
               , ("linkage", mkStr link)
               ]
      total = length fields
      fieldLines = [ "        " ++ k ++ "=" ++ renderExpr v ++ comma i
                   | (i, (k,v)) <- zip [1..] fields ]
      comma i = if i < total then "," else ""
  in "(\n" ++ L.intercalate "\n" fieldLines ++ "\n    )"

-- The derived_modules table with its label and braces.
renderDerivedBlock :: [DerivedEntry] -> String
renderDerivedBlock entries =
  unlines (["derived_modules = {"] ++ renderDerivedLines entries ++ ["}"])

-- The lines of the derived_modules table between its braces.  A name of an
-- entry and the function are written as names, a path as a string, and the
-- arguments as the keyword arguments of a call.  An entry with one name has
-- the name on the line of its colon.  An entry with several names has them
-- in braces, one name per line, in sorted order: an entry can have many
-- names.  A table that is added to Build.act gets the same lines as a table
-- that Build.act has, so a command that writes a table a second time
-- changes nothing.
renderDerivedLines :: [DerivedEntry] -> [String]
renderDerivedLines entries =
  [ "    " ++ names (Set.toList (derivedNames e)) ++ ": " ++ tuple e ++ (if i < length entries then "," else "")
  | (i, e) <- zip [1..] entries ]
  where
    names [n] = n
    names ns  = "{\n" ++ L.intercalate ",\n" (map ("        " ++) ns) ++ "\n    }"
    tuple (DerivedEntry _ fn ins args) =
      let fields = [ "function=" ++ fn ]
                   ++ [ "inputs=" ++ renderStringList ins | not (null ins) ]
                   ++ [ "args=(" ++ L.intercalate ", " [ k ++ "=" ++ derivedArgLiteral v | (k, v) <- Map.toList args ] ++ ")"
                      | not (Map.null args) ]
      in "(\n" ++ L.intercalate ",\n" (map ("        " ++) fields) ++ "\n    )"

-- Turn a Generator into a multi-line parenthesized key=value tuple string.
-- The actor is written as a name, the description and a path as a string.
-- description and inputs are left out when the generator has none.
renderGeneratorTuple :: Generator -> String
renderGeneratorTuple (Generator actor description ins outs) =
  "(\n" ++ L.intercalate ",\n" (map ("        " ++) fields) ++ "\n    )"
  where
    fields = [ "actor=" ++ actor ]
             ++ [ "description=" ++ buildOptionString d | Just d <- [description] ]
             ++ [ "inputs=" ++ renderStringList ins | not (null ins) ]
             ++ [ "outputs=" ++ renderStringList outs ]

-- A list of string literals on one line.
renderStringList :: [String] -> String
renderStringList xs = "[" ++ L.intercalate ", " (map buildOptionString xs) ++ "]"

-- Minimal Expr builders used for value rendering only (never type checked).
-- Braces are escaped here since the printer renders sval verbatim via show.
mkStr :: String -> S.Expr
mkStr s = S.Strings NoLoc [escapeBraces s]
mkOptions :: Map String String -> S.Expr
mkOptions mp = S.Dict NoLoc [ S.Assoc (mkStr k) (mkStr v) | (k,v) <- Map.toList mp ]
mkList :: [String] -> S.Expr
mkList xs = S.List NoLoc [ S.Elem (mkStr x) | x <- xs ]


exprToSimpleString :: S.Expr -> Maybe String
exprToSimpleString (S.Strings _ [s]) = Just s
exprToSimpleString _ = Nothing

exprToFingerprint :: S.Expr -> Maybe String
exprToFingerprint (S.Int _ _ lexeme) = Just lexeme
exprToFingerprint (S.Paren _ e) = exprToFingerprint e
exprToFingerprint _ = Nothing

renderFingerprint :: String -> String
renderFingerprint fp
  | Just formatted <- normalizeHexFingerprint fp = formatted
  | otherwise               = show fp
  where
    normalizeHexFingerprint raw =
      case dropWhile isSpace raw of
        '0':'x':_ -> Fingerprint.formatFingerprint <$> Fingerprint.parseFingerprint raw
        '0':'X':_ -> Fingerprint.formatFingerprint <$> Fingerprint.parseFingerprint raw
        _         -> Nothing

exprToPkgDeps :: S.Expr -> Either BuildSpecParseError (Maybe (Map.Map String PkgDep))
exprToPkgDeps (S.Dict _ assocs) = Just . Map.fromList . catMaybes <$> traverse assocToPkg assocs
  where
    assocToPkg (S.Assoc k v)
      | Just key <- exprToSimpleString k = fmap ((,) key) <$> tupleToPkg key v
    assocToPkg _ = Right Nothing
exprToPkgDeps _ = Right Nothing

tupleToPkg :: String -> S.Expr -> Either BuildSpecParseError (Maybe PkgDep)
tupleToPkg dep (S.Tuple _ _ kargs) = do
  let m = kwdToMap kargs
  f <- case Map.lookup "follows" m of
         Nothing -> Right Nothing
         Just expr -> case exprToSimpleString expr of
           Nothing -> Left (InvalidDependency dep "follows must be a plain string literal")
           Just ref -> case checkFollows ref (Map.keys m) of
             Left msg -> Left (InvalidDependency dep msg)
             Right () -> Right (Just ref)
  s <- case Map.lookup "subdir" m of
         Nothing -> Right Nothing
         Just expr -> case exprToSimpleString expr of
           Nothing -> Left (InvalidDependency dep "subdir must be a plain string literal")
           Just dir -> case checkSubdir dir of
             Left msg -> Left (InvalidDependency dep msg)
             Right () -> Right (Just dir)
  Right $ Just PkgDep { url = Map.lookup "url" m >>= exprToSimpleString
                     , hash = Map.lookup "hash" m >>= exprToSimpleString
                     , path = Map.lookup "path" m >>= buildOptionLiteral
                     , repo_url = Map.lookup "repo_url" m >>= exprToSimpleString
                     , repo_ref = Map.lookup "repo_ref" m >>= exprToSimpleString
                     , follows = f
                     , subdir = s
                     }
tupleToPkg dep (S.Paren _ e) = tupleToPkg dep e
tupleToPkg _ _ = Right Nothing

-- | Archive project paths use portable, relative directory names.
checkSubdir :: String -> Either String ()
checkSubdir dir
  | null dir || Posix.isAbsolute dir || Windows.hasDrive dir
    || '\\' `elem` dir || '\0' `elem` dir
    || ".." `elem` Posix.splitDirectories dir =
      Left "subdir must be a non-empty relative path using / and without .. components or NUL"
  | otherwise = Right ()

checkFollows :: String -> [String] -> Either String ()
checkFollows ref fields
  | length names < 2 || not (all validIdent names) =
      Left "follows must name a dependency through another dependency, for example \"stratoweave.yang\""
  | any (`elem` fields) ["url", "hash", "path", "repo_url", "repo_ref", "subdir"] =
      Left "follows cannot be combined with url, hash, path, repo_url, repo_ref or subdir"
  | otherwise = Right ()
  where
    names = S.dottedNames ref

exprToZigDeps :: S.Expr -> Either BuildSpecParseError (Maybe (Map.Map String ZigDep))
exprToZigDeps (S.Dict _ assocs) = Just . Map.fromList . catMaybes <$> traverse assocToZig assocs
  where
    assocToZig (S.Assoc k v)
      | Just key <- exprToSimpleString k = fmap ((,) key) <$> tupleToZig key v
    assocToZig _ = Right Nothing
exprToZigDeps _ = Right Nothing

tupleToZig :: String -> S.Expr -> Either BuildSpecParseError (Maybe ZigDep)
tupleToZig dep (S.Tuple _ _ kargs) = do
  let m = kwdToMap kargs
  opts <- maybe (Right Map.empty) (exprToOptions dep) (Map.lookup "options" m)
  Right $ Just ZigDep { zurl = Map.lookup "url" m >>= exprToSimpleString
                      , zhash = Map.lookup "hash" m >>= exprToSimpleString
                      , zpath = Map.lookup "path" m >>= exprToSimpleString
                      , options = opts
                      , artifacts = fromMaybe [] (Map.lookup "artifacts" m >>= exprToListStrings)
                      }
tupleToZig dep (S.Paren _ e) = tupleToZig dep e
tupleToZig _ _ = Right Nothing

exprToLibraries :: S.Expr -> Maybe (Map.Map String Library)
exprToLibraries (S.Dict _ assocs) = Just $ Map.fromList (mapMaybe assocToLibrary assocs)
  where
    assocToLibrary (S.Assoc k v) = do
      key <- exprToSimpleString k
      lib <- tupleToLibrary v
      pure (key, lib)
    assocToLibrary _ = Nothing
exprToLibraries _ = Nothing

tupleToLibrary :: S.Expr -> Maybe Library
tupleToLibrary (S.Tuple _ _ kargs) =
  let m = kwdToMap kargs
  in Just Library { libModules = fromMaybe [] (Map.lookup "modules" m >>= exprToListStrings)
                  , libLinkage = fromMaybe "static" (Map.lookup "linkage" m >>= exprToSimpleString)
                  }
tupleToLibrary (S.Paren _ e) = tupleToLibrary e
tupleToLibrary _ = Nothing

-- The derived_modules table.  To the left of its colon an entry has a name
-- or several in braces.  A name is a module name, or a dotted name followed
-- by .* for every module below it.  function is a module name followed by
-- the function's name.  The names and the function are written without
-- quotes.  args holds keyword arguments with literal values.  'lineOf'
-- gives the line of a location.
exprToDerivedModules :: (SrcLoc -> Int) -> S.Expr -> Either BuildSpecParseError [DerivedEntry]
exprToDerivedModules lineOf (S.Dict l assocs) = do
  entries <- traverse entry assocs
  either (Left . InvalidDerivedModules (lineOf l)) (const (Right entries)) (checkDerivedEntries entries)
  where
    entry (S.Assoc k v) = do
      let bad msg = Left (InvalidDerivedModules (lineOf (S.eloc k)) msg)
      -- The message does not show the key as it is read: the printer writes
      -- the * of .* in quotes.
      names <- maybe (bad ("to the left of its colon an entry has a name, or several names in braces, written without quotes: "
                           ++ "a module name such as schema, or a name such as layers.* for every module below layers. "
                           ++ "For example schema: (function=gen.schema) or {tables, layers.*}: (function=gen.modules)"))
                     (either bad Right . derivedNameSet) (entryNames k)
      let label = derivedNamesText names
      fields <- case unparen v of
                  S.Tuple _ S.PosNil kargs -> Right (kwdToMap kargs)
                  _ -> bad ("the entry " ++ label ++ " must be written as (function=..., inputs=[...], args=(...))")
      either bad Right (checkEntryFields label (Map.keys fields))
      fn <- case Map.lookup "function" fields of
              Nothing -> bad ("the entry " ++ label ++ " has no function")
              Just e  -> case dottedParts e of
                           Just parts@(_ : _ : _) -> Right (L.intercalate "." parts)
                           _ -> bad ("function of the entry " ++ label ++ " is a module name followed by the function's name, "
                                     ++ "written without quotes, for example function=gen.schema, found " ++ renderExpr e)
      ins <- case Map.lookup "inputs" fields of
               Nothing -> Right []
               Just e  -> maybe (bad ("inputs of the entry " ++ label ++ " must be a list of plain string literals")) Right (plainStrings e)
      let argument name e = maybe (bad ("the argument " ++ name ++ " of the entry " ++ label ++ " must be a literal: a string, a number, "
                                        ++ "True, False, None, a list, or a dict with strings as keys, found " ++ renderExpr e))
                                  Right (argValue e)
      args <- case unparen <$> Map.lookup "args" fields of
                Nothing -> Right Map.empty
                Just (S.Tuple _ S.PosNil kargs) -> Map.traverseWithKey argument (kwdToMap kargs)
                Just _ -> bad ("args of the entry " ++ label ++ " are the keyword arguments of its function, "
                               ++ "written as args=(name=value, ...), for example args=(prefix=\"S\", depth=3)")
      let e = DerivedEntry names fn ins args
      either bad (const (Right e)) (checkDerivedEntry e)
    entry (S.StarStar e) = Left (InvalidDerivedModules (lineOf (S.eloc e)) "an entry must be written as name: (function=...)")

    entryNames (S.Set _ elems) = traverse (\el -> case el of { S.Elem e -> entryName e; _ -> Nothing }) elems
    entryNames e               = (: []) <$> entryName e
    entryName                  = fmap (L.intercalate ".") . dottedParts

    argValue e = case e of
      S.Paren _ e'         -> argValue e'
      S.Strings{}          -> Ae.String . T.pack <$> buildOptionLiteral e
      S.Int _ i _          -> Just (Ae.toJSON i)
      S.Float _ d _        -> Just (Ae.Number (Sci.fromFloatDigits d))
      S.UnOp _ S.UMinus e' -> case argValue e' of
                                Just (Ae.Number n) -> Just (Ae.Number (negate n))
                                _                  -> Nothing
      S.Bool _ b           -> Just (Ae.Bool b)
      S.None _             -> Just Ae.Null
      S.List{}             -> Ae.toJSON <$> listOf argValue e
      S.Dict _ assocs      -> Ae.object <$> traverse (\a -> case a of
                                                              S.Assoc k v -> (,) <$> (K.fromString <$> buildOptionLiteral k) <*> argValue v
                                                              _           -> Nothing) assocs
      _                    -> Nothing
exprToDerivedModules lineOf e =
  Left (InvalidDerivedModules (lineOf (S.eloc e)) "expected a dict of entries, for example {schema: (function=gen.schema)}")

-- | The parts of a dotted name that is written without quotes.  A part in
-- quotes is read as the part without quotes, which a part that is a keyword
-- needs.  A * is a part wherever it is written, and 'checkDerivedEntry' and
-- 'checkGenerator' refuse the names that may not have one.
dottedParts :: S.Expr -> Maybe [String]
dottedParts (S.Var _ (S.NoQ n)) = (: []) <$> part n
dottedParts (S.Dot _ e n)       = (\ps p -> ps ++ [p]) <$> dottedParts e <*> part n
dottedParts _                   = Nothing

-- | A part of a dotted name: a name, or a *.
part :: S.Name -> Maybe String
part n
  | star n || validIdent (S.nstr n) = Just (S.nstr n)
  | otherwise                       = Nothing
  where
    -- The * of .* has the location of its one character (Parser.stardot),
    -- and a * in quotes has the location of the string with its quotes.
    star (S.Name (Loc start end) m) = TS.toString m == "*" && end == start + 1
    star _                          = False

-- | An expression without the parentheses around it.
unparen :: S.Expr -> S.Expr
unparen (S.Paren _ e) = unparen e
unparen e             = e

-- | The elements of a list expression, each read by 'element'.
listOf :: (S.Expr -> Maybe a) -> S.Expr -> Maybe [a]
listOf element (S.List _ elems) = traverse (\el -> case el of { S.Elem e -> element e; _ -> Nothing }) elems
listOf _ _                      = Nothing

-- | The strings of a list of plain string literals.
plainStrings :: S.Expr -> Maybe [String]
plainStrings = listOf buildOptionLiteral

-- The generators table.  To the left of its colon an entry has the name of
-- the generator, a string.  actor is a module name followed by the actor's
-- name, written without quotes.  description is a plain string literal,
-- and inputs and outputs are lists of paths, each a plain string literal.
-- 'lineOf' gives the line of a location.
exprToGenerators :: (SrcLoc -> Int) -> S.Expr -> Either BuildSpecParseError (Map String Generator)
exprToGenerators lineOf expr = case expr of
    S.Dict l assocs -> do
      gens <- foldM entry Map.empty assocs
      either (Left . InvalidGenerators (lineOf l)) (const (Right gens)) (checkGenerators gens)
    _ -> notDict expr
  where
    notDict e = Left (InvalidGenerators (lineOf (S.eloc e))
                        "expected a dict of generators, for example {\"webui\": (actor=tools.webui, outputs=[\"webui/build/\"])}")

    -- The generators so far with the generator of one more entry.
    entry gens (S.Assoc k v) = do
      let bad msg = Left (InvalidGenerators (lineOf (S.eloc k)) msg)
      name <- maybe (bad ("to the left of its colon an entry has the name of the generator, written as a string, for example \"webui\", found " ++ renderExpr k))
                    Right (buildOptionLiteral k)
      either bad Right (checkGeneratorName name)
      when (Map.member name gens) $ bad ("the generator " ++ name ++ " is in the table twice")
      fields <- case unparen v of
                  S.Tuple _ S.PosNil kargs -> either bad Right (namedFields ("the generator " ++ name) kargs)
                  _ -> bad ("the generator " ++ name ++ " must be written as (actor=..., outputs=[...]), "
                            ++ "with description=\"...\" and inputs=[...] when it has them")
      either bad Right (checkGeneratorFields name (Map.keys fields))
      actor <- case Map.lookup "actor" fields of
                 Nothing -> Right ""
                 Just e  -> maybe (bad ("actor of the generator " ++ name ++ " is a module name followed by the actor's name, "
                                        ++ "written without quotes, for example actor=tools.webui, found " ++ renderExpr e))
                                  (Right . L.intercalate ".") (dottedParts e)
      description <- case Map.lookup "description" fields of
                       Nothing -> Right Nothing
                       Just e  -> maybe (bad ("description of the generator " ++ name ++ " must be a plain string literal")) (Right . Just) (buildOptionLiteral e)
      let paths key = case Map.lookup key fields of
            Nothing -> Right []
            Just e  -> maybe (bad (key ++ " of the generator " ++ name ++ " must be a list of plain string literals")) Right (plainStrings e)
      gen <- Generator actor description <$> paths "inputs" <*> paths "outputs"
      either bad (const (Right (Map.insert name gen gens))) (checkGenerator name gen)
    entry _ (S.StarStar e) = notDict e

-- | The fields that an entry of generators may have.  'name' is the name
-- of the generator.
checkGeneratorFields :: String -> [String] -> Either String ()
checkGeneratorFields name fields = case filter (`notElem` ["actor", "description", "outputs", "inputs"]) fields of
  []          -> Right ()
  unknown : _ -> Left ("the generator " ++ name ++ " has the unknown field " ++ unknown ++ ". The fields are actor, description, outputs and inputs"
                       ++ if unknown `elem` ["function", "args"]
                            then ". A function that returns the source of a module belongs to an entry of derived_modules"
                            else "")

-- | Whether a text has the form of the name of a generator: ASCII letters,
-- digits, underscores and hyphens, and first a letter or an underscore.  A
-- name has no dot and no /, so acton build tells it from a source file.
isGeneratorName :: String -> Bool
isGeneratorName = validKey

-- | The name of a generator has the form of a name.
checkGeneratorName :: String -> Either String ()
checkGeneratorName name
  | validKey name = Right ()
  | otherwise     = Left (buildOptionString name ++ " is not a name of a generator. "
                          ++ "A name starts with an ASCII letter or an underscore and has only ASCII letters, digits, underscores and hyphens")

-- | What a generator must fulfil, whether it is read from Build.act or from
-- JSON: its name has the form of a name, its actor is a module name
-- followed by the actor's name, its description is one line, it has at
-- least one output path, each of
-- its paths is a path inside the project, outside out and other than
-- generate.json, and no input path overlaps an output path.  acton keeps
-- the name generate.json in the project root for a file in which it can
-- record the runs of the generators.  A run of a generator whose input path
-- overlaps an output path would change its own inputs.
checkGenerator :: String -> Generator -> Either String ()
checkGenerator name (Generator actor description ins outs)
  | Left msg <- checkGeneratorName name =
      Left msg
  | null actor =
      Left ("the generator " ++ name ++ " has no actor")
  | not (validDotted actor) || length (S.dottedNames actor) < 2 =
      Left ("actor of the generator " ++ name ++ " must be a module name followed by the actor's name, found " ++ show actor)
  | any (any (`elem` ['\n', '\r', '\0'])) description =
      Left ("description of the generator " ++ name ++ " is one line, which the help of acton build shows next to the name")
  | null outs =
      Left ("the generator " ++ name ++ " has no outputs. A generator names the files that its actor writes")
  | bad : _ <- filter (not . validProjectPath) paths =
      Left (path bad ++ " must be a relative path inside the project, using / and without . or .. components")
  | bad : _ <- filter ((== ["out"]) . take 1 . pathParts) paths =
      Left (path bad ++ " is in out, which a build writes and which is not committed")
  | bad : _ <- filter ((== ["generate.json"]) . pathParts) paths =
      Left (path bad ++ " is a name that acton keeps for a file of its own")
  | (i, o) : _ <- [ (i, o) | i <- ins, o <- outs, pathsOverlap i o ] =
      Left ("the generator " ++ name ++ " names " ++ buildOptionString i ++ " as an input and " ++ buildOptionString o ++ " as an output, and "
            ++ (if pathParts i == pathParts o then "they are one path" else "one is inside the other")
            ++ ". Name as inputs the files and directories that the actor reads and does not write")
  | otherwise = Right ()
  where
    paths  = ins ++ outs
    path p = "the path " ++ buildOptionString p ++ " of the generator " ++ name

-- | Every generator is valid, no two generators have output paths that
-- overlap, and the generators do not read each other's output in a circle.
-- Each run of one of two generators with output paths that overlap would
-- change the files that the other wrote.
checkGenerators :: Map String Generator -> Either String ()
checkGenerators gens = do
  mapM_ (uncurry checkGenerator) (Map.toList gens)
  case [ (a, x, b, y) | (a, ga) : rest <- L.tails (Map.toList gens), (b, gb) <- rest
                      , x <- generatorOutputs ga, y <- generatorOutputs gb, pathsOverlap x y ] of
    (a, x, b, y) : _ -> Left ("the generators " ++ a ++ " and " ++ b ++ " both write " ++ buildOptionString (inner x y) ++ ": "
                              ++ a ++ " names the output path " ++ buildOptionString x ++ " and " ++ b ++ " names " ++ buildOptionString y
                              ++ ". An output path belongs to one generator")
    []               -> Right ()
  void (generatorOrder gens)
  where inner x y = if length (pathParts x) >= length (pathParts y) then x else y

-- | The names of the generators in the order in which they run.  A
-- generator reads from another one when one of its input paths overlaps an
-- output path of the other, and it runs after the other.  Of the generators
-- that read from no generator that has still to run, the one whose name
-- sorts first runs next.  Generators that read each other's output in a
-- circle have no order, and the result is the message about them.
generatorOrder :: Map String Generator -> Either String [String]
generatorOrder gens = case (Map.lookupMin gens, Map.lookupMin (Map.filter null readsFrom)) of
    (Nothing, _)         -> Right []
    (_, Just (name, _))  -> (name :) <$> generatorOrder (Map.delete name gens)
    (Just (first, _), _) -> Left (circleText (circle [] first))
  where
    -- For each generator, the generators that it reads from, each after
    -- the input path that overlaps an output path of that generator.
    readsFrom = Map.mapWithKey (\name g -> [ (input, other) | input <- generatorInputs g, (other, o) <- Map.toList gens, other /= name
                                                           , any (pathsOverlap input) (generatorOutputs o) ]) gens
    firstRead = Map.mapMaybe listToMaybe readsFrom
    -- When every generator reads from another one: from 'name', go to the
    -- first generator that it reads from, and on from there, until a
    -- generator comes for the second time.  The generators from its first
    -- time on read each other's output in a circle.  Each is given with
    -- its input path and the generator that it reads from.
    circle seen name = case Map.lookup name firstRead of
      Just step | name `notElem` map fst seen -> circle ((name, step) : seen) (snd step)
      _                                      -> dropWhile ((/= name) . fst) (reverse seen)
    circleText members =
      "the generators " ++ listed " and " (map fst members) ++ " read each other's output: "
      ++ listed ", and " [ reader ++ " reads " ++ buildOptionString input ++ ", which " ++ writer ++ " writes" | (reader, (input, writer)) <- members ]
    -- Texts with a comma between them, and 'lastSep' before the last.
    listed lastSep texts = case reverse texts of
      final : before@(_ : _) -> L.intercalate ", " (reverse before) ++ lastSep ++ final
      _                      -> concat texts

-- | Whether two paths of a project overlap: they are one path, or one is
-- inside the other.  web/build and web/build/js overlap, and web/build and
-- web/builder do not.
pathsOverlap :: String -> String -> Bool
pathsOverlap a b = pathParts a `L.isPrefixOf` pathParts b || pathParts b `L.isPrefixOf` pathParts a

-- | The components of a path that is written with / between them, with or
-- without a / at its end.
pathParts :: String -> [String]
pathParts = Posix.splitDirectories . Posix.dropTrailingPathSeparator

-- | Whether a text is a path of derived_modules or of generators: a
-- relative path inside the project, with / between its components and
-- without a . or .. component.
validProjectPath :: String -> Bool
validProjectPath p = not (null parts) && not (Posix.isAbsolute p) && not (Windows.hasDrive p)
                     && '\\' `notElem` p && '\0' `notElem` p && '\n' `notElem` p
                     && all (`notElem` [".", ".."]) parts
  where parts = pathParts p

-- | The fields that an entry of derived_modules may have besides its names,
-- whether it is read from Build.act or from JSON.  'label' names the entry
-- in the message.
checkEntryFields :: String -> [String] -> Either String ()
checkEntryFields label fields = case filter (`notElem` ["function", "inputs", "args"]) fields of
  []          -> Right ()
  unknown : _ -> Left ("the entry " ++ label ++ " has the unknown field " ++ unknown ++ ". The fields are function, inputs and args")

-- | Whether a text is a dotted name: parts that have the form of a name,
-- with a dot between them.
validDotted :: String -> Bool
validDotted name = not (null name) && all validIdent (S.dottedNames name)

-- | Whether a text has the form of one part of a dotted name: letters,
-- digits and underscores, and no digit first.
validIdent :: String -> Bool
validIdent (c:cs) = (isAlpha c || c == '_') && all (\x -> isAlphaNum x || x == '_') cs
validIdent []     = False

-- | What an entry of derived_modules must fulfil, whether it is read from
-- Build.act or from JSON: it has a name, each name is a module name or a
-- dotted name followed by .*, no module is named twice, and the function,
-- the input paths and the argument names have their forms.  An input path
-- is a relative path inside the project and outside out: a build writes
-- out, so a file there is no input of a build.
checkDerivedEntry :: DerivedEntry -> Either String ()
checkDerivedEntry (DerivedEntry names fn ins args)
  | null names =
      Left "an entry has at least one name"
  | bad : _ <- filter (not . validDotted . withoutStar) (Set.toList names) =
      Left (show bad ++ if '*' `elem` bad
                          then " is not a name of an entry: a * is written only as the .* at the end of a name, "
                               ++ "as in layers.* for every module below layers"
                          else " is not a module name")
  | (what, why) : _ <- [ twice | n <- Set.toList names, a <- coveringNames n, Set.member a names, Just twice <- [namedTwice a n] ] =
      Left ("the entry " ++ label ++ " names " ++ what ++ " twice" ++ why)
  | not (validDotted fn) || length (S.dottedNames fn) < 2 =
      Left ("function of the entry " ++ label ++ " must be a module name followed by the function's name, found " ++ show fn)
  | bad : _ <- filter (not . validProjectPath) ins =
      Left (inputPath bad ++ " must be a relative path inside the project, using / and without . or .. components")
  | bad : _ <- filter ((== ["out"]) . take 1 . pathParts) ins =
      Left (inputPath bad ++ " is in out, which a build writes and which is not committed")
  | bad : _ <- filter (not . validIdent) (Map.keys args) =
      Left ("the argument name " ++ show bad ++ " of the entry " ++ label ++ " is not a parameter name")
  | otherwise = Right ()
  where
    label = derivedNamesText names
    inputPath p = "the input path " ++ buildOptionString p ++ " of the entry " ++ label

-- | Every entry is valid, no module is named by two entries, and no two
-- names of the table have leading names that differ only in the case of
-- letters.
checkDerivedEntries :: [DerivedEntry] -> Either String ()
checkDerivedEntries entries = do
  mapM_ checkDerivedEntry entries
  case [ twice | (i, e) <- numbered, n <- names e, a <- n : coveringNames n
               , any (/= i) (Map.findWithDefault [] a owners), Just twice <- [namedTwice a n] ] of
    (what, why) : _ -> Left ("two entries name " ++ what ++ why)
    []              -> Right ()
  case caseClash (concatMap names entries) of
    Just ((a, x), (b, y)) -> Left ("the names " ++ a ++ " and " ++ b ++ " start with " ++ x ++ " and " ++ y
                                   ++ ", which differ only in the case of letters. "
                                   ++ "A file system that ignores the case of letters has one file or directory for both.")
    Nothing               -> Right ()
  where
    names    = Set.toList . derivedNames
    numbered = zip [0 :: Int ..] entries
    -- The entries that have a name, by the name.
    owners   = Map.fromListWith (++) [ (n, [i]) | (i, e) <- numbered, n <- names e ]

kwdToMap :: S.KwdArg -> Map.Map String S.Expr
kwdToMap S.KwdNil = Map.empty
kwdToMap (S.KwdArg (S.Name _ n) e rest) = Map.insert (TS.toString n) e (kwdToMap rest)
kwdToMap (S.KwdStar _) = Map.empty

-- | The fields of an entry by name, or the message for a field that is
-- written twice and for a **.  'what' names the entry, for example "the
-- generator webui".
namedFields :: String -> S.KwdArg -> Either String (Map.Map String S.Expr)
namedFields what = go Map.empty
  where
    go fields S.KwdNil = Right fields
    go _ (S.KwdStar e) = Left (what ++ " has **" ++ renderExpr e ++ ". Each field is written as name=value")
    go fields (S.KwdArg n e rest)
      | Map.member name fields = Left (what ++ " has the field " ++ name ++ " twice")
      | otherwise              = go (Map.insert name e fields) rest
      where name = S.nstr n

-- Options must be a dict of plain string literals. Anything else (notably a
-- string with interpolation, which a literal brace becomes when written
-- unescaped) is an error rather than a silently dropped option.
exprToOptions :: String -> S.Expr -> Either BuildSpecParseError (Map.Map String String)
exprToOptions dep (S.Dict _ assocs) = Map.fromList <$> traverse kv assocs
  where kv (S.Assoc k v)
          | Just key <- optKey k =
              case exprToSimpleString v of
                Just val -> Right (key, val)
                Nothing  -> Left (UnsupportedOptionValue dep key)
        kv _ = Left (UnsupportedOptions dep)
        optKey k = exprToSimpleString k <|> (case k of { S.Var _ (S.NoQ n) -> Just (S.nstr n); _ -> Nothing })
exprToOptions dep _ = Left (UnsupportedOptions dep)

-- Application build options are command-line values, not Zig expressions.
-- Keep their names separate from options managed by the compiler itself.
checkBuildOptions :: Map String String -> Either BuildSpecParseError (Map String String)
checkBuildOptions opts = do
  mapM_ check (Map.toList opts)
  Right opts
  where
    check (key, value)
      | not (validKey key) = Left (InvalidBuildOption key "names must start with an ASCII letter or underscore and contain only ASCII letters, digits, underscores or hyphens")
      | reservedBuildOption key =
          Left (InvalidBuildOption key "this option is managed by the Acton compiler")
      | '\0' `elem` value = Left (InvalidBuildOption key "values cannot contain NUL characters")
      | otherwise = Right ()

-- | Whether the Acton compiler sets the build option itself, so that
-- Build.act may not set it.
reservedBuildOption :: String -> Bool
reservedBuildOption key =
  key `elem` ["target", "cpu", "optimize", "debug_all", "ofmt", "dynamic-linker", "db", "static", "no_threads"]
  || "acton_" `L.isPrefixOf` key

-- | Whether a text has the form of the name of a build option or of a
-- generator: ASCII letters, digits, underscores and hyphens, and first a
-- letter or an underscore.
validKey :: String -> Bool
validKey (c:cs) = (isAscii c && isAlpha c || c == '_')
               && all (\x -> isAscii x && isAlphaNum x || x == '_' || x == '-') cs
validKey []     = False

exprToBuildOptions :: S.Expr -> Either BuildSpecParseError (Map String String)
exprToBuildOptions (S.Dict _ assocs) = do
  opts <- Map.fromList <$> traverse option assocs
  checkBuildOptions opts
  where
    option (S.Assoc k v) = case (buildOptionLiteral k, buildOptionLiteral v) of
      (Just key, Just value) -> Right (key, value)
      (Just key, Nothing) -> Left (InvalidBuildOption key "values must be plain string literals; write literal braces escaped as {{ and }}")
      _ -> Left InvalidBuildOptions
    option _ = Left InvalidBuildOptions
exprToBuildOptions _ = Left InvalidBuildOptions

-- The AST retains C escapes, including UTF-8 byte escapes. Decode each literal
-- fragment before joining it; unlike dependency options these are not C/Zig code.
buildOptionLiteral :: S.Expr -> Maybe String
buildOptionLiteral (S.Strings _ parts) = do
  bytes <- BS.pack . concat <$> traverse S.literalBytes parts
  either (const Nothing) (Just . T.unpack) (TE.decodeUtf8' bytes)
buildOptionLiteral _ = Nothing

-- Haskell's numeric character escapes are decimal; Acton uses octal/hex.
buildOptionString :: String -> String
buildOptionString value = "\"" ++ concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '{' = "{{"
    escape '}' = "}}"
    escape c
      | ord c < 32 || ord c == 127 = "\\x" ++ (if ord c < 16 then "0" else "") ++ showHex (ord c) ""
      | otherwise = [c]

exprToListStrings :: S.Expr -> Maybe [String]
exprToListStrings (S.List _ elems) = Just $ mapMaybe elemStr elems
  where elemStr (S.Elem e) = exprToSimpleString e
        elemStr _ = Nothing
exprToListStrings _ = Nothing

-- No fallback text parsing; we rely on the AST exclusively for semantics and
-- use source locations only to find brace body spans for splicing.
