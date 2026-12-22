||| Unified test runner with coverage collection
||| REQ_COV_UNI_001 - REQ_COV_UNI_003
module Coverage.UnifiedRunner

import Coverage.Types
import public Coverage.Collector
import public Coverage.DumpcasesParser
import public Coverage.Core.RuntimeHit
import public Coverage.Core.PathCoverage
import Coverage.Boundary.Canonical
import Idris2.CoverageFamily
import Coverage.Core.DumppathsJson
import Coverage.Exclusions
import Coverage.PathCoverage
import Coverage.Standardization.Types
import Coverage.StaticParts
import Coverage.PartsStore
import Data.SortedMap
import System
import System.Clock
import System.File
import System.Directory
import Data.List
import Data.List1
import Data.Either
import Data.Maybe
import Data.String

%default covering

-- =============================================================================
-- Temporary File Generation
-- =============================================================================

||| Generate unique identifier from timestamp
getUniqueId : IO String
getUniqueId = do
  t <- clockTime Monotonic
  pure $ "test_" ++ show (seconds t) ++ "_" ++ show (nanoseconds t `mod` 100000)

||| Join strings with separator
joinStrings : String -> List String -> String
joinStrings sep [] = ""
joinStrings sep [x] = x
joinStrings sep (x :: xs) = x ++ sep ++ joinStrings sep xs

splitPath : String -> (String, String)
splitPath path =
  let parts = forget $ split (== '/') path in
  case reverse parts of
    [] => (".", path)
    [name] => (".", name)
    (name :: revDirs) => (joinBy "/" (reverse revDirs), name)

||| Shell prelude for using the installed Idris2 app resolved from a neutral directory.
||| This avoids local pack.toml interference when running inside target projects.
installedIdrisPrelude : String
installedIdrisPrelude =
  -- Never wait on a prompt inside a measurement: a git fetch that pack runs for a
  -- dependency must fail, and say why, rather than sit on a host-key or credential
  -- prompt (44+ minutes, no timeout, clean NixOS box 2026-09-30).
  "export GIT_TERMINAL_PROMPT=0 GIT_SSH_COMMAND='ssh -o BatchMode=yes -o ConnectTimeout=10'"
  ++ " && APP=\"$(cd /tmp && pack app-path idris2)\""
  ++ " && export IDRIS2_PACKAGE_PATH=\"$(cd /tmp && pack package-path)\""
  ++ " && export IDRIS2_LIBS=\"$(cd /tmp && pack libs-path)\""
  ++ " && export IDRIS2_DATA=\"$(cd /tmp && pack data-path)\""

trimLog : String -> String
trimLog = trim

toAbsolutePath : String -> IO String
toAbsolutePath path =
  if isPrefixOf "/" path
     then pure path
     else do
       Just cwd <- currentDir
         | Nothing => pure path
       pure (cwd ++ "/" ++ path)

removeFileIfExistsSafe : String -> IO ()
removeFileIfExistsSafe path = do
  _ <- removeFile path
  pure ()

||| Resolve the instrumented (forked) compiler: IDRIS2_BIN if set, else the
||| conventional fork checkout location if it exists. This makes the
||| pack-independent fork route the DEFAULT: a host only needs the fork cloned
||| and built at ~/code/idrislang-idris2 for `pull + rebuild` to yield a working
||| instrument — no env setup, no reliance on pack's app-path/package-path
||| (which, on a host with a broken pack store, made the numerator silently 0).
||| The pack prelude remains the last-resort fallback only when no fork exists.
export
resolveIdris2Override : IO (Maybe String)
resolveIdris2Override = do
  menv <- getEnv "IDRIS2_BIN"
  case menv of
    Just b => pure (Just b)
    Nothing => do
      mhome <- getEnv "HOME"
      case mhome of
        Nothing => pure Nothing
        Just home => do
          let conv = home ++ "/code/idrislang-idris2/build/exec/idris2"
          rc <- system ("test -x " ++ conv)
          pure (if rc == 0 then Just conv else Nothing)

buildPrelude : Maybe String -> String
buildPrelude idris2Override =
  case idris2Override of
    Just app =>
      -- Fork override: the fork resolves its OWN prefix (deps are installed
      -- into it by installNeededDepsIntoFork). Do NOT export pack's
      -- IDRIS2_PACKAGE_PATH/LIBS/DATA here: on a host whose pack toolchain is
      -- stock upstream (no dumppaths runtime), that mixes the fork compiler
      -- with stock support — the build succeeds and the denominator is
      -- emitted, but the path-hit runtime never fires, so the numerator is
      -- silently 0 (alice's 0/185 regression). The web PathRunner's fork
      -- build never exported pack paths, which is why web measured correctly
      -- on the same host.
      "APP=\"" ++ app ++ "\""
    Nothing => installedIdrisPrelude

||| Idris2's "Failed to resolve the dependencies for X:" error as ONE line: the
||| header, each `Required …` line, and the `Searched for packages in:` dirs.
||| The resolver puts the cause on the lines AFTER the colon, so a reader that
||| keeps only the first line saw nothing after it (Frank's box, 2026-10-02).
||| Nothing when the log has no such error.
export
resolverSummary : String -> Maybe String
resolverSummary log =
  let ls = map trim (lines log)
      header = find (isInfixOf "Failed to resolve the dependencies for") ls
      required = filter (isPrefixOf "Required ") ls
      searched = takeWhile (/= "") (drop 1 (dropWhile (not . isPrefixOf "Searched for packages in") ls))
  in map (\h => h ++ " " ++ joinBy "; " required
                ++ (if null searched then "" else " | searched: " ++ joinBy ", " searched))
         header

||| A failed build's log, the resolver summary (if any) first.
withResolverSummary : String -> String
withResolverSummary log = maybe log (\s => s ++ "\n" ++ log) (resolverSummary log)

||| Build an ipkg, preferring direct Idris2 and falling back to pack.
||| Returns captured failure logs so downstream callers can surface the real cause.
||| `heldBy`: a lock file the compiler process itself holds while it runs, for a build
||| that writes into something shared: if the caller dies, the compile left behind
||| still keeps others out.
buildIpkgHolding : (heldBy : Maybe String) -> (cleanFirst : Bool) -> String -> String -> IO (Either String ())
buildIpkgHolding heldBy cleanFirst projectDir ipkgName = do
  idris2Override <- resolveIdris2Override
  absProjectDir <- toAbsolutePath projectDir
  let directLog = absProjectDir ++ "/.idris2-coverage-build-direct.log"
  let packLog = absProjectDir ++ "/.idris2-coverage-build-pack.log"
  removeFileIfExistsSafe directLog
  removeFileIfExistsSafe packLog

  let appPrelude = buildPrelude idris2Override
  when cleanFirst $
    do let cleanCmd = appPrelude
                   ++ " && cd " ++ absProjectDir
                   ++ " && \"$APP\" --clean " ++ ipkgName ++ " > /dev/null 2>&1"
       putStrLn "    Cleaning temp path coverage build..."
       _ <- system cleanCmd
       putStrLn "    Clean complete."
       pure ()
  let directCmd = appPrelude
               ++ " && cd " ++ absProjectDir
               ++ " && " ++ maybe "" (\l => "flock -n '" ++ l ++ "' ") heldBy
               ++ "\"$APP\" --build " ++ ipkgName ++ " > " ++ directLog ++ " 2>&1"
  putStrLn "    Running direct path coverage build..."
  directExit <- system directCmd
  putStrLn $ "    Direct path coverage build exit: " ++ show directExit
  if directExit == 0
     then do
       removeFileIfExistsSafe directLog
       pure $ Right ()
     else do
       directMsg <- readFile directLog
       case idris2Override of
         Just _ => do
           removeFileIfExistsSafe directLog
           let directSummary = either (\err => "unable to read direct-build log: " ++ show err)
                                      (withResolverSummary . trimLog) directMsg
           pure $ Left $ "direct idris2 build failed: " ++ directSummary
         Nothing => do
           let packCmd = "cd " ++ absProjectDir ++ " && pack build " ++ ipkgName ++ " > " ++ packLog ++ " 2>&1"
           packExit <- system packCmd
           if packExit == 0
              then do
                removeFileIfExistsSafe directLog
                removeFileIfExistsSafe packLog
                pure $ Right ()
              else do
                packMsg <- readFile packLog
                removeFileIfExistsSafe directLog
                removeFileIfExistsSafe packLog
                let directSummary = either (\err => "unable to read direct-build log: " ++ show err)
                                           (withResolverSummary . trimLog) directMsg
                let packSummary = either (\err => "unable to read pack-build log: " ++ show err)
                                         trimLog packMsg
                pure $ Left $
                  "direct idris2 build failed: " ++ directSummary ++ "\n"
                  ++ "pack fallback failed: " ++ packSummary

buildIpkgWithClean : Bool -> String -> String -> IO (Either String ())
buildIpkgWithClean = buildIpkgHolding Nothing

buildIpkg : String -> String -> IO (Either String ())
buildIpkg = buildIpkgWithClean False

||| Generate temporary test runner source code
||| The test modules must export a `runAllTests : IO ()` function
generateTempRunner : String -> List String -> String
generateTempRunner modName testModules = unlines
  [ "module " ++ modName
  , ""
  , unlines (map (\m => "import " ++ m) testModules)
  , ""
  , "main : IO ()"
  , "main = do"
  , unlines (map (\m => "  " ++ m ++ ".runAllTests") testModules)
  ]

||| Generate a temporary wrapper that imports all project modules.
||| This forces Idris2 to emit case trees for library packages with no executable.
generateImportWrapper : String -> List String -> String
generateImportWrapper modName modules = unlines
  [ "module " ++ modName
  , ""
  , unlines (map (\m => "import " ++ m) modules)
  , ""
  , "main : IO ()"
  , "main = pure ()"
  ]

||| Generate temporary .ipkg file
||| @depends - Additional package dependencies (e.g., from target project's ipkg)
||| @sourcedir - Source directory (from target project's ipkg, defaults to "src")
||| @dumpcasesPath - Optional path for --dumpcases output (Nothing = profile only)
generateTempIpkgWithOpts : String -> String -> List String -> String -> List String -> String -> Maybe String -> Maybe String -> String
generateTempIpkgWithOpts pkgName mainMod modules execName depends sourcedir opts builddir =
  let allDepends = "base, contrib, idris2-coverage" ++
        (if null depends then "" else ", " ++ joinStrings ", " depends)
      optsLine = case opts of
        Just optStr => ["opts = \"" ++ optStr ++ "\""]
        Nothing => []
      builddirLine = case builddir of
        Just dir => ["builddir = \"" ++ dir ++ "\""]
        Nothing => []
  in unlines
    ( [ "package " ++ pkgName ]
   ++ optsLine
   ++ builddirLine
   ++ [ "sourcedir = \"" ++ sourcedir ++ "\""
      , "main = " ++ mainMod
      , "executable = " ++ execName
      , "depends = " ++ allDepends
      , "modules = " ++ joinStrings ", " modules
      ])

generateTempIpkg : String -> String -> List String -> String -> List String -> String -> Maybe String -> String
generateTempIpkg pkgName mainMod modules execName depends sourcedir dumpcasesPath =
  let opts = case dumpcasesPath of
        Just path => Just ("--profile --dumpcases " ++ path)
        Nothing => Just "--profile"
  in generateTempIpkgWithOpts pkgName mainMod modules execName depends sourcedir opts Nothing

||| Generate pack.toml with idris2-coverage dependency from GitHub
|||
||| This function creates a pack.toml that references idris2-coverage from GitHub,
||| ensuring portability across different development environments.
|||
||| If the target project already has a pack.toml with custom dependencies,
||| those are preserved and merged with the idris2-coverage reference.
|||
||| @projectPackToml - Content of project's existing pack.toml (empty string if none)
||| @return - Complete pack.toml content with idris2-coverage dependency
||| The idris2-coverage dependency block the temp pack.toml carries.
||| `Just dir` = a checkout of pkgs/Idris2Coverage on this machine: a `local` dep,
||| no network. `Nothing` = fetch from GitHub over HTTPS, which a public repository
||| serves with no credentials. Until 2026-09-30 this was an SSH url: SSH needs a
||| registered key even for a public repository, and on a machine with no ~/.ssh
||| the clone waited on the host-key prompt for 44+ minutes with no timeout while
||| the same `git ls-remote` over HTTPS took 1 s (clean NixOS box).
||| The coverage stack's dependency closure, as (pack name, package dir under
||| pkgs/, ipkg). idris2-coverage depends on idris2-coverage-core, which depends
||| on idris2-coverage-standardization and idris2-delivery-kind; a probe
||| pack.toml that names only idris2-coverage fails dep resolution with
||| `Unknown package idris2-coverage-core` (clean NixOS, 2026-09-30, the fourth
||| distinct cause of `coverage_percent=unknown` on that box). Kept in one place
||| so the local and the HTTPS blocks cannot drift.
export
coverageClosure : List (String, String, String)
coverageClosure =
  [ ("idris2-coverage",                 "Idris2Coverage",                "idris2-coverage.ipkg")
  , ("idris2-coverage-core",            "Idris2CoverageCore",            "idris2-coverage-core.ipkg")
  , ("idris2-coverage-standardization", "Idris2CoverageStandardization", "idris2-coverage-standardization.ipkg")
  , ("idris2-delivery-kind",            "Idris2DeliveryKind",            "idris2-delivery-kind.ipkg")
  ]

||| Parent directory of a path (`/a/b/c` → `/a/b`; no slash → `.`).
parentDir : String -> String
parentDir p = case break (== '/') (unpack (reverse p)) of
  (_, '/' :: rest) => if null rest then "/" else reverse (pack rest)
  _                => "."

||| One `[custom.all.<name>]` block for every package of the closure. Local: the
||| given dir is pkgs/Idris2Coverage of a checkout, and its siblings are the
||| other packages. HTTPS: the same GitHub repository, one ipkg path each.
export
coverageDepBlock : Maybe String -> String
coverageDepBlock (Just dir) =
  "# Auto-generated: idris2-coverage and its dependency closure for test profiling (local checkout)\n"
  ++ concatMap (\(name, pkgDir, ipkg) => unlines
       [ "[custom.all." ++ name ++ "]"
       , "type   = \"local\""
       , "path   = \"" ++ (if name == "idris2-coverage" then dir else parentDir dir ++ "/" ++ pkgDir) ++ "\""
       , "ipkg   = \"" ++ ipkg ++ "\""
       , "" ]) coverageClosure
coverageDepBlock Nothing =
  "# Auto-generated: idris2-coverage and its dependency closure for test profiling\n"
  ++ "# This enables Coverage.Profiler to track function hits during test execution\n"
  ++ concatMap (\(name, pkgDir, ipkg) => unlines
       [ "[custom.all." ++ name ++ "]"
       , "type   = \"github\""
       , "url    = \"https://github.com/shogochiai/idris2-magical-utils.git\""
       , "commit = \"latest\""
       , "ipkg   = \"pkgs/" ++ pkgDir ++ "/" ++ ipkg ++ "\""
       , "" ]) coverageClosure

||| Drop the closure blocks the project's own pack.toml already declares (a
||| duplicate `[custom.all.<name>]` table is a TOML error, and a project that
||| vendors idris2-coverage declares it itself).
export
withoutDeclared : (projectPackToml : String) -> (block : String) -> String
withoutDeclared conf block = unlines (go False (lines block))
  where
    declared : String -> Bool
    declared header = isInfixOf header conf
    -- skipping = inside a block the project already declares; a blank line ends it
    go : (skipping : Bool) -> List String -> List String
    go _     []        = []
    go True  (l :: ls) = if trim l == "" then go False ls else go True ls
    go False (l :: ls) =
      if isPrefixOf "[custom.all." (trim l) && declared (trim l)
        then go True ls
        else l :: go False ls

export
generateTempPackTomlWith : Maybe String -> String -> String
generateTempPackTomlWith localCoverage projectPackToml =
  let coverageDef = withoutDeclared projectPackToml (coverageDepBlock localCoverage)
  in if projectPackToml == ""
       then coverageDef
       else projectPackToml ++ "\n\n" ++ coverageDef

||| The pre-2026-09-30 entry point: no local checkout known, HTTPS from GitHub.
generateTempPackToml : String -> String
generateTempPackToml projectPackToml = generateTempPackTomlWith Nothing projectPackToml

||| Where a checkout of pkgs/Idris2Coverage would be, relative to the measured
||| project: the sibling layout every luci project uses (`../idris2-magical-utils`
||| beside the repo), one and two levels deeper for a package dir, and ~/code as
||| a last try. Pure list of candidates; the caller keeps the first that exists.
export
localCoverageCandidates : (projectDir : String) -> (home : String) -> List String
localCoverageCandidates projectDir home =
  [ projectDir ++ "/../idris2-magical-utils/pkgs/Idris2Coverage"
  , projectDir ++ "/../../idris2-magical-utils/pkgs/Idris2Coverage"
  , projectDir ++ "/../../../idris2-magical-utils/pkgs/Idris2Coverage"
  , home ++ "/code/idris2-magical-utils/pkgs/Idris2Coverage"
  ]

||| The first candidate that holds idris2-coverage.ipkg, or Nothing.
findLocalCoverage : String -> IO (Maybe String)
findLocalCoverage projectDir = do
  home <- map (fromMaybe "") (getEnv "HOME")
  go (localCoverageCandidates projectDir home)
  where
    go : List String -> IO (Maybe String)
    go [] = pure Nothing
    go (d :: ds) = do
      ok <- exists (d ++ "/idris2-coverage.ipkg")
      if ok then pure (Just d) else go ds

||| Parent directory of a path (drop the last "/segment"). "" or "/" at the root.
parentOf : String -> String
parentOf path =
  let segs = forget (split (== '/') path)
      kept = case reverse segs of
               (_ :: rest) => reverse rest
               []          => []
  in case kept of
       []   => ""
       [""] => "/"
       _    => fastConcat (intersperse "/" kept)

||| Rewrite each `path = "rel"` in pack.toml content so a relative dep path
||| resolves from `baseDir` regardless of where the temp pack.toml is written.
||| pack resolves a local dep's `path` relative to the pack.toml that declares it;
||| when we INHERIT an ancestor pack.toml into a package-dir temp pack.toml, its
||| relative paths (e.g. "../idris2-magical-utils/pkgs/Foo") would otherwise
||| resolve from the wrong dir and dependency resolution fails. Absolutizing
||| against the ancestor dir makes them location-independent. Already-absolute
||| paths (leading "/") are left untouched.
absolutizePackPaths : (baseDir : String) -> (content : String) -> String
absolutizePackPaths baseDir content = unlines (map rewriteLine (lines content))
  where
    -- the value inside `path = "..."`, or Nothing if this isn't a path line
    pathValue : String -> Maybe String
    pathValue line =
      let t = trim line in
      if isPrefixOf "path" t
        then case break (== '=') (unpack t) of
               (_, eqRest) =>
                 let afterEq = trim (pack (drop 1 eqRest))
                 in if isPrefixOf "\"" afterEq
                      then Just (pack (takeWhile (/= '"') (drop 1 (unpack afterEq))))
                      else Nothing
        else Nothing

    rewriteLine : String -> String
    rewriteLine line =
      case pathValue line of
        Nothing  => line
        Just rel =>
          if isPrefixOf "/" rel
            then line                                    -- already absolute
            else "path = \"" ++ baseDir ++ "/" ++ rel ++ "\""

||| The user pack.toml pack itself reads: $PACK_USER_DIR/pack.toml, else
||| $XDG_CONFIG_HOME/pack/pack.toml, else $HOME/.config/pack/pack.toml.
export
userPackTomlPath : (packUserDir : Maybe String) -> (xdgConfig : Maybe String) -> (home : Maybe String) -> Maybe String
userPackTomlPath (Just d) _ _ = Just (d ++ "/pack.toml")
userPackTomlPath Nothing (Just x) _ = Just (x ++ "/pack/pack.toml")
userPackTomlPath Nothing Nothing (Just h) = Just (h ++ "/.config/pack/pack.toml")
userPackTomlPath Nothing Nothing Nothing = Nothing

||| Two pack.toml texts as one, either side possibly empty.
export
joinPackTomls : String -> String -> String
joinPackTomls a b =
  if trim b == "" then a else if trim a == "" then b else a ++ "\n\n" ++ b

readUserPackToml : IO String
readUserPackToml = do
  d <- getEnv "PACK_USER_DIR"
  x <- getEnv "XDG_CONFIG_HOME"
  h <- getEnv "HOME"
  case userPackTomlPath d x h of
    Nothing => pure ""
    Just p => do
      Right c <- readFile p
        | Left _ => pure ""
      pure (absolutizePackPaths (parentOf p) c)

||| Read the project's pack.toml, preserving its custom dependency entries.
||| If the package has no pack.toml of its own, walk UP to the nearest ancestor
||| pack.toml and inherit it — pack resolves custom local deps (e.g.
||| idris2-react-native-lib, idris2-delivery-kind) from an ancestor pack.toml, so
||| the temp coverage build must too, else web/native apps and monorepo
||| sub-packages fail with "no matching version is installed". Inherited
||| relative `path =` entries are absolutized against the ancestor dir so they
||| resolve correctly from the package-dir temp pack.toml. Bounded walk.
export
readProjectPackToml : String -> IO String
readProjectPackToml projectDir = do
  absDir <- toAbsolutePath projectDir
  -- The package's own pack.toml: paths are already correct relative to it. But a
  -- monorepo sub-package's own pack.toml is often PARTIAL (e.g. just
  -- `[custom.all.etherclaw]` self-registration) while the real local-dep
  -- definitions (toml, lazyshared, idris2-test-suite, …) live in an ANCESTOR
  -- pack.toml. Stopping at the partial own file made installNeededDepsIntoFork
  -- find 0 local deps → the numerator build then failed "Module … not found".
  -- So MERGE: own (verbatim) ++ nearest ancestor (paths absolutized). Later
  -- duplicate [custom.all.X] blocks are harmless; localDepEntries dedups by name.
  ownContent <- readFile (projectDir ++ "/pack.toml")
  ancestor <- inheritFrom (parentOf absDir) 8
  -- Last, the USER pack.toml: pack reads it for every project, so a local package
  -- registered only there (the luci installer registers idris2-icwasm there; an
  -- onboarded project's own local packages may live there too) resolves under
  -- pack and must be installable into the fork as well.
  user <- readUserPackToml
  let projectPart = case ownContent of
                      Right own => if ancestor == "" then own else own ++ "\n\n" ++ ancestor
                      Left _    => ancestor
  pure $ joinPackTomls projectPart user
  where
    inheritFrom : String -> Nat -> IO String
    inheritFrom _ Z = pure ""
    inheritFrom dir (S fuel) =
      if dir == "" || dir == "/"
        then do
          Right c <- readFile "/pack.toml"
            | Left _ => pure ""
          pure (absolutizePackPaths "/" c)
        else do
          Right c <- readFile (dir ++ "/pack.toml")
            | Left _ => inheritFrom (parentOf dir) fuel
          pure (absolutizePackPaths dir c)

||| The string value of a `key = "value"` toml line (already trimmed), or Nothing.
tomlStringField : (key : String) -> String -> Maybe String
tomlStringField key line =
  let t = trim line in
  if isPrefixOf key t
    then case break (== '=') (unpack t) of
           (_, eqRest) =>
             let afterEq = trim (pack (drop 1 eqRest))
             in if isPrefixOf "\"" afterEq
                  then Just (pack (takeWhile (/= '"') (drop 1 (unpack afterEq))))
                  else Nothing
    else Nothing

||| Extract (depName, absolutePath, ipkgFileName) for every `type = "local"` custom
||| dep in pack.toml content. Paths are expected already absolutized (see
||| absolutizePackPaths). Used to install local deps into the FORKED compiler's
||| package path before a direct `idris2 --build` (which reads neither pack.toml
||| nor pack's store — only ~/.idris2 and ./depends).
export
localDepEntries : String -> List (String, String, String)
localDepEntries content = go (lines content) Nothing Nothing Nothing Nothing []
  where
    -- the dep NAME from a `[custom.all.<name>]` (or `[custom.<profile>.<name>]`)
    -- header — the last dot-segment, trailing ']' stripped.
    blockName : String -> Maybe String
    blockName line =
      let t = trim line in
      if isPrefixOf "[custom." t
        then let inner = pack (filter (\c => c /= '[' && c /= ']') (unpack t))
             in case reverse (forget (split (== '.') inner)) of
                  (n :: _) => Just (trim n)
                  []       => Nothing
        else Nothing

    -- track current block's name/type/path/ipkg; flush (name,path,ipkg) when type=local
    go : List String -> (mname : Maybe String) -> (mty : Maybe String) -> (mpath : Maybe String)
       -> (mipkg : Maybe String) -> List (String, String, String) -> List (String, String, String)
    flush : Maybe String -> Maybe String -> Maybe String -> Maybe String
          -> List (String, String, String) -> List (String, String, String)
    flush (Just n) (Just "local") (Just p) (Just i) acc = (n, p, i) :: acc
    flush _ _ _ _ acc = acc

    go [] mname mty mpath mipkg acc = reverse (flush mname mty mpath mipkg acc)
    go (l :: ls) mname mty mpath mipkg acc =
      let t = trim l in
      case blockName l of
        Just n  => go ls (Just n) Nothing Nothing Nothing (flush mname mty mpath mipkg acc)
        Nothing =>
          if isPrefixOf "[" t
            -- a non-custom block ends the current custom block
            then go ls Nothing Nothing Nothing Nothing (flush mname mty mpath mipkg acc)
            else
              let mty'   = maybe mty   Just (tomlStringField "type" l)
                  mpath' = maybe mpath Just (tomlStringField "path" l)
                  mipkg' = maybe mipkg Just (tomlStringField "ipkg" l)
              in go ls mname mty' mpath' mipkg' acc

||| Extract (depName, url, commit, ipkgFileName) for every `type = "github"` (or `"git"`) custom dep in pack.toml
||| content that names a commit (REQ_COV_FORK_DEPS_REMOTE_001). `installNeededDepsIntoFork` used to see only `local`
||| entries, so a dependency declared by url, such as `toml`, was never installed into the fork's package path: the
||| instrumented build could not resolve it and produced no dumppaths.json while exiting 0 (2026-08-04, and again for
||| pkgs/LuciBFF on 2026-10-27: every LuciBFF DevRequest failed localQEQ). A dep without a commit is not pinned and is
||| left out on purpose.
export
remoteDepEntries : String -> List (String, String, String, String)
remoteDepEntries content = go (lines content) Nothing Nothing Nothing Nothing Nothing []
  where
    blockName : String -> Maybe String
    blockName line =
      let t = trim line in
      if isPrefixOf "[custom." t
        then let inner = pack (filter (\c => c /= '[' && c /= ']') (unpack t))
             in case reverse (forget (split (== '.') inner)) of
                  (n :: _) => Just (trim n)
                  []       => Nothing
        else Nothing

    flush : Maybe String -> Maybe String -> Maybe String -> Maybe String -> Maybe String
          -> List (String, String, String, String) -> List (String, String, String, String)
    flush (Just n) (Just ty) (Just u) (Just c) (Just i) acc =
      if ty == "github" || ty == "git" then (n, u, c, i) :: acc else acc
    flush _ _ _ _ _ acc = acc

    go : List String -> Maybe String -> Maybe String -> Maybe String -> Maybe String -> Maybe String
      -> List (String, String, String, String) -> List (String, String, String, String)
    go [] mname mty murl mcommit mipkg acc = reverse (flush mname mty murl mcommit mipkg acc)
    go (l :: ls) mname mty murl mcommit mipkg acc =
      let t = trim l in
      case blockName l of
        Just n  => go ls (Just n) Nothing Nothing Nothing Nothing (flush mname mty murl mcommit mipkg acc)
        Nothing =>
          if isPrefixOf "[" t
            then go ls Nothing Nothing Nothing Nothing Nothing (flush mname mty murl mcommit mipkg acc)
            else
              let mty'     = maybe mty     Just (tomlStringField "type" l)
                  murl'    = maybe murl    Just (tomlStringField "url" l)
                  mcommit' = maybe mcommit Just (tomlStringField "commit" l)
                  mipkg'   = maybe mipkg   Just (tomlStringField "ipkg" l)
              in go ls mname mty' murl' mcommit' mipkg' acc

||| Where a remote dep is cloned: <root>/<name>-<commit>. The commit is in the name, so a changed pin is a new directory.
export
remoteDepDir : (root, name, commit : String) -> String
remoteDepDir root name commit = root ++ "/" ++ name ++ "-" ++ commit

||| The cache root of cloned remote deps: IDRIS2_COV_DEPS_DIR, else $HOME/.cache/idris2-cov/deps.
remoteDepsRoot : IO String
remoteDepsRoot = do
  e <- getEnv "IDRIS2_COV_DEPS_DIR"
  h <- getEnv "HOME"
  pure (case e of
          Just d => if d == "" then fromMaybe "" h ++ "/.cache/idris2-cov/deps" else d
          Nothing => fromMaybe "" h ++ "/.cache/idris2-cov/deps")

||| Clone a remote dep at its pinned commit (once) and give back the (name, dir, ipkg) of a local entry. Nothing when the
||| clone or the checkout failed (offline, a wrong commit): the dep then stays in the NOT INSTALLABLE list, loudly.
fetchRemoteDep : (root : String) -> (String, String, String, String) -> IO (Maybe (String, String, String))
fetchRemoteDep root (name, url, commit, ipkg) = do
  let dir = remoteDepDir root name commit
  Right _ <- readFile (dir ++ "/" ++ ipkg)
    | Left _ => do
        rc <- system ("mkdir -p '" ++ root ++ "' && rm -rf '" ++ dir ++ "' && git clone -q '" ++ url ++ "' '" ++ dir
                      ++ "' > '/tmp/idris2-cov-fetch-" ++ name ++ ".log' 2>&1 && git -C '" ++ dir ++ "' checkout -q '" ++ commit
                      ++ "' >> '/tmp/idris2-cov-fetch-" ++ name ++ ".log' 2>&1")
        if rc == 0 then pure (Just (name, dir, ipkg)) else pure Nothing
  pure (Just (name, dir, ipkg))

||| The coverage stack the temp ipkg always pulls in (generateTempIpkgWithOpts
||| hardcodes idris2-coverage; it depends on these). Always install these.
export
coverageStackDeps : List String
coverageStackDeps = map (\(n, _, _) => n) coverageClosure

||| The package name of one `depends` entry, version bound dropped:
||| `wagyu-dao-core >= 0.1.0` and `base>=0.8` give `wagyu-dao-core` and `base`.
export
dependName : String -> String
dependName e =
  pack (takeWhile (\c => not (isSpace c || elem c ['<', '>', '=', '&', '|', '"']))
                  (unpack (trim e)))

-- =============================================================================
-- Sibling-ipkg dependency discovery (REQ_COV_FORK_DEPS_SIBLING_001)
-- =============================================================================
-- A package that depends on ANOTHER package of the same project cannot be
-- path-measured unless that sibling is registered as a `type = "local"` entry
-- in a pack.toml. The matching of an ipkg's CONTENT to a package name is pure
-- and exported here; the IO side only lists candidate ipkg files and reads them.

||| The package name declared by an ipkg's `package <name>` line, or Nothing when
||| the ipkg has no such line. Pure: takes ipkg CONTENT, not a path.
export
ipkgPackageName : String -> Maybe String
ipkgPackageName content =
  let ls = map trim (lines content)
      pkgLine = find (\l => isPrefixOf "package " l) ls
  in map (\l => trim (pack (drop 8 (unpack l)))) pkgLine

||| Wanted dep names with those already provided by pack.toml local entries
||| removed. Sibling discovery only runs for these, so a name pack.toml already
||| covers is never discovered a second time (no duplicate install).
export
missingDepNames : List String -> List String -> List String
missingDepNames wanted provided = filter (\w => not (elem w provided)) wanted

||| From (dir, ipkgFile, content) candidates, the (name, dir, ipkgFile) local
||| entries whose declared package name is one of `wanted`. Pure matching of ipkg
||| CONTENT to wanted names, deduped by name (first candidate wins).
export
siblingDepEntries : List String -> List (String, String, String) -> List (String, String, String)
siblingDepEntries wanted candidates = go (mapMaybe entryFor candidates) []
  where
    nameOf : (String, String, String) -> String
    nameOf (n, _, _) = n

    entryFor : (String, String, String) -> Maybe (String, String, String)
    entryFor (dir, ipkgFile, content) =
      case ipkgPackageName content of
        Nothing => Nothing
        Just name => if elem name wanted then Just (name, dir, ipkgFile) else Nothing

    go : List (String, String, String) -> List (String, String, String) -> List (String, String, String)
    go [] acc = reverse acc
    go (e :: es) acc =
      if any (\x => nameOf x == nameOf e) acc
        then go es acc
        else go es (e :: acc)

||| Directory names skipped when walking a project for sibling ipkg files.
siblingSkipDirs : List String
siblingSkipDirs = ["build", ".git", ".luci", "node_modules", "depends"]

||| Is `path` an existing directory? (openDir succeeds only for directories.)
pathIsDirectory : String -> IO Bool
pathIsDirectory path = do
  Right d <- openDir path
    | Left _ => pure False
  closeDir d
  pure True

||| Does `dir` carry a git marker (a `.git` directory or, for a worktree, the
||| `.git` file that points at the real gitdir)?
hasGitMarker : String -> IO Bool
hasGitMarker dir = do
  f <- exists (dir ++ "/.git")
  if f then pure True else pathIsDirectory (dir ++ "/.git")

||| The discovery roots for sibling ipkg search: the git top-level of
||| `projectDir` if found, else `projectDir` and its ancestors up to 3 levels.
siblingDiscoveryRoots : String -> IO (List String)
siblingDiscoveryRoots projectDir = do
  absDir <- toAbsolutePath projectDir
  mroot <- gitRootUp absDir 10
  case mroot of
    Just root => pure [root]
    Nothing => pure (selfAndParents absDir 3)
  where
    gitRootUp : String -> Nat -> IO (Maybe String)
    gitRootUp _ Z = pure Nothing
    gitRootUp dir (S fuel) = do
      has <- hasGitMarker dir
      if has then pure (Just dir)
             else if dir == "" || dir == "/" then pure Nothing
                  else gitRootUp (parentOf dir) fuel

    selfAndParents : String -> Nat -> List String
    selfAndParents dir Z = [dir]
    selfAndParents dir (S k) =
      if dir == "" || dir == "/" then [dir] else dir :: selfAndParents (parentOf dir) k

||| Recursively collect every `(dir, ipkgFile)` under `root`, skipping the
||| `siblingSkipDirs` directories.
collectIpkgCandidates : String -> IO (List (String, String))
collectIpkgCandidates root = go [root] []
  where
    filterDirs : String -> List String -> IO (List String)
    filterDirs _ [] = pure []
    filterDirs dir (e :: es) = do
      rest <- filterDirs dir es
      isD <- pathIsDirectory (dir ++ "/" ++ e)
      pure (if isD then e :: rest else rest)

    go : List String -> List (String, String) -> IO (List (String, String))
    go [] acc = pure acc
    go (dir :: rest) acc = do
      Right entries <- listDir dir
        | Left _ => go rest acc
      let ipkgs = filter (isSuffixOf ".ipkg") entries
      let acc' = map (\f => (dir, f)) ipkgs ++ acc
      subdirs <- filterDirs dir (filter (\e => not (elem e siblingSkipDirs)) entries)
      go (rest ++ map (\e => dir ++ "/" ++ e) subdirs) acc'

||| Discover sibling dependency entries: for each wanted dep NAME with no
||| pack.toml local entry, find an ipkg in the same project whose `package` line
||| declares it. The IO part only lists candidate ipkg files and reads them.
export
discoverSiblingDepEntries : String -> List String -> IO (List (String, String, String))
discoverSiblingDepEntries projectDir wanted =
  if null wanted
    then pure []
    else do
      roots <- siblingDiscoveryRoots projectDir
      candidates <- traverse collectIpkgCandidates roots
      contents <- traverse readCandidate (concat candidates)
      pure (siblingDepEntries wanted contents)
  where
    readCandidate : (String, String) -> IO (String, String, String)
    readCandidate (dir, ipkgFile) = do
      Right content <- readFile (dir ++ "/" ++ ipkgFile)
        | Left _ => pure (dir, ipkgFile, "")
      pure (dir, ipkgFile, content)

||| Run `cmd`, redirecting stdout+stderr to `outFile`, and return the trimmed
||| output ("" on any failure). Used to read `idris2 --libdir`.
captureCommand : String -> String -> IO String
captureCommand cmd outFile = do
  _ <- system (cmd ++ " > " ++ outFile ++ " 2>&1")
  Right content <- readFile outFile
    | Left _ => pure ""
  pure (trim content)

||| Is dep `name` visible to a build that resolves against `libdir` (some
||| `<libdir>/<name>-*` entry exists)?
visibleInLibdir : String -> String -> IO Bool
visibleInLibdir libdir name = do
  Right entries <- listDir libdir
    | Left _ => pure False
  pure (any (\e => isPrefixOf (name ++ "-") e) entries)

||| One per-dep install line: name, where it came from (pack.toml or the sibling
||| ipkg path), the compiler path, the libdir, the result and the install log.
renderDepLine : String -> String -> String -> String -> Bool -> String -> String
renderDepLine name source compiler libdir ok logPath =
  "    [dep-install] " ++ name
  ++ " source=" ++ source
  ++ " compiler=" ++ compiler ++ " libdir=" ++ libdir
  ++ " result=" ++ (if ok then "installed" else "FAILED")
  ++ " log=" ++ logPath

||| Install ONLY the local deps this project needs into the FORKED compiler's
||| package path so a direct `idris2 --build` (the only path that honours
||| --dumppaths-json) can resolve them — fork reads ~/.idris2 / ./depends, not
||| pack.toml / pack's store. Filtered to (project ipkg `depends` ∪ coverage
||| stack) so we don't build unrelated heavyweight monorepo packages (e.g. the
||| canister). A wanted dep with no pack.toml local entry is looked up as a
||| SIBLING ipkg in the same project (REQ_COV_FORK_DEPS_SIBLING_001). Best-effort
||| + multi-round for dep ordering. No-op when IDRIS2_BIN is unset (pack resolves
||| deps itself then).
export
installNeededDepsIntoFork : (projectDir : String) -> (projectDepends : List String) -> (packTomlContent : String) -> IO ()
installNeededDepsIntoFork projectDir projectDepends packTomlContent = do
  Just idris2 <- resolveIdris2Override
    | Nothing => pure ()
  -- Names, not entries: `wagyu-dao-core >= 0.1.0` must match the pack.toml block
  -- `[custom.all.wagyu-dao-core]`, so the version bound is dropped here.
  let wanted = map dependName projectDepends ++ coverageStackDeps
  let packDeps = filter (\(n, _, _) => elem n wanted) (localDepEntries packTomlContent)
  -- Multi-round (no topo-sort): a dep whose own deps aren't installed yet fails
  -- this round but succeeds once they land in a later round (installs idempotent).
  let rounds = 4
  -- Progress goes to STDERR: producer stdout is a parsed evidence stream (the
  -- v2 raw-count contract / soundness fixture output) and must not carry logs.
  --
  -- REPORT THE SHORTFALL, not the haul. `localDepEntries` yields only pack.toml
  -- entries that carry a `path`; one declared with `url = …` is silently outside the
  -- set, forever, on every machine. Measured 2026-08-04: `toml`
  -- (url = github.com/hydrolarus/toml-idr.git) is required by luci.ipkg and was never
  -- installed into the fork, so every STATIC chunked coverage run — the fallback that
  -- builds the project ipkg with the fork — died on
  -- `Required toml any but no matching version is installed`, produced no
  -- dumppaths.json, and EXITED 0. Downstream that surfaced as 22 of 30 per-SpecId
  -- step4 verdicts reading `CONTRACT_FAIL (coverage_percent=unknown)`: 73% of the
  -- measurement gone, blamed on the consumer. The line below used to say
  -- "8 local deps", which reads as coverage of the requirement and is why this
  -- survived: a count of what was FOUND cannot show what is MISSING.
  -- Two corrections to the line below, both measured on carl 2026-08-07 while it
  -- was firing on every single run.
  --
  -- (a) It printed "12 of 9 required deps installable locally". `deps` counts
  --     pack.toml ENTRIES and `wanted` counts NAMES, and neither was deduplicated,
  --     so the found count could exceed the required count. A ratio whose
  --     numerator can exceed its denominator is not reporting a shortfall — which
  --     is the one thing the comment above says this line exists to do.
  --
  -- (b) It named `base` and `contrib` as NOT INSTALLABLE on every run. They ship
  --     WITH the compiler and are not pack.toml local-path entries at all;
  --     measured on this machine, the fork resolves both from its own prefix
  --     (~/.idris2/idris2-0.8.0/{base,contrib}-0.8.0). Reporting them as missing
  --     is a false alarm, and a diagnostic that cries wolf on every run trains
  --     its reader to skip the line that will one day carry the real `toml`.
  let compilerBundled = ["prelude", "base", "contrib", "network", "test", "linear", "papers"]
  let wantedNames = nub (filter (\w => not (elem w compilerBundled)) wanted)
  let packNames   = nub (filter (\n => elem n wantedNames) (map (\(n, _, _) => n) packDeps))
  -- Sibling discovery: a wanted name with no pack.toml local entry is looked for
  -- as an ipkg in the same project (git top-level, else up to 3 parent levels)
  -- whose `package` line declares it. Each found ipkg becomes a (name, absdir,
  -- ipkg) local entry exactly like a pack.toml local entry, so a sibling is no
  -- longer reported as NOT INSTALLABLE.
  -- Remote (url/github) pack.toml entries at their pinned commit: cloned once into a cache and installed like a local one
  -- (REQ_COV_FORK_DEPS_REMOTE_001).
  let missingBeforeRemote = missingDepNames wantedNames packNames
  let remoteWanted = filter (\(n, _, _, _) => elem n missingBeforeRemote) (remoteDepEntries packTomlContent)
  cacheRoot <- remoteDepsRoot
  fetched <- traverse (fetchRemoteDep cacheRoot) remoteWanted
  let remoteDeps = catMaybes fetched
  let remoteNames = nub (map (\(n, _, _) => n) remoteDeps)
  let missing = missingDepNames wantedNames (packNames ++ remoteNames)
  siblings <- discoverSiblingDepEntries projectDir missing
  let siblingNames = nub (map (\(n, _, _) => n) siblings)
  let deps = packDeps ++ remoteDeps ++ siblings
  let foundNames = nub (packNames ++ remoteNames ++ siblingNames)
  let stillMissing = filter (\w => not (elem w foundNames)) wantedNames
  ignore $ fPutStrLn stderr $ "    [dep-install] " ++ show (length foundNames) ++ " of "
                              ++ show (length wantedNames) ++ " required deps installable locally"
  unless (null stillMissing) $
    ignore $ fPutStrLn stderr $
      "    [dep-install] NOT INSTALLABLE (no local path in pack.toml or sibling ipkg): "
      ++ show stillMissing
      ++ " — a fork build that needs one of these will fail to resolve it and produce"
      ++ " no dumppaths.json while exiting 0. Install it by hand into the fork's"
      ++ " package path, or give it a `path` entry."
  libdir <- captureCommand (idris2 ++ " --libdir") "/tmp/idris2-cov-libdir.txt"
  let targets = map (\(n, p, i) => (n, p, i, "pack.toml")) packDeps
                ++ map (\(n, p, i) => (n, p, i, "pack.toml:" ++ p)) remoteDeps
                ++ map (\(n, p, i) => (n, p, i, "sibling:" ++ p ++ "/" ++ i)) siblings
  for_ (replicate (minus rounds 1) ()) $ \_ => traverse_ (installOne idris2) targets
  -- The last round says which deps still did not build/install: a failure here
  -- is what later surfaces as "Failed to resolve the dependencies", so name it,
  -- and print ONE per-dep install line (name, source, compiler, libdir, result,
  -- log path) for every dependency on every run.
  lastRound <- traverse (\t => map (\ok => (t, ok)) (installOne idris2 t)) targets
  let failed = map (\((n, _, _, _), _) => n) (filter (not . snd) lastRound)
  traverse_ (\((n, _, _, source), ok) =>
      ignore $ fPutStrLn stderr $ renderDepLine n source idris2 libdir ok (forkInstallLog n))
    lastRound
  unless (null failed) $
    ignore $ fPutStrLn stderr $
      "    [dep-install] FAILED to build/install into the fork after "
      ++ show rounds ++ " rounds: " ++ show failed
      ++ " (logs: " ++ joinBy ", " (map forkInstallLog failed) ++ ")"
  -- Before the instrumented build, every non-bundled wanted dep must be VISIBLE
  -- to that build (<libdir>/<name>-* exists). Report any miss now, so a later
  -- `Required <name> ... no matching version is installed` is never the first sign.
  traverse_ (\name => do
      vis <- visibleInLibdir libdir name
      unless vis $
        ignore $ fPutStrLn stderr $
          "    [dep-install] NOT VISIBLE to the instrumented build: " ++ name
          ++ " (libdir " ++ libdir ++ "; install log " ++ forkInstallLog name ++ ")"
    ) wantedNames
  where
    forkInstallLog : String -> String
    forkInstallLog n = "/tmp/idris2-cov-fork-install-" ++ n ++ ".log"

    installOne : String -> (String, String, String, String) -> IO Bool
    installOne idris2 (n, path, ipkg, _) = do
      -- Always build THEN install with the FORKED compiler, in the dep's own dir.
      -- Build is incremental (cached TTCs), and only a successful build installs a
      -- real package — so a dep whose own deps are missing this round simply fails
      -- here and is retried next round (idempotent). && chains so a failed build
      -- never installs a hollow package.
      rc <- system $ "cd " ++ path ++ " && " ++ idris2 ++ " --build " ++ ipkg
                 ++ " > " ++ forkInstallLog n ++ " 2>&1 && " ++ idris2 ++ " --install " ++ ipkg
                 ++ " >> " ++ forkInstallLog n ++ " 2>&1"
      pure (rc == 0)

||| Check if a file exists
fileExists : String -> IO Bool
fileExists path = do
  Right _ <- readFile path
    | Left _ => pure False
  pure True

||| Write pack.toml only if it doesn't exist, return True if we created it.
||| (Local-dep install into the forked compiler happens separately via
||| installNeededDepsIntoFork at the path-coverage entry points, where the
||| project's declared depends are known and can filter out unrelated heavyweight
||| monorepo packages.)
writePackTomlIfMissing : String -> String -> IO (Either String Bool)
writePackTomlIfMissing packTomlPath packTomlContent = do
  exists <- fileExists packTomlPath
  if exists
    then pure $ Right False  -- Didn't create, already exists
    else do
      Right () <- writeFile packTomlPath packTomlContent
        | Left err => pure $ Left $ "Failed to write pack.toml: " ++ show err
      pure $ Right True  -- Created it

-- =============================================================================
-- Test Output Parsing
-- =============================================================================

||| Safe tail of string - returns empty string if input is empty
safeTail : String -> String
safeTail s = if s == "" then "" else assert_total (strTail s)

||| Parse test output format: [PASS] TestName or [FAIL] TestName: message
covering
parseTestOutput : String -> List TestResult
parseTestOutput output =
  mapMaybe parseLine (lines output)
  where
    covering
    parseLine : String -> Maybe TestResult
    parseLine line =
      let trimmed = trim line
      in if isPrefixOf "[PASS]" trimmed
           then Just $ MkTestResult (trim $ substr 6 (length trimmed) trimmed) True Nothing
         else if isPrefixOf "[FAIL]" trimmed
           then
             let rest = trim $ substr 6 (length trimmed) trimmed
                 (name, msg) = break (== ':') rest
             in Just $ MkTestResult (trim name) False
                  (if msg == "" then Nothing else Just (trim $ safeTail msg))
         else Nothing

-- =============================================================================
-- File Cleanup
-- =============================================================================

||| Remove a file if it exists (ignore errors)
removeFileIfExists : String -> IO ()
removeFileIfExists path = do
  _ <- removeFile path
  pure ()

||| Remove pack.toml only if we created it
cleanupPackToml : String -> Bool -> IO ()
cleanupPackToml packTomlPath True = removeFileIfExists packTomlPath
cleanupPackToml _ False = pure ()

||| Clean up temporary files
cleanupTempFiles : String -> String -> String -> String -> IO ()
cleanupTempFiles tempIdr tempIpkg ssHtml profileHtml = do
  removeFileIfExists tempIdr
  removeFileIfExists tempIpkg
  removeFileIfExists ssHtml
  removeFileIfExists profileHtml

-- =============================================================================
-- Ipkg Parsing
-- =============================================================================

||| Parse depends from ipkg content, handling multi-line continuation
||| Returns list of package names from "depends = pkg1, pkg2, ..." lines
||| Supports continuation lines starting with ',' or whitespace
export
parseIpkgDepends : String -> List String
parseIpkgDepends content =
  let ls = lines content
      (_, fromDepends) = break (isPrefixOf "depends" . trim) ls
  in case fromDepends of
       [] => []
       (firstLine :: rest) =>
         let continuations = takeWhile isContinuation rest
             allLines = firstLine :: continuations
             joined = fastConcat $ intersperse " " (map trim allLines)
             afterEquals = trim $ snd $ break (== '=') joined
             pkgStr = if isPrefixOf "=" afterEquals
                        then trim (substr 1 (length afterEquals) afterEquals)
                        else afterEquals
         in map trim $ filter (/= "") $ forget $ split (== ',') pkgStr
  where
    -- A line starting with ',' continues the field, bound or not: `, pkg >= 1.0`
    -- has an '=' that belongs to the bound (no ipkg key line starts with ',').
    isContinuation : String -> Bool
    isContinuation s =
      let trimmed = ltrim s
      in not (null trimmed) && isPrefixOf "," trimmed

||| Parse sourcedir from ipkg content (defaults to "src")
parseIpkgSourcedir : String -> String
parseIpkgSourcedir content =
  let ls = lines content
      sourcedirLines = filter (isPrefixOf "sourcedir") (map trim ls)
  in case sourcedirLines of
       [] => "src"
       (line :: _) =>
         let afterEquals = trim $ snd $ break (== '=') line
             stripped = if isPrefixOf "=" afterEquals
                          then trim (substr 1 (length afterEquals) afterEquals)
                          else afterEquals
         in trim $ pack $ filter (/= '"') (unpack stripped)

||| Parse modules from ipkg content, handling multi-line continuation.
parseIpkgModules : String -> List String
parseIpkgModules content =
  let ls = lines content
      moduleLines = collectModuleLines ls False
      -- strip inline `-- ...` comments PER LINE before joining, so a commented
      -- module (e.g. "-- , EtherClaw.Main  -- TEMP DISABLED") contributes nothing
      -- instead of being mangled into a fake module name.
      cleanedLines = map stripInlineComment moduleLines
      joined = fastConcat $ intersperse " " cleanedLines
      afterEq = case break (== '=') (unpack joined) of
                  (_, rest) => pack $ drop 1 rest
      parts = forget $ split (== ',') afterEq
      named = map (trim . pack . filter isModuleChar . unpack . trim) parts
  in filter isValidModule named
  where
    isModuleChar : Char -> Bool
    isModuleChar c = isAlphaNum c || c == '.' || c == '_'

    -- a real module name starts with an uppercase letter; drops empties and junk
    isValidModule : String -> Bool
    isValidModule m = case unpack m of
                        (c :: _) => isUpper c
                        []       => False

    stripInlineComment : String -> String
    stripInlineComment s = pack (go (unpack s))
      where
        go : List Char -> List Char
        go []                = []
        go ['-']             = ['-']
        go ('-' :: '-' :: _) = []        -- start of a `--` comment: drop the rest
        go (c :: cs)         = c :: go cs

    collectModuleLines : List String -> Bool -> List String
    collectModuleLines [] _ = []
    collectModuleLines (l :: ls) False =
      if isInfixOf "modules" l && isInfixOf "=" l
         then l :: collectModuleLines ls True
         else collectModuleLines ls False
    collectModuleLines (l :: ls) True =
      let trimmed = trim l
      in if null trimmed || isPrefixOf "--" trimmed
            then collectModuleLines ls True       -- skip blank / fully-commented lines
            else if isPrefixOf "," trimmed || isPrefixOf " " l || isPrefixOf "\t" l
                    then l :: collectModuleLines ls True
                    else []

||| Find and read first matching ipkg file content
||| Prefers files without -minimal, -test, -temp prefixes
||| Lowercase + strip non-alphanumerics — for matching an ipkg basename to a dir
||| name regardless of case/separators (e.g. "EtherClaw" ~ "etherclaw.ipkg").
normIdent : String -> String
normIdent = pack . map toLower . filter isAlphaNum . unpack

||| The last path segment of a dir (its name).
dirBaseName : String -> String
dirBaseName dir =
  -- Drop empty AND "." segments: toAbsolutePath "." yields ".../EtherClaw/."
  -- whose naive last segment is "." → empty want → chooseMainIpkg name-match
  -- fails → arbitrary ipkg (release-bundle, depends lack toml) → numerator
  -- "Module Language.TOML not found". Filtering "." recovers "EtherClaw".
  case reverse (filter (\s => s /= "" && s /= ".") (forget (split (== '/') dir))) of
    (s :: _) => s
    []       => dir

||| Choose the project's main ipkg from the candidates. CRUCIAL fix: a package dir
||| can hold MANY ipkgs (etherclaw.ipkg + release-bundle.ipkg + various *-test.ipkg);
||| picking an arbitrary first one yields the WRONG dependency list (e.g.
||| release-bundle's deps lack `toml`, so the coverage build then fails "Module
||| Language.TOML not found"). Prefer, in order: (1) the ipkg whose basename matches
||| the dir name, (2) any non-test/minimal/temp ipkg, (3) any ipkg.
chooseMainIpkg : (projectDir : String) -> (ipkgFiles : List String) -> Maybe String
chooseMainIpkg projectDir ipkgFiles =
  let isAux = \f => isInfixOf "-minimal" f || isInfixOf "-test" f || isInfixOf "-tests" f || isPrefixOf "temp-" f
      mains = filter (not . isAux) ipkgFiles
      wantName = normIdent (dirBaseName projectDir)
      byName = filter (\f => normIdent (dropIpkgExt f) == wantName) mains
  in case byName of
       (f :: _) => Just f
       [] => case mains of
               (f :: _) => Just f
               [] => case ipkgFiles of
                       (f :: _) => Just f
                       [] => Nothing
  where
    dropIpkgExt : String -> String
    dropIpkgExt f = if isSuffixOf ".ipkg" f
                      then substr 0 (length f `minus` 5) f
                      else f

findIpkgContent : String -> IO (Maybe String)
findIpkgContent projectDir = do
  Right entries <- listDir projectDir
    | Left _ => pure Nothing
  let ipkgFiles = filter (isSuffixOf ".ipkg") entries
  -- chooseMainIpkg matches an ipkg basename against the DIR NAME. A bare "."
  -- projectDir (the common case when the target is a relative `foo.ipkg`) has
  -- dirBaseName "." → empty want → the name-match fails and we'd pick an
  -- arbitrary non-aux ipkg (e.g. release-bundle.ipkg, whose depends LACK toml →
  -- numerator build "Module Language.TOML not found"). Absolutize first so
  -- dirBaseName sees the real package dir name (EtherClaw → etherclaw.ipkg).
  absDir <- toAbsolutePath projectDir
  case chooseMainIpkg absDir ipkgFiles of
    Nothing => pure Nothing
    Just f => do
      Right content <- readFile (projectDir ++ "/" ++ f)
        | Left _ => pure Nothing
      pure (Just content)

||| Find the project's main ipkg PATH (not content), same selection as
||| findIpkgContent. Used by the chunked path-coverage denominator.
findProjectIpkgPath : String -> IO (Maybe String)
findProjectIpkgPath projectDir = do
  Right entries <- listDir projectDir
    | Left _ => pure Nothing
  let ipkgFiles = filter (isSuffixOf ".ipkg") entries
  -- Same absolutize-before-name-match fix as findIpkgContent (see note there).
  absDir <- toAbsolutePath projectDir
  case chooseMainIpkg absDir ipkgFiles of
    Nothing => pure Nothing
    Just f => pure (Just (projectDir ++ "/" ++ f))

||| Read depends from project's ipkg file
public export
readProjectDepends : String -> IO (List String)
readProjectDepends projectDir = do
  Just content <- findIpkgContent projectDir
    | Nothing => pure []
  pure $ parseIpkgDepends content

||| Read sourcedir from project's ipkg file (defaults to "src")
public export
readProjectSourcedir : String -> IO String
readProjectSourcedir projectDir = do
  Just content <- findIpkgContent projectDir
    | Nothing => pure "src"
  pure $ parseIpkgSourcedir content

jsonString : String -> String
jsonString s =
  "\"" ++ fastConcat (map escapeChar (unpack s)) ++ "\""
  where
    escapeChar : Char -> String
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c = singleton c

maybeNatJson : Maybe Nat -> String
maybeNatJson Nothing = "null"
maybeNatJson (Just n) = show n

maybeStringJson : Maybe String -> String
maybeStringJson Nothing = "null"
maybeStringJson (Just s) = jsonString s

obligationClassName : ObligationClass -> String
obligationClassName ReachableObligation = "ReachableObligation"
obligationClassName LogicallyUnreachable = "LogicallyUnreachable"
obligationClassName UserAdmittedPartialGap = "UserAdmittedPartialGap"
obligationClassName CompilerInsertedArtifact = "CompilerInsertedArtifact"
obligationClassName ExternalEffectBoundary = "ExternalEffectBoundary"
obligationClassName UnknownClassification = "UnknownClassification"
obligationClassName StubbedReach = "StubbedReach"

pathStepToJson : PathStep -> String
pathStepToJson step =
  "{"
    ++ "\"node_id\":" ++ jsonString step.nodeId ++ ","
    ++ "\"branch_index\":" ++ show step.branchIndex ++ ","
    ++ "\"origin\":" ++ jsonString step.origin ++ ","
    ++ "\"case_index\":" ++ maybeNatJson step.caseIndex ++ ","
    ++ "\"branch_label\":" ++ maybeStringJson step.branchLabel ++ ","
    ++ "\"source_span\":" ++ maybeStringJson step.sourceSpan
    ++ "}"

pathToJson : PathObligation -> String
pathToJson path =
  "{"
    ++ "\"path_id\":" ++ jsonString path.pathId ++ ","
    ++ "\"classification\":" ++ jsonString (obligationClassName path.classification) ++ ","
    ++ "\"terminal_kind\":" ++ jsonString path.terminalKind ++ ","
    ++ "\"terminal_clause_id\":" ++ maybeNatJson path.terminalClauseId ++ ","
    ++ "\"steps\":[" ++ fastConcat (intersperse "," (map pathStepToJson path.steps)) ++ "],"
    ++ "\"source_span_union\":" ++ maybeStringJson path.sourceSpanUnion ++ ","
    ++ "\"path_length\":" ++ show path.pathLength
    ++ "}"

pathObligationFunctionToJson : PathObligation -> String
pathObligationFunctionToJson path =
  "{"
    ++ "\"function_name\":" ++ jsonString path.functionName ++ ","
    ++ "\"paths\":[" ++ pathToJson path ++ "]"
    ++ "}"

pathObligationsToDumppathsJson : (producer : String) -> List PathObligation -> String
pathObligationsToDumppathsJson producer paths =
  "{"
    ++ "\"compiler_version\":\"" ++ producer ++ "\","
    ++ "\"export_kind\":\"canonical_intrafunction_paths\","
    ++ "\"path_schema_version\":1,"
    ++ "\"functions\":["
    ++ fastConcat (intersperse "," (map pathObligationFunctionToJson paths))
    ++ "]}"

chunkList : Nat -> List a -> List (List a)
chunkList _ [] = []
chunkList Z xs = [xs]
chunkList size xs =
  let here = take size xs
      rest = drop size xs
  in if null here then [] else here :: chunkList size rest

runStaticDumppathsJsonWhole : String -> IO (Either String String)
runStaticDumppathsJsonWhole ipkgPath = do
  let (projectDir, ipkgName) = splitPath ipkgPath
  uid <- getUniqueId
  idris2Override <- resolveIdris2Override
  absProjectDir <- toAbsolutePath projectDir
  let dumppathsPath = "/tmp/idris2_static_dumppaths_" ++ uid ++ ".json"
  let logPath = "/tmp/idris2_static_dumppaths_" ++ uid ++ ".log"
  let appPrelude = buildPrelude idris2Override
  let cmd = appPrelude
         ++ " && cd " ++ absProjectDir
         ++ " && \"$APP\" --dumppaths-json " ++ dumppathsPath
         ++ " --build " ++ ipkgName
         ++ " > " ++ logPath ++ " 2>&1"
  _ <- system cmd
  contentResult <- readFile dumppathsPath
  logResult <- readFile logPath
  removeFileIfExistsSafe dumppathsPath
  removeFileIfExistsSafe logPath
  case contentResult of
    Right content =>
      if null (trim content)
         then pure $ Left "Static dumppaths JSON was empty"
         else pure $ Right content
    Left err =>
      let logTail = case logResult of
                      Left _ => ""
                      Right logContent => unlines (reverse (take 20 (reverse (lines logContent))))
      in pure $ Left $ "Failed to read static dumppaths JSON: " ++ show err
                    ++ if null logTail then "" else "\nBuild log tail:\n" ++ logTail

||| REQ_COV_STATIC_UNIVERSE_001: the build dir a static chunk compiles into. It does
||| NOT depend on whether the project already has a `build/ttc`.
|||
||| Why. `--dumppaths-json` enumerates a definition's paths differently when the
||| module is LOADED from a .ttc than when it is compiled in the same process:
||| measured 2026-10-26 on three Luci.Boundary modules (Error, Retry, HaltMapping),
||| same compiler and source, 281 paths from a prebuilt build dir against 224
||| compiled in-process (`Luci.Boundary.Error.==` 32 vs 11, `HaltMapping.show` 11 vs 1).
||| A step4 run that reused the project's prebuilt `build` and one that did not
||| therefore measured two different denominators for the SAME tree (pkgs/Luci
||| tree 7a490ebaae8e: 25187 paths with the prebuilt TTC, 24928 without; 487 path
||| ids only in the first, none only in the second among the dumppaths files).
||| The temp build dir is shared by the chunks of one run and chunks run leaf-first,
||| so each module is compiled in-process by the first chunk that needs it and is
||| deduplicated by path id in that chunk's output: the universe no longer depends
||| on what an earlier build left behind.
export
staticChunkBuildDir : (projectHasBuild : Bool) -> (tempBuildDir : String) -> String
staticChunkBuildDir _ tempBuildDir = tempBuildDir

||| REQ_COV_STATIC_UNIVERSE_001: whether chunk sizing may assume a prebuilt TTC
||| cache. Never, for the same reason as `staticChunkBuildDir`.
export
staticChunkPrebuilt : (projectHasBuild : Bool) -> Bool
staticChunkPrebuilt _ = False

runStaticDumppathsJsonChunk : String -> String -> String -> List String -> String -> List String -> Nat -> IO (Either String (List PathObligation))
runStaticDumppathsJsonChunk projectDir sourcedir tempBuildDir projectDepends packTomlContent modules idx = do
  uid <- getUniqueId
  idris2Override <- resolveIdris2Override
  absProjectDir <- toAbsolutePath projectDir
  let tempModName = "TempStaticDumppaths_" ++ uid ++ "_" ++ show idx
  let tempExecName = "temp-static-dumppaths-" ++ uid ++ "-" ++ show idx
  let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
  let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
  let tempIpkgName = tempExecName ++ ".ipkg"
  let dumppathsPath = "/tmp/idris2_static_dumppaths_chunk_" ++ uid ++ "_" ++ show idx ++ ".json"
  let logPath = "/tmp/idris2_static_dumppaths_chunk_" ++ uid ++ "_" ++ show idx ++ ".log"
  let packTomlPath = projectDir ++ "/pack.toml"
  let runnerSource = generateImportWrapper tempModName modules
  Right () <- writeFile tempIdrPath runnerSource
    | Left err => pure $ Left $ "Failed to write static chunk wrapper: " ++ show err
  let allModules = tempModName :: modules
  -- Reuse the PROJECT's existing build/ttc as the build dir so the chunk does NOT
  -- recompile the transitive dependency closure of its modules from scratch (the
  -- closure can be ~the whole package on densely-interconnected projects, which
  -- OOM-kills one chunk's single compiler process — chunking gives no memory
  -- benefit if every chunk rebuilds everything). With the project's build/ as
  -- builddir, Idris hash-checks and reuses the already-compiled module TTCs
  -- (from a prior `pack build`), compiling only the tiny temp wrapper. Falls back
  -- to a fresh tempBuildDir transparently if the project hasn't been built yet.
  -- REQ_COV_STATIC_UNIVERSE_001: the project's prebuilt `build` is NOT reused (see
  -- staticChunkBuildDir): a module loaded from its .ttc enumerates different paths.
  hasPrebuilt <- exists (projectDir ++ "/build/ttc")
  let buildDirForChunk = staticChunkBuildDir hasPrebuilt tempBuildDir
  let ipkgContent = generateTempIpkgWithOpts tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just ("--dumppaths-json " ++ dumppathsPath)) (Just buildDirForChunk)
  Right () <- writeFile tempIpkgPath ipkgContent
    | Left err => do
        removeFileIfExists tempIdrPath
        pure $ Left $ "Failed to write static chunk ipkg: " ++ show err
  Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
    | Left err => do
        removeFileIfExists tempIdrPath
        removeFileIfExists tempIpkgPath
        pure $ Left err
  let appPrelude = buildPrelude idris2Override
  let cmd = appPrelude
         ++ " && cd " ++ absProjectDir
         ++ " && \"$APP\" --build " ++ tempIpkgName
         ++ " > " ++ logPath ++ " 2>&1"
  buildRc <- system cmd
  contentResult <- readFile dumppathsPath
  logResult <- readFile logPath
  removeFileIfExists tempIdrPath
  removeFileIfExists tempIpkgPath
  cleanupPackToml packTomlPath createdPackToml
  removeFileIfExistsSafe dumppathsPath
  removeFileIfExistsSafe logPath
  case contentResult of
    Left err =>
      -- The shell's exit code disambiguates the failure mode: a plain
      -- "produced no JSON" reads identically whether the compiler OOM-killed
      -- (SIGKILL, rc=137 under `sh -c`), timed out, or hit a genuine compile
      -- error — and a run that dies this way still reports a coverage number,
      -- just a quietly smaller one (the missing chunk's hits never landed).
      -- Surfacing the rc turns "File Not Found" back into "the process died".
      let logTail = case logResult of
                      Left _ => ""
                      Right logContent => unlines (reverse (take 12 (reverse (lines logContent))))
      -- ★NAME THE MODULES (REQ_COV_CHUNK_NAMES_ITS_MODULES_001).★
      --
      -- The index alone cannot be acted on. Recovering which module chunk 55 is
      -- took arithmetic over the leaf-first ordering plus a separate script, and
      -- the first answer was WRONG: a 2026-09-01 investigation concluded Main.idr
      -- (79 imports) and the real answer was Luci.Tests.AllTests (159 imports,
      -- 29,994 lines). `modules` is right here in scope; printing it turns
      -- "chunk 55 died" into "compiling <name> died", which is the difference
      -- between a strategy aimed at the right file and one aimed at the wrong one.
      in pure $ Left $ "Static chunk " ++ show idx ++ " (" ++ joinStrings ", " modules
                    ++ ") failed to produce dumppaths JSON (build rc="
                    ++ show buildRc ++ if buildRc == 137 then ", likely OOM-killed" else ""
                    ++ "): " ++ show err
                    ++ if null logTail then "" else "\nBuild log tail:\n" ++ logTail
    Right content =>
      if null (trim content)
         then pure $ Left $ "Static chunk " ++ show idx ++ " (" ++ joinStrings ", " modules
                          ++ ") produced empty dumppaths JSON"
         else case parseDumppathsJsonWithSpecs (boundarySpecsFor CoreLib) content of      -- the family's boundary policy, not the family-agnostic parse
                Left err => pure $ Left $ "Static chunk " ++ show idx ++ " produced unparsable dumppaths JSON: " ++ err
                Right paths => pure $ Right paths

||| Cheap topological proxy for leaf-first chunk ordering: a module's import
||| count. Root modules (Main, Commands.*) import many project modules; leaf
||| modules import few — sorting ascending puts leaves in the early chunks so
||| the shared temp build dir accumulates their TTCs before any root compiles.
||| An unreadable module file sorts LAST (treated as maximally root-like): a
||| parse miss can only make the ordering conservative, never wrong.
sortModulesLeafFirst : (projectDir, sourcedir : String) -> List String -> IO (List String)
sortModulesLeafFirst projectDir sourcedir mods = do
  counted <- traverse withCount mods
  pure $ map snd (sortBy (\a, b => compare (fst a) (fst b)) counted)
  where
    modFile : String -> String
    modFile m = projectDir ++ "/" ++ sourcedir ++ "/"
             ++ pack (map (\c => if c == '.' then '/' else c) (unpack m)) ++ ".idr"
    withCount : String -> IO (Nat, String)
    withCount m = do
      r <- readFile (modFile m)
      pure $ case r of
        Right c => (length (filter (isPrefixOf "import ") (map trim (lines c))), m)
        Left _  => (1000, m)

||| Free system memory in MiB, best-effort (Nothing if it can't be read). macOS:
||| `vm_stat` free+inactive pages × page size. Linux: /proc/meminfo MemAvailable.
||| Used to auto-shrink both the static chunk size (resolveStaticChunkSize) and the
||| runtime hits-walk slice window (resolveSliceLimit) on a low-memory host; a read
||| failure falls back to each caller's fixed default (never blocks a run).
freeMemMiB : IO (Maybe Nat)
freeMemMiB = do
  let out = "/tmp/idris2cov-freemem.txt"
  -- macOS: (free+inactive) pages * 4096 / 1MiB. Linux: MemAvailable kB / 1024.
  -- One portable pipeline; whichever branch the host supports writes the MiB int.
  _ <- system $
    "{ if command -v vm_stat >/dev/null 2>&1; then "
      ++ "vm_stat | awk '/Pages free/{f=$3} /Pages inactive/{i=$3} "
      ++ "END{gsub(/\\./,\"\",f); gsub(/\\./,\"\",i); print int((f+i)*4096/1048576)}'; "
    ++ "elif [ -r /proc/meminfo ]; then "
      ++ "awk '/MemAvailable/{print int($2/1024)}' /proc/meminfo; "
    ++ "else echo ''; fi; } > " ++ out ++ " 2>/dev/null"
  r <- readFile out
  pure $ case r of
    Right s => parsePositive {a = Nat} (trim s)
    Left _  => Nothing

||| Static-chunk size (modules per `chunkList` group in runStaticDumppathsJsonChunks),
||| resolved the same way resolveSliceLimit resolves the RUNTIME hits-walk window —
||| but with a much smaller default, since a static chunk COMPILES its modules
||| (transitive closure + accumulating TTC cache) rather than just RUNNING already-
||| built tests. The fixed size of 8 this replaces was found live (2026-07-30,
||| baseline-worktree cov.log) still OOM-killing: "Static chunk 11 failed to produce
||| dumppaths JSON (build rc=137, likely OOM-killed)" on an 8-module chunk, on a host
||| with no prior `build/ttc` (hasPrebuilt=False in runStaticDumppathsJsonChunk — a
||| fresh worktree, e.g. a CI diff-scoping baseline checkout, never has one). Without
||| a prebuilt TTC cache to reuse, EVERY chunk compiles its modules' full transitive
||| closure from source, so peak memory scales with chunk size much more steeply
||| than in the (implicitly assumed) prebuilt case this constant was tuned for.
|||   1. IDRIS2COV_STATIC_CHUNK_LIMIT (explicit override) wins.
|||   2. else AUTO from free memory, shrunk further when there is no prebuilt TTC
|||      cache to lean on: prebuilt=True keeps the original bands (<1GiB→4, <2GiB→6,
|||      else 8); prebuilt=False halves them (<1GiB→2, <2GiB→3, else 4) since that
|||      path has no on-disk shortcut at all. A freeMemMiB read failure falls back to
|||      the prebuilt-aware default (never worse than doing nothing).
||| Clamped to >=1 so a bogus 0 can't stall the walk.
resolveStaticChunkSize : (hasPrebuilt : Bool) -> IO Nat
resolveStaticChunkSize hasPrebuilt = do
  ov <- getEnv "IDRIS2COV_STATIC_CHUNK_LIMIT"
  case ov >>= (parsePositive {a = Nat}) . trim of
    Just n  => pure (if n < 1 then 1 else n)
    Nothing => do
      mfree <- freeMemMiB
      pure $ case mfree of
        Just mb =>
          if hasPrebuilt
             then if mb < 1024 then 4 else if mb < 2048 then 6 else 8
             else if mb < 1024 then 2 else if mb < 2048 then 3 else 4
        Nothing => if hasPrebuilt then 8 else 4

runStaticDumppathsJsonChunks : String -> String -> IO (Either String String)
runStaticDumppathsJsonChunks ipkgPath wholeErr = do
  let (projectDir, _) = splitPath ipkgPath
  Right ipkgContent <- readFile ipkgPath
    | Left err => pure $ Left $ wholeErr ++ "\nChunked fallback could not read ipkg: " ++ show err
  let projectDepends = parseIpkgDepends ipkgContent
  let sourcedir = parseIpkgSourcedir ipkgContent
  let projectModules = parseIpkgModules ipkgContent
  if null projectModules
     then pure $ Left $ wholeErr ++ "\nChunked fallback found no modules in ipkg."
     -- Chunks run SEQUENTIALLY in fixed groups of 8 (chunkList 8 below), so peak
     -- memory is bounded by one chunk's transitive build, NOT the module total —
     -- a large package is exactly the case chunking is FOR. The ceiling only
     -- bounds wall-clock (chunk count = ceil(n/8)); 400 modules = ~50 chunks.
     -- (Was 80, which wrongly skipped chunking for big packages like EtherClaw
     -- (158 mods) and left only the OOM-prone whole-package attempt.)
     else if length projectModules > 400
             then pure $ Left $
               wholeErr ++ "\nChunked fallback skipped: package has "
               ++ show (length projectModules)
               ++ " modules, which exceeds the local resource-ceiling threshold."
     else do
       uid <- getUniqueId
       let tempBuildDir = ".idris2-static-dumppaths-build-" ++ uid
       projectPackToml <- readProjectPackToml projectDir
       localCov <- findLocalCoverage projectDir
       let packTomlContent = generateTempPackTomlWith localCov projectPackToml
       -- LEAF-FIRST ordering (OOM fix, 2026-07-23): ipkgs conventionally list
       -- ROOT modules (Types/Main) first, so chunk 0 used to compile nearly
       -- the package's ENTIRE dependency closure in one fork process — an
       -- 8-module chunk in name only; the fork got SIGKILLed on an 8GB host
       -- (pkgs/Luci, 150 modules). Sorting modules by ascending import count
       -- (a cheap topological proxy) makes each chunk build on the previous
       -- chunks' on-disk TTCs, so every process restart reclaims the heap and
       -- peak memory really is one chunk's INCREMENTAL build — the bound the
       -- chunking design always claimed.
       sortedModules <- sortModulesLeafFirst projectDir sourcedir projectModules
       -- TAIL SINGLETONS: leaf-first ordering pushes the import-heaviest
       -- modules (Main, the Commands.*, a 19k-line AllTests) into the FINAL
       -- chunk — verified live on pkgs/Luci: chunks 0..17 completed in
       -- seconds each, then the 8-root terminal chunk alone ballooned swap
       -- past 6GB on an 8GB host. Giving each of the heaviest modules its
       -- own process (heap reclaimed between them, all lighter TTCs already
       -- on disk) caps the peak at ONE heavy module's compile.
       let n = length sortedModules
       let tailCount = if n > 16 then 16 else n
       let headMods = take (minus n tailCount) sortedModules
       let tailMods = drop (minus n tailCount) sortedModules
       hasBuildDir <- exists (projectDir ++ "/build/ttc")
       let hasPrebuiltForSizing = staticChunkPrebuilt hasBuildDir
       chunkSize <- resolveStaticChunkSize hasPrebuiltForSizing
       let chunks = chunkList chunkSize headMods ++ map (\m => [m]) tailMods
       putStrLn $ "    Static whole-package fallback failed; trying chunked static path obligations (" ++ show (length projectModules) ++ " modules, leaf-first, " ++ show tailCount ++ " tail singletons, chunk size " ++ show chunkSize ++ (if hasPrebuiltForSizing then " (prebuilt TTC found)" else " (no prebuilt TTC — colder/smaller chunks)") ++ ")..."
       chunkResults <- runChunks projectDir sourcedir tempBuildDir projectDepends packTomlContent chunks 0 []
       _ <- system $ "cd " ++ projectDir ++ " && rm -rf " ++ tempBuildDir
       case chunkResults of
         Left err => pure $ Left $ wholeErr ++ "\nChunked fallback failed: " ++ err
         Right paths =>
           -- Apply the standard path-coverage exclusions to the denominator (the
           -- UnifiedRunner path previously skipped them, so harness/runtime-only
           -- obligations were wrongly counted). idris2FullExclusions drops the
           -- compiler/builtin/test noise; the extra TempStaticDumppaths pattern drops
           -- the per-chunk generated wrapper Mains (`TempStaticDumppaths_test_*.main`),
           -- which are this chunked-build's own scaffolding, not product code.
           let excl     = MkLoadedExclusions
                            (prefixPattern "TempStaticDumppaths" "Chunked-dumppaths build scaffolding (generated per-chunk Main wrapper)"
                              :: idris2FullExclusions) "builtin"
               -- `nub` on PathObligation compares path ids (its Eq instance), so
               -- this is dedupePathsById. Measured 2026-09-30 on luci pkgs/Luci:
               -- 24429 obligations, ~88 s as `nub`.
               deduped  = dedupePathsById paths
               filtered = filterPathObligations excl emptyExclusionConfig deduped
               dropped  = length deduped `minus` length filtered in
           if null filtered
              then pure $ Left $ wholeErr ++ "\nChunked fallback produced zero path obligations."
              else do
                -- Say what the filter did. `paths_excluded` in the evidence report
                -- is a CLASSIFICATION bucket (LogicallyUnreachable,
                -- CompilerInsertedArtifact, …) and has nothing to do with these
                -- name-prefix patterns — two different mechanisms sharing the word
                -- "excluded". With no line here, the only way to ask "did the
                -- exclusion set fire?" was to read the source and guess; a peer
                -- and I each spent an hour on that question, from opposite ends,
                -- and the answer on real packages turns out to be "no".
                --
                -- RANGE OF THAT "no" (carl, 2026-08-08). It was measured on
                -- Idris2Step3Silicon, which is small enough to take the WHOLE
                -- path — and this filter only ever runs on the CHUNKED path, so
                -- the package it was measured on never reaches this line. The
                -- pattern most likely to fire, `TempStaticDumppaths`, matches
                -- wrappers that only EXIST when chunking generates them: 696
                -- distinct ones on pkgs/Luci. So "inert" is established below the
                -- chunking ceiling and untested above it, which is the only place
                -- it can act. The per-pattern breakdown below settles it with a
                -- number instead of an inference, either way.
                --
                -- The zero case is printed too, deliberately: "dropped 0" and
                -- "never ran" must not look the same, and here zero is the
                -- informative outcome — it says the pattern set is inert on this
                -- package, so the denominator is the compiler's enumeration
                -- unmodified.
                putStrLn ("    dumppaths exclusions: dropped " ++ show dropped
                          ++ " of " ++ show (length deduped) ++ " obligations"
                          ++ (if dropped == 0
                                 then " (no pattern matched — exclusion set inert here)"
                                 else ""))
                -- When something DID fire, name which pattern and how many, so
                -- the count is attributable rather than a second opaque number.
                traverse_ putStrLn $ renderExclusionBreakdown
                                   $ exclusionBreakdown excl emptyExclusionConfig deduped
                pure $ Right $ pathObligationsToDumppathsJson "chunked-static-fallback" filtered
  where
    runChunks : String -> String -> String -> List String -> String -> List (List String) -> Nat -> List PathObligation -> IO (Either String (List PathObligation))
    runChunks _ _ _ _ _ [] _ acc = pure $ Right acc
    runChunks projectDir sourcedir tempBuildDir deps packTomlContent (mods :: rest) idx acc = do
      result <- runStaticDumppathsJsonChunk projectDir sourcedir tempBuildDir deps packTomlContent mods idx
      -- Do NOT wipe tempBuildDir between chunks. Found 2026-07-28 (alice,
      -- jiwph principal), root-caused from live artifacts on a stalled run:
      -- when the project has no prebuilt build/ttc (hasPrebuilt=False,
      -- runStaticDumppathsJsonChunk's buildDirForChunk falls back to
      -- tempBuildDir — see that function's own comment on hasPrebuilt),
      -- THIS tempBuildDir is exactly the shared, accumulating TTC cache the
      -- leaf-first chunk ordering and tail-singleton design (see this
      -- function's own doc comment above, and sortModulesLeafFirst's) are
      -- built on: each later chunk is supposed to compile against the
      -- ALREADY-ON-DISK TTCs of every earlier chunk, so a tail singleton
      -- costs one module's compile, not the whole package's. Deleting it
      -- after every chunk (the previous version of this line) discarded
      -- that cache each time, so chunk N always recompiled the full
      -- transitive closure of modules 1..N from scratch — on a 129-module
      -- package this OOM-killed whichever chunk finally exceeded available
      -- RAM (observed: SIGKILL after compiling 107/129 modules for a
      -- SINGLE-MODULE chunk, confirmed via the raw build log's "Killed: 9"
      -- — the caller used to only see "File Not Found" for the missing
      -- dumppaths JSON, since that SIGKILL was not distinguished from any
      -- other producer failure at the read site above; runStaticDumppathsJsonChunk
      -- now threads the shell's exit code into the error message (2026-07-29,
      -- alice's fleet-chat report of a coverage_percent that silently varied
      -- run-to-run traced this exact gap). The disk-bound
      -- cleanup this line intended is still correct AFTER THE WHOLE
      -- CHUNKED RUN completes — see the unconditional cleanup already
      -- present where runChunks is invoked (this function, ~line 938,
      -- run once, not per-chunk) — that is the right scope for "bound
      -- disk usage on large packages" and this per-chunk delete was
      -- simply redundant with it, at the cost of breaking the caching
      -- the whole design exists for.
      case result of
        Left err => pure $ Left err
        Right paths => runChunks projectDir sourcedir tempBuildDir deps packTomlContent rest (idx + 1) (paths ++ acc)

||| REQ_COV_STATIC_PARTS_001: read the compiler's parts file one entry at a time.
readPartsFile : (partsPath : String) -> PartsFold -> IO (Either String PartsFold)
readPartsFile partsPath st0 = do
  Right h <- openFile partsPath Read
    | Left err => pure $ Left $ "no parts file " ++ partsPath ++ ": " ++ show err
  result <- loop h st0
  closeFile h
  pure result
  where
    loop : File -> PartsFold -> IO (Either String PartsFold)
    loop h st = do
      eof <- fEOF h
      if eof
         then pure (Right st)
         else do
           Right line <- fGetLine h
             | Left err => pure $ Left $ "reading " ++ partsPath ++ ": " ++ show err
           case stepPart (boundarySpecsFor CoreLib) st line of
             Left err => pure $ Left err
             Right st' => loop h st'

||| The universe of the folded entries: the exclusions of the chunked path, the
||| counts said, the JSON the consumers read.
partsUniverse : PartsFold -> IO (Either String String)
partsUniverse st =
  let excl     = MkLoadedExclusions idris2FullExclusions "builtin"
      paths    = partsObligations st
      filtered = filterPathObligations excl emptyExclusionConfig paths
      dropped  = length paths `minus` length filtered in
  if null filtered
     then pure $ Left "Static parts: zero path obligations."
     else do
       putStrLn ("    static parts: " ++ show st.entries ++ " function entries, "
                 ++ show (partsKept st) ++ " kept (first entry of a name); "
                 ++ show st.repeated ++ " repeated, of which "
                 ++ show st.repeatedDifferent
                 ++ " are another function under the same name (its paths are not in the universe)")
       putStrLn ("    dumppaths exclusions: dropped " ++ show dropped
                 ++ " of " ++ show (length paths) ++ " obligations"
                 ++ (if dropped == 0
                        then " (no pattern matched — exclusion set inert here)"
                        else ""))
       traverse_ putStrLn $ renderExclusionBreakdown
                          $ exclusionBreakdown excl emptyExclusionConfig paths
       pure $ Right $ pathObligationsToDumppathsJson "static-parts" filtered

||| REQ_COV_PARTS_STORE_001: how a build from the store ended. `StoreUnusable` is a
||| store that could not be kept (a tool, the disk, a log that does not fit the import
||| graph): the caller measures the way it did before there was a store.
data StoreOutcome = StoreUniverse String | StoreBuildFailed String | StoreUnusable String

||| REQ_COV_PARTS_STORE_001: the static universe from the store of this machine (see
||| Coverage.PartsStore). The caller holds the store's lock.
staticUniverseFromStore : (root, ipkgPath, buildDir, hitsPath : String) -> IO StoreOutcome
staticUniverseFromStore root ipkgPath buildDir hitsPath = do
  let (projectDir, _) = splitPath ipkgPath
  Right ipkgContent <- readFile ipkgPath
    | Left err => pure (StoreUnusable ("could not read the ipkg: " ++ show err))
  let listed = parseIpkgModules ipkgContent
  let depends = parseIpkgDepends ipkgContent
  let sourcedir = parseIpkgSourcedir ipkgContent
  absProjectDir <- toAbsolutePath projectDir
  uid <- getUniqueId
  compiler <- resolveIdris2Override
  let pkgName = "temp-static-store-" ++ uid
  let tempIpkg = projectDir ++ "/" ++ pkgName ++ ".ipkg"
  -- the prelude of the build itself: the same compiler with the same package path
  _ <- system ("mkdir -p '" ++ root ++ "'; ( " ++ buildPrelude compiler ++ "; " ++ stampCmd "\"$APP\"" depends
               ++ " ) > '" ++ root ++ "/stamp.now' 2>/dev/null")
  now <- map (either (const "") id) (readFile (root ++ "/stamp.now"))
  stored <- map (either (const Nothing) Just) (readFile (root ++ "/stamp"))
  plan <- settle now (storePlan now stored)
  0 <- system (syncCmd (absProjectDir ++ "/" ++ sourcedir) root)
    | rc => pure (StoreUnusable ("copying the sources failed, rc=" ++ show rc))
  0 <- system (linkCmd (absProjectDir ++ "/" ++ buildDir) root)
    | rc => pure (StoreUnusable ("linking the build dir failed, rc=" ++ show rc))
  Right () <- writeFile tempIpkg
                (staticPartsIpkgWith (partsBuildOpts (SharedWithRuntime buildDir hitsPath)) pkgName buildDir
                                     (buildDir ++ "/src") depends listed)
    | Left err => pure (StoreUnusable ("could not write " ++ tempIpkg ++ ": " ++ show err))
  out <- rounds compiler absProjectDir (pkgName ++ ".ipkg") listed (absProjectDir ++ "/" ++ sourcedir) now plan 1
  removeFileIfExists tempIpkg
  pure out
  where
    say : String -> IO ()
    say t = putStrLn ("    [parts-store] " ++ t)

    startOver : (now : String) -> IO ()
    startOver now = do
      _ <- system (emptyCmd root)
      ignore (writeFile (root ++ "/stamp") now)

    -- Decide full or incremental, and take in what a killed measurement left.
    settle : (now : String) -> StorePlan -> IO StorePlan
    settle now (FullBuild why) = do
      say ("every module is compiled: " ++ why)
      startOver now
      pure (FullBuild why)
    settle now Incremental = do
      leftover <- exists (root ++ "/log")
      if not leftover
         then pure Incremental
         else do
           graph <- readImportGraph root
           r <- either (pure . Left) (absorbLog root False) graph
           case r of
             Right a => do
               say ("an earlier compile was cut off; " ++ show (length a.built) ++ " of its modules are kept")
               pure Incremental
             Left err => settle now (FullBuild ("an earlier compile was cut off and its log is not usable: " ++ err))

    readAll : List String -> PartsFold -> IO (Either String PartsFold)
    readAll [] st = pure (Right st)
    readAll (m :: ms) st = do
      r <- readPartsFile (root ++ "/parts/" ++ m ++ ".parts") st
      either (pure . Left) (readAll ms) r

    ||| The store did not fit: once from nothing, and a compile from nothing that does
    ||| not fit either is not a store.
    again : Maybe String -> (absProjectDir, ipkgName : String) -> (listed : List String) -> (src, now : String)
         -> StorePlan -> (why : String) -> IO StoreOutcome

    ||| One compile and its bookkeeping. Round after round until no importer had to be
    ||| compiled again; at most one start from nothing.
    rounds : Maybe String -> (absProjectDir, ipkgName : String) -> (listed : List String) -> (src, now : String)
          -> StorePlan -> Nat -> IO StoreOutcome
    rounds compiler absDir ipkgName listed src now plan n = do
      0 <- system (storePrepareCmd root)
        | rc => pure (StoreUnusable ("the log could not be prepared, rc=" ++ show rc))
      rc <- system (storeBuildCmd (buildPrelude compiler) absDir ipkgName root)
      tailOut <- logTail
      errorRc <- system ("grep -aq '^Error: ' '" ++ root ++ "/log'")
      failedBefore <- exists (root ++ "/failed")
      Right graph <- readImportGraph root
        | Left err => pure (StoreUnusable err)
      r <- absorbLog root (rc == 0) graph
      let order = buildOrder listed graph
      case r of
        Left err => again compiler absDir ipkgName listed src now plan err
        Right a =>
          if rc /= 0
             then case plan of
                    Incremental =>
                      if keepAfterFailure rc (errorRc == 0) failedBefore (isRight (orderAgrees order a.built))
                         then do
                           when (rc /= 137) $ ignore (system ("touch '" ++ root ++ "/failed'"))
                           pure (StoreBuildFailed
                             ((if rc == 137 then "the build was killed (rc=137, likely out of memory)"
                                            else "the build ended with rc=" ++ show rc)
                              ++ "; the " ++ show (length a.built) ++ " modules it compiled are kept" ++ tailOut))
                         else again compiler absDir ipkgName listed src now plan ("the build ended with rc=" ++ show rc)
                    FullBuild _ => pure (StoreBuildFailed ("the build ended with rc=" ++ show rc ++ " after "
                                      ++ show (length a.built) ++ " of " ++ show (length order) ++ " modules" ++ tailOut))
          else case orderAgrees order a.built of
            Left err => again compiler absDir ipkgName listed src now plan err
            Right () => do
              removeFileIfExists (root ++ "/failed")
              say ("round " ++ show n ++ ": compiled " ++ show (length a.built) ++ " of " ++ show (length order)
                   ++ " modules, " ++ show a.entries ++ " function entries"
                   ++ (if null a.touched then ""
                       else "; " ++ show (length a.boundary) ++ " functions changed their effect boundary (first: "
                            ++ fromMaybe "a foreign declaration" (head' a.boundary) ++ "), "
                            ++ show (length a.touched) ++ " importers are compiled again"))
              case (a.touched, n < 4) of
                (_ :: _, True) => rounds compiler absDir ipkgName listed src now plan (S n)
                (_ :: _, False) => again compiler absDir ipkgName listed src now plan "the effect boundaries did not settle in 4 rounds"
                ([], _) => do
                  folded <- readAll order emptyPartsFold
                  case folded of
                    Left err => again compiler absDir ipkgName listed src now plan err
                    Right st => do
                      u <- partsUniverse st
                      case u of
                        Left err => pure (StoreBuildFailed err)
                        Right json => do
                          _ <- system ("touch '" ++ root ++ "/complete'")
                          pure (StoreUniverse json)
      where
        logTail : IO String
        logTail = do
          let out = root ++ "/tail"
          _ <- system ("grep -v '^{ \"function_name\"' '" ++ root ++ "/log' | tail -12 | cut -c1-2000 > '" ++ out ++ "'")
          t <- map (either (const "") id) (readFile out)
          pure (if trim t == "" then "" else "\nBuild log tail:\n" ++ t)

    again _ _ _ _ _ _ (FullBuild _) why = pure (StoreUnusable why)
    again compiler absDir ipkgName listed src now Incremental why = do
      say ("every module is compiled: " ++ why)
      startOver now
      0 <- system (syncCmd src root)
        | rc => pure (StoreUnusable ("copying the sources failed, rc=" ++ show rc))
      rounds compiler absDir ipkgName listed src now (FullBuild why) 1

||| REQ_COV_STATIC_PARTS_001: the static path universe of a large package from ONE
||| build of the package, without the compiler's executable stage (see
||| Coverage.StaticParts for the measurement behind it). The package is built as a
||| library in a build dir of this run; the compiler leaves one function entry per
||| line in `<json>.parts`; the entries are deduplicated by function name (first
||| wins, the compiler's own rule) and go through the same exclusions as the chunked
||| path. Nothing here falls back to another method: a different method lists a
||| different universe, and a figure must not change its meaning because a build
||| failed.
runStaticDumppathsJsonParts : String -> IO (Either String String)
runStaticDumppathsJsonParts ipkgPath = do
  let (projectDir, _) = splitPath ipkgPath
  Right ipkgContent <- readFile ipkgPath
    | Left err => pure $ Left $ "Static parts: could not read ipkg: " ++ show err
  let projectModules = parseIpkgModules ipkgContent
  if null projectModules
     then pure $ Left "Static parts: no modules in ipkg."
     else do
       uid <- getUniqueId
       idris2Override <- resolveIdris2Override
       absProjectDir <- toAbsolutePath projectDir
       oneCompileE <- getEnv "IDRIS2COV_ONE_COMPILE"
       runtimeDirE <- getEnv "IDRIS2COV_RUNTIME_BUILD_DIR"
       let plan = partsBuildPlan oneCompileE runtimeDirE
                    (".idris2-static-dumppaths-build-" ++ uid)
                    ("/tmp/idris2_static_dumppaths_" ++ uid ++ ".hits")
       let tempBuildDir = partsBuildDir plan
       let tempPkgName = "temp-static-dumppaths-" ++ uid
       let tempIpkgName = tempPkgName ++ ".ipkg"
       let tempIpkgPath = projectDir ++ "/" ++ tempIpkgName
       let dumppathsPath = "/tmp/idris2_static_dumppaths_" ++ uid ++ ".json"
       let partsPath = dumppathsPath ++ ".parts"
       let logPath = "/tmp/idris2_static_dumppaths_" ++ uid ++ ".log"
       let cleanup : IO ()
           cleanup = do
             removeFileIfExists tempIpkgPath
             removeFileIfExistsSafe partsPath
             removeFileIfExistsSafe dumppathsPath
             removeFileIfExistsSafe logPath
             removeFileIfExistsSafe ("/tmp/idris2_static_dumppaths_" ++ uid ++ ".hits")
             when (partsBuildDirRemovedAfter plan) $ do
               _ <- system $ "cd " ++ absProjectDir ++ " && rm -rf " ++ tempBuildDir
               pure ()
       -- REQ_COV_ONE_COMPILE_001: a failed shared build must not leave half a dir
       -- of TTCs for the runtime chunk to trust.
       let dropShared : IO ()
           dropShared = when (not (partsBuildDirRemovedAfter plan)) $ do
             _ <- system $ "cd " ++ absProjectDir ++ " && rm -rf " ++ tempBuildDir
             pure ()
       Right () <- writeFile tempIpkgPath
                     (staticPartsIpkgWith (partsBuildOpts plan) tempPkgName tempBuildDir
                                      (parseIpkgSourcedir ipkgContent)
                                      (parseIpkgDepends ipkgContent) projectModules)
         | Left err => pure $ Left $ "Static parts: could not write " ++ tempIpkgPath ++ ": " ++ show err
       putStrLn $ "    Static path obligations from one library build (" ++ show (length projectModules)
               ++ " modules, "
               ++ (case plan of
                     OwnDir _ => "own build dir"
                     SharedWithRuntime d _ => "ONE compile shared with the runtime build dir " ++ d
                                              ++ " (emptied first, hit-recording on)")
               ++ ", no executable stage)..."
       let cmd = buildPrelude idris2Override
              ++ " && cd " ++ absProjectDir
              ++ " && rm -rf " ++ tempBuildDir
              ++ " && \"$APP\" --dumppaths-json " ++ dumppathsPath
              ++ " --build " ++ tempIpkgName
              ++ " > " ++ logPath ++ " 2>&1"
       rc <- system cmd
       logResult <- readFile logPath
       let buildLog = either (const "") id logResult
       let logTail = unlines (reverse (take 12 (reverse (lines buildLog))))
       case partsBuildComplete rc (length projectModules) (modulesBuilt buildLog) of
         Left err => do
           cleanup
           dropShared
           pure $ Left $ "Static parts: " ++ err
                      ++ (if null (trim logTail) then "" else "\nBuild log tail:\n" ++ logTail)
         Right () => do
           folded <- readPartsFile partsPath emptyPartsFold
           cleanup
           either (pure . Left . ("Static parts: " ++)) partsUniverse folded

||| How a package above the whole-package ceiling gets its static universe:
||| `parts` (default, REQ_COV_STATIC_PARTS_001) or `chunks` (the method before it).
||| The two list different universes for the same tree (pkgs/Luci 58646b28: the
||| chunked one has 674 path ids more), so the choice is never made silently.
export
staticLargeUsesChunks : (envValue : Maybe String) -> Bool
staticLargeUsesChunks (Just v) = toLower (trim v) == "chunks"
staticLargeUsesChunks Nothing = False

||| Build an ipkg with forked Idris2 `--dumppaths-json` and return the static
||| path-obligation JSON. This is a conservative fallback for projects whose
||| runtime-instrumented test runner is too large to link or execute locally:
||| the denominator remains real, while runtime hits are intentionally empty.
||| Module-count above which we skip the whole-package dumppaths attempt and go
||| straight to chunked obligations. The whole-package `--dumppaths-json` builds
||| every module into ONE process and is the memory hog that the OS OOM-kills on
||| large packages (e.g. EtherClaw at ~140 modules); attempting it first just
||| wastes minutes and risks the kill before the (light, sequential) chunked path
||| ever runs. Below this, the whole attempt is cheap and yields a single clean JSON.
||| 40 -> 100 (Frank, 2026-11-09): chunked obligations leave every path whose class
||| needs the whole package UnknownClassification (pkgs/LuciBFF at 70 modules: 1791
||| Unknown, step4 inadmissible), while its whole-package dumppaths took 2.3 GB peak
||| and 8.5 min on a 4-core 11 GB box with 0 Unknown. A failed whole attempt still
||| falls back to chunks. IDRIS2COV_STATIC_WHOLE_MAX_MODULES overrides it.
staticWholeModuleCeiling : Nat
staticWholeModuleCeiling = 100

||| The instrumented whole-suite run (compile + test in one go) keeps the old 40: it
||| is heavier than the static dumppaths build, and its chunked path still takes the
||| denominator from runStaticDumppathsJson (whole up to staticWholeModuleCeiling).
runtimeWholeModuleCeiling : Nat
runtimeWholeModuleCeiling = 40

staticWholeModuleCeilingIO : IO Nat
staticWholeModuleCeilingIO = do
  raw <- getEnv "IDRIS2COV_STATIC_WHOLE_MAX_MODULES"
  pure $ case raw >>= (parsePositive {a = Nat}) . trim of
           Just n => n
           Nothing => staticWholeModuleCeiling

||| REQ_COV_PARTS_STORE_001: a store this process holds: its directory, the worktree's
||| build dir (a name inside the project) and the hits path of the library build.
record PartsStoreUse where
  constructor MkPartsStoreUse
  storeRoot : String
  buildDir  : String
  hitsPath  : String

||| Take the store of this package on this machine, when one is configured
||| (IDRIS2COV_PARTS_STORE, together with IDRIS2COV_ONE_COMPILE and a safe
||| IDRIS2COV_RUNTIME_BUILD_DIR) and no other measurement has it. The links an earlier
||| measurement left in the build dir go first: without the lock nothing may write
||| through them.
openPartsStore : (ipkgPath : String) -> IO (Maybe PartsStoreUse)
openPartsStore ipkgPath = do
  let (projectDir, ipkgFile) = splitPath ipkgPath
  uid <- getUniqueId
  oneCompileE <- getEnv "IDRIS2COV_ONE_COMPILE"
  runtimeDirE <- getEnv "IDRIS2COV_RUNTIME_BUILD_DIR"
  storeE <- getEnv "IDRIS2COV_PARTS_STORE"
  absProjectDir <- toAbsolutePath projectDir
  case map trim runtimeDirE of
    Just d => when (persistentRuntimeDirOk d) $ do
      _ <- system (unlinkCmd (absProjectDir ++ "/" ++ d))
      pure ()
    Nothing => pure ()
  let key = if isSuffixOf ".ipkg" ipkgFile then substr 0 (minus (length ipkgFile) 5) ipkgFile else ipkgFile
  let hits = "/tmp/idris2_static_dumppaths_" ++ uid ++ ".hits"
  case (partsBuildPlan oneCompileE runtimeDirE "" hits, storeRootFor storeE key) of
    (SharedWithRuntime d _, Just root) => do
      let why = "/tmp/idris2cov-store-" ++ uid ++ ".txt"
      rc <- system ("( " ++ lockCmd root ++ " ) > " ++ why ++ " 2>/dev/null")
      reason <- map (either (const "") trim) (readFile why)
      removeFileIfExists why
      if rc == 0
         then do
           -- the mark of an earlier measurement says nothing about this one
           removeFileIfExists (root ++ "/complete")
           pure (Just (MkPartsStoreUse root d hits))
         else do
           putStrLn ("    [parts-store] not used (" ++ (if reason == "" then "rc=" ++ show rc else reason) ++ "): " ++ root)
           pure Nothing
    _ => pure Nothing

closePartsStore : Maybe PartsStoreUse -> IO ()
closePartsStore Nothing = pure ()
closePartsStore (Just u) = do
  removeFileIfExistsSafe u.hitsPath
  ignore (system (unlockCmd u.storeRoot))

||| `runStaticDumppathsJson` with the store the caller holds, if any.
runStaticDumppathsJsonWith : Maybe PartsStoreUse -> String -> IO (Either String String)
runStaticDumppathsJsonWith store ipkgPath = do
  -- Install the project's custom LOCAL deps into the forked compiler's package
  -- path FIRST. runStaticDumppathsJsonWhole builds the project's REAL ipkg with a
  -- direct `idris2 --build` (the only path that honours --dumppaths-json), which
  -- resolves deps from ~/.idris2 / ./depends only — not pack.toml / pack store.
  -- Without this, web/native apps and monorepo sub-packages that inherit custom
  -- deps from an ancestor pack.toml (e.g. idris2-delivery-kind) fail dep
  -- resolution. No-op when IDRIS2_BIN is unset.
  let (staticProjectDir, _) = splitPath ipkgPath
  staticPackToml <- readProjectPackToml staticProjectDir
  staticDepends  <- readProjectDepends staticProjectDir
  installNeededDepsIntoFork staticProjectDir staticDepends staticPackToml
  -- Peek the module count: large packages skip the OOM-prone whole-package build
  -- and chunk directly (chunks run sequentially in groups of 8 — bounded memory).
  modCount <- do
    Right c <- readFile ipkgPath
      | Left _ => pure 0
    pure (length (parseIpkgModules c))
  ceiling <- staticWholeModuleCeilingIO
  if modCount > ceiling
    then do
      largeMode <- getEnv "IDRIS2COV_STATIC_LARGE_MODE"
      if staticLargeUsesChunks largeMode
         then do
           putStrLn $ "    Large package (" ++ show modCount
                   ++ " modules > " ++ show ceiling
                   ++ "); IDRIS2COV_STATIC_LARGE_MODE=chunks: chunking directly..."
           runStaticDumppathsJsonChunks ipkgPath
             ("Whole-package dumppaths skipped for large package (" ++ show modCount ++ " modules).")
         else do
           putStrLn $ "    Large package (" ++ show modCount
                   ++ " modules > " ++ show ceiling ++ ")."
           case store of
             Nothing => runStaticDumppathsJsonParts ipkgPath
             Just u => do
               out <- staticUniverseFromStore u.storeRoot ipkgPath u.buildDir u.hitsPath
               absDir <- toAbsolutePath staticProjectDir
               let unlink : IO () = do
                     _ <- system (unlinkCmd (absDir ++ "/" ++ u.buildDir))
                     pure ()
               case out of
                 StoreUniverse json => pure (Right json)
                 StoreBuildFailed err => do unlink; pure (Left ("Static parts: " ++ err))
                 StoreUnusable why => do
                   putStrLn ("    [parts-store] not used (" ++ why ++ "): " ++ u.storeRoot)
                   unlink
                   runStaticDumppathsJsonParts ipkgPath
    else do
      whole <- runStaticDumppathsJsonWhole ipkgPath
      case whole of
        Right content => pure $ Right content
        Left err => runStaticDumppathsJsonChunks ipkgPath err

export
runStaticDumppathsJson : String -> IO (Either String String)
runStaticDumppathsJson = runStaticDumppathsJsonWith Nothing

||| Split "path/to/project.ipkg" into ("path/to", "project.ipkg")
splitIpkgPathLocal : String -> (String, String)
splitIpkgPathLocal path =
  let parts = forget $ split (== '/') path
  in case parts of
       [] => (".", path)
       [x] => (".", x)
       _ => case initLast parts of
              Nothing => (".", path)
              Just (dirParts, lastPart) =>
                (fastConcat $ intersperse "/" dirParts, lastPart)
  where
    initLast : List a -> Maybe (List a, a)
    initLast [] = Nothing
    initLast [x] = Just ([], x)
    initLast (x :: xs) = case initLast xs of
      Nothing => Just ([], x)
      Just (ys, z) => Just (x :: ys, z)

||| Collect dumpcases for a project by generating a temporary executable wrapper.
||| This avoids the "already built package emits no dumpcases" problem.
public export
runProjectDumpcasesWithTempIpkg : (ipkgPath : String) -> IO (Either String String)
runProjectDumpcasesWithTempIpkg ipkgPath = do
  let (projectDir, _) = splitIpkgPathLocal ipkgPath
  Right ipkgContent <- readFile ipkgPath
    | Left err => pure $ Left $ "Failed to read ipkg: " ++ show err

  let projectDepends = parseIpkgDepends ipkgContent
  let sourcedir = parseIpkgSourcedir ipkgContent
  let projectModules = parseIpkgModules ipkgContent

  case projectModules of
    [] => pure $ Left "No modules found in ipkg"
    _ => do
      uid <- getUniqueId
      let tempModName = "TempDumpcases_" ++ uid
      let tempExecName = "temp-dumpcases-" ++ uid
      let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
      let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
      let tempIpkgName = tempExecName ++ ".ipkg"
      let packTomlPath = projectDir ++ "/pack.toml"
      projectPackToml <- readProjectPackToml projectDir
      localCov <- findLocalCoverage projectDir
      let packTomlContent = generateTempPackTomlWith localCov projectPackToml
      let dumpcasesPath = "/tmp/idris2_dumpcases_project_" ++ uid ++ ".txt"

      let runnerSource = generateImportWrapper tempModName projectModules
      Right () <- writeFile tempIdrPath runnerSource
        | Left err => pure $ Left $ "Failed to write temp wrapper: " ++ show err

      let allModules = tempModName :: projectModules
      let ipkgContent = generateTempIpkg tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just dumpcasesPath)
      Right () <- writeFile tempIpkgPath ipkgContent
        | Left err => do
            removeFileIfExists tempIdrPath
            pure $ Left $ "Failed to write temp ipkg: " ++ show err

      Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
        | Left err => do
            removeFileIfExists tempIdrPath
            removeFileIfExists tempIpkgPath
            pure $ Left err

      buildResult <- buildIpkgWithClean False projectDir tempIpkgName
      case buildResult of
        Left err => do
          removeFileIfExists tempIdrPath
          removeFileIfExists tempIpkgPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath
          pure $ Left $ "Build with --dumpcases failed: " ++ err
        Right () => do
          Right dumpContent <- readFile dumpcasesPath
            | Left err => do
                removeFileIfExists tempIdrPath
                removeFileIfExists tempIpkgPath
                cleanupPackToml packTomlPath createdPackToml
                removeFileIfExists dumpcasesPath
                pure $ Left $ "Failed to read dumpcases output: " ++ show err

          removeFileIfExists tempIdrPath
          removeFileIfExists tempIpkgPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath

          if null (trim dumpContent)
             then pure $ Left "No dumpcases output generated"
             else pure $ Right dumpContent

-- =============================================================================
-- Main Entry Point
-- =============================================================================

||| Extended report with semantic coverage from --dumpcases on test binary
public export
record TestCoverageReportExt where
  constructor MkTestCoverageReportExt
  baseReport     : TestCoverageReport
  testCoverage   : TestCoverage           -- From test binary's --dumpcases
  functionHits   : List FunctionRuntimeHit -- Per-function runtime coverage (NEW)

public export
Show TestCoverageReportExt where
  show r = show r.baseReport ++ " | Test: " ++ show r.testCoverage.executedCanonical
        ++ "/" ++ show r.testCoverage.totalCanonical
        ++ " | " ++ show (length r.functionHits) ++ " functions"

||| REQ_COV_UNI_001: Run tests with profiling and return combined report
||| REQ_COV_UNI_002: Clean up all temporary files
||| REQ_COV_UNI_003: Exclude test modules from coverage calculation
|||
||| @projectDir - Path to project root (containing .ipkg)
||| @testModules - List of test module names (e.g., ["Module.Tests.AllTests"])
||| @timeout - Max seconds for build+run (default 120)
export
runTestsWithCoverage : (projectDir : String)
                     -> (testModules : List String)
                     -> (timeout : Nat)
                     -> IO (Either String TestCoverageReport)
runTestsWithCoverage projectDir testModules timeout = do
  -- Validate inputs
  case testModules of
    [] => pure $ Left "No test modules specified"
    _ => do
      -- Read project dependencies and sourcedir
      projectDepends <- readProjectDepends projectDir
      sourcedir <- readProjectSourcedir projectDir

      -- Generate unique names
      uid <- getUniqueId
      let tempModName = "TempTestRunner_" ++ uid
      let tempExecName = "temp-test-" ++ uid
      let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
      let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
      -- Chez Scheme profiler generates .ss.html in the current working directory (where executable runs)
      let ssHtmlPath = projectDir ++ "/" ++ tempExecName ++ ".ss.html"
      let profileHtmlPath = projectDir ++ "/profile.html"
      let execPath = projectDir ++ "/build/exec/" ++ tempExecName

      -- Generate temp runner source
      let runnerSource = generateTempRunner tempModName testModules
      Right () <- writeFile tempIdrPath runnerSource
        | Left err => pure $ Left $ "Failed to write temp runner: " ++ show err

      -- Generate temp .ipkg (test modules only - Coverage.* comes from idris2-coverage package)
      let allModules = tempModName :: testModules
      let ipkgContent = generateTempIpkg tempExecName tempModName allModules tempExecName projectDepends sourcedir Nothing
      let packTomlPath = projectDir ++ "/pack.toml"
      projectPackToml <- readProjectPackToml projectDir
      let packTomlContent = generateTempPackToml projectPackToml

      Right () <- writeFile tempIpkgPath ipkgContent
        | Left err => do
            removeFileIfExists tempIdrPath
            pure $ Left $ "Failed to write temp ipkg: " ++ show err

      -- Write pack.toml for idris2-coverage resolution (only if not present)
      Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
        | Left err => do
            removeFileIfExists tempIdrPath
            removeFileIfExists tempIpkgPath
            pure $ Left err

      -- Prefer the installed Idris2 app, but keep pack as fallback for projects
      -- that still rely on pack-managed dependency resolution.
      buildResult <- buildIpkg projectDir (tempExecName ++ ".ipkg")
      case buildResult of
        Left err => do
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml
          pure $ Left $ "Build failed: " ++ err
        Right () => do
          -- Run executable and capture output
          -- Use relative path from projectDir (./build/exec/...) since we cd there
          let relExecPath = "./build/exec/" ++ tempExecName
          let runCmd = "cd " ++ projectDir ++ " && " ++ relExecPath ++ " 2>&1"
          runResult <- system runCmd
          -- Note: test failures shouldn't fail the whole run

          -- Read test output (need to capture it properly)
          -- For now, we'll read from a temp output file
          -- Use relative path for shell command (after cd) but absolute for Idris readFile
          let relOutputFile = "./temp_test_output_" ++ uid ++ ".txt"
          let absOutputFile = projectDir ++ "/temp_test_output_" ++ uid ++ ".txt"
          _ <- system $ "cd " ++ projectDir ++ " && " ++ relExecPath ++ " > " ++ relOutputFile ++ " 2>&1"

          Right testOutput <- readFile absOutputFile
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                pure $ Left "Failed to read test output"

          removeFileIfExists absOutputFile

          -- Parse test results
          let testResults = parseTestOutput testOutput
          let passedCount = length $ filter (.passed) testResults
          let failedCount = length $ filter (not . (.passed)) testResults

          -- Read and parse coverage data
          Right ssHtml <- readFile ssHtmlPath
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                -- Return results without coverage if .ss.html not found
                t <- clockTime UTC
                let timestamp = show (seconds t)
                let emptyBranch = MkBranchCoverageSummary 0 0 0 0.0 []
                pure $ Right $ MkTestCoverageReport testResults
                  (length testResults) passedCount failedCount emptyBranch timestamp

          -- Read Scheme source for function definitions
          let ssPath = projectDir ++ "/build/exec/" ++ tempExecName ++ "_app/" ++ tempExecName ++ ".ss"
          Right ssContent <- readFile ssPath
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                pure $ Left "Failed to read .ss file"

          -- Parse coverage
          -- Note: Test module exclusion disabled due to Chez Scheme linking issues
          -- REQ_COV_UNI_003 temporarily not enforced
          let funcDefs = parseSchemeDefs ssContent
          let branchPoints = parseBranchCoverage ssHtml
          let branchSummary = summarizeBranchCoverageWithFunctions funcDefs branchPoints

          -- Get timestamp
          t <- clockTime UTC
          let timestamp = show (seconds t)

          -- REQ_COV_UNI_002: Clean up
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml

          pure $ Right $ MkTestCoverageReport
            testResults
            (length testResults)
            passedCount
            failedCount
            branchSummary
            timestamp

-- =============================================================================
-- Extended Entry Point with --dumpcases on Test Binary
-- =============================================================================

||| Run tests with semantic coverage from test binary's --dumpcases
||| This is the key function for accurate coverage: analyze the SAME binary that runs
|||
||| @projectDir - Path to project root (containing .ipkg)
||| @testModules - List of test module names
||| @timeout - Max seconds for build+run
export
runTestsWithTestCoverage : (projectDir : String)
                          -> (testModules : List String)
                          -> (timeout : Nat)
                          -> IO (Either String TestCoverage)
runTestsWithTestCoverage projectDir testModules timeout = do
  case testModules of
    [] => pure $ Left "No test modules specified"
    _ => do
      -- Read project dependencies and sourcedir
      projectDepends <- readProjectDepends projectDir
      sourcedir <- readProjectSourcedir projectDir

      -- Generate unique names
      uid <- getUniqueId
      let tempModName = "TempTestRunner_" ++ uid
      let tempExecName = "temp-test-" ++ uid
      let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
      let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
      let tempIpkgName = tempExecName ++ ".ipkg"
      let packTomlPath = projectDir ++ "/pack.toml"
      projectPackToml <- readProjectPackToml projectDir
      let packTomlContent = generateTempPackToml projectPackToml
      let ssHtmlPath = projectDir ++ "/" ++ tempExecName ++ ".ss.html"
      let profileHtmlPath = projectDir ++ "/profile.html"
      let dumpcasesPath = "/tmp/idris2_dumpcases_test_" ++ uid ++ ".txt"

      -- Generate temp runner source
      let runnerSource = generateTempRunner tempModName testModules
      Right () <- writeFile tempIdrPath runnerSource
        | Left err => pure $ Left $ "Failed to write temp runner: " ++ show err

      -- Generate temp .ipkg
      let allModules = tempModName :: testModules
      let ipkgContent = generateTempIpkg tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just dumpcasesPath)
      Right () <- writeFile tempIpkgPath ipkgContent
        | Left err => do
            removeFileIfExists tempIdrPath
            pure $ Left $ "Failed to write temp ipkg: " ++ show err

      -- Write pack.toml for idris2-coverage resolution (only if not present)
      Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
        | Left err => do
            removeFileIfExists tempIdrPath
            removeFileIfExists tempIpkgPath
            pure $ Left err

      -- Build with --dumpcases on test binary
      -- Use pack build to ensure proper package resolution (avoids ambiguous identifier issues)
      -- The --dumpcases flag is passed via opts in the ipkg file
      putStrLn $ "Dumping case trees to " ++ dumpcasesPath
      buildResult <- buildIpkg projectDir tempIpkgName
      case buildResult of
        Left err => do
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath
          pure $ Left $ "Build with --dumpcases failed: " ++ err
        Right () => do
          -- Parse --dumpcases output from test binary
          Right dumpContent <- readFile dumpcasesPath
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                cleanupPackToml packTomlPath createdPackToml
                pure $ Left "Failed to read dumpcases output"

          let funcs = parseDumpcasesFile dumpContent
          let analysis = aggregateAnalysis funcs

          -- Run executable with profiler
          let relExecPath = "./build/exec/" ++ tempExecName
          let relOutputFile = "./temp_test_output_" ++ uid ++ ".txt"
          let absOutputFile = projectDir ++ "/temp_test_output_" ++ uid ++ ".txt"
          _ <- system $ "cd " ++ projectDir ++ " && " ++ relExecPath ++ " > " ++ relOutputFile ++ " 2>&1"

          -- Read .ss.html for profiler hits
          Right ssHtml <- readFile ssHtmlPath
            | Left _ => do
                -- Return static analysis with 0 executed if no profiler output
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                cleanupPackToml packTomlPath createdPackToml
                removeFileIfExists dumpcasesPath
                removeFileIfExists absOutputFile
                pure $ Right $ MkTestCoverage "test-binary" analysis.totalCanonical analysis.totalExcluded 0

          -- Parse profiler output for executed branches
          let branchPoints : List BranchPoint = parseBranchCoverage ssHtml
          let executed : Nat = length $ filter (\bp => bp.coveredBranches > 0) branchPoints

          -- Cleanup
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath
          removeFileIfExists absOutputFile

          pure $ Right $ MkTestCoverage
            "test-binary"
            analysis.totalCanonical
            analysis.totalExcluded
            (cast executed)

-- =============================================================================
-- Extended Entry Point with Per-Function Runtime Hits
-- =============================================================================

||| Forward declaration so the chunked dispatcher (runTestsWithFunctionHits'
||| where-block) can reference this single-build helper, whose definition lives
||| after the dispatcher. Idris resolves the name from this signature.
runFunctionHitsOnce : String -> List String -> Nat -> IO (Either String (List FunctionRuntimeHit))

||| Test-module count above which function-hits coverage is built+run in
||| sequential chunks instead of one whole-suite process (the 8GB-host OOM fix).
functionHitsChunkTestModuleCeiling : Nat
functionHitsChunkTestModuleCeiling = 12

||| Number of test modules built+run together in one function-hits chunk process.
functionHitsChunkSize : Nat
functionHitsChunkSize = 8

||| Run tests and return per-function runtime coverage data
||| This is the recommended API for accurate severity calculation
|||
||| @projectDir - Path to project root (containing .ipkg)
||| @testModules - List of test module names
||| @timeout - Max seconds for build+run
|||
||| For large test suites (> functionHitsChunkTestModuleCeiling test modules) the
||| build+run is split into sequential per-chunk processes to bound peak memory
||| (the 8GB-host OOM fix): a single build+run that links and executes the FULL
||| suite holds every module's closures live at once. Per-function hits from
||| separate chunks are merged by funcName (static fields = max, runtime fields =
||| max, so a function exercised in any chunk reports its best observed coverage
||| and is never double-counted). Small suites keep the original single build+run.
export
runTestsWithFunctionHits : (projectDir : String)
                          -> (testModules : List String)
                          -> (timeout : Nat)
                          -> IO (Either String (List FunctionRuntimeHit))
runTestsWithFunctionHits projectDir testModules timeout =
  case testModules of
    [] => pure $ Left "No test modules specified"
    _ =>
      if length testModules > functionHitsChunkTestModuleCeiling
        then runChunkedFunctionHits projectDir testModules timeout
        else runFunctionHitsOnce projectDir testModules timeout
  where
    ||| Merge per-function hits across chunks by funcName. Static fields
    ||| (canonicalCount, totalExprs) are identical wherever the function appears
    ||| so max is a safe pick; runtime fields (executedCount, coveredExprs) take
    ||| the max across chunks — a function exercised by tests in any chunk reports
    ||| its best observed coverage, and is never double-counted by summing.
    mergeFunctionHit : FunctionRuntimeHit -> FunctionRuntimeHit -> FunctionRuntimeHit
    mergeFunctionHit a b =
      MkFunctionRuntimeHit a.funcName a.schemeFunc
        (max a.canonicalCount b.canonicalCount)
        (max a.executedCount b.executedCount)
        (max a.totalExprs b.totalExprs)
        (max a.coveredExprs b.coveredExprs)

    insertHit : List FunctionRuntimeHit -> FunctionRuntimeHit -> List FunctionRuntimeHit
    insertHit [] h = [h]
    insertHit (x :: xs) h =
      if x.funcName == h.funcName
        then mergeFunctionHit x h :: xs
        else x :: insertHit xs h

    mergeAllHits : List FunctionRuntimeHit -> List FunctionRuntimeHit -> List FunctionRuntimeHit
    mergeAllHits acc [] = acc
    mergeAllHits acc (h :: hs) = mergeAllHits (insertHit acc h) hs

    runChunks : List (List String) -> Nat -> List FunctionRuntimeHit -> IO (Either String (List FunctionRuntimeHit))
    runChunks [] _ acc = pure $ Right acc
    runChunks (mods :: rest) idx acc = do
      putStrLn $ "    Function-hits chunk " ++ show idx ++ " (" ++ show (length mods) ++ " test modules)..."
      chunkResult <- runFunctionHitsOnce projectDir mods timeout
      case chunkResult of
        Left err => pure $ Left $ "Function-hits chunk " ++ show idx ++ " failed: " ++ err
        Right hits => runChunks rest (idx + 1) (mergeAllHits acc hits)

    runChunkedFunctionHits : String -> List String -> Nat -> IO (Either String (List FunctionRuntimeHit))
    runChunkedFunctionHits projectDir testModules timeout = do
      putStrLn $ "    Large test suite (" ++ show (length testModules)
              ++ " test modules > " ++ show functionHitsChunkTestModuleCeiling
              ++ "); chunking function-hits coverage to bound memory..."
      runChunks (chunkList functionHitsChunkSize testModules) 0 []

-- One build+run of function-hits coverage over the given test modules.
-- (Type signature forward-declared above so the chunked dispatcher can call it.)
-- Builds the test exe with --dumpcases (static denominator) + profiler, runs it
-- once, returns per-function hits.
runFunctionHitsOnce projectDir testModules timeout = do
      -- Read project dependencies and sourcedir
      projectDepends <- readProjectDepends projectDir
      sourcedir <- readProjectSourcedir projectDir

      -- Generate unique names
      uid <- getUniqueId
      let tempModName = "TempTestRunner_" ++ uid
      let tempExecName = "temp-test-" ++ uid
      let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
      let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
      let tempIpkgName = tempExecName ++ ".ipkg"
      let packTomlPath = projectDir ++ "/pack.toml"
      projectPackToml <- readProjectPackToml projectDir
      let packTomlContent = generateTempPackToml projectPackToml
      let ssHtmlPath = projectDir ++ "/" ++ tempExecName ++ ".ss.html"
      let profileHtmlPath = projectDir ++ "/profile.html"
      let dumpcasesPath = "/tmp/idris2_dumpcases_fh_" ++ uid ++ ".txt"
      let ssPath = projectDir ++ "/build/exec/" ++ tempExecName ++ "_app/" ++ tempExecName ++ ".ss"

      -- Generate temp runner source
      let runnerSource = generateTempRunner tempModName testModules
      Right () <- writeFile tempIdrPath runnerSource
        | Left err => pure $ Left $ "Failed to write temp runner: " ++ show err

      -- Generate temp .ipkg
      let allModules = tempModName :: testModules
      let ipkgContent = generateTempIpkg tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just dumpcasesPath)
      Right () <- writeFile tempIpkgPath ipkgContent
        | Left err => do
            removeFileIfExists tempIdrPath
            pure $ Left $ "Failed to write temp ipkg: " ++ show err

      -- Write pack.toml for idris2-coverage resolution (only if not present)
      Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
        | Left err => do
            removeFileIfExists tempIdrPath
            removeFileIfExists tempIpkgPath
            pure $ Left err

      -- Build with --dumpcases on test binary
      -- Use pack build to ensure proper package resolution (avoids ambiguous identifier issues)
      -- The --dumpcases flag is passed via opts in the ipkg file
      buildResult <- buildIpkg projectDir tempIpkgName
      case buildResult of
        Left err => do
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath
          pure $ Left $ "Build with --dumpcases failed: " ++ err
        Right () => do
          -- Parse --dumpcases output for static analysis
          Right dumpContent <- readFile dumpcasesPath
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                cleanupPackToml packTomlPath createdPackToml
                pure $ Left "Failed to read dumpcases output"

          let funcs = parseDumpcasesFile dumpContent

          -- Run executable with profiler
          let relExecPath = "./build/exec/" ++ tempExecName
          _ <- system $ "cd " ++ projectDir ++ " && " ++ relExecPath ++ " 2>&1"

          -- Read .ss.html for profiler hits
          Right ssHtml <- readFile ssHtmlPath
            | Left _ => do
                -- Return static-only data with 0 executed
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                cleanupPackToml packTomlPath createdPackToml
                removeFileIfExists dumpcasesPath
                let staticHits = map (\f => MkFunctionRuntimeHit f.fullName f.fullName
                                      (countCanonical f.cases) 0 0 0) funcs
                pure $ Right staticHits

          -- Read .ss for function definitions
          Right ssContent <- readFile ssPath
            | Left _ => do
                cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
                cleanupPackToml packTomlPath createdPackToml
                removeFileIfExists dumpcasesPath
                pure $ Left "Failed to read .ss file"

          -- Match functions with profiler data
          let functionHits = matchAllFunctionsWithCoverage funcs ssHtml ssContent

          -- Cleanup
          cleanupTempFiles tempIdrPath tempIpkgPath ssHtmlPath profileHtmlPath
          cleanupPackToml packTomlPath createdPackToml
          removeFileIfExists dumpcasesPath

          pure $ Right functionHits
      where
        countCanonical : List CompiledCase -> Nat
        countCanonical = length . filter (\c => c.kind == Canonical)

||| Normalize a recorded path-id's record-projection segments so they match the
||| dumppaths denominator's bare-field form. The fork compiler's recordPathHit names
||| a record field accessor with Idris's projection DISPLAY syntax `(.field)`, but
-- NOTE: the old `normalizeProjectionName` polyfill (which stripped the `(.field)`
-- projection wrapper so a recorded `(.chainId)` would join a BARE-`chainId`
-- denominator) was removed once the fork compiler was fixed to emit record-field
-- accessors as a SINGLE canonical `(.field)` form on BOTH sides (the bare selector
-- wrapper is dropped from the dumppaths denominator; see isRecordSelectorWrapper in
-- Compiler.Common). The two sides now agree natively, so the recorded id must be
-- used verbatim — re-stripping `(.field)`→`field` here would re-break the join.

||| Split off ONLY a trailing ",<digits>" count, leaving the rest as the path-id.
||| The path-id itself contains commas (where-bound helpers: "…registryReqId,afterFirst,go#p0"),
||| so splitting on EVERY comma truncated the name (same class as the dfx comma bug).
||| The recorded line is "<path-id>,<count>"; the count is the final comma-field IFF
||| it is all digits — otherwise the whole line is the path-id (no count).
splitTrailingCount : String -> (String, Nat)
splitTrailingCount s =
  case reverse (forget (split (== ',') s)) of
    (lastSeg :: restRev@(_ :: _)) =>
      let lt = trim lastSeg in
      if lt /= "" && all isDigit (unpack lt)
        then (trim (joinBy "," (reverse restRev)), fromMaybe 1 (parsePositive lt))
        else (trim s, 1)
    _ => (trim s, 1)

||| Split a hits line into (label, rest). The forked compiler writes each hit as
||| `<label>\t<path-id>` (System.Coverage.enterTest sets the label; empty when a
||| harness never called enterTest). We split on the FIRST tab: everything before
||| it is the opaque attribution label, everything after is the path-id (possibly
||| still carrying a trailing `,count`). A line with no tab is treated as an
||| unlabelled path-id (backwards-tolerant), so both formats parse. A path-id never
||| contains a tab, so rejoining the tail on '\t' is lossless.
||| Split a hit line into (label, rest). Exported for the same reason as
||| keepHitLineForSpec: the consumer must strip the label with the SAME rule the
||| producer used, and lazy's own parser splits on ',' alone — given a labelled line
||| it would take "<label>\t<pathId>" as the path id and match nothing.
export
splitHitLabel : String -> (String, String)
splitHitLabel s =
  case forget (split (== '\t') s) of
    (label :: rest@(_ :: _)) => (label, joinBy "\t" rest)
    _                        => ("", s)  -- no tab → unlabelled path-id

||| The attribution label a hits line carries (empty when unlabelled). Exposed so
||| the --spec filter can keep only hits produced under a matching test.
export
pathHitLabel : String -> String
pathHitLabel line = fst (splitHitLabel (trim line))

||| Does this hit line belong to `req`?
|||
||| THREE accepted label shapes, because the attribution label is whatever the suite
||| passed to `enterTest` and that differs by project:
|||   test_<REQ>…   the function-name convention this filter was written for
|||   <REQ>         the BARE id — measured 2026-08-03 in Luci.Tests.AllTests: 1238 of
|||                 1242 registry rows pass the bare id and ZERO pass a `test_` prefix,
|||                 because Idris2.TestSuite.runSuite hands enterTest the registry
|||                 tuple's NAME. Against the old single-shape filter every hit was
|||                 dropped, so the per-SpecId numerator was structurally 0.
|||   <REQ>_…       the same id with a suffix (e.g. REQ_X_001_join_and_empty). Uses
|||                 `req ++ "_"` rather than a bare prefix so REQ_X_001 cannot match
|||                 REQ_X_0011.
|||
||| Exported deliberately. `lazy` needs the SAME rule to filter the labelled aggregate
||| at read time, and these three shapes were each found by measurement — a second
||| copy of them is a second thing to keep in step, and the failure mode of drift is a
||| numerator that is silently 0 for one consumer and correct for the other.
export
keepHitLineForSpec : (req : String) -> (line : String) -> Bool
keepHitLineForSpec req line =
  let lbl = pathHitLabel line
  in isPrefixOf ("test_" ++ req) lbl
     || lbl == req
     || isPrefixOf (req ++ "_") lbl

parsePathHitLineLocal : String -> Maybe PathRuntimeHit
parsePathHitLineLocal line =
  let trimmed = trim line in
  if null trimmed || isPrefixOf "#" trimmed
     then Nothing
     else let labelRest      = splitHitLabel trimmed
              (pathId, cnt)  = splitTrailingCount (snd labelRest)
          in Just (MkPathRuntimeHit pathId cnt)

||| Tests per intra-module slice. The exe is built ONCE and run repeatedly with
||| IDRIS2COV_TEST_OFFSET/_LIMIT windows of this size — each a fresh process whose
||| heap is reclaimed, so a single huge test module (EtherClaw's ~1100 tests)
||| never executes in one OOM-prone process. Test modules that honour the env
||| (via Idris2.TestSuite.Runner) get real intra-module chunking; modules that
||| ignore it run everything on the first slice and the loop detects that and
||| stops (see runExeSlices).
intraSliceLimit : Nat
intraSliceLimit = 100

||| The per-slice test window size, resolved at run time so a caller can control it
||| and a low-memory host is never overrun:
|||   1. IDRIS2COV_SLICE_LIMIT (explicit override — a tool/LUCICONF sets this) wins.
|||   2. else AUTO from free memory: each slice builds+runs one chunk's transitive
|||      closure, so on a tight host a big slice can OOM. Shrink the window when free
|||      memory is low (<1GiB → 25, <2GiB → 50, else the 100 default). A read failure
|||      keeps the default (no worse than before this change).
||| Clamped to >=1 so a bogus 0 can't stall the walk.
resolveSliceLimit : IO Nat
resolveSliceLimit = do
  ov <- getEnv "IDRIS2COV_SLICE_LIMIT"
  case ov >>= (parsePositive {a = Nat}) . trim of
    Just n  => pure (if n < 1 then 1 else n)
    Nothing => do
      mfree <- freeMemMiB
      pure $ case mfree of
        Just mb => if mb < 1024 then 25 else if mb < 2048 then 50 else intraSliceLimit
        Nothing => intraSliceLimit

||| Safety ceiling on the offset walk (slices), so a runner that neither honours
||| nor signals end can't loop forever. 200 slices × 100 = 20k tests.
intraSliceMaxSlices : Nat
intraSliceMaxSlices = 200

||| Per-slice wall-clock timeout (seconds). A test that blocks in a syscall
||| (e.g. an isolated Boundary.Sys runProc on a pipe that never returns) would
||| otherwise hang the whole walk. On timeout the slice is killed (perl alarm),
||| its partial write-on-first-hit hits are kept, and the walk advances to the
||| next window. Generous so a slow-but-progressing instrumented slice finishes.
intraSliceTimeoutSecs : Nat
intraSliceTimeoutSecs = 150

||| Parse "Results: P passed, F failed" → (P, F). Nothing if absent. Pulls the
||| whitespace-separated tokens of the LAST Results line that parse as Nat.
parseResultsPF : String -> Maybe (Nat, Nat)
parseResultsPF out =
  case lastResultsLine (filter (isInfixOf "Results:") (lines out)) of
    Nothing => Nothing
    Just line =>
      case mapMaybe (parsePositive {a = Nat}) (words line) of
        (p :: f :: _) => Just (p, f)
        (p :: [])     => Just (p, 0)
        []            => Nothing
  where
    lastResultsLine : List String -> Maybe String
    lastResultsLine []        = Nothing
    lastResultsLine [x]       = Just x
    lastResultsLine (_ :: xs) = lastResultsLine xs

||| Where a run accumulates its UNFILTERED, still-labelled hit lines.
|||
||| The emitted `path-hits.txt` is written from the accumulator that `keepLine` has
||| ALREADY filtered, and `PathRuntimeHit` carries no label, so the attribution is
||| gone by then. `lazy` caches that file under a key of (compiler, its mtime, source
||| md5, test md5) — `IDRIS2COV_SPEC_FILTER` is not among them — so a scoped run and a
||| whole-target run over identical sources collide, and whichever ran last wins.
||| Measured 2026-08-28: cached files of 3 and 12 lines sat beside 167,445-line ones,
||| and the 3 and 12 matched the collapsed numerators observed.
|||
||| Keeping the labelled lines lets the filter move to READ time, so one expensive run
||| serves every SpecId.
|||
||| The destination is named by `IDRIS2COV_LABELLED_HITS`, NOT derived. The caller
||| (`lazy`) already computes its artefact dir as `target ++ "/.lazy-cov-artifacts"`,
||| while this runner derives its project dir independently from the ipkg path
||| (`getProjectDirForPaths`, see the comment at TestAndCoverage.idr:493). Those two
||| normally coincide and there is no invariant that says they must — a path built
||| from the second and read from the first would work until it silently did not.
||| Unset means write nothing, so every existing caller is bit-for-bit unaffected.
labelledHitsPath : IO (Maybe String)
labelledHitsPath = do
  v <- getEnv "IDRIS2COV_LABELLED_HITS"
  pure $ case v of
           Just p => if p == "" then Nothing else Just p
           Nothing => Nothing

||| Start a run's aggregate EMPTY.
|||
||| Without this, appending makes the NEXT run inherit the previous one's hits: a
||| numerator that is too LARGE and grows run over run, which passes every threshold
||| and cannot be falsified from the artefact by itself. Called from BOTH entry points
||| (chunked and whole) — never from runRuntimePathHitsChunks, which recurses per
||| chunk and would clear what its own earlier chunks just wrote.
resetLabelledHits : IO ()
resetLabelledHits = do
  Just p <- labelledHitsPath
    | Nothing => pure ()
  ignore $ writeFile p ""

||| Append one slice's lines exactly as the runner produced them — before keepLine.
appendLabelledHits : (raw : String) -> IO ()
appendLabelledHits raw = do
  Just p <- labelledHitsPath
    | Nothing => pure ()
  ignore $ appendFile p raw

||| Run the built path-coverage exe in IDRIS2COV_TEST_OFFSET/_LIMIT slices,
||| accumulating runtime path hits across slices (each a fresh process → bounded
||| memory). `--dumppathshits` rewrites the hits file per run, so we read+accumulate
||| after each slice. Termination, robust for BOTH env-aware and env-ignoring exes:
|||   * a slice reporting 0 passed + 0 failed = past the end → stop;
|||   * a slice at offset>0 whose (passed+failed) equals the first slice's count =
|||     the exe IGNORES the window (ran everything again) → stop, keep slice-0 hits;
|||   * the offset walk is bounded by intraSliceMaxSlices.
runExeSlices : (projectDir : String) -> (relExecPath : String) -> (pathHitsPath : String)
            -> IO (List PathRuntimeHit)
runExeSlices projectDir relExecPath pathHitsPath = do
  -- Resolve the per-slice window ONCE (explicit IDRIS2COV_SLICE_LIMIT, else auto
  -- from free memory). Threaded into `go` so every slice uses the same value.
  sliceLimit <- resolveSliceLimit
  -- Always print, even when sliceLimit == intraSliceLimit (the default): a
  -- reader must be able to tell "resolved to 100" from "this code path never
  -- ran" apart. A line that only appears on the non-default branch answers
  -- both questions with silence, which is indistinguishable from either.
  ignore $ fPutStrLn stderr ("    [slice] per-slice test window = " ++ show sliceLimit
            ++ " (default " ++ show intraSliceLimit ++ "; set IDRIS2COV_SLICE_LIMIT to override)")
  go sliceLimit 0 0 Nothing [] intraSliceMaxSlices
  where
    -- Env-gated per-slice trace. Set IDRIS2COV_SLICE_DEBUG=1 to diagnose a
    -- non-deterministic numerator: prints offset, exit code, parsed (passed,
    -- failed), this slice's hit count, accumulated hit count, and which
    -- termination branch the walk took. Off by default (no output pollution).
    sliceDebug : String -> IO ()
    sliceDebug msg = do
      dbg <- getEnv "IDRIS2COV_SLICE_DEBUG"
      case dbg of
        Just v => if trim v == "" || trim v == "0" then pure () else ignore (fPutStrLn stderr ("    [slice] " ++ msg))
        Nothing => pure ()

    -- sliceLimit (resolved once), offset, sliceIdx, firstCount (passed+failed of
    -- slice 0), accHits, fuel
    go : Nat -> Nat -> Nat -> Maybe Nat -> List PathRuntimeHit -> Nat -> IO (List PathRuntimeHit)
    go _ _ _ _ acc Z = pure acc
    go sliceLimit offset idx firstCount acc (S fuel) = do
      removeFileIfExists pathHitsPath
      let outPath = pathHitsPath ++ ".out"
      -- Per-slice timeout + stdin from /dev/null. A test in some window can block
      -- the whole walk: either reading stdin (getLine → /dev/null gives EOF) or,
      -- worse, blocking in a Boundary.Sys/runProc syscall on a pipe/process that
      -- never returns when the test runs in isolation (observed: a slice sat in
      -- state UN ~0% CPU indefinitely, 0 test lines, even with stdin redirected).
      -- macOS has no `timeout`, so wrap in perl's alarm(): a hung slice is killed
      -- after intraSliceTimeoutSecs and the walk continues with the hits recorded
      -- so far (write-on-first-hit means partial hits are already on disk). Slow-
      -- but-progressing slices finish well under the limit.
      sliceExit <- system $ "cd " ++ projectDir
                 ++ " && IDRIS2COV_TEST_OFFSET=" ++ show offset
                 ++ " IDRIS2COV_TEST_LIMIT=" ++ show sliceLimit
                 ++ " perl -e 'alarm " ++ show intraSliceTimeoutSecs
                 ++ "; exec @ARGV' " ++ relExecPath
                 ++ " < /dev/null > " ++ outPath ++ " 2>&1"
      out <- readFile outPath
      removeFileIfExists outPath
      hitsContent <- readFile pathHitsPath
      -- Optional per-SpecId scoping: IDRIS2COV_SPEC_FILTER=<REQ_ID> keeps ONLY the
      -- hits produced under a test attributed to that requirement — the numerator
      -- for ONE requirement's paths. Unset → keep every hit (whole-target
      -- numerator, unchanged behaviour).
      --
      -- THREE accepted label shapes, because the attribution label is whatever the
      -- suite passed to `enterTest` and that differs by project:
      --   test_<REQ>…   the function-name convention this filter was written for
      --   <REQ>         the BARE id — measured 2026-08-03 in Luci.Tests.AllTests:
      --                 1238 of 1242 registry rows pass the bare id and ZERO pass
      --                 a `test_` prefix, because Idris2.TestSuite.runSuite hands
      --                 enterTest the registry tuple's NAME. Against the old
      --                 single-shape filter every hit was dropped, so the
      --                 per-SpecId numerator was structurally 0 and per-SpecId
      --                 parity-ti could never go green for that project.
      --   <REQ>_…       the same id with a suffix (e.g. REQ_X_001_join_and_empty)
      -- The suffix form uses `req ++ "_"` rather than a bare prefix so REQ_X_001
      -- cannot match REQ_X_0011.
      specFilter <- getEnv "IDRIS2COV_SPEC_FILTER"
      let keepLine : String -> Bool
          keepLine ln = case specFilter of
                          Nothing => True
                          Just "" => True
                          Just req => keepHitLineForSpec req ln
      -- Keep the lines the filter is about to discard. This is the ONLY point where
      -- the label still exists: `keepLine` matches on `pathHitLabel ln`, and the
      -- PathRuntimeHit that survives carries pathId and hitCount only.
      case hitsContent of
        Left _  => pure ()
        Right c => appendLabelledHits c
      let sliceHits = case hitsContent of
                        Left _ => []
                        Right c => mapMaybe parsePathHitLineLocal (filter keepLine (lines c))
      let pf : Maybe (Nat, Nat)
          pf = case out of
                 Left _  => Nothing
                 Right o => parseResultsPF o
      let count : Nat
          count = case pf of
                    Just (p, f) => p + f
                    Nothing     => 0
      let acc' = sliceHits ++ acc
      -- A slice killed by the perl alarm (SIGALRM → exit 142) has NO "Results:"
      -- line (count==0) but is NOT the end of the suite — a later window may still
      -- have tests. Keep its partial hits and ADVANCE past it rather than
      -- terminating. Bounded by fuel/intraSliceMaxSlices.
      let timedOut = (sliceExit == 142 || sliceExit == 124) && isNothing pf
      -- A slice that exited NON-ZERO with NO "Results:" line (e.g. SIGKILL/OOM
      -- exit 137, a segfault, or any crash that aborts mid-suite) is ALSO not a
      -- genuine past-the-end: terminating here would keep only this slice's
      -- partial hits and silently drop every later window — the flaky-numerator
      -- bug (covered measured as 4131 vs 507 across runs depended on whether
      -- slice 0 happened to finish cleanly). Treat it like a timeout: keep the
      -- partial hits already written (write-on-first-hit) and ADVANCE. Only a
      -- CLEAN exit (0) with count==0 means we have genuinely walked off the end.
      let crashedMidSlice = (sliceExit /= 0) && isNothing pf && not timedOut
      sliceDebug $ "offset=" ++ show offset ++ " idx=" ++ show idx
                ++ " exit=" ++ show sliceExit
                ++ " pf=" ++ show pf ++ " count=" ++ show count
                ++ " sliceHits=" ++ show (length sliceHits)
                ++ " accHits=" ++ show (length acc')
                ++ " firstCount=" ++ show firstCount
                ++ " timedOut=" ++ show timedOut
                ++ " crashedMidSlice=" ++ show crashedMidSlice
      if timedOut || crashedMidSlice
        then do sliceDebug "branch=ADVANCE(timeout/crash)"
                -- Unconditional (not gated on IDRIS2COV_SLICE_DEBUG): a slice
                -- that times out or crashes mid-suite keeps only the hits it
                -- had already written before dying, then the walk advances
                -- past it — the numerator this run reports is silently
                -- smaller than a clean run's. Whether that happened at all
                -- must not depend on a debug flag nobody sets on a gate run.
                ignore $ fPutStrLn stderr ("    [slice] WARNING offset=" ++ show offset
                          ++ " exit=" ++ show sliceExit
                          ++ (if timedOut then " (timeout, alarm=" ++ show intraSliceTimeoutSecs ++ "s)"
                              else if sliceExit == 137 then " (likely OOM-killed)"
                              else " (non-zero exit, no Results: line)")
                          ++ " — this slice's hits may be incomplete; advancing")
                go sliceLimit (offset + sliceLimit) (S idx) firstCount acc' fuel
        else if count == 0
          then do sliceDebug "branch=STOP(clean-empty past-the-end)"; pure acc'  -- clean empty slice → past the end → done
          else case firstCount of
               Nothing =>
                 -- Slice 0. Distinguish env-AWARE from env-IGNORING by slice-0's
                 -- count: an env-aware exe returns exactly the window size
                 -- (sliceLimit) when there are ≥ that many tests; an exe that
                 -- ignores the window runs the WHOLE suite, so count > limit.
                 -- (A suite SMALLER than one window gives count < limit and the
                 --  next slice returns 0 → natural stop.)
                 if count > sliceLimit
                   then do sliceDebug "branch=STOP(slice0 count>limit env-ignored)"; pure acc'  -- exe ignored window, ran everything: slice-0 IS the full set
                   else do sliceDebug "branch=ADVANCE(slice0 env-aware)"
                           go sliceLimit (offset + sliceLimit) (S idx) (Just count) acc' fuel
               Just _ =>
                 -- Env-aware: keep walking windows until an empty slice (count==0,
                 -- handled above) or a short final slice (count < limit) ends it.
                 -- Each full slice legitimately has count == sliceLimit, so we
                 -- must NOT treat "count == firstCount" as the ignore signal (that
                 -- false-positived and stopped after one window — undercounting).
                 if count < sliceLimit
                   then do sliceDebug "branch=STOP(short final window)"; pure acc'  -- last (partial) window consumed → done
                   else do sliceDebug "branch=ADVANCE(env-aware full window)"
                           go sliceLimit (offset + sliceLimit) (S idx) firstCount acc' fuel

||| Test-module count above which the runtime path-coverage exe is built and run
||| in sequential chunks instead of one whole-suite process. A single exe that
||| links + executes the FULL test suite (e.g. EtherClaw's ~1100 tests across
||| ~140 modules) is the 8GB-host OOM hog: the whole-suite compiler/runtime
||| process holds every module's closures live at once. Chunking by test module
||| keeps peak memory bounded by one chunk's transitive build+run — each chunk is
||| a separate process, so its heap is reclaimed before the next chunk starts.
||| Runtime path hits are keyed by stable compiler-exported path id, so hits from
||| separate chunks aggregate by plain concatenation (coverage = union of covered
||| ids; see coveredPathIds / buildPathCoverageResultFromHits).
runtimeChunkTestModuleCeiling : Nat
runtimeChunkTestModuleCeiling = 12

||| Number of test modules built+run together in one runtime chunk process.
runtimeChunkSize : Nat
runtimeChunkSize = 8

||| Where a runtime (numerator) chunk compiles its instrumented TTCs.
|||
||| The default is a fresh `.idris2-coverage-runtime-<uid>` that the chunk deletes,
||| so every run recompiles the whole project with `--dumppathshits` from nothing.
||| `IDRIS2COV_RUNTIME_BUILD_DIR=<name>` names a directory under the project that is
||| KEPT: the next run hash-checks the TTCs already there and recompiles only the
||| modules whose source (or imports) changed. It must be a directory used for
||| nothing else — the fork stores each definition's compiled, instrumented
||| expression in its TTC (`compexpr`), so a TTC written by a plain `--build` would
||| be reused as if instrumented and its paths would never report a hit. That is
||| why `build` itself is refused.
public export
data RuntimeBuildDir = PersistentRuntimeDir String | EphemeralRuntimeDir String

||| REQ_COV_UNI_PERSIST_001. An unset or blank value is the old behaviour; a value
||| that is not a safe name is ALSO the old behaviour, and the caller says so — a
||| typo must cost a slow run, never a write outside the project.
export
resolveRuntimeBuildDir : (envValue : Maybe String) -> (uid : String) -> RuntimeBuildDir
resolveRuntimeBuildDir (Just v) uid =
  if persistentRuntimeDirOk (trim v)
     then PersistentRuntimeDir (trim v)
     else EphemeralRuntimeDir (".idris2-coverage-runtime-" ++ uid)
resolveRuntimeBuildDir Nothing uid = EphemeralRuntimeDir (".idris2-coverage-runtime-" ++ uid)

export
runtimeBuildDirName : RuntimeBuildDir -> String
runtimeBuildDirName (PersistentRuntimeDir d) = d
runtimeBuildDirName (EphemeralRuntimeDir d) = d

||| What the chunk removes from its build dir when it is done. An ephemeral dir
||| goes entirely. A persistent one keeps everything: its runner module, exe and
||| hits path have STABLE names (runtimeChunkNames), so the TTCs are what the next
||| build hash-checks and the exe is what the next run may reuse unrebuilt.
export
runtimeBuildDirCleanup : RuntimeBuildDir -> String
runtimeBuildDirCleanup (EphemeralRuntimeDir d) = "rm -rf " ++ d
runtimeBuildDirCleanup (PersistentRuntimeDir _) = ":"

||| REQ_COV_UNI_CHEZ_PERDEF_001. How Chez compiles the instrumented test program.
||| The compiler writes the program as ONE `(let () <every definition> <main>)`
||| and has Chez `compile-program` it, so Chez holds the whole program at once.
||| Measured 2026-11-14 on luci pkgs/Luci (14.5 MB of Scheme, 13856 definitions,
||| N5030): 215 s, 5.2 GB peak — with the compiler still resident beside it that
||| is the ~7 GB which kills a 12 GB box. The same file without the wrapper, each
||| top-level form its own compilation unit (`compile-file`): 26 s, 0.6 GB.
public export
data ChezCompileMode = ChezPerDefinition | ChezWholeProgram

public export
Eq ChezCompileMode where
  ChezPerDefinition == ChezPerDefinition = True
  ChezWholeProgram == ChezWholeProgram = True
  _ == _ = False

||| Per definition unless IDRIS2COV_CHEZ_WHOLE_PROGRAM is set to something other
||| than blank or `0` (the way back, should a program ever need the old compile).
export
resolveChezCompileMode : (envValue : Maybe String) -> ChezCompileMode
resolveChezCompileMode Nothing = ChezPerDefinition
resolveChezCompileMode (Just v) =
  if trim v == "" || trim v == "0" then ChezPerDefinition else ChezWholeProgram

||| The script the compiler is given as its Chez (`CHEZ`) for the instrumented
||| build. The compiler's ONE call that compiles the program (`--script <file>`
||| holding `(compile-program "<x>.ss")`) is rewritten: the `(let ()` line and the
||| closing `)` line are dropped from `<x>.ss` and the call becomes
||| `(compile-file "<x>.ss" "<x>.so")` with its parameters untouched. A program
||| that does not have that shape is compiled as the compiler asked. Every other
||| call (the version probe, the launcher running the program) goes to the real
||| Chez unchanged. Which of the two happened is written to `modeFile`.
||| `realChez`: the CHEZ the caller had, when it had one; otherwise the script
||| looks Chez up under the names the compiler tries, in the compiler's order.
export
chezPerDefinitionWrapper : (realChez : Maybe String) -> (modeFile : String) -> String
chezPerDefinitionWrapper realChez modeFile = unlines
  [ "#!/bin/sh"
  , "# written by idris2-cov (REQ_COV_UNI_CHEZ_PERDEF_001): Chez compiles the test program one definition at a time"
  , "real=" ++ q (fromMaybe "" (map trim realChez))
  , "mode=" ++ q modeFile
  , "if [ -z \"$real\" ]; then"
  , "  for c in chez chezscheme chez-scheme chezscheme9.5 scheme; do"
  , "    if command -v \"$c\" >/dev/null 2>&1; then real=$(command -v \"$c\"); break; fi"
  , "  done"
  , "fi"
  , "[ -n \"$real\" ] || { echo 'idris2-cov chez wrapper: no Chez Scheme found' >&2; exit 127; }"
  , "if [ \"$1\" = \"--script\" ] && [ -f \"$2\" ] && grep -q '(compile-program \"' \"$2\"; then"
  , "  why=''"
  , "  ss=$(sed -n 's/.*(compile-program \"\\(.*\\)\")).*/\\1/p' \"$2\" | head -n 1)"
  , "  if [ -z \"$ss\" ] || [ ! -f \"$ss\" ]; then why='the program file of the compile call was not found'; fi"
  , "  if [ -z \"$why\" ]; then"
  , "    open=$(grep -n '^(let ()$' \"$ss\" | head -n 1 | cut -d: -f1)"
  , "    total=$(awk 'END { print NR }' \"$ss\")"
  , "    last=$(tail -n 1 \"$ss\" | tr -d ' \\t\\r')"
  , "    if [ -z \"$open\" ] || [ \"$last\" != ')' ]; then why='the program is not one (let () ...) form'; fi"
  , "  fi"
  , "  if [ -z \"$why\" ]; then"
  , "    awk -v a=\"$open\" -v z=\"$total\" 'NR != a && NR != z' \"$ss\" > \"$ss.perdef\" || why='the program could not be rewritten'"
  , "  fi"
  , "  if [ -z \"$why\" ]; then"
  , "    sed 's/(compile-program \"\\(.*\\)\\.ss\")/(compile-file \"\\1.ss\" \"\\1.so\")/' \"$2\" > \"$2.perdef\""
  , "    grep -q '(compile-file \"' \"$2.perdef\" || why='the compile call could not be rewritten'"
  , "  fi"
  , "  if [ -z \"$why\" ] && mv \"$ss.perdef\" \"$ss\"; then"
  , "    echo 'per-definition' > \"$mode\""
  , "    exec \"$real\" --script \"$2.perdef\""
  , "  fi"
  , "  rm -f \"$ss.perdef\" \"$2.perdef\""
  , "  echo \"whole-program (${why:-the rewritten program could not be put in place})\" > \"$mode\""
  , "fi"
  , "exec \"$real\" \"$@\""
  ]
  where
    q : String -> String
    q s = "'" ++ concatMap (\c => if c == '\'' then "'\\''" else singleton c) (unpack s) ++ "'"

||| The line the run prints after the build: how Chez compiled the program, read
||| from what the wrapper recorded. Nothing recorded is said as such, never
||| reported as per-definition.
export
chezCompileModeLine : ChezCompileMode -> (recorded : Maybe String) -> String
chezCompileModeLine ChezWholeProgram _ = "whole-program (IDRIS2COV_CHEZ_WHOLE_PROGRAM is set)"
chezCompileModeLine ChezPerDefinition (Just r) =
  if trim r == "" then "not recorded (the compile call did not reach the wrapper)" else trim r
chezCompileModeLine ChezPerDefinition Nothing = "not recorded (the compile call did not reach the wrapper)"

||| The names one runtime chunk uses. Ephemeral: unique per run, as before.
||| Persistent: stable per chunk index — the runner module, the executable, and
||| the hits file the executable writes (the fork bakes the hits path into the
||| program at codegen, and opens it with `replace` at start-up, so a reused exe
||| must write to the same path every time).
public export
record RuntimeChunkNames where
  constructor MkRuntimeChunkNames
  rcModName  : String
  rcExecName : String
  rcHitsPath : String

export
runtimeChunkNames : RuntimeBuildDir -> (absProjectDir, uid : String) -> (idx : Nat) -> RuntimeChunkNames
runtimeChunkNames (EphemeralRuntimeDir _) _ uid idx =
  MkRuntimeChunkNames ("TempPathRunnerChunk_" ++ uid) ("temp-paths-chunk-" ++ uid)
                      ("/tmp/idris2_pathhits_chunk_" ++ uid ++ "_" ++ show idx ++ ".txt")
runtimeChunkNames (PersistentRuntimeDir d) absDir _ idx =
  MkRuntimeChunkNames ("TempPathRunnerChunk_persist_" ++ show idx) ("temp-paths-persist-" ++ show idx)
                      (absDir ++ "/" ++ d ++ "/pathhits-" ++ show idx ++ ".txt")

||| A shell command printing one digest of every input the chunk's executable is
||| compiled from: every `.idr` under the sourcedir except generated `Temp*`
||| modules (the runner imports the tests, which reach the whole package), the
||| runner source and the ipkg, the compiler's own `.so` (the launcher script is
||| byte-identical across builds, and so is a wrapper: compilerIdentityCmd), and the
||| CONTENT of every installed library `.ttc` in the directories the compiler says it
||| searches. Prints "" on any failure, which never matches a stored digest.
export
runtimeInputsDigestCmd : (sourcedir, ipkgName, runnerIdr, compiler : String) -> String
runtimeInputsDigestCmd sourcedir ipkg runner compiler =
  "set -o pipefail 2>/dev/null; d=\"$( { "
    ++ "find -H " ++ sourcedir ++ " -name '*.idr' ! -name 'Temp*' -print0 | sort -z | xargs -0 sha256sum && "
    ++ "sha256sum " ++ ipkg ++ " " ++ runner ++ " && "
    ++ "{ " ++ compilerIdentityCmd compiler ++ "[ -n \"$so\" ]; } && "
    ++ "printf '%s\\n' \"$v\" && sha256sum \"$so\" && "
    ++ "for p in $dirs; do "
    ++ "[ -d \"$p\" ] || continue; find \"$p\" -name '*.ttc' -print0 | sort -z | xargs -0 sha256sum || exit 1; done; "
    ++ "} | sha256sum | cut -d' ' -f1)\" && echo \"$d\""

||| Reuse the executable only in a persistent dir, only when the inputs digest
||| was computed (non-empty), equals the one stored beside the exe when it was
||| built, and the exe is still there. Anything else builds.
export
reuseRuntimeExecutable : RuntimeBuildDir -> (now : String) -> (stored : Maybe String)
                      -> (exeExists : Bool) -> Bool
reuseRuntimeExecutable (EphemeralRuntimeDir _) _ _ _ = False
reuseRuntimeExecutable (PersistentRuntimeDir _) now stored exeExists =
  all id [ trim now /= "", map trim stored == Just (trim now), exeExists ]

||| The file time is what makes the compiler compile a module again, so a file that
||| already says this is left alone.
writeFileIfDifferent : (path, content : String) -> IO (Either FileError ())
writeFileIfDifferent path content = do
  now <- readFile path
  case now of
    Right c => if c == content then pure (Right ()) else writeFile path content
    Left _ => writeFile path content

||| Run ONE runtime path-hits chunk: build a temp exe over (tempRunner + this
||| chunk's test modules), run it with --dumppathshits, return the chunk's hits.
||| Each chunk is its own process so the OS reclaims its heap between chunks —
||| this is what bounds peak memory for large suites. The temp build dir is
||| per-chunk and removed by the caller; the project's real build/ is never
||| touched. Returns [] on a chunk that fails to produce hits (the denominator
||| stays real via the static path; a hit-less chunk just contributes no hits).
||| `mirrorOf`: the sourcedir is the mirror of this parts store, so the runner module
||| stays there and is written only when its text differs (its file time is what makes
||| the compiler compile it again), and the compile holds the store's build lock.
runRuntimePathHitsChunk : (projectDir : String)
                       -> (sourcedir : String)
                       -> (projectDepends : List String)
                       -> (packTomlContent : String)
                       -> (chunkTestModules : List String)
                       -> (idx : Nat)
                       -> (mirrorOf : Maybe String)
                       -> IO (List PathRuntimeHit)
runRuntimePathHitsChunk projectDir sourcedir projectDepends packTomlContent chunkTestModules idx mirrorOf = do
  uid <- getUniqueId
  absProjectDir <- toAbsolutePath projectDir
  envBuildDir <- getEnv "IDRIS2COV_RUNTIME_BUILD_DIR"
  let rbd = resolveRuntimeBuildDir envBuildDir uid
  let tempBuildDir = runtimeBuildDirName rbd
  case (envBuildDir, rbd) of
    (Just v, EphemeralRuntimeDir _) =>
      when (trim v /= "") $
        putStrLn $ "    IDRIS2COV_RUNTIME_BUILD_DIR=" ++ show v
                ++ " is not a safe directory name (letters, digits, . _ -; not build, not ..);"
                ++ " building in a fresh directory instead"
    _ => pure ()
  let names = runtimeChunkNames rbd absProjectDir uid idx
  let tempModName = names.rcModName
  let tempExecName = names.rcExecName
  let pathHitsPath = names.rcHitsPath
  let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
  let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
  let tempIpkgName = tempExecName ++ ".ipkg"
  let packTomlPath = projectDir ++ "/pack.toml"
  let dumppathsPath = "/tmp/idris2_dumppaths_chunk_" ++ uid ++ "_" ++ show idx ++ ".json"
  let relExecPath = "./" ++ tempBuildDir ++ "/exec/" ++ tempExecName
  let inputsFile = projectDir ++ "/" ++ tempBuildDir ++ "/exec/" ++ tempExecName ++ ".inputs"

  let cleanup : IO ()
      cleanup = do
        when (isNothing mirrorOf) $ removeFileIfExists tempIdrPath
        removeFileIfExists tempIpkgPath
        _ <- system $ "cd " ++ projectDir ++ " && " ++ runtimeBuildDirCleanup rbd
        removeFileIfExists dumppathsPath
        removeFileIfExists pathHitsPath

  let runnerSource = generateTempRunner tempModName chunkTestModules
  written <- writeFileIfDifferent tempIdrPath runnerSource
  Right () <- pure written
    | Left _ => pure []

  let allModules = nub (tempModName :: chunkTestModules)
  -- NUMERATOR only: --dumppathshits (lightweight hit recording). The denominator
  -- (--dumppaths-json path enumeration) already comes from the chunked static
  -- path, and emitting it here too would re-instrument every module = the heavy
  -- compile that OOMs a many-module package (EtherClaw ~108 modules). Recording
  -- hits is cheap; enumerating paths is what's expensive.
  let opts = "--dumppathshits " ++ pathHitsPath
  let ipkgContent = generateTempIpkgWithOpts tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just opts) (Just tempBuildDir)
  Right () <- writeFile tempIpkgPath ipkgContent
    | Left _ => do removeFileIfExists tempIdrPath; pure []

  Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
    | Left _ => do removeFileIfExists tempIdrPath; removeFileIfExists tempIpkgPath; pure []

  -- REUSE THE EXECUTABLE when nothing it is compiled from has changed. Measured
  -- 2026-09-29 on luci pkgs/Luci (186 modules), persistent dir warm and NO source
  -- change: the build still took 144 s, of which ~119 s was Chez compiling the
  -- 6.7 MB whole-program .ss — Idris re-runs codegen on every --build, and a warm
  -- TTC cache cannot shorten that part. The digest covers every input of that
  -- program (runtimeInputsDigestCmd), so a reuse is the same program.
  inputsNow <- case rbd of
    PersistentRuntimeDir _ => do
      compiler <- resolveIdris2Override
      let digestOut = "/tmp/idris2cov-inputs-" ++ uid ++ ".txt"
      _ <- system ("cd " ++ projectDir ++ " && ( "
                   ++ buildPrelude compiler ++ "; "
                   ++ runtimeInputsDigestCmd sourcedir tempIpkgName (sourcedir ++ "/" ++ tempModName ++ ".idr") "\"$APP\""
                   ++ " ) > " ++ digestOut ++ " 2>/dev/null")
      r <- readFile digestOut
      removeFileIfExists digestOut
      pure (either (const "") trim r)
    EphemeralRuntimeDir _ => pure ""
  stored <- readFile inputsFile
  exeThere <- exists (projectDir ++ "/" ++ tempBuildDir ++ "/exec/" ++ tempExecName)
  let reuse = reuseRuntimeExecutable rbd inputsNow (either (const Nothing) Just stored) exeThere
  chezMode <- map resolveChezCompileMode (getEnv "IDRIS2COV_CHEZ_WHOLE_PROGRAM")
  callerChez <- map (\m => m >>= \v => if trim v == "" then Nothing else Just v) (getEnv "CHEZ")
  let absBuildDir = absProjectDir ++ "/" ++ tempBuildDir
  let chezWrapperPath = absBuildDir ++ "/idris2cov-chez.sh"
  let chezModeFile = absBuildDir ++ "/idris2cov-chez-mode.txt"

  -- Time the build alone: it is the part a persistent build dir can shorten (the
  -- slices that follow run every test however the exe was built).
  buildStart <- clockTime Monotonic
  buildResult <- the (IO (Either String ())) $ if reuse then pure (Right ())
                 else do
                   -- a failed or interrupted build must not leave a digest that
                   -- vouches for whatever exe is left behind
                   removeFileIfExists inputsFile
                   -- REQ_COV_UNI_CHEZ_PERDEF_001: the compiler is given the wrapper as its
                   -- Chez for this build only; the caller's CHEZ is put back after it
                   removeFileIfExists chezModeFile
                   wrapped <- case chezMode of
                     ChezWholeProgram => pure False
                     ChezPerDefinition => do
                       _ <- system ("mkdir -p '" ++ absBuildDir ++ "'")
                       w <- writeFile chezWrapperPath (chezPerDefinitionWrapper callerChez chezModeFile)
                       rcx <- system ("chmod +x '" ++ chezWrapperPath ++ "'")
                       pure (either (const False) (const True) w && rcx == 0)
                   when wrapped $ ignore (setEnv "CHEZ" chezWrapperPath True)
                   r <- buildIpkgHolding (map (++ "/build.lock") mirrorOf) False projectDir tempIpkgName
                   when wrapped $ case callerChez of
                     Just v => ignore (setEnv "CHEZ" v True)
                     Nothing => ignore (unsetEnv "CHEZ")
                   recorded <- readFile chezModeFile
                   putStrLn $ "    Runtime chunk " ++ show idx ++ " Chez compile: "
                           ++ (if wrapped then chezCompileModeLine chezMode (either (const Nothing) Just recorded)
                               else case chezMode of
                                      ChezWholeProgram => chezCompileModeLine chezMode Nothing
                                      ChezPerDefinition => "whole-program (the wrapper could not be written)")
                   pure r
  buildEnd <- clockTime Monotonic
  putStrLn $ "    Runtime chunk " ++ show idx ++ " build: "
          ++ show (seconds (timeDifference buildEnd buildStart)) ++ " s in "
          ++ (case rbd of
                PersistentRuntimeDir d => "persistent build dir " ++ d
                EphemeralRuntimeDir d => "fresh build dir " ++ d)
          ++ (if reuse then " (executable reused: inputs digest " ++ substr 0 12 inputsNow ++ " unchanged)"
              else case rbd of
                     PersistentRuntimeDir _ =>
                       if inputsNow == "" then " (rebuilt: inputs digest could not be computed)"
                                          else " (rebuilt: inputs digest " ++ substr 0 12 inputsNow ++ ")"
                     EphemeralRuntimeDir _ => "")
  case buildResult of
    Left err => do
      putStrLn $ "    Runtime chunk " ++ show idx ++ " build failed: " ++ err
      cleanupPackToml packTomlPath createdPackToml
      cleanup
      pure []
    Right () => do
      when (not reuse && inputsNow /= "") $ ignore (writeFile inputsFile (inputsNow ++ "\n"))
      -- Run the built exe in IDRIS2COV_TEST_OFFSET/_LIMIT slices (≈100 tests per
      -- fresh process) instead of one whole-suite invocation. A single process
      -- that runs ALL of EtherClaw's ~1100 tests under path instrumentation grows
      -- unboundedly and gets SIGKILL'd (RUN_EXIT=137) before it can dump hits →
      -- 0 covered. Slicing keeps each run's peak memory bounded and accumulates+
      -- dedups hits across slices. Requires the test module to honour the env
      -- window (runTestSuiteMain does); env-ignoring exes are handled by
      -- runExeSlices' terminator (keeps slice-0 hits).
      hits <- runExeSlices projectDir relExecPath pathHitsPath
      cleanupPackToml packTomlPath createdPackToml
      cleanup
      pure hits

||| Sequentially run runtime path-hits chunks, accumulating hits. Chunks run one
||| at a time (NOT in parallel) so peak memory is one chunk's build+run, not the
||| sum — bounded memory is the entire point. Hits accumulate across chunks.
runRuntimePathHitsChunks : (projectDir : String)
                        -> (sourcedir : String)
                        -> (projectDepends : List String)
                        -> (packTomlContent : String)
                        -> (mirrorOf : Maybe String)
                        -> (chunks : List (List String))
                        -> (idx : Nat)
                        -> (acc : List PathRuntimeHit)
                        -> IO (List PathRuntimeHit)
runRuntimePathHitsChunks _ _ _ _ _ [] _ acc = pure acc
runRuntimePathHitsChunks projectDir sourcedir deps packTomlContent mirrorOf (mods :: rest) idx acc = do
  putStrLn $ "    Runtime path-hits chunk " ++ show idx ++ " (" ++ show (length mods) ++ " test modules)..."
  hits <- runRuntimePathHitsChunk projectDir sourcedir deps packTomlContent mods idx mirrorOf
  runRuntimePathHitsChunks projectDir sourcedir deps packTomlContent mirrorOf rest (idx + 1) (hits ++ acc)

||| Build and run test modules with forked Idris2 path instrumentation enabled.
||| Returns static dumppaths JSON plus runtime path hits from the executed test binary.
|||
||| For large test suites (> runtimeChunkTestModuleCeiling test modules) the
||| runtime hits are collected in sequential per-chunk processes to keep peak
||| memory bounded (the 8GB-host OOM fix), while the denominator JSON comes from
||| the already-chunked static path (runStaticDumppathsJson). Small suites keep
||| the original single whole-suite build+run.
export
runTestsWithPathCoverageArtifacts : (projectDir : String)
                                 -> (projectModules : List String)
                                 -> (testModules : List String)
                                 -> (timeout : Nat)
                                 -> IO (Either String (String, List PathRuntimeHit))
runTestsWithPathCoverageArtifacts projectDir projectModules testModules timeout =
  case testModules of
    [] => pure $ Left "No test modules specified"
    _ =>
      -- Chunk when EITHER the test-module count OR the PROJECT-module count is
      -- large. A package like EtherClaw has few test modules (1) but many project
      -- modules (~108): building all of them with --dumppaths-json in ONE process
      -- OOM-kills the COMPILER (exit 137) before any test runs. The whole-suite
      -- path is only safe for genuinely small packages on both axes.
      if length testModules > runtimeChunkTestModuleCeiling
           || length projectModules > runtimeWholeModuleCeiling
        then runChunkedPathCoverage projectDir projectModules testModules
        else runWholePathCoverage projectDir projectModules testModules timeout
  where
    ||| Large-package path: denominator from the chunked static path (groups of 8
    ||| modules — bounds COMPILER memory), runtime hits from sequential per-test-
    ||| chunk exes (bounds RUN memory). OOM-safe on both axes.
    runChunkedPathCoverage : String -> List String -> List String -> IO (Either String (String, List PathRuntimeHit))
    runChunkedPathCoverage projectDir projectModules testModules = do
      -- One of the TWO entry points that must start the labelled aggregate empty.
      resetLabelledHits
      putStrLn $ "    Large package (" ++ show (length testModules)
              ++ " test / " ++ show (length projectModules)
              ++ " project modules); chunking path coverage to bound memory..."
      projectDepends <- readProjectDepends projectDir
      sourcedir <- readProjectSourcedir projectDir
      projectPackToml <- readProjectPackToml projectDir
      let packTomlContent = generateTempPackToml projectPackToml

      -- Denominator: the full static dumppaths JSON over the project ipkg. This
      -- path is already chunked internally (runStaticDumppathsJsonChunks) so it
      -- never builds the whole package in one process.
      Just projectIpkgPath <- findProjectIpkgPath projectDir
        | Nothing => pure $ Left "Chunked path coverage: no project ipkg found for static denominator"
      -- REQ_COV_PARTS_STORE_001: held from the static build to the last chunk; the
      -- chunks compile and link against the store's TTCs.
      store <- openPartsStore projectIpkgPath
      denomResult <- runStaticDumppathsJsonWith store projectIpkgPath
      case denomResult of
        Left err => do
          closePartsStore store
          pure $ Left $ "Chunked path coverage: static denominator failed: " ++ err
        Right denomJson => do
          -- Numerator: runtime path hits, collected one test-module chunk per
          -- process so peak memory stays bounded.
          let chunks = chunkList runtimeChunkSize testModules
          mirror : Maybe (String, String) <- case store of
            Nothing => pure Nothing
            Just u => do
              complete <- exists (u.storeRoot ++ "/complete")
              linked <- exists (projectDir ++ "/" ++ u.buildDir ++ "/src")
              pure (if complete && linked then Just (u.buildDir ++ "/src", u.storeRoot) else Nothing)
          hits <- runRuntimePathHitsChunks projectDir (maybe sourcedir fst mirror) projectDepends packTomlContent
                                           (map snd mirror) chunks 0 []
          closePartsStore store
          pure $ Right (denomJson, hits)

    ||| The original whole-suite single build+run, kept for small suites where the
    ||| memory cost is negligible and one clean process is simplest.
    runWholePathCoverage : String -> List String -> List String -> Nat -> IO (Either String (String, List PathRuntimeHit))
    runWholePathCoverage projectDir projectModules testModules timeout = do
      -- The OTHER entry point. Missing here, a whole-target run would inherit the
      -- previous run's hits (numerator too large, passes every bar); missing in the
      -- chunked one, only the last chunk would survive (numerator too small, which
      -- looks exactly like the defect being repaired).
      resetLabelledHits
      putStrLn "    Preparing path coverage runner..."
      projectDepends <- readProjectDepends projectDir
      putStrLn $ "    Project dependencies: " ++ show projectDepends
      sourcedir <- readProjectSourcedir projectDir
      putStrLn $ "    Project sourcedir: " ++ sourcedir

      uid <- getUniqueId
      putStrLn $ "    Path coverage runner id: " ++ uid
      let tempModName = "TempPathRunner_" ++ uid
      let tempExecName = "temp-paths-" ++ uid
      let tempIdrPath = projectDir ++ "/" ++ sourcedir ++ "/" ++ tempModName ++ ".idr"
      let tempIpkgPath = projectDir ++ "/" ++ tempExecName ++ ".ipkg"
      let tempIpkgName = tempExecName ++ ".ipkg"
      let tempBuildDir = ".idris2-coverage-build-" ++ uid
      let packTomlPath = projectDir ++ "/pack.toml"
      projectPackToml <- readProjectPackToml projectDir
      let packTomlContent = generateTempPackToml projectPackToml
      -- Install the project's needed local deps into the forked compiler so the
      -- direct --dumppaths-json build resolves them (fork ignores pack.toml).
      installNeededDepsIntoFork projectDir projectDepends packTomlContent
      let dumppathsPath = "/tmp/idris2_dumppaths_runtime_" ++ uid ++ ".json"
      let pathHitsPath = "/tmp/idris2_pathhits_runtime_" ++ uid ++ ".txt"
      let relExecPath = "./" ++ tempBuildDir ++ "/exec/" ++ tempExecName

      let runnerSource = generateTempRunner tempModName testModules
      putStrLn $ "    Writing temp path runner: " ++ tempIdrPath
      Right () <- writeFile tempIdrPath runnerSource
        | Left err => pure $ Left $ "Failed to write temp runner: " ++ show err

      let allModules = nub (tempModName :: (projectModules ++ testModules))
      let opts = "--dumppaths-json " ++ dumppathsPath ++ " --dumppathshits " ++ pathHitsPath
      let ipkgContent = generateTempIpkgWithOpts tempExecName tempModName allModules tempExecName projectDepends sourcedir (Just opts) (Just tempBuildDir)
      putStrLn $ "    Writing temp path ipkg: " ++ tempIpkgPath
      Right () <- writeFile tempIpkgPath ipkgContent
        | Left err => do
            removeFileIfExists tempIdrPath
            pure $ Left $ "Failed to write temp ipkg: " ++ show err

      putStrLn "    Ensuring path coverage pack.toml..."
      Right createdPackToml <- writePackTomlIfMissing packTomlPath packTomlContent
        | Left err => do
            removeFileIfExists tempIdrPath
            removeFileIfExists tempIpkgPath
            pure $ Left err

      putStrLn "    Building temp path coverage runner..."
      buildResult <- buildIpkgWithClean False projectDir tempIpkgName
      case buildResult of
        Left err => do
          removeFileIfExists tempIdrPath
          removeFileIfExists tempIpkgPath
          cleanupPackToml packTomlPath createdPackToml
          _ <- system $ "cd " ++ projectDir ++ " && rm -rf " ++ tempBuildDir
          removeFileIfExists dumppathsPath
          removeFileIfExists pathHitsPath
          pure $ Left $ "Build with path instrumentation failed: " ++ err
        Right () => do
          Right dumppathsContent <- readFile dumppathsPath
            | Left err => do
                removeFileIfExists tempIdrPath
                removeFileIfExists tempIpkgPath
                cleanupPackToml packTomlPath createdPackToml
                _ <- system $ "cd " ++ projectDir ++ " && rm -rf " ++ tempBuildDir
                removeFileIfExists dumppathsPath
                removeFileIfExists pathHitsPath
                pure $ Left $ "Failed to read dumppaths JSON: " ++ show err

          -- Run the exe in intra-module offset/limit slices (each a fresh process)
          -- so a single huge test module never executes in one OOM-prone process.
          -- Modules using Idris2.TestSuite.Runner honour the env and chunk for
          -- real; others run everything on slice 0 and the loop stops. Hits
          -- accumulate across slices (keyed by stable path id → concat-safe).
          hits <- runExeSlices projectDir relExecPath pathHitsPath

          removeFileIfExists tempIdrPath
          removeFileIfExists tempIpkgPath
          cleanupPackToml packTomlPath createdPackToml
          _ <- system $ "cd " ++ projectDir ++ " && rm -rf " ++ tempBuildDir
          removeFileIfExists dumppathsPath
          removeFileIfExists pathHitsPath

          pure $ Right (dumppathsContent, hits)

-- =============================================================================
-- `idris2-cov paths --artifacts-only`
-- =============================================================================

||| The refusal for `--artifacts-only` without `--emit-artifacts`: with no
||| directory nothing would be written and nothing reported, and an exit 0 with
||| no output reads as "measured, empty". Nothing when the flags agree.
|||
||| The flag is OFF by default because the report it skips has readers: lazy
||| pipes it into `.lazy-cov-artifacts/cov.log`, and luci reads that file back
||| (BuildFromThread `measureGapSets`, `extractPathsDenominator`) and so does
||| luci's scripts/ci/phase4-direct-deps.sh.
export
artifactsOnlyRefusal : (artifactsOnly : Bool) -> (emitDir : Maybe String) -> Maybe String
artifactsOnlyRefusal True Nothing =
  Just "Error: --artifacts-only needs --emit-artifacts <dir> (otherwise nothing is written and nothing reported)"
artifactsOnlyRefusal True (Just _) = Nothing
artifactsOnlyRefusal False _ = Nothing

||| What `--artifacts-only` prints in place of the report, so the skip is said.
export
artifactsOnlyNotice : (emitDir : String) -> String
artifactsOnlyNotice dir =
  "artifacts written to " ++ dir
    ++ "; this process's own analysis and report skipped (--artifacts-only)"
