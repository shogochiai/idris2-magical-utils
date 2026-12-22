||| REQ_COV_PARTS_STORE_001: keep the path entries and the instrumented TTCs of a
||| large package BY MODULE, in one directory per machine, so a measurement compiles
||| the modules whose content changed and not the whole package.
|||
||| Why. Measured 2026-12-22 on luci pkgs/Luci (309 modules, 4 cores): one step4 of a
||| one-line change took 51.6 min and 31.6 of them were the compile of all modules.
||| One request measures that package at least three times (baseline, per-spec gate,
||| final gate), each time from nothing: the compiler writes a module's entries only
||| when it compiles the module, so a build that loads a .ttc says nothing about it.
|||
||| How the entries are told apart without changing the compiler. It prints
||| `k/N: Building M` to its standard output before a module and appends the module's
||| entries to `<json>.parts` after it. `<json>.parts` is a symbolic link to the file
||| the standard output goes to (line buffered, append mode; the link's directory is
||| read-only, because the compiler removes `<json>.parts` when it starts). So the log
||| holds a header, then the entries of that module, then the next header.
|||
||| Why the mirror. The compiler rebuilds by file time, and a new worktree has new
||| times on every file. The sources are copied into the store only where the CONTENT
||| differs, so file times in the store mean content, for every worktree.
|||
||| WHAT IS NOT LOCAL TO A MODULE. An entry's `effect_boundary` is computed over the
||| call graph, across modules. A module that is not recompiled keeps the boundary it
||| had. When a recompiled module changes the boundary of a function it already had
||| (or its foreign declarations), every transitive importer is recompiled too.
|||
||| WHAT IT NEVER DOES. It never returns a universe with a module missing: the set and
||| order of modules are computed from the import graph, checked against the numbers
||| the compiler printed, and anything that does not fit empties the store and builds
||| everything.
module Coverage.PartsStore

import Data.List
import Data.List1
import Data.Maybe
import Data.SortedMap
import Data.SortedSet
import Data.String
import System
import System.File
import Coverage.StaticParts

%default covering

-- =============================================================================
-- The build log
-- =============================================================================

public export
data LogLine = ModuleHeader Nat Nat String | PathEntry | OtherLine

export
Eq LogLine where
  ModuleHeader a b c == ModuleHeader x y z = a == x && b == y && c == z
  PathEntry == PathEntry = True
  OtherLine == OtherLine = True
  _ == _ = False

||| How an entry starts in the compiler's own spelling (Compiler.Common jsonObject).
export
entryPrefix : String
entryPrefix = "{ \"function_name\": \""

||| `  3/309: Building A.B (src/A/B.idr)` is a header; an entry is a line that starts
||| like one; a warning, its source excerpt or a blank line is neither.
export
total
classifyLogLine : String -> LogLine
classifyLogLine line =
  if isPrefixOf entryPrefix line then PathEntry
  else let t = ltrim line
           (num, rest) = span isDigit t in
       if num == "" || not (isPrefixOf "/" rest) then OtherLine
       else let (tot, rest') = span isDigit (substr 1 (length rest) rest) in
            if not (isPrefixOf ": Building " rest') then OtherLine
            else let m = fst (span (\c => not (isSpace c)) (substr 11 (length rest') rest')) in
                 case (parsePositive {a = Nat} num, parsePositive {a = Nat} tot) of
                   (Just k, Just n) => if m == "" then OtherLine else ModuleHeader k n m
                   _ => OtherLine

||| One module the compiler built in this process: position, count, name.
public export
record BuiltModule where
  constructor MkBuiltModule
  position : Nat
  count    : Nat
  name     : String

export
Eq BuiltModule where
  a == b = a.position == b.position && a.count == b.count && a.name == b.name

export
Show BuiltModule where
  show b = show b.position ++ "/" ++ show b.count ++ " " ++ b.name

-- =============================================================================
-- Effect boundaries
-- =============================================================================

||| What a boundary tag means to the reader of the universe (applyBoundary): the four
||| recognised tags are one class; "no boundary" is one; every other tag stands for
||| itself. A caller's tag is the first tag that is not "no boundary" among its
||| callees, so callers can change class only when a key changes.
export
total
boundaryKey : String -> String
boundaryKey "PureComputation" = "pure"
boundaryKey "ProcessSpawn"    = "external"
boundaryKey "NetworkOutcall"  = "external"
boundaryKey "CanisterCall"    = "external"
boundaryKey "FileSystemIO"    = "external"
boundaryKey other             = other

||| (function name, boundary key) of an entry, read from its first two fields. An
||| entry that does not start that way gets a key no other entry shares by accident.
export
entryBoundary : String -> (String, String)
entryBoundary entry =
  let cs = unpack (substr (length entryPrefix) 4000 entry)
      (name, rest) = break (== '"') cs
      field = unpack "\", \"effect_boundary\": \"" in
  if isPrefixOf field rest
     then (pack name, boundaryKey (pack (fst (break (== '"') (drop (length field) rest)))))
     else (pack name, "unread:" ++ pack (take 40 rest))

public export
BoundaryMap : Type
BoundaryMap = SortedMap String (List String)

export
addBoundary : (String, String) -> BoundaryMap -> BoundaryMap
addBoundary (n, k) m = insert n (k :: fromMaybe [] (lookup n m)) m

||| Names present in both maps whose boundary is no longer the same. Several
||| functions can share a display name; as long as all of them have one and the same
||| key before and after, their number does not matter, otherwise it does.
export
changedBoundaries : (old, new : BoundaryMap) -> List String
changedBoundaries old new = mapMaybe check (SortedMap.toList old)
  where
    same : List String -> List String -> Bool
    same a b = let ua = nub (sort a); ub = nub (sort b) in
               case (ua, ub) of
                 ([x], [y]) => x == y
                 _ => sort a == sort b
    check : (String, List String) -> Maybe String
    check (n, ks) = case lookup n new of
                      Nothing => Nothing
                      Just ks' => if same ks ks' then Nothing else Just n

-- =============================================================================
-- The import graph and the compiler's build order
-- =============================================================================

||| The modules a source file imports, in source order. Reading stops at the first
||| line that is neither blank, a comment, the module line nor an import, so an
||| `import` inside a string further down is not one.
export
importsOf : (source : String) -> List String
importsOf source = go False (lines source)
  where
    word : String -> String
    word s = fst (span (\c => isAlphaNum c || c == '.' || c == '_' || c == '\'') s)
    imported : String -> String
    imported l =
      let r = ltrim (substr 7 (length l) l) in
      if isPrefixOf "public " r then word (ltrim (substr 7 (length r) r)) else word r
    go : Bool -> List String -> List String
    go _ [] = []
    go True (l :: ls) = go (not (isInfixOf "-}" l)) ls
    go False (l :: ls) =
      let t = trim l in
      if t == "" || isPrefixOf "--" t || isPrefixOf "|||" t || isPrefixOf "module " t
           || t == "module" then go False ls
      else if isPrefixOf "{-" t then go (not (isInfixOf "-}" t)) ls
      else if isPrefixOf "import " t then imported t :: go False ls
      else []

||| module name -> project modules it imports, in source order
public export
ImportGraph : Type
ImportGraph = SortedMap String (List String)

||| Keep only imports of modules the package itself has a source for.
export
importGraph : List (String, String) -> ImportGraph
importGraph files =
  let own = SortedSet.fromList (map fst files) in
  SortedMap.fromList (map (\(m, src) => (m, filter (\i => contains i own) (importsOf src))) files)

||| The order in which `idris2 --build` compiles a package (Idris.ModTree): each
||| listed module contributes its imports depth first and then itself, a listed
||| module already reached contributes nothing, and the LAST contribution comes
||| first, repeats dropped.
export
buildOrder : (listed : List String) -> ImportGraph -> List String
buildOrder listed graph = dropLater empty (contributions [] empty listed)
  where
    mutual
      visit : String -> (SortedSet String, List String) -> (SortedSet String, List String)
      visit m (seen, rev) =
        if contains m seen then (seen, rev)
        else let (seen', rev') = visitAll (fromMaybe [] (lookup m graph)) (insert m seen, rev)
             in (seen', m :: rev')
      visitAll : List String -> (SortedSet String, List String) -> (SortedSet String, List String)
      visitAll [] st = st
      visitAll (m :: ms) st = visitAll ms (visit m st)
    contributions : List (List String) -> SortedSet String -> List String -> List String
    contributions acc _ [] = concat acc
    contributions acc done (f :: fs) =
      if contains f done then contributions acc done fs
      else let ms = reverse (snd (visit f (empty, []))) in
           contributions (ms :: acc) (foldl (flip insert) done ms) fs
    dropLater : SortedSet String -> List String -> List String
    dropLater _ [] = []
    dropLater seen (m :: ms) = if contains m seen then dropLater seen ms
                               else m :: dropLater (insert m seen) ms

||| Every module that reaches one of `targets` through imports, the targets excluded
||| unless one reaches another.
export
transitiveImporters : ImportGraph -> (targets : List String) -> List String
transitiveImporters graph targets = go [] targets empty
  where
    reverseEdges : SortedMap String (List String)
    reverseEdges = foldl (\acc, (m, is) =>
                            foldl (\a, i => insert i (m :: fromMaybe [] (lookup i a)) a) acc is)
                         empty (SortedMap.toList graph)
    go : List String -> List String -> SortedSet String -> List String
    go out [] _ = reverse out
    go out (t :: ts) seen =
      let ups = filter (\u => not (contains u seen)) (fromMaybe [] (lookup t reverseEdges)) in
      go (reverse ups ++ out) (ts ++ ups) (foldl (flip insert) seen ups)

||| Does the order computed from the imports agree with what the compiler printed?
export
orderAgrees : (order : List String) -> (built : List BuiltModule) -> Either String ()
orderAgrees order built = go built
  where
    n : Nat
    n = length order
    byPos : SortedMap Nat String
    byPos = SortedMap.fromList (zip (if n == 0 then [] else [1 .. n]) order)
    go : List BuiltModule -> Either String ()
    go [] = Right ()
    go (b :: bs) =
      if b.count /= n
         then Left ("the compiler counts " ++ show b.count ++ " modules, the imports give " ++ show n)
      else case lookup b.position byPos of
             Just m => if m == b.name then go bs
                       else Left ("position " ++ show b.position ++ " is " ++ b.name
                                  ++ " for the compiler and " ++ m ++ " by the imports")
             Nothing => Left ("position " ++ show b.position ++ " does not exist")

-- =============================================================================
-- Full or incremental
-- =============================================================================

public export
data StorePlan = FullBuild String | Incremental

export
Eq StorePlan where
  FullBuild a == FullBuild b = a == b
  Incremental == Incremental = True
  _ == _ = False

||| Everything outside the sources that an entry or a TTC depends on, one line each
||| (compiler image, dependencies, every installed package). No difference:
||| incremental. Any difference, or nothing stored, or a stamp that names no compiler
||| or no prelude (it could not be computed): everything is built again, and the first
||| differing line is named.
export
total
storePlan : (now : String) -> (stored : Maybe String) -> StorePlan
storePlan now stored =
  let clean : String -> List String
      clean s = filter (/= "") (map trim (lines s))
      nowL = clean now
      has : String -> Bool
      has p = any (isPrefixOf p) nowL in
  if not (has "compiler " && has "package prelude")
     then FullBuild "the inputs outside the sources could not be read"
  else case (nowL, map clean stored) of
    (_, Nothing) => FullBuild "the store is new"
    (_, Just []) => FullBuild "the store is new"
    (ls, Just old) =>
      if ls == old then Incremental
      else FullBuild ("changed outside the sources: "
                      ++ fromMaybe "an entry is gone" (find (\l => not (elem l old)) ls))

||| May the store stay as it is after an incremental build ended with `rc`? Yes when
||| the compiler was killed, and when it reported an error in a source for the first
||| time over these sources: starting from nothing would compile the whole package only
||| to print the same error. The same sources failing a second time may be the store's
||| fault, as may a failure without a compile error or in an unexpected order: those
||| start from nothing.
export
total
keepAfterFailure : (rc : Int) -> (compileError, failedBefore, orderOk : Bool) -> Bool
keepAfterFailure rc compileError failedBefore orderOk =
  orderOk && (rc == 137 || (compileError && not failedBefore))

||| Where the store is. IDRIS2COV_PARTS_STORE must be an absolute path of plain
||| characters; anything else means no store (a slow run, never a write elsewhere).
export
total
storeRootFor : (envValue : Maybe String) -> (pkgKey : String) -> Maybe String
storeRootFor envValue pkgKey =
  case map trim envValue of
    Nothing => Nothing
    Just v => if isPrefixOf "/" v && v /= "/" && not (isInfixOf ".." v)
                   && all plain (unpack v) && pkgKey /= "" && persistentRuntimeDirOk pkgKey
                 then Just (v ++ "/" ++ pkgKey)
                 else Nothing
  where
    plain : Char -> Bool
    plain c = isAlphaNum c || c == '/' || c == '.' || c == '_' || c == '-'

-- =============================================================================
-- Shell steps (the text is pure, so tests can read it)
-- =============================================================================

||| Take the store for the process that runs this command (`system` starts the shell,
||| so the shell's parent is the measuring process). rc 0: taken; 1: another live
||| process has it; 3: this machine lacks a tool or /proc. The owner is named by pid
||| AND start time, so a pid used again by another process does not keep the store
||| locked; an orphaned compile that still holds the build lock does. Reading the owner,
||| removing a dead one and writing the new one happen under one flock: without it, two
||| processes that both saw a dead owner could each remove the other's fresh lock.
export
total
lockCmd : (root : String) -> String
lockCmd root =
  "for t in flock stdbuf cmp comm sha256sum readlink; do command -v $t >/dev/null 2>&1 || { echo \"no $t\"; exit 3; }; done; "
    ++ "st() { sed 's/.*) //' \"/proc/$1/stat\" 2>/dev/null | cut -d' ' -f20; }; "
    ++ "me=\"$PPID $(st $PPID)\"; [ -n \"$(st $PPID)\" ] || { echo 'no /proc'; exit 3; }; "
    ++ "mkdir -p '" ++ root ++ "' || exit 4; L='" ++ root ++ "/lock'; "
    ++ "exec 8> '" ++ root ++ "/lock.guard' && flock -w 30 8 || { echo 'the lock guard is busy'; exit 1; }; "
    ++ "if ! mkdir \"$L\" 2>/dev/null; then read -r p t < \"$L/owner\" 2>/dev/null || true; "
    ++ "if [ -n \"$p\" ] && [ \"$p $t\" != \"$me\" ] && [ \"$(st \"$p\")\" = \"$t\" ]; then echo \"process $p has it\"; exit 1; fi; "
    ++ "rm -rf \"$L\"; mkdir \"$L\" 2>/dev/null || { echo 'taken meanwhile'; exit 1; }; fi; "
    ++ "echo \"$me\" > \"$L/owner\"; "
    ++ "flock -n '" ++ root ++ "/build.lock' true 8>&- || { rm -rf \"$L\"; echo 'a compile still runs in it'; exit 1; }"

export
total
unlockCmd : (root : String) -> String
unlockCmd root = "rm -rf '" ++ root ++ "/lock'"

||| Find what the compiler really is: `$v` its version (it names the commit), `$so` its
||| image, `$dirs` the directories it searches for packages, in its order. The command
||| given is usually a wrapper of a few lines that starts a compiler elsewhere (the
||| installer's `idris2-fork`, a source tree's shim, pack's launcher): its own text does
||| not change when that compiler is replaced, and it may set the package path itself.
||| So the compiler is asked. An empty `$so` means one of the three is not known.
export
total
compilerIdentityCmd : (compiler : String) -> String
compilerIdentityCmd compiler =
  "b=\"$(command -v " ++ compiler ++ " || echo " ++ compiler ++ ")\"; "
    ++ "r=\"$(readlink -f \"$b\")\"; n=\"$(basename \"$r\")\"; "
    ++ "v=\"$(\"$b\" --version 2>/dev/null | head -1)\"; "
    ++ "dirs=\"$(\"$b\" --paths 2>/dev/null | sed -n 's/^+ Package Search Paths *:: *\\[\\(.*\\)\\] *$/\\1/p' | tr -d '\"' | tr ',' ' ')\"; "
    ++ "so=\"$(dirname \"$r\")/${n}_app/$n.so\"; "
    ++ "[ -f \"$so\" ] || so=\"$(dirname \"$(\"$b\" --libdir 2>/dev/null | head -1)\")/bin/idris2_app/idris2.so\"; "
    ++ "[ -f \"$so\" ] && [ -n \"$v\" ] && [ -n \"$dirs\" ] || so=''; "

||| One line per input outside the sources. A package is named by its place in the
||| search order and its last path part and digested by content, so the same install at
||| another path is the same input and another copy found first is not. A package that
||| cannot be read gives a line that is never the same twice, and a compiler that
||| cannot be found gives no line: both end in a full build.
export
total
stampCmd : (compiler : String) -> (depends : List String) -> String
stampCmd compiler depends =
  "set -o pipefail 2>/dev/null; echo 'store-format 2'; echo 'depends " ++ joinBy "," depends ++ "'; "
    ++ compilerIdentityCmd compiler
    ++ "[ -n \"$so\" ] && echo \"compiler $v $(sha256sum < \"$so\")\"; "
    ++ "i=0; for p in $dirs; do [ -d \"$p\" ] || continue; i=$((i+1)); for q in \"$p\"/*/; do [ -d \"$q\" ] || continue; "
    ++ "echo \"package $(basename \"$q\") $i $( (cd \"$q\" && find . -name '*.ttc' -type f | LC_ALL=C sort | xargs -r sha256sum | sha256sum) || echo \"unreadable $$ $(date +%s)\")\"; "
    ++ "done; done"

||| Empty the store except its lock.
export
total
emptyCmd : (root : String) -> String
emptyCmd root =
  "R='" ++ root ++ "'; chmod -R u+w \"$R/iso\" 2>/dev/null; "
    ++ "rm -rf \"$R/ttc\" \"$R/parts\" \"$R/new\" \"$R/iso\" \"$R/stamp\" \"$R/complete\" \"$R/log\" \"$R/foreign\" \"$R/failed\"; "
    ++ "mkdir -p \"$R/src\" \"$R/ttc\" \"$R/parts\""

||| Generated runners are not sources of the package.
total
listSources : String
listSources =
  "find . -name '*.idr' -type f ! -name 'TempPathRunner*' ! -name 'TempStaticDumppaths*' | sed 's|^[.]/||' | LC_ALL=C sort"

||| Bring the mirror to the content of `sourceDir`: copy what differs (new file time),
||| remove what is gone together with its TTC and entries. `changed` and `removed` list
||| this step; `foreign` collects modules whose foreign declarations changed until a
||| build has dealt with them. `failed` (the last build ended in a compile error) goes
||| as soon as a source differs. A TTC without entries is dropped, so that module is
||| compiled again: entries and TTCs are only ever trusted in pairs.
export
total
syncCmd : (sourceDir : String) -> (root : String) -> String
syncCmd sourceDir root =
  "set -e; R='" ++ root ++ "'; SRC='" ++ sourceDir ++ "'; "
    ++ "mkdir -p \"$R/src\" \"$R/ttc\" \"$R/parts\"; rm -f \"$R/complete\"; touch \"$R/foreign\"; "
    ++ "(cd \"$SRC\" && " ++ listSources ++ ") > \"$R/now\"; "
    ++ "(cd \"$R/src\" && " ++ listSources ++ ") > \"$R/have\"; "
    ++ "[ -s \"$R/now\" ]; : > \"$R/changed\"; "
    ++ "LC_ALL=C comm -23 \"$R/have\" \"$R/now\" > \"$R/removed\"; "
    ++ "while IFS= read -r f; do b=\"${f%.idr}\"; m=\"$(printf %s \"$b\" | tr / .)\"; "
    ++ "rm -f \"$R/src/$f\" \"$R/parts/$m.parts\" \"$R\"/ttc/*/\"$b\".ttc \"$R\"/ttc/*/\"$b\".ttm; done < \"$R/removed\"; "
    ++ "while IFS= read -r f; do if ! cmp -s \"$SRC/$f\" \"$R/src/$f\"; then "
    ++ "if [ -f \"$R/src/$f\" ] && [ \"$(grep -A3 '%foreign' \"$R/src/$f\")\" != \"$(grep -A3 '%foreign' \"$SRC/$f\")\" ]; "
    ++ "then echo \"$f\" >> \"$R/foreign\"; fi; "
    ++ "mkdir -p \"$(dirname \"$R/src/$f\")\"; cp \"$SRC/$f\" \"$R/copy.tmp\"; mv -f \"$R/copy.tmp\" \"$R/src/$f\"; "
    ++ "echo \"$f\" >> \"$R/changed\"; fi; done < \"$R/now\"; "
    ++ "if [ -s \"$R/changed\" ] || [ -s \"$R/removed\" ]; then rm -f \"$R/failed\"; fi; "
    ++ "for d in \"$R\"/ttc/*/; do [ -d \"$d\" ] || continue; (cd \"$d\" && find . -name '*.ttc' -type f ! -name 'TempPathRunner*' | sed 's|^[.]/||') "
    ++ "| while IFS= read -r t; do b=\"${t%.ttc}\"; m=\"$(printf %s \"$b\" | tr / .)\"; "
    ++ "[ -f \"$R/parts/$m.parts\" ] || rm -f \"$d$b.ttc\" \"$d$b.ttm\"; done; done"

||| The worktree's build dir: a real directory (so it is ignored like any build dir)
||| holding links to the store's TTCs and sources; `exec/` stays the worktree's own.
export
total
linkCmd : (absBuildDir : String) -> (root : String) -> String
linkCmd absBuildDir root =
  "B='" ++ absBuildDir ++ "'; [ -L \"$B\" ] && rm -f \"$B\"; mkdir -p \"$B\" && rm -rf \"$B/ttc\" \"$B/src\" && "
    ++ "ln -s '" ++ root ++ "/ttc' \"$B/ttc\" && ln -s '" ++ root ++ "/src' \"$B/src\""

||| Take the links out of a build dir (the store behind them stays).
export
total
unlinkCmd : (absBuildDir : String) -> String
unlinkCmd absBuildDir =
  "for l in ttc src; do [ -L '" ++ absBuildDir ++ "'/$l ] && rm -f '" ++ absBuildDir ++ "'/$l; done; true"

||| The log and the link to it. The compiler removes `<json>.parts` when it starts and
||| carries on when it cannot; the read-only directory is what keeps the link.
export
total
storePrepareCmd : (root : String) -> String
storePrepareCmd root =
  "R='" ++ root ++ "'; chmod u+w \"$R/iso\" 2>/dev/null; rm -rf \"$R/iso\"; mkdir -p \"$R/iso\" && "
    ++ ": > \"$R/log\" && ln -s \"$R/log\" \"$R/iso/x.json.parts\" && chmod a-w \"$R/iso\""

||| The build whose log holds the entries module by module. The prelude sets $APP. A
||| compile that outlives its caller keeps `build.lock`, and with it the store.
export
total
storeBuildCmd : (prelude, absProjectDir, ipkgName, root : String) -> String
storeBuildCmd prelude absProjectDir ipkgName root =
  prelude ++ " && cd " ++ absProjectDir
    ++ " && flock -n '" ++ root ++ "/build.lock' stdbuf -oL \"$APP\" --dumppaths-json '" ++ root ++ "/iso/x.json'"
    ++ " --build " ++ ipkgName ++ " >> '" ++ root ++ "/log' 2>&1"

||| The TTC of one module, whatever TTC version directory it is in.
export
total
dropTtcCmd : (root : String) -> (modName : String) -> String
dropTtcCmd root m =
  let b = pack (map (\c => if c == '.' then '/' else c) (unpack m)) in
  "rm -f '" ++ root ++ "'/ttc/*/'" ++ b ++ "'.ttc '" ++ root ++ "'/ttc/*/'" ++ b ++ "'.ttm"

export
total
moduleSourcePath : String -> String
moduleSourcePath m = pack (map (\c => if c == '.' then '/' else c) (unpack m)) ++ ".idr"

export
total
sourcePathModule : String -> String
sourcePathModule p =
  let b = if isSuffixOf ".idr" p then substr 0 (minus (length p) 4) p else p in
  pack (map (\c => if c == '/' then '.' else c) (unpack b))

-- =============================================================================
-- IO
-- =============================================================================

||| Feed every line of a file to `step`, without holding the file.
export
foldFileLines : (path : String) -> (step : st -> String -> IO (Either String st)) -> st
             -> IO (Either String st)
foldFileLines path step st0 = do
  Right h <- openFile path Read
    | Left err => pure (Left ("cannot read " ++ path ++ ": " ++ show err))
  r <- loop h st0
  closeFile h
  pure r
  where
    loop : File -> st -> IO (Either String st)
    loop h st = do
      eof <- fEOF h
      if eof
         then pure (Right st)
         else do
           Right l <- fGetLine h
             | Left err => pure (Left ("reading " ++ path ++ ": " ++ show err))
           if l == ""
              then loop h st
              else do
                r <- step st l
                case r of
                  Left e => pure (Left e)
                  Right st' => loop h st'

record SplitState where
  constructor MkSplitState
  current  : Maybe File
  builtRev : List BuiltModule
  orphans  : Nat
  entries  : Nat

||| Write the entries of every module of the log to `<root>/new/<module>.parts`.
||| Left when an entry has no module (the log was not line buffered) or the same
||| module appears twice.
splitLog : (root : String) -> IO (Either String (List BuiltModule, Nat))
splitLog root = do
  _ <- system ("rm -rf '" ++ root ++ "/new' && mkdir -p '" ++ root ++ "/new'")
  r <- foldFileLines (root ++ "/log") step (MkSplitState Nothing [] 0 0)
  case r of
    Left e => pure (Left e)
    Right st => do
      closeCurrent st
      pure (if st.orphans > 0
               then Left (show st.orphans ++ " entries came before any module line")
               else Right (reverse st.builtRev, st.entries))
  where
    closeCurrent : SplitState -> IO ()
    closeCurrent st = maybe (pure ()) closeFile st.current
    step : SplitState -> String -> IO (Either String SplitState)
    step st l = case classifyLogLine l of
      OtherLine => pure (Right st)
      PathEntry => case st.current of
        Nothing => pure (Right ({ orphans $= S } st))
        Just h => do
          Right () <- fPutStr h l
            | Left err => pure (Left ("writing an entry: " ++ show err))
          pure (Right ({ entries $= S } st))
      ModuleHeader k n m =>
        if any (\b => b.name == m) st.builtRev
           then pure (Left ("module " ++ m ++ " was built twice in one process"))
           else do
             closeCurrent st
             Right h <- openFile (root ++ "/new/" ++ m ++ ".parts") WriteTruncate
               | Left err => pure (Left ("cannot write the entries of " ++ m ++ ": " ++ show err))
             pure (Right ({ current := Just h, builtRev $= (MkBuiltModule k n m ::) } st))

boundariesOfFile : String -> IO BoundaryMap
boundariesOfFile path = do
  r <- foldFileLines path (\m, l => pure (Right (addBoundary (entryBoundary l) m))) empty
  pure (either (const empty) id r)

||| The package's import graph, read from the mirror.
export
readImportGraph : (root : String) -> IO (Either String ImportGraph)
readImportGraph root = do
  Right now <- readFile (root ++ "/now")
    | Left err => pure (Left ("no source list: " ++ show err))
  files <- traverse one (filter (/= "") (lines now))
  pure (map importGraph (sequence files))
  where
    one : String -> IO (Either String (String, String))
    one f = do
      r <- readFile (root ++ "/src/" ++ f)
      pure (case r of
              Left err => Left ("cannot read " ++ f ++ ": " ++ show err)
              Right c => Right (sourcePathModule f, c))

public export
record Absorbed where
  constructor MkAbsorbed
  built    : List BuiltModule
  entries  : Nat
  ||| functions whose boundary is not what the unbuilt importers saw
  boundary : List String
  ||| importers whose mirror source was touched: the next build compiles them
  touched  : List String

||| Move the modules of the last build log into the store. `finished` False (the build
||| failed or was killed): the last module may be incomplete, so its new entries are
||| not taken and its TTC goes; its old entries stay, because the boundary comparison
||| at its next compile needs them. Importers are touched BEFORE the entries move, so
||| a kill in between repeats this step instead of losing it.
export
absorbLog : (root : String) -> (finished : Bool) -> ImportGraph -> IO (Either String Absorbed)
absorbLog root finished graph = do
  split <- splitLog root
  case split of
    Left e => pure (Left e)
    Right (built, entries) => do
      let nBuilt = length built
      let whole : List BuiltModule = if finished then built else take (minus nBuilt 1) built
      let suspect : List BuiltModule = if finished then [] else drop (minus nBuilt 1) built
      changes <- traverse changesOf whole
      foreignR <- readFile (root ++ "/foreign")
      let foreignMods = map sourcePathModule (filter (/= "") (lines (either (const "") id foreignR)))
      let boundary = concatMap snd changes
      let moved = nub (map fst (filter (not . null . snd) changes) ++ foreignMods)
      let builtNames = SortedSet.fromList (map name whole)
      let touched = filter (\m => not (contains m builtNames)) (nub (transitiveImporters graph moved))
      traverse_ (\m => system ("touch '" ++ root ++ "/src/" ++ moduleSourcePath m ++ "'")) touched
      traverse_ (\b => system (dropTtcCmd root b.name)) suspect
      traverse_ (\b => system ("mv -f '" ++ root ++ "/new/" ++ b.name ++ ".parts' '" ++ root ++ "/parts/'")) whole
      _ <- system ("rm -rf '" ++ root ++ "/new'; mv -f '" ++ root ++ "/log' '" ++ root ++ "/log.last'"
                   ++ (if finished then "; rm -f '" ++ root ++ "/foreign'" else ""))
      pure (Right (MkAbsorbed whole entries boundary touched))
  where
    changesOf : BuiltModule -> IO (String, List String)
    changesOf b = do
      had <- exists (root ++ "/parts/" ++ b.name ++ ".parts")
      if not had
         then pure (b.name, [])
         else do
           old <- boundariesOfFile (root ++ "/parts/" ++ b.name ++ ".parts")
           new <- boundariesOfFile (root ++ "/new/" ++ b.name ++ ".parts")
           pure (b.name, changedBoundaries old new)
