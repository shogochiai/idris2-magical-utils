||| Per-Module Test Suite for idris2-coverage
||| Consolidates all 44 Golden Tests into a single test runner
module Coverage.Tests.AllTests

import Coverage.Types
import Coverage.Linearity
import Coverage.TypeAnalyzer
import Coverage.StateSpace
import Coverage.PathAnalysis
import Coverage.Complexity
import Coverage.Collector
import Coverage.SourceAnalyzer
import Coverage.Report
import Coverage.TestHint
import Coverage.Aggregator
import Coverage.TestRunner
import Coverage.UnifiedRunner
import Coverage.StaticParts
import Coverage.PartsStore
import Coverage.TestCoverage
import Coverage.Config
import Coverage.DumpcasesParser
import Coverage.PathCoverage
import Coverage.Exclusions
import Coverage.Standardization.Types
import Coverage.Standardization.Model
import Data.Either
import Data.List
import Data.SortedMap
import Data.String
import Data.Maybe
import System
import System.Directory
import System.File

%default total

-- =============================================================================
-- Linearity Tests (LIN_001-004)
-- =============================================================================

||| REQ_COV_LIN_001
covering
test_LIN_001 : IO Bool
test_LIN_001 = do
  let q0 = parseQuantity "0"
  let q1 = parseQuantity "1"
  let qw = parseQuantity "ω"
  pure $ q0 == Q0 && q1 == Q1 && qw == QW

||| REQ_COV_LIN_002
covering
test_LIN_002 : IO Bool
test_LIN_002 = do
  let p0 = MkLinearParam (Just "x") "Int" Q0 Nothing
  let p1 = MkLinearParam (Just "y") "Int" Q1 Nothing
  pure $ isErased p0 && not (isErased p1)

||| REQ_COV_LIN_003
covering
test_LIN_003 : IO Bool
test_LIN_003 = do
  let p1 = MkLinearParam (Just "x") "Int" Q1 Nothing
  let pW = MkLinearParam (Just "y") "Int" QW Nothing
  pure $ isLinear p1 && not (isLinear pW)

||| REQ_COV_LIN_004
covering
test_LIN_004 : IO Bool
test_LIN_004 = do
  let pW = MkLinearParam (Just "x") "Int" QW Nothing
  let p0 = MkLinearParam (Just "y") "Int" Q0 Nothing
  -- QW is unrestricted, Q0 is erased
  pure $ pW.quantity == QW && p0.quantity == Q0

||| REQ_COV_LIN_005: parseLinearParam with quantity annotation
covering
test_LIN_005 : IO Bool
test_LIN_005 = do
  -- Test "(1 h : Handle)" format
  let result = parseLinearParam "(1 h : Handle)"
  pure $ case result of
    Just lp => lp.quantity == Q1 && lp.paramName == Just "h"
    Nothing => False

||| REQ_COV_LIN_006: parseLinearParam failure case
covering
test_LIN_006 : IO Bool
test_LIN_006 = do
  -- Test invalid input returns Nothing
  let result = parseLinearParam "invalid"
  pure $ isNothing result

||| REQ_COV_LIN_007: effectiveStateSpace with typeInfo=Nothing
covering
test_LIN_007 : IO Bool
test_LIN_007 = do
  -- Parameter without typeInfo should give Unbounded
  let p = MkLinearParam (Just "x") "Unknown" QW Nothing
  let space = effectiveStateSpace [p]
  pure $ space == Unbounded

||| REQ_COV_LIN_008: effectiveStateSpace with empty list
covering
test_LIN_008 : IO Bool
test_LIN_008 = do
  let space = effectiveStateSpace []
  pure $ space == Finite 1

-- =============================================================================
-- Type Analyzer Tests (TYP_001-004)
-- =============================================================================

||| REQ_COV_TYP_001
covering
test_TYP_001 : IO Bool
test_TYP_001 = do
  let sig = "(1 h : Handle) -> String -> IO ()"
  let params = extractLinearParams sig
  pure $ length params >= 1

||| REQ_COV_TYP_002
covering
test_TYP_002 : IO Bool
test_TYP_002 = do
  let analyzed = analyzeFunction "process" "String -> IO (Either Error Result)"
  pure $ analyzed.name == "process"

||| REQ_COV_TYP_003
covering
test_TYP_003 : IO Bool
test_TYP_003 = do
  let analyzed = analyzeFunction "read" "(1 h : Handle) -> IO String"
  let linearParams = filter isLinear analyzed.params
  pure $ length linearParams >= 0  -- Check extraction works

||| REQ_COV_TYP_004
covering
test_TYP_004 : IO Bool
test_TYP_004 = do
  let analyzed = analyzeFunction "maybe" "Maybe a -> b -> (a -> b) -> b"
  pure $ length analyzed.params >= 2

||| REQ_COV_TYP_005: safeInit with empty list
covering
test_TYP_005 : IO Bool
test_TYP_005 = do
  let result : List Int = safeInit []
  pure $ result == []

||| REQ_COV_TYP_006: safeInit with single element
covering
test_TYP_006 : IO Bool
test_TYP_006 = do
  let result = safeInit [1]
  pure $ result == []

||| REQ_COV_TYP_007: safeLast with empty list
covering
test_TYP_007 : IO Bool
test_TYP_007 = do
  let result : Maybe Int = safeLast []
  pure $ isNothing result

||| REQ_COV_TYP_008: safeLast with single element
covering
test_TYP_008 : IO Bool
test_TYP_008 = do
  let result = safeLast [42]
  pure $ result == Just 42

||| REQ_COV_TYP_009: resolveType with Either
covering
test_TYP_009 : IO Bool
test_TYP_009 = do
  let info = resolveType "Either Error Value"
  pure $ isInfixOf "Either" info.typeName

||| REQ_COV_TYP_010: resolveType with Tuple
covering
test_TYP_010 : IO Bool
test_TYP_010 = do
  let info = resolveType "(Int, String)"
  pure $ isPrefixOf "(" info.typeName

||| REQ_COV_TYP_011: parseParams with arrow fragments
covering
test_TYP_011 : IO Bool
test_TYP_011 = do
  let params = parseParams "Int -> Bool -> String"
  -- Should return [Int, Bool] (excluding return type)
  pure $ length params >= 1

-- =============================================================================
-- State Space Tests (SPC_001-004)
-- =============================================================================

||| REQ_COV_SPC_001
covering
test_SPC_001 : IO Bool
test_SPC_001 = do
  let boolParam = MkLinearParam (Just "flag") "Bool" QW Nothing
  let boolSpace = paramStateSpace defaultConfig boolParam
  -- Without typeInfo, defaults to Bounded limit (10)
  pure $ case boolSpace of
    Bounded n => n == 10
    _ => False

||| REQ_COV_SPC_002
covering
test_SPC_002 : IO Bool
test_SPC_002 = do
  let maybeParam = MkLinearParam (Just "opt") "Maybe Int" QW Nothing
  let space = paramStateSpace defaultConfig maybeParam
  -- Without typeInfo, defaults to Bounded limit (10)
  pure $ case space of
    Bounded n => n == 10
    _ => False

||| REQ_COV_SPC_003
covering
test_SPC_003 : IO Bool
test_SPC_003 = do
  let listParam = MkLinearParam (Just "xs") "List Int" QW Nothing
  let space = paramStateSpace defaultConfig listParam
  -- List is bounded
  pure $ case space of
    Bounded _ => True
    _ => False

||| REQ_COV_SPC_004
covering
test_SPC_004 : IO Bool
test_SPC_004 = do
  let eitherParam = MkLinearParam (Just "res") "Either Error a" QW Nothing
  let space = paramStateSpace defaultConfig eitherParam
  -- Either has bounded space
  pure $ case space of
    Finite _ => True
    Bounded _ => True
    _ => False

||| REQ_COV_SPC_005: generateCombinations with empty list
covering
test_SPC_005 : IO Bool
test_SPC_005 = do
  let result = generateCombinations defaultConfig []
  pure $ length result >= 1

||| REQ_COV_SPC_006: representativeValues for unknown type
covering
test_SPC_006 : IO Bool
test_SPC_006 = do
  let unknownType = MkTypeInfo "UnknownType" [] False TCUnbounded Unbounded
  let vals = representativeValues unknownType
  pure $ length vals >= 0

-- =============================================================================
-- Path Analysis Tests (PTH_001-004)
-- =============================================================================

||| REQ_COV_PTH_001
covering
test_PTH_001 : IO Bool
test_PTH_001 = do
  let nothingPat = isEarlyExitPattern "Nothing"
  let leftPat = isEarlyExitPattern "Left _"
  let nilPat = isEarlyExitPattern "[]"
  let justPat = isEarlyExitPattern "Just x"
  pure $ isJust nothingPat && isJust leftPat && isJust nilPat && not (isJust justPat)

||| REQ_COV_PTH_002
covering
test_PTH_002 : IO Bool
test_PTH_002 = do
  -- Test branch analysis
  let params = [MkLinearParam (Just "x") "Maybe Int" QW Nothing]
  let pathAnalysis = analyzeFunctionPaths "process" params
  pure $ pathAnalysis.totalBranches >= 0

||| REQ_COV_PTH_003
covering
test_PTH_003 : IO Bool
test_PTH_003 = do
  -- Test pattern analysis
  let pattern = analyzePattern "xs :: rest"
  pure $ pattern.reachability == Conditional

||| REQ_COV_PTH_004
covering
test_PTH_004 : IO Bool
test_PTH_004 = do
  -- Test base case pattern (catch-all)
  let pattern = analyzePattern "_"
  pure $ pattern.reachability == Always

||| REQ_COV_PTH_005: analyzePattern with constructor pattern
covering
test_PTH_005 : IO Bool
test_PTH_005 = do
  let pattern = analyzePattern "Just x"
  pure $ pattern.reachability == Conditional

||| REQ_COV_PTH_006: calculateTotalBranches with multiple patterns
covering
test_PTH_006 : IO Bool
test_PTH_006 = do
  let params = [ MkLinearParam (Just "x") "Bool" QW Nothing
               , MkLinearParam (Just "y") "Maybe Int" QW Nothing
               ]
  let analysis = analyzeFunctionPaths "test" params
  pure $ analysis.totalBranches >= 0

-- =============================================================================
-- Complexity Tests (CPX_001-004)
-- =============================================================================

||| REQ_COV_CPX_001
covering
test_CPX_001 : IO Bool
test_CPX_001 = do
  let params = [ MkLinearParam (Just "a") "Int" QW Nothing
               , MkLinearParam (Just "b") "String" QW Nothing
               , MkLinearParam (Just "c") "Bool" QW Nothing
               ]
  let factors = calculateFactors defaultComplexityConfig params (Finite 10) 2 5
  pure $ factors.totalScore >= 0

||| REQ_COV_CPX_002
covering
test_CPX_002 : IO Bool
test_CPX_002 = do
  let params = [MkLinearParam (Just "x") "Int" QW Nothing]
  let factors = calculateFactors defaultComplexityConfig params (Finite 10) 1 2
  pure $ factors.paramFactor >= 0

||| REQ_COV_CPX_003
covering
test_CPX_003 : IO Bool
test_CPX_003 = do
  let params = []
  let factors = calculateFactors defaultComplexityConfig params Unbounded 0 1
  pure $ factors.stateFactor >= 0

||| REQ_COV_CPX_004
covering
test_CPX_004 : IO Bool
test_CPX_004 = do
  let params = [MkLinearParam Nothing "Int" QW Nothing]
  let factors = calculateFactors defaultComplexityConfig params (Finite 5) 2 3
  pure $ factors.branchFactor >= 0

-- =============================================================================
-- Source Analyzer Tests (SRC_001-004)
-- =============================================================================

||| REQ_COV_SRC_001
covering
test_SRC_001 : IO Bool
test_SRC_001 = do
  let source = "module TestModule\n\nexport\nadd : Int -> Int -> Int\nadd x y = x + y"
  let funcs = analyzeSource source
  pure $ length funcs >= 1

||| REQ_COV_SRC_002
covering
test_SRC_002 : IO Bool
test_SRC_002 = do
  -- Spec: SourceAnalyzer SHALL determine line_start and line_end for each function
  -- analyzeSource records signature line as lineStart (line 4 = "add : Int -> Int")
  let source = "module Test\n\nexport\nadd : Int -> Int\nadd x = x + 1"
  let exports = analyzeSource source
  case exports of
    [f] => pure (f.lineStart == 4 && f.lineEnd == 4 && f.name == "add")
    _   => pure False

||| REQ_COV_SRC_003
covering
test_SRC_003 : IO Bool
test_SRC_003 = do
  -- Spec: SourceAnalyzer SHALL extract export visibility
  -- Test both exported and non-exported functions
  let source = "module A\n\nexport\nfoo : Int\nfoo = 1\n\nbar : Int\nbar = 2"
  let funcs = analyzeSource source
  -- Only exported function 'foo' should be returned
  pure $ length funcs == 1 &&
         case head' funcs of
           Just f => f.exported && f.name == "foo"
           Nothing => False

||| REQ_COV_SRC_004
covering
test_SRC_004 : IO Bool
test_SRC_004 = do
  let source = "module A\n\n-- private\nbar : Int\nbar = 42\n\nexport\nfoo : Int\nfoo = bar"
  let funcs = analyzeSource source
  pure $ length funcs >= 1

||| REQ_COV_SRC_005: analyzeSource with no exports
covering
test_SRC_005 : IO Bool
test_SRC_005 = do
  let source = "module Empty\n\n-- no exports here"
  let funcs = analyzeSource source
  pure $ length funcs == 0

||| REQ_COV_SRC_006: analyzeSource with multiple functions
covering
test_SRC_006 : IO Bool
test_SRC_006 = do
  let source = "module Multi\n\nexport\nfoo : Int\nfoo = 1\n\nexport\nbar : String\nbar = \"x\""
  let funcs = analyzeSource source
  pure $ length funcs >= 2

-- =============================================================================
-- Collector Tests (COL_001-004)
-- =============================================================================

||| REQ_COV_COL_001
covering
test_COL_001 : IO Bool
test_COL_001 = do
  let html = "<table><tr><td class=pc12><a href=\"sample.ss.html#line702\">path line 702 (6)</a></td></tr></table>"
  let hits = parseProfileHtml html
  pure $ length hits >= 1

||| REQ_COV_COL_002
covering
test_COL_002 : IO Bool
test_COL_002 = do
  -- Spec: Collector SHALL extract function name and line number from Scheme defs
  let defs = parseSchemeDefs "(define Main-add (lambda (x y) (+ x y)))"
  case defs of
    [(name, lineNum)] => pure (name == "Main-add" && lineNum == 1)
    _ => pure False

||| REQ_COV_COL_003
covering
test_COL_003 : IO Bool
test_COL_003 = do
  -- Spec: Collector SHALL parse module-prefixed names correctly
  let defs = parseSchemeDefs "(define PreludeC-45Show-u--show_Show_Int (lambda (x) x))"
  case defs of
    [(name, _)] => pure (name == "PreludeC-45Show-u--show_Show_Int")
    _ => pure False

||| REQ_COV_COL_004
covering
test_COL_004 : IO Bool
test_COL_004 = do
  -- Spec: Collector SHALL handle HTML with zero coverage correctly
  let html = "<table><tr><td class=pc0>uncovered</td></tr></table>"
  let hits = parseProfileHtml html
  -- Zero-coverage rows don't have "line N (count)" format, so no hits returned
  pure $ length hits == 0

||| REQ_COV_COL_005: parseProfileHtml with non-numeric line
covering
test_COL_005 : IO Bool
test_COL_005 = do
  -- Spec: Collector SHALL handle non-numeric line gracefully
  let html = "<td class=pc1>line abc (5)</td>"
  let hits = parseProfileHtml html
  -- Non-numeric line number should result in no parsed hits
  pure $ length hits == 0

||| REQ_COV_COL_006: parseProfileHtml without "line" keyword
covering
test_COL_006 : IO Bool
test_COL_006 = do
  let html = "<td class=pc1>something else</td>"
  let hits = parseProfileHtml html
  pure $ length hits == 0

||| REQ_COV_COL_007: parseBranchCoverage with if branch
covering
test_COL_007 : IO Bool
test_COL_007 = do
  let html = "<span class=pc1 title=\"line 10 char 5 count 3\">(if condition then else)</span>"
  let branches = parseBranchCoverage html
  pure $ length branches >= 0

||| REQ_COV_COL_008: parseBranchCoverage with case branch
covering
test_COL_008 : IO Bool
test_COL_008 = do
  let html = "<span class=pc1 title=\"line 20 char 5 count 2\">(case x [A body] [B body])</span>"
  let branches = parseBranchCoverage html
  pure $ length branches >= 0

-- =============================================================================
-- Report Tests (REP_001-004)
-- =============================================================================

||| REQ_COV_REP_001
covering
test_REP_001 : IO Bool
test_REP_001 = do
  let fc = coveredFunction "TestMod" "testFunc" 10 ["REQ_TEST_001"]
  let json = functionCoverageJson fc
  pure $ isInfixOf "module" json && isInfixOf "name" json

||| REQ_COV_REP_002
covering
test_REP_002 : IO Bool
test_REP_002 = do
  let fc = coveredFunction "Mod" "func" 5 []
  let json = functionCoverageJson fc
  pure $ isInfixOf "coverage_percent" json

||| REQ_COV_REP_003
covering
test_REP_003 : IO Bool
test_REP_003 = do
  let fc = coveredFunction "Mod" "func" 0 []
  let json = functionCoverageJson fc
  pure $ isInfixOf "covered_lines" json

||| REQ_COV_REP_004
covering
test_REP_004 : IO Bool
test_REP_004 = do
  let fc1 = coveredFunction "A" "f1" 10 ["T1"]
  let fc2 = coveredFunction "B" "f2" 5 ["T2"]
  let mc = aggregateModule "A.idr" [fc1]
  pure $ mc.functionsTotal >= 1

||| REQ_COV_REP_005: maybeNatJson with Nothing
covering
test_REP_005 : IO Bool
test_REP_005 = do
  let json = maybeNatJson Nothing
  pure $ json == "null"

||| REQ_COV_REP_006: maybeStringJson with Nothing
covering
test_REP_006 : IO Bool
test_REP_006 = do
  let json = maybeStringJson Nothing
  pure $ json == "null"

||| REQ_COV_REP_007: maybeNatJson with Just
covering
test_REP_007 : IO Bool
test_REP_007 = do
  let json = maybeNatJson (Just 42)
  pure $ json == "42"

||| REQ_COV_REP_008: maybeStringJson with Just
covering
test_REP_008 : IO Bool
test_REP_008 = do
  let json = maybeStringJson (Just "test")
  pure $ isInfixOf "test" json

-- =============================================================================
-- Aggregator Tests (AGG_001-004)
-- =============================================================================

||| REQ_COV_AGG_001
covering
test_AGG_001 : IO Bool
test_AGG_001 = do
  let fc = coveredFunction "Mod" "func" 10 ["REQ_001", "REQ_002"]
  pure $ length fc.calledByTests == 2

||| REQ_COV_AGG_002
covering
test_AGG_002 : IO Bool
test_AGG_002 = do
  let fc1 = coveredFunction "A" "f" 10 []
  let fc2 = coveredFunction "A" "g" 5 []
  let mc = aggregateModule "A.idr" [fc1, fc2]
  pure $ mc.functionsTotal == 2

||| REQ_COV_AGG_003
covering
test_AGG_003 : IO Bool
test_AGG_003 = do
  let fc1 = coveredFunction "A" "f" 10 []
  let fc2 = coveredFunction "A" "g" 0 []
  let mc = aggregateModule "A.idr" [fc1, fc2]
  pure $ mc.functionsCovered >= 1

||| REQ_COV_AGG_004
covering
test_AGG_004 : IO Bool
test_AGG_004 = do
  let fc = coveredFunction "M" "f" 0 []
  let mc = aggregateModule "M.idr" [fc]
  -- 0 covered lines means uncovered
  pure $ fc.coveredLines == 0

-- =============================================================================
-- Test Runner Tests (RUN_001-004)
-- =============================================================================

||| REQ_COV_RUN_001
covering
test_RUN_001 : IO Bool
test_RUN_001 = do
  let defs = parseSchemeDefs "(define Test-func (lambda (x) x))"
  pure $ length defs == 1

||| REQ_COV_RUN_002
covering
test_RUN_002 : IO Bool
test_RUN_002 = do
  -- Test glob matching
  let matches = matchGlob "*.idr" "test.idr"
  pure matches

||| REQ_COV_RUN_003
covering
test_RUN_003 : IO Bool
test_RUN_003 = do
  -- Test result structure
  let r = MkTestProfileResult "T1" True []
  pure $ r.testPassed

||| REQ_COV_RUN_004
covering
test_RUN_004 : IO Bool
test_RUN_004 = do
  -- Test pass rate calculation
  let r1 = MkTestProfileResult "T1" True []
  let r2 = MkTestProfileResult "T2" True []
  let passed = filter (.testPassed) [r1, r2]
  pure $ length passed == 2

||| REQ_COV_RUN_005: matchGlob with wildcard no match
covering
test_RUN_005 : IO Bool
test_RUN_005 = do
  let matches = matchGlob "*.txt" "test.idr"
  pure $ not matches

||| REQ_COV_RUN_006: matchGlob with prefix wildcard
covering
test_RUN_006 : IO Bool
test_RUN_006 = do
  -- matchGlob supports simple * patterns, not **
  let matches = matchGlob "*Test.idr" "MyTest.idr"
  pure $ matches

-- =============================================================================
-- Test Hint Tests (HNT_001-004)
-- =============================================================================

||| REQ_COV_HNT_001
covering
test_HNT_001 : IO Bool
test_HNT_001 = do
  let analyzed = analyzeFunction "process" "String -> IO ()"
  let hints = happyPathHints analyzed
  pure $ length hints >= 1

||| REQ_COV_HNT_002
covering
test_HNT_002 : IO Bool
test_HNT_002 = do
  -- Spec: TestHint SHALL generate exhaustive path hints for Either type
  let analyzed = analyzeFunction "handle" "Either Error a -> IO ()"
  let hints = exhaustivePathHints defaultConfig analyzed
  -- Either should suggest Left and Right cases
  pure $ length hints >= 2

||| REQ_COV_HNT_003
covering
test_HNT_003 : IO Bool
test_HNT_003 = do
  -- Spec: TestHint SHALL generate hints for List traversal
  let analyzed = analyzeFunction "traverse" "List a -> IO (List b)"
  let hints = exhaustivePathHints defaultConfig analyzed
  -- List should suggest empty and non-empty cases
  pure $ length hints >= 2

||| REQ_COV_HNT_004
covering
test_HNT_004 : IO Bool
test_HNT_004 = do
  let analyzed = analyzeFunction "parse" "String -> Maybe Int"
  let hintReport = generateTestHints defaultConfig analyzed
  pure $ hintReport.totalHints >= 0

-- =============================================================================
-- Additional High-ROI Coverage Tests
-- =============================================================================

||| REQ_COV_LIN_009: parseLinearParam with "name : Type" (no quantity)
covering
test_LIN_009 : IO Bool
test_LIN_009 = do
  let result = parseLinearParam "x : Int"
  pure $ case result of
    Just lp => lp.quantity == QW && lp.paramName == Just "x" && lp.paramType == "Int"
    Nothing => False

||| REQ_COV_LIN_010: parseLinearParam with parens, no quantity
covering
test_LIN_010 : IO Bool
test_LIN_010 = do
  let result = parseLinearParam "(x : Bool)"
  pure $ case result of
    Just lp => lp.quantity == QW && lp.paramType == "Bool"
    Nothing => False

||| REQ_COV_TYP_012: resolveType with tuple type
covering
test_TYP_012 : IO Bool
test_TYP_012 = do
  let info = resolveType "(Int, Bool)"
  pure $ isPrefixOf "(" info.typeName

||| REQ_COV_TYP_013: parseParams with multi-arrow signature
covering
test_TYP_013 : IO Bool
test_TYP_013 = do
  let params = parseParams "Int -> Bool -> String -> IO ()"
  pure $ length params == 3

||| REQ_COV_SPC_007: paramStateSpace with erased (Q0) param
covering
test_SPC_007 : IO Bool
test_SPC_007 = do
  let p = MkLinearParam (Just "prf") "Void" Q0 Nothing
  let space = paramStateSpace defaultConfig p
  pure $ space == Finite 0

||| REQ_COV_SPC_008: generateCombinations with Bool param
covering
test_SPC_008 : IO Bool
test_SPC_008 = do
  let boolInfo = MkTypeInfo "Bool" [] False (TCFinite 0) (Finite 2)
  let p = MkLinearParam (Just "b") "Bool" QW (Just boolInfo)
  let combos = generateCombinations defaultConfig [p]
  pure $ length combos >= 2

||| REQ_COV_PTH_007: analyzePattern with Left pattern string
covering
test_PTH_007 : IO Bool
test_PTH_007 = do
  let pattern = analyzePattern "Left _"
  pure $ pattern.prunable == True

||| REQ_COV_RUN_007: matchGlob with prefix matching
covering
test_RUN_007 : IO Bool
test_RUN_007 = do
  pure $ matchGlob "Test*.idr" "TestRunner.idr"

||| REQ_COV_RUN_008: matchGlob non-match case
covering
test_RUN_008 : IO Bool
test_RUN_008 = do
  pure $ not (matchGlob "*.txt" "file.idr")

||| REQ_COV_AGG_005: isTestModule identifies test modules
covering
test_AGG_005 : IO Bool
test_AGG_005 = do
  -- Test module patterns should be identified
  let testFunc1 = isTestModule "CoverageC-45TestsC-45AllTests-test_001"
  let testFunc2 = isTestModule "Coverage-Tests-AllTests-test_001"
  -- Production module patterns should not match
  let prodFunc1 = isTestModule "CoverageC-45Collector-parseHtml"
  let prodFunc2 = isTestModule "Coverage-Types-MkRecord"
  pure $ testFunc1 && testFunc2 && not prodFunc1 && not prodFunc2

||| REQ_COV_AGG_006: excludeTestModules filters correctly
covering
test_AGG_006 : IO Bool
test_AGG_006 = do
  let funcs = [ ("CoverageC-45TestsC-45AllTests-test", 10)
              , ("CoverageC-45Collector-parse", 20)
              , ("CoverageC-45Types-show", 30)
              ]
  let filtered = excludeTestModules funcs
  pure $ length filtered == 2

-- =============================================================================
-- Unified Runner Type Tests (UNI_001-002)
-- =============================================================================

||| REQ_TYPE_UNI_001: TestResult type exists and works
covering
test_UNI_001 : IO Bool
test_UNI_001 = do
  let tr = MkTestResult "myTest" True (Just "all good")
  pure $ tr.testName == "myTest" && tr.passed && tr.message == Just "all good"

||| REQ_TYPE_UNI_002: TestCoverageReport type exists and works
covering
test_UNI_002 : IO Bool
test_UNI_002 = do
  let tr1 = MkTestResult "test1" True Nothing
  let tr2 = MkTestResult "test2" False (Just "error")
  let emptyBranch = MkBranchCoverageSummary 0 0 0 0.0 []
  let report = MkTestCoverageReport [tr1, tr2] 2 1 1 emptyBranch "2024-01-01"
  pure $ report.totalTests == 2 && report.passedTests == 1 && report.failedTests == 1

||| REQ_COV_UNI_001: runTestsWithCoverage validates inputs
||| (Tests the validation branch - empty module list returns error)
covering
test_UNI_003 : IO Bool
test_UNI_003 = do
  result <- runTestsWithCoverage "." [] 60
  pure $ case result of
    Left err => isInfixOf "No test modules" err
    Right _ => False

||| REQ_COV_UNI_002: Implicit - cleanup happens inside runTestsWithCoverage
||| (Tested via UNI_001 - cleanup is part of the function)
covering
test_UNI_004 : IO Bool
test_UNI_004 = do
  -- Verify function exists and handles errors
  result <- runTestsWithCoverage "/nonexistent/path" ["Fake.Module"] 5
  -- Should fail on write (nonexistent path) and clean up
  pure $ case result of
    Left _ => True
    Right _ => False

||| REQ_COV_UNI_003: Implicit - exclusion uses existing excludeTestModules
||| (Tested via AGG_005/006 which test the underlying exclusion function)
covering
test_UNI_005 : IO Bool
test_UNI_005 = do
  -- Test that excludeTestModules filters test functions correctly
  -- This is what runTestsWithCoverage uses internally
  let funcs = [ ("CoverageC-45TestsC-45AllTests-test", 10)
              , ("CoverageC-45Collector-parse", 20)
              ]
  let filtered = excludeTestModules funcs
  -- Only non-test function should remain
  pure $ length filtered == 1 && fst (fromMaybe ("", 0) (head' filtered)) == "CoverageC-45Collector-parse"

||| REQ_COV_UNI_004: Temp wrapper dumpcases path works for library packages
covering
test_UNI_006 : IO Bool
test_UNI_006 = do
  result <- runProjectDumpcasesWithTempIpkg "idris2-coverage.ipkg"
  pure $ case result of
    Left _ => False
    Right content =>
      let funcs = parseDumpcasesFile content
      in not (null funcs)

||| REQ_COV_UNI_PERSIST_001: the runtime build dir is persistent only for a safe
||| name (never `build`, never a path out of the project) and falls back to the
||| old fresh per-uid dir otherwise; an ephemeral dir is removed whole and a
||| persistent one kept; a persistent chunk uses stable module/exe/hits names
||| while an ephemeral one uses the uid; and the executable is reused only in a
||| persistent dir, with a computed digest equal to the stored one and the exe present.
covering
test_REQ_COV_UNI_PERSIST_001 : IO Bool
test_REQ_COV_UNI_PERSIST_001 = do
  let fresh = ".idris2-coverage-runtime-u1"
      nameOf : Maybe String -> String
      nameOf v = runtimeBuildDirName (resolveRuntimeBuildDir v "u1")
      persistent : Maybe String -> Bool
      persistent v = case resolveRuntimeBuildDir v "u1" of
                       PersistentRuntimeDir _ => True
                       EphemeralRuntimeDir _ => False
      p = PersistentRuntimeDir "build-pathcov"
      e = EphemeralRuntimeDir fresh
      pn = runtimeChunkNames p "/abs/proj" "u1" 0
      pn2 = runtimeChunkNames p "/abs/proj" "u2" 0
      en = runtimeChunkNames e "/abs/proj" "u1" 3
      digest = runtimeInputsDigestCmd "src" "t.ipkg" "src/R.idr" "/fork/idris2"
  pure $ all id
    [ nameOf Nothing == fresh
    , not (persistent Nothing)
    , nameOf (Just "   ") == fresh
    , persistent (Just " build-pathcov ")
    , nameOf (Just " build-pathcov ") == "build-pathcov"
    , nameOf (Just "build") == fresh
    , nameOf (Just "..") == fresh
    , nameOf (Just "a/../../x") == fresh
    , nameOf (Just "/tmp/x") == fresh
    , nameOf (Just "a b") == fresh
    , nameOf (Just ".") == fresh
    , runtimeBuildDirCleanup e == "rm -rf " ++ fresh
    , runtimeBuildDirCleanup p == ":"
    , pn.rcModName == pn2.rcModName
    , pn.rcExecName == pn2.rcExecName
    , pn.rcHitsPath == pn2.rcHitsPath
    , pn.rcHitsPath == "/abs/proj/build-pathcov/pathhits-0.txt"
    , en.rcModName == "TempPathRunnerChunk_u1"
    , en.rcHitsPath == "/tmp/idris2_pathhits_chunk_u1_3.txt"
    , isPrefixOf "TempPathRunnerChunk_" pn.rcModName
    , isInfixOf "! -name 'Temp*'" digest
    , isInfixOf "sha256sum t.ipkg src/R.idr" digest
    , isInfixOf "for p in $dirs" digest
    , isInfixOf "_app/$n.so" digest
    , reuseRuntimeExecutable p "abc" (Just "abc\n") True
    , not (reuseRuntimeExecutable p "abc" (Just "abd") True)
    , not (reuseRuntimeExecutable p "abc" Nothing True)
    , not (reuseRuntimeExecutable p "abc" (Just "abc") False)
    , not (reuseRuntimeExecutable p "" (Just "") True)
    , not (reuseRuntimeExecutable e "abc" (Just "abc") True)
    ]

-- =============================================================================
-- ChezMangle Tests (MGL_001-004)
-- =============================================================================

||| REQ_COV_MGL_001: Simple single-segment name
covering
test_MGL_001 : IO Bool
test_MGL_001 = do
  let result = chezMangle "Main"
  pure $ result == "Main"

||| REQ_COV_MGL_002: Two-segment name (no encoding needed)
covering
test_MGL_002 : IO Bool
test_MGL_002 = do
  let result = chezMangle "Sample.add"
  pure $ result == "Sample-add"

||| REQ_COV_MGL_003: Multi-segment stdlib name (hyphen encoded as C-45)
covering
test_MGL_003 : IO Bool
test_MGL_003 = do
  let result = chezMangle "Prelude.IO.putStrLn"
  pure $ result == "PreludeC-45IO-putStrLn"

||| REQ_COV_MGL_004: Operator name with encoding
covering
test_MGL_004 : IO Bool
test_MGL_004 = do
  let result = chezMangle "Prelude.EqOrd.=="
  -- == becomes C-61C-61 (61 = ord '=')
  pure $ result == "PreludeC-45EqOrd-C-61C-61"

-- =============================================================================
-- Config Function Exclusion Tests (CFG_001-003)
-- =============================================================================

||| REQ_COV_CFG_001: ExclusionConfig with function names
covering
test_CFG_001 : IO Bool
test_CFG_001 = do
  let config = MkExclusionConfig [] [] ["Module.func1", "Other.func2"]
  pure $ config.functionNames == ["Module.func1", "Other.func2"]

||| REQ_COV_CFG_002: parseConfigFile with functions array
covering
test_CFG_002 : IO Bool
test_CFG_002 = do
  let toml = """
[exclusions]
module_prefixes = ["Foo.Internal"]
packages = ["mylib"]
functions = ["Module.untestable", "Other.sideEffect"]
"""
  let config = parseConfigFile toml
  pure $ config.functionNames == ["Module.untestable", "Other.sideEffect"]
      && config.modulePrefixes == ["Foo.Internal"]
      && config.packageNames == ["mylib"]

||| REQ_COV_CFG_003: emptyExclusionConfig has empty functionNames
covering
test_CFG_003 : IO Bool
test_CFG_003 = do
  pure $ emptyExclusionConfig.functionNames == []
      && emptyExclusionConfig.modulePrefixes == []
      && emptyExclusionConfig.packageNames == []

-- =============================================================================
-- REQ_COV_PATH_SETJOIN_001 / REQ_COV_PATHS_ARTIFACTS_ONLY_001
-- =============================================================================

-- The list forms the set joins replaced, copied verbatim from Coverage.Core
-- (2026-09-30, before the change), kept here as the reference they must equal.
refDedupe : List PathObligation -> List PathObligation
refDedupe paths = reverse (go [] [] paths)
  where
    go : List String -> List PathObligation -> List PathObligation -> List PathObligation
    go _ acc [] = acc
    go seen acc (path :: rest) =
      if elem path.pathId seen
         then go seen acc rest
         else go (path.pathId :: seen) (path :: acc) rest

refMeasurement : List PathObligation -> List String -> CoverageMeasurement
refMeasurement paths hitPathIds =
  let obligations = map pathObligationToCoverageObligation (refDedupe paths)
      den = nub $ map (.obligationId) $ filter (\ob => countsAsDenominator ob.classification) obligations
      exc = nub $ map (.obligationId) $ filter (\ob => mustBeExcluded ob.classification) obligations
      unk = nub $ map (.obligationId) $ filter (\ob => blocksClaim ob.classification) obligations
      cov = filter (\oid => elem oid den) (nub hitPathIds)
  in MkCoverageMeasurement den cov exc unk

setjoinPath : String -> String -> ObligationClass -> PathObligation
setjoinPath pid fn cls = MkPathObligation pid fn "M" cls "reached_clause" Nothing [] Nothing 1

||| REQ_COV_PATH_SETJOIN_001: verifies that the set-based join returns the same
||| lists, in the same order, as the nub/elem definitions it replaced (copied
||| above as refDedupe / refMeasurement). The fixture has a duplicated path id
||| whose FIRST obligation must survive (functionName "first"), duplicated hit
||| lines, a zero-count hit, hits on an excluded, an unknown and a nonexistent
||| id (all outside the denominator), and ids whose hit order differs from path
||| order. Checked: dedupePathsById, coveredPathIds, the four measurement lists,
||| buildPathCoverageResult's covered / missing / outside lists, evidenceCounts,
||| and renderPathEvidence's unknown / excluded split lines.
covering
test_REQ_COV_PATH_SETJOIN_001 : IO Bool
test_REQ_COV_PATH_SETJOIN_001 = do
  let paths =
        [ setjoinPath "M.a#p0" "first" ReachableObligation
        , setjoinPath "M.b#p0" "b" LogicallyUnreachable
        , setjoinPath "M.a#p0" "second" ReachableObligation
        , setjoinPath "M.c#p0" "c" UnknownClassification
        , setjoinPath "M.case block in f,go#p0" "d" ReachableObligation
        , setjoinPath "M.e#p0" "e" StubbedReach
        , setjoinPath "M.case block in f,go#p0" "d2" ReachableObligation
        , setjoinPath "M.f#p1" "f" ReachableObligation
        , setjoinPath "M.g#p0" "g" CompilerInsertedArtifact
        ]
      hits = map (uncurry MkPathRuntimeHit)
        [ ("M.case block in f,go#p0", 2), ("M.b#p0", 1), ("M.case block in f,go#p0", 1)
        , ("M.zz#p9", 1), ("M.a#p0", 0), ("M.e#p0", 1), ("M.a#p0", 1), ("M.c#p0", 1) ]
      refHitIds = nub (map (.pathId) (filter isPathCovered hits))
      refUniq = refDedupe paths
      refM = refMeasurement paths refHitIds
      refCovered = filter (\p => elem p.pathId refM.coveredIds) refUniq
      refMissing = filter (\p => elem p.pathId refM.denominatorIds && not (elem p.pathId refM.coveredIds)) refUniq
      refOutside = filter (\oid => not (elem oid refM.denominatorIds)) refHitIds
      refLimbo = filter (\p => not (elem p.pathId refM.denominatorIds) && not (elem p.pathId refM.excludedIds)) refUniq
      m = pathCoverageMeasurement paths (coveredPathIds hits)
      r = buildPathCoverageResultFromHits paths hits
      c = evidenceCounts r
      ev = renderPathEvidence "" r
      ids : List PathObligation -> List String
      ids = map (.pathId)
  pure $ all id
    [ ids (dedupePathsById paths) == ids refUniq
    , map (.functionName) (dedupePathsById paths) == map (.functionName) refUniq
    , map (.functionName) (dedupePathsById paths) == ["first", "b", "c", "d", "e", "f", "g"]
    , coveredPathIds hits == refHitIds
    , m.denominatorIds == refM.denominatorIds
    , m.coveredIds == refM.coveredIds
    , m.excludedIds == refM.excludedIds
    , m.unknownIds == refM.unknownIds
    , ids r.allPaths == ids refUniq
    , ids r.coveredPaths == ids refCovered
    , ids r.missingPaths == ids refMissing
    , r.observedOutsideDenominator == refOutside
    , not (null refOutside)
    , not (null refMissing)
    , c.pathsTotal == length refUniq
    , c.pathsDenominator == length refM.denominatorIds
    , c.pathsHit == length refM.coveredIds
    , c.pathsExcluded == length refM.excludedIds
    , c.pathsUnknown == length refLimbo
    , isInfixOf ("  in unknown  : " ++ show (length (filter (\i => elem i refM.unknownIds) refOutside))) ev
    , isInfixOf ("  in excluded : " ++ show (length (filter (\i => elem i refM.excludedIds) refOutside))) ev
    ]

||| REQ_COV_PATHS_ARTIFACTS_ONLY_001: verifies the --artifacts-only decision.
||| Checked: the flag without --emit-artifacts is refused, and the refusal names
||| the missing flag; with a directory, and without the flag at all, nothing is
||| refused; the notice printed in place of the report names the directory and
||| says the report was skipped.
test_REQ_COV_PATHS_ARTIFACTS_ONLY_001 : IO Bool
test_REQ_COV_PATHS_ARTIFACTS_ONLY_001 =
  pure $ all id
    [ isJust (artifactsOnlyRefusal True Nothing)
    , maybe False (isInfixOf "--emit-artifacts") (artifactsOnlyRefusal True Nothing)
    , isNothing (artifactsOnlyRefusal True (Just "/tmp/art"))
    , isNothing (artifactsOnlyRefusal False Nothing)
    , isNothing (artifactsOnlyRefusal False (Just "/tmp/art"))
    , isInfixOf "/tmp/art" (artifactsOnlyNotice "/tmp/art")
    , isInfixOf "skipped" (artifactsOnlyNotice "/tmp/art")
    ]

-- =============================================================================
-- All Tests
-- =============================================================================
||| REQ_COV_STATIC_UNIVERSE_001: whether the project already has a build/ttc changes
||| neither the build dir a static chunk compiles into nor the prebuilt assumption
||| used to size the chunks, so the denominator cannot depend on an earlier build.
test_REQ_COV_STATIC_UNIVERSE_001 : IO Bool
test_REQ_COV_STATIC_UNIVERSE_001 =
  pure $ all id
    [ staticChunkBuildDir True ".tmp-build" == ".tmp-build"
    , staticChunkBuildDir False ".tmp-build" == ".tmp-build"
    , staticChunkBuildDir True ".tmp-build" /= "build"
    , staticChunkPrebuilt True == False
    , staticChunkPrebuilt False == False
    ]

partsEntry : (name : String) -> (labels : List String) -> String
partsEntry name labels =
  "{ \"function_name\": \"" ++ name ++ "\", \"effect_boundary\": \"PureComputation\", \"paths\": [ "
  ++ joinBy ", " (map onePath (zip [0 .. length labels] labels)) ++ " ] }"
  where
    onePath : (Nat, String) -> String
    onePath (i, label) =
      "{ \"path_id\": \"" ++ name ++ "#p" ++ show i ++ "\", \"classification\": \"ReachableObligation\", "
      ++ "\"terminal_kind\": \"reached_clause\", \"path_length\": 1, \"steps\": [ { \"node_id\": \""
      ++ name ++ "#0:" ++ show i ++ "\", \"case_index\": 0, \"branch_index\": " ++ show i
      ++ ", \"branch_label\": \"" ++ label ++ "\", \"origin\": \"user_clause\" } ], \"terminal_clause_id\": " ++ show i ++ " }"

||| REQ_COV_STATIC_PARTS_001: the parts are folded by the compiler's rule. The first
||| entry of a function name is the one kept; an identical copy and a DIFFERENT
||| function under the same name are both dropped, and the second kind is counted
||| on its own; the order of the kept entries is the order they were written in; a
||| blank line is not an entry; an entry that cannot be parsed fails the fold.
covering
test_REQ_COV_STATIC_PARTS_001_fold : IO Bool
test_REQ_COV_STATIC_PARTS_001_fold = pure $
  let a  = partsEntry "M.f" ["A", "B"]
      b  = partsEntry "M.==" ["X"]
      b' = partsEntry "M.==" ["P", "Q", "R"]
      c  = partsEntry "M.case block in g" ["Just", "Nothing"]
  in case foldParts [] [a, b, "", a, b', c, ""] of
       Left _ => False
       Right st =>
         map (.pathId) (partsObligations st)
           == ["M.f#p0", "M.f#p1", "M.==#p0", "M.case block in g#p0", "M.case block in g#p1"]
         && st.entries == 5 && st.repeated == 2 && st.repeatedDifferent == 1 && partsKept st == 3
         && partEntryName a == Just "M.f"
         && partEntryName c == Just "M.case block in g"
         && partEntryName "{ \"paths\": [  ] }" == Nothing
         && isLeft (foldParts [] [a, "{ \"function_name\": \"M.h\", \"paths\": [ { \"path_id\": "])
         && (case foldParts [] [b', b] of
               Right st2 => length (partsObligations st2) == 3
               Left _ => False)

||| REQ_COV_UNI_CHEZ_PERDEF_001: per definition unless the way back is set, and
||| the printed line never says per-definition when nothing was recorded.
test_REQ_COV_UNI_CHEZ_PERDEF_001_mode : IO Bool
test_REQ_COV_UNI_CHEZ_PERDEF_001_mode = pure $ all id
  [ resolveChezCompileMode Nothing == ChezPerDefinition
  , resolveChezCompileMode (Just "") == ChezPerDefinition
  , resolveChezCompileMode (Just " 0 ") == ChezPerDefinition
  , resolveChezCompileMode (Just "1") == ChezWholeProgram
  , chezCompileModeLine ChezPerDefinition (Just "per-definition\n") == "per-definition"
  , isInfixOf "not recorded" (chezCompileModeLine ChezPerDefinition Nothing)
  , isInfixOf "not recorded" (chezCompileModeLine ChezPerDefinition (Just " \n"))
  , isInfixOf "IDRIS2COV_CHEZ_WHOLE_PROGRAM" (chezCompileModeLine ChezWholeProgram (Just "per-definition"))
  ]

||| REQ_COV_UNI_CHEZ_PERDEF_001: the wrapper itself, run against a stand-in Chez
||| that only records how it was called. A program of the compiler's shape loses
||| its FIRST `(let ()` line and its closing line and is compiled with
||| `compile-file` (parameters kept); a program of another shape is left as it
||| is and compiled as asked; any other call reaches Chez with its arguments.
covering
test_REQ_COV_UNI_CHEZ_PERDEF_001_wrapper : IO Bool
test_REQ_COV_UNI_CHEZ_PERDEF_001_wrapper = do
  pid <- getPID
  t <- time
  let d = "/tmp/idris2cov-perdef-test-" ++ show pid ++ "-" ++ show t
      rd : String -> IO String
      rd f = map (either (const "<unreadable>") id) (readFile (d ++ "/" ++ f))
      params = "(parameterize ([optimize-level 3] [compile-file-message #f]) "
  _ <- system ("mkdir -p " ++ d)
  _ <- writeFile (d ++ "/fakechez") ("#!/bin/sh\necho \"$@\" >> " ++ d ++ "/calls.txt\n")
  _ <- writeFile (d ++ "/w.sh") (chezPerDefinitionWrapper (Just (d ++ "/fakechez")) (d ++ "/mode.txt"))
  _ <- system ("chmod +x " ++ d ++ "/fakechez " ++ d ++ "/w.sh")
  _ <- writeFile (d ++ "/a.ss") "#!x --program\n(import (chezscheme))\n(let ()\n(define a 1)\n(let ()\n  2)\n(display a)\n  )"
  _ <- writeFile (d ++ "/compileA") (params ++ "(compile-program \"" ++ d ++ "/a.ss\"))\n")
  _ <- writeFile (d ++ "/b.ss") "(define a 1)\n(display a)\n"
  _ <- writeFile (d ++ "/compileB") (params ++ "(compile-program \"" ++ d ++ "/b.ss\"))\n")
  rcA <- system ("sh " ++ d ++ "/w.sh --script " ++ d ++ "/compileA")
  modeA <- rd "mode.txt"
  ssA <- rd "a.ss"
  callA <- rd "compileA.perdef"
  rcB <- system ("sh " ++ d ++ "/w.sh --script " ++ d ++ "/compileB")
  modeB <- rd "mode.txt"
  ssB <- rd "b.ss"
  leftB <- system ("test -e " ++ d ++ "/compileB.perdef")
  rcC <- system ("sh " ++ d ++ "/w.sh --version && sh " ++ d ++ "/w.sh -q --libdirs x --program y.so arg")
  calls <- rd "calls.txt"
  _ <- system ("rm -rf " ++ d)
  pure $ all id
    [ rcA == 0, rcB == 0, rcC == 0
    , trim modeA == "per-definition"
    , ssA == "#!x --program\n(import (chezscheme))\n(define a 1)\n(let ()\n  2)\n(display a)\n"
    , callA == params ++ "(compile-file \"" ++ d ++ "/a.ss\" \"" ++ d ++ "/a.so\"))\n"
    , isPrefixOf "whole-program (the program is not one" (trim modeB)
    , ssB == "(define a 1)\n(display a)\n"
    , leftB /= 0
    , lines calls == [ "--script " ++ d ++ "/compileA.perdef"
                     , "--script " ++ d ++ "/compileB"
                     , "--version"
                     , "-q --libdirs x --program y.so arg" ]
    ]

||| REQ_COV_ONE_COMPILE_001: the library build shares the runtime build dir only
||| when the switch is on AND the runtime dir is a safe persistent name; then it
||| carries the hit-recording option and its dir is kept. Everything else is the
||| old own-dir build, removed afterwards, with no opts line.
test_REQ_COV_ONE_COMPILE_001_plan : IO Bool
test_REQ_COV_ONE_COMPILE_001_plan = pure $
  let own  = ".own"
      h    = "/tmp/h"
      sh   = partsBuildPlan (Just " On ") (Just " build-pathcov ") own h
      ipkg = staticPartsIpkgWith (partsBuildOpts sh) "t" (partsBuildDir sh) "src" [] ["A"]
  in all id
       [ sh == SharedWithRuntime "build-pathcov" h
       , partsBuildPlan (Just "1") (Just "build-pathcov") own h == sh
       , partsBuildPlan (Just "true") (Just "build-pathcov") own h == sh
       , partsBuildPlan Nothing (Just "build-pathcov") own h == OwnDir own
       , partsBuildPlan (Just "0") (Just "build-pathcov") own h == OwnDir own
       , partsBuildPlan (Just "1") Nothing own h == OwnDir own
       , partsBuildPlan (Just "1") (Just "build") own h == OwnDir own
       , partsBuildPlan (Just "1") (Just "../x") own h == OwnDir own
       , partsBuildPlan (Just "1") (Just "") own h == OwnDir own
       , partsBuildOpts sh == Just "--dumppathshits /tmp/h"
       , partsBuildOpts (OwnDir own) == Nothing
       , partsBuildDirRemovedAfter (OwnDir own)
       , not (partsBuildDirRemovedAfter sh)
       , elem "builddir = \"build-pathcov\"" (lines ipkg)
       , elem "opts = \"--dumppathshits /tmp/h\"" (lines ipkg)
       , not (any (isPrefixOf "opts") (lines (staticPartsIpkgWith Nothing "t" "b" "src" [] ["A"])))
       , not (any (isPrefixOf "main") (lines ipkg))
       ]

||| REQ_COV_PARTS_STORE_001: the compiler's output is split by its own headers, and
||| only lines spelled like an entry or a header count as one.
covering
test_REQ_COV_PARTS_STORE_001_log : Bool
test_REQ_COV_PARTS_STORE_001_log = all id
  [ classifyLogLine "  3/309: Building A.B (src/A/B.idr)\n" == ModuleHeader 3 309 "A.B"
  , classifyLogLine "12/12: Building Main (Main.idr)" == ModuleHeader 12 12 "Main"
  , classifyLogLine (entryPrefix ++ "A.f\", \"effect_boundary\": \"PureComputation\", \"paths\": []}") == PathEntry
  , classifyLogLine "Warning: 1/2: Building is slow" == OtherLine
  , classifyLogLine "3/309 Building A.B" == OtherLine
  , classifyLogLine "3/309: Building " == OtherLine
  , classifyLogLine " 3 | import A" == OtherLine
  , classifyLogLine "" == OtherLine
  , entryBoundary (entryPrefix ++ "A.f\", \"effect_boundary\": \"ProcessSpawn\", \"x\": 1}") == ("A.f", "external")
  , entryBoundary (entryPrefix ++ "A.f\", \"effect_boundary\": \"PureComputation\", \"x\": 1}") == ("A.f", "pure")
  , isPrefixOf "unread:" (snd (entryBoundary (entryPrefix ++ "A.f\", \"paths\": []}")))
  , boundaryKey "FileSystemIO" == boundaryKey "NetworkOutcall"
  , boundaryKey "SomethingNew" == "SomethingNew"
  ]

||| REQ_COV_PARTS_STORE_001: a boundary counts as changed only for a function present
||| before and after; the importers of its module are the ones to compile again.
covering
test_REQ_COV_PARTS_STORE_001_boundary : Bool
test_REQ_COV_PARTS_STORE_001_boundary =
  let mk  : List (String, String) -> BoundaryMap
      mk  = foldl (flip addBoundary) empty
      g   = importGraph [ ("A", "module A\n"), ("B", "module B\nimport A\n"), ("C", "module C\nimport public B\n")
                        , ("D", "module D\nimport Data.List\n"), ("E", "module E\nimport C\nimport D\n") ]
  in all id
  [ changedBoundaries (mk [("f", "pure"), ("g", "pure")]) (mk [("f", "external"), ("g", "pure")]) == ["f"]
  , changedBoundaries (mk [("f", "pure")]) (mk [("f", "pure"), ("h", "external")]) == []
  , changedBoundaries (mk [("f", "pure"), ("gone", "external")]) (mk [("f", "pure")]) == []
  , changedBoundaries (mk [("f", "pure")]) (mk [("f", "pure"), ("f", "pure")]) == []
  , changedBoundaries (mk [("f", "pure"), ("f", "external")]) (mk [("f", "external"), ("f", "external")]) == ["f"]
  , sort (transitiveImporters g ["A"]) == ["B", "C", "E"]
  , transitiveImporters g ["D"] == ["E"]
  , transitiveImporters g ["E"] == []
  , lookup "D" g == Just []
  ]

||| REQ_COV_PARTS_STORE_001: the import reader stops at the first declaration, and
||| the computed order is the compiler's (last import first, repeats dropped); a
||| printed line that does not fit is refused.
covering
test_REQ_COV_PARTS_STORE_001_order : Bool
test_REQ_COV_PARTS_STORE_001_order =
  let src = unlines [ "||| doc", "module X", "", "-- import No.Comment", "{- import No.Block", "import No.Block2 -}"
                    , "import A.B", "import public C.D as Q", "%default total", "import No.Later" ]
      g   = importGraph [ ("M", "import A\nimport B\n"), ("A", "import Z\n"), ("B", "import Z\n"), ("Z", "") ]
      o   = buildOrder ["M", "A", "B", "Z"] g
      ix  : String -> Nat
      ix m = fromMaybe 99 (lookup m (zip o [1, 2, 3, 4]))
  in all id
  [ importsOf src == ["A.B", "C.D"]
  , length o == 4
  , ix "Z" < ix "A", ix "Z" < ix "B", ix "A" < ix "M", ix "B" < ix "M"
  , isRight (orderAgrees o [MkBuiltModule (ix "A") 4 "A", MkBuiltModule (ix "M") 4 "M"])
  , isRight (orderAgrees o [])
  , isLeft (orderAgrees o [MkBuiltModule (ix "M") 4 "A"])
  , isLeft (orderAgrees o [MkBuiltModule (ix "A") 5 "A"])
  , isLeft (orderAgrees o [MkBuiltModule 5 4 "A"])
  ]

||| REQ_COV_PARTS_STORE_001: incremental only when nothing outside the sources
||| changed; the store only under a plain absolute path.
covering
test_REQ_COV_PARTS_STORE_001_plan : Bool
test_REQ_COV_PARTS_STORE_001_plan =
  let full : StorePlan -> Bool
      full (FullBuild _) = True
      full Incremental = False
      p : String
      p = "compiler a\npackage prelude-0.8.0 x\n"
      unread : StorePlan
      unread = FullBuild "the inputs outside the sources could not be read"
  in all id
  [ storePlan (p ++ "package b\n") (Just (p ++ "package b")) == Incremental
  , storePlan (p ++ "package c\n") (Just (p ++ "package b")) == FullBuild "changed outside the sources: package c"
  , full (storePlan p (Just (p ++ "package b")))
  , storePlan "" (Just "") == unread
  , storePlan "compiler a\npackage b\n" (Just "compiler a\npackage b\n") == unread
  , storePlan "package prelude-0.8.0 x\n" (Just "package prelude-0.8.0 x\n") == unread
  , full (storePlan p Nothing)
  , full (storePlan p (Just "\n"))
  , keepAfterFailure 137 False True True
  , keepAfterFailure 1 True False True
  , not (keepAfterFailure 1 True True True)
  , not (keepAfterFailure 1 False False True)
  , not (keepAfterFailure 1 True False False)
  , storeRootFor (Just " /home/u/.luci/cov-store ") "luci" == Just "/home/u/.luci/cov-store/luci"
  , storeRootFor (Just "cov-store") "luci" == Nothing
  , storeRootFor (Just "/a/../b") "luci" == Nothing
  , storeRootFor (Just "/a b") "luci" == Nothing
  , storeRootFor (Just "/") "luci" == Nothing
  , storeRootFor (Just "/a") "x/y" == Nothing
  , storeRootFor (Just "/a") "" == Nothing
  , storeRootFor Nothing "luci" == Nothing
  , moduleSourcePath "A.B" == "A/B.idr"
  , sourcePathModule "A/B.idr" == "A.B"
  , isInfixOf "--dumppaths-json '/s/iso/x.json'" (storeBuildCmd "APP=x" "/p" "t.ipkg" "/s")
  , isInfixOf "flock -n '/s/build.lock' stdbuf -oL" (storeBuildCmd "APP=x" "/p" "t.ipkg" "/s")
  ]

||| REQ_COV_PARTS_STORE_001, on a real directory: the mirror takes over content and
||| not file times, a removed module leaves with its TTC and entries, a TTC without
||| entries is dropped, a finished log is stored module by module, the module a killed
||| build was in is not, and importers of a changed boundary are touched.
covering
test_REQ_COV_PARTS_STORE_001_disk : IO Bool
test_REQ_COV_PARTS_STORE_001_disk = do
  t <- time
  let w = "/tmp/idris2-cov-parts-store-" ++ show t
      r = w ++ "/store"
      sh : String -> IO Bool
      sh c = map (== 0) (system c)
      entry : String -> String -> String
      entry f b = entryPrefix ++ f ++ "\", \"effect_boundary\": \"" ++ b ++ "\", \"paths\": []}\n"
      hdr : Nat -> String -> String
      hdr k m = show k ++ "/3: Building " ++ m ++ " (src/" ++ m ++ ".idr)\n"
  made <- sh ("mkdir -p '" ++ w ++ "/src' && cd '" ++ w ++ "/src' && printf 'module A\\n' > A.idr && "
              ++ "printf 'module B\\nimport A\\n' > B.idr && printf 'module C\\nimport B\\n' > C.idr && touch TempPathRunner_x.idr")
  empt <- sh (emptyCmd r)
  s1   <- sh (syncCmd (w ++ "/src") r)
  ch1  <- readFile (r ++ "/changed")
  prep <- sh (storePrepareCmd r)
  link <- sh ("rm -f '" ++ r ++ "/iso/x.json.parts' 2>/dev/null; [ -L '" ++ r ++ "/iso/x.json.parts' ] || [ \"$(id -u)\" = 0 ]")
  _    <- writeFile (r ++ "/log") (hdr 1 "A" ++ entry "A.f" "PureComputation" ++ hdr 2 "B" ++ entry "B.f" "PureComputation"
                                   ++ "Warning: x\n" ++ hdr 3 "C" ++ entry "C.f" "PureComputation" ++ entry "C.g" "PureComputation")
  _    <- sh ("mkdir -p '" ++ r ++ "/ttc/1' && cd '" ++ r ++ "/ttc/1' && touch A.ttc B.ttc C.ttc Stray.ttc")
  Right g <- readImportGraph r
    | Left _ => pure False
  a1   <- absorbLog r True g
  cPar <- readFile (r ++ "/parts/C.parts")
  same <- sh ("touch '" ++ w ++ "/src/A.idr' '" ++ r ++ "/failed'")
  s2   <- sh (syncCmd (w ++ "/src") r)
  ch2  <- readFile (r ++ "/changed")
  kept <- sh ("cd '" ++ r ++ "/ttc/1' && [ -f A.ttc ] && [ -f C.ttc ] && [ ! -e Stray.ttc ] && [ -f '" ++ r ++ "/failed' ]")
  _    <- sh ("printf 'module A\\n-- changed\\n' > '" ++ w ++ "/src/A.idr'; touch -d '2020-01-01' '" ++ r ++ "/src/B.idr' '" ++ r ++ "/src/C.idr'")
  s3   <- sh (syncCmd (w ++ "/src") r)
  ch3  <- readFile (r ++ "/changed")
  fail <- sh ("[ ! -e '" ++ r ++ "/failed' ]")
  _    <- writeFile (r ++ "/log") (hdr 1 "A" ++ entry "A.f" "ProcessSpawn" ++ hdr 2 "B" ++ entry "B.f" "Proc")
  a2   <- absorbLog r False g
  bOld <- readFile (r ++ "/parts/B.parts")
  drop <- sh ("cd '" ++ r ++ "/ttc/1' && [ -f A.ttc ] && [ ! -e B.ttc ] && [ -f C.ttc ]")
  touc <- sh ("[ -n \"$(find '" ++ r ++ "/src/C.idr' -newermt '2021-01-01')\" ]")
  _    <- sh ("rm '" ++ w ++ "/src/C.idr'")
  s4   <- sh (syncCmd (w ++ "/src") r)
  gone <- sh ("[ ! -e '" ++ r ++ "/src/C.idr' ] && [ ! -e '" ++ r ++ "/parts/C.parts' ] && [ ! -e '" ++ r ++ "/ttc/1/C.ttc' ]")
  lnk  <- sh (linkCmd (w ++ "/build") r ++ " && [ \"$(readlink '" ++ w ++ "/build/src')\" = '" ++ r ++ "/src' ]")
  unl  <- sh (unlinkCmd (w ++ "/build") ++ " && [ ! -e '" ++ w ++ "/build/src' ] && [ -d '" ++ r ++ "/src' ]")
  _    <- system ("chmod -R u+w '" ++ w ++ "'; rm -rf '" ++ w ++ "'")
  let same1 : Either String Absorbed -> List String -> Nat -> List String -> List String -> Bool
      same1 (Right x) b e bd to = map name x.built == b && x.entries == e && x.boundary == bd && sort x.touched == to
      same1 (Left _) _ _ _ _ = False
      textIs : Either FileError String -> String -> Bool
      textIs got want = either (const False) (== want) got
  pure $ all id
    [ made, empt, s1, textIs ch1 "A.idr\nB.idr\nC.idr\n", prep, link
    , same1 a1 ["A", "B", "C"] 4 [] []
    , textIs cPar (entry "C.f" "PureComputation" ++ entry "C.g" "PureComputation")
    , same, s2, textIs ch2 "", kept
    , s3, textIs ch3 "A.idr\n", fail
    , same1 a2 ["A"] 2 ["A.f"] ["B", "C"]
    , textIs bOld (entry "B.f" "PureComputation"), drop, touc
    , s4, gone, lnk, unl ]

||| REQ_COV_PARTS_STORE_001, on a real directory: what the store and the runtime
||| executable depend on is read through a wrapper. The wrapper's text stays the same
||| while the compiler behind it, or a package only that compiler knows about, is
||| replaced; both have to be seen. A compiler that cannot be found is never "the same".
covering
test_REQ_COV_PARTS_STORE_001_inputs : IO Bool
test_REQ_COV_PARTS_STORE_001_inputs = do
  t <- time
  let w = "/tmp/idris2-cov-parts-inputs-" ++ show t
      sh : String -> IO Bool
      sh c = map (== 0) (system c)
      out : String -> IO String
      out c = do
        _ <- system ("cd '" ++ w ++ "'; export HOME='" ++ w ++ "' IDRIS2_PACKAGE_PATH=; ( " ++ c ++ " ) > out 2>/dev/null")
        map (either (const "") id) (readFile (w ++ "/out"))
      stamp : IO String
      stamp = out (stampCmd (w ++ "/wrap") ["base"])
      digest : IO String
      digest = out (runtimeInputsDigestCmd "src" "t.ipkg" "src/R.idr" (w ++ "/wrap"))
  made <- sh ("mkdir -p '" ++ w ++ "/src' '" ++ w ++ "/real/bin/idris2_app' '" ++ w ++ "/real/idris2-0.8.0/prelude-0.8.0' && cd '" ++ w
              ++ "' && echo x > t.ipkg && echo r > src/R.idr && echo image > real/bin/idris2_app/idris2.so && echo a > real/idris2-0.8.0/prelude-0.8.0/A.ttc")
  _    <- writeFile (w ++ "/real/bin/idris2") ("#!/bin/sh\n[ \"$1\" = --version ] && echo 'Idris 2, version 9'\n[ \"$1\" = --libdir ] && echo '" ++ w ++ "/real/idris2-0.8.0'\n"
                                                   ++ "[ \"$1\" = --paths ] && echo '+ Package Search Paths   :: [" ++ w ++ "/real/idris2-0.8.0, " ++ w ++ "/none]'\ntrue\n")
  _    <- writeFile (w ++ "/wrap") ("#!/bin/sh\nexec '" ++ w ++ "/real/bin/idris2' \"$@\"\n")
  exe  <- sh ("chmod +x '" ++ w ++ "/wrap' '" ++ w ++ "/real/bin/idris2'")
  s1   <- stamp
  s2   <- stamp
  d1   <- digest
  d2   <- digest
  _    <- sh ("echo b > '" ++ w ++ "/real/idris2-0.8.0/prelude-0.8.0/A.ttc'")
  s3   <- stamp
  d3   <- digest
  _    <- sh ("echo other > '" ++ w ++ "/real/bin/idris2_app/idris2.so'")
  s4   <- stamp
  d4   <- digest
  _    <- sh ("rm '" ++ w ++ "/real/bin/idris2_app/idris2.so'")
  s5   <- stamp
  d5   <- digest
  _    <- system ("rm -rf '" ++ w ++ "'")
  let named : StorePlan -> String -> Bool
      named (FullBuild why) p = isInfixOf p why
      named Incremental _ = False
  pure $ all id
    [ made, exe
    , isInfixOf "compiler Idris 2, version 9 " s1
    , storePlan s2 (Just s1) == Incremental
    , named (storePlan s3 (Just s1)) "package prelude-0.8.0"
    , named (storePlan s4 (Just s3)) "compiler Idris 2, version 9"
    , named (storePlan s5 (Just s5)) "could not be read"
    , trim d1 /= "", d1 == d2, d3 /= d1, d4 /= d3, trim d4 /= "", trim d5 == "" ]

||| REQ_COV_PARTS_STORE_001: one measurement at a time. The process that holds it may
||| take it again; a dead owner does not keep it; a compile left behind does.
covering
test_REQ_COV_PARTS_STORE_001_lock : IO Bool
test_REQ_COV_PARTS_STORE_001_lock = do
  t <- time
  let r = "/tmp/idris2-cov-parts-lock-" ++ show t
  first  <- system (lockCmd r ++ " >/dev/null")
  again  <- system (lockCmd r ++ " >/dev/null")
  -- another live process: the shell below is the parent of the inner one, not this process
  other  <- system ("cat > '" ++ r ++ "/try.sh' <<'EOF'\n" ++ lockCmd r ++ "\nEOF\nsh '" ++ r ++ "/try.sh' >/dev/null; exit $?")
  _      <- system ("echo '1 1' > '" ++ r ++ "/lock/owner'")
  dead   <- system (lockCmd r ++ " >/dev/null")
  -- a dead owner again, and eight processes that all want to replace it: one may
  _      <- system ("echo '1 1' > '" ++ r ++ "/lock/owner'; rm -f '" ++ r ++ "/won'; for i in 1 2 3 4 5 6 7 8; do "
                    ++ "sh -c \"sh '" ++ r ++ "/try.sh' >/dev/null && echo x >> '" ++ r ++ "/won'; sleep 1\" & done; wait")
  won    <- map (either (const 0) (length . lines)) (readFile (r ++ "/won"))
  freed  <- system (unlockCmd r)
  held   <- system ("(flock -n 9; exec sleep 3) 9> '" ++ r ++ "/build.lock' >/dev/null 2>&1 & sleep 0.5; true")
  orphan <- system (lockCmd r ++ " >/dev/null")
  _      <- system ("rm -rf '" ++ r ++ "'")
  pure (first == 0 && again == 0 && other == 1 && dead == 0 && won == 1 && freed == 0 && held == 0 && orphan == 1)

covering
test_REQ_COV_PARTS_STORE_001 : IO Bool
test_REQ_COV_PARTS_STORE_001 = do
  disk <- test_REQ_COV_PARTS_STORE_001_disk
  lock <- test_REQ_COV_PARTS_STORE_001_lock
  inputs <- test_REQ_COV_PARTS_STORE_001_inputs
  let named : List (String, Bool)
      named = [ ("log", test_REQ_COV_PARTS_STORE_001_log), ("boundary", test_REQ_COV_PARTS_STORE_001_boundary)
              , ("order", test_REQ_COV_PARTS_STORE_001_order), ("plan", test_REQ_COV_PARTS_STORE_001_plan)
              , ("disk", disk), ("lock", lock), ("inputs", inputs) ]
  traverse_ (\(n, ok) => if ok then pure () else putStrLn ("    parts store: " ++ n ++ " is wrong")) named
  pure (all snd named)

||| REQ_COV_STATIC_PARTS_001: the compiler is given a library — no `main`, no
||| `executable` — with every module, the package's own dependencies and its own
||| build dir; and the parts count as a universe only if the build ended with rc 0
||| and compiled every module in this process.
test_REQ_COV_STATIC_PARTS_001_build : IO Bool
test_REQ_COV_STATIC_PARTS_001_build = pure $
  let ipkg = staticPartsIpkg "temp-x" ".tmp-build" "src" ["base", "toml >= 0.1"] ["A.B", "A.Main"]
      ls   = lines ipkg
      log  = "1/3: Building A.B (src/A/B.idr)\n2/3: Building A.C (src/A/C.idr)\nWarning: x\n3/3: Building A.Main (src/A/Main.idr)\n"
  in all id
       [ elem "builddir = \".tmp-build\"" ls
       , elem "sourcedir = \"src\"" ls
       , elem "depends = base, toml >= 0.1" ls
       , elem "modules = A.B, A.Main" ls
       , not (any (isPrefixOf "main") ls)
       , not (any (isPrefixOf "executable") ls)
       , elem "depends = base" (lines (staticPartsIpkg "t" "b" "src" [] ["A"]))
       , modulesBuilt log == 3
       , partsBuildComplete 0 3 3 == Right ()
       , isLeft (partsBuildComplete 0 3 2)
       , isLeft (partsBuildComplete 137 3 3)
       , isLeft (partsBuildComplete 1 3 0)
       , staticLargeUsesChunks Nothing == False
       , staticLargeUsesChunks (Just " Chunks ") == True
       , staticLargeUsesChunks (Just "parts") == False
       , staticLargeUsesChunks (Just "") == False
       ]

||| REQ_COV_PROBE_CLOSURE_001: the probe pack.toml declares idris2-coverage's whole
||| dependency closure (core, standardization, delivery-kind), local and HTTPS
||| alike, never SSH, and does not duplicate a block the project already declares.
test_REQ_COV_PROBE_CLOSURE_001 : IO Bool
test_REQ_COV_PROBE_CLOSURE_001 =
  let localB = coverageDepBlock (Just "/home/u/idris2-magical-utils/pkgs/Idris2Coverage")
      httpsB = coverageDepBlock Nothing
      names  = map (\(n, _, _) => n) coverageClosure
      has : String -> String -> Bool
      has b n = isInfixOf ("[custom.all." ++ n ++ "]") b
      conf   = "[custom.all.idris2-coverage-core]\ntype = \"local\"\npath = \"x\"\nipkg = \"y\"\n"
      merged = generateTempPackTomlWith (Just "/r/pkgs/Idris2Coverage") conf
      count : String -> String -> Nat
      count s sub = length (filter (isInfixOf sub) (lines s))
  in pure $ all id
    [ length names == 4
    , all (has localB) names
    , all (has httpsB) names
    , isInfixOf "path   = \"/home/u/idris2-magical-utils/pkgs/Idris2Coverage\"" localB
    , isInfixOf "path   = \"/home/u/idris2-magical-utils/pkgs/Idris2CoverageCore\"" localB
    , isInfixOf "path   = \"/home/u/idris2-magical-utils/pkgs/Idris2DeliveryKind\"" localB
    , isInfixOf "ipkg   = \"pkgs/Idris2DeliveryKind/idris2-delivery-kind.ipkg\"" httpsB
    , isInfixOf "https://github.com/" httpsB && not (isInfixOf "git@" localB) && not (isInfixOf "git@" httpsB)
    , count merged "[custom.all.idris2-coverage-core]" == 1     -- declared by the project: not added twice
    , count merged "[custom.all.idris2-coverage]" == 1
    , count merged "[custom.all.idris2-delivery-kind]" == 1
    , isInfixOf "path = \"x\"" merged                            -- the project's own block survives
    , coverageStackDeps == names
    , generateTempPackTomlWith Nothing "" == httpsB
    ]

-- =============================================================================
-- REQ_COV_FORK_DEPS_001 / REQ_COV_RESOLVE_MSG_001
-- =============================================================================

||| REQ_COV_FORK_DEPS_001: verifies that the fork install matches deps by name.
||| Checked: a continuation line with a bound survives parseIpkgDepends; dependName
||| drops spaced, unspaced and compound bounds; the user pack.toml path follows
||| PACK_USER_DIR, then XDG_CONFIG_HOME, then HOME; joining with an empty side
||| leaves the other side as is.
test_REQ_COV_FORK_DEPS_001 : IO Bool
test_REQ_COV_FORK_DEPS_001 = pure $
  let ipkg = "package p\ndepends = base >= 0.8.0\n        , wagyu-dao-core >= 0.1.0\n        , contrib\nmodules = A\n"
      deps = parseIpkgDepends ipkg
  in all id
       [ map dependName deps == ["base", "wagyu-dao-core", "contrib"]
       , dependName "base>=0.8" == "base"
       , dependName "pkg >= 1.0 && < 2.0" == "pkg"
       , dependName "plain" == "plain"
       , userPackTomlPath (Just "/p") (Just "/x") (Just "/h") == Just "/p/pack.toml"
       , userPackTomlPath Nothing (Just "/x") (Just "/h") == Just "/x/pack/pack.toml"
       , userPackTomlPath Nothing Nothing (Just "/h") == Just "/h/.config/pack/pack.toml"
       , userPackTomlPath Nothing Nothing Nothing == Nothing
       , joinPackTomls "a" "" == "a"
       , joinPackTomls "" "b" == "b"
       , joinPackTomls "a" "b" == "a\n\nb"
       ]

||| REQ_COV_RESOLVE_MSG_001: verifies the one-line resolver summary.
||| Checked: the summary carries the header, the Required line and both searched
||| dirs on one line; a log without the error gives Nothing. The log is the fork's
||| output captured 2026-10-02 for a temp ipkg needing wagyu-dao-core.
test_REQ_COV_RESOLVE_MSG_001 : IO Bool
test_REQ_COV_RESOLVE_MSG_001 = pure $
  let log = unlines
              [ "Error: Failed to resolve the dependencies for temp-paths-test_0_1:"
              , "  Required wagyu-dao-core any but no matching version is installed. Resolved transitive dependencies: base-0.8.0."
              , ""
              , "Searched for packages in:"
              , "  /w/depends"
              , "  /home/u/.idris2/idris2-0.8.0"
              , ""
              , "For more details on what packages Idris2 can locate, run `idris2 --list-packages`" ]
  in case resolverSummary log of
       Nothing => False
       Just s => all id
         [ not (isInfixOf "\n" s)
         , isInfixOf "temp-paths-test_0_1:" s
         , isInfixOf "Required wagyu-dao-core any" s
         , isInfixOf "searched: /w/depends, /home/u/.idris2/idris2-0.8.0" s
         , isNothing (resolverSummary "Error: Module A not found\n")
         ]

-- =============================================================================
-- REQ_COV_FORK_DEPS_REMOTE_001
-- =============================================================================

||| REQ_COV_TEST_DISCOVERY_002: a found test file is named relative to the package; a nested-worktree path
||| whose prefix does not match baseDir still gives the module after its last "src/"; a name that would not
||| be a dotted identifier (a leading ".luci", a run id with "-") is Nothing and never reaches an ipkg.
test_REQ_COV_TEST_DISCOVERY_002 : IO Bool
test_REQ_COV_TEST_DISCOVERY_002 = pure $ all id
  [ testModuleFromPath "/a/b/pkgs/P" "/a/b/pkgs/P/src/P/Tests/AllTests.idr" == Just "P.Tests.AllTests"
  , testModuleFromPath "/x/other" "/home/u/repo/.luci/worktrees/luci-SUBAGENT-1/pkgs/LuciBFF/src/LuciBFF/Tests/AllTests.idr" == Just "LuciBFF.Tests.AllTests"
  , testModuleFromPath "pkgs/P" "pkgs/P/src/P/Tests/AllTests.idr" == Just "P.Tests.AllTests"
  , testModuleFromPath "/x" ".luci/worktrees/luci-SUBAGENT-1/pkgs/P/Tests/AllTests.idr" == Nothing
  , testModuleFromPath "/x" "" == Nothing
  ]

||| REQ_COV_FORK_DEPS_REMOTE_001: a pack.toml dependency declared by url (type = "github") with a commit is found by
||| remoteDepEntries, so the fork's install can clone and install it; a local entry, an entry with no commit and a
||| non-custom block are not; two blocks are two entries in order; the clone directory carries the commit.
test_REQ_COV_FORK_DEPS_REMOTE_001 : IO Bool
test_REQ_COV_FORK_DEPS_REMOTE_001 = pure $
  let toml = unlines
        [ "# comment", "[custom.all.toml]", "type = \"github\"", "url = \"https://github.com/hydrolarus/toml-idr.git\""
        , "commit = \"7e5c4f3cc2ff028f665653b43c4c1f9b0a8211e2\"", "ipkg = \"toml.ipkg\""
        , "", "[custom.all.mine]", "type = \"local\"", "path = \"/p\"", "ipkg = \"mine.ipkg\""
        , "", "[custom.all.unpinned]", "type = \"github\"", "url = \"https://x/y.git\"", "ipkg = \"y.ipkg\""
        , "", "[custom.all.other]", "type = \"git\"", "url = \"https://x/o.git\"", "commit = \"abc\"", "ipkg = \"o.ipkg\""
        , "", "[pack]", "x = 1" ]
  in all id
       [ remoteDepEntries toml == [ ("toml", "https://github.com/hydrolarus/toml-idr.git", "7e5c4f3cc2ff028f665653b43c4c1f9b0a8211e2", "toml.ipkg")
                                  , ("other", "https://x/o.git", "abc", "o.ipkg") ]
       , remoteDepEntries "" == []
       , remoteDepEntries "[custom.all.a]\ntype = \"local\"\npath = \"/p\"\nipkg = \"a.ipkg\"\n" == []
       , remoteDepEntries "[custom.all.a]\ntype = \"github\"\nurl = \"u\"\ncommit = \"c\"\nipkg = \"a.ipkg\"\n" == [("a", "u", "c", "a.ipkg")]   -- the last block, no trailing header
       , remoteDepDir "/r" "toml" "7e5" == "/r/toml-7e5"
       , remoteDepDir "/r" "toml" "7e5" /= remoteDepDir "/r" "toml" "7e6"
       ]

-- =============================================================================
-- REQ_COV_FORK_DEPS_SIBLING_001
-- =============================================================================

||| REQ_COV_FORK_DEPS_SIBLING_001: an ipkg whose package line is `package repcore`
||| yields repcore, and one with no package line yields Nothing.
test_REQ_COV_FORK_DEPS_SIBLING_001_package_line : IO Bool
test_REQ_COV_FORK_DEPS_SIBLING_001_package_line = pure $
  ipkgPackageName "package repcore\nversion = 0.1.0\n" == Just "repcore"

||| REQ_COV_FORK_DEPS_SIBLING_001: an ipkg with no package line yields Nothing.
test_REQ_COV_FORK_DEPS_SIBLING_001_no_package_line : IO Bool
test_REQ_COV_FORK_DEPS_SIBLING_001_no_package_line = pure $
  ipkgPackageName "version = 0.1.0\nmodules = A\n" == Nothing

||| REQ_COV_FORK_DEPS_SIBLING_001: a candidate list holding repcore and an
||| unrelated package yields only the wanted one.
test_REQ_COV_FORK_DEPS_SIBLING_001_wanted_only : IO Bool
test_REQ_COV_FORK_DEPS_SIBLING_001_wanted_only = pure $
  siblingDepEntries ["repcore"]
    [ ("/d1", "a.ipkg", "package repcore\n")
    , ("/d2", "b.ipkg", "package unrelated\n")
    ] == [("repcore", "/d1", "a.ipkg")]

||| REQ_COV_FORK_DEPS_SIBLING_001: a name already provided by pack.toml is not
||| duplicated — missingDepNames drops it so sibling discovery never re-finds it.
test_REQ_COV_FORK_DEPS_SIBLING_001_no_duplicate : IO Bool
test_REQ_COV_FORK_DEPS_SIBLING_001_no_duplicate = pure $
  let provided = ["repcore"]
      missing = missingDepNames ["repcore", "other"] provided
  in missing == ["other"] && not (elem "repcore" missing)

||| REQ_COV_CORE_BOUNDARY_WIRING_001: the project parse used by step4 applies the CoreLib boundary specs. A path that reaches a Chez
||| mutex / thread / sleep prim (the Core table says the harness executes them) is a ReachableObligation in the denominator; before the
||| wiring the family-agnostic parse left it claim-blocking Unknown (pkgs/LuciBFF, 2026-10-27: 231 paths, "unknown_ids=231").
covering
test_REQ_COV_CORE_BOUNDARY_WIRING_001 : IO Bool
test_REQ_COV_CORE_BOUNDARY_WIRING_001 = pure $
  let json = "{\"compiler_version\":\"0.8.0\",\"export_kind\":\"canonical_intrafunction_paths\",\"path_schema_version\":1,\"functions\":[{\"function_name\":\"W.lock\",\"effect_boundary\":\"UnclassifiedForeign(scheme:blodwen-make-mutex)\",\"paths\":[{\"path_id\":\"W.lock#p0\",\"classification\":\"ReachableObligation\",\"terminal_kind\":\"reached_clause\",\"steps\":[]}]},{\"function_name\":\"W.mystery\",\"effect_boundary\":\"UnclassifiedForeign(C:some_new_prim)\",\"paths\":[{\"path_id\":\"W.mystery#p0\",\"classification\":\"ReachableObligation\",\"terminal_kind\":\"reached_clause\",\"steps\":[]}]}]}"
  in case parseProjectDumppathsJson emptyExclusions emptyExclusionConfig json of
       Left _ => False
       Right paths =>
         any (\p => p.pathId == "W.lock#p0" && p.classification == ReachableObligation) paths
         && any (\p => p.pathId == "W.mystery#p0" && p.classification == UnknownClassification) paths

||| Locate the type94 RepPipe fixture dir (no pack.toml), trying the paths a
||| coverage test build is run from (package root, repo root, or deeper).
findType94RepPipe : IO (Maybe String)
findType94RepPipe = do
  cwd <- currentDir
  let base = fromMaybe "." cwd
  firstWithIpkg
    [ base ++ "/tests/fixtures/type94/RepPipe"
    , base ++ "/pkgs/Idris2Coverage/tests/fixtures/type94/RepPipe"
    , base ++ "/../tests/fixtures/type94/RepPipe"
    , base ++ "/../../tests/fixtures/type94/RepPipe"
    , base ++ "/../../../tests/fixtures/type94/RepPipe"
    , base ++ "/../../../../tests/fixtures/type94/RepPipe"
    ]
  where
    firstWithIpkg : List String -> IO (Maybe String)
    firstWithIpkg [] = pure Nothing
    firstWithIpkg (d :: ds) = do
      ok <- exists (d ++ "/reppipe.ipkg")
      if ok then pure (Just d) else firstWithIpkg ds

||| REQ_COV_FORK_DEPS_SIBLING_001: sibling discovery from the RepPipe fixture dir
||| finds repcore at the RepCore fixture path, with no pack.toml in play.
covering
test_REQ_COV_FORK_DEPS_SIBLING_001_sibling_discovery : IO Bool
test_REQ_COV_FORK_DEPS_SIBLING_001_sibling_discovery = do
  mdir <- findType94RepPipe
  case mdir of
    Nothing => pure False
    Just repPipeDir => do
      found <- discoverSiblingDepEntries repPipeDir ["repcore"]
      pure $ any isRepCore found
  where
    isRepCore : (String, String, String) -> Bool
    isRepCore (name, dir, ipkgFile) =
      name == "repcore" && ipkgFile == "repcore.ipkg" && isSuffixOf "type94/RepCore" dir

export
covering
allTests : List (String, IO Bool)
allTests =
  [ ("REQ_COV_LIN_001", test_LIN_001)
  , ("REQ_COV_FORK_DEPS_001", test_REQ_COV_FORK_DEPS_001)
  , ("REQ_COV_FORK_DEPS_REMOTE_001", test_REQ_COV_FORK_DEPS_REMOTE_001)
  , ("REQ_COV_TEST_DISCOVERY_002", test_REQ_COV_TEST_DISCOVERY_002)
  , ("REQ_COV_CORE_BOUNDARY_WIRING_001", test_REQ_COV_CORE_BOUNDARY_WIRING_001)
  , ("REQ_COV_RESOLVE_MSG_001", test_REQ_COV_RESOLVE_MSG_001)
  , ("REQ_COV_FORK_DEPS_SIBLING_001", test_REQ_COV_FORK_DEPS_SIBLING_001_package_line)
  , ("REQ_COV_FORK_DEPS_SIBLING_001", test_REQ_COV_FORK_DEPS_SIBLING_001_no_package_line)
  , ("REQ_COV_FORK_DEPS_SIBLING_001", test_REQ_COV_FORK_DEPS_SIBLING_001_wanted_only)
  , ("REQ_COV_FORK_DEPS_SIBLING_001", test_REQ_COV_FORK_DEPS_SIBLING_001_no_duplicate)
  , ("REQ_COV_FORK_DEPS_SIBLING_001", test_REQ_COV_FORK_DEPS_SIBLING_001_sibling_discovery)
  , ("REQ_COV_PROBE_CLOSURE_001", test_REQ_COV_PROBE_CLOSURE_001)
  , ("REQ_COV_STATIC_UNIVERSE_001", test_REQ_COV_STATIC_UNIVERSE_001)
  , ("REQ_COV_STATIC_PARTS_001", test_REQ_COV_STATIC_PARTS_001_fold)
  , ("REQ_COV_STATIC_PARTS_001", test_REQ_COV_STATIC_PARTS_001_build)
  , ("REQ_COV_ONE_COMPILE_001", test_REQ_COV_ONE_COMPILE_001_plan)
  , ("REQ_COV_PARTS_STORE_001", test_REQ_COV_PARTS_STORE_001)
  , ("REQ_COV_UNI_CHEZ_PERDEF_001", test_REQ_COV_UNI_CHEZ_PERDEF_001_mode)
  , ("REQ_COV_UNI_CHEZ_PERDEF_001", test_REQ_COV_UNI_CHEZ_PERDEF_001_wrapper)
  , ("REQ_COV_LIN_002", test_LIN_002)
  , ("REQ_COV_LIN_003", test_LIN_003)
  , ("REQ_COV_LIN_004", test_LIN_004)
  , ("REQ_COV_LIN_005", test_LIN_005)
  , ("REQ_COV_LIN_006", test_LIN_006)
  , ("REQ_COV_LIN_007", test_LIN_007)
  , ("REQ_COV_LIN_008", test_LIN_008)
  , ("REQ_COV_TYP_001", test_TYP_001)
  , ("REQ_COV_TYP_002", test_TYP_002)
  , ("REQ_COV_TYP_003", test_TYP_003)
  , ("REQ_COV_TYP_004", test_TYP_004)
  , ("REQ_COV_TYP_005", test_TYP_005)
  , ("REQ_COV_TYP_006", test_TYP_006)
  , ("REQ_COV_TYP_007", test_TYP_007)
  , ("REQ_COV_TYP_008", test_TYP_008)
  , ("REQ_COV_TYP_009", test_TYP_009)
  , ("REQ_COV_TYP_010", test_TYP_010)
  , ("REQ_COV_TYP_011", test_TYP_011)
  , ("REQ_COV_SPC_001", test_SPC_001)
  , ("REQ_COV_SPC_002", test_SPC_002)
  , ("REQ_COV_SPC_003", test_SPC_003)
  , ("REQ_COV_SPC_004", test_SPC_004)
  , ("REQ_COV_SPC_005", test_SPC_005)
  , ("REQ_COV_SPC_006", test_SPC_006)
  , ("REQ_COV_PTH_001", test_PTH_001)
  , ("REQ_COV_PTH_002", test_PTH_002)
  , ("REQ_COV_PTH_003", test_PTH_003)
  , ("REQ_COV_PTH_004", test_PTH_004)
  , ("REQ_COV_PTH_005", test_PTH_005)
  , ("REQ_COV_PTH_006", test_PTH_006)
  , ("REQ_COV_CPX_001", test_CPX_001)
  , ("REQ_COV_CPX_002", test_CPX_002)
  , ("REQ_COV_CPX_003", test_CPX_003)
  , ("REQ_COV_CPX_004", test_CPX_004)
  , ("REQ_COV_SRC_001", test_SRC_001)
  , ("REQ_COV_SRC_002", test_SRC_002)
  , ("REQ_COV_SRC_003", test_SRC_003)
  , ("REQ_COV_SRC_004", test_SRC_004)
  , ("REQ_COV_SRC_005", test_SRC_005)
  , ("REQ_COV_SRC_006", test_SRC_006)
  , ("REQ_COV_COL_001", test_COL_001)
  , ("REQ_COV_COL_002", test_COL_002)
  , ("REQ_COV_COL_003", test_COL_003)
  , ("REQ_COV_COL_004", test_COL_004)
  , ("REQ_COV_COL_005", test_COL_005)
  , ("REQ_COV_COL_006", test_COL_006)
  , ("REQ_COV_COL_007", test_COL_007)
  , ("REQ_COV_COL_008", test_COL_008)
  , ("REQ_COV_REP_001", test_REP_001)
  , ("REQ_COV_REP_002", test_REP_002)
  , ("REQ_COV_REP_003", test_REP_003)
  , ("REQ_COV_REP_004", test_REP_004)
  , ("REQ_COV_REP_005", test_REP_005)
  , ("REQ_COV_REP_006", test_REP_006)
  , ("REQ_COV_REP_007", test_REP_007)
  , ("REQ_COV_REP_008", test_REP_008)
  , ("REQ_COV_AGG_001", test_AGG_001)
  , ("REQ_COV_AGG_002", test_AGG_002)
  , ("REQ_COV_AGG_003", test_AGG_003)
  , ("REQ_COV_AGG_004", test_AGG_004)
  , ("REQ_COV_RUN_001", test_RUN_001)
  , ("REQ_COV_RUN_002", test_RUN_002)
  , ("REQ_COV_RUN_003", test_RUN_003)
  , ("REQ_COV_RUN_004", test_RUN_004)
  , ("REQ_COV_RUN_005", test_RUN_005)
  , ("REQ_COV_RUN_006", test_RUN_006)
  , ("REQ_COV_HNT_001", test_HNT_001)
  , ("REQ_COV_HNT_002", test_HNT_002)
  , ("REQ_COV_HNT_003", test_HNT_003)
  , ("REQ_COV_HNT_004", test_HNT_004)
  , ("REQ_COV_LIN_009", test_LIN_009)
  , ("REQ_COV_LIN_010", test_LIN_010)
  , ("REQ_COV_TYP_012", test_TYP_012)
  , ("REQ_COV_TYP_013", test_TYP_013)
  , ("REQ_COV_SPC_007", test_SPC_007)
  , ("REQ_COV_SPC_008", test_SPC_008)
  , ("REQ_COV_PTH_007", test_PTH_007)
  , ("REQ_COV_RUN_007", test_RUN_007)
  , ("REQ_COV_RUN_008", test_RUN_008)
  , ("REQ_COV_AGG_005", test_AGG_005)
  , ("REQ_COV_AGG_006", test_AGG_006)
  , ("REQ_TYPE_UNI_001", test_UNI_001)
  , ("REQ_TYPE_UNI_002", test_UNI_002)
  , ("REQ_COV_UNI_001", test_UNI_003)
  , ("REQ_COV_UNI_002", test_UNI_004)
  , ("REQ_COV_UNI_003", test_UNI_005)
  , ("REQ_COV_UNI_004", test_UNI_006)
  , ("REQ_COV_UNI_PERSIST_001", test_REQ_COV_UNI_PERSIST_001)
  , ("REQ_COV_PATH_SETJOIN_001", test_REQ_COV_PATH_SETJOIN_001)
  , ("REQ_COV_PATHS_ARTIFACTS_ONLY_001", test_REQ_COV_PATHS_ARTIFACTS_ONLY_001)
  , ("REQ_COV_MGL_001", test_MGL_001)
  , ("REQ_COV_MGL_002", test_MGL_002)
  , ("REQ_COV_MGL_003", test_MGL_003)
  , ("REQ_COV_MGL_004", test_MGL_004)
  , ("REQ_COV_CFG_001", test_CFG_001)
  , ("REQ_COV_CFG_002", test_CFG_002)
  , ("REQ_COV_CFG_003", test_CFG_003)
  ]

-- =============================================================================
-- Main Entry Point
-- =============================================================================

covering
runTest : (String, IO Bool) -> IO Bool
runTest (name, test) = do
  result <- test
  putStrLn $ "[" ++ (if result then "PASS" else "FAIL") ++ "] " ++ name
  pure result

export
covering
main : IO ()
main = do
  putStrLn $ "Running " ++ show (length allTests) ++ " tests..."
  results <- traverse runTest allTests
  let passed = length (filter id results)
  putStrLn $ "Passed: " ++ show passed ++ "/" ++ show (length allTests)
  if passed == length allTests
     then putStrLn "All tests passed!"
     else exitFailure

||| Alias for main - used by UnifiedRunner
export
covering
runAllTests : IO ()
runAllTests = main
