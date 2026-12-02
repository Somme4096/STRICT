-- | End-to-end static analysis orchestrator, inline suppression directive
-- evaluator, rule policy enforcer, and multi-algorithm comparative evaluation
-- harness for STRICT.
module Strict.Pipeline
  ( ParserChoice (..)
  , DiscourseChoice (..)
  , StructureChoice (..)
  , PipelineConfig (..)
  , defaultPipelineConfig
  , SectionAnalysis (..)
  , FileReport (..)
  , ComparisonSummary (..)
  , analyzeDocument
  , compareAlgorithmsOnDoc
  , renderComparisonReport
  , renderTypeDump
  ) where

import Data.List (nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config
import Strict.Discourse.CenteringQUD
import Strict.Discourse.EntityGrid
import Strict.Env.SymbolTable
import Strict.Lexicon.Supertagger
import Strict.Markdown.CommonMark
  ( DirectiveScope (..)
  , ParsedMarkdown (..)
  , ParsedSection (..)
  , SuppressionDirective (..)
  , parseCommonMarkDocument
  )
import Strict.Pragmatics.Informativeness
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort (unSymbolId)
import Strict.Syntax.CCG
import Strict.Syntax.ChartNF
import Strict.Syntax.Quotation (analyzeAndUnwrapSentenceQuotesWith)
import Strict.Syntax.ShiftReduce
import Strict.Structure.SectionTree
import Strict.Types.Span

data ParserChoice
  = UseChartNF
  | UseShiftReduce !Int -- ^ Beam width (e.g. 1 for deterministic greedy, 16 for beam)
  deriving stock (Eq, Show)

data DiscourseChoice
  = UseCenteringQUD
  | UseEntityGrid
  | UseHybridDiscourse
  deriving stock (Eq, Show)

data StructureChoice
  = UseJaccardGini
  | UseSortalJSD
  | UseHybridStructure
  deriving stock (Eq, Show)

data PipelineConfig = PipelineConfig
  { pcParser                 :: !ParserChoice
  , pcDiscourse              :: !DiscourseChoice
  , pcStructure              :: !StructureChoice
  , pcMeasureRawCKY          :: !Bool
  , pcStrictConfig           :: !StrictConfig
  , pcReportUnusedDirectives :: !Bool
  }
  deriving stock (Eq, Show)

defaultPipelineConfig :: PipelineConfig
defaultPipelineConfig = PipelineConfig
  { pcParser                 = UseChartNF
  , pcDiscourse              = UseHybridDiscourse
  , pcStructure              = UseHybridStructure
  , pcMeasureRawCKY          = False
  , pcStrictConfig           = defaultStrictConfig
  , pcReportUnusedDirectives = False
  }

data SectionAnalysis = SectionAnalysis
  { saRawSection   :: !RawSection
  , saTokenStreams :: ![[Token]]
  , saSentences    :: ![SentenceLF]
  , saChartStats   :: ![ChartStats]
  , saSRStats      :: ![SRStats]
  , saCentering    :: !DiscourseResult
  , saEntityGrid   :: !EntityGridResult
  , saDiagnostics  :: ![Diagnostic]
  }
  deriving stock (Eq, Show)

data FileReport = FileReport
  { frFilePath         :: !FilePath
  , frSymbolCount      :: !Int
  , frSections         :: ![SectionAnalysis]
  , frStructure        :: !StructureResult
  , frDiagnostics      :: ![Diagnostic]
  , frUnusedDirectives :: ![SuppressionDirective]
  }
  deriving stock (Eq, Show)

data ComparisonSummary = ComparisonSummary
  { cmpNumSentences           :: !Int
  , cmpTotalRawCKYTrees       :: !Int
  , cmpTotalEisnerNFTrees     :: !Int
  , cmpTotalSemClassesChart   :: !Int
  , cmpTotalChartEdges        :: !Int
  , cmpSRGreedyCoverage       :: !Int -- ^ Sentences parsed by deterministic beam=1 SR
  , cmpSRBeam16Coverage       :: !Int -- ^ Sentences parsed by beam=16 SR
  , cmpChartCoverage          :: !Int -- ^ Sentences parsed as full root S by CKY NF
  , cmpSRTotalStatesBeam16    :: !Int
  , cmpSRShiftReduceConflicts :: !Int
  , cmpCenteringDiags         :: ![Diagnostic]
  , cmpEntityGridDiags        :: ![Diagnostic]
  , cmpAvgEntityGridScore     :: !Double
  , cmpJaccardGiniResult      :: !StructureResult
  , cmpSortalJSDResult        :: !StructureResult
  }
  deriving stock (Eq, Show)

-- | Execute the full STRICT type-checking & static-analysis pipeline on a
-- Markdown or plain-text document under base repository symbol table \Gamma_0
-- and project 'StrictConfig'.
analyzeDocument
  :: PipelineConfig
  -> SymbolTable
  -> FilePath
  -> Text
  -> FileReport
analyzeDocument PipelineConfig {..} symTbl fp docText
  | Map.null (stByExact symTbl) =
      let emptySigDiag = Diagnostic
            { diagCode = E000_EmptySignature
            , diagSeverity = SevError
            , diagSpan = dummySpan fp
            , diagHeadline =
                "Empty exogenous signature \\Gamma_ext: no source declarations or `strict.toml` found"
            , diagExplanation =
                "Rule T-SigNonEmpty forbids type-checking prose under an empty closed-world "
                <> "signature \\Gamma_ext = \\emptyset (and inline Markdown `code` spans are "
                <> "never trusted as self-declarations). Point `--repo` at a codebase or run "
                <> "`strict init` to generate a `strict.toml` manifest."
            , diagAlgorithm = "Exogenous Signature Guard (T-SigNonEmpty)"
            , diagPatches = []
            }
          emptyStats = StructureStats 0 [] [] 0.0 1.0 0.0 1.0 []
          finalDiags = applyRulePolicy (scRules pcStrictConfig) [emptySigDiag]
      in FileReport
           { frFilePath         = fp
           , frSymbolCount      = 0
           , frSections         = []
           , frStructure        = StructureResult [] emptyStats
           , frDiagnostics      = finalDiags
           , frUnusedDirectives = []
           }
  | otherwise =
      let cfg         = pcStrictConfig
          thresh      = scThresholds cfg
          rulePol     = scRules cfg
          pm          = parseCommonMarkDocument fp docText
          rawSections =
            [ RawSection (psecLevel ps) (psecTitle ps) (psecTitleSpan ps) (psecSegments ps)
            | ps <- pmSections pm
            , not (shouldIgnoreSection (scSections cfg) (psecTitle ps))
            ]
          roledSecs   = assignEffectiveRoles rawSections
          secAnalyses = map (uncurry (analyzeOneSection cfg tblWithSelf)) roledSecs

          treeInputs =
            [ ( saRawSection sa
              , (saSentences sa, sum (map length (saTokenStreams sa)))
              )
            | sa <- secAnalyses
            ]
          secTree = buildSectionTree fp treeInputs
          structRes = case pcStructure of
            UseJaccardGini -> analyzeStructureJaccardGiniWith thresh secTree
            UseSortalJSD   -> analyzeStructureJSDWith thresh secTree
            UseHybridStructure ->
              let r1 = analyzeStructureJaccardGiniWith thresh secTree
                  r2 = analyzeStructureJSDWith thresh secTree
              in r1 { srDiagnostics = dedupDiags (srDiagnostics r1 <> srDiagnostics r2) }

          rawDiags =
            dedupDiags
              $ concatMap saDiagnostics secAnalyses
              <> srDiagnostics structRes

          (suppressedDiags, unusedDirs, badDirDiags) =
            applyInlineDirectives rulePol (pmDirectives pm) rawDiags

          policiedDiags = applyRulePolicy rulePol suppressedDiags
          unusedDiags   =
            if pcReportUnusedDirectives
              then map mkUnusedDirectiveDiag unusedDirs
              else []
          finalDiags =
            sortOn (\d -> (spanStart (diagSpan d), diagCode d))
              (policiedDiags <> badDirDiags <> unusedDiags)
      in FileReport
           { frFilePath         = fp
           , frSymbolCount      = Map.size (stByExact symTbl)
           , frSections         = secAnalyses
           , frStructure        = structRes
           , frDiagnostics      = finalDiags
           , frUnusedDirectives = unusedDirs
           }
  where
    tblWithSelf = symTbl

    shouldIgnoreSection :: SectionPolicy -> Text -> Bool
    shouldIgnoreSection SectionPolicy {..} title =
      let low = T.toCaseFold (T.strip title)
      in Set.member low spIgnoreHeadings

    analyzeOneSection :: StrictConfig -> SymbolTable -> SectionRole -> RawSection -> SectionAnalysis
    analyzeOneSection cfg tbl secRole rs@RawSection {..} =
      let lexPol = scLexicon cfg
          secPol = scSections cfg
          thresh = scThresholds cfg
          rawSegStreams = tokenizeProseSegments rsSegments
          unwrappedPairs =
            [ let (toks', qDiags) = analyzeAndUnwrapSentenceQuotesWith thresh lexPol tbl secRole toks0
              in ((isNewSeg, toks'), qDiags)
            | (isNewSeg, toks0) <- rawSegStreams
            ]
          segTokStreams = map fst unwrappedPairs
          quoteDiags    = concatMap snd unwrappedPairs
          tokStreams    = map snd segTokStreams
          chartOutcomes = map (parseSentenceChartNFWith lexPol tbl pcMeasureRawCKY) tokStreams
          srOutcomes = case pcParser of
            UseShiftReduce bw -> map (parseSentenceShiftReduceWith lexPol tbl bw) tokStreams
            UseChartNF        -> []

          (segSents, syntaxDiags) = case pcParser of
            UseChartNF ->
              ( [ (isNewSeg, lf)
                | ((isNewSeg, _), co) <- zip segTokStreams chartOutcomes
                , Just lf <- [poPrimaryLF co]
                ]
              , quoteDiags <> concatMap poDiagnostics chartOutcomes
              )
            UseShiftReduce _ ->
              let pickSent ((isNewSeg, _), (co, sro)) = case sroPrimaryLF sro of
                    Just lf -> (Just (isNewSeg, lf), sroDiagnostics sro)
                    Nothing -> (fmap (isNewSeg,) (poPrimaryLF co), poDiagnostics co)
                  picked = zipWith (curry pickSent) segTokStreams (zip chartOutcomes srOutcomes)
              in (mapMaybe fst picked, quoteDiags <> concatMap snd picked)

          parsedSents = map snd segSents
          infoDiags   = concatMap (checkSentenceInformativeness tbl) parsedSents
          centRes     = analyzeSectionDiscourseWith secPol tbl rsTitle segSents
          gridRes     = analyzeEntityGridSegmented tbl (drBoundMetaphors centRes) fp segSents

          discDiags = case pcDiscourse of
            UseCenteringQUD    -> drDiagnostics centRes
            UseEntityGrid      -> egrDiagnostics gridRes
            UseHybridDiscourse -> drDiagnostics centRes <> egrDiagnostics gridRes
      in SectionAnalysis
           { saRawSection   = rs
           , saTokenStreams = tokStreams
           , saSentences    = parsedSents
           , saChartStats   = map poStats chartOutcomes
           , saSRStats      = map sroStats srOutcomes
           , saCentering    = centRes
           , saEntityGrid   = gridRes
           , saDiagnostics  = dedupDiags (syntaxDiags <> infoDiags <> discDiags)
           }

dedupDiags :: [Diagnostic] -> [Diagnostic]
dedupDiags = nubBy (\a b -> diagCode a == diagCode b && diagSpan a == diagSpan b)

-- | Evaluate inline Markdown `<!-- strict-disable* -->` pragmas against raw
-- diagnostics while refusing suppression on rules set to `LevelForbid`.
applyInlineDirectives
  :: RulePolicy
  -> [SuppressionDirective]
  -> [Diagnostic]
  -> ([Diagnostic], [SuppressionDirective], [Diagnostic])
applyInlineDirectives _ [] diags = (diags, [], [])
applyInlineDirectives rulePol directives diags =
  let (parsedDirs, badDirDiags) = partitionValidDirectives directives
      indexedDirs = zip [0 :: Int ..] parsedDirs
      (blockRanges, _open) = buildBlockRanges indexedDirs
      (keptRev, usedIndices) = foldl (evalOne indexedDirs blockRanges) ([], Set.empty) diags
      unused =
        [ sd
        | (idx, (sd, _)) <- indexedDirs
        , sdScope sd /= DirEnableBlock
        , idx `Set.notMember` usedIndices
        ]
  in (reverse keptRev, unused, badDirDiags)
  where
    partitionValidDirectives :: [SuppressionDirective] -> ([(SuppressionDirective, Set LintCode)], [Diagnostic])
    partitionValidDirectives = foldr step ([], [])
      where
        step sd (okAcc, errAcc) =
          if null (sdSelectors sd)
            then ((sd, Set.fromList allLintCodes) : okAcc, errAcc)
            else case mapM parseLintSelector (sdSelectors sd) of
              Right groups -> ((sd, Set.fromList (concat groups)) : okAcc, errAcc)
              Left errMsg  ->
                let badDiag = Diagnostic
                      { diagCode        = E101_QuotationalAbuse
                      , diagSeverity    = SevWarning
                      , diagSpan        = sdSpan sd
                      , diagHeadline    = "Invalid rule selector in inline suppression directive"
                      , diagExplanation = errMsg
                      , diagAlgorithm   = "Inline Directive Parser"
                      , diagPatches     = []
                      }
                in (okAcc, badDiag : errAcc)

    buildBlockRanges :: [(Int, (SuppressionDirective, Set LintCode))] -> ([(Int, Int, Int, Set LintCode)], [(Int, Int, Set LintCode)])
    buildBlockRanges = foldl step ([], [])
      where
        step (done, openBlocks) (idx, (sd, codes)) = case sdScope sd of
          DirDisableBlock -> (done, (idx, sdLine sd, codes) : openBlocks)
          DirEnableBlock ->
            let (matched, stillOpen) = break (\(_, _, c) -> not (Set.null (Set.intersection c codes))) openBlocks
            in case stillOpen of
                 ((startIdx, startLn, startCodes) : restOpen) ->
                   ((startIdx, startLn, sdLine sd, startCodes) : done, reverse matched <> restOpen)
                 [] -> (done, openBlocks)
          _ -> (done, openBlocks)

    -- Include unclosed disable blocks extending to EOF
    unclosedBlocks :: [(Int, (SuppressionDirective, Set LintCode))] -> [(Int, Int, Set LintCode)]
    unclosedBlocks = snd . buildBlockRanges

    evalOne
      :: [(Int, (SuppressionDirective, Set LintCode))]
      -> [(Int, Int, Int, Set LintCode)]
      -> ([Diagnostic], Set Int)
      -> Diagnostic
      -> ([Diagnostic], Set Int)
    evalOne indexedDirs closedBlocks (acc, usedSet) d =
      let dLn = posLine (spanStart (diagSpan d))
          code = diagCode d
          unclosed = unclosedBlocks indexedDirs
          matchingPointDirs =
            [ idx
            | (idx, (sd, codes)) <- indexedDirs
            , code `Set.member` codes
            , case sdScope sd of
                DirDisableFile     -> True
                DirDisableNextLine -> dLn == sdLine sd + 1
                DirDisableLine     -> dLn == sdLine sd
                _                  -> False
            ]
          matchingClosed =
            [ idx
            | (idx, startLn, endLn, codes) <- closedBlocks
            , code `Set.member` codes
            , dLn >= startLn && dLn <= endLn
            ]
          matchingOpen =
            [ idx
            | (idx, startLn, codes) <- unclosed
            , code `Set.member` codes
            , dLn >= startLn
            ]
          matches = matchingPointDirs <> matchingClosed <> matchingOpen
      in case matches of
           [] -> (d : acc, usedSet)
           _
             | isRuleForbidden rulePol code ->
                 let d' = d
                       { diagExplanation =
                           diagExplanation d
                           <> " [forbid: inline suppression ignored by project policy]"
                       }
                 in (d' : acc, foldr Set.insert usedSet matches)
             | otherwise ->
                 (acc, foldr Set.insert usedSet matches)

mkUnusedDirectiveDiag :: SuppressionDirective -> Diagnostic
mkUnusedDirectiveDiag SuppressionDirective {..} = Diagnostic
  { diagCode        = E101_QuotationalAbuse
  , diagSeverity    = SevWarning
  , diagSpan        = sdSpan
  , diagHeadline    = "Unused inline suppression directive (`strict-disable` matched 0 violations)"
  , diagExplanation =
      "Suppression comment on line " <> T.pack (show sdLine)
      <> " did not match any emitted diagnostic and can be removed."
  , diagAlgorithm   = "Inline Directive Audit (--report-unused-directives)"
  , diagPatches     = []
  }

-- | Compute each section's effective genre 'SectionRole', inheriting procedural
-- Lifecycle / Catalog / Paratext context from enclosing parent headings when a
-- subsection heading is otherwise generic.
assignEffectiveRoles :: [RawSection] -> [(SectionRole, RawSection)]
assignEffectiveRoles secs =
  let numH1 = length [ () | rs <- secs, rsLevel rs == 1 ]
      go _ [] = []
      go stack (rs : rest) =
        let lvl      = rsLevel rs
            popped   = dropWhile (\(l, _) -> lvl > 0 && l >= lvl) stack
            ownRole  = classifyHeadingRole numH1 lvl (rsTitle rs)
            effRole  = case (ownRole, popped) of
              (RoleConceptual, (_, parentRole) : _)
                | parentRole `notElem` [RoleConceptual, RoleDocRoot] -> parentRole
              _ -> ownRole
            stack'   = if lvl > 0 then (lvl, effRole) : popped else popped
        in (effRole, rs) : go stack' rest
  in go [] secs

-- | Head-to-head algorithmic evaluation across a document:
--   * Syntax: Unconstrained CKY vs Eisner Normal-Form CKY vs Greedy SR (beam=1) vs Beam SR (beam=16)
--   * Discourse: Dynamic DRT + Centering + QUD vs Barzilay-Lapata Entity Grid
--   * Structure: Neo-Davidsonian Jaccard/Gini vs Topical Referent-Sort JSD
compareAlgorithmsOnDoc
  :: SymbolTable
  -> FilePath
  -> Text
  -> ComparisonSummary
compareAlgorithmsOnDoc symTbl fp docText =
  let pm          = parseCommonMarkDocument fp docText
      rawSections =
        [ RawSection (psecLevel ps) (psecTitle ps) (psecTitleSpan ps) (psecSegments ps)
        | ps <- pmSections pm
        ]
      roledSecs   = assignEffectiveRoles rawSections
      perSection  =
        [ let rawSegToks = tokenizeProseSegments (rsSegments rs)
              segToks    =
                [ (b, fst (analyzeAndUnwrapSentenceQuotesWith defaultThresholdConfig emptyLexiconPolicy symTbl secRole ts))
                | (b, ts) <- rawSegToks
                ]
              tokStreams = map snd segToks
              chartOuts  = map (parseSentenceChartNF symTbl True) tokStreams
              sr1Outs    = map (parseSentenceShiftReduce symTbl 1) tokStreams
              sr16Outs   = map (parseSentenceShiftReduce symTbl 16) tokStreams
              segSents   = [ (b, lf) | ((b, _), co) <- zip segToks chartOuts, Just lf <- [poPrimaryLF co] ]
              sents      = map snd segSents
              centRes    = analyzeSectionDiscourse symTbl (rsTitle rs) segSents
              gridRes    = analyzeEntityGridSegmented symTbl (drBoundMetaphors centRes) fp segSents
          in (rs, tokStreams, chartOuts, sr1Outs, sr16Outs, sents, centRes, gridRes)
        | (secRole, rs) <- roledSecs
        ]
      allChartStats = concat [ map poStats co | (_, _, co, _, _, _, _, _) <- perSection ]
      allSR1Stats   = concat [ map sroStats s1 | (_, _, _, s1, _, _, _, _) <- perSection ]
      allSR16Stats  = concat [ map sroStats s16 | (_, _, _, _, s16, _, _, _) <- perSection ]

      treeInputs =
        [ (rs, (sents, sum (map length ts)))
        | (rs, ts, _, _, _, sents, _, _) <- perSection
        ]
      secTree = buildSectionTree fp treeInputs
      jgRes   = analyzeStructureJaccardGini secTree
      jsdRes  = analyzeStructureJSD secTree

      gridScores = [ egrCoherenceScore gr | (_, _, _, _, _, sents, _, gr) <- perSection, length sents >= 2 ]
      avgGrid    = if null gridScores then 1.0 else sum gridScores / fromIntegral (length gridScores)
  in ComparisonSummary
       { cmpNumSentences           = length allChartStats
       , cmpTotalRawCKYTrees       = sum (map csRawCKYRootParses allChartStats)
       , cmpTotalEisnerNFTrees     = sum (map csEisnerNFRootParses allChartStats)
       , cmpTotalSemClassesChart   = sum (map csSemanticClasses allChartStats)
       , cmpTotalChartEdges        = sum (map csTotalChartEdges allChartStats)
       , cmpSRGreedyCoverage       = length [() | s <- allSR1Stats, srsCompletedParses s > 0]
       , cmpSRBeam16Coverage       = length [() | s <- allSR16Stats, srsCompletedParses s > 0]
       , cmpChartCoverage          = length [() | c <- allChartStats, not (csRecoveredFallback c)]
       , cmpSRTotalStatesBeam16    = sum (map srsStatesExplored allSR16Stats)
       , cmpSRShiftReduceConflicts = sum (map srsShiftReduceConflicts allSR16Stats)
       , cmpCenteringDiags         = concat [ drDiagnostics cr | (_, _, _, _, _, _, cr, _) <- perSection ]
       , cmpEntityGridDiags        = concat [ egrDiagnostics gr | (_, _, _, _, _, _, _, gr) <- perSection ]
       , cmpAvgEntityGridScore     = avgGrid
       , cmpJaccardGiniResult      = jgRes
       , cmpSortalJSDResult        = jsdRes
       }

-- | Render a structured specialist telemetry table comparing all implemented
-- syntactic, discourse, and structural algorithms.
renderComparisonReport :: FilePath -> ComparisonSummary -> Text
renderComparisonReport fp ComparisonSummary {..} =
  let compressionRatio :: Double
      compressionRatio =
        if cmpTotalEisnerNFTrees == 0
          then 1.0
          else fromIntegral cmpTotalRawCKYTrees / fromIntegral cmpTotalEisnerNFTrees
      stStats = srStats cmpJaccardGiniResult
      roleLines =
        [ "  * [" <> renderSectionRole r <> "] " <> title
        | (title, r) <- ssSectionRoles stStats
        ]
      pairLines =
        [ "  * \"" <> spmLeftTitle pm <> "\" vs \"" <> spmRightTitle pm
          <> "\" [" <> T.pack (show (spmRelation pm)) <> "]:  Jaccard = "
          <> showDbl (spmJaccard pm)
          <> "  |  JSD = " <> showDbl (spmJSD pm) <> " bits"
          <> "  (shared=" <> T.pack (show (spmSharedCount pm)) <> ")"
        | pm <- ssPairMetrics stStats
        ]
  in T.unlines $
       [ "================================================================================"
       , "STRICT Algorithmic Comparison Report -- " <> T.pack fp
       , "================================================================================"
       , ""
       , "1. Categorial Parsing & Spurious-Ambiguity Elimination (" <> T.pack (show cmpNumSentences) <> " sentences)"
       , "--------------------------------------------------------------------------------"
       , "  Unconstrained CKY root derivations    : " <> T.pack (show cmpTotalRawCKYTrees)
       , "  Eisner (1996) Normal-Form derivations : " <> T.pack (show cmpTotalEisnerNFTrees)
         <> "  (spurious-ambiguity compression: " <> showDbl compressionRatio <> "x)"
       , "  SemSig alpha-quotiented LF classes    : " <> T.pack (show cmpTotalSemClassesChart)
       , "  CKY Normal-Form full-S coverage       : " <> T.pack (show cmpChartCoverage) <> "/" <> T.pack (show cmpNumSentences)
         <> "  (" <> T.pack (show cmpTotalChartEdges) <> " total chart edges)"
       , "  Shift-Reduce Greedy (beam=1) coverage : " <> T.pack (show cmpSRGreedyCoverage) <> "/" <> T.pack (show cmpNumSentences)
       , "  Shift-Reduce Agenda (beam=16) coverage: " <> T.pack (show cmpSRBeam16Coverage) <> "/" <> T.pack (show cmpNumSentences)
         <> "  (" <> T.pack (show cmpSRTotalStatesBeam16) <> " configurations, "
         <> T.pack (show cmpSRShiftReduceConflicts) <> " S/R conflicts)"
       , ""
       , "2. Discourse Coherence & Pragmatic Licensing"
       , "--------------------------------------------------------------------------------"
       , "  Dynamic DRT + Centering + Roberts QUD : " <> T.pack (show (length cmpCenteringDiags)) <> " violation(s)"
         <> summarizeCodes cmpCenteringDiags
       , "  Barzilay-Lapata (2008) Entity Grid    : " <> T.pack (show (length cmpEntityGridDiags)) <> " violation(s)"
         <> "  (mean salience continuity Phi_EG = " <> showDbl cmpAvgEntityGridScore <> ")"
       , ""
       , "3. Genre- & RST-Typed Document Section Partitioning"
       , "--------------------------------------------------------------------------------"
       , "  Global H1 Pi-bound topic (T_global)   : {" <> T.intercalate ", " (ssGlobalTopics stStats) <> "}"
       , "  Neo-Davidsonian Jaccard + Gini Skew   : "
         <> T.pack (show (length (srDiagnostics cmpJaccardGiniResult))) <> " violation(s)"
         <> "  (max peer Jaccard = " <> showDbl (ssMaxJaccardOverlap stStats)
         <> ", max peer Gini = " <> showDbl (ssMaxGiniImbalance stStats) <> ")"
       , "  Lexicalized JSD + Shannon Evenness    : "
         <> T.pack (show (length (srDiagnostics cmpSortalJSDResult))) <> " violation(s)"
         <> "  (min peer JSD = " <> showDbl (ssMinSiblingJSD stStats)
         <> " bits, min H_norm = " <> showDbl (ssMinNormalizedEntropy stStats) <> ")"
       ]
       <> (if null roleLines then [] else "" : "  Inferred Discourse Module Types (RST / Swalesian Genre):" : roleLines)
       <> (if null pairLines then [] else "" : "  Sibling Partition Pair Telemetry:" : pairLines)
  where
    summarizeCodes [] = ""
    summarizeCodes ds =
      "  [" <> T.intercalate ", " (map (lintCodeTag . diagCode) ds) <> "]"

    showDbl x =
      let n = round (x * 100) :: Int
      in T.pack (show (n `div` 100)) <> "."
         <> T.justifyRight 2 '0' (T.pack (show (abs n `mod` 100)))

-- | Render lexical supertags, logical forms, Centering traces, QUD state, and
-- Barzilay-Lapata Entity Grids for inspection (`strict dump-types`).
renderTypeDump :: SymbolTable -> FilePath -> Text -> Text
renderTypeDump symTbl fp docText =
  let rep    = analyzeDocument (defaultPipelineConfig { pcMeasureRawCKY = True }) symTbl fp docText
  in T.unlines $
       [ "=== Static Signature \\Gamma (" <> T.pack (show (frSymbolCount rep)) <> " grounded symbols) ==="
       , T.intercalate ", "
           [ unSymbolId (symId e) <> ":" <> T.pack (show (symSort e))
           | e <- take 20 (Map.elems (stByExact symTbl))
           ]
       , ""
       ]
       <> concatMap (dumpSection symTbl) (frSections rep)
  where
    dumpSection :: SymbolTable -> SectionAnalysis -> [Text]
    dumpSection tbl SectionAnalysis {..} =
      [ "### Section: " <> rsTitle saRawSection <> " (level " <> T.pack (show (rsLevel saRawSection)) <> ")"
      ]
      <> concat
           [ [ "  [S" <> T.pack (show idx) <> "] Tokens & Primary Supertags:"
             , "    " <> T.intercalate "  "
                 [ tokSurface t <> " :: " <> maybe "?" (renderCat . drvCat) (safeHead tags)
                 | (t, tags) <- zip toks (supertagSentence tbl toks)
                 ]
             ]
           | (idx, toks) <- zip [1 :: Int ..] saTokenStreams
           ]
      <> [ "  [LF " <> T.pack (show idx) <> "] " <> T.pack (show (sentenceSemSig s))
         | (idx, s) <- zip [1 :: Int ..] saSentences
         ]
      <> [ "  [Centering] S" <> T.pack (show (stIndex tr))
           <> ": Trans=" <> T.pack (show (stTransition tr))
           <> "  Cp=" <> fromMaybe "none" (stPrefCp tr)
           <> "  Cb=" <> fromMaybe "bot" (stBackwardCb tr)
           <> "  QUD={" <> T.intercalate "," (take 6 (toListSet (stActiveQUD tr))) <> "}"
         | tr <- drTraces saCentering
         ]
      <> [ "  [Entity Grid] (Phi_EG = " <> T.pack (show (egrCoherenceScore saEntityGrid)) <> "):"
         , indentBlock "    " (renderEntityGridTable saEntityGrid)
         ]

    safeHead []      = Nothing
    safeHead (x : _) = Just x

    toListSet = foldr (:) []

    indentBlock pref txt =
      T.unlines [ pref <> l | l <- T.lines txt ]
