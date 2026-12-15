{-# LANGUAGE DataKinds, GADTs, KindSignatures, NamedFieldPuns #-}

-- | End-to-end static analysis orchestrator, inline suppression directive
-- evaluator, rule policy enforcer, and multi-algorithm comparative evaluation
-- harness for STRICT.
module Strict.Pipeline
  ( NonEmptySymbolTable (..)
  , SignatureCheckError (..)
  , renderSignatureCheckError
  , validateSymbolTable
  , DocumentParseError (..)
  , renderDocumentParseError
  , parseDocument
  , PipelineError (..)
  , renderPipelineError
  , ParserChoice (..)
  , DiscourseChoice (..)
  , StructureChoice (..)
  , PipelineConfig (..)
  , defaultPipelineConfig
  , SectionAnalysis (..)
  , FileReport (..)
  , ComparisonSummary (..)
  , SectionCompareRow (..)
  , PendingSegmentStart (..)
  , splitSegmentSteps
  , DirectiveId (..)
  , DirectiveIssue (..)
  , ClosedCodeRange (..)
  , OpenCodeRange (..)
  , BlockAutomatonState (..)
  , IndexedDirective (..)
  , DirectiveEvalResult (..)
  , DirectivePhase (..)
  , DirectiveTable (..)
  , HeadingRoleFrame (..)
  , assignEffectiveRoles
  , applyInlineDirectives
  , applyInlineDirectivesDetailed
  , analyzeSignedDocument
  , analyzeDocumentChecked
  , analyzeDocument
  , compareAlgorithmsOnDocChecked
  , compareAlgorithmsOnDoc
  , renderComparisonReport
  , renderTypeDump
  ) where

import Data.List (nubBy, sortOn)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config
  ( LatexPolicy
  , RulePolicy
  , SectionPolicy (..)
  , StrictConfig (..)
  , applyRulePolicy
  , defaultStrictConfig
  , defaultThresholdConfig
  , emptyLatexPolicy
  , emptyLexiconPolicy
  , isRuleForbidden
  )
import Strict.Discourse.CenteringQUD
  ( DiscourseResult (..)
  , SegmentStep (..)
  , SentenceTrace (..)
  , analyzeSectionDiscourse
  , analyzeSectionDiscourseFor
  )
import Strict.Discourse.EntityGrid
  ( EntityGridResult (..)
  , analyzeEntityGridSegmented
  , renderEntityGridTable
  )
import Strict.Document.Types
  ( DirectiveScope (..)
  , DocumentFormat (..)
  , ParsedDocument (..)
  , ParsedSection (..)
  , SuppressionDirective (..)
  , detectDocumentFormat
  , psecLevel
  , psecTitle
  , psecTitleSpan
  )
import Strict.Env.SymbolTable (SymbolEntry (..), SymbolTable (..))
import Strict.LaTeX.Parser
  ( LaTeXParseError (..)
  , latexErrorSpan
  , parseLaTeXDocumentWith
  , renderLaTeXParseError
  )
import Strict.Lexicon.Supertagger
  ( SegmentBoundary (..)
  , SegmentedSentence (..)
  , Token (..)
  , supertagSentence
  , tokenizeProseSegments
  )
import Strict.Markdown.CommonMark
  ( MarkdownParseError (..)
  , markdownToParsedDocument
  , parseCommonMarkDocument
  , renderMarkdownParseError
  )
import Strict.Pragmatics.Informativeness (checkSentenceInformativenessFor)
import Strict.Semantics.LogicalForm (SentenceLF, sentenceSemSig)
import Strict.Semantics.Sort (unSymbolId)
import Strict.Structure.SectionTree
  ( RawSection (..)
  , SectionRole (..)
  , SiblingPairMetric (..)
  , StructureResult (..)
  , StructureStats (..)
  , analyzeStructureJSD
  , analyzeStructureJSDWith
  , analyzeStructureJaccardGini
  , analyzeStructureJaccardGiniWith
  , buildSectionTree
  , classifyHeadingRole
  , renderSectionRole
  )
import Strict.Syntax.CCG (Deriv (..), renderCat)
import Strict.Syntax.ChartNF
  ( ChartStats (..)
  , ParseOutcome (..)
  , parseSentenceChartNF
  , parseSentenceChartNFWith
  , poPrimaryLF
  )
import Strict.Syntax.Quotation (analyzeAndUnwrapSentenceQuotesFor)
import Strict.Syntax.ShiftReduce
  ( BeamWidth
  , SROutcome (..)
  , SRStats (..)
  , beamWidth1
  , beamWidth16
  , parseSentenceShiftReduce
  , parseSentenceShiftReduceWith
  , sroPrimaryLF
  )
import Strict.Types.Span
  ( Diagnostic (..)
  , LintCode (..)
  , LintSelectorError
  , Pos (..)
  , Severity (..)
  , Span (..)
  , allLintCodes
  , dummySpan
  , lintCodeTag
  , parseLintSelector
  , renderLintSelectorError
  )

-- | Proof-carrying wrapper witnessing a non-empty exogenous symbol table.
newtype NonEmptySymbolTable = NonEmptySymbolTable
  { unNonEmptySymbolTable :: SymbolTable
  }
  deriving stock (Eq, Show)

-- | Failure raised when the exogenous repository signature \Gamma_ext is empty.
newtype SignatureCheckError
  = EmptyExogenousSignature FilePath
  deriving stock (Eq, Show)

-- | Render a 'SignatureCheckError' into human-readable text.
renderSignatureCheckError :: SignatureCheckError -> Text
renderSignatureCheckError = \case
  EmptyExogenousSignature fp ->
    "Empty exogenous signature \\Gamma_ext for \"" <> T.pack fp
    <> "\": no source declarations or `strict.toml` found"

-- | Validate that an exogenous 'SymbolTable' is non-empty prior to linting.
validateSymbolTable
  :: FilePath
  -> SymbolTable
  -> Either SignatureCheckError NonEmptySymbolTable
validateSymbolTable fp symTbl
  | Map.null (stByExact symTbl) = Left (EmptyExogenousSignature fp)
  | otherwise                   = Right (NonEmptySymbolTable symTbl)

-- | Format-dispatched frontend syntax error sum covering CommonMark and LaTeX.
data DocumentParseError
  = DocMarkdownParseError !MarkdownParseError
  | DocLaTeXParseError !LaTeXParseError
  deriving stock (Eq, Show)

-- | Render a 'DocumentParseError' into human-readable diagnostic text.
renderDocumentParseError :: DocumentParseError -> Text
renderDocumentParseError = \case
  DocMarkdownParseError mdErr -> renderMarkdownParseError mdErr
  DocLaTeXParseError texErr   -> renderLaTeXParseError texErr

-- | Dispatch a source document by path extension into either the tagless-final
-- CommonMark frontend or the modal LaTeX frontend.
parseDocument
  :: LatexPolicy
  -> FilePath
  -> Text
  -> Either DocumentParseError ParsedDocument
parseDocument latexPol fp docText =
  case detectDocumentFormat fp of
    FormatMarkdown ->
      case parseCommonMarkDocument fp docText of
        Left mdErr -> Left (DocMarkdownParseError mdErr)
        Right pm   -> Right (markdownToParsedDocument pm)
    FormatLaTeX ->
      case parseLaTeXDocumentWith latexPol fp docText of
        Left texErr -> Left (DocLaTeXParseError texErr)
        Right pd    -> Right pd

-- | Explicit sum of pre-analysis pipeline failures.
data PipelineError
  = PipeEmptySignature !SignatureCheckError
  | PipeMarkdownError !MarkdownParseError
  | PipeLaTeXError !LaTeXParseError
  deriving stock (Eq, Show)

-- | Render a 'PipelineError' into human-readable text.
renderPipelineError :: PipelineError -> Text
renderPipelineError = \case
  PipeEmptySignature sigErr -> renderSignatureCheckError sigErr
  PipeMarkdownError mdErr   -> renderMarkdownParseError mdErr
  PipeLaTeXError texErr     -> renderLaTeXParseError texErr

data ParserChoice
  = UseChartNF
  | UseShiftReduce !BeamWidth -- ^ Positive Shift-Reduce agenda beam width (e.g. 'beamWidth1', 'beamWidth16')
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
  , saTokenStreams :: ![NonEmpty Token]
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

-- | Named per-section comparative telemetry row.
data SectionCompareRow = SectionCompareRow
  { scrRawSection   :: !RawSection
  , scrTokenStreams :: ![NonEmpty Token]
  , scrChartOuts    :: ![ParseOutcome]
  , scrSR1Outs      :: ![SROutcome]
  , scrSR16Outs     :: ![SROutcome]
  , scrSentences    :: ![SentenceLF]
  , scrCentering    :: !DiscourseResult
  , scrEntityGrid   :: !EntityGridResult
  }
  deriving stock (Eq, Show)

-- | Unwrapped sentence tokens paired with their segment boundary and quotation diagnostics.
data UnwrappedSentence = UnwrappedSentence
  { usBoundary   :: !SegmentBoundary
  , usTokens     :: !(NonEmpty Token)
  , usQuoteDiags :: ![Diagnostic]
  }
  deriving stock (Eq, Show)

-- | Latch tracking whether an unparsed sentence opened a new discourse segment
-- that the next successfully parsed sentence in that segment must inherit.
data PendingSegmentStart
  = NoPendingStart
  | PendingStart
  deriving stock (Eq, Show)

data StepBuildState = StepBuildState
  { sbsLatch    :: !PendingSegmentStart
  , sbsStepsRev :: ![SegmentStep]
  }
  deriving stock (Eq, Show)

data SplitSegState
  = SplitEmpty
  | SplitBuilding !(NonEmpty SentenceLF) ![NonEmpty SentenceLF]
  deriving stock (Eq, Show)

buildSegmentSteps :: [(SegmentBoundary, Maybe SentenceLF)] -> [SegmentStep]
buildSegmentSteps = reverse . sbsStepsRev . L.foldl' step (StepBuildState NoPendingStart [])
  where
    step :: StepBuildState -> (SegmentBoundary, Maybe SentenceLF) -> StepBuildState
    step StepBuildState { sbsLatch, sbsStepsRev } (bnd, mLF) =
      let nextLatch = case bnd of
            SegmentStart        -> PendingStart
            SegmentContinuation -> sbsLatch
      in case mLF of
           Nothing -> StepBuildState nextLatch sbsStepsRev
           Just lf -> case nextLatch of
             PendingStart ->
               StepBuildState NoPendingStart (StepStartSegment lf : sbsStepsRev)
             NoPendingStart ->
               StepBuildState NoPendingStart (StepContinueSegment lf : sbsStepsRev)

segmentStepLF :: SegmentStep -> SentenceLF
segmentStepLF = \case
  StepStartSegment lf    -> lf
  StepContinueSegment lf -> lf

-- | Partition sequential 'SegmentStep's into contiguous 'NonEmpty SentenceLF'
-- discourse segments for Barzilay-Lapata Entity Grid analysis.
splitSegmentSteps :: [SegmentStep] -> [NonEmpty SentenceLF]
splitSegmentSteps steps =
  case L.foldl' step SplitEmpty steps of
    SplitEmpty -> []
    SplitBuilding curRev doneRev ->
      reverse (NE.reverse curRev : doneRev)
  where
    step :: SplitSegState -> SegmentStep -> SplitSegState
    step acc segStep = case segStep of
      StepStartSegment s -> case acc of
        SplitEmpty ->
          SplitBuilding (s :| []) []
        SplitBuilding curRev doneRev ->
          SplitBuilding (s :| []) (NE.reverse curRev : doneRev)
      StepContinueSegment s -> case acc of
        SplitEmpty ->
          SplitBuilding (s :| []) []
        SplitBuilding curRev doneRev ->
          SplitBuilding (NE.cons s curRev) doneRev

emptyStructureResult :: StructureResult
emptyStructureResult =
  StructureResult [] (StructureStats 0 [] [] 0.0 1.0 0.0 1.0 [])

emptyFailureReport :: FilePath -> Int -> [Diagnostic] -> FileReport
emptyFailureReport fp symCount diags = FileReport
  { frFilePath         = fp
  , frSymbolCount      = symCount
  , frSections         = []
  , frStructure        = emptyStructureResult
  , frDiagnostics      = diags
  , frUnusedDirectives = []
  }

mkDocumentSyntaxDiag :: DocumentParseError -> Diagnostic
mkDocumentSyntaxDiag = \case
  DocMarkdownParseError mdErr ->
    let fp = case mdErr of
          CommonMarkSyntaxError errFp _msg -> errFp
    in Diagnostic
         { diagCode        = E101_QuotationalAbuse
         , diagSeverity    = SevError
         , diagSpan        = dummySpan fp
         , diagHeadline    = "CommonMark syntax error while parsing Markdown document"
         , diagExplanation = renderMarkdownParseError mdErr
         , diagAlgorithm   = "CommonMark Tagless-Final Parser"
         , diagPatches     = []
         }
  DocLaTeXParseError texErr ->
    Diagnostic
      { diagCode        = E101_QuotationalAbuse
      , diagSeverity    = SevError
      , diagSpan        = latexErrorSpan texErr
      , diagHeadline    = "LaTeX structural syntax error while parsing .tex document"
      , diagExplanation = renderLaTeXParseError texErr
      , diagAlgorithm   = "Modal LaTeX Structural Parser"
      , diagPatches     = []
      }

-- | Execute the full STRICT type-checking & static-analysis pipeline on a
-- validated non-empty exogenous symbol table, returning 'Left' on CommonMark
-- or LaTeX syntax failure.
analyzeSignedDocument
  :: PipelineConfig
  -> NonEmptySymbolTable
  -> FilePath
  -> Text
  -> Either DocumentParseError FileReport
analyzeSignedDocument
  PipelineConfig
    { pcParser
    , pcDiscourse
    , pcStructure
    , pcMeasureRawCKY
    , pcStrictConfig
    , pcReportUnusedDirectives
    }
  (NonEmptySymbolTable symTbl)
  fp
  docText = do
    pd <- parseDocument (scLatex pcStrictConfig) fp docText
    let docFmt  = pdFormat pd
        thresh  = scThresholds pcStrictConfig
        rulePol = scRules pcStrictConfig
        secPol  = scSections pcStrictConfig
        rawSections =
          [ RawSection
              { rsLevel     = psecLevel ps
              , rsTitle     = psecTitle ps
              , rsTitleSpan = psecTitleSpan ps
              , rsSegments  = psecSegments ps
              }
          | ps <- pdSections pd
          , not (shouldIgnoreSection secPol (psecTitle ps))
          ]
        roledSecs   = assignEffectiveRoles rawSections
        secAnalyses = map (uncurry (analyzeOneSection docFmt pcStrictConfig symTbl)) roledSecs

        treeInputs =
          [ ( saRawSection sa
            , (saSentences sa, sum (map NE.length (saTokenStreams sa)))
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
            $ pdDiagnostics pd
            <> concatMap saDiagnostics secAnalyses
            <> srDiagnostics structRes

        DirectiveEvalResult
          { derKeptDiagnostics
          , derUnused
          , derSelectorDiags
          } = applyInlineDirectivesDetailed rulePol (pdDirectives pd) rawDiags

        policiedDiags = applyRulePolicy rulePol derKeptDiagnostics
        unusedDiags   =
          if pcReportUnusedDirectives
            then map mkUnusedDirectiveDiag derUnused
            else []
        finalDiags =
          sortOn (\d -> (spanStart (diagSpan d), diagCode d))
            (policiedDiags <> derSelectorDiags <> unusedDiags)
    Right FileReport
      { frFilePath         = fp
      , frSymbolCount      = Map.size (stByExact symTbl)
      , frSections         = secAnalyses
      , frStructure        = structRes
      , frDiagnostics      = finalDiags
      , frUnusedDirectives = derUnused
      }
  where
    shouldIgnoreSection :: SectionPolicy -> Text -> Bool
    shouldIgnoreSection SectionPolicy { spIgnoreHeadings } title =
      let low = T.toCaseFold (T.strip title)
      in Set.member low spIgnoreHeadings

    analyzeOneSection :: DocumentFormat -> StrictConfig -> SymbolTable -> SectionRole -> RawSection -> SectionAnalysis
    analyzeOneSection docFmt cfg tbl secRole rs@RawSection { rsTitle, rsSegments } =
      let lexPol = scLexicon cfg
          secPol = scSections cfg
          thresh = scThresholds cfg
          rawSegSents = tokenizeProseSegments rsSegments
          unwrappedSents =
            [ UnwrappedSentence
                { usBoundary   = ssBoundary
                , usTokens     = toks'
                , usQuoteDiags = qDiags
                }
            | SegmentedSentence { ssBoundary, ssTokens } <- rawSegSents
            , let (toks', qDiags) =
                    analyzeAndUnwrapSentenceQuotesFor docFmt thresh lexPol tbl secRole ssTokens
            ]
          quoteDiags    = concatMap usQuoteDiags unwrappedSents
          tokStreams    = map usTokens unwrappedSents
          chartOutcomes = map (parseSentenceChartNFWith lexPol tbl pcMeasureRawCKY) tokStreams
          srOutcomes = case pcParser of
            UseShiftReduce bw -> map (parseSentenceShiftReduceWith lexPol tbl bw) tokStreams
            UseChartNF        -> []

          (rawBoundLFs, syntaxDiags) = case pcParser of
            UseChartNF ->
              ( [ (usBoundary us, poPrimaryLF co)
                | (us, co) <- zip unwrappedSents chartOutcomes
                ]
              , quoteDiags <> concatMap poDiagnostics chartOutcomes
              )
            UseShiftReduce {} ->
              let pickSent UnwrappedSentence { usBoundary } (co, sro) = case sroPrimaryLF sro of
                    Just lf -> ((usBoundary, Just lf), sroDiagnostics sro)
                    Nothing -> ((usBoundary, poPrimaryLF co), poDiagnostics co)
                  picked = zipWith pickSent unwrappedSents (zip chartOutcomes srOutcomes)
              in (map fst picked, quoteDiags <> concatMap snd picked)

          segSteps    = buildSegmentSteps rawBoundLFs
          parsedSents = map segmentStepLF segSteps
          infoDiags   = concatMap (checkSentenceInformativenessFor docFmt tbl) parsedSents
          centRes     = analyzeSectionDiscourseFor docFmt secPol tbl rsTitle segSteps
          gridRes     =
            analyzeEntityGridSegmented
              tbl
              (drBoundMetaphors centRes)
              fp
              (splitSegmentSteps segSteps)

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

-- | Validate the exogenous symbol table and execute the full STRICT pipeline,
-- surfacing signature and CommonMark failures explicitly via 'PipelineError'.
analyzeDocumentChecked
  :: PipelineConfig
  -> SymbolTable
  -> FilePath
  -> Text
  -> Either PipelineError FileReport
analyzeDocumentChecked pipeCfg symTbl fp docText = do
  signedTbl <- either (Left . PipeEmptySignature) Right (validateSymbolTable fp symTbl)
  case analyzeSignedDocument pipeCfg signedTbl fp docText of
    Right rep -> Right rep
    Left docErr -> case docErr of
      DocMarkdownParseError mdErr -> Left (PipeMarkdownError mdErr)
      DocLaTeXParseError texErr   -> Left (PipeLaTeXError texErr)

-- | Execute the full STRICT type-checking & static-analysis pipeline on a
-- Markdown or plain-text document under base repository symbol table \Gamma_0
-- and project 'StrictConfig'.
analyzeDocument
  :: PipelineConfig
  -> SymbolTable
  -> FilePath
  -> Text
  -> FileReport
analyzeDocument pipeCfg@PipelineConfig { pcStrictConfig } symTbl fp docText =
  let rulePol = scRules pcStrictConfig
  in case validateSymbolTable fp symTbl of
       Left (EmptyExogenousSignature errFp) ->
         let emptySigDiag = Diagnostic
               { diagCode = E000_EmptySignature
               , diagSeverity = SevError
               , diagSpan = dummySpan errFp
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
         in emptyFailureReport errFp 0 (applyRulePolicy rulePol [emptySigDiag])
       Right signedTbl ->
         case analyzeSignedDocument pipeCfg signedTbl fp docText of
           Right rep -> rep
           Left docErr ->
             emptyFailureReport
               fp
               (Map.size (stByExact symTbl))
               (applyRulePolicy rulePol [mkDocumentSyntaxDiag docErr])

dedupDiags :: [Diagnostic] -> [Diagnostic]
dedupDiags = nubBy (\a b -> diagCode a == diagCode b && diagSpan a == diagSpan b)

-- | Unique index assigned to each validated inline suppression directive.
newtype DirectiveId = DirectiveId { unDirectiveId :: Int }
  deriving stock (Eq, Ord, Show)

-- | Structural, selector, or pairing issues discovered while compiling inline
-- Markdown suppression directives.
data DirectiveIssue
  = DirInvalidSelector !Span !LintSelectorError
  | DirUnmatchedEnable !SuppressionDirective
  | DirUnclosedDisable !SuppressionDirective
  deriving stock (Eq, Show)

-- | Bounded line range `[ccrStartLine .. ccrEndLine]` closed by a matching
-- `<!-- strict-enable -->` directive for a single 'LintCode'.
data ClosedCodeRange = ClosedCodeRange
  { ccrDirId     :: !DirectiveId
  , ccrCode      :: !LintCode
  , ccrStartLine :: !Int
  , ccrEndLine   :: !Int
  }
  deriving stock (Eq, Show)

-- | Unclosed `<!-- strict-disable -->` range extending from `ocrStartLine` to
-- EOF for a single 'LintCode'.
data OpenCodeRange = OpenCodeRange
  { ocrDirId     :: !DirectiveId
  , ocrCode      :: !LintCode
  , ocrStartLine :: !Int
  }
  deriving stock (Eq, Show)

-- | Per-code LIFO block stack state constructed before matching diagnostics.
data BlockAutomatonState = BlockAutomatonState
  { basOpenByCode :: !(Map LintCode [(DirectiveId, Int)])
  , basClosed     :: ![ClosedCodeRange]
  , basIssues     :: ![DirectiveIssue]
  }
  deriving stock (Eq, Show)

-- | Validated directive paired with its unique 'DirectiveId' and expanded 'LintCode' set.
data IndexedDirective = IndexedDirective
  { idDirId     :: !DirectiveId
  , idDirective :: !SuppressionDirective
  , idCodes     :: !(Set LintCode)
  }
  deriving stock (Eq, Show)

-- | Full structured result of evaluating inline suppression directives.
data DirectiveEvalResult = DirectiveEvalResult
  { derKeptDiagnostics :: ![Diagnostic]
  , derUnused          :: ![SuppressionDirective]
  , derSelectorDiags   :: ![Diagnostic]
  , derIssues          :: ![DirectiveIssue]
  }
  deriving stock (Eq, Show)

-- | Type-level phase of the block-range automaton ensuring open disable stacks
-- are sealed before evaluating diagnostics.
data DirectivePhase
  = PhaseBuilding
  | PhaseSealed
  deriving stock (Eq, Ord, Show)

-- | Phase-indexed container for compiled inline block-suppression tables.
data DirectiveTable (p :: DirectivePhase) where
  BuildingTable :: !BlockAutomatonState -> DirectiveTable 'PhaseBuilding
  SealedTable
    :: !(Map LintCode [ClosedCodeRange])
    -> !(Map LintCode [OpenCodeRange])
    -> ![DirectiveIssue]
    -> DirectiveTable 'PhaseSealed

-- | Evaluate inline Markdown `<!-- strict-disable* -->` pragmas against raw
-- diagnostics while refusing suppression on rules set to `LevelForbid`.
applyInlineDirectives
  :: RulePolicy
  -> [SuppressionDirective]
  -> [Diagnostic]
  -> ([Diagnostic], [SuppressionDirective], [Diagnostic])
applyInlineDirectives rulePol directives diags =
  let DirectiveEvalResult
        { derKeptDiagnostics
        , derUnused
        , derSelectorDiags
        } = applyInlineDirectivesDetailed rulePol directives diags
  in (derKeptDiagnostics, derUnused, derSelectorDiags)

-- | Evaluate inline Markdown suppression directives and return all structured
-- directive issues alongside kept, unused, and selector-error diagnostics.
applyInlineDirectivesDetailed
  :: RulePolicy
  -> [SuppressionDirective]
  -> [Diagnostic]
  -> DirectiveEvalResult
applyInlineDirectivesDetailed _rulePol [] diags =
  DirectiveEvalResult
    { derKeptDiagnostics = diags
    , derUnused          = []
    , derSelectorDiags   = []
    , derIssues          = []
    }
applyInlineDirectivesDetailed rulePol directives diags =
  let (parsedDirs, badDirDiags, selectorIssues) = partitionValidDirectives directives
      indexedDirs =
        [ IndexedDirective
            { idDirId     = DirectiveId idx
            , idDirective = sd
            , idCodes     = codes
            }
        | (idx, (sd, codes)) <- zip [0 :: Int ..] parsedDirs
        ]
      sealedTable = sealDirectiveTable indexedDirs (buildDirectiveTable indexedDirs)
      (keptRev, usedDirIds) =
        L.foldl' (evalOne indexedDirs sealedTable) ([], Set.empty) diags
      unused =
        [ idDirective dir
        | dir <- indexedDirs
        , not (isEnableDirective (sdScope (idDirective dir)))
        , Set.notMember (idDirId dir) usedDirIds
        ]
      automatonIssues = case sealedTable of
        SealedTable _closedMap _openMap issues -> issues
  in DirectiveEvalResult
       { derKeptDiagnostics = reverse keptRev
       , derUnused          = unused
       , derSelectorDiags   = badDirDiags
       , derIssues          = selectorIssues <> automatonIssues
       }
  where
    partitionValidDirectives
      :: [SuppressionDirective]
      -> ([(SuppressionDirective, Set LintCode)], [Diagnostic], [DirectiveIssue])
    partitionValidDirectives = foldr step ([], [], [])
      where
        step sd (okAcc, errAcc, issueAcc) =
          if null (sdSelectors sd)
            then ((sd, Set.fromList allLintCodes) : okAcc, errAcc, issueAcc)
            else case mapM parseLintSelector (sdSelectors sd) of
              Right groupsNE ->
                ((sd, Set.fromList (concatMap NE.toList groupsNE)) : okAcc, errAcc, issueAcc)
              Left selErr ->
                let badDiag = Diagnostic
                      { diagCode        = E101_QuotationalAbuse
                      , diagSeverity    = SevWarning
                      , diagSpan        = sdSpan sd
                      , diagHeadline    = "Invalid rule selector in inline suppression directive"
                      , diagExplanation = renderLintSelectorError selErr
                      , diagAlgorithm   = "Inline Directive Parser"
                      , diagPatches     = []
                      }
                in ( okAcc
                   , badDiag : errAcc
                   , DirInvalidSelector (sdSpan sd) selErr : issueAcc
                   )

    buildDirectiveTable :: [IndexedDirective] -> DirectiveTable 'PhaseBuilding
    buildDirectiveTable =
      BuildingTable . L.foldl' stepBlock initState
      where
        initState = BlockAutomatonState
          { basOpenByCode = Map.empty
          , basClosed     = []
          , basIssues     = []
          }

    stepBlock :: BlockAutomatonState -> IndexedDirective -> BlockAutomatonState
    stepBlock st IndexedDirective { idDirId, idDirective, idCodes } =
      case sdScope idDirective of
        DirDisableFile     -> st
        DirDisableNextLine -> st
        DirDisableLine     -> st
        DirDisableBlock    -> pushDisable idDirId (sdLine idDirective) idCodes st
        DirEnableBlock     -> stepEnable idDirective idCodes st

    pushDisable
      :: DirectiveId
      -> Int
      -> Set LintCode
      -> BlockAutomatonState
      -> BlockAutomatonState
    pushDisable dirId startLn codes st@BlockAutomatonState { basOpenByCode } =
      let open' = L.foldl' pushOne basOpenByCode (Set.toList codes)
      in st { basOpenByCode = open' }
      where
        pushOne m c = Map.insertWith (<>) c [(dirId, startLn)] m

    stepEnable
      :: SuppressionDirective
      -> Set LintCode
      -> BlockAutomatonState
      -> BlockAutomatonState
    stepEnable sd codes st@BlockAutomatonState { basOpenByCode, basClosed, basIssues }
      | null (sdSelectors sd) =
          if Map.null basOpenByCode
            then st { basIssues = DirUnmatchedEnable sd : basIssues }
            else
              let (open', closedRev') =
                    L.foldl' popAnyCode (Map.empty, basClosed) (Map.toList basOpenByCode)
              in st { basOpenByCode = open', basClosed = closedRev' }
      | otherwise =
          let (open', closedRev', hadMissing) =
                L.foldl' popRequestedCode (basOpenByCode, basClosed, False) (Set.toList codes)
              issues' =
                if hadMissing
                  then DirUnmatchedEnable sd : basIssues
                  else basIssues
          in st
               { basOpenByCode = open'
               , basClosed     = closedRev'
               , basIssues     = issues'
               }
      where
        endLn = sdLine sd

        popAnyCode (accOpen, closedRev) (c, frames) = case frames of
          [] -> (accOpen, closedRev)
          ((startId, startLn) : restFrames) ->
            let closedRange = ClosedCodeRange
                  { ccrDirId     = startId
                  , ccrCode      = c
                  , ccrStartLine = startLn
                  , ccrEndLine   = endLn
                  }
                accOpen' = case restFrames of
                  [] -> accOpen
                  (nextFrame : moreFrames) ->
                    Map.insert c (nextFrame : moreFrames) accOpen
            in (accOpen', closedRange : closedRev)

        popRequestedCode (curOpen, closedRev, anyMissing) c =
          case Map.lookup c curOpen of
            Nothing -> (curOpen, closedRev, True)
            Just [] -> (Map.delete c curOpen, closedRev, True)
            Just ((startId, startLn) : restFrames) ->
              let closedRange = ClosedCodeRange
                    { ccrDirId     = startId
                    , ccrCode      = c
                    , ccrStartLine = startLn
                    , ccrEndLine   = endLn
                    }
                  curOpen' = case restFrames of
                    [] -> Map.delete c curOpen
                    (nextFrame : moreFrames) ->
                      Map.insert c (nextFrame : moreFrames) curOpen
              in (curOpen', closedRange : closedRev, anyMissing)

    sealDirectiveTable
      :: [IndexedDirective]
      -> DirectiveTable 'PhaseBuilding
      -> DirectiveTable 'PhaseSealed
    sealDirectiveTable indexedDirs (BuildingTable BlockAutomatonState { basOpenByCode, basClosed, basIssues }) =
      let closedRanges = reverse basClosed
          openRanges =
            [ OpenCodeRange
                { ocrDirId     = dirId
                , ocrCode      = c
                , ocrStartLine = startLn
                }
            | (c, frames) <- Map.toList basOpenByCode
            , (dirId, startLn) <- frames
            ]
          closedByCode =
            L.foldl' (\m r -> Map.insertWith (<>) (ccrCode r) [r] m) Map.empty closedRanges
          openByCode =
            L.foldl' (\m r -> Map.insertWith (<>) (ocrCode r) [r] m) Map.empty openRanges
          unclosedIds = Set.fromList (map ocrDirId openRanges)
          unclosedIssues =
            [ DirUnclosedDisable (idDirective dir)
            | dir <- indexedDirs
            , Set.member (idDirId dir) unclosedIds
            ]
      in SealedTable closedByCode openByCode (reverse basIssues <> unclosedIssues)

    pointScopeMatches :: Int -> SuppressionDirective -> Bool
    pointScopeMatches dLn SuppressionDirective { sdScope, sdLine } =
      case sdScope of
        DirDisableFile     -> True
        DirDisableNextLine -> dLn == sdLine + 1
        DirDisableLine     -> dLn == sdLine
        DirDisableBlock    -> False
        DirEnableBlock     -> False

    isEnableDirective :: DirectiveScope -> Bool
    isEnableDirective = \case
      DirEnableBlock     -> True
      DirDisableFile     -> False
      DirDisableNextLine -> False
      DirDisableLine     -> False
      DirDisableBlock    -> False

    evalOne
      :: [IndexedDirective]
      -> DirectiveTable 'PhaseSealed
      -> ([Diagnostic], Set DirectiveId)
      -> Diagnostic
      -> ([Diagnostic], Set DirectiveId)
    evalOne indexedDirs (SealedTable closedByCode openByCode _issues) (accRev, usedSet) d =
      let dLn  = posLine (spanStart (diagSpan d))
          code = diagCode d
          matchingPointDirs =
            [ idDirId dir
            | dir <- indexedDirs
            , Set.member code (idCodes dir)
            , pointScopeMatches dLn (idDirective dir)
            ]
          matchingClosed =
            [ ccrDirId r
            | r <- Map.findWithDefault [] code closedByCode
            , dLn >= ccrStartLine r && dLn <= ccrEndLine r
            ]
          matchingOpen =
            [ ocrDirId r
            | r <- Map.findWithDefault [] code openByCode
            , dLn >= ocrStartLine r
            ]
          matches = matchingPointDirs <> matchingClosed <> matchingOpen
      in case matches of
           [] -> (d : accRev, usedSet)
           (firstMatch : otherMatches) ->
             let usedSet' = L.foldl' (flip Set.insert) usedSet (firstMatch : otherMatches)
             in if isRuleForbidden rulePol code
                  then
                    let d' = d
                          { diagExplanation =
                              diagExplanation d
                              <> " [forbid: inline suppression ignored by project policy]"
                          }
                    in (d' : accRev, usedSet')
                  else
                    (accRev, usedSet')

mkUnusedDirectiveDiag :: SuppressionDirective -> Diagnostic
mkUnusedDirectiveDiag SuppressionDirective { sdSpan, sdLine } = Diagnostic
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

-- | Explicit stack frame for heading-role inheritance across section nesting.
data HeadingRoleFrame = HeadingRoleFrame
  { hrfLevel :: !Int
  , hrfRole  :: !SectionRole
  }
  deriving stock (Eq, Show)

shouldInheritParentRole :: SectionRole -> Bool
shouldInheritParentRole = \case
  RoleDocRoot          -> False
  RoleConceptual       -> False
  RoleParatext         -> True
  RoleCatalog          -> True
  RoleLifecycle {}     -> True
  RolePlatformFiber {} -> True

-- | Compute each section's effective genre 'SectionRole', inheriting procedural
-- Lifecycle / Catalog / Paratext context from enclosing parent headings when a
-- subsection heading is otherwise generic.
assignEffectiveRoles :: [RawSection] -> [(SectionRole, RawSection)]
assignEffectiveRoles secs =
  let numH1 = length [rs | rs <- secs, rsLevel rs == 1]
  in go numH1 [] secs
  where
    go :: Int -> [HeadingRoleFrame] -> [RawSection] -> [(SectionRole, RawSection)]
    go numH1 stack = \case
      [] -> []
      (rs : rest) ->
        let lvl     = rsLevel rs
            popped  = dropWhile (\HeadingRoleFrame { hrfLevel } -> lvl > 0 && hrfLevel >= lvl) stack
            ownRole = classifyHeadingRole numH1 lvl (rsTitle rs)
            effRole = case ownRole of
              RoleConceptual -> case listToMaybe popped of
                Nothing -> RoleConceptual
                Just HeadingRoleFrame { hrfRole = parentRole } ->
                  if shouldInheritParentRole parentRole
                    then parentRole
                    else RoleConceptual
              RoleDocRoot          -> RoleDocRoot
              RoleParatext         -> RoleParatext
              RoleCatalog          -> RoleCatalog
              RoleLifecycle st     -> RoleLifecycle st
              RolePlatformFiber pf -> RolePlatformFiber pf
            stack' = if lvl > 0 then HeadingRoleFrame lvl effRole : popped else popped
        in (effRole, rs) : go numH1 stack' rest

-- | Head-to-head algorithmic evaluation across a Markdown or LaTeX document,
-- surfacing frontend syntax errors explicitly via 'Either DocumentParseError ComparisonSummary'.
compareAlgorithmsOnDocChecked
  :: SymbolTable
  -> FilePath
  -> Text
  -> Either DocumentParseError ComparisonSummary
compareAlgorithmsOnDocChecked symTbl fp docText = do
  pd <- parseDocument emptyLatexPolicy fp docText
  let docFmt = pdFormat pd
      rawSections =
        [ RawSection
            { rsLevel     = psecLevel ps
            , rsTitle     = psecTitle ps
            , rsTitleSpan = psecTitleSpan ps
            , rsSegments  = psecSegments ps
            }
        | ps <- pdSections pd
        ]
      roledSecs  = assignEffectiveRoles rawSections
      perSection =
        [ let rawSegToks = tokenizeProseSegments (rsSegments rs)
              segToks =
                [ SegmentedSentence
                    { ssBoundary = ssBoundary rawSeg
                    , ssTokens   =
                        fst
                          ( analyzeAndUnwrapSentenceQuotesFor
                              docFmt
                              defaultThresholdConfig
                              emptyLexiconPolicy
                              symTbl
                              secRole
                              (ssTokens rawSeg)
                          )
                    }
                | rawSeg <- rawSegToks
                ]
              tokStreams = map ssTokens segToks
              chartOuts  = map (parseSentenceChartNF symTbl True) tokStreams
              sr1Outs    = map (parseSentenceShiftReduce symTbl beamWidth1) tokStreams
              sr16Outs   = map (parseSentenceShiftReduce symTbl beamWidth16) tokStreams
              rawBoundLFs =
                [ (ssBoundary ss, poPrimaryLF co)
                | (ss, co) <- zip segToks chartOuts
                ]
              segSents = buildSegmentSteps rawBoundLFs
              sents    = map segmentStepLF segSents
              centRes  = analyzeSectionDiscourse symTbl (rsTitle rs) segSents
              gridRes  =
                analyzeEntityGridSegmented
                  symTbl
                  (drBoundMetaphors centRes)
                  fp
                  (splitSegmentSteps segSents)
          in SectionCompareRow
               { scrRawSection   = rs
               , scrTokenStreams = tokStreams
               , scrChartOuts    = chartOuts
               , scrSR1Outs      = sr1Outs
               , scrSR16Outs     = sr16Outs
               , scrSentences    = sents
               , scrCentering    = centRes
               , scrEntityGrid   = gridRes
               }
        | (secRole, rs) <- roledSecs
        ]
      allChartStats = concatMap (map poStats . scrChartOuts) perSection
      allSR1Stats   = concatMap (map sroStats . scrSR1Outs) perSection
      allSR16Stats  = concatMap (map sroStats . scrSR16Outs) perSection

      treeInputs =
        [ (scrRawSection row, (scrSentences row, sum (map NE.length (scrTokenStreams row))))
        | row <- perSection
        ]
      secTree = buildSectionTree fp treeInputs
      jgRes   = analyzeStructureJaccardGini secTree
      jsdRes  = analyzeStructureJSD secTree

      gridScores =
        [ egrCoherenceScore (scrEntityGrid row)
        | row <- perSection
        , length (scrSentences row) >= 2
        ]
      avgGrid =
        if null gridScores
          then 1.0
          else sum gridScores / fromIntegral (length gridScores)
  Right ComparisonSummary
    { cmpNumSentences           = length allChartStats
    , cmpTotalRawCKYTrees       = sum (map csRawCKYRootParses allChartStats)
    , cmpTotalEisnerNFTrees     = sum (map csEisnerNFRootParses allChartStats)
    , cmpTotalSemClassesChart   = sum (map csSemanticClasses allChartStats)
    , cmpTotalChartEdges        = sum (map csTotalChartEdges allChartStats)
    , cmpSRGreedyCoverage       = length [s | s <- allSR1Stats, srsCompletedParses s > 0]
    , cmpSRBeam16Coverage       = length [s | s <- allSR16Stats, srsCompletedParses s > 0]
    , cmpChartCoverage          = length [c | c <- allChartStats, not (csRecoveredFallback c)]
    , cmpSRTotalStatesBeam16    = sum (map srsStatesExplored allSR16Stats)
    , cmpSRShiftReduceConflicts = sum (map srsShiftReduceConflicts allSR16Stats)
    , cmpCenteringDiags         = concatMap (drDiagnostics . scrCentering) perSection
    , cmpEntityGridDiags        = concatMap (egrDiagnostics . scrEntityGrid) perSection
    , cmpAvgEntityGridScore     = avgGrid
    , cmpJaccardGiniResult      = jgRes
    , cmpSortalJSDResult        = jsdRes
    }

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
  case compareAlgorithmsOnDocChecked symTbl fp docText of
    Right summary -> summary
    Left docErr ->
      ComparisonSummary
        { cmpNumSentences           = 0
        , cmpTotalRawCKYTrees       = 0
        , cmpTotalEisnerNFTrees     = 0
        , cmpTotalSemClassesChart   = 0
        , cmpTotalChartEdges        = 0
        , cmpSRGreedyCoverage       = 0
        , cmpSRBeam16Coverage       = 0
        , cmpChartCoverage          = 0
        , cmpSRTotalStatesBeam16    = 0
        , cmpSRShiftReduceConflicts = 0
        , cmpCenteringDiags         = [mkDocumentSyntaxDiag docErr]
        , cmpEntityGridDiags        = []
        , cmpAvgEntityGridScore     = 1.0
        , cmpJaccardGiniResult      = emptyStructureResult
        , cmpSortalJSDResult        = emptyStructureResult
        }

-- | Render a structured specialist telemetry table comparing all implemented
-- syntactic, discourse, and structural algorithms.
renderComparisonReport :: FilePath -> ComparisonSummary -> Text
renderComparisonReport fp ComparisonSummary
  { cmpNumSentences
  , cmpTotalRawCKYTrees
  , cmpTotalEisnerNFTrees
  , cmpTotalSemClassesChart
  , cmpTotalChartEdges
  , cmpSRGreedyCoverage
  , cmpSRBeam16Coverage
  , cmpChartCoverage
  , cmpSRTotalStatesBeam16
  , cmpSRShiftReduceConflicts
  , cmpCenteringDiags
  , cmpEntityGridDiags
  , cmpAvgEntityGridScore
  , cmpJaccardGiniResult
  , cmpSortalJSDResult
  } =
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
    summarizeCodes :: [Diagnostic] -> Text
    summarizeCodes = \case
      [] -> ""
      (d : ds) ->
        "  [" <> T.intercalate ", " (map (lintCodeTag . diagCode) (d : ds)) <> "]"

    showDbl :: Double -> Text
    showDbl x =
      let n    = round (x * 100) :: Int
          sign = if n < 0 then "-" else ""
          mag  = abs n
      in sign
           <> T.pack (show (mag `quot` 100))
           <> "."
           <> T.justifyRight 2 '0' (T.pack (show (mag `rem` 100)))

-- | Render lexical supertags, logical forms, Centering traces, QUD state, and
-- Barzilay-Lapata Entity Grids for inspection (`strict dump-types`).
renderTypeDump :: SymbolTable -> FilePath -> Text -> Text
renderTypeDump symTbl fp docText =
  let rep = analyzeDocument (defaultPipelineConfig { pcMeasureRawCKY = True }) symTbl fp docText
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
    dumpSection tbl SectionAnalysis
      { saRawSection
      , saTokenStreams
      , saSentences
      , saCentering
      , saEntityGrid
      } =
      [ "### Section: " <> rsTitle saRawSection <> " (level " <> T.pack (show (rsLevel saRawSection)) <> ")"
      ]
      <> concat
           [ let tokList = NE.toList toks
             in [ "  [S" <> T.pack (show idx) <> "] Tokens & Primary Supertags:"
                , "    " <> T.intercalate "  "
                    [ tokSurface t <> " :: " <> maybe "?" (renderCat . drvCat) (listToMaybe tags)
                    | (t, tags) <- zip tokList (supertagSentence tbl tokList)
                    ]
                ]
           | (idx, toks) <- zip [1 :: Int ..] saTokenStreams
           ]
      <> [ "  [LF " <> T.pack (show idx) <> "] " <> T.pack (show (sentenceSemSig s))
         | (idx, s) <- zip [1 :: Int ..] saSentences
         ]
      <> [ "  [Centering] S" <> T.pack (show (stIndex tr))
           <> ": Trans=" <> T.pack (show (stTransition tr))
           <> "  Cp=" <> (case stPrefCp tr of Just cp -> cp; Nothing -> "none")
           <> "  Cb=" <> (case stBackwardCb tr of Just cb -> cb; Nothing -> "bot")
           <> "  QUD={" <> T.intercalate "," (take 6 (Set.toList (stActiveQUD tr))) <> "}"
         | tr <- drTraces saCentering
         ]
      <> [ "  [Entity Grid] (Phi_EG = " <> T.pack (show (egrCoherenceScore saEntityGrid)) <> "):"
         , indentBlock "    " (renderEntityGridTable saEntityGrid)
         ]

    indentBlock pref txt =
      T.unlines [ pref <> l | l <- T.lines txt ]
