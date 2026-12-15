{-# LANGUAGE NamedFieldPuns #-}

-- | Pragmatic informativeness analyzer grounded in Stalnaker (1978) assertion
-- conditions and Grice (1975) Maxim of Quantity:
--   1. Vacuous Conditionals (E401): Premise \in PrecondViolation  &&
--      Consequent \in GenericFault_\top  =>  0 bits over lexical presupposition.
--   2. Cognate / Analytic Pleonasms (E402): Agent nominalization stem reduplicates
--      verb predicate with no synthetic modifier/oblique payload.
module Strict.Pragmatics.Informativeness
  ( FaultPatchTarget (..)
  , ConditionalVerdict (..)
  , PleonasmVerdict (..)
  , checkSentenceInformativeness
  , checkSentenceInformativenessFor
  ) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Document.Types (DocumentFormat (..), formatInlineCode)
import Strict.Env.SymbolTable
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Target fault symbols available for refining a vacuous generic error consequent.
data FaultPatchTarget
  = GroundedFaultPatch !(NonEmpty SymbolId)
  | PlaceholderFaultPatch
  deriving stock (Eq, Show)

-- | Pragmatic Stalnakerian informativeness classification of a conditional sentence.
data ConditionalVerdict
  = CondVacuous !FaultPatchTarget
  | CondInformative
  deriving stock (Eq, Show)

-- | Analyticity classification of a clause's agent-predicate predication.
data PleonasmVerdict
  = PleonasmDetected !EntityRef !Text
  | ClauseSynthetic
  deriving stock (Eq, Show)

-- | Evaluate a parsed sentence LF for presuppositional vacuity and analytic
-- tautologies against repository signature \Gamma.
checkSentenceInformativeness :: SymbolTable -> SentenceLF -> [Diagnostic]
checkSentenceInformativeness = checkSentenceInformativenessFor FormatMarkdown

-- | Format-aware variant of 'checkSentenceInformativeness'.
checkSentenceInformativenessFor :: DocumentFormat -> SymbolTable -> SentenceLF -> [Diagnostic]
checkSentenceInformativenessFor docFmt symTbl = \case
  SentDuplexCond DuplexCond { dcPremise, dcConsequent, dcSpan } ->
    checkVacuousConditional docFmt symTbl dcPremise dcConsequent dcSpan
    <> checkClausePleonasm dcPremise
    <> checkClausePleonasm dcConsequent
  SentSimplex c ->
    checkClausePleonasm c
  SentCoord CoordSentence { csLeft, csRight } ->
    checkSentenceInformativenessFor docFmt symTbl csLeft
    <> checkSentenceInformativenessFor docFmt symTbl csRight

classifyConditional :: SymbolTable -> ClauseLF -> ClauseLF -> ConditionalVerdict
classifyConditional symTbl prem consq
  | isPrecondPremise prem && isUnrefinedGenericFault consq =
      case NE.nonEmpty (map symId (suggestCompatibleSymbols Fault "error" symTbl)) of
        Nothing   -> CondVacuous PlaceholderFaultPatch
        Just sids -> CondVacuous (GroundedFaultPatch sids)
  | otherwise = CondInformative
  where
    isPrecondPremise :: ClauseLF -> Bool
    isPrecondPremise c = case clfInfo c of
      InfoPrecondViolation {} -> True
      InfoAssertion {}        -> negatedPrecondFallback c
      InfoGenericFault {}     -> negatedPrecondFallback c
      InfoSpecificFault {}    -> negatedPrecondFallback c
      InfoExistentialIntro {} -> negatedPrecondFallback c
      InfoAliasDefinition {}  -> negatedPrecondFallback c

    -- Also catch negated existence/validity in premise ("if the key is not valid", "if name does not exist")
    negatedPrecondFallback :: ClauseLF -> Bool
    negatedPrecondFallback c = case clfPolarity c of
      PolPos -> False
      PolNeg ->
        any (`T.isInfixOf` T.toCaseFold (clfRawText c))
          ["valid", "exist", "present", "found", "provided", "supplied"]

    isUnrefinedGenericFault :: ClauseLF -> Bool
    isUnrefinedGenericFault c = case clfInfo c of
      InfoGenericFault {}     -> True
      InfoSpecificFault {}    -> False
      InfoAssertion {}        -> genericSurfaceFallback c
      InfoPrecondViolation {} -> genericSurfaceFallback c
      InfoExistentialIntro {} -> genericSurfaceFallback c
      InfoAliasDefinition {}  -> genericSurfaceFallback c

    -- Copular / existential generic error without grounded Fault symbol
    genericSurfaceFallback :: ClauseLF -> Bool
    genericSurfaceFallback c =
      any (`T.isInfixOf` T.toCaseFold (clfRawText c))
        ["will be error", "will be an error", "is an error", "throws an error", "fails"]
      && not (hasSpecificFaultEntity c)

    hasSpecificFaultEntity :: ClauseLF -> Bool
    hasSpecificFaultEntity c =
      any isSpecificEnt (clauseEntities c)
      where
        isSpecificEnt EntityRef { entStatus, entSort, entSurface } =
          let hasHttpErrorCode =
                any (`T.isInfixOf` entSurface) ["400", "401", "403", "404", "409", "422", "500", "503"]
          in case entStatus of
               Grounded {}        -> entSort == Fault || hasHttpErrorCode
               BoundAlias {}      -> entSort == Fault || hasHttpErrorCode
               StdPrimitive {}    -> hasHttpErrorCode
               UnboundMetaphor {} -> hasHttpErrorCode
               AutonymousCode {}  -> hasHttpErrorCode
               Deictic {}         -> hasHttpErrorCode
               OpenTerm {}        -> hasHttpErrorCode

stripLeadingCondSubordinator :: Text -> Text
stripLeadingCondSubordinator raw =
  let trimmed  = T.strip raw
      folded   = T.toCaseFold trimmed
      prefixes = ["if ", "when ", "unless "]
  in case listToMaybe [T.length p | p <- prefixes, p `T.isPrefixOf` folded] of
       Just n  -> T.stripStart (T.drop n trimmed)
       Nothing -> trimmed

-- | Rule T-StalnakerInf:
-- Every partial operation v(x) lexically presupposes Precond_v(x) and carries
-- the default failure entailment \neg Precond_v(x) \leadsto_{def} Fault_\top.
-- Asserting `If PrecondViolation(x), GenericFault_\top` contributes zero
-- Stalnakerian context-set narrowing unless `Consequent` refines Fault_\top to
-- a concrete error symbol \in \Gamma, status code, or recovery transition.
checkVacuousConditional :: DocumentFormat -> SymbolTable -> ClauseLF -> ClauseLF -> Span -> [Diagnostic]
checkVacuousConditional docFmt symTbl prem consq fullSp =
  case classifyConditional symTbl prem consq of
    CondInformative -> []
    CondVacuous patchTarget ->
      let premBody = stripLeadingCondSubordinator (clfRawText prem)
          (concreteFix, fixApp) = case patchTarget of
            GroundedFaultPatch (sid :| _otherSids) ->
              ( "If " <> premBody <> ", returns " <> formatInlineCode docFmt (unSymbolId sid)
              , PatchSafe
              )
            PlaceholderFaultPatch ->
              ( "If " <> premBody <> ", returns " <> formatInlineCode docFmt "<SpecificErrorCode>"
              , PatchPlaceholder
              )
      in [ Diagnostic
             { diagCode = E401_VacuousConditional
             , diagSeverity = SevError
             , diagSpan = fullSp
             , diagHeadline =
                 "Vacuous precondition-failure conditional (\\Delta I = 0 bits over lexical presupposition)"
             , diagExplanation =
                 "Antecedent (\"" <> clfRawText prem <> "\" : PrecondViolation) paired with "
                 <> "unrefined consequent (\"" <> clfRawText consq <> "\" : GenericFault_\\top) "
                 <> "merely restates the default partial-function presupposition "
                 <> "\\neg Precond(x) \\Rightarrow Fault_\\top without specifying an error "
                 <> "constructor in \\Gamma, status code, or fallback state."
             , diagAlgorithm = "Stalnaker (1978) Informativeness & Fault Subsumption (T-StalnakerInf)"
             , diagPatches =
                 [ EditPatch
                     { patchSummary = "Elide zero-information conditional sentence"
                     , patchTargetSpan = fullSp
                     , patchReplacement = ""
                     , patchApplicability = PatchSafe
                     }
                 , EditPatch
                     { patchSummary = "Refine GenericFault_\\top to grounded fault symbol"
                     , patchTargetSpan = fullSp
                     , patchReplacement = concreteFix
                     , patchApplicability = fixApp
                     }
                 ]
             }
         ]

classifyPleonasm :: ClauseLF -> PleonasmVerdict
classifyPleonasm c@ClauseLF { clfAgent, clfObliques, clfPolarity, clfPredLemma } =
  case clfAgent of
    Nothing -> ClauseSynthetic
    Just ag -> case clfObliques of
      _firstObl : _restObl -> ClauseSynthetic
      [] -> case clfPolarity of
        PolNeg -> ClauseSynthetic
        PolPos
          | isCognateAgentVerb (entHeadLemma ag) clfPredLemma
          , lacksSyntheticModifiers c ag ->
              PleonasmDetected ag clfPredLemma
          | otherwise -> ClauseSynthetic
  where
    isCognateAgentVerb :: Text -> Text -> Bool
    isCognateAgentVerb nounHead verbLemma =
      let n = T.toCaseFold nounHead
          v = T.toCaseFold verbLemma
          stemN
            | "or" `T.isSuffixOf` n && T.length n > 4 = T.dropEnd 2 n
            | "er" `T.isSuffixOf` n && T.length n > 4 = T.dropEnd 2 n
            | otherwise = n
          stemV
            | "e" `T.isSuffixOf` v && T.length v > 3 = T.dropEnd 1 v
            | otherwise = v
      in T.length stemV >= 4 && stemN == stemV

    nonDeterminerMods :: EntityRef -> [Text]
    nonDeterminerMods EntityRef { entMods } =
      [ m
      | m <- entMods
      , T.toCaseFold m `notElem` closedDeterminers
      ]
      where
        closedDeterminers =
          [ "the", "a", "an", "each", "every", "any", "all", "its", "their"
          , "our", "your", "no", "this", "that", "these", "those", "some"
          ]

    lacksSyntheticModifiers :: ClauseLF -> EntityRef -> Bool
    lacksSyntheticModifiers ClauseLF { clfEffects = CoeffectBag { bagWitnesses }, clfTheme = mTh } ag =
      null bagWitnesses
      && null (nonDeterminerMods ag)
      && case mTh of
           Nothing -> True
           Just th -> case entStatus th of
             Grounded {}        -> False
             BoundAlias {}      -> False
             StdPrimitive {}    -> null (nonDeterminerMods th)
             UnboundMetaphor {} -> null (nonDeterminerMods th)
             AutonymousCode {}  -> null (nonDeterminerMods th)
             Deictic {}         -> null (nonDeterminerMods th)
             OpenTerm {}        -> null (nonDeterminerMods th)

-- | Rule T-NonAnalytic:
-- Detect cognate agentive-nominalization pleonasms such as
-- "The validator validates inputs" or "The request handler handles requests"
-- when the clause carries zero oblique/instrumental/quantitative modifiers.
checkClausePleonasm :: ClauseLF -> [Diagnostic]
checkClausePleonasm c@ClauseLF { clfPredSurface, clfSpan } =
  case classifyPleonasm c of
    ClauseSynthetic -> []
    PleonasmDetected ag predLemma ->
      [ Diagnostic
          { diagCode = E402_PleonasticPredication
          , diagSeverity = SevWarning
          , diagSpan = clfSpan
          , diagHeadline =
              "Analytic cognate pleonasm: \"" <> entSurface ag <> " "
              <> clfPredSurface <> "...\" restates nominal agentive qualia"
          , diagExplanation =
              "Deverbal agentive noun \"" <> entHeadLemma ag <> "\" analytically entails "
              <> "telic predicate `" <> predLemma <> "` (Pustejovsky 1995; Grice 1975). Without an "
              <> "instrumental, quantitative, or protocol-specific modifier, the clause is "
              <> "informationally tautologous."
          , diagAlgorithm = "Pustejovsky Telic Qualia Non-Redundancy (T-NonAnalytic)"
          , diagPatches =
              [ EditPatch
                  { patchSummary = "Elide pleonastic sentence or specify concrete mechanism"
                  , patchTargetSpan = clfSpan
                  , patchReplacement = ""
                  , patchApplicability = PatchSafe
                  }
              ]
          }
      ]
