-- | Pragmatic informativeness analyzer grounded in Stalnaker (1978) assertion
-- conditions and Grice (1975) Maxim of Quantity:
--   1. Vacuous Conditionals (E401): Premise \in PrecondViolation  &&
--      Consequent \in GenericFault_\top  =>  0 bits over lexical presupposition.
--   2. Cognate / Analytic Pleonasms (E402): Agent nominalization stem reduplicates
--      verb predicate with no synthetic modifier/oblique payload.
module Strict.Pragmatics.Informativeness
  ( checkSentenceInformativeness
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Strict.Env.SymbolTable
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Evaluate a parsed sentence LF for presuppositional vacuity and analytic
-- tautologies against repository signature \Gamma.
checkSentenceInformativeness :: SymbolTable -> SentenceLF -> [Diagnostic]
checkSentenceInformativeness symTbl = \case
  SentDuplexCond prem consq fullSp ->
    checkVacuousConditional symTbl prem consq fullSp
    <> checkClausePleonasm prem
    <> checkClausePleonasm consq
  SentSimplex c ->
    checkClausePleonasm c
  SentCoord _ l r _ ->
    checkSentenceInformativeness symTbl l
    <> checkSentenceInformativeness symTbl r

-- | Rule T-StalnakerInf:
-- Every partial operation v(x) lexically presupposes Precond_v(x) and carries
-- the default failure entailment \neg Precond_v(x) \leadsto_{def} Fault_\top.
-- Asserting `If PrecondViolation(x), GenericFault_\top` contributes zero
-- Stalnakerian context-set narrowing unless `Consequent` refines Fault_\top to
-- a concrete error symbol \in \Gamma, status code, or recovery transition.
checkVacuousConditional :: SymbolTable -> ClauseLF -> ClauseLF -> Span -> [Diagnostic]
checkVacuousConditional symTbl prem consq fullSp
  | isPrecondPremise prem && isUnrefinedGenericFault consq =
      let faultSyms = suggestCompatibleSymbols Fault "error" symTbl
          (concreteFix, fixApp) = case faultSyms of
            (e : _) ->
              ( "If " <> clfRawText prem <> ", returns `" <> unSymbolId (symId e) <> "`"
              , PatchSafe
              )
            [] ->
              ( "If " <> clfRawText prem <> ", returns `<SpecificErrorCode>`"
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
  | otherwise = []
  where
    isPrecondPremise :: ClauseLF -> Bool
    isPrecondPremise c = case clfInfo c of
      InfoPrecondViolation _ -> True
      _ ->
        -- Also catch negated existence/validity in premise ("if the key is not valid", "if name does not exist")
        clfPolarity c == PolNeg
        && any (`T.isInfixOf` T.toCaseFold (clfRawText c))
             ["valid", "exist", "present", "found", "provided", "supplied"]

    isUnrefinedGenericFault :: ClauseLF -> Bool
    isUnrefinedGenericFault c = case clfInfo c of
      InfoGenericFault _ -> True
      InfoSpecificFault _ -> False
      _ ->
        -- Copular / existential generic error without grounded Fault symbol
        any (`T.isInfixOf` T.toCaseFold (clfRawText c))
          ["will be error", "will be an error", "is an error", "throws an error", "fails"]
        && not (hasSpecificFaultEntity c)

    hasSpecificFaultEntity :: ClauseLF -> Bool
    hasSpecificFaultEntity c =
      any isSpecificEnt (clauseEntities c)
      where
        isSpecificEnt EntityRef {..} = case entStatus of
          Grounded _ -> entSort == Fault
          _ -> any (`T.isInfixOf` entSurface) ["400", "401", "403", "404", "409", "422", "500", "503"]

-- | Rule T-NonAnalytic:
-- Detect cognate agentive-nominalization pleonasms such as
-- "The validator validates inputs" or "The request handler handles requests"
-- when the clause carries zero oblique/instrumental/quantitative modifiers.
checkClausePleonasm :: ClauseLF -> [Diagnostic]
checkClausePleonasm c@ClauseLF {..}
  | Just ag <- clfAgent
  , null clfObliques
  , clfPolarity == PolPos
  , isCognateAgentVerb (entHeadLemma ag) clfPredLemma
  , lacksSyntheticModifiers c ag =
      [ Diagnostic
          { diagCode = E402_PleonasticPredication
          , diagSeverity = SevWarning
          , diagSpan = clfSpan
          , diagHeadline =
              "Analytic cognate pleonasm: \"" <> entSurface ag <> " "
              <> clfPredSurface <> "...\" restates nominal agentive qualia"
          , diagExplanation =
              "Deverbal agentive noun \"" <> entHeadLemma ag <> "\" analytically entails "
              <> "telic predicate `" <> clfPredLemma <> "` (Pustejovsky 1995; Grice 1975). Without an "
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
  | otherwise = []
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

    lacksSyntheticModifiers :: ClauseLF -> EntityRef -> Bool
    lacksSyntheticModifiers ClauseLF { clfEffects = CoeffectBag {..}, clfTheme = mTh } _ag =
      null bagWitnesses
      && case mTh of
           Nothing -> True
           Just th -> case entStatus th of
             Grounded _ -> False
             _          -> length (entMods th) <= 1
