{-# LANGUAGE NamedFieldPuns #-}

-- | Dynamic Discourse Representation Theory (DRT) state threading equipped with
-- Grosz, Joshi & Weinstein (1995) Centering Theory transitions, Roberts (1996/2012)
-- Question Under Discussion (QUD) negation licensing, and closed-world
-- terminological & anaphoric resolution.
module Strict.Discourse.CenteringQUD
  ( CenterTransition (..)
  , NegationLicense (..)
  , SectionEnv (..)
  , SegmentStep (..)
  , ActiveFrontier (..)
  , AttentionalFrontier (..)
  , AntecedentResolution (..)
  , resolveAntecedents
  , ResolvedEntityKey (..)
  , ThemeQud (..)
  , SentenceTrace (..)
  , DiscourseResult (..)
  , analyzeSectionDiscourse
  , analyzeSectionDiscourseWith
  , analyzeSectionDiscourseFor
  ) where

import Data.Char (toLower, toUpper)
import Data.List (nub)
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (SectionPolicy (..), emptySectionPolicy)
import Strict.Document.Types (DocumentFormat (..), formatInlineCode)
import Strict.Env.SymbolTable
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Grosz, Joshi & Weinstein (1995) inter-utterance Centering transitions.
data CenterTransition
  = TransInitial     -- ^ Utterance U_1 of a discourse segment
  | TransContinue    -- ^ C_b(U_i) == C_b(U_{i-1})  &&  C_b(U_i) == C_p(U_i)
  | TransRetain      -- ^ C_b(U_i) == C_b(U_{i-1})  &&  C_b(U_i) /= C_p(U_i)
  | TransSmoothShift -- ^ C_b(U_i) /= C_b(U_{i-1})  &&  C_b(U_i) == C_p(U_i)
  | TransRoughShift  -- ^ C_b(U_i) /= C_b(U_{i-1})  &&  C_b(U_i) /= C_p(U_i)
  | TransNullCb      -- ^ C_f(U_{i-1}) \cap Entities(U_i) == \emptyset
  deriving stock (Eq, Ord, Show)

-- | Whether a section heading pragmatically licenses negative polarity QUDs.
data NegationLicense
  = NegUnlicensed
  | NegLicensedByHeading !Text
  deriving stock (Eq, Show)

-- | Immutable section-level pragmatic environment.
newtype SectionEnv = SectionEnv
  { seNegLicense :: NegationLicense
  }
  deriving stock (Eq, Show)

-- | Grosz & Sidner (1986) discourse-segment boundary tag for each sentence.
data SegmentStep
  = StepStartSegment !SentenceLF
  | StepContinueSegment !SentenceLF
  deriving stock (Eq, Show)

-- | Active local Centering frontier payload within a non-empty discourse segment.
data ActiveFrontier = ActiveFrontier
  { afPrevClause :: !ClauseLF
  , afPrevCf     :: ![EntityRef]
  , afPrevCb     :: !(Maybe EntityKey)
  }
  deriving stock (Eq, Show)

-- | Explicit local attentional frontier state within a discourse segment.
data AttentionalFrontier
  = FrontierEmpty
  | FrontierActive !ActiveFrontier
  deriving stock (Eq, Show)

-- | Accessible non-participant antecedent classification for deictic NPs and pronouns.
data AntecedentResolution
  = NoAntecedent
  | UniqueAntecedent !EntityRef
  | AmbiguousAntecedent !EntityRef !EntityRef ![EntityRef]
  deriving stock (Eq, Show)

-- | Canonical entity resolution state separating resolved domain referents from
-- unresolved deictics so consecutive unresolved demonstratives/pronouns never
-- form spurious coreference chains.
data ResolvedEntityKey
  = ResolvedKey !EntityKey
  | UnresolvedDeictic !DeicticKind
  deriving stock (Eq, Show)

-- | Resolved theme-level QUD key for negative polarity explanation rendering.
data ThemeQud
  = NoThemeQud
  | ThemeQud !Text
  deriving stock (Eq, Show)

data SentenceTrace = SentenceTrace
  { stIndex      :: !Int
  , stForwardCf  :: ![Text]           -- ^ Ranked Forward-Looking Centers C_f(U_i)
  , stPrefCp     :: !(Maybe Text)     -- ^ Preferred Center C_p(U_i) = head(C_f(U_i))
  , stBackwardCb :: !(Maybe Text)     -- ^ Backward-Looking Center C_b(U_i)
  , stTransition :: !CenterTransition
  , stActiveQUD  :: !(Set Text)
  }
  deriving stock (Eq, Show)

data DiscourseState = DiscourseState
  { dsBoundMetaphors :: !(Map Text SymbolId)
    -- ^ \Delta_{def}: explicitly bound metaphors in scope (metaphor -> SymbolId)
  , dsLexicalization :: !(Map SymbolId (Text, Span))
    -- ^ First surface head noun used to denote a given SymbolId in this section
  , dsFrontier       :: !AttentionalFrontier
    -- ^ Active local Centering frontier (C_f, C_b, previous matrix clause)
  , dsQUD            :: !(Set Text)
    -- ^ Active Questions Under Discussion (\Delta_{qud})
  }
  deriving stock (Eq, Show)

data DiscourseResult = DiscourseResult
  { drDiagnostics    :: ![Diagnostic]
  , drTraces         :: ![SentenceTrace]
  , drRoughShifts    :: !Int
  , drNullCbs        :: !Int
  , drBoundMetaphors :: !(Map Text SymbolId)
  }
  deriving stock (Eq, Show)

-- | Check whether a Markdown section heading pragmatically introduces a
-- negative QUD (licensing unconstrained negative polarity assertions).
headingNegationLicense :: SectionPolicy -> Text -> NegationLicense
headingNegationLicense SectionPolicy { spNegativeQudHeadings } heading =
  let low = T.toCaseFold heading
      baseStems =
        [ "limitation", "non-goal", "nongoal", "constraint", "caveat"
        , "invariant", "unsupported", "exclusion", "out of scope", "anti-goal"
        , "restriction", "prohibition"
        ]
      matching = filter (`T.isInfixOf` low) (baseStems <> Set.toList spNegativeQudHeadings)
  in case listToMaybe matching of
       Nothing   -> NegUnlicensed
       Just stem -> NegLicensedByHeading stem

-- | Seed initial QUD domains from lexical content of the section heading.
seedQUDFromHeading :: Text -> Set Text
seedQUDFromHeading heading =
  Set.fromList
    [ T.toCaseFold w
    | w <- T.words (T.map (\c -> if c `elem` ("-_/:()`#" :: String) then ' ' else c) heading)
    , T.length w >= 3
    ]

isParticipant :: EntityRef -> Bool
isParticipant EntityRef { entStatus } = case entStatus of
  Deictic dk -> case dk of
    DiscourseParticipant {} -> True
    BareDemonstrative {}    -> False
    DetDemonstrative {}     -> False
    PersonalAnaphor {}      -> False
  Grounded {}        -> False
  BoundAlias {}      -> False
  StdPrimitive {}    -> False
  UnboundMetaphor {} -> False
  AutonymousCode {}  -> False
  OpenTerm {}        -> False

nonPartAntecedents :: [EntityRef] -> [EntityRef]
nonPartAntecedents = filter (not . isParticipant)

-- | Classify accessible non-participant antecedents in a Centering frontier.
resolveAntecedents :: Text -> [EntityRef] -> AntecedentResolution
resolveAntecedents _anaphorSurface prevCf =
  case nonPartAntecedents prevCf of
    []                 -> NoAntecedent
    [single]           -> UniqueAntecedent single
    ant1 : ant2 : rest -> AmbiguousAntecedent ant1 ant2 rest

-- | Thread Dynamic DRT + Centering + QUD state across the parsed sentences of
-- a document section.
analyzeSectionDiscourse
  :: SymbolTable
  -> Text          -- ^ Section heading title
  -> [SegmentStep] -- ^ Discourse-segment-tagged sentences per Grosz & Sidner (1986)
  -> DiscourseResult
analyzeSectionDiscourse = analyzeSectionDiscourseWith emptySectionPolicy

analyzeSectionDiscourseWith
  :: SectionPolicy
  -> SymbolTable
  -> Text
  -> [SegmentStep]
  -> DiscourseResult
analyzeSectionDiscourseWith = analyzeSectionDiscourseFor FormatMarkdown

analyzeSectionDiscourseFor
  :: DocumentFormat
  -> SectionPolicy
  -> SymbolTable
  -> Text
  -> [SegmentStep]
  -> DiscourseResult
analyzeSectionDiscourseFor docFmt secPol symTbl heading segSteps =
  let secEnv = SectionEnv
        { seNegLicense = headingNegationLicense secPol heading
        }
      initState = DiscourseState
        { dsBoundMetaphors = Map.empty
        , dsLexicalization = Map.empty
        , dsFrontier       = FrontierEmpty
        , dsQUD            = seedQUDFromHeading heading
        }
      (finalSt, diagsRev, tracesRev) =
        L.foldl' (stepSentence secEnv) (initState, [], []) (zip [1 :: Int ..] segSteps)
      traces     = reverse tracesRev
      roughCount = length (filter ((== TransRoughShift) . stTransition) traces)
      nullCount  = length (filter ((== TransNullCb) . stTransition) traces)
  in DiscourseResult
       { drDiagnostics    = reverse diagsRev
       , drTraces         = traces
       , drRoughShifts    = roughCount
       , drNullCbs        = nullCount
       , drBoundMetaphors = dsBoundMetaphors finalSt
       }
  where
    stepSentence
      :: SectionEnv
      -> (DiscourseState, [Diagnostic], [SentenceTrace])
      -> (Int, SegmentStep)
      -> (DiscourseState, [Diagnostic], [SentenceTrace])
    stepSentence secEnv (stRaw, accDiags, accTraces) (idx, segStep) =
      -- Grosz & Sidner (1986): paragraph / list-item boundaries open a fresh
      -- local attentional segment (resetting C_f, C_b) while preserving
      -- intentional/definitional state (\Delta_def, \Delta_qud).
      let (st0, sentLF) = case segStep of
            StepStartSegment s ->
              (stRaw { dsFrontier = FrontierEmpty }, s)
            StepContinueSegment s ->
              (stRaw, s)
          clauses    = sentenceClauses sentLF
          -- 1. Collect any explicit appositive alias bindings introduced in this sentence
          stWithDefs = L.foldl' registerExplicitAliases st0 clauses
          defsMap    = dsBoundMetaphors stWithDefs
          -- 2. Check terminological grounding, alias collisions, and anaphoric accessibility
          (stAfterTerms, termDiagsRev) =
            L.foldl' checkClauseEntities (stWithDefs, []) clauses
          termDiags = reverse termDiagsRev
          -- 3. Compute Centering transition on primary/consequent clause
          mainClause = primaryMatrixClause sentLF
          allEntsRaw = concatMap clauseEntities (NE.toList clauses)
          prevCf = case dsFrontier st0 of
            FrontierEmpty                           -> []
            FrontierActive ActiveFrontier { afPrevCf } -> afPrevCf
          resolvedKeys = nub (resolvedKeysOnly (map (resolveEntityKey defsMap prevCf) allEntsRaw))
          prevCfKeys   = nub (resolvedKeysOnly (map (resolveEntityKey defsMap []) prevCf))
          mCp          = listToMaybe resolvedKeys
          mCb          = listToMaybe [k | k <- prevCfKeys, k `elem` resolvedKeys]
          trans = case dsFrontier st0 of
            FrontierEmpty -> TransInitial
            FrontierActive ActiveFrontier { afPrevCb } -> case mCb of
              Nothing -> TransNullCb
              Just cb
                | afPrevCb == Just cb && Just cb == mCp -> TransContinue
                | afPrevCb == Just cb                   -> TransRetain
                | Just cb == mCp                        -> TransSmoothShift
                | otherwise                             -> TransRoughShift

          -- 4. QUD Negation Licensing & Paratactic Antithesis checks
          relDiags = checkRelationalCoherence secEnv stAfterTerms sentLF mainClause trans

          -- 5. Advance dynamic DiscourseState \Delta -> \Delta'
          newQUD =
            L.foldl' (\q c -> q `Set.union` extractQudTopics c) (dsQUD stAfterTerms) clauses
          nextCb = case dsFrontier st0 of
            FrontierEmpty     -> mCp
            FrontierActive {} -> mCb
          nextFrontier = FrontierActive ActiveFrontier
            { afPrevClause = mainClause
            , afPrevCf     = allEntsRaw
            , afPrevCb     = nextCb
            }
          stNext = stAfterTerms
            { dsFrontier = nextFrontier
            , dsQUD      = newQUD
            }
          trace = SentenceTrace
            { stIndex      = idx
            , stForwardCf  = map renderEntityKey resolvedKeys
            , stPrefCp     = fmap renderEntityKey mCp
            , stBackwardCb = fmap renderEntityKey mCb
            , stTransition = trans
            , stActiveQUD  = newQUD
            }
      in (stNext, reverse (termDiags <> relDiags) <> accDiags, trace : accTraces)

    resolvedKeysOnly :: [ResolvedEntityKey] -> [EntityKey]
    resolvedKeysOnly = mapMaybe extractResolved
      where
        extractResolved = \case
          ResolvedKey k        -> Just k
          UnresolvedDeictic {} -> Nothing

    primaryMatrixClause :: SentenceLF -> ClauseLF
    primaryMatrixClause = \case
      SentSimplex c -> c
      SentDuplexCond DuplexCond { dcConsequent } -> dcConsequent
      SentCoord CoordSentence { csRight } -> primaryMatrixClause csRight

    registerExplicitAliases :: DiscourseState -> ClauseLF -> DiscourseState
    registerExplicitAliases st c =
      let ents = clauseEntities c
          entBinds = mapMaybe extractBoundAlias ents
          infoBinds = case clfInfo c of
            InfoAliasDefinition aliasName sid -> [(T.toCaseFold aliasName, sid)]
            InfoAssertion {}                  -> []
            InfoPrecondViolation {}           -> []
            InfoGenericFault {}               -> []
            InfoSpecificFault {}              -> []
            InfoExistentialIntro {}           -> []
          newBinds = entBinds <> infoBinds
      in st { dsBoundMetaphors = L.foldl' (\m (k, v) -> Map.insert k v m) (dsBoundMetaphors st) newBinds }
      where
        extractBoundAlias EntityRef { entStatus } = case entStatus of
          BoundAlias aliasName sid -> Just (T.toCaseFold aliasName, sid)
          Grounded {}              -> Nothing
          StdPrimitive {}          -> Nothing
          UnboundMetaphor {}       -> Nothing
          AutonymousCode {}        -> Nothing
          Deictic {}               -> Nothing
          OpenTerm {}              -> Nothing

    checkClauseEntities
      :: (DiscourseState, [Diagnostic])
      -> ClauseLF
      -> (DiscourseState, [Diagnostic])
    checkClauseEntities (st, dAccRev) c =
      L.foldl' (checkOneEntity c) (st, dAccRev) (clauseEntities c)

    checkOneEntity
      :: ClauseLF
      -> (DiscourseState, [Diagnostic])
      -> EntityRef
      -> (DiscourseState, [Diagnostic])
    checkOneEntity clause (st, dAccRev) EntityRef { entHeadLemma, entSurface, entStatus, entSort, entMods, entSpan } =
      case entStatus of
        -- (A) Unbound Architectural Metaphor in running prose ("gateway", "boundary", ...)
        --     Dual-register repair:
        --       1. Primary: plain-English StdPrimitive hypernym preserving natural prose register!
        --       2. Secondary: nominal \Gamma_{ext} symbol ONLY when verified morphemic affinity >= 1!
        UnboundMetaphor metaName
          | Map.member (T.toCaseFold metaName) (dsBoundMetaphors st) ->
              (st, dAccRev)
          | otherwise ->
              let engHypernyms = suggestEnglishHypernyms metaName (clfPredLemma clause) entSort
                  detPrefix = case listToMaybe entMods of
                    Just d | d `elem` ["the", "a", "an", "this", "that", "each", "every"] ->
                      preserveCase (T.takeWhile (/= ' ') entSurface) d <> " "
                    Just _otherMod -> ""
                    Nothing        -> ""
                  engPatches =
                    [ EditPatch
                        { patchSummary =
                            "Replace metaphor \"" <> metaName
                            <> "\" with plain-English technical noun \"" <> hyp <> "\""
                        , patchTargetSpan = entSpan
                        , patchReplacement = adjustIndefiniteArticle detPrefix hyp
                        , patchApplicability = PatchSafe
                        }
                    | hyp <- take 2 engHypernyms
                    ]
                  codeCands = suggestCompatibleSymbols entSort metaName symTbl
                  codePatches =
                    [ EditPatch
                        { patchSummary =
                            "Or reference grounded symbol `" <> unSymbolId (symId e) <> "`"
                        , patchTargetSpan = entSpan
                        , patchReplacement = formatInlineCode docFmt (unSymbolId (symId e))
                        , patchApplicability = PatchSafe
                        }
                    | e <- take 1 codeCands
                    ]
                  candHint =
                    "Plain-English hypernyms: "
                    <> T.intercalate ", " ["\"" <> h <> "\"" | h <- engHypernyms]
                    <> (if null codeCands
                          then "."
                          else "; matching nominal types in \\Gamma_ext: "
                               <> T.intercalate ", " ["`" <> unSymbolId (symId e) <> "`" | e <- codeCands]
                               <> ".")
                  diag = Diagnostic
                    { diagCode = E201_UnboundMetaphor
                    , diagSeverity = SevError
                    , diagSpan = entSpan
                    , diagHeadline =
                        "Unbound architectural metaphor \"" <> metaName
                        <> "\" not in signature \\Gamma_ext or \\Delta_def"
                    , diagExplanation =
                        "Closed-world typing rule T-Ground rejects architectural metaphor \""
                        <> metaName <> "\" (inferred sort: " <> T.pack (show entSort)
                        <> ") when absent from `strict.toml` or prior appositive binding in "
                        <> "\\Delta_def. " <> candHint
                    , diagAlgorithm = "Dual-Register Metaphor Repair & Closed-World Signature (T-Ground)"
                    , diagPatches = engPatches <> codePatches
                    }
              in (st, diag : dAccRev)

        -- (A2) Opaque Quinean Autonymous Code Mention (\ulcorner s \urcorner):
        --      Syntactic quotation abuse (mixed-quotation functors, vacuous common-noun
        --      backticking, Poplack free-morpheme cliticization, Myers-Scotton MLF
        --      saturation) is checked compositionally in `Strict.Syntax.Quotation` (E101/E103).
        --      Well-formed object-language mentions enter DRS/Centering as rigid designators.
        AutonymousCode {} ->
          (st, dAccRev)

        BoundAlias {} ->
          (st, dAccRev)

        StdPrimitive {} ->
          (st, dAccRev)

        OpenTerm {} ->
          (st, dAccRev)

        -- (B) Bijective Lexicalization / Silent Synonym Aliasing Check (T-UniqueLexicalization)
        Grounded sid ->
          if not ("`" `T.isInfixOf` entSurface) && not (isExactIdentifierMatch entHeadLemma sid)
            then case Map.lookup sid (dsLexicalization st) of
              Nothing ->
                let st' = st { dsLexicalization = Map.insert sid (T.toCaseFold entHeadLemma, entSpan) (dsLexicalization st) }
                in (st', dAccRev)
              Just (prevNoun, _prevSpan)
                | prevNoun == T.toCaseFold entHeadLemma -> (st, dAccRev)
                | otherwise ->
                    let diag = Diagnostic
                          { diagCode = E202_AliasCollision
                          , diagSeverity = SevWarning
                          , diagSpan = entSpan
                          , diagHeadline =
                              "Silent synonym drift: \"" <> entSurface <> "\" aliases `"
                              <> unSymbolId sid <> "`, previously referred to as \"" <> prevNoun <> "\""
                          , diagExplanation =
                              "Rule T-UniqueLexicalization enforces a 1-to-1 partial function from "
                              <> "surface head nouns to grounded symbols within a section to prevent "
                              <> "lexical variation drift."
                          , diagAlgorithm = "Bijective Referent Lexicalization (T-UniqueLexicalization)"
                          , diagPatches =
                              [ EditPatch
                                  { patchSummary = "Normalize reference to `" <> unSymbolId sid <> "`"
                                  , patchTargetSpan = entSpan
                                  , patchReplacement = formatInlineCode docFmt (unSymbolId sid)
                                  , patchApplicability = PatchSafe
                                  }
                              ]
                          }
                    in (st, diag : dAccRev)
            else (st, dAccRev)

        -- (C/D) Referential / Anaphoric Resolution over Non-Participant Frontier
        Deictic dk ->
          let prevCf = case dsFrontier st of
                FrontierEmpty                              -> []
                FrontierActive ActiveFrontier { afPrevCf } -> afPrevCf
          in case dk of
               -- (C) Bare Discourse-Deictic Demonstrative ("This ensures...", "I do this.")
               BareDemonstrative dem -> case resolveAntecedents dem prevCf of
                 NoAntecedent ->
                   let diag = Diagnostic
                         { diagCode = E203_DanglingAnaphor
                         , diagSeverity = SevError
                         , diagSpan = entSpan
                         , diagHeadline =
                             "Dangling bare demonstrative \"" <> entSurface
                             <> "\" with empty DRS antecedent frontier"
                         , diagExplanation =
                             "Rule T-AnaphBound requires an accessible antecedent in C_f(U_{i-1}), "
                             <> "but \"" <> dem <> "\" appears with C_f(U_{i-1}) = \\emptyset."
                         , diagAlgorithm = "DRT Accessibility & Centering Frontier (T-AnaphBound)"
                         , diagPatches =
                             [ EditPatch
                                 { patchSummary = "Replace bare \"" <> entSurface <> "\" with explicit domain noun"
                                 , patchTargetSpan = entSpan
                                 , patchReplacement = "the <specific noun>"
                                 , patchApplicability = PatchPlaceholder
                                 }
                             ]
                         }
                   in (st, diag : dAccRev)
                 UniqueAntecedent _singleAnt ->
                   (st, dAccRev)
                 AmbiguousAntecedent ant1 ant2 restAnts ->
                   let cands = ant1 : ant2 : restAnts
                       antList = T.intercalate ", " ["\"" <> candSurf <> "\"" | EntityRef { entSurface = candSurf } <- cands]
                       diag = Diagnostic
                         { diagCode = E204_BroadDemonstrative
                         , diagSeverity = SevError
                         , diagSpan = entSpan
                         , diagHeadline =
                             "Ambiguous bare demonstrative \"" <> entSurface
                             <> "\" over multi-entity frontier (" <> T.pack (show (length cands))
                             <> " candidate antecedents)"
                         , diagExplanation =
                             "Bare demonstrative NP \"" <> entSurface <> "\" lacks a sortal head noun "
                             <> "restriction (King 2001) while C_f(U_{i-1}) exposes multiple candidate "
                             <> "referents (" <> antList <> ") plus the preceding eventuality e_{i-1}."
                         , diagAlgorithm = "DRT Accessibility & Complex-Demonstrative Sortal Filter (T-EndophoraUnique)"
                         , diagPatches =
                             [ EditPatch
                                 { patchSummary =
                                     "Convert bare demonstrative to sortally restricted complex NP \"this "
                                     <> candLemma <> "\""
                                 , patchTargetSpan = entSpan
                                 , patchReplacement = "this " <> candLemma
                                 , patchApplicability = PatchSafe
                                 }
                             | EntityRef { entHeadLemma = candLemma } <- take 2 cands
                             ]
                         }
                   in (st, diag : dAccRev)

               -- (D) Personal Anaphor ("it", "they") with empty non-participant frontier (unless cataphoric inside DuplexCond!)
               PersonalAnaphor ana -> case resolveAntecedents ana prevCf of
                 NoAntecedent
                   | clfRhetorical clause == RNullParataxis ->
                       let locDesc = case dsFrontier st of
                             FrontierEmpty     -> "at section start"
                             FrontierActive {} -> "with empty non-participant frontier"
                           diag = Diagnostic
                             { diagCode = E203_DanglingAnaphor
                             , diagSeverity = SevWarning
                             , diagSpan = entSpan
                             , diagHeadline =
                                 "Unresolved pronoun \"" <> ana <> "\" " <> locDesc <> " (C_f = \\emptyset)"
                             , diagExplanation =
                                 "Anaphoric pronoun \"" <> ana <> "\" has no accessible nominal antecedent in "
                                 <> "the current section's Discourse Representation Structure."
                             , diagAlgorithm = "DRT Accessibility (T-AnaphBound)"
                             , diagPatches = []
                             }
                       in (st, diag : dAccRev)
                   | otherwise -> (st, dAccRev)
                 UniqueAntecedent {}    -> (st, dAccRev)
                 AmbiguousAntecedent {} -> (st, dAccRev)

               DetDemonstrative {}     -> (st, dAccRev)
               DiscourseParticipant {} -> (st, dAccRev)

    isExactIdentifierMatch :: Text -> SymbolId -> Bool
    isExactIdentifierMatch lemma (SymbolId s) =
      T.toCaseFold lemma == T.toCaseFold s

    isCompatibleSelection :: OntoSort -> OntoSort -> Bool
    isCompatibleSelection argS reqS = case checkSelection argS reqS of
      Subsumed     -> True
      Coerced {}   -> True
      SortClash {} -> False

    resolveEntityKey :: Map Text SymbolId -> [EntityRef] -> EntityRef -> ResolvedEntityKey
    resolveEntityKey defs prevCf ent = case entStatus ent of
      UnboundMetaphor m ->
        case Map.lookup (T.toCaseFold m) defs of
          Just (SymbolId sid) -> ResolvedKey (KeySymbol (SymbolId (T.toCaseFold sid)))
          Nothing             -> ResolvedKey (entityKey ent)
      Grounded {}       -> ResolvedKey (entityKey ent)
      BoundAlias {}     -> ResolvedKey (entityKey ent)
      StdPrimitive {}   -> ResolvedKey (entityKey ent)
      AutonymousCode {} -> ResolvedKey (entityKey ent)
      OpenTerm {}       -> ResolvedKey (entityKey ent)
      Deictic dk -> case dk of
        DiscourseParticipant {} -> ResolvedKey (entityKey ent)
        DetDemonstrative {} ->
          let hLow = T.toCaseFold (entHeadLemma ent)
              matching =
                [ e
                | e <- prevCf
                , not (isParticipant e)
                , hLow `T.isSuffixOf` T.toCaseFold (entHeadLemma e)
                  || isCompatibleSelection (entSort e) (entSort ent)
                ]
          in case listToMaybe matching of
               Just ant -> resolveEntityKey defs [] ant
               Nothing ->
                 case listToMaybe (lookupByHeadNoun hLow symTbl) of
                   Just se -> ResolvedKey (KeySymbol (SymbolId (T.toCaseFold (unSymbolId (symId se)))))
                   Nothing -> ResolvedKey (entityKey ent)
        PersonalAnaphor a ->
          case listToMaybe (nonPartAntecedents prevCf) of
            Just ant -> resolveEntityKey defs [] ant
            Nothing  -> UnresolvedDeictic (PersonalAnaphor a)
        BareDemonstrative d ->
          case nonPartAntecedents prevCf of
            [singleAnt]                        -> resolveEntityKey defs [] singleAnt
            []                                 -> UnresolvedDeictic (BareDemonstrative d)
            _ant1 : _ant2 : _moreAnts          -> UnresolvedDeictic (BareDemonstrative d)

    extractQudTopics :: ClauseLF -> Set Text
    extractQudTopics c =
      clfQudDomains c
      `Set.union` Set.fromList
        [ T.toCaseFold (entHeadLemma e)
        | e <- clauseEntities c
        , not (isParticipant e)
        ]

    -- | Check Paratactic Antithesis (E403), Unlicensed QUD Negation (E404),
    -- and Unmarked Centering Rough/Null Shifts (E405).
    checkRelationalCoherence
      :: SectionEnv
      -> DiscourseState
      -> SentenceLF
      -> ClauseLF
      -> CenterTransition
      -> [Diagnostic]
    checkRelationalCoherence secEnv st sentLF mainC trans =
      let paratacticDiags = checkParatacticAntithesis st sentLF
          negDiags        = if null paratacticDiags
                              then checkQudNegation secEnv st sentLF mainC
                              else []
          shiftDiags      = checkCenteringShift st sentLF mainC trans
      in paratacticDiags <> negDiags <> shiftDiags

    -- Rule T-ContrastConn:
    -- Adjacent independent sentences S_{i-1}; S_i with shared Subject/Center,
    -- opposite polarity (pol(S_{i-1}) /= pol(S_i)), and covert RNullParataxis!
    checkParatacticAntithesis :: DiscourseState -> SentenceLF -> [Diagnostic]
    checkParatacticAntithesis st sentLF = case sentLF of
      SentDuplexCond DuplexCond {} -> []
      SentCoord CoordSentence {}   -> []
      SentSimplex curC -> case dsFrontier st of
        FrontierEmpty -> []
        FrontierActive ActiveFrontier { afPrevClause = prevC, afPrevCf = prevCf }
          | clfPolarity prevC /= clfPolarity curC
          , clfRhetorical curC == RNullParataxis
          , sharesTopicSubject (dsBoundMetaphors st) prevCf prevC curC ->
              let mergedSpan = mergeSpan (clfSpan prevC) (clfSpan curC)
                  hypotacticFix =
                    T.strip (clfRawText prevC) <> ", whereas "
                    <> lowercaseFirst (T.strip (clfRawText curC))
              in [ Diagnostic
                     { diagCode = E403_ParatacticAntithesis
                     , diagSeverity = SevError
                     , diagSpan = clfSpan curC
                     , diagHeadline =
                         "Paratactic polarity antithesis without contrastive connective"
                     , diagExplanation =
                         "Adjacent independent clauses share Preferred Center C_p while inverting "
                         <> "polarity (" <> T.pack (show (clfPolarity prevC)) <> " -> "
                         <> T.pack (show (clfPolarity curC)) <> ") under covert parataxis "
                         <> "(\\rho = \\varnothing). SDRT rule T-ContrastConn requires an explicit "
                         <> "hypotactic/contrastive coordinator (`whereas`, `except`, `but`) or "
                         <> "clause fusion."
                     , diagAlgorithm = "Centering + SDRT Polarity Sequencing (T-ContrastConn)"
                     , diagPatches =
                         [ EditPatch
                             { patchSummary = "Fuse paratactic pair via hypotactic `whereas`"
                             , patchTargetSpan = mergedSpan
                             , patchReplacement = hypotacticFix
                             , patchApplicability = PatchSafe
                             }
                         , EditPatch
                             { patchSummary = "Elide redundant negative twin clause"
                             , patchTargetSpan = clfSpan curC
                             , patchReplacement = ""
                             , patchApplicability = PatchSafe
                             }
                         ]
                     }
                 ]
          | otherwise -> []

    sharesTopicSubject :: Map Text SymbolId -> [EntityRef] -> ClauseLF -> ClauseLF -> Bool
    sharesTopicSubject defs prevCf c1 c2 =
      case (clfAgent c1, clfAgent c2) of
        (Just a1, Just a2) ->
          case (resolveEntityKey defs [] a1, resolveEntityKey defs prevCf a2) of
            (ResolvedKey k1, ResolvedKey k2)             -> k1 == k2
            (ResolvedKey {}, UnresolvedDeictic {})       -> False
            (UnresolvedDeictic {}, ResolvedKey {})       -> False
            (UnresolvedDeictic {}, UnresolvedDeictic {}) -> False
        (Nothing, Just {}) -> False
        (Just {}, Nothing) -> False
        (Nothing, Nothing) -> False

    -- Rule T-NegQUD (Roberts 1996; Horn 1989 asymmetricalist negation):
    -- Asserting \neg P(x) requires ?P(x) or alt(P) \in \Delta_{qud}, unless licensed
    -- by a contrastive/exceptive connective or a negative-specification section heading.
    checkQudNegation :: SectionEnv -> DiscourseState -> SentenceLF -> ClauseLF -> [Diagnostic]
    checkQudNegation SectionEnv { seNegLicense } st sentLF curC =
      case sentLF of
        SentDuplexCond DuplexCond {} -> [] -- Conditionals ("if not X, Y" / "unless X") carry internal licensing
        SentCoord CoordSentence { csRel }
          | isContrastiveOrExceptive csRel -> []
          | otherwise                      -> checkClauseNeg
        SentSimplex {} -> checkClauseNeg
      where
        checkClauseNeg = case clfPolarity curC of
          PolPos -> []
          PolNeg -> case seNegLicense of
            NegLicensedByHeading {} -> []
            NegUnlicensed
              | isContrastiveOrExceptive (clfRhetorical curC) -> []
              | otherwise ->
                  let predDom = T.toCaseFold (clfPredLemma curC)
                      themeQud = case clfTheme curC of
                        Nothing -> NoThemeQud
                        Just EntityRef { entHeadLemma } ->
                          let norm = T.toCaseFold entHeadLemma
                          in if T.null norm then NoThemeQud else ThemeQud norm
                      themeLicensed = case themeQud of
                        NoThemeQud  -> False
                        ThemeQud th -> Set.member th (dsQUD st)
                      themeExplain = case themeQud of
                        NoThemeQud  -> ""
                        ThemeQud th -> " (or theme \"" <> th <> "\")"
                      prevCf = case dsFrontier st of
                        FrontierEmpty                              -> []
                        FrontierActive ActiveFrontier { afPrevCf } -> afPrevCf
                      -- Rooth (1992) Alternative Semantics: focus F-marking (*XML* / **XML**)
                      -- on the negated theme licenses contrastive negation when an alternative
                      -- entity of the same ontological sort is active in C_f(U_{i-1})!
                      roothFocusLicensed = case clfTheme curC of
                        Nothing -> False
                        Just EntityRef { entFocus, entSort = thSort } -> case entFocus of
                          Unfocused    -> False
                          RoothFocused ->
                            any (\EntityRef { entSort = prevSort } -> prevSort == thSort && thSort /= TopSort)
                                prevCf
                      isLicensed =
                        Set.member predDom (dsQUD st)
                        || themeLicensed
                        || roothFocusLicensed
                  in if isLicensed
                       then []
                       else
                         [ Diagnostic
                             { diagCode = E404_UnlicensedNegation
                             , diagSeverity = SevWarning
                             , diagSpan = clfSpan curC
                             , diagHeadline =
                                 "Pragmatically unlicensed negation (\"" <> clfPredSurface curC
                                 <> "\") outside active QUD"
                             , diagExplanation =
                                 "Under Horn's (1989) asymmetricalist pragmatics and Roberts (1996/2012) QUD model, "
                                 <> "negative assertion \\neg " <> predDom <> "(...) presupposes that "
                                 <> "issue ?" <> predDom <> themeExplain <> " is active "
                                 <> "in \\Delta_qud, or appears under a contrastive connective / "
                                 <> "`Limitations` heading."
                             , diagAlgorithm = "Roberts QUD Stack & Asymmetrical Negation (T-NegQUD)"
                             , diagPatches =
                                 [ EditPatch
                                     { patchSummary = "Remove unmotivated negative assertion or move to `## Limitations`"
                                     , patchTargetSpan = clfSpan curC
                                     , patchReplacement = ""
                                     , patchApplicability = PatchPlaceholder
                                     }
                                 ]
                             }
                         ]

    -- Rule T-Centering: consecutive non-initial sentences with rough shift
    -- (TransRoughShift) or zero shared entities (TransNullCb) and zero overt
    -- discourse transition marker!
    checkCenteringShift
      :: DiscourseState
      -> SentenceLF
      -> ClauseLF
      -> CenterTransition
      -> [Diagnostic]
    checkCenteringShift st sentLF curC trans = case dsFrontier st of
      FrontierEmpty -> []
      FrontierActive ActiveFrontier { afPrevCf }
        | not (null afPrevCf)
        , not (null (clauseEntities curC))
        , not (hasExplicitMarker sentLF curC) ->
            case trans of
              TransInitial     -> []
              TransContinue    -> []
              TransRetain      -> []
              TransSmoothShift -> []
              TransRoughShift ->
                [ Diagnostic
                    { diagCode = E405_RoughShift
                    , diagSeverity = SevWarning
                    , diagSpan = clfSpan curC
                    , diagHeadline =
                        "Unmarked rough Centering shift (C_b(U_i) /= C_b(U_{i-1}) and C_b(U_i) /= C_p(U_i))"
                    , diagExplanation =
                        "Grosz, Joshi & Weinstein (1995) Centering detects a Rough Shift where the "
                        <> "backward-looking center changes without occupying subject position C_p(U_i) "
                        <> "and with no overt rhetorical connective."
                    , diagAlgorithm = "Grosz-Joshi-Weinstein Centering Theory (T-Centering)"
                    , diagPatches = []
                    }
                ]
              TransNullCb ->
                [ Diagnostic
                    { diagCode = E405_RoughShift
                    , diagSeverity = SevWarning
                    , diagSpan = clfSpan curC
                    , diagHeadline =
                        "Disjoint clause transition (C_b = \\bot, zero entity overlap with preceding sentence)"
                    , diagExplanation =
                        "Grosz, Joshi & Weinstein (1995) Centering yields C_f(U_{i-1}) \\cap Entities(U_i) = \\emptyset "
                        <> "with no overt rhetorical connective, forcing an unmarked discourse topic jump."
                    , diagAlgorithm = "Grosz-Joshi-Weinstein Centering Theory (T-Centering)"
                    , diagPatches = []
                    }
                ]
        | otherwise -> []

    hasExplicitMarker :: SentenceLF -> ClauseLF -> Bool
    hasExplicitMarker sLF c =
      isExplicitTransition (clfRhetorical c)
      || case sLF of
           SentSimplex {}                    -> False
           SentDuplexCond DuplexCond {}      -> True
           SentCoord CoordSentence { csRel } -> isExplicitTransition csRel

    lowercaseFirst :: Text -> Text
    lowercaseFirst t = case T.uncons t of
      Nothing -> t
      Just (c, rest)
        | T.take 2 t /= "I " -> T.cons (toLower c) rest
        | otherwise          -> t

    preserveCase :: Text -> Text -> Text
    preserveCase surfTok baseLow =
      case (T.uncons surfTok, T.uncons baseLow) of
        (Just (s, _sRest), Just (b, bRest))
          | s /= toLower s -> T.cons (toUpper b) bRest
          | otherwise      -> baseLow
        (Nothing, Just {}) -> baseLow
        (Just {}, Nothing) -> baseLow
        (Nothing, Nothing) -> baseLow

    -- Phonotactic indefinite article adjustment ("a endpoint" -> "an endpoint")
    adjustIndefiniteArticle :: Text -> Text -> Text
    adjustIndefiniteArticle detPref noun
      | T.strip detPref == "a"  && startsWithVowelSound noun = "an " <> noun
      | T.strip detPref == "A"  && startsWithVowelSound noun = "An " <> noun
      | T.strip detPref == "an" && not (startsWithVowelSound noun) = "a " <> noun
      | T.strip detPref == "An" && not (startsWithVowelSound noun) = "A " <> noun
      | otherwise = detPref <> noun

    startsWithVowelSound :: Text -> Bool
    startsWithVowelSound w = case T.uncons (T.toCaseFold w) of
      Just (c, _rest) -> c `elem` ("aeiou" :: String)
      Nothing         -> False
