{-# LANGUAGE NamedFieldPuns #-}

-- | Nicholas Asher's (2011) Type Composition Logic (TCL) combined with
-- James Pustejovsky's (1995) Generative Lexicon (GL) Qualia Structure for
-- fine-grained animacy presupposition checking, veridical trouser-word and
-- co-composition licensing, and qualia-projected de-anthropomorphization repairs.
module Strict.Semantics.TCL
  ( AnimacyGrade (..)
  , renderAnimacy
  , QualiaAxis (..)
  , renderQualiaAxis
  , QualiaRepairRole (..)
  , renderQualiaRepairRole
  , QualiaVerbRepair (..)
  , Qualia (..)
  , AnimacyOrigin (..)
  , TclModifierOutcome (..)
  , tclModOutcomeToBag
  , TclSubjectOutcome (..)
  , tclSubjOutcomeToBag
  , TclVeridicalOutcome (..)
  , tclVeridicalOutcomeToBag
  , AdjRepairStrategy (..)
  , resolveNominalQualia
  , defaultVeridicalIdioms
  , isCoComposedIdiom
  , isCoComposedIdiomWith
  , isVeridicalCoComposed
  , isVeridicalCoComposedWith
  , isLockHoldCoComposition
  , justifyModifierTCL
  , justifyModifierTCLWith
  , justifyVeridicalTCL
  , justifyVeridicalTCLWith
  , justifySubjectTCL
  , synthesizeQualiaVerbRepairs
  , suggestAdjectiveRepair
  ) where

import Data.Bifunctor (bimap)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Semantics.Sort
import Strict.Types.Span

-- | Stratified animacy / effector hierarchy (\mathcal{A}, \le) synthesizing
-- Silverstein's (1976) Animacy Hierarchy, Dowty's (1991) Proto-Agent
-- entailments, and Asher's (2011) TCL fine-grained presuppositional types:
--
--   AnimInanimatePassive < AnimTeleoAutomaton < AnimSomatic < AnimSentient
data AnimacyGrade
  = AnimInanimatePassive
    -- ^ Static locus, passive container, or pure data representation
    -- (`directory`, `file`, `struct`, `variable`, `JSON`, `integer`).
    -- Carries Constitutive/Telic qualia (Q_C, Q_T) but NO autonomous effector (Q_A = \bot).
  | AnimTeleoAutomaton
    -- ^ Executable computational mechanism (`HttpRouter`, `parser`, `worker`,
    -- `thread`). Can satisfy causal/algorithmic predicates via Telic-Executor
    -- exploitation (\epsilon-coercion), NEVER somatic or sentient predicates!
  | AnimSomatic
    -- ^ Bodily / prehensile / posture / biological-habitation bearer required
    -- by Levin (1993) somatic verbs (`hold`, `sit`, `live`, `grab`, `swallow`,
    -- `choke`, `see`, `look`, `watch`, `hear`).
  | AnimSentient
    -- ^ Intentional / epistemic / volitional / affective mind required by
    -- psychological verbs & modifiers (`know`, `understand`, `believe`, `want`,
    -- `expect`, `decide`, `care`, `talk`, `ask`, `smart`, `aware`, `eager`,
    -- `happy`, `friendly`, `polite`, `reluctant`, `eagerly`, `happily`, `blindly`).
  deriving stock (Eq, Ord, Enum, Bounded, Show)

renderAnimacy :: AnimacyGrade -> Text
renderAnimacy = \case
  AnimInanimatePassive -> "InanimatePassive[-anim,-exec]"
  AnimTeleoAutomaton   -> "TeleoAutomaton[-anim,+telic_exec]"
  AnimSomatic          -> "Somatic[+anim,+corporal]"
  AnimSentient         -> "Sentient[+anim,+psych/+volitional]"

-- | Generative Lexicon qualia projection axes used in verb repair synthesis.
data QualiaAxis
  = AxisConstitutive
  | AxisTelic
  deriving stock (Eq, Ord, Show)

renderQualiaAxis :: QualiaAxis -> Text
renderQualiaAxis = \case
  AxisConstitutive -> "Constitutive (Q_C)"
  AxisTelic        -> "Telic (Q_T)"

-- | Semantic repair role label projected from nominal qualia or lexical frame.
data QualiaRepairRole
  = RoleAxis !QualiaAxis
  | RoleLocativeStative
  | RoleTelicStorage
  | RolePrecondition
  | RoleFaultTransition
  | RoleInvariance
  deriving stock (Eq, Ord, Show)

renderQualiaRepairRole :: QualiaRepairRole -> Text
renderQualiaRepairRole = \case
  RoleAxis axis       -> renderQualiaAxis axis
  RoleLocativeStative -> "Locative-Stative"
  RoleTelicStorage    -> "Telic-Storage"
  RolePrecondition    -> "Precondition"
  RoleFaultTransition -> "Fault-Transition"
  RoleInvariance      -> "Invariance"

-- | Concrete verb replacement synthesized from subject qualia or verb frame.
data QualiaVerbRepair = QualiaVerbRepair
  { qvrRole :: !QualiaRepairRole
  , qvrVerb :: !Text
  }
  deriving stock (Eq, Ord, Show)

-- | Pustejovsky (1995) Generative Lexicon Qualia Structure attached to a
-- nominal type: \mathcal{Q} = \langle Q_F, \alpha, Q_C, Q_T \rangle.
data Qualia = Qualia
  { qFormal       :: !OntoSort       -- ^ Q_F: taxonomic host sort
  , qAnimacy      :: !AnimacyGrade   -- ^ Intrinsic animacy/effector stratum
  , qConstitutive :: !(Maybe Text)   -- ^ Q_C: stative part-whole/containment relation
  , qTelic        :: !(Maybe Text)   -- ^ Q_T: canonical purpose/function verb lemma
  }
  deriving stock (Eq, Ord, Show)

-- | Provenance of a VP's subject animacy presupposition \pi_{subj}: either
-- directly selected by the predicate verb or percolated along (S\NP)/(S\NP)
-- from a subject-oriented psychological adverb.
data AnimacyOrigin
  = OriginVerb !Text !Text !Span
    -- ^ Predicate verb lemma, predicate surface form, and VP/verb span.
  | OriginPercolatedAdverb !Text !Span !Text !Text !Span
    -- ^ Percolated adverb surface, adverb span, verb lemma, verb surface, VP span.
  deriving stock (Eq, Show)

-- | Explicit algebraic outcome of nominal-modifier TCL presupposition checking.
data TclModifierOutcome
  = TclModTrivial
  | TclModSatisfied
  | TclModCoComposedIdiom
  | TclModViolation !Diagnostic
  deriving stock (Eq, Show)

tclModOutcomeToBag :: TclModifierOutcome -> CoeffectBag
tclModOutcomeToBag = \case
  TclModTrivial         -> emptyBag
  TclModSatisfied       -> emptyBag
  TclModCoComposedIdiom -> emptyBag
  TclModViolation diag  -> emitDiag diag

-- | Explicit algebraic outcome of clausal-subject TCL presupposition checking.
data TclSubjectOutcome
  = TclSubjTrivial
  | TclSubjSatisfied
  | TclSubjLockHoldCoComposition
  | TclSubjViolation !Diagnostic
  deriving stock (Eq, Show)

tclSubjOutcomeToBag :: TclSubjectOutcome -> CoeffectBag
tclSubjOutcomeToBag = \case
  TclSubjTrivial               -> emptyBag
  TclSubjSatisfied             -> emptyBag
  TclSubjLockHoldCoComposition -> emptyBag
  TclSubjViolation diag        -> emitDiag diag

-- | Explicit algebraic outcome of nominal-modifier TCL / Generative Lexicon
-- veridical presupposition checking (Austin 1962, Pustejovsky 1995, Partee 2010,
-- Asher 2011, Del Pinal 2015).
data TclVeridicalOutcome
  = TclVeridicalTrivial
  | TclVeridicalCoComposedIdiom
  | TclVeridicalRequiresFoil !Obligation
  | TclVeridicalVerumViolation !Obligation
  deriving stock (Eq, Show)

tclVeridicalOutcomeToBag :: TclVeridicalOutcome -> CoeffectBag
tclVeridicalOutcomeToBag = \case
  TclVeridicalTrivial            -> emptyBag
  TclVeridicalCoComposedIdiom    -> emptyBag
  TclVeridicalRequiresFoil obl   -> emitObligation obl
  TclVeridicalVerumViolation obl -> emitObligation obl

-- | Typed repair strategy for anthropomorphic nominal modifiers.
data AdjRepairStrategy
  = ReplaceWithAdj !Text
  | ElideAdjectiveOnly
  | NoKnownAdjRepair
  deriving stock (Eq, Show)

-- | Compute the Pustejovsky Qualia record \mathcal{Q}(n) from a nominal's head
-- lemma, grounding status, and ontological sort.
resolveNominalQualia :: Text -> RefStatus -> OntoSort -> Qualia
resolveNominalQualia headLemma status oSort =
  case status of
    Deictic dk -> case dk of
      DiscourseParticipant {} -> Qualia Agent AnimSentient Nothing Nothing
      BareDemonstrative {}    -> resolveLexicalOrSortQualia headLemma oSort
      DetDemonstrative {}     -> resolveLexicalOrSortQualia headLemma oSort
      PersonalAnaphor {}      -> resolveLexicalOrSortQualia headLemma oSort
    Grounded {}        -> resolveLexicalOrSortQualia headLemma oSort
    BoundAlias {}      -> resolveLexicalOrSortQualia headLemma oSort
    StdPrimitive {}    -> resolveLexicalOrSortQualia headLemma oSort
    UnboundMetaphor {} -> resolveLexicalOrSortQualia headLemma oSort
    AutonymousCode {}  -> resolveLexicalOrSortQualia headLemma oSort
    OpenTerm {}        -> resolveLexicalOrSortQualia headLemma oSort

resolveLexicalOrSortQualia :: Text -> OntoSort -> Qualia
resolveLexicalOrSortQualia headLemma oSort =
  case oSort of
    Agent       -> Qualia Agent AnimSentient Nothing Nothing
    BotSort     -> Qualia BotSort AnimInanimatePassive Nothing Nothing
    TopSort     -> lexOrSort
    Artifact    -> lexOrSort
    Component   -> lexOrSort
    Endpoint    -> lexOrSort
    Channel     -> lexOrSort
    Data        -> lexOrSort
    Container   -> lexOrSort
    Config      -> lexOrSort
    Eventuality -> lexOrSort
    Process     -> lexOrSort
    Abstract    -> lexOrSort
    Fault       -> lexOrSort
    Metric      -> lexOrSort
    Protocol    -> lexOrSort
  where
    lexOrSort = case lookupLexicalQualia headLemma oSort of
      Just lexQ -> lexQ
      Nothing   -> resolveSortQualia oSort

resolveSortQualia :: OntoSort -> Qualia
resolveSortQualia = \case
  TopSort     -> Qualia TopSort     AnimInanimatePassive Nothing          Nothing
  Artifact    -> Qualia Artifact    AnimInanimatePassive (Just "contain") Nothing
  Component   -> Qualia Component   AnimTeleoAutomaton   (Just "include") (Just "process")
  Endpoint    -> Qualia Endpoint    AnimTeleoAutomaton   (Just "include") (Just "process")
  Channel     -> Qualia Channel     AnimTeleoAutomaton   (Just "include") (Just "process")
  Data        -> Qualia Data        AnimInanimatePassive (Just "contain") Nothing
  Container   -> Qualia Container   AnimInanimatePassive (Just "contain") (Just "store")
  Config      -> Qualia Config      AnimInanimatePassive (Just "specify") (Just "configure")
  Eventuality -> Qualia Eventuality AnimInanimatePassive Nothing          Nothing
  Process     -> Qualia Process     AnimInanimatePassive Nothing          (Just "execute")
  Abstract    -> Qualia Abstract    AnimInanimatePassive Nothing          Nothing
  Fault       -> Qualia Fault       AnimInanimatePassive Nothing          Nothing
  Metric      -> Qualia Metric      AnimInanimatePassive Nothing          Nothing
  Protocol    -> Qualia Protocol    AnimInanimatePassive Nothing          (Just "encode")
  Agent       -> Qualia Agent       AnimSentient         Nothing          Nothing
  BotSort     -> Qualia BotSort     AnimInanimatePassive Nothing          Nothing

lexicalQualiaTable :: Map Text Qualia
lexicalQualiaTable = Map.fromList $
  -- Passive spatial / structural containers (Master's "a directory holds files"!)
  [ (w, Qualia Container AnimInanimatePassive (Just "contain") (Just "organize"))
  | w <- ["directory", "folder", "dir", "repo", "repository", "archive", "namespace", "package", "crate"]
  ]
  <>
  [ (w, Qualia Container AnimInanimatePassive (Just "contain") (Just "store"))
  | w <- ["buffer", "ringbuffer", "cache", "store", "table", "map", "bucket", "database", "array", "list", "vec", "pool", "queue"]
  ]
  <>
  [ (w, Qualia Data AnimInanimatePassive (Just "contain") (Just "encode"))
  | w <- ["struct", "record", "object", "tuple", "enum", "header", "payload", "message", "packet", "frame", "schema", "ast"]
  ]
  <>
  [ (w, Qualia Data AnimInanimatePassive (Just "bind") (Just "reference"))
  | w <- ["variable", "var", "field", "parameter", "argument", "key", "slot", "pointer", "reference"]
  ]
  <>
  [ (w, Qualia Data AnimInanimatePassive (Just "contain") (Just "define"))
  | w <- ["file", "document", "manifest", "config", "configuration"]
  ]
  <>
  -- Active synchronization / concurrency executors ("the thread holds the mutex")
  [ (w, Qualia Component AnimTeleoAutomaton Nothing (Just "execute"))
  | w <- ["thread", "task", "coroutine", "fiber", "actor", "mutex-guard"]
  ]
  <>
  -- Human / institutional agents
  [ (w, Qualia Agent AnimSentient Nothing Nothing)
  | w <- ["user", "caller", "operator", "developer", "author", "maintainer", "administrator", "admin"]
  ]

lookupLexicalQualia :: Text -> OntoSort -> Maybe Qualia
lookupLexicalQualia rawWord fallbackSort =
  let low = T.toCaseFold rawWord
  in case Map.lookup low lexicalQualiaTable of
       Just q  -> Just q
       Nothing ->
         -- Also catch compound identifiers ending in `Dir`, `Directory`, `Struct`, `Config`, `Buffer`
         if any (`T.isSuffixOf` low) ["directory", "folder", "struct", "config", "manifest"]
           then Just $ Qualia fallbackSort AnimInanimatePassive (Just "contain") (Just "define")
           else if any (`T.isSuffixOf` low) ["buffer", "cache", "store", "table", "map", "pool"]
             then Just $ Qualia Container AnimInanimatePassive (Just "contain") (Just "store")
             else Nothing

defaultCoComposedIdioms :: Set (Text, Text)
defaultCoComposedIdioms = Set.fromList
  [ ("lazy", "evaluation")
  , ("lazy", "initialization")
  , ("lazy", "loading")
  , ("lazy", "list")
  , ("lazy", "sequence")
  , ("eager", "evaluation")
  , ("dead", "letter")
  , ("dead", "code")
  , ("dead", "tuple")
  , ("orphan", "process")
  , ("orphan", "instance")
  , ("zombie", "process")
  , ("dumb", "pointer")
  , ("smart", "pointer")
  , ("smart", "contract")
  , ("rich", "text")
  , ("friendly", "url")
  , ("native", "client")
  , ("native", "app")
  , ("headless", "browser")
  ]

-- | Established mathematical, systems, and PL terms where a veridical
-- modifier ("real", "actual") selects a formal domain concept via Pustejovsky
-- (1995, Ch. 7) Co-Composition / Selective Binding rather than rhetorical emphasis.
defaultVeridicalIdioms :: Set (Text, Text)
defaultVeridicalIdioms = Set.fromList
  [ ("real", "number")
  , ("real", "part")
  , ("real", "axis")
  , ("real", "analysis")
  , ("real", "time")
  , ("real", "mode")
  , ("real", "address")
  , ("real", "uid")
  , ("real", "gid")
  , ("actual", "parameter")
  , ("actual", "argument")
  , ("actual", "type")
  ]

-- | Pustejovsky (1995, Ch. 7) / Asher (2011, Ch. 6-7) Lexicalized Co-Composition
-- for veridical modifiers ("real number", "real time", "actual parameter").
isVeridicalCoComposed :: Text -> Text -> Bool
isVeridicalCoComposed = isVeridicalCoComposedWith Set.empty

-- | Variant of 'isVeridicalCoComposed' admitting project-configured idiom pairs
-- from `strict.toml` `[lexicon] allow_idioms`. Normalizes case internally.
isVeridicalCoComposedWith :: Set (Text, Text) -> Text -> Text -> Bool
isVeridicalCoComposedWith extraIdioms modRaw headRaw =
  let modLow    = T.toCaseFold modRaw
      headLow   = T.toCaseFold headRaw
      normExtra = Set.map (bimap T.toCaseFold T.toCaseFold) extraIdioms
  in (modLow, headLow) `Set.member` normExtra
     || (modLow, headLow) `Set.member` defaultVeridicalIdioms

-- | Pustejovsky (1995, Ch. 7) / Asher (2011, Ch. 6-7) Lexicalized Co-Composition:
-- Certain modifier-head pairs select an established computational sense via
-- bidirectional functor-argument co-composition rather than literal animacy!
isCoComposedIdiom :: Text -> Text -> Bool
isCoComposedIdiom = isCoComposedIdiomWith Set.empty

-- | Variant of 'isCoComposedIdiom' admitting project-configured idiom pairs
-- from `strict.toml` `[lexicon] allow_idioms`. Normalizes case internally.
isCoComposedIdiomWith :: Set (Text, Text) -> Text -> Text -> Bool
isCoComposedIdiomWith extraIdioms modRaw headRaw =
  let modLow  = T.toCaseFold modRaw
      headLow = T.toCaseFold headRaw
      normExtra = Set.map (bimap T.toCaseFold T.toCaseFold) extraIdioms
  in (modLow, headLow) `Set.member` normExtra
     || (modLow, headLow) `Set.member` defaultCoComposedIdioms

-- | Concurrency lock-holding co-composition (`thread` / `worker` + `hold` + `lock` / `mutex`).
-- Normalizes case internally.
isLockHoldCoComposition :: Text -> Text -> Maybe Text -> Bool
isLockHoldCoComposition verbRaw subjHead mObjHead =
  T.toCaseFold verbRaw == "hold"
  && T.toCaseFold subjHead `elem` ["thread", "process", "task", "worker", "caller", "guard"]
  && case mObjHead of
       Just objHead ->
         let objLow = T.toCaseFold objHead
         in any (`T.isInfixOf` objLow) ["lock", "mutex", "semaphore", "guard", "lease", "handle", "fd"]
       Nothing -> False

-- | Rule T-TCL-Mod: Verify modifier animacy presupposition \pi_{mod} against
-- nominal head Qualia \mathcal{Q}(head), unless licensed by GL Co-Composition.
justifyModifierTCL
  :: Text          -- ^ Modifier lemma/surface
  -> Text          -- ^ Head nominal lemma/surface
  -> OntoSort      -- ^ Head ontological sort
  -> Qualia        -- ^ Head qualia \mathcal{Q}(head)
  -> AnimacyGrade  -- ^ Required animacy \pi_{req}
  -> Span          -- ^ Modifier span
  -> TclModifierOutcome
justifyModifierTCL = justifyModifierTCLWith Set.empty

-- | Variant of 'justifyModifierTCL' admitting project-configured co-composed
-- idiom pairs from `strict.toml` `[lexicon] allow_idioms`.
justifyModifierTCLWith
  :: Set (Text, Text) -- ^ Extra allowed co-composed idioms from `strict.toml`
  -> Text             -- ^ Modifier lemma/surface
  -> Text             -- ^ Head nominal lemma/surface
  -> OntoSort         -- ^ Head ontological sort
  -> Qualia           -- ^ Head qualia \mathcal{Q}(head)
  -> AnimacyGrade     -- ^ Required animacy \pi_{req}
  -> Span             -- ^ Modifier span
  -> TclModifierOutcome
justifyModifierTCLWith extraIdioms modText headText headSort headQ reqAnim modSp
  | reqAnim <= AnimInanimatePassive = TclModTrivial
  | qAnimacy headQ >= reqAnim       = TclModSatisfied
  | isCoComposedIdiomWith extraIdioms modText headText = TclModCoComposedIdiom
  | otherwise =
      let patches = case suggestAdjectiveRepair modText of
            ReplaceWithAdj rep ->
              [ EditPatch
                  { patchSummary =
                      "Replace anthropomorphic modifier \"" <> modText
                      <> "\" with non-animate \"" <> rep <> "\""
                  , patchTargetSpan = modSp
                  , patchReplacement = rep
                  , patchApplicability = PatchSafe
                  }
              , EditPatch
                  { patchSummary = "Elide anthropomorphic modifier \"" <> modText <> "\""
                  , patchTargetSpan = modSp
                  , patchReplacement = ""
                  , patchApplicability = PatchSafe
                  }
              ]
            ElideAdjectiveOnly ->
              [ EditPatch
                  { patchSummary = "Elide anthropomorphic modifier \"" <> modText <> "\""
                  , patchTargetSpan = modSp
                  , patchReplacement = ""
                  , patchApplicability = PatchSafe
                  }
              ]
            NoKnownAdjRepair ->
              [ EditPatch
                  { patchSummary = "Elide anthropomorphic modifier \"" <> modText <> "\""
                  , patchTargetSpan = modSp
                  , patchReplacement = ""
                  , patchApplicability = PatchSafe
                  }
              ]
          sortDesc =
            if headSort == qFormal headQ
              then "Q_F = " <> ontoSortName headSort
              else "sort = " <> ontoSortName headSort <> ", Q_F = " <> ontoSortName (qFormal headQ)
      in TclModViolation Diagnostic
           { diagCode = E302_AnthropomorphicAnimacy
           , diagSeverity = SevError
           , diagSpan = modSp
           , diagHeadline =
               "Anthropomorphic modifier \"" <> modText <> "\" presupposes "
               <> renderAnimacy reqAnim <> ", but \"" <> headText <> "\" is "
               <> renderAnimacy (qAnimacy headQ)
           , diagExplanation =
               "In Asher's (2011) Type Composition Logic, \"" <> modText
               <> "\" carries type presupposition \\pi(x : " <> renderAnimacy reqAnim
               <> "). Head nominal \"" <> headText <> "\" (" <> sortDesc
               <> ") lacks animate qualia and participates in no licensed GL co-composition."
           , diagAlgorithm = "Asher TCL Presupposition & GL Co-Composition (T-TCL-Animacy)"
           , diagPatches = patches
           }

-- | Rule T-TCL-Veridical: Verify whether a veridical / trouser-word modifier
-- ("real", "actual", "genuine", "authentic", "legitimate") is licensed by
-- Generative Lexicon Co-Composition against the head nominal's qualia, or must
-- percolate a privative-foil obligation \pi_{foil} to the governing sentence.
justifyVeridicalTCL
  :: CollocMode  -- ^ Modifier collocation mode
  -> Text        -- ^ Modifier lemma
  -> Text        -- ^ Modifier surface form
  -> Text        -- ^ Head nominal lemma
  -> Text        -- ^ Head nominal surface form
  -> OntoSort    -- ^ Head ontological sort
  -> Qualia      -- ^ Head qualia \mathcal{Q}(head)
  -> Span        -- ^ Modifier span
  -> Span        -- ^ Combined N-bar span
  -> TclVeridicalOutcome
justifyVeridicalTCL = justifyVeridicalTCLWith Set.empty

-- | Variant of 'justifyVeridicalTCL' admitting project-configured co-composed
-- idiom pairs from `strict.toml` `[lexicon] allow_idioms`.
justifyVeridicalTCLWith
  :: Set (Text, Text) -- ^ Extra allowed co-composed idioms from `strict.toml`
  -> CollocMode       -- ^ Modifier collocation mode
  -> Text             -- ^ Modifier lemma
  -> Text             -- ^ Modifier surface form
  -> Text             -- ^ Head nominal lemma
  -> Text             -- ^ Head nominal surface form
  -> OntoSort         -- ^ Head ontological sort
  -> Qualia           -- ^ Head qualia \mathcal{Q}(head)
  -> Span             -- ^ Modifier span
  -> Span             -- ^ Combined N-bar span
  -> TclVeridicalOutcome
justifyVeridicalTCLWith extraIdioms mode modLemma modSurf headLemma headSurf headSort headQ modSp fullSp =
  case mode of
    Intersective       -> TclVeridicalTrivial
    SubsectiveGradable -> TclVeridicalTrivial
    EvaluativeSpeaker  -> TclVeridicalTrivial
    EvidentialQuant    -> TclVeridicalTrivial
    PrivativeFoil      -> TclVeridicalTrivial
    VeridicalModifier vk -> case vk of
      VeridicalTrouser
        | isVeridicalCoComposedWith extraIdioms modLemma headLemma ->
            TclVeridicalCoComposedIdiom
        | otherwise ->
            let target = VeridicalAttributive AttributiveVeridicalTarget
                  { avtHeadSurface = headSurf
                  , avtHeadLemma   = headLemma
                  , avtHeadSort    = headSort
                  , avtFormalQual  = qFormal headQ
                  }
            in TclVeridicalRequiresFoil (NeedVeridicalFoil modSurf modSp target fullSp)
      VeridicalVerum ->
        TclVeridicalVerumViolation (NeedVeridicalVerum modSurf modSp headSurf fullSp)

-- | Rule T-TCL-Subj: Verify clausal subject NP Qualia \mathcal{Q}(subj) against
-- the predicate's (or percolated psychological adverb's!) animacy presupposition \pi_{subj}.
justifySubjectTCL
  :: AnimacyGrade  -- ^ Required subject animacy \pi_{subj}
  -> Maybe Text    -- ^ Optional object head lemma (for lock-holding co-composition)
  -> Text          -- ^ Subject head lemma/surface
  -> OntoSort      -- ^ Subject ontological sort
  -> Qualia        -- ^ Subject qualia \mathcal{Q}(subj)
  -> AnimacyOrigin -- ^ Origin of subject animacy presupposition (verb vs percolated adverb)
  -> TclSubjectOutcome
justifySubjectTCL reqAnim mObjHead subjHead subjSort subjQ origin
  | reqAnim <= AnimInanimatePassive = TclSubjTrivial
  | qAnimacy subjQ >= reqAnim       = TclSubjSatisfied
  | otherwise =
      let sortDesc =
            if subjSort == qFormal subjQ
              then ontoSortName subjSort
              else ontoSortName subjSort <> " (Q_F = " <> ontoSortName (qFormal subjQ) <> ")"
      in case origin of
           -- Case 1: Percolated subject-oriented psychological adverb ("HttpRouter eagerly rejects...")
           OriginPercolatedAdverb advSurf advSp _verbLemma verbSurf _vpSp ->
             TclSubjViolation Diagnostic
               { diagCode = E302_AnthropomorphicAnimacy
               , diagSeverity = SevError
               , diagSpan = advSp
               , diagHeadline =
                   "Subject-oriented animate adverb \"" <> advSurf
                   <> "\" clashes with inanimate subject \"" <> subjHead <> "\""
               , diagExplanation =
                   "Via TCL \\pi-presupposition percolation along (S\\NP)/(S\\NP) over \""
                   <> verbSurf <> "\", adverb \""
                   <> advSurf <> "\" imposes \\pi(subj : " <> renderAnimacy reqAnim
                   <> ") on the VP lambda-binder, which fails when saturated by \""
                   <> subjHead <> "\" (" <> sortDesc <> ") : "
                   <> renderAnimacy (qAnimacy subjQ) <> "."
               , diagAlgorithm = "Asher TCL Lambda-Presupposition Percolation (T-TCL-Animacy)"
               , diagPatches =
                   [ EditPatch
                       { patchSummary = "Elide anthropomorphic adverb \"" <> advSurf <> "\""
                       , patchTargetSpan = advSp
                       , patchReplacement = ""
                       , patchApplicability = PatchSafe
                       }
                   ]
               }
           -- Case 2: Somatic / Sentient / Effector Verb Clash ("A directory holds files", "The config lives in...")
           OriginVerb verbLemma verbSurf vpSp
             | isLockHoldCoComposition verbLemma subjHead mObjHead ->
                 TclSubjLockHoldCoComposition
             | otherwise ->
                 let repairs = synthesizeQualiaVerbRepairs verbLemma verbSurf subjQ
                     patches =
                       [ EditPatch
                           { patchSummary =
                               "Project " <> renderQualiaRepairRole qvrRole <> " qualia of \"" <> subjHead
                               <> "\": replace \"" <> verbSurf <> "\" with \"" <> qvrVerb <> "\""
                           , patchTargetSpan = vpSp
                           , patchReplacement = qvrVerb
                           , patchApplicability = PatchSafe
                           }
                       | QualiaVerbRepair { qvrRole, qvrVerb } <- repairs
                       ]
                     qualiaNote = case (qConstitutive subjQ, qTelic subjQ) of
                       (Just qc, Just qt) ->
                         " Nominal qualia of \"" <> subjHead <> "\": Q_C = `" <> qc
                         <> "`, Q_T = `" <> qt <> "`."
                       (Just qc, Nothing) ->
                         " Nominal Constitutive qualia of \"" <> subjHead <> "\": Q_C = `" <> qc <> "`."
                       (Nothing, Just qt) ->
                         " Nominal Telic qualia of \"" <> subjHead <> "\": Q_T = `" <> qt <> "`."
                       (Nothing, Nothing) ->
                         ""
                 in TclSubjViolation Diagnostic
                      { diagCode = E302_AnthropomorphicAnimacy
                      , diagSeverity = SevError
                      , diagSpan = vpSp
                      , diagHeadline =
                          "Animacy clash: predicate \"" <> verbSurf <> "\" presupposes "
                          <> renderAnimacy reqAnim <> ", got \"" <> subjHead <> "\" : "
                          <> renderAnimacy (qAnimacy subjQ)
                      , diagExplanation =
                          "In Asher's (2011) TCL + Pustejovsky's (1995) Generative Lexicon, \""
                          <> verbSurf <> "\" imposes presupposition \\pi(x : " <> renderAnimacy reqAnim
                          <> ") and admits no coercive functor from " <> sortDesc
                          <> "." <> qualiaNote
                      , diagAlgorithm = "Asher TCL + Pustejovsky Qualia Projection (T-TCL-Animacy)"
                      , diagPatches = patches
                      }

-- | Synthesize inflected replacement verbs by projecting the subject nominal's
-- Constitutive (Q_C) and Telic (Q_T) qualia!
synthesizeQualiaVerbRepairs :: Text -> Text -> Qualia -> [QualiaVerbRepair]
synthesizeQualiaVerbRepairs verbLemma verbSurf Qualia { qConstitutive, qTelic } =
  let is3sg = isThirdSingularSurface verbLemma verbSurf
      inflect v = if is3sg then inflect3sg v else v
      verbTable :: Map Text [QualiaVerbRepair]
      verbTable = Map.fromList
        [ ( "hold"
          , let qcCandidate = case qConstitutive of
                  Just qc -> qc
                  Nothing -> "contain"
                qtCandidate = case qTelic of
                  Just qt ->
                    if qt == "store"
                      then [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "store")]
                      else []
                  Nothing -> []
            in QualiaVerbRepair (RoleAxis AxisConstitutive) (inflect qcCandidate) : qtCandidate
          )
        , ( "live"
          , [ QualiaVerbRepair RoleLocativeStative (if is3sg then "is located" else "are located")
            , QualiaVerbRepair RoleTelicStorage    (if is3sg then "is stored"  else "are stored")
            ]
          )
        , ( "sit"
          , [ QualiaVerbRepair RoleLocativeStative (if is3sg then "is located" else "are located") ]
          )
        , ( "reside"
          , [ QualiaVerbRepair RoleLocativeStative (if is3sg then "is stored" else "are stored") ]
          )
        , ( "know"
          , let qcCandidate = case qConstitutive of
                  Just qc -> qc
                  Nothing -> "record"
            in [ QualiaVerbRepair (RoleAxis AxisConstitutive) (inflect qcCandidate)
               , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "index")
               ]
          )
        , ( "remember"
          , [ QualiaVerbRepair (RoleAxis AxisTelic)        (inflect "cache")
            , QualiaVerbRepair (RoleAxis AxisConstitutive) (inflect "store")
            ]
          )
        , ( "understand"
          , [ QualiaVerbRepair (RoleAxis AxisTelic)        (inflect "parse")
            , QualiaVerbRepair (RoleAxis AxisConstitutive) (inflect "support")
            ]
          )
        , ("want",       [QualiaVerbRepair RolePrecondition (inflect "require")])
        , ("expect",     [QualiaVerbRepair RolePrecondition (inflect "require")])
        , ("need",       [QualiaVerbRepair RolePrecondition (inflect "require")])
        , ( "decide"
          , [ QualiaVerbRepair (RoleAxis AxisTelic) (inflect "select")
            , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "determine")
            ]
          )
        , ("choose",     [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "select")])
        , ( "see"
          , [ QualiaVerbRepair (RoleAxis AxisTelic) (inflect "receive")
            , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "read")
            ]
          )
        , ("look",       [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "inspect")])
        , ( "watch"
          , [ QualiaVerbRepair (RoleAxis AxisTelic) (inflect "monitor")
            , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "poll")
            ]
          )
        , ("talk",       [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "communicate")])
        , ("ask",        [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "query")])
        , ("tell",       [QualiaVerbRepair (RoleAxis AxisTelic) (inflect "signal")])
        , ( "grab"
          , [ QualiaVerbRepair (RoleAxis AxisTelic) (inflect "acquire")
            , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "read")
            ]
          )
        , ( "swallow"
          , [ QualiaVerbRepair (RoleAxis AxisTelic) (inflect "suppress")
            , QualiaVerbRepair (RoleAxis AxisTelic) (inflect "discard")
            ]
          )
        , ("choke",      [QualiaVerbRepair RoleFaultTransition (inflect "fail")])
        , ("care",       [QualiaVerbRepair RoleInvariance (if is3sg then "depends" else "depend")])
        ]
  in case Map.lookup (T.toCaseFold verbLemma) verbTable of
       Just repairs -> repairs
       Nothing -> case qTelic of
         Just qt -> [QualiaVerbRepair (RoleAxis AxisTelic) (inflect qt)]
         Nothing -> case qConstitutive of
           Just qc -> [QualiaVerbRepair (RoleAxis AxisConstitutive) (inflect qc)]
           Nothing -> []

adjectiveRepairTable :: Map Text AdjRepairStrategy
adjectiveRepairTable = Map.fromList
  [ ("smart",       ReplaceWithAdj "automated")
  , ("clever",      ReplaceWithAdj "specialized")
  , ("intelligent", ReplaceWithAdj "automated")
  , ("aware",       ReplaceWithAdj "configured")
  , ("lazy",        ReplaceWithAdj "deferred")
  , ("greedy",      ReplaceWithAdj "first-match")
  , ("friendly",    ReplaceWithAdj "ergonomic")
  , ("polite",      ReplaceWithAdj "rate-limited")
  , ("confused",    ReplaceWithAdj "inconsistent")
  , ("happy",       ElideAdjectiveOnly)
  , ("sad",         ElideAdjectiveOnly)
  , ("angry",       ElideAdjectiveOnly)
  , ("eager",       ElideAdjectiveOnly)
  , ("reluctant",   ElideAdjectiveOnly)
  ]

-- | Suggest an objective, non-anthropomorphic repair strategy for an animate adjective.
suggestAdjectiveRepair :: Text -> AdjRepairStrategy
suggestAdjectiveRepair adjRaw =
  case Map.lookup (T.toCaseFold adjRaw) adjectiveRepairTable of
    Just strategy -> strategy
    Nothing       -> NoKnownAdjRepair

isThirdSingularSurface :: Text -> Text -> Bool
isThirdSingularSurface lemma surf =
  let l = T.toCaseFold lemma
      s = T.toCaseFold surf
  in s /= l && "s" `T.isSuffixOf` s && not ("ss" `T.isSuffixOf` s)

inflect3sg :: Text -> Text
inflect3sg v
  | "y" `T.isSuffixOf` v && not (any (`T.isSuffixOf` v) ["ay", "ey", "oy", "uy"]) =
      T.dropEnd 1 v <> "ies"
  | any (`T.isSuffixOf` v) ["s", "sh", "ch", "x", "z"] =
      v <> "es"
  | otherwise =
      v <> "s"
