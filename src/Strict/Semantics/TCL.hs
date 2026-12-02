-- | Nicholas Asher's (2011) Type Composition Logic (TCL) combined with
-- James Pustejovsky's (1995) Generative Lexicon (GL) Qualia Structure for
-- fine-grained animacy presupposition checking, co-composition licensing,
-- and qualia-projected de-anthropomorphization repairs.
module Strict.Semantics.TCL
  ( AnimacyGrade (..)
  , renderAnimacy
  , Qualia (..)
  , resolveNominalQualia
  , isCoComposedIdiom
  , isCoComposedIdiomWith
  , justifyModifierTCL
  , justifyModifierTCLWith
  , justifySubjectTCL
  ) where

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

-- | Pustejovsky (1995) Generative Lexicon Qualia Structure attached to a
-- nominal type: \mathcal{Q} = \langle Q_F, \alpha, Q_C, Q_T \rangle.
data Qualia = Qualia
  { qFormal       :: !OntoSort       -- ^ Q_F: taxonomic host sort
  , qAnimacy      :: !AnimacyGrade   -- ^ Intrinsic animacy/effector stratum
  , qConstitutive :: !(Maybe Text)   -- ^ Q_C: stative part-whole/containment relation
  , qTelic        :: !(Maybe Text)   -- ^ Q_T: canonical purpose/function verb lemma
  }
  deriving stock (Eq, Ord, Show)

-- | Compute the Pustejovsky Qualia record \mathcal{Q}(n) from a nominal's head
-- lemma, grounding status, and ontological sort.
resolveNominalQualia :: Text -> RefStatus -> OntoSort -> Qualia
resolveNominalQualia headLemma status oSort =
  case status of
    Deictic (DiscourseParticipant _) ->
      Qualia Agent AnimSentient Nothing Nothing
    _ | oSort == Agent ->
          Qualia Agent AnimSentient Nothing Nothing
      | Just lexQ <- lookupLexicalQualia (T.toCaseFold headLemma) oSort ->
          lexQ
      | oSort `isSubsort` Component ->
          -- Executable subsystems (HttpRouter, PayloadCodec) are TeleoAutomata,
          -- EXCEPT passive containers/configs which are InanimatePassive!
          Qualia oSort AnimTeleoAutomaton (Just "include") (Just "process")
      | oSort == Process ->
          Qualia Process AnimTeleoAutomaton (Just "comprise") (Just "execute")
      | oSort == Container ->
          Qualia Container AnimInanimatePassive (Just "contain") (Just "store")
      | oSort == Config ->
          Qualia Config AnimInanimatePassive (Just "specify") (Just "configure")
      | oSort == Protocol ->
          Qualia Protocol AnimInanimatePassive (Just "define") (Just "encode")
      | otherwise ->
          Qualia oSort AnimInanimatePassive (Just "contain") Nothing

lookupLexicalQualia :: Text -> OntoSort -> Maybe Qualia
lookupLexicalQualia low fallbackSort = case low of
  -- Passive spatial / structural containers (Master's "a directory holds files"!)
  w | w `elem` ["directory", "folder", "dir", "repo", "repository", "archive", "namespace", "package", "crate"] ->
      Just $ Qualia Container AnimInanimatePassive (Just "contain") (Just "organize")
  w | w `elem` ["buffer", "ringbuffer", "cache", "store", "table", "map", "bucket", "database", "array", "list", "vec", "pool", "queue"] ->
      Just $ Qualia Container AnimInanimatePassive (Just "contain") (Just "store")
  w | w `elem` ["struct", "record", "object", "tuple", "enum", "header", "payload", "message", "packet", "frame", "schema", "ast"] ->
      Just $ Qualia Data AnimInanimatePassive (Just "contain") (Just "encode")
  w | w `elem` ["variable", "var", "field", "parameter", "argument", "key", "slot", "pointer", "reference"] ->
      Just $ Qualia Data AnimInanimatePassive (Just "bind") (Just "reference")
  w | w `elem` ["file", "document", "manifest", "config", "configuration"] ->
      Just $ Qualia Data AnimInanimatePassive (Just "contain") (Just "define")
  -- Active synchronization / concurrency executors ("the thread holds the mutex")
  w | w `elem` ["thread", "task", "coroutine", "fiber", "actor", "mutex-guard"] ->
      Just $ Qualia Component AnimTeleoAutomaton Nothing (Just "execute")
  -- Human / institutional agents
  w | w `elem` ["user", "caller", "operator", "developer", "author", "maintainer", "administrator", "admin"] ->
      Just $ Qualia Agent AnimSentient Nothing Nothing
  _ ->
    -- Also catch compound identifiers ending in `Dir`, `Directory`, `Struct`, `Config`, `Buffer`
    if any (`T.isSuffixOf` low) ["directory", "folder", "struct", "config", "manifest"]
      then Just $ Qualia fallbackSort AnimInanimatePassive (Just "contain") (Just "define")
      else if any (`T.isSuffixOf` low) ["buffer", "cache", "store", "table", "map", "pool"]
        then Just $ Qualia Container AnimInanimatePassive (Just "contain") (Just "store")
        else Nothing

-- | Pustejovsky (1995, Ch. 7) / Asher (2011, Ch. 6-7) Lexicalized Co-Composition:
-- Certain modifier-head pairs select an established computational sense via
-- bidirectional functor-argument co-composition rather than literal animacy!
isCoComposedIdiom :: Text -> Text -> Bool
isCoComposedIdiom = isCoComposedIdiomWith Set.empty

-- | Variant of 'isCoComposedIdiom' admitting project-configured idiom pairs
-- from `strict.toml` `[lexicon] allow_idioms`.
isCoComposedIdiomWith :: Set (Text, Text) -> Text -> Text -> Bool
isCoComposedIdiomWith extraIdioms modLow headLow =
  (modLow, headLow) `Set.member` extraIdioms
  || (modLow, headLow) `elem`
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

-- | Concurrency lock-holding co-composition (`thread` / `worker` + `hold` + `lock` / `mutex`).
isLockHoldCoComposition :: Text -> Text -> Maybe Text -> Bool
isLockHoldCoComposition verbLemma subjHead mObjHead =
  verbLemma == "hold"
  && T.toCaseFold subjHead `elem` ["thread", "process", "task", "worker", "caller", "guard"]
  && case T.toCaseFold <$> mObjHead of
       Just o -> any (`T.isInfixOf` o) ["lock", "mutex", "semaphore", "guard", "lease", "handle", "fd"]
       Nothing -> False

-- | Rule T-TCL-Mod: Verify modifier animacy presupposition \pi_{mod} against
-- nominal head Qualia \mathcal{Q}(head), unless licensed by GL Co-Composition.
justifyModifierTCL
  :: Text          -- ^ Modifier lemma
  -> Text          -- ^ Modifier surface
  -> Span          -- ^ Modifier span
  -> AnimacyGrade  -- ^ Required animacy \pi_{req}
  -> Text          -- ^ Head lemma
  -> Text          -- ^ Head surface
  -> Qualia        -- ^ Head qualia \mathcal{Q}(head)
  -> Span          -- ^ Full modified constituent span
  -> CoeffectBag
justifyModifierTCL = justifyModifierTCLWith Set.empty

justifyModifierTCLWith
  :: Set (Text, Text) -- ^ Extra allowed co-composed idioms from `strict.toml`
  -> Text             -- ^ Modifier lemma
  -> Text             -- ^ Modifier surface
  -> Span             -- ^ Modifier span
  -> AnimacyGrade     -- ^ Required animacy \pi_{req}
  -> Text             -- ^ Head lemma
  -> Text             -- ^ Head surface
  -> Qualia           -- ^ Head qualia \mathcal{Q}(head)
  -> Span             -- ^ Full modified constituent span
  -> CoeffectBag
justifyModifierTCLWith extraIdioms modLemma modSurf modSp reqAnim headLemma headSurf headQ _fullSp
  | reqAnim <= AnimInanimatePassive = emptyBag
  | qAnimacy headQ >= reqAnim       = emptyBag
  | isCoComposedIdiomWith extraIdioms (T.toCaseFold modLemma) (T.toCaseFold headLemma) = emptyBag
  | otherwise =
      let replacement = suggestAdjectiveRepair (T.toCaseFold modLemma) headQ
          patches =
            (case replacement of
               Just rep ->
                 [ EditPatch
                     { patchSummary =
                         "Replace anthropomorphic modifier \"" <> modSurf
                         <> "\" with non-animate \"" <> rep <> "\""
                     , patchTargetSpan = modSp
                     , patchReplacement = rep
                     , patchApplicability = PatchSafe
                     }
                 ]
               Nothing -> [])
            <> [ EditPatch
                   { patchSummary = "Elide anthropomorphic modifier \"" <> modSurf <> "\""
                   , patchTargetSpan = modSp
                   , patchReplacement = ""
                   , patchApplicability = PatchSafe
                   }
               ]
      in emitDiag Diagnostic
           { diagCode = E302_AnthropomorphicAnimacy
           , diagSeverity = SevError
           , diagSpan = modSp
           , diagHeadline =
               "Anthropomorphic modifier \"" <> modSurf <> "\" presupposes "
               <> renderAnimacy reqAnim <> ", but \"" <> headSurf <> "\" is "
               <> renderAnimacy (qAnimacy headQ)
           , diagExplanation =
               "In Asher's (2011) Type Composition Logic, \"" <> modSurf
               <> "\" carries type presupposition \\pi(x : " <> renderAnimacy reqAnim
               <> "). Head nominal \"" <> headSurf <> "\" (Q_F = "
               <> T.pack (show (qFormal headQ)) <> ") lacks animate qualia and "
               <> "participates in no licensed GL co-composition."
           , diagAlgorithm = "Asher TCL Presupposition & GL Co-Composition (T-TCL-Animacy)"
           , diagPatches = patches
           }

-- | Rule T-TCL-Subj: Verify clausal subject NP Qualia \mathcal{Q}(subj) against
-- the predicate's (or percolated psychological adverb's!) animacy presupposition \pi_{subj}.
justifySubjectTCL
  :: Text                 -- ^ Predicate verb lemma
  -> Text                 -- ^ Predicate surface
  -> Span                 -- ^ Clause/VP span
  -> AnimacyGrade         -- ^ Required subject animacy \pi_{subj}
  -> Maybe (Text, Span)   -- ^ Optional subject-oriented adverb that raised \pi_{subj}
  -> Text                 -- ^ Subject head lemma
  -> Text                 -- ^ Subject surface
  -> Qualia               -- ^ Subject qualia \mathcal{Q}(subj)
  -> Span                 -- ^ Subject span
  -> Maybe Text           -- ^ Optional object head lemma (for lock-holding co-composition)
  -> CoeffectBag
justifySubjectTCL verbLemma verbSurf vpSp reqAnim mAdvOrigin subjHead subjSurf subjQ _subjSp mObjHead
  | reqAnim <= AnimInanimatePassive = emptyBag
  | qAnimacy subjQ >= reqAnim       = emptyBag
  | isLockHoldCoComposition (T.toCaseFold verbLemma) subjHead mObjHead = emptyBag
  -- Case 1: Percolated subject-oriented psychological adverb ("HttpRouter eagerly rejects...")
  | Just (advSurf, advSp) <- mAdvOrigin =
      emitDiag Diagnostic
        { diagCode = E302_AnthropomorphicAnimacy
        , diagSeverity = SevError
        , diagSpan = advSp
        , diagHeadline =
            "Subject-oriented animate adverb \"" <> advSurf
            <> "\" clashes with inanimate subject \"" <> subjSurf <> "\""
        , diagExplanation =
            "Via TCL \\pi-presupposition percolation along (S\\NP)/(S\\NP), adverb \""
            <> advSurf <> "\" imposes \\pi(subj : " <> renderAnimacy reqAnim
            <> ") on the VP lambda-binder, which fails when saturated by \""
            <> subjSurf <> "\" : " <> renderAnimacy (qAnimacy subjQ) <> "."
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
  | otherwise =
      let repairs = synthesizeQualiaVerbRepairs verbLemma verbSurf subjQ
          patches =
            [ EditPatch
                { patchSummary =
                    "Project " <> qualiaRole <> " qualia of \"" <> subjHead
                    <> "\": replace \"" <> verbSurf <> "\" with \"" <> repVerb <> "\""
                , patchTargetSpan = vpSp
                , patchReplacement = repVerb
                , patchApplicability = PatchSafe
                }
            | (qualiaRole, repVerb) <- repairs
            ]
          qualiaNote = case (qConstitutive subjQ, qTelic subjQ) of
            (Just qc, Just qt) ->
              " Nominal qualia of \"" <> subjHead <> "\": Q_C = `" <> qc
              <> "`, Q_T = `" <> qt <> "`."
            (Just qc, Nothing) ->
              " Nominal Constitutive qualia of \"" <> subjHead <> "\": Q_C = `" <> qc <> "`."
            _ -> ""
      in emitDiag Diagnostic
           { diagCode = E302_AnthropomorphicAnimacy
           , diagSeverity = SevError
           , diagSpan = vpSp
           , diagHeadline =
               "Animacy clash: predicate \"" <> verbSurf <> "\" presupposes "
               <> renderAnimacy reqAnim <> ", got \"" <> subjSurf <> "\" : "
               <> renderAnimacy (qAnimacy subjQ)
           , diagExplanation =
               "In Asher's (2011) TCL + Pustejovsky's (1995) Generative Lexicon, \""
               <> verbSurf <> "\" imposes presupposition \\pi(x : " <> renderAnimacy reqAnim
               <> ") and admits no coercive functor from " <> T.pack (show (qFormal subjQ))
               <> "." <> qualiaNote
           , diagAlgorithm = "Asher TCL + Pustejovsky Qualia Projection (T-TCL-Animacy)"
           , diagPatches = patches
           }

-- | Synthesize inflected replacement verbs by projecting the subject nominal's
-- Constitutive (Q_C) and Telic (Q_T) qualia!
synthesizeQualiaVerbRepairs :: Text -> Text -> Qualia -> [(Text, Text)]
synthesizeQualiaVerbRepairs verbLemma verbSurf Qualia {..} =
  let is3sg = isThirdSingularSurface verbLemma verbSurf
      inflect v = if is3sg then inflect3sg v else v
  in case T.toCaseFold verbLemma of
       "hold" ->
         let qcCandidate = maybe "contain" id qConstitutive
             qtCandidate = case qTelic of
               Just "store" -> [("Telic (Q_T)", inflect "store")]
               _            -> []
         in ("Constitutive (Q_C)", inflect qcCandidate) : qtCandidate
       "live" ->
         [ ("Locative-Stative", if is3sg then "is located" else "are located")
         , ("Telic-Storage",    if is3sg then "is stored"  else "are stored")
         ]
       "sit" ->
         [ ("Locative-Stative", if is3sg then "is located" else "are located") ]
       "reside" ->
         [ ("Locative-Stative", if is3sg then "is stored" else "are stored") ]
       "know" ->
         [ ("Constitutive (Q_C)", inflect (maybe "record" id qConstitutive))
         , ("Telic (Q_T)",        inflect "index")
         ]
       "remember" ->
         [ ("Telic (Q_T)", inflect "cache"), ("Constitutive (Q_C)", inflect "store") ]
       "understand" ->
         [ ("Telic (Q_T)", inflect "parse"), ("Constitutive (Q_C)", inflect "support") ]
       "want" ->
         [ ("Precondition", inflect "require") ]
       "expect" ->
         [ ("Precondition", inflect "require") ]
       "need" ->
         [ ("Precondition", inflect "require") ]
       "decide" ->
         [ ("Telic (Q_T)", inflect "select"), ("Telic (Q_T)", inflect "determine") ]
       "choose" ->
         [ ("Telic (Q_T)", inflect "select") ]
       "see" ->
         [ ("Telic (Q_T)", inflect "receive"), ("Telic (Q_T)", inflect "read") ]
       "look" ->
         [ ("Telic (Q_T)", inflect "inspect") ]
       "watch" ->
         [ ("Telic (Q_T)", inflect "monitor"), ("Telic (Q_T)", inflect "poll") ]
       "talk" ->
         [ ("Telic (Q_T)", inflect "communicate") ]
       "ask" ->
         [ ("Telic (Q_T)", inflect "query") ]
       "tell" ->
         [ ("Telic (Q_T)", inflect "signal") ]
       "grab" ->
         [ ("Telic (Q_T)", inflect "acquire"), ("Telic (Q_T)", inflect "read") ]
       "swallow" ->
         [ ("Telic (Q_T)", inflect "suppress"), ("Telic (Q_T)", inflect "discard") ]
       "choke" ->
         [ ("Fault-Transition", inflect "fail") ]
       "care" ->
         [ ("Invariance", if is3sg then "depends" else "depend") ]
       _ ->
         case qTelic of
           Just qt -> [("Telic (Q_T)", inflect qt)]
           Nothing -> case qConstitutive of
             Just qc -> [("Constitutive (Q_C)", inflect qc)]
             Nothing -> []

suggestAdjectiveRepair :: Text -> Qualia -> Maybe Text
suggestAdjectiveRepair adjLow _q = case adjLow of
  "smart"       -> Just "automated"
  "clever"      -> Just "specialized"
  "aware"       -> Just "configured"
  "eager"       -> Just "strict"
  "lazy"        -> Just "deferred"
  "happy"       -> Nothing
  "friendly"    -> Just "ergonomic"
  "polite"      -> Just "rate-limited"
  "confused"    -> Just "inconsistent"
  "reluctant"   -> Nothing
  _             -> Nothing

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
