{-# LANGUAGE NamedFieldPuns #-}

-- | Neo-Davidsonian eventuality logical forms (Parsons 1990), Discourse
-- Representation Theory (Kamp & Reyle 1993), Segmented Discourse
-- Representation Theory (SDRT) rhetorical relations (Asher & Lascarides 2003),
-- Centering grammatical obliqueness hierarchy (Grosz, Joshi & Weinstein 1995),
-- and canonical semantic signatures for quotienting spurious derivations.
module Strict.Semantics.LogicalForm
  ( Polarity (..)
  , flipPolarity
  , RhetoricalRel (..)
  , isContrastiveOrExceptive
  , isExplicitTransition
  , GramRole (..)
  , FocusMark (..)
  , EntityRef (..)
  , ParticipantKind (..)
  , EntityKey (..)
  , entityKey
  , renderEntityKey
  , entityCanonicalKey
  , InfoClass (..)
  , AttachTargetCat (..)
  , renderAttachTargetCat
  , ModAttachment (..)
  , ClauseLF (..)
  , clauseEntities
  , DuplexCond (..)
  , CoordSentence (..)
  , SentenceLF (..)
  , sentenceClauses
  , dischargeSentenceEffects
  , dischargeSentenceEffectsWithFoils
  , SemSig (..)
  , sentenceSemSig
  ) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Semantics.Sort
import Strict.Types.Span

data Polarity
  = PolPos
  | PolNeg
  deriving stock (Eq, Ord, Show)

flipPolarity :: Polarity -> Polarity
flipPolarity PolPos = PolNeg
flipPolarity PolNeg = PolPos

-- | SDRT rhetorical / discourse relations (Asher & Lascarides 2003) realized by
-- overt lexical connectives or covert parataxis.
data RhetoricalRel
  = RNullParataxis     -- ^ Covert juxtaposition with zero overt discourse marker
  | RContrast          -- ^ "whereas", "however", "but", "unlike", "conversely", "yet", "instead"
  | RConcession        -- ^ "although", "though", "despite", "while"
  | RCondition         -- ^ "if", "when", "whenever", "unless", "provided"
  | RException         -- ^ "except", "unless", "without", "other than"
  | RInstrument        -- ^ "by", "via", "using", "through"
  | RCauseResult       -- ^ "because", "since", "therefore", "thus", "consequently", "so"
  | RElaboration       -- ^ "specifically", "namely", "for example", "in particular"
  | RContinuation      -- ^ "and", "also", "furthermore", "moreover", "then"
  deriving stock (Eq, Ord, Show)

isContrastiveOrExceptive :: RhetoricalRel -> Bool
isContrastiveOrExceptive = \case
  RNullParataxis -> False
  RContrast      -> True
  RConcession    -> True
  RCondition     -> False
  RException     -> True
  RInstrument    -> False
  RCauseResult   -> False
  RElaboration   -> False
  RContinuation  -> False

isExplicitTransition :: RhetoricalRel -> Bool
isExplicitTransition = \case
  RNullParataxis -> False
  RContrast      -> True
  RConcession    -> True
  RCondition     -> True
  RException     -> True
  RInstrument    -> True
  RCauseResult   -> True
  RElaboration   -> True
  RContinuation  -> True

-- | Grammatical obliqueness hierarchy (Grosz, Joshi & Weinstein 1995;
-- Barzilay & Lapata 2008): RoleSubj < RoleObj < RoleOblique.
-- Derived Ord orders RoleSubj first so sorting yields ranked Forward-Looking Centers C_f.
data GramRole
  = RoleSubj
  | RoleObj
  | RoleOblique
  deriving stock (Eq, Ord, Show)

-- | Rooth (1992) alternative-semantics focus annotation on a discourse entity.
data FocusMark
  = Unfocused
  | RoothFocused
  deriving stock (Eq, Ord, Show)

-- | Discourse referent realization within a clause.
data EntityRef = EntityRef
  { entHeadLemma :: !Text
  , entSurface   :: !Text
  , entStatus    :: !RefStatus
  , entSort      :: !OntoSort
  , entRole      :: !GramRole
  , entMods      :: ![Text]
  , entFocus     :: !FocusMark
  , entSpan      :: !Span
  }
  deriving stock (Eq, Ord, Show)

-- | Normalized discourse participant role for indexical pronouns and nouns.
data ParticipantKind
  = PartFirstPerson
  | PartSecondPerson
  | PartOther !Text
  deriving stock (Eq, Ord, Show)

-- | Structured canonical discourse referent key used by Centering Theory and
-- Entity Grid matrices.
data EntityKey
  = KeySymbol !SymbolId
  | KeyPrimitive !Text
  | KeyMetaphor !Text
  | KeyCode !Text
  | KeyParticipant !ParticipantKind
  | KeyBareDem !Text
  | KeyPersonalAnaphor !Text
  | KeyTerm !Text
  deriving stock (Eq, Ord, Show)

-- | Extract the structured, case-folded canonical key of an 'EntityRef'.
entityKey :: EntityRef -> EntityKey
entityKey EntityRef { entHeadLemma, entStatus } = case entStatus of
  Grounded (SymbolId s)          -> KeySymbol (SymbolId (T.toCaseFold s))
  BoundAlias _alias (SymbolId s) -> KeySymbol (SymbolId (T.toCaseFold s))
  StdPrimitive p                 -> KeyPrimitive (T.toCaseFold p)
  UnboundMetaphor m              -> KeyMetaphor (T.toCaseFold m)
  AutonymousCode c               -> KeyCode (T.toCaseFold c)
  Deictic deicticKind            -> case deicticKind of
    DiscourseParticipant p -> KeyParticipant (classifyParticipant p)
    BareDemonstrative d    -> KeyBareDem (T.toCaseFold d)
    DetDemonstrative {}    -> KeyTerm (T.toCaseFold entHeadLemma)
    PersonalAnaphor a      -> KeyPersonalAnaphor (T.toCaseFold a)
  OpenTerm t                     -> KeyTerm (T.toCaseFold t)
  where
    classifyParticipant w =
      let lw = T.toCaseFold w
      in if lw `elem` ["i", "we", "me", "us", "our"]
           then PartFirstPerson
           else if lw `elem` ["you", "your", "caller", "client", "user"]
             then PartSecondPerson
             else PartOther lw

-- | Render a structured 'EntityKey' with its canonical namespace prefix.
renderEntityKey :: EntityKey -> Text
renderEntityKey = \case
  KeySymbol (SymbolId s)          -> "sym:" <> T.toCaseFold s
  KeyPrimitive p                  -> "prim:" <> T.toCaseFold p
  KeyMetaphor m                   -> "meta:" <> T.toCaseFold m
  KeyCode c                       -> "code:" <> T.toCaseFold c
  KeyParticipant PartFirstPerson  -> "part:author"
  KeyParticipant PartSecondPerson -> "part:caller"
  KeyParticipant (PartOther p)    -> "part:" <> T.toCaseFold p
  KeyBareDem d                    -> "dem:" <> T.toCaseFold d
  KeyPersonalAnaphor a            -> "ana:" <> T.toCaseFold a
  KeyTerm t                       -> "term:" <> T.toCaseFold t

-- | Normalized discourse key used by Centering Theory and Entity Grid matrices.
entityCanonicalKey :: EntityRef -> Text
entityCanonicalKey = renderEntityKey . entityKey

-- | Pragmatic / Stalnakerian informativeness classification of a clause.
data InfoClass
  = InfoAssertion !Text
    -- ^ Standard synthetic predication over domain entities.
  | InfoPrecondViolation !Text
    -- ^ Antecedent expressing violated input precondition ("nonexistent name",
    -- "invalid key", "empty buffer", "malformed payload").
  | InfoGenericFault !Text
    -- ^ Unrefined fault top-type \mathsf{Fault}_\top ("there will be an error",
    -- "fails", "throws an exception", "is rejected") carrying 0 specificity bits.
  | InfoSpecificFault !Text
    -- ^ Strictly refined fault state ("returns HTTP 404", "raises `ErrNotFound`",
    -- "falls back to `DefaultConfig`").
  | InfoExistentialIntro !Text
    -- ^ Expletive "there is / there will be" existential clause.
  | InfoAliasDefinition !Text !SymbolId
    -- ^ Explicit terminological binding ("`HttpRouter`, hereafter the gateway").
  deriving stock (Eq, Ord, Show)

-- | Attachment target category distinguishing PP/Adv/compound attachment height.
data AttachTargetCat
  = AttachN
  | AttachNComp
  | AttachNAppos
  | AttachVP
  | AttachS
  deriving stock (Eq, Ord, Show)

-- | Render an 'AttachTargetCat' for diagnostic reading summaries.
renderAttachTargetCat :: AttachTargetCat -> Text
renderAttachTargetCat = \case
  AttachN      -> "N"
  AttachNComp  -> "N-comp"
  AttachNAppos -> "N-appos"
  AttachVP     -> "VP"
  AttachS      -> "S"

-- | Explicit modifier-to-head attachment edge for semantic quotienting.
data ModAttachment = ModAttachment
  { maModLemma  :: !Text
  , maTargetKey :: !Text
  , maTargetCat :: !AttachTargetCat -- ^ Distinguishes N / N-comp / N-appos / VP / S attachment height
  }
  deriving stock (Eq, Ord, Show)

-- | Neo-Davidsonian clause representation:
--   \exists e. Pred(e) \wedge Agent(e, x) \wedge Theme(e, y) \wedge \bigwedge_i Obl_i(e, z_i)
data ClauseLF = ClauseLF
  { clfPredLemma   :: !Text
  , clfPredSurface :: !Text
  , clfAgent       :: !(Maybe EntityRef)
  , clfTheme       :: !(Maybe EntityRef)
  , clfObliques    :: ![(Text, EntityRef)]
  , clfAttachments :: ![ModAttachment]
  , clfPolarity    :: !Polarity
  , clfRhetorical  :: !RhetoricalRel
  , clfInfo        :: !InfoClass
  , clfQudDomains  :: !(Set Text)
  , clfEffects     :: !CoeffectBag
  , clfRawText     :: !Text
  , clfSpan        :: !Span
  }
  deriving stock (Eq, Show)

-- | Extract all discourse entities from a clause ordered by the Centering
-- obliqueness hierarchy (Subj < Obj < Oblique).
clauseEntities :: ClauseLF -> [EntityRef]
clauseEntities ClauseLF { clfAgent, clfTheme, clfObliques } =
  maybe [] pure clfAgent
  <> maybe [] pure clfTheme
  <> map snd clfObliques

-- | DRS duplex conditional K_1 \Rightarrow K_2.
data DuplexCond = DuplexCond
  { dcPremise    :: !ClauseLF
  , dcConsequent :: !ClauseLF
  , dcSpan       :: !Span
  }
  deriving stock (Eq, Show)

-- | Coordinated or subordinated rhetorical complex between two sentences.
data CoordSentence = CoordSentence
  { csRel   :: !RhetoricalRel
  , csLeft  :: !SentenceLF
  , csRight :: !SentenceLF
  , csSpan  :: !Span
  }
  deriving stock (Eq, Show)

-- | Top-level sentence logical form (simplex eventuality, DRS duplex conditional
-- K_1 \Rightarrow K_2, or coordinated rhetorical complex).
data SentenceLF
  = SentSimplex !ClauseLF
  | SentDuplexCond !DuplexCond
  | SentCoord !CoordSentence
  deriving stock (Eq, Show)

-- | Extract all clauses from a 'SentenceLF' in left-to-right order.
sentenceClauses :: SentenceLF -> NonEmpty ClauseLF
sentenceClauses = \case
  SentSimplex c ->
    c :| []
  SentDuplexCond DuplexCond { dcPremise, dcConsequent } ->
    dcPremise :| [dcConsequent]
  SentCoord CoordSentence { csLeft, csRight } ->
    sentenceClauses csLeft <> sentenceClauses csRight

-- | Discharge coeffect obligations across all clauses of a 'SentenceLF',
-- pooling 'WPrivativeFoil' contrast witnesses across sister clauses while
-- keeping quantitative and mechanistic witnesses strictly clause-local.
dischargeSentenceEffects :: SentenceLF -> [Diagnostic]
dischargeSentenceEffects = dischargeSentenceEffectsWithFoils []

-- | Variant of 'dischargeSentenceEffects' accepting additional sentence-level
-- privative foil witnesses (used during fragment chunk recovery).
dischargeSentenceEffectsWithFoils :: [Witness] -> SentenceLF -> [Diagnostic]
dischargeSentenceEffectsWithFoils extraFoils sLF =
  let clauses      = NE.toList (sentenceClauses sLF)
      pooledFoils  = extraFoils <> concatMap (extractPrivativeFoils . clfEffects) clauses
  in concatMap (dischargeClauseEffectsWithFoils pooledFoils . clfEffects) clauses

-- | Alpha-normalized denotational signature of a sentence derivation.
-- Used by the normal-form chart parser to quotient out spurious categorial
-- equivalences while preserving genuine attachment / scope distinctions.
data SemSig
  = SigClause
      !Text                      -- Predicate lemma
      !Polarity                  -- Polarity
      !(Maybe Text)              -- Agent canonical key
      !(Maybe Text)              -- Theme canonical key
      ![(Text, Text)]            -- (Preposition, Oblique canonical key)
      !(Set ModAttachment)       -- Attachment height & target set
  | SigCond !SemSig !SemSig
  | SigCoord !RhetoricalRel !SemSig !SemSig
  deriving stock (Eq, Ord, Show)

clauseSemSig :: ClauseLF -> SemSig
clauseSemSig ClauseLF
  { clfPredLemma
  , clfPolarity
  , clfAgent
  , clfTheme
  , clfObliques
  , clfAttachments
  } =
  SigClause
    (T.toCaseFold clfPredLemma)
    clfPolarity
    (entityCanonicalKey <$> clfAgent)
    (entityCanonicalKey <$> clfTheme)
    [(T.toCaseFold p, entityCanonicalKey e) | (p, e) <- clfObliques]
    (Set.fromList clfAttachments)

sentenceSemSig :: SentenceLF -> SemSig
sentenceSemSig = \case
  SentSimplex c ->
    clauseSemSig c
  SentDuplexCond DuplexCond { dcPremise, dcConsequent } ->
    SigCond (clauseSemSig dcPremise) (clauseSemSig dcConsequent)
  SentCoord CoordSentence { csRel, csLeft, csRight } ->
    SigCoord csRel (sentenceSemSig csLeft) (sentenceSemSig csRight)
