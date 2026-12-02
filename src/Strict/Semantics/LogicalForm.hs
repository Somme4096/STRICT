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
  , EntityRef (..)
  , entityCanonicalKey
  , InfoClass (..)
  , ModAttachment (..)
  , ClauseLF (..)
  , clauseEntities
  , SentenceLF (..)
  , sentenceClauses
  , SemSig (..)
  , sentenceSemSig
  ) where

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
  RContrast   -> True
  RConcession -> True
  RException  -> True
  _           -> False

isExplicitTransition :: RhetoricalRel -> Bool
isExplicitTransition = \case
  RNullParataxis -> False
  _              -> True

-- | Grammatical obliqueness hierarchy (Grosz, Joshi & Weinstein 1995;
-- Barzilay & Lapata 2008): RoleSubj < RoleObj < RoleOblique.
-- Derived Ord orders RoleSubj first so sorting yields ranked Forward-Looking Centers C_f.
data GramRole
  = RoleSubj
  | RoleObj
  | RoleOblique
  deriving stock (Eq, Ord, Show)

-- | Discourse referent realization within a clause.
data EntityRef = EntityRef
  { entHeadLemma :: !Text
  , entSurface   :: !Text
  , entStatus    :: !RefStatus
  , entSort      :: !OntoSort
  , entRole      :: !GramRole
  , entMods      :: ![Text]
  , entSpan      :: !Span
  }
  deriving stock (Eq, Ord, Show)

-- | Normalized discourse key used by Centering Theory and Entity Grid matrices.
entityCanonicalKey :: EntityRef -> Text
entityCanonicalKey EntityRef {..} = case entStatus of
  Grounded (SymbolId s)     -> "sym:" <> T.toCaseFold s
  BoundAlias _ (SymbolId s) -> "sym:" <> T.toCaseFold s
  StdPrimitive p            -> "prim:" <> T.toCaseFold p
  UnboundMetaphor m         -> "meta:" <> T.toCaseFold m
  AutonymousCode c          -> "code:" <> T.toCaseFold c
  Deictic (DiscourseParticipant p) -> "part:" <> normPart p
  Deictic (BareDemonstrative d)    -> "dem:" <> T.toCaseFold d
  Deictic (DetDemonstrative _)     -> "term:" <> T.toCaseFold entHeadLemma
  Deictic (PersonalAnaphor a)      -> "ana:" <> T.toCaseFold a
  OpenTerm t                -> "term:" <> T.toCaseFold t
  where
    normPart w =
      let lw = T.toCaseFold w
      in if lw `elem` ["i", "we", "me", "us", "our"]
           then "author"
           else if lw `elem` ["you", "your", "caller", "client", "user"]
             then "caller"
             else lw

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

-- | Explicit modifier-to-head attachment edge for semantic quotienting.
data ModAttachment = ModAttachment
  { maModLemma  :: !Text
  , maTargetKey :: !Text
  , maTargetCat :: !Text  -- ^ "N" vs "VP" vs "S" (distinguishes PP/Adv attachment height!)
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
clauseEntities ClauseLF {..} =
  maybe [] pure clfAgent
  <> maybe [] pure clfTheme
  <> map snd clfObliques

-- | Top-level sentence logical form (simplex eventuality, DRS duplex conditional
-- K_1 \Rightarrow K_2, or coordinated rhetorical complex).
data SentenceLF
  = SentSimplex !ClauseLF
  | SentDuplexCond
      { sdcPremise    :: !ClauseLF
      , sdcConsequent :: !ClauseLF
      , sdcSpan       :: !Span
      }
  | SentCoord
      { scRel   :: !RhetoricalRel
      , scLeft  :: !SentenceLF
      , scRight :: !SentenceLF
      , scSpan  :: !Span
      }
  deriving stock (Eq, Show)

sentenceClauses :: SentenceLF -> [ClauseLF]
sentenceClauses = \case
  SentSimplex c        -> [c]
  SentDuplexCond p q _ -> [p, q]
  SentCoord _ l r _    -> sentenceClauses l <> sentenceClauses r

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
clauseSemSig ClauseLF {..} =
  SigClause
    (T.toCaseFold clfPredLemma)
    clfPolarity
    (entityCanonicalKey <$> clfAgent)
    (entityCanonicalKey <$> clfTheme)
    [(T.toCaseFold p, entityCanonicalKey e) | (p, e) <- clfObliques]
    (Set.fromList clfAttachments)

sentenceSemSig :: SentenceLF -> SemSig
sentenceSemSig = \case
  SentSimplex c        -> clauseSemSig c
  SentDuplexCond p q _ -> SigCond (clauseSemSig p) (clauseSemSig q)
  SentCoord r a b _    -> SigCoord r (sentenceSemSig a) (sentenceSemSig b)
