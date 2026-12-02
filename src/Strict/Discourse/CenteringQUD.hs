-- | Dynamic Discourse Representation Theory (DRT) state threading equipped with
-- Grosz, Joshi & Weinstein (1995) Centering Theory transitions, Roberts (1996/2012)
-- Question Under Discussion (QUD) negation licensing, and closed-world
-- terminological & anaphoric resolution.
module Strict.Discourse.CenteringQUD
  ( CenterTransition (..)
  , SentenceTrace (..)
  , DiscourseResult (..)
  , analyzeSectionDiscourse
  , analyzeSectionDiscourseWith
  ) where

import Data.Char (toLower, toUpper)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (SectionPolicy (..), emptySectionPolicy)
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
  , dsPrevCf         :: ![EntityRef]
    -- ^ Ranked Forward-Looking Centers C_f(U_{i-1})
  , dsPrevCb         :: !(Maybe Text)
    -- ^ Previous Backward-Looking Center C_b(U_{i-1})
  , dsPrevClause     :: !(Maybe ClauseLF)
    -- ^ Immediately preceding matrix clause for paratactic antithesis detection
  , dsQUD            :: !(Set Text)
    -- ^ Active Questions Under Discussion (\Delta_{qud})
  , dsHeadingNegLic  :: !Bool
    -- ^ True when section heading licenses negative specifications ("Non-Goals", "Limitations")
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
headingLicensesNegationWith :: SectionPolicy -> Text -> Bool
headingLicensesNegationWith SectionPolicy {..} heading =
  let low = T.toCaseFold heading
      baseStems =
        [ "limitation", "non-goal", "nongoal", "constraint", "caveat"
        , "invariant", "unsupported", "exclusion", "out of scope", "anti-goal"
        , "restriction", "prohibition"
        ]
  in any (`T.isInfixOf` low) (baseStems <> Set.toList spNegativeQudHeadings)

-- | Seed initial QUD domains from lexical content of the section heading.
seedQUDFromHeading :: Text -> Set Text
seedQUDFromHeading heading =
  Set.fromList
    [ T.toCaseFold w
    | w <- T.words (T.map (\c -> if c `elem` ("-_/:()`#" :: String) then ' ' else c) heading)
    , T.length w >= 3
    ]

-- | Thread Dynamic DRT + Centering + QUD state across the parsed sentences of
-- a document section.
analyzeSectionDiscourse
  :: SymbolTable
  -> Text          -- ^ Section heading title
  -> [(Bool, SentenceLF)] -- ^ (StartsNewDiscourseSegment?, SentenceLF) per Grosz & Sidner (1986)
  -> DiscourseResult
analyzeSectionDiscourse = analyzeSectionDiscourseWith emptySectionPolicy

analyzeSectionDiscourseWith
  :: SectionPolicy
  -> SymbolTable
  -> Text
  -> [(Bool, SentenceLF)]
  -> DiscourseResult
analyzeSectionDiscourseWith secPol symTbl heading segSentences =
  let initState = DiscourseState
        { dsBoundMetaphors = Map.empty
        , dsLexicalization = Map.empty
        , dsPrevCf         = []
        , dsPrevCb         = Nothing
        , dsPrevClause     = Nothing
        , dsQUD            = seedQUDFromHeading heading
        , dsHeadingNegLic  = headingLicensesNegationWith secPol heading
        }
      (finalSt, diagsRev, tracesRev) =
        foldl stepSentence (initState, [], []) (zip [1 ..] segSentences)
      traces = reverse tracesRev
      roughCount = length [() | t <- traces, stTransition t == TransRoughShift]
      nullCount  = length [() | t <- traces, stTransition t == TransNullCb]
  in DiscourseResult
       { drDiagnostics    = reverse diagsRev
       , drTraces         = traces
       , drRoughShifts    = roughCount
       , drNullCbs        = nullCount
       , drBoundMetaphors = dsBoundMetaphors finalSt
       }
  where
    stepSentence
      :: (DiscourseState, [Diagnostic], [SentenceTrace])
      -> (Int, (Bool, SentenceLF))
      -> (DiscourseState, [Diagnostic], [SentenceTrace])
    stepSentence (stRaw, accDiags, accTraces) (idx, (isNewSeg, sentLF)) =
      -- Grosz & Sidner (1986): paragraph / list-item boundaries open a fresh
      -- local attentional segment (resetting C_f, C_b) while preserving
      -- intentional/definitional state (\Delta_def, \Delta_qud).
      let st0 = if isNewSeg
                  then stRaw { dsPrevCf = [], dsPrevCb = Nothing, dsPrevClause = Nothing }
                  else stRaw
          clauses = sentenceClauses sentLF
          -- 1. Collect any explicit appositive alias bindings introduced in this sentence
          stWithDefs = foldl registerExplicitAliases st0 clauses
          defsMap    = dsBoundMetaphors stWithDefs
          -- 2. Check terminological grounding, alias collisions, and anaphoric accessibility
          (stAfterTerms, termDiags) =
            foldl checkClauseEntities (stWithDefs, []) clauses
          -- 3. Compute Centering transition on primary/consequent clause
          mainClause   = primaryMatrixClause sentLF
          allEntsRaw   = concatMap clauseEntities clauses
          resolvedKeys = nub $ map (resolveEntityKey defsMap (dsPrevCf st0)) allEntsRaw
          prevCfKeys   = nub $ map (resolveEntityKey defsMap []) (dsPrevCf st0)
          mCp          = listToMaybe resolvedKeys
          mCb          = listToMaybe [k | k <- prevCfKeys, k `elem` resolvedKeys]
          trans
            | idx == 1 || isNewSeg = TransInitial
            | Nothing <- mCb       = TransNullCb
            | dsPrevCb st0 == mCb && mCb == mCp = TransContinue
            | dsPrevCb st0 == mCb               = TransRetain
            | mCb == mCp                        = TransSmoothShift
            | otherwise                         = TransRoughShift

          -- 4. QUD Negation Licensing & Paratactic Antithesis checks
          relDiags = checkRelationalCoherence stAfterTerms sentLF mainClause trans idx isNewSeg

          -- 5. Advance dynamic DiscourseState \Delta -> \Delta'
          newQUD =
            foldl (\q c -> q `Set.union` extractQudTopics c) (dsQUD stAfterTerms) clauses
          stNext = stAfterTerms
            { dsPrevCf     = allEntsRaw
            , dsPrevCb     = if idx == 1 || isNewSeg then mCp else mCb
            , dsPrevClause = Just mainClause
            , dsQUD        = newQUD
            }
          trace = SentenceTrace
            { stIndex      = idx
            , stForwardCf  = resolvedKeys
            , stPrefCp     = mCp
            , stBackwardCb = mCb
            , stTransition = trans
            , stActiveQUD  = newQUD
            }
      in (stNext, reverse (termDiags <> relDiags) <> accDiags, trace : accTraces)

    primaryMatrixClause :: SentenceLF -> ClauseLF
    primaryMatrixClause = \case
      SentSimplex c        -> c
      SentDuplexCond _ q _ -> q
      SentCoord _ _ r _    -> primaryMatrixClause r

    registerExplicitAliases :: DiscourseState -> ClauseLF -> DiscourseState
    registerExplicitAliases st c =
      let ents = clauseEntities c
          newBinds =
            [ (T.toCaseFold aliasName, sid)
            | EntityRef { entStatus = BoundAlias aliasName sid } <- ents
            ]
            <> case clfInfo c of
                 InfoAliasDefinition aliasName sid -> [(T.toCaseFold aliasName, sid)]
                 _                                 -> []
      in st { dsBoundMetaphors = foldr (uncurry Map.insert) (dsBoundMetaphors st) newBinds }

    checkClauseEntities
      :: (DiscourseState, [Diagnostic])
      -> ClauseLF
      -> (DiscourseState, [Diagnostic])
    checkClauseEntities (st, dAcc) c =
      foldl (checkOneEntity c) (st, dAcc) (clauseEntities c)

    checkOneEntity
      :: ClauseLF
      -> (DiscourseState, [Diagnostic])
      -> EntityRef
      -> (DiscourseState, [Diagnostic])
    checkOneEntity clause (st, dAcc) EntityRef {..} =
      case entStatus of
        -- (A) Unbound Architectural Metaphor in running prose ("gateway", "boundary", ...)
        --     Dual-register repair:
        --       1. Primary: plain-English StdPrimitive hypernym preserving natural prose register!
        --       2. Secondary: nominal \Gamma_{ext} symbol ONLY when verified morphemic affinity >= 1!
        UnboundMetaphor metaName
          | Map.member (T.toCaseFold metaName) (dsBoundMetaphors st) ->
              (st, dAcc)
          | otherwise ->
              let engHypernyms = suggestEnglishHypernyms metaName (clfPredLemma clause) entSort
                  detPrefix = case entMods of
                    (d : _) | d `elem` ["the", "a", "an", "this", "that", "each", "every"] ->
                      preserveCase (T.takeWhile (/= ' ') entSurface) d <> " "
                    _ -> ""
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
                        , patchReplacement = "`" <> unSymbolId (symId e) <> "`"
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
              in (st, dAcc <> [diag])

        -- (A2) Opaque Quinean Autonymous Code Mention (\ulcorner s \urcorner):
        --      Syntactic quotation abuse (mixed-quotation functors, vacuous common-noun
        --      backticking, Poplack free-morpheme cliticization, Myers-Scotton MLF
        --      saturation) is checked compositionally in `Strict.Syntax.Quotation` (E101/E103).
        --      Well-formed object-language mentions enter DRS/Centering as rigid designators.
        AutonymousCode _ ->
          (st, dAcc)

        -- (B) Bijective Lexicalization / Silent Synonym Aliasing Check (T-UniqueLexicalization)
        Grounded sid
          | not ("`" `T.isInfixOf` entSurface)
          , not (isExactIdentifierMatch entHeadLemma sid) ->
              case Map.lookup sid (dsLexicalization st) of
                Nothing ->
                  let st' = st { dsLexicalization = Map.insert sid (T.toCaseFold entHeadLemma, entSpan) (dsLexicalization st) }
                  in (st', dAcc)
                Just (prevNoun, _prevSpan)
                  | prevNoun == T.toCaseFold entHeadLemma -> (st, dAcc)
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
                                    , patchReplacement = "`" <> unSymbolId sid <> "`"
                                    , patchApplicability = PatchSafe
                                    }
                                ]
                            }
                      in (st, dAcc <> [diag])

        -- (C) Bare Discourse-Deictic Demonstrative ("This ensures...", "I do this.")
        Deictic (BareDemonstrative dem) ->
          let nonPartAntecedents =
                [ e
                | e@EntityRef { entStatus = eStat } <- dsPrevCf st
                , case eStat of
                    Deictic (DiscourseParticipant _) -> False
                    _                                -> True
                ]
              _ = clause
          in case dsPrevCf st of
               [] ->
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
                 in (st, dAcc <> [diag])
               _ | length nonPartAntecedents >= 2 ->
                 let antList = T.intercalate ", " ["\"" <> aSurf <> "\"" | EntityRef { entSurface = aSurf } <- nonPartAntecedents]
                     diag = Diagnostic
                       { diagCode = E204_BroadDemonstrative
                       , diagSeverity = SevError
                       , diagSpan = entSpan
                       , diagHeadline =
                           "Ambiguous bare demonstrative \"" <> entSurface
                           <> "\" over multi-entity frontier (" <> T.pack (show (length nonPartAntecedents))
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
                                   <> aLemma <> "\""
                               , patchTargetSpan = entSpan
                               , patchReplacement = "this " <> aLemma
                               , patchApplicability = PatchSafe
                               }
                           | EntityRef { entHeadLemma = aLemma } <- take 2 nonPartAntecedents
                           ]
                       }
                 in (st, dAcc <> [diag])
               _ -> (st, dAcc)

        -- (D) Personal Anaphor ("it", "they") with empty prior frontier (unless cataphoric inside DuplexCond!)
        Deictic (PersonalAnaphor ana)
          | null (dsPrevCf st)
          , clfRhetorical clause == RNullParataxis ->
              let diag = Diagnostic
                    { diagCode = E203_DanglingAnaphor
                    , diagSeverity = SevWarning
                    , diagSpan = entSpan
                    , diagHeadline =
                        "Unresolved pronoun \"" <> ana <> "\" at section start (C_f = \\emptyset)"
                    , diagExplanation =
                        "Anaphoric pronoun \"" <> ana <> "\" has no accessible nominal antecedent in "
                        <> "the current section's Discourse Representation Structure."
                    , diagAlgorithm = "DRT Accessibility (T-AnaphBound)"
                    , diagPatches = []
                    }
              in (st, dAcc <> [diag])

        _ -> (st, dAcc)

    isExactIdentifierMatch :: Text -> SymbolId -> Bool
    isExactIdentifierMatch lemma (SymbolId s) =
      T.toCaseFold lemma == T.toCaseFold s

    resolveEntityKey :: Map Text SymbolId -> [EntityRef] -> EntityRef -> Text
    resolveEntityKey defs prevCf ent = case entStatus ent of
      UnboundMetaphor m
        | Just (SymbolId sid) <- Map.lookup (T.toCaseFold m) defs ->
            "sym:" <> T.toCaseFold sid
      Deictic (DetDemonstrative _) ->
        let hLow = T.toCaseFold (entHeadLemma ent)
            matching =
              [ e
              | e <- prevCf
              , not (isParticipant e)
              , hLow `T.isSuffixOf` T.toCaseFold (entHeadLemma e)
                || checkSelection (entSort e) (entSort ent) /= SortClash (entSort e) (entSort ent)
              ]
        in case matching of
             (ant : _) -> resolveEntityKey defs [] ant
             []        ->
               case lookupByHeadNoun hLow symTbl of
                 (se : _) -> "sym:" <> T.toCaseFold (unSymbolId (symId se))
                 []       -> entityCanonicalKey ent
      Deictic (PersonalAnaphor _) ->
        case [e | e <- prevCf, not (isParticipant e)] of
          (ant : _) -> resolveEntityKey defs [] ant
          []        -> entityCanonicalKey ent
      Deictic (BareDemonstrative _) ->
        case [e | e <- prevCf, not (isParticipant e)] of
          [singleAnt] -> resolveEntityKey defs [] singleAnt
          _           -> entityCanonicalKey ent
      _ -> entityCanonicalKey ent

    isParticipant EntityRef { entStatus = Deictic (DiscourseParticipant _) } = True
    isParticipant _ = False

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
      :: DiscourseState
      -> SentenceLF
      -> ClauseLF
      -> CenterTransition
      -> Int
      -> Bool
      -> [Diagnostic]
    checkRelationalCoherence st sentLF mainC trans idx isNewSeg =
      let paratacticDiags = checkParatacticAntithesis st sentLF mainC
          negDiags        = if null paratacticDiags
                              then checkQudNegation st sentLF mainC
                              else []
          shiftDiags      = if isNewSeg
                              then []
                              else checkCenteringShift st sentLF mainC trans idx
      in paratacticDiags <> negDiags <> shiftDiags

    -- Rule T-ContrastConn:
    -- Adjacent independent sentences S_{i-1}; S_i with shared Subject/Center,
    -- opposite polarity (pol(S_{i-1}) /= pol(S_i)), and covert RNullParataxis!
    checkParatacticAntithesis :: DiscourseState -> SentenceLF -> ClauseLF -> [Diagnostic]
    checkParatacticAntithesis st (SentSimplex curC) _ =
      case dsPrevClause st of
        Just prevC
          | clfPolarity prevC /= clfPolarity curC
          , clfRhetorical curC == RNullParataxis
          , sharesTopicSubject (dsBoundMetaphors st) (dsPrevCf st) prevC curC ->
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
        _ -> []
    checkParatacticAntithesis _ _ _ = []

    sharesTopicSubject :: Map Text SymbolId -> [EntityRef] -> ClauseLF -> ClauseLF -> Bool
    sharesTopicSubject defs prevCf c1 c2 =
      case (clfAgent c1, clfAgent c2) of
        (Just a1, Just a2) ->
          resolveEntityKey defs [] a1 == resolveEntityKey defs prevCf a2
        _ -> False

    -- Rule T-NegQUD (Roberts 1996; Horn 1989 asymmetricalist negation):
    -- Asserting \neg P(x) requires ?P(x) or alt(P) \in \Delta_{qud}, unless licensed
    -- by a contrastive/exceptive connective or a negative-specification section heading.
    checkQudNegation :: DiscourseState -> SentenceLF -> ClauseLF -> [Diagnostic]
    checkQudNegation st sentLF curC =
      case sentLF of
        SentDuplexCond _ _ _ -> [] -- Conditionals ("if not X, Y" / "unless X") carry internal licensing
        SentCoord rel _ _ _ | isContrastiveOrExceptive rel -> []
        _ | clfPolarity curC == PolNeg
          , not (dsHeadingNegLic st)
          , not (isContrastiveOrExceptive (clfRhetorical curC)) ->
              let predDom = T.toCaseFold (clfPredLemma curC)
                  themeDom = maybe "" (T.toCaseFold . entHeadLemma) (clfTheme curC)
                  -- Rooth (1992) Alternative Semantics: focus F-marking (*XML* / **XML**)
                  -- on the negated theme licenses contrastive negation when an alternative
                  -- entity of the same ontological sort is active in C_f(U_{i-1})!
                  roothFocusLicensed = case clfTheme curC of
                    Just EntityRef { entMods = thMods, entSort = thSort }
                      | "[F]" `elem` thMods ->
                          any (\EntityRef { entSort = prevSort } -> prevSort == thSort && thSort /= TopSort)
                              (dsPrevCf st)
                    _ -> False
                  isLicensed =
                    Set.member predDom (dsQUD st)
                    || (not (T.null themeDom) && Set.member themeDom (dsQUD st))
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
                             <> "issue ?" <> predDom <> " (or theme \"" <> themeDom <> "\") is active "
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
        _ -> []

    -- Rule T-Centering: consecutive non-initial sentences with zero shared entities
    -- (TransNullCb) and zero overt discourse transition marker!
    checkCenteringShift
      :: DiscourseState
      -> SentenceLF
      -> ClauseLF
      -> CenterTransition
      -> Int
      -> [Diagnostic]
    checkCenteringShift st sentLF curC trans idx
      | idx >= 2
      , trans == TransNullCb
      , not (null (dsPrevCf st))
      , not (null (clauseEntities curC))
      , not (hasExplicitMarker sentLF curC) =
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
      | otherwise = []

    hasExplicitMarker :: SentenceLF -> ClauseLF -> Bool
    hasExplicitMarker sLF c =
      isExplicitTransition (clfRhetorical c)
      || case sLF of
           SentDuplexCond _ _ _ -> True
           SentCoord rel _ _ _  -> isExplicitTransition rel
           _                    -> False

    lowercaseFirst :: Text -> Text
    lowercaseFirst t = case T.uncons t of
      Just (c, rest) | T.take 2 t /= "I " -> T.cons (toLower c) rest
      _ -> t

    preserveCase :: Text -> Text -> Text
    preserveCase surfTok baseLow =
      case (T.uncons surfTok, T.uncons baseLow) of
        (Just (s, _), Just (b, bRest))
          | s /= toLower s -> T.cons (toUpper b) bRest
        _ -> baseLow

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
      Just (c, _) -> c `elem` ("aeiou" :: String)
      Nothing     -> False
