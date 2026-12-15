{-# LANGUAGE NamedFieldPuns #-}

-- | Compositional Type-Checking of Inline `code` Quotation & Code-Switching:
--
--   1. Poplack (1980) Free-Morpheme Constraint (`T-Quote-FreeMorpheme`):
--      Forbids cliticizing or suffixing bound Matrix-Language (English)
--      inflectional morphemes directly onto an Embedded-Language `code` span
--      (e.g., `` `HttpRouter`s ``, `` `PayloadCodec`'s ``).
--   2. Quine (1940) Nominal Opacity & Potts (2007) Two-Dimensional Mixed
--      Quotation (`T-Quote-Functor`):
--      Quotation \ulcorner \alpha \urcorner projects a rigid nominal constant
--      (NP / N), never an active Matrix-Language finite verb, modal/adposition,
--      speaker-oriented `-ly` adverb, or evaluative/gradable prose adjective
--      (e.g., `` `HttpRouter` `validates` payloads `seamlessly` ``). Unwraps
--      the use-dimension \llbracket \alpha \rrbracket^u into CCG so backticks
--      cannot launder selectional, evaluative, or TCL animacy violations!
--   3. Longobardi (1994) D^0-Selection & Intra-Quotational Inflection
--      (`T-Quote-Nominal`):
--      Rejects vacuous monospace quotation of plain lowercase English common
--      nouns and unbound architectural metaphors lacking object-language
--      orthography \mathcal{O}_{code} and \Gamma_{ext} grounding when governed
--      by an English determiner D^0 (`the \`server\``, `a \`response\``) or
--      inflected for English plural Num[+pl] (`rejects \`requests\``), while
--      permitting bare autonymous value atoms (`on \`web\``) and prenominal
--      metalinguistic specifiers (`the \`async\` keyword`, `the \`dsh\` runtime`).
--   4. Myers-Scotton (1993) Matrix-Language Frame (MLF) Saturation (`T-Quote-MLF`):
--      Flags conceptual prose clauses whose Matrix-Language syntactic frame
--      collapses under >= 5 disjoint (uncoordinated) Embedded-Language islands.
module Strict.Syntax.Quotation
  ( BoundMorpheme (..)
  , RightNeighbor (..)
  , QuotedFunctorKind (..)
  , renderQuotedFunctorKind
  , DetPhraseState (..)
  , QuoteWalkState (..)
  , IslandScanState (..)
  , CodeTokenVerdict (..)
  , codeTokenVerdictResult
  , MLFCheckResult (..)
  , checkMLFStatus
  , checkMLFSaturation
  , inspectCodeToken
  , inspectCodeTokenFor
  , analyzeAndUnwrapSentenceQuotes
  , analyzeAndUnwrapSentenceQuotesWith
  , analyzeAndUnwrapSentenceQuotesFor
  , hasObjectLanguageOrthography
  , hasObjectLanguageOrthographyWith
  ) where

import Data.Char (isLower)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config
  ( LexiconPolicy (..)
  , ThresholdConfig (..)
  , defaultThresholdConfig
  , emptyLexiconPolicy
  )
import Strict.Document.Types (DocumentFormat (..), formatInlineCode)
import Strict.Env.SymbolTable
  ( SymbolEntry (..)
  , SymbolTable
  , lookupCaseExactSymbol
  , lookupExactSymbol
  )
import Strict.Lexicon.Supertagger
  ( AdjEntry (..)
  , AdvEntry (..)
  , Token (..)
  , TokenKind (..)
  , VerbEntry (..)
  , architecturalMetaphors
  , lemmatizeVerb
  , lookupAdjectiveWith
  , lookupAdverbWith
  , lookupStdPrimitive
  , lookupVerbEntryWith
  , singularizeNoun
  , tokIsCode
  )
import Strict.Semantics.Sort (unSymbolId)
import Strict.Structure.SectionTree (SectionRole (..))
import Strict.Types.Span

-- | Closed vocabulary of bound English inflectional and genitive morphemes
-- governed by Poplack's (1980) Free-Morpheme Constraint.
data BoundMorpheme
  = MorphPlural     -- ^ English plural suffix (`-s`, `-es`)
  | MorphPossessive -- ^ English Saxon genitive clitic (`'s`, `\x2019s`)
  | MorphPastPart   -- ^ Past / participial suffix (`-ed`, `-d`)
  | MorphProg       -- ^ Progressive / gerund suffix (`-ing`)
  | MorphAgentComp  -- ^ Agentive / comparative suffix (`-er`)
  | MorphAdverbial  -- ^ Manner / speaker-oriented adverbial suffix (`-ly`)
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Explicit immediate right-context classification after an inline `code` token.
data RightNeighbor
  = EndOfSentence
  | PunctBoundary !Token
  | NextWord !Token
  deriving stock (Eq, Show)

-- | Matrix-language lexical functor category of an improperly quoted prose token.
data QuotedFunctorKind
  = QFKGrammaticalFunctor
  | QFKAdverb
  | QFKAdjective
  | QFKVerb
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Render a 'QuotedFunctorKind' into its diagnostic phrase.
renderQuotedFunctorKind :: QuotedFunctorKind -> Text
renderQuotedFunctorKind = \case
  QFKGrammaticalFunctor -> "grammatical functor"
  QFKAdverb             -> "adverb"
  QFKAdjective          -> "adjective"
  QFKVerb               -> "verb"

-- | Whether the left-to-right walk is inside an English DP `[Det (Adj)* _]`
-- awaiting its N^0 head.
data DetPhraseState
  = NotInDetPhrase
  | InDetPhrase
  deriving stock (Eq, Show)

-- | Explicit finite-state cursor for left-to-right Quine-Potts & Longobardi
-- quotation inspection, eliminating illegal ungrounded DP states.
data QuoteWalkState
  = WalkStart
  | WalkAfterProse !Token !DetPhraseState
  | WalkAfterCode !Token
  deriving stock (Eq, Show)

-- | Finite-state scanner collapsing coordinated inline-code sequences into a
-- single Embedded-Language island during MLF saturation analysis.
data IslandScanState
  = InMatrixProse
  | InCodeIsland
  deriving stock (Eq, Show)

-- | Explicit outcome of inspecting a single inline `code` token.
data CodeTokenVerdict
  = CodeAccepted
  | CodeRejected !Token !Diagnostic
  deriving stock (Eq, Show)

-- | Extract the output 'Token' and diagnostic list from a 'CodeTokenVerdict'.
codeTokenVerdictResult :: Token -> CodeTokenVerdict -> (Token, [Diagnostic])
codeTokenVerdictResult origTok = \case
  CodeAccepted             -> (origTok, [])
  CodeRejected unwrapped d -> (unwrapped, [d])

-- | Explicit algebraic result of the Myers-Scotton (1993) MLF saturation check.
data MLFCheckResult
  = MLFExemptRole !SectionRole
  | MLFTooShort !Int
  | MLFWithinBudget !Int !Int
  | MLFSaturated !Diagnostic
  deriving stock (Eq, Show)

-- | Validate inline `code` quotation syntax across a single sentence's token
-- stream under default thresholds and lexicon policy.
analyzeAndUnwrapSentenceQuotes
  :: SymbolTable
  -> SectionRole
  -> NonEmpty Token
  -> (NonEmpty Token, [Diagnostic])
analyzeAndUnwrapSentenceQuotes =
  analyzeAndUnwrapSentenceQuotesWith defaultThresholdConfig emptyLexiconPolicy

-- | Policy-aware compositional `code` quotation and code-switching validator.
analyzeAndUnwrapSentenceQuotesWith
  :: ThresholdConfig
  -> LexiconPolicy
  -> SymbolTable
  -> SectionRole
  -> NonEmpty Token
  -> (NonEmpty Token, [Diagnostic])
analyzeAndUnwrapSentenceQuotesWith =
  analyzeAndUnwrapSentenceQuotesFor FormatMarkdown

-- | Format- and policy-aware compositional `code` quotation validator emitting
-- Markdown backticks or LaTeX @\texttt{...}@ in synthesized 'EditPatch'es.
analyzeAndUnwrapSentenceQuotesFor
  :: DocumentFormat
  -> ThresholdConfig
  -> LexiconPolicy
  -> SymbolTable
  -> SectionRole
  -> NonEmpty Token
  -> (NonEmpty Token, [Diagnostic])
analyzeAndUnwrapSentenceQuotesFor docFmt thresh lexPol symTbl secRole toks0 =
  let (toks1, morphDiags) = checkFreeMorphemeConstraint toks0
      (toks2, quoteDiags) = walkContext WalkStart toks1
      mlfDiags            = checkMLFSaturation thresh secRole toks2
  in (toks2, morphDiags <> quoteDiags <> mlfDiags)
  where
    fmtCode :: Text -> Text
    fmtCode = formatInlineCode docFmt

    -- Step 1: Poplack (1980) Free-Morpheme Constraint on zero-gap affixation
    checkFreeMorphemeConstraint :: NonEmpty Token -> (NonEmpty Token, [Diagnostic])
    checkFreeMorphemeConstraint (t0 :| ts0) =
      let passThrough =
            let (rest', dRest) = checkFreeMorphemeRest ts0
            in (t0 :| rest', dRest)
      in case tokKind t0 of
           TokProse      -> passThrough
           TokInlineMath -> passThrough
           TokRef {}     -> passThrough
           TokInlineCode -> case ts0 of
             [] -> passThrough
             (t1 : rest1) ->
               let mAffixed = case rest1 of
                     [] -> trySuffix t0 t1 rest1
                     (t2 : rest2) -> case trySplitPossessive t0 t1 t2 rest2 of
                       Just resA -> Just resA
                       Nothing   -> trySuffix t0 t1 rest1
               in case mAffixed of
                    Nothing -> passThrough
                    Just (fusedTok, remToks, diag) ->
                      let (rest', dRest) = checkFreeMorphemeRest remToks
                      in (fusedTok :| rest', diag : dRest)

    checkFreeMorphemeRest :: [Token] -> ([Token], [Diagnostic])
    checkFreeMorphemeRest = \case
      [] -> ([], [])
      (t : ts) ->
        let (neOut, diags) = checkFreeMorphemeConstraint (t :| ts)
        in (NE.toList neOut, diags)

    -- Case A: `Code`' + s (3-token split apostrophe possessive)
    trySplitPossessive
      :: Token -> Token -> Token -> [Token] -> Maybe (Token, [Token], Diagnostic)
    trySplitPossessive tCode tApos tS rest
      | isProseTok tApos
      , isProseTok tS
      , tokSurface tApos `elem` ["'", "\x2019"]
      , tokLower tS == "s"
      , isZeroGap (tokSpan tCode) (tokSpan tApos)
      , isZeroGap (tokSpan tApos) (tokSpan tS) =
          let fullSpan = mergeSpan (tokSpan tCode) (tokSpan tS)
              diag     = mkPossessiveCliticDiag tCode "'s" fullSpan
              fusedTok = tCode { tokSpan = fullSpan }
          in Just (fusedTok, rest, diag)
      | otherwise = Nothing

    -- Case B: `Code`s / `Code`'s / `Code`ed / `Code`ing (2-token zero-gap suffix)
    trySuffix
      :: Token -> Token -> [Token] -> Maybe (Token, [Token], Diagnostic)
    trySuffix tCode tSuf rest
      | isProseTok tSuf
      , isZeroGap (tokSpan tCode) (tokSpan tSuf)
      , Just morphKind <- classifyBoundMorpheme (tokLower tSuf) =
          let fullSpan = mergeSpan (tokSpan tCode) (tokSpan tSuf)
              suf      = tokSurface tSuf
              diag     = case morphKind of
                MorphPossessive -> mkPossessiveCliticDiag tCode suf fullSpan
                MorphPlural     -> mkInflectionSuffixDiag tCode MorphPlural suf fullSpan
                MorphPastPart   -> mkInflectionSuffixDiag tCode MorphPastPart suf fullSpan
                MorphProg       -> mkInflectionSuffixDiag tCode MorphProg suf fullSpan
                MorphAgentComp  -> mkInflectionSuffixDiag tCode MorphAgentComp suf fullSpan
                MorphAdverbial  -> mkInflectionSuffixDiag tCode MorphAdverbial suf fullSpan
              fusedTok = fuseAffixedCodeToken tCode (tokLower tSuf) fullSpan
          in Just (fusedTok, rest, diag)
      | otherwise = Nothing

    isZeroGap :: Span -> Span -> Bool
    isZeroGap sp1 sp2 =
      posLine (spanEnd sp1) == posLine (spanStart sp2)
      && posCol (spanEnd sp1) == posCol (spanStart sp2)

    fuseAffixedCodeToken :: Token -> Text -> Span -> Token
    fuseAffixedCodeToken tCode lowSuf fullSpan
      -- If the stem itself was a plain lowercase English word (`route`d, `file`s),
      -- fuse into the plain unquoted English word so CCG parses its true inflection!
      | T.all isLower (tokSurface tCode) =
          let joined = tokSurface tCode <> lowSuf
          in Token
               { tokSurface = joined
               , tokLower   = T.toCaseFold joined
               , tokKind    = TokProse
               , tokFocused = tokFocused tCode
               , tokSpan    = fullSpan
               }
      | otherwise =
          tCode { tokSpan = fullSpan }

    mkInflectionSuffixDiag :: Token -> BoundMorpheme -> Text -> Span -> Diagnostic
    mkInflectionSuffixDiag tCode morphKind suf fullSpan =
      let stem = tokSurface tCode
          patches
            | T.all isLower stem =
                [ EditPatch
                    { patchSummary =
                        "Unquote hybridized word `" <> stem <> "` + \"" <> suf <> "\""
                    , patchTargetSpan = fullSpan
                    , patchReplacement = stem <> suf
                    , patchApplicability = PatchSafe
                    }
                ]
            | otherwise = case morphKind of
                MorphPlural ->
                  [ EditPatch
                      { patchSummary =
                          "Use analytic plural periphrasis for `" <> stem <> "`"
                      , patchTargetSpan = fullSpan
                      , patchReplacement = fmtCode stem <> " instances"
                      , patchApplicability = PatchSafe
                      }
                  ]
                MorphPossessive -> []
                MorphPastPart ->
                  [ EditPatch
                      { patchSummary =
                          "Rewrite past/participial code-switch `" <> stem <> "` + \"-" <> suf <> "\" into analytic prose"
                      , patchTargetSpan = fullSpan
                      , patchReplacement = "<verb> " <> fmtCode stem
                      , patchApplicability = PatchPlaceholder
                      }
                  ]
                MorphProg ->
                  [ EditPatch
                      { patchSummary =
                          "Rewrite progressive/gerund code-switch `" <> stem <> "` + \"-" <> suf <> "\" into analytic prose"
                      , patchTargetSpan = fullSpan
                      , patchReplacement = "<verb-ing> " <> fmtCode stem
                      , patchApplicability = PatchPlaceholder
                      }
                  ]
                MorphAgentComp ->
                  [ EditPatch
                      { patchSummary =
                          "Rewrite comparative/agentive code-switch `" <> stem <> "` + \"-" <> suf <> "\" into analytic prose"
                      , patchTargetSpan = fullSpan
                      , patchReplacement = fmtCode stem <> " <noun>"
                      , patchApplicability = PatchPlaceholder
                      }
                  ]
                MorphAdverbial ->
                  [ EditPatch
                      { patchSummary =
                          "Rewrite adverbial code-switch `" <> stem <> "` + \"-" <> suf <> "\" into plain prose"
                      , patchTargetSpan = fullSpan
                      , patchReplacement = "<adverb>"
                      , patchApplicability = PatchPlaceholder
                      }
                  ]
      in Diagnostic
           { diagCode = E101_QuotationalAbuse
           , diagSeverity = SevError
           , diagSpan = fullSpan
           , diagHeadline =
               "Sub-lexical code-switching: bound English suffix \"-" <> suf
               <> "\" attached directly onto `" <> stem <> "`"
           , diagExplanation =
               "Poplack's (1980) Free-Morpheme Constraint forbids switching from an "
               <> "Embedded-Language code stem (`" <> stem <> "`) to a bound Matrix-Language "
               <> "inflectional morpheme (-\"" <> suf <> "\") across a quotation boundary."
           , diagAlgorithm = "Poplack Free-Morpheme Constraint (T-Quote-FreeMorpheme)"
           , diagPatches = patches
           }

    mkPossessiveCliticDiag :: Token -> Text -> Span -> Diagnostic
    mkPossessiveCliticDiag tCode clitic fullSpan =
      let stem = tokSurface tCode
      in Diagnostic
           { diagCode = E101_QuotationalAbuse
           , diagSeverity = SevError
           , diagSpan = fullSpan
           , diagHeadline =
               "Sub-lexical code-switching: English genitive clitic \"" <> clitic
               <> "\" attached onto inline code `" <> stem <> "`"
           , diagExplanation =
               "Poplack's (1980) Free-Morpheme Constraint disallows cliticizing "
               <> "English Saxon genitive `" <> clitic <> "` onto an autonymous code span; "
               <> "prefer analytic `of `" <> stem <> "`` or compound attribution."
           , diagAlgorithm = "Poplack Free-Morpheme Constraint (T-Quote-FreeMorpheme)"
           , diagPatches = []
           }

    -- Step 2: Context-sensitive Quine-Potts & Longobardi walk
    walkContext :: QuoteWalkState -> NonEmpty Token -> (NonEmpty Token, [Diagnostic])
    walkContext st (t :| ts) =
      let (tOut, st', diagsHere) = stepToken st t ts
          (tsOut, dRest) = walkRest st' ts
      in (tOut :| tsOut, diagsHere <> dRest)

    walkRest :: QuoteWalkState -> [Token] -> ([Token], [Diagnostic])
    walkRest nextSt = \case
      [] -> ([], [])
      (x : xs) ->
        let (neOut, ds) = walkContext nextSt (x :| xs)
        in (NE.toList neOut, ds)

    stepToken :: QuoteWalkState -> Token -> [Token] -> (Token, QuoteWalkState, [Diagnostic])
    stepToken curSt tok restToks = case tokKind tok of
      TokProse ->
        (tok, stepProseState curSt tok, [])
      TokInlineMath ->
        (tok, WalkAfterProse tok NotInDetPhrase, [])
      TokRef {} ->
        (tok, WalkAfterProse tok NotInDetPhrase, [])
      TokInlineCode ->
        let nextNeighbor   = classifyRightNeighbor restToks
            verdict        = inspectCodeTokenFor docFmt lexPol symTbl curSt nextNeighbor tok
            (tOut, diags)  = codeTokenVerdictResult tok verdict
            nextSt         = case verdict of
              CodeAccepted    -> WalkAfterCode tOut
              CodeRejected {} -> WalkAfterProse tOut NotInDetPhrase
        in (tOut, nextSt, diags)

    stepProseState :: QuoteWalkState -> Token -> QuoteWalkState
    stepProseState st t =
      let low       = tokLower t
          isDetWord = low `elem` englishDeterminers
          isIgnAdv  = isIgnorableAdverbWith lexPol low
          isPreMod  = isPrenominalModifierWith lexPol low
          nextDet :: DetPhraseState -> DetPhraseState
          nextDet prevDet
            | isDetWord = InDetPhrase
            | otherwise = case prevDet of
                InDetPhrase
                  | isPreMod  -> InDetPhrase
                  | otherwise -> NotInDetPhrase
                NotInDetPhrase -> NotInDetPhrase
      in case st of
           WalkStart ->
             if isIgnAdv
               then WalkStart
               else WalkAfterProse t (nextDet NotInDetPhrase)
           WalkAfterProse prevTok prevDet ->
             let det' = nextDet prevDet
             in if isIgnAdv
                  then WalkAfterProse prevTok det'
                  else WalkAfterProse t det'
           WalkAfterCode prevCode ->
             let det' = nextDet NotInDetPhrase
             in if isIgnAdv
                  then case det' of
                    NotInDetPhrase -> WalkAfterCode prevCode
                    InDetPhrase    -> WalkAfterProse t InDetPhrase
                  else WalkAfterProse t det'

    classifyRightNeighbor :: [Token] -> RightNeighbor
    classifyRightNeighbor toks = case listToMaybe toks of
      Nothing -> EndOfSentence
      Just x -> case tokKind x of
        TokProse
          | tokSurface x `elem` sentenceBoundaryPuncts -> PunctBoundary x
          | otherwise -> NextWord x
        TokInlineCode -> NextWord x
        TokInlineMath -> NextWord x
        TokRef {}     -> NextWord x

isProseTok :: Token -> Bool
isProseTok Token { tokKind } = case tokKind of
  TokProse      -> True
  TokInlineCode -> False
  TokInlineMath -> False
  TokRef {}     -> False

boundMorphemeMap :: Map Text BoundMorpheme
boundMorphemeMap = Map.fromList
  [ ("s",       MorphPlural)
  , ("es",      MorphPlural)
  , ("'s",      MorphPossessive)
  , ("\x2019s", MorphPossessive)
  , ("ed",      MorphPastPart)
  , ("d",       MorphPastPart)
  , ("ing",     MorphProg)
  , ("er",      MorphAgentComp)
  , ("ly",      MorphAdverbial)
  ]

classifyBoundMorpheme :: Text -> Maybe BoundMorpheme
classifyBoundMorpheme w = Map.lookup w boundMorphemeMap

sentenceBoundaryPuncts :: [Text]
sentenceBoundaryPuncts = [",", ".", ";", ":", "!", "?", ")", "("]

-- | Inspect a single inline-code `Token` in its immediate syntactic frame
-- (`QuoteWalkState` and `RightNeighbor`) using Markdown backtick formatting.
inspectCodeToken
  :: LexiconPolicy
  -> SymbolTable
  -> QuoteWalkState
  -> RightNeighbor
  -> Token
  -> CodeTokenVerdict
inspectCodeToken = inspectCodeTokenFor FormatMarkdown

-- | Format-aware variant of 'inspectCodeToken'.
inspectCodeTokenFor
  :: DocumentFormat
  -> LexiconPolicy
  -> SymbolTable
  -> QuoteWalkState
  -> RightNeighbor
  -> Token
  -> CodeTokenVerdict
inspectCodeTokenFor docFmt lexPol@LexiconPolicy { lpAllowMetaphors, lpDenyTerms } symTbl walkSt nextNeighbor tok@Token { tokSurface, tokLower, tokSpan }
  -- 1. Genuine object-language orthography (`HttpRouter`, `n=15`, `--flag`, `a/b`,
  --    `Cargo.toml`, `XXX_XXXX`, `rdsh web`, 1-char variable `x`, reserved keyword `true`)
  | checkOrthographyWith lexPol tokSurface tokLower =
      CodeAccepted

  -- 2. Prenominal metalinguistic / specifier position before an unquoted classifier
  --    head noun (`the \`async\` keyword`, `the private \`dsh\` runtime`, `the \`web\` client`)
  --    or inside an explicit appositive definition (`hereafter the \`gateway\``)
  | isMetalinguisticPrenominal nextNeighbor || isAfterAliasBinder walkSt =
      CodeAccepted

  -- 3. Quine-Potts Mixed-Quotation Category Clash: active Matrix-Language functor,
  --    adverb, evaluative/gradable adjective, or finite/aux-governed verb!
  | Just qfk <- classifyQuotedFunctor lexPol symTbl walkSt nextNeighbor tokSurface tokLower =
      let functorKind = renderQuotedFunctorKind qfk
          unwrapped   = tok { tokKind = TokProse }
          diag        = Diagnostic
            { diagCode = E101_QuotationalAbuse
            , diagSeverity = SevError
            , diagSpan = tokSpan
            , diagHeadline =
                "Quine-Potts category clash: matrix " <> functorKind <> " `"
                <> tokSurface <> "` wrapped in inline code quotes"
            , diagExplanation =
                "Under Quine's (1940) Law of Quotational Opacity and Potts's (2007) "
                <> "Mixed-Quotation semantics, inline backticks project a rigid nominal "
                <> "mention (NP), never an active Matrix-Language " <> functorKind
                <> ". Use plain prose (or `*italics*` for Roothian contrastive focus)."
            , diagAlgorithm = "Quine-Potts 2D Quotation Unwrapper (T-Quote-Functor)"
            , diagPatches =
                [ EditPatch
                    { patchSummary =
                        "Unquote matrix " <> functorKind <> " `" <> tokSurface <> "`"
                    , patchTargetSpan = tokSpan
                    , patchReplacement = tokSurface
                    , patchApplicability = PatchSafe
                    }
                ]
            }
      in CodeRejected unwrapped diag

  -- 4. Exact case-matched repository/glossary symbol (`rdsh`, `dsh`, `strict`)
  | isCaseExactKnownSymbol tokSurface symTbl =
      CodeAccepted

  -- 5. Metalinguistic Metaphor Laundering (`the \`gateway\``, `\`orchestrator\``)
  | (sing `elem` architecturalMetaphors && not (Set.member sing lpAllowMetaphors))
    || Set.member sing lpDenyTerms
    || Set.member tokLower lpDenyTerms =
      let unwrapped = tok { tokKind = TokProse }
          diag = Diagnostic
            { diagCode = E101_QuotationalAbuse
            , diagSeverity = SevError
            , diagSpan = tokSpan
            , diagHeadline =
                "Metalinguistic metaphor laundering: unbound architectural metaphor `"
                <> tokSurface <> "` quoted as inline code"
            , diagExplanation =
                "Wrapping natural-language architectural metaphor \"" <> tokSurface
                <> "\" in monospace backticks when absent from \\Gamma_ext simulates "
                <> "formal grounding without defining a concrete artifact."
            , diagAlgorithm = "Heim-Percus Register Antipresupposition & Potts 2D Semantics (T-Quote-Nominal)"
            , diagPatches =
                [ EditPatch
                    { patchSummary = "Remove vacuous code quotes around \"" <> tokSurface <> "\""
                    , patchTargetSpan = tokSpan
                    , patchReplacement = tokSurface
                    , patchApplicability = PatchSafe
                    }
                ]
            }
      in CodeRejected unwrapped diag

  -- 6. Longobardi (1994) D^0-Selection Clash: `Det + \`plain_english_noun\``
  --    (`The \`server\` sends a \`response\` to the \`user\``)
  | walkInDetPhrase walkSt && isPlainEnglishCommonNoun sing =
      let unwrapped = tok { tokKind = TokProse }
          caseFixes = case lookupExactSymbol tokSurface symTbl of
            Nothing -> []
            Just e
              | unSymbolId (symId e) /= tokSurface ->
                  [ EditPatch
                      { patchSummary =
                          "Or cite exact-case symbol `" <> unSymbolId (symId e) <> "` from \\Gamma_ext"
                      , patchTargetSpan = tokSpan
                      , patchReplacement = formatInlineCode docFmt (unSymbolId (symId e))
                      , patchApplicability = PatchSafe
                      }
                  ]
              | otherwise -> []
          diag = Diagnostic
            { diagCode = E101_QuotationalAbuse
            , diagSeverity = SevError
            , diagSpan = tokSpan
            , diagHeadline =
                "Vacuous metalinguistic quotation: English determiner selects plain common noun `"
                <> tokSurface <> "`"
            , diagExplanation =
                "By Heim (1991) / Percus (2006) register antipresupposition, Longobardi's (1994) "
                <> "D^0-selection criterion, and Potts's (2007) multidimensional quotation semantics, "
                <> "an autonymous code literal is a bare rigid designator (D^0/NP); quoting ordinary "
                <> "Matrix-Language noun \"" <> tokSurface <> "\" inside a determined DP misuses monospace."
            , diagAlgorithm = "Longobardi D^0-Selection & Heim-Percus Antipresupposition (T-Quote-Nominal)"
            , diagPatches =
                EditPatch
                  { patchSummary = "Unquote plain-English common noun `" <> tokSurface <> "`"
                  , patchTargetSpan = tokSpan
                  , patchReplacement = tokSurface
                  , patchApplicability = PatchSafe
                  }
                : caseFixes
            }
      in CodeRejected unwrapped diag

  -- 7. Intra-Quotational English Plural Inflection (`rejects \`requests\` and logs \`errors\``)
  | tokLower /= sing
  , tokLower `notElem` pluralExemptCodeWords
  , isPlainEnglishCommonNoun sing =
      let unwrapped = tok { tokKind = TokProse }
          diag = Diagnostic
            { diagCode = E101_QuotationalAbuse
            , diagSeverity = SevError
            , diagSpan = tokSpan
            , diagHeadline =
                "Intra-quotational inflection: English plural common noun `"
                <> tokSurface <> "` wrapped in inline code"
            , diagExplanation =
                "Object-language constants are morphologically opaque under Quinean "
                <> "quotation and do not inflect for Matrix-Language plural number "
                <> "Num[+pl] (`" <> tokSurface <> "` -> \"" <> sing <> "\" + `-s`)."
            , diagAlgorithm = "Quinean Morphological Opacity (T-Quote-Nominal)"
            , diagPatches =
                [ EditPatch
                    { patchSummary = "Unquote plural English noun `" <> tokSurface <> "`"
                    , patchTargetSpan = tokSpan
                    , patchReplacement = tokSurface
                    , patchApplicability = PatchSafe
                    }
                ]
            }
      in CodeRejected unwrapped diag

  | otherwise =
      CodeAccepted
  where
    sing = singularizeNoun tokLower

-- | Evaluate Myers-Scotton (1993) Matrix-Language Frame (MLF) saturation status
-- for a non-empty sentence token stream.
checkMLFStatus :: ThresholdConfig -> SectionRole -> NonEmpty Token -> MLFCheckResult
checkMLFStatus ThresholdConfig { tcMlfMaxIslands, tcMlfMinCodePct } secRole toksNE =
  case secRole of
    RoleParatext         -> MLFExemptRole RoleParatext
    RoleCatalog          -> MLFExemptRole RoleCatalog
    RoleLifecycle {}     -> MLFExemptRole secRole
    RolePlatformFiber {} -> MLFExemptRole secRole
    RoleConceptual       -> evalMLF
    RoleDocRoot          -> evalMLF
  where
    toks :: [Token]
    toks = NE.toList toksNE

    isContentTok :: Token -> Bool
    isContentTok t = case tokKind t of
      TokProse      -> tokSurface t `notElem` sentenceBoundaryPuncts
      TokInlineCode -> True
      TokInlineMath -> True
      TokRef {}     -> True

    contentToks :: [Token]
    contentToks = filter isContentTok toks

    contentCount :: Int
    contentCount = length contentToks

    codeTokCount :: Int
    codeTokCount = length (filter tokIsCode contentToks)

    -- Collapse coordinated code sequences (`` `A`, `B`, and `C` `` or `` `rdsh` (`rustDSH`) ``)
    -- into a single EL archipelago so enumerations in one argument slot are not overcounted!
    numDisjointIslands :: Int
    numDisjointIslands = countIslands InMatrixProse toks

    countIslands :: IslandScanState -> [Token] -> Int
    countIslands scanSt = \case
      [] -> 0
      (t : rest) -> case tokKind t of
        TokInlineCode -> case scanSt of
          InMatrixProse -> 1 + countIslands InCodeIsland rest
          InCodeIsland  -> countIslands InCodeIsland rest
        TokProse -> case scanSt of
          InCodeIsland
            | tokLower t `elem` [",", "and", "or", "/", "(", ")"] ->
                countIslands InCodeIsland rest
            | otherwise ->
                countIslands InMatrixProse rest
          InMatrixProse ->
            countIslands InMatrixProse rest
        TokInlineMath ->
          countIslands InMatrixProse rest
        TokRef {} ->
          countIslands InMatrixProse rest

    evalMLF :: MLFCheckResult
    evalMLF
      | contentCount < 8 = MLFTooShort contentCount
      | numDisjointIslands >= tcMlfMaxIslands
      , codeTokCount * 100 >= contentCount * tcMlfMinCodePct =
          let firstTok = NE.head toksNE
              lastTok  = NE.last toksNE
              sentSpan = mergeSpan (tokSpan firstTok) (tokSpan lastTok)
              diag = Diagnostic
                { diagCode = E103_CodeSwitchingSaturation
                , diagSeverity = SevWarning
                , diagSpan = sentSpan
                , diagHeadline =
                    "Matrix-Language Frame saturation: "
                    <> T.pack (show numDisjointIslands)
                    <> " disjoint inline `code` islands fragment a single prose clause"
                , diagExplanation =
                    "Under Myers-Scotton's (1993) Matrix-Language Frame (MLF) model, "
                    <> "alternating across " <> T.pack (show numDisjointIslands)
                    <> " uncoordinated Embedded-Language code spans ("
                    <> T.pack (show codeTokCount) <> "/" <> T.pack (show contentCount)
                    <> " content tokens) collapses the English clausal spine; factor "
                    <> "dense operational parameters into a fenced code block or table."
                , diagAlgorithm = "Myers-Scotton Matrix-Language Frame (T-Quote-MLF)"
                , diagPatches = []
                }
          in MLFSaturated diag
      | otherwise =
          MLFWithinBudget numDisjointIslands codeTokCount

-- | Myers-Scotton (1993) Matrix-Language Frame (MLF) saturation check:
-- Counts disjoint (non-coordinated) Embedded-Language `code` islands inside a
-- single narrative/conceptual clause (`E103_CodeSwitchingSaturation`).
checkMLFSaturation :: ThresholdConfig -> SectionRole -> NonEmpty Token -> [Diagnostic]
checkMLFSaturation thresh secRole toksNE =
  case checkMLFStatus thresh secRole toksNE of
    MLFExemptRole {}   -> []
    MLFTooShort {}     -> []
    MLFWithinBudget {} -> []
    MLFSaturated diag  -> [diag]

-- | True iff `surf` exhibits formal object-language orthography \mathcal{O}_{code}:
-- mixed/upper case, digits, underscores, hyphens, paths, dots, operators, spaces
-- (multi-token CLI commands), 1-char variables, or reserved language literals/keywords.
hasObjectLanguageOrthography :: Text -> Bool
hasObjectLanguageOrthography = hasObjectLanguageOrthographyWith emptyLexiconPolicy

-- | Policy-aware variant of 'hasObjectLanguageOrthography' honoring
-- `[lexicon] allow_code_atoms`.
hasObjectLanguageOrthographyWith :: LexiconPolicy -> Text -> Bool
hasObjectLanguageOrthographyWith lexPol surf =
  checkOrthographyWith lexPol surf (T.toCaseFold surf)

checkOrthographyWith :: LexiconPolicy -> Text -> Text -> Bool
checkOrthographyWith LexiconPolicy { lpAllowCodeAtoms } surf low =
  T.length surf <= 1
  || not (T.all isLower surf)
  || low `elem` reservedCodeAtoms
  || Set.member low lpAllowCodeAtoms

reservedCodeAtoms :: [Text]
reservedCodeAtoms =
  [ -- Boolean / null / unit / result literals
    "true", "false", "null", "nil", "none", "void", "nan", "inf", "eof", "ok", "err"
    -- Machine scalar & collection keywords
  , "bool", "char", "str", "int", "uint", "float", "double", "usize", "isize", "byte"
  , "self", "super", "crate", "fn", "impl", "struct", "enum", "trait", "type"
  , "const", "mut", "pub", "let", "var", "def", "class", "async", "await", "yield"
  , "match", "elif", "sizeof", "typeof", "extern", "static", "dyn", "ref", "move"
    -- Standard streams, protocols, formats, and CLI target atoms
  , "stdin", "stdout", "stderr", "argc", "argv", "env", "init", "main", "fmt", "std"
  , "http", "https", "tcp", "udp", "tls", "ssh", "sql", "json", "xml", "yaml", "toml"
  , "csv", "html", "css", "svg", "utf8", "ascii", "cli", "tui", "gui", "web", "desktop"
  , "api", "rpc", "grpc", "mcp", "sdk", "wsl", "git", "npm", "cargo", "cabal", "ghc"
  , "auto", "on", "off", "dev", "prod", "test", "ci"
  ]

englishDeterminers :: [Text]
englishDeterminers =
  [ "the", "a", "an", "this", "that", "these", "those"
  , "each", "every", "any", "all", "no", "its", "their", "our", "your"
  ]

isKnownAdjective :: LexiconPolicy -> Text -> Bool
isKnownAdjective lexPol low = case lookupAdjectiveWith lexPol low of
  Just (AdjEntry {}) -> True
  Nothing            -> False

isKnownAdverb :: LexiconPolicy -> Text -> Bool
isKnownAdverb lexPol low = case lookupAdverbWith lexPol low of
  Just (AdvEntry {}) -> True
  Nothing            -> False

isKnownVerb :: LexiconPolicy -> Text -> Bool
isKnownVerb lexPol lemma = case lookupVerbEntryWith lexPol lemma of
  Just (VerbEntry {}) -> True
  Nothing             -> False

isCaseExactKnownSymbol :: Text -> SymbolTable -> Bool
isCaseExactKnownSymbol surf symTbl = case lookupCaseExactSymbol surf symTbl of
  Just (SymbolEntry {}) -> True
  Nothing               -> False

isPrenominalModifierWith :: LexiconPolicy -> Text -> Bool
isPrenominalModifierWith lexPol low =
  isKnownAdjective lexPol low
  || low `elem`
       [ "private", "public", "default", "active", "current", "new"
       , "old", "main", "local", "remote", "single", "multiple"
       ]

isIgnorableAdverbWith :: LexiconPolicy -> Text -> Bool
isIgnorableAdverbWith lexPol low =
  isKnownAdverb lexPol low
  || low `elem` ["also", "only", "just", "even", "still", "already", "always", "never"]

walkInDetPhrase :: QuoteWalkState -> Bool
walkInDetPhrase = \case
  WalkStart                  -> False
  WalkAfterCode {}           -> False
  WalkAfterProse _prev detSt -> case detSt of
    InDetPhrase    -> True
    NotInDetPhrase -> False

hasPrevProse :: (Token -> Bool) -> QuoteWalkState -> Bool
hasPrevProse p = \case
  WalkStart                -> False
  WalkAfterCode {}         -> False
  WalkAfterProse prev _det -> p prev

isAfterAliasBinder :: QuoteWalkState -> Bool
isAfterAliasBinder =
  hasPrevProse (\prev -> tokLower prev `elem` ["hereafter", "called", "termed", "known as", "named"])

isMetalinguisticPrenominal :: RightNeighbor -> Bool
isMetalinguisticPrenominal = \case
  EndOfSentence    -> False
  PunctBoundary {} -> False
  NextWord nxt -> case tokKind nxt of
    TokProse ->
      singularizeNoun (tokLower nxt) `elem`
        [ "keyword", "operator", "statement", "clause", "literal", "modifier"
        , "attribute", "directive", "pragma", "subcommand", "command", "token"
        , "tag", "mode", "target", "tier", "feature", "hook", "event", "method"
        , "function", "macro", "module", "crate", "package", "plugin", "field"
        , "property", "option", "flag", "setting", "key", "header", "verb", "noun"
        , "word", "string", "prefix", "suffix", "value", "status", "state", "phase"
        , "stage", "role", "kind", "variant", "branch", "channel", "profile", "type"
        , "backend", "frontend", "runtime", "interface", "client", "app", "service"
        , "daemon", "script", "file", "directory", "folder", "bundle", "binary", "loop"
        ]
    TokInlineCode -> False
    TokInlineMath -> False
    TokRef {}     -> False

-- | Detect active Matrix-Language functors, adverbs, prose adjectives, and
-- finite / auxiliary-governed verbs wrapped in backticks.
classifyQuotedFunctor
  :: LexiconPolicy
  -> SymbolTable
  -> QuoteWalkState
  -> RightNeighbor
  -> Text
  -> Text
  -> Maybe QuotedFunctorKind
classifyQuotedFunctor lexPol symTbl walkSt nextNeighbor surf low
  -- 1. Non-keyword English grammatical functors (prepositions, modals, subordinators)
  | low `elem`
      [ "the", "through", "without", "within", "between", "into", "onto", "upon"
      , "because", "although", "whereas", "unless", "however", "therefore", "moreover"
      , "must", "should", "could", "would", "might", "shall", "cannot", "never", "always"
      ] = Just QFKGrammaticalFunctor

  -- 2. Speaker-oriented / manner / psychological `-ly` adverbs (`gracefully`, `seamlessly`, `eagerly`)
  | "ly" `T.isSuffixOf` low
  , T.length low > 4
  , isKnownAdverb lexPol low
  , not (isCaseExactKnownSymbol surf symTbl) =
      Just QFKAdverb

  -- 3. Evaluative / gradable / anthropomorphic prose adjectives (`robust`, `seamless`, `fast`, `smart`)
  | isKnownAdjective lexPol low
  , low `notElem` ["static", "strict", "valid", "optional", "binary", "internal", "external"]
  , not (isCaseExactKnownSymbol surf symTbl) =
      Just QFKAdjective

  -- 4. Inflected finite / participial verbs (`validates`, `holds`, `rejected`)
  --    when NOT a plural common noun in argument position
  | lemma /= low
  , isKnownVerb lexPol lemma
  , not (isCaseExactKnownSymbol surf symTbl)
  , not (isNounObjectContext walkSt && isPlainEnglishCommonNoun (singularizeNoun low)) =
      Just QFKVerb

  -- 5. Auxiliary- or modal-governed bare matrix verbs (`will \`validate\` the payload`,
  --    `does not \`support\` XML`)
  | isKnownVerb lexPol low
  , isAuxOrModalContext walkSt
  , hasNominalContinuation nextNeighbor =
      Just QFKVerb

  | otherwise = Nothing
  where
    lemma = lemmatizeVerb low

    isAuxOrModalContext :: QuoteWalkState -> Bool
    isAuxOrModalContext =
      hasPrevProse
        (\p ->
           tokLower p `elem`
             [ "will", "can", "could", "must", "should", "may", "might", "would", "shall"
             , "do", "does", "did", "not", "never", "to"
             ])

    hasNominalContinuation :: RightNeighbor -> Bool
    hasNominalContinuation = \case
      EndOfSentence    -> False
      PunctBoundary {} -> False
      NextWord n ->
        tokIsCode n
        || tokLower n `elem` englishDeterminers
        || isPrenominalModifierWith lexPol (tokLower n)
        || isPlainEnglishCommonNoun (singularizeNoun (tokLower n))

    isNounObjectContext :: QuoteWalkState -> Bool
    isNounObjectContext =
      hasPrevProse
        (\p ->
           tokLower p `elem` englishDeterminers
           || tokLower p `elem` ["of", "in", "on", "for", "with", "from", "to", "into", "via", "by", "without"]
           || isKnownVerb lexPol (lemmatizeVerb (tokLower p)))

-- | Plain-English common nouns in our CS domain ontology (excluding language
-- keywords/types like `struct`, `int`, `option`, `config`, `flag`, `key`, `value`, `code`).
isPlainEnglishCommonNoun :: Text -> Bool
isPlainEnglishCommonNoun sing =
  sing `notElem`
    [ "int", "byte", "code", "struct", "option", "config", "flag"
    , "lock", "key", "value", "token", "field", "tuple", "pointer"
    , "json", "xml", "yaml", "toml", "http", "https", "tcp", "udp"
    , "grpc", "utf-8", "tls", "sql", "status", "bus", "alias"
    ]
  && (case lookupStdPrimitive sing of
        Just {} -> True
        Nothing -> sing `elem`
          [ "system", "network", "application", "program", "workflow"
          , "architecture", "state", "result", "event", "job", "session"
          , "connection", "instance", "object", "element", "item", "entry"
          , "feature", "method", "function", "document", "section", "page"
          ])

pluralExemptCodeWords :: [Text]
pluralExemptCodeWords =
  [ "status", "alias", "bus", "pass", "class", "this", "as", "is"
  , "args", "opts", "props", "params", "vars", "deps", "docs"
  , "apps", "plugins", "scripts", "tests", "assets", "crates", "examples"
  , "https", "tls", "dns", "cors", "postgres", "redis", "macos", "windows"
  ]
