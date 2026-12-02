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
  ( analyzeAndUnwrapSentenceQuotes
  , analyzeAndUnwrapSentenceQuotesWith
  , hasObjectLanguageOrthography
  ) where

import Data.Char (isLower)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config
  ( LexiconPolicy (..)
  , ThresholdConfig (..)
  , defaultThresholdConfig
  , emptyLexiconPolicy
  )
import Strict.Env.SymbolTable
  ( SymbolEntry (..)
  , SymbolTable
  , lookupCaseExactSymbol
  , lookupExactSymbol
  )
import Strict.Lexicon.Supertagger
  ( Token (..)
  , architecturalMetaphors
  , lemmatizeVerb
  , lookupAdjectiveWith
  , lookupAdverbWith
  , lookupStdPrimitive
  , lookupVerbEntryWith
  , singularizeNoun
  )
import Strict.Semantics.Sort (unSymbolId)
import Strict.Structure.SectionTree (SectionRole (..))
import Strict.Types.Span

-- | Validate inline `code` quotation syntax across a single sentence's token
-- stream under default thresholds and lexicon policy.
analyzeAndUnwrapSentenceQuotes
  :: SymbolTable
  -> SectionRole
  -> [Token]
  -> ([Token], [Diagnostic])
analyzeAndUnwrapSentenceQuotes =
  analyzeAndUnwrapSentenceQuotesWith defaultThresholdConfig emptyLexiconPolicy

-- | Policy-aware compositional `code` quotation and code-switching validator.
analyzeAndUnwrapSentenceQuotesWith
  :: ThresholdConfig
  -> LexiconPolicy
  -> SymbolTable
  -> SectionRole
  -> [Token]
  -> ([Token], [Diagnostic])
analyzeAndUnwrapSentenceQuotesWith thresh lexPol symTbl secRole toks0 =
  let (toks1, morphDiags) = checkFreeMorphemeConstraint toks0
      (toks2, quoteDiags) = walkContext Nothing False toks1
      mlfDiags            = checkMLFSaturation thresh secRole toks2
  in (toks2, morphDiags <> quoteDiags <> mlfDiags)
  where
    -- Step 1: Poplack (1980) Free-Morpheme Constraint on zero-gap affixation
    checkFreeMorphemeConstraint :: [Token] -> ([Token], [Diagnostic])
    checkFreeMorphemeConstraint = \case
      [] -> ([], [])
      -- Case A: `Code`' + s (3-token split apostrophe possessive)
      (tCode : tApos : tS : rest)
        | tokIsCode tCode
        , not (tokIsCode tApos)
        , not (tokIsCode tS)
        , tokSurface tApos `elem` ["'", "\x2019"]
        , tokLower tS == "s"
        , isZeroGap (tokSpan tCode) (tokSpan tApos)
        , isZeroGap (tokSpan tApos) (tokSpan tS) ->
            let fullSpan = mergeSpan (tokSpan tCode) (tokSpan tS)
                diag     = mkPossessiveCliticDiag tCode "'s" fullSpan
                (rest', dRest) = checkFreeMorphemeConstraint rest
            in (tCode : rest', diag : dRest)

      -- Case B: `Code`s / `Code`'s / `Code`ed / `Code`ing (2-token zero-gap suffix)
      (tCode : tSuf : rest)
        | tokIsCode tCode
        , not (tokIsCode tSuf)
        , isZeroGap (tokSpan tCode) (tokSpan tSuf)
        , isBoundEnglishMorpheme (tokLower tSuf) ->
            let fullSpan = mergeSpan (tokSpan tCode) (tokSpan tSuf)
                suf      = tokSurface tSuf
                diag
                  | tokLower tSuf `elem` ["'s", "\x2019s"] =
                      mkPossessiveCliticDiag tCode suf fullSpan
                  | otherwise =
                      mkInflectionSuffixDiag tCode suf fullSpan
                fusedTok = fuseAffixedCodeToken tCode (tokLower tSuf) fullSpan
                (rest', dRest) = checkFreeMorphemeConstraint rest
            in (fusedTok : rest', diag : dRest)

      (t : rest) ->
        let (rest', dRest) = checkFreeMorphemeConstraint rest
        in (t : rest', dRest)

    isZeroGap :: Span -> Span -> Bool
    isZeroGap sp1 sp2 =
      posLine (spanEnd sp1) == posLine (spanStart sp2)
      && posCol (spanEnd sp1) == posCol (spanStart sp2)

    isBoundEnglishMorpheme :: Text -> Bool
    isBoundEnglishMorpheme w =
      w `elem` ["s", "es", "'s", "\x2019s", "ed", "d", "ing", "er", "ly"]

    fuseAffixedCodeToken :: Token -> Text -> Span -> Token
    fuseAffixedCodeToken tCode lowSuf fullSpan
      -- If the stem itself was a plain lowercase English word (`route`d, `file`s),
      -- fuse into the plain unquoted English word so CCG parses its true inflection!
      | T.all isLower (tokSurface tCode) =
          let joined = tokSurface tCode <> lowSuf
          in Token
               { tokSurface = joined
               , tokLower   = T.toCaseFold joined
               , tokIsCode  = False
               , tokIsMath  = False
               , tokFocused = tokFocused tCode
               , tokSpan    = fullSpan
               }
      | otherwise =
          tCode { tokSpan = fullSpan }

    mkInflectionSuffixDiag :: Token -> Text -> Span -> Diagnostic
    mkInflectionSuffixDiag tCode suf fullSpan =
      let stem = tokSurface tCode
          patches =
            if T.all isLower stem
              then
                [ EditPatch
                    { patchSummary =
                        "Unquote hybridized word `" <> stem <> "` + \"" <> suf <> "\""
                    , patchTargetSpan = fullSpan
                    , patchReplacement = stem <> suf
                    , patchApplicability = PatchSafe
                    }
                ]
              else
                [ EditPatch
                    { patchSummary =
                        "Use analytic plural periphrasis for `" <> stem <> "`"
                    , patchTargetSpan = fullSpan
                    , patchReplacement = "`" <> stem <> "` instances"
                    , patchApplicability = PatchSafe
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
    -- `mPrevNonAdv` tracks the most recent non-adverbial token;
    -- `inDetNP` is True when inside an English DP `[Det (Adj)* _]` awaiting its N^0 head!
    walkContext :: Maybe Token -> Bool -> [Token] -> ([Token], [Diagnostic])
    walkContext _ _ [] = ([], [])
    walkContext mPrev inDetNP (t : ts)
      | not (tokIsCode t) =
          let low = tokLower t
              inDetNP'
                | low `elem` englishDeterminers = True
                | inDetNP && isPrenominalModifierWith lexPol low = True
                | otherwise = False
              mPrev' =
                if isIgnorableAdverbWith lexPol low then mPrev else Just t
              (ts', dRest) = walkContext mPrev' inDetNP' ts
          in (t : ts', dRest)
      | otherwise =
          let mNext = firstNonPunct ts
              (tOut, mDiag) = inspectCodeToken lexPol symTbl mPrev inDetNP mNext t
              (ts', dRest) = walkContext (Just tOut) False ts
          in (tOut : ts', maybe dRest (: dRest) mDiag)

    firstNonPunct :: [Token] -> Maybe Token
    firstNonPunct = \case
      [] -> Nothing
      (x : _)
        | tokSurface x `elem` [",", ".", ";", ":", "!", "?", ")", "("] -> Nothing
        | otherwise -> Just x

-- | Inspect a single backticked `Token` in its immediate syntactic frame
-- `(mPrev, inDetNP, mNext)`.
inspectCodeToken
  :: LexiconPolicy
  -> SymbolTable
  -> Maybe Token
  -> Bool
  -> Maybe Token
  -> Token
  -> (Token, Maybe Diagnostic)
inspectCodeToken lexPol@LexiconPolicy {..} symTbl mPrev inDetNP mNext tok@Token {..}
  -- 1. Genuine object-language orthography (`HttpRouter`, `n=15`, `--flag`, `a/b`,
  --    `Cargo.toml`, `XXX_XXXX`, `rdsh web`, 1-char variable `x`, reserved keyword `true`)
  | hasObjectLanguageOrthographyWith lexPol tokSurface tokLower =
      (tok, Nothing)

  -- 2. Prenominal metalinguistic / specifier position before an unquoted classifier
  --    head noun (`the \`async\` keyword`, `the private \`dsh\` runtime`, `the \`web\` client`)
  --    or inside an explicit appositive definition (`hereafter the \`gateway\``)
  | isMetalinguisticPrenominal mNext || isAfterAliasBinder mPrev =
      (tok, Nothing)

  -- 3. Quine-Potts Mixed-Quotation Category Clash: active Matrix-Language functor,
  --    adverb, evaluative/gradable adjective, or finite/aux-governed verb!
  | Just functorKind <- classifyQuotedFunctor lexPol symTbl mPrev mNext tokSurface tokLower =
      let unwrapped = tok { tokIsCode = False }
          diag = Diagnostic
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
      in (unwrapped, Just diag)

  -- 4. Exact case-matched repository/glossary symbol (`rdsh`, `dsh`, `strict`)
  | Just _ <- lookupCaseExactSymbol tokSurface symTbl =
      (tok, Nothing)

  -- 5. Metalinguistic Metaphor Laundering (`the \`gateway\``, `\`orchestrator\``)
  | (sing `elem` architecturalMetaphors && not (Set.member sing lpAllowMetaphors))
    || Set.member sing lpDenyTerms
    || Set.member tokLower lpDenyTerms =
      let unwrapped = tok { tokIsCode = False }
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
      in (unwrapped, Just diag)

  -- 6. Longobardi (1994) D^0-Selection Clash: `Det + \`plain_english_noun\``
  --    (`The \`server\` sends a \`response\` to the \`user\``)
  | inDetNP && isPlainEnglishCommonNoun sing =
      let unwrapped = tok { tokIsCode = False }
          caseFixes = case lookupExactSymbol tokSurface symTbl of
            Just e | unSymbolId (symId e) /= tokSurface ->
              [ EditPatch
                  { patchSummary =
                      "Or cite exact-case symbol `" <> unSymbolId (symId e) <> "` from \\Gamma_ext"
                  , patchTargetSpan = tokSpan
                  , patchReplacement = "`" <> unSymbolId (symId e) <> "`"
                  , patchApplicability = PatchSafe
                  }
              ]
            _ -> []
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
      in (unwrapped, Just diag)

  -- 7. Intra-Quotational English Plural Inflection (`rejects \`requests\` and logs \`errors\``)
  | tokLower /= sing
  , tokLower `notElem` pluralExemptCodeWords
  , isPlainEnglishCommonNoun sing =
      let unwrapped = tok { tokIsCode = False }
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
      in (unwrapped, Just diag)

  | otherwise =
      (tok, Nothing)
  where
    sing = singularizeNoun tokLower

-- | Myers-Scotton (1993) Matrix-Language Frame (MLF) saturation check:
-- Counts disjoint (non-coordinated) Embedded-Language `code` islands inside a
-- single narrative/conceptual clause (`E103_CodeSwitchingSaturation`).
checkMLFSaturation :: ThresholdConfig -> SectionRole -> [Token] -> [Diagnostic]
checkMLFSaturation ThresholdConfig {..} secRole toks
  | secRole `notElem` [RoleConceptual, RoleDocRoot] = []
  | length contentToks < 8 = []
  | numDisjointIslands >= tcMlfMaxIslands && codeTokCount * 100 >= length contentToks * tcMlfMinCodePct =
      case (toks, reverse toks) of
        (firstTok : _, lastTok : _) ->
          let sentSpan = mergeSpan (tokSpan firstTok) (tokSpan lastTok)
          in [ Diagnostic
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
                     <> T.pack (show codeTokCount) <> "/" <> T.pack (show (length contentToks))
                     <> " content tokens) collapses the English clausal spine; factor "
                     <> "dense operational parameters into a fenced code block or table."
                 , diagAlgorithm = "Myers-Scotton Matrix-Language Frame (T-Quote-MLF)"
                 , diagPatches = []
                 }
             ]
        _ -> []
  | otherwise = []
  where
    contentToks =
      [ t | t <- toks, tokSurface t `notElem` [",", ".", ";", ":", "!", "?", "(", ")"] ]
    codeTokCount =
      length [ t | t <- contentToks, tokIsCode t ]

    -- Collapse coordinated code sequences (`` `A`, `B`, and `C` `` or `` `rdsh` (`rustDSH`) ``)
    -- into a single EL archipelago so enumerations in one argument slot are not overcounted!
    numDisjointIslands = countIslands False toks

    countIslands :: Bool -> [Token] -> Int
    countIslands _ [] = 0
    countIslands inIsland (t : rest)
      | tokIsCode t =
          (if inIsland then 0 else 1) + countIslands True rest
      | inIsland && tokLower t `elem` [",", "and", "or", "/", "(", ")"] =
          countIslands True rest
      | otherwise =
          countIslands False rest

-- | True iff `surf` exhibits formal object-language orthography \mathcal{O}_{code}:
-- mixed/upper case, digits, underscores, hyphens, paths, dots, operators, spaces
-- (multi-token CLI commands), 1-char variables, or reserved language literals/keywords.
hasObjectLanguageOrthography :: Text -> Text -> Bool
hasObjectLanguageOrthography = hasObjectLanguageOrthographyWith emptyLexiconPolicy

hasObjectLanguageOrthographyWith :: LexiconPolicy -> Text -> Text -> Bool
hasObjectLanguageOrthographyWith LexiconPolicy {..} surf low =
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

isPrenominalModifierWith :: LexiconPolicy -> Text -> Bool
isPrenominalModifierWith lexPol low =
  case lookupAdjectiveWith lexPol low of
    Just _  -> True
    Nothing -> low `elem` ["private", "public", "default", "active", "current", "new", "old", "main", "local", "remote", "single", "multiple"]

isIgnorableAdverbWith :: LexiconPolicy -> Text -> Bool
isIgnorableAdverbWith lexPol low =
  case lookupAdverbWith lexPol low of
    Just _  -> True
    Nothing -> low `elem` ["also", "only", "just", "even", "still", "already", "always", "never"]

isAfterAliasBinder :: Maybe Token -> Bool
isAfterAliasBinder = \case
  Just prev -> tokLower prev `elem` ["hereafter", "called", "termed", "known as", "named"]
  Nothing   -> False

isMetalinguisticPrenominal :: Maybe Token -> Bool
isMetalinguisticPrenominal = \case
  Just nxt | not (tokIsCode nxt) ->
    singularizeNoun (tokLower nxt) `elem`
      [ "keyword", "operator", "statement", "clause", "literal", "modifier"
      , "attribute", "directive", "pragma", "subcommand", "command", "token"
      , "tag", "mode", "target", "tier", "feature", "hook", "event", "method"
      , "function", "macro", "module", "crate", "package", "plugin", "field"
      , "property", "option", "flag", "setting", "key", "header", "verb", "noun"
      , "word", "string", "prefix", "suffix", "value", "status", "state", "phase"
      , "stage", "role", "kind", "variant", "branch", "channel", "profile"
      , "backend", "frontend", "runtime", "interface", "client", "app", "service"
      , "daemon", "script", "file", "directory", "folder", "bundle", "binary", "loop"
      ]
  _ -> False

-- | Detect active Matrix-Language functors, adverbs, prose adjectives, and
-- finite / auxiliary-governed verbs wrapped in backticks.
classifyQuotedFunctor
  :: LexiconPolicy
  -> SymbolTable
  -> Maybe Token
  -> Maybe Token
  -> Text
  -> Text
  -> Maybe Text
classifyQuotedFunctor lexPol symTbl mPrev mNext surf low
  -- 1. Non-keyword English grammatical functors (prepositions, modals, subordinators)
  | low `elem`
      [ "the", "through", "without", "within", "between", "into", "onto", "upon"
      , "because", "although", "whereas", "unless", "however", "therefore", "moreover"
      , "must", "should", "could", "would", "might", "shall", "cannot", "never", "always"
      ] = Just "grammatical functor"

  -- 2. Speaker-oriented / manner / psychological `-ly` adverbs (`gracefully`, `seamlessly`, `eagerly`)
  | "ly" `T.isSuffixOf` low
  , T.length low > 4
  , Just _ <- lookupAdverbWith lexPol low
  , Nothing <- lookupCaseExactSymbol surf symTbl =
      Just "adverb"

  -- 3. Evaluative / gradable / anthropomorphic prose adjectives (`robust`, `seamless`, `fast`, `smart`)
  | Just _ <- lookupAdjectiveWith lexPol low
  , low `notElem` ["static", "strict", "valid", "optional", "binary", "internal", "external"]
  , Nothing <- lookupCaseExactSymbol surf symTbl =
      Just "adjective"

  -- 4. Inflected finite / participial verbs (`validates`, `holds`, `rejected`)
  --    when NOT a plural common noun in argument position
  | lemma /= low
  , Just _ <- lookupVerbEntryWith lexPol lemma
  , Nothing <- lookupCaseExactSymbol surf symTbl
  , not (isNounObjectContext mPrev && isPlainEnglishCommonNoun (singularizeNoun low)) =
      Just "verb"

  -- 5. Auxiliary- or modal-governed bare matrix verbs (`will \`validate\` the payload`,
  --    `does not \`support\` XML`)
  | Just _ <- lookupVerbEntryWith lexPol low
  , isAuxOrModalContext mPrev
  , hasNominalContinuation mNext =
      Just "verb"

  | otherwise = Nothing
  where
    lemma = lemmatizeVerb low

    isAuxOrModalContext = \case
      Just p -> tokLower p `elem`
        [ "will", "can", "could", "must", "should", "may", "might", "would", "shall"
        , "do", "does", "did", "not", "never", "to"
        ]
      Nothing -> False

    hasNominalContinuation = \case
      Just n ->
        tokIsCode n
        || tokLower n `elem` englishDeterminers
        || isPrenominalModifierWith lexPol (tokLower n)
        || isPlainEnglishCommonNoun (singularizeNoun (tokLower n))
      Nothing -> False

    isNounObjectContext = \case
      Just p ->
        tokLower p `elem` englishDeterminers
        || tokLower p `elem` ["of", "in", "on", "for", "with", "from", "to", "into", "via", "by", "without"]
        || (case lookupVerbEntryWith lexPol (lemmatizeVerb (tokLower p)) of Just _ -> True; Nothing -> False)
      Nothing -> False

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
        Just _  -> True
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
