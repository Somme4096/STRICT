{-# LANGUAGE NamedFieldPuns #-}

-- | Morphosyntactic tokenizer and CCG supertagger assigning refined directional
-- lexical categories, ontological sorts, and modification modes to surface tokens.
module Strict.Lexicon.Supertagger
  ( TokenKind (..)
  , Token (..)
  , tokIsCode
  , tokIsMath
  , SegmentBoundary (..)
  , SegmentedSentence (..)
  , ComplexityScanState (..)
  , ScannerState (..)
  , ParenState (..)
  , AdjEntry (..)
  , AdvEntry (..)
  , VerbValency (..)
  , VerbEntry (..)
  , tokenizeProseSegments
  , tokenizeSentences
  , tokenizeSegmentedSentences
  , supertagSentence
  , supertagSentenceWith
  , lookupAdjective
  , lookupAdjectiveWith
  , lookupAdverb
  , lookupAdverbWith
  , lookupVerbEntry
  , lookupVerbEntryWith
  , architecturalMetaphors
  , lookupStdPrimitive
  , lemmatizeVerb
  , singularizeNoun
  ) where

import Data.Char (isAlphaNum, isDigit, isSpace, isUpper)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (LexiconPolicy (..), emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Markdown.CommonMark
  ( MarkdownParseError
  , ParsedMarkdown (..)
  , ParsedSection (..)
  , ProsePiece (..)
  , ProsePieceKind (..)
  , ProseRefKind (..)
  , ProseSegment (..)
  , parseCommonMarkDocument
  )
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Semantics.TCL
import Strict.Syntax.CCG
import Strict.Types.Span

-- | Provenance classification of a surface token.
data TokenKind
  = TokProse
  | TokInlineCode -- ^ Backtick-quoted or \texttt/\verb literal identifier
  | TokInlineMath -- ^ TeX math literal ($...$, \(...\), \[...\])
  | TokRef !ProseRefKind -- ^ LaTeX citation, cross-reference, or nominal macro atom
  deriving stock (Eq, Ord, Show)

data Token = Token
  { tokSurface :: !Text
  , tokLower   :: !Text
  , tokKind    :: !TokenKind
  , tokFocused :: !Bool -- ^ Rooth (1992) focus F-marking from `*emph*` / `**strong**`
  , tokSpan    :: !Span
  }
  deriving stock (Eq, Show)

-- | Total predicate checking whether a token originated from inline @code@.
tokIsCode :: Token -> Bool
tokIsCode Token { tokKind } = case tokKind of
  TokInlineCode -> True
  TokProse      -> False
  TokInlineMath -> False
  TokRef {}     -> False

-- | Total predicate checking whether a token originated from inline @$math$@.
tokIsMath :: Token -> Bool
tokIsMath Token { tokKind } = case tokKind of
  TokInlineMath -> True
  TokProse      -> False
  TokInlineCode -> False
  TokRef {}     -> False

-- | Grosz & Sidner (1986) discourse-segment boundary marker for a sentence.
data SegmentBoundary
  = SegmentStart
  | SegmentContinuation
  deriving stock (Eq, Ord, Show)

-- | Sentence token stream paired with its discourse-segment boundary marker.
data SegmentedSentence = SegmentedSentence
  { ssBoundary :: !SegmentBoundary
  , ssTokens   :: !(NonEmpty Token)
  }
  deriving stock (Eq, Show)

-- | Explicit state machine for scanning single-line complexity bounds such as
-- @O(n log n)@ without swallowing unclosed @O(@ across newlines or EOF.
data ComplexityScanState
  = CompScanning !Pos !Int !String
  deriving stock (Eq, Show)

-- | Explicit finite-state cursor for scanning prose runs into 'Token's.
data ScannerState
  = ScanReady !Pos
  | ScanWord !Pos !Pos !String
  deriving stock (Eq, Show)

-- | Explicit parenthesis-nesting automaton for sentence boundary segmentation.
data ParenState
  = ParenBalanced
  | InsideParens !Int
  deriving stock (Eq, Show)

-- | Structured lexical entry for adjectives.
data AdjEntry = AdjEntry
  { adjMode      :: !CollocMode
  , adjReqSort   :: !OntoSort
  , adjReqAnim   :: !AnimacyGrade
  , adjIsPrecond :: !Bool
  }
  deriving stock (Eq, Show)

-- | Structured lexical entry for adverbs.
data AdvEntry = AdvEntry
  { advMode    :: !CollocMode
  , advReqSort :: !OntoSort
  , advReqAnim :: !AnimacyGrade
  }
  deriving stock (Eq, Show)

-- | Syntactic valency frame of a lexical verb.
data VerbValency
  = ValTransitive !OntoSort
  | ValIntransitive
  | ValAmbitransitive !OntoSort
  deriving stock (Eq, Show)

-- | Structured lexical entry for verbs.
data VerbEntry = VerbEntry
  { veLemma    :: !Text
  , veSubjSort :: !OntoSort
  , veSubjAnim :: !AnimacyGrade
  , veValency  :: !VerbValency
  , veIsFault  :: !Bool
  }
  deriving stock (Eq, Show)

-- | Convert span-indexed CommonMark 'ProseSegment's directly into sentence
-- token streams paired with Grosz & Sidner (1986) discourse-segment boundaries
-- (zero intermediate string stripping and zero reverse coordinate mapping!).
tokenizeProseSegments :: [ProseSegment] -> [SegmentedSentence]
tokenizeProseSegments = concatMap segmentToSentences
  where
    segmentToSentences :: ProseSegment -> [SegmentedSentence]
    segmentToSentences ProseSegment { psegPieces } =
      let rawToks    = concatMap pieceToTokens psegPieces
          sents      = splitOnSentenceTerminators (fuseMultiwordExpressions rawToks)
          boundaries = SegmentStart : repeat SegmentContinuation
      in zipWith SegmentedSentence boundaries sents

    pieceToTokens :: ProsePiece -> [Token]
    pieceToTokens ProsePiece { ppSpan, ppKind, ppFocused, ppText } = case ppKind of
      ProseCode ->
        [ Token ppText (T.toCaseFold ppText) TokInlineCode ppFocused ppSpan ]
      ProseMath ->
        [ Token ppText (T.toCaseFold ppText) TokInlineMath ppFocused ppSpan ]
      ProseAtom ->
        [ Token ppText (T.toCaseFold ppText) TokProse ppFocused ppSpan ]
      ProseRef refKind ->
        [ Token ppText (T.toCaseFold ppText) (TokRef refKind) ppFocused ppSpan ]
      ProseText ->
        let Pos startLn startCol startOff = spanStart ppSpan
        in scanTokens (spanFile ppSpan) ppFocused startLn startCol startOff ppText

-- | Tokenize a raw Markdown snippet via the CommonMark tagless-final frontend.
tokenizeSentences :: FilePath -> Int -> Text -> Either MarkdownParseError [NonEmpty Token]
tokenizeSentences fp startLine rawBlock =
  map ssTokens <$> tokenizeSegmentedSentences fp startLine rawBlock

tokenizeSegmentedSentences :: FilePath -> Int -> Text -> Either MarkdownParseError [SegmentedSentence]
tokenizeSegmentedSentences fp startLine rawBlock = do
  let padded = T.replicate (max 0 (startLine - 1)) "\n" <> rawBlock
  pm <- parseCommonMarkDocument fp padded
  let segs = concatMap psecSegments (pmSections pm)
  Right (tokenizeProseSegments segs)

advancePos :: Pos -> Char -> Pos
advancePos Pos { posLine, posCol, posOffset } c
  | c == '\n' = Pos (posLine + 1) 1 (posOffset + 1)
  | otherwise = Pos posLine (posCol + 1) (posOffset + 1)

scanTokens :: FilePath -> Bool -> Int -> Int -> Int -> Text -> [Token]
scanTokens fp isFoc startLn startCol startOff =
  go (ScanReady (Pos startLn startCol startOff))
  where
    go :: ScannerState -> Text -> [Token]
    go st remTxt = case st of
      ScanReady curPos -> case T.uncons remTxt of
        Nothing -> []
        Just (c, rest)
          | c == '\n' || isSpace c ->
              go (ScanReady (advancePos curPos c)) rest
          | c `elem` [';', '!', '?', ',', '(', ')', ':'] ->
              let nextPos = advancePos curPos c
                  s       = T.singleton c
                  sp      = Span fp curPos nextPos
              in Token s s TokProse isFoc sp : go (ScanReady nextPos) rest
          | c == '.' && not (startsRelativePath rest) ->
              let nextPos = advancePos curPos '.'
                  sp      = Span fp curPos nextPos
              in Token "." "." TokProse isFoc sp : go (ScanReady nextPos) rest
          | c == '.' && startsRelativePath rest ->
              go (ScanWord curPos (advancePos curPos '.') ['.']) rest
          | c == 'O' && "(" `T.isPrefixOf` rest ->
              case tryScanComplexity curPos rest of
                Just (tok, nextPos, afterComp) ->
                  tok : go (ScanReady nextPos) afterComp
                Nothing ->
                  go (ScanWord curPos (advancePos curPos 'O') ['O']) rest
          | isWordChar c ->
              go (ScanWord curPos (advancePos curPos c) [c]) rest
          | otherwise ->
              let nextPos = advancePos curPos c
                  s       = T.singleton c
                  sp      = Span fp curPos nextPos
              in Token s (T.toCaseFold s) TokProse isFoc sp : go (ScanReady nextPos) rest

      ScanWord startPos curPos revAcc -> case T.uncons remTxt of
        Nothing ->
          [flushWord startPos curPos revAcc]
        Just (ch, afterCh)
          | isWordChar ch ->
              go (ScanWord startPos (advancePos curPos ch) (ch : revAcc)) afterCh
          | ch == '.' -> case T.uncons afterCh of
              Just nxtPair
                | isWordChar (fst nxtPair) ->
                    go (ScanWord startPos (advancePos curPos '.') ('.' : revAcc)) afterCh
                | otherwise ->
                    flushWord startPos curPos revAcc : go (ScanReady curPos) remTxt
              Nothing ->
                flushWord startPos curPos revAcc : go (ScanReady curPos) remTxt
          | otherwise ->
              flushWord startPos curPos revAcc : go (ScanReady curPos) remTxt

    flushWord :: Pos -> Pos -> String -> Token
    flushWord startPos endPos revAcc =
      let w  = T.pack (reverse revAcc)
          sp = Span fp startPos endPos
      in Token w (T.toCaseFold w) TokProse isFoc sp

    tryScanComplexity :: Pos -> Text -> Maybe (Token, Pos, Text)
    tryScanComplexity startPos restAfterO = case T.uncons restAfterO of
      Nothing -> Nothing
      Just (openCh, afterOpen)
        | openCh == '(' ->
            let afterO    = advancePos startPos 'O'
                afterOpenP = advancePos afterO '('
            in stepComp (CompScanning afterOpenP 1 "(O") afterOpen
        | otherwise -> Nothing
      where
        stepComp :: ComplexityScanState -> Text -> Maybe (Token, Pos, Text)
        stepComp (CompScanning curPos depth revAcc) remComp = case T.uncons remComp of
          Nothing -> Nothing
          Just (ch, afterCh)
            | ch == '\n' -> Nothing
            | ch == '(' ->
                stepComp (CompScanning (advancePos curPos ch) (depth + 1) (ch : revAcc)) afterCh
            | ch == ')' ->
                let nextPos = advancePos curPos ch
                    revAcc' = ch : revAcc
                in if depth <= 1
                     then
                       let full = T.pack (reverse revAcc')
                           sp   = Span fp startPos nextPos
                       in Just (Token full (T.toCaseFold full) TokProse isFoc sp, nextPos, afterCh)
                     else
                       stepComp (CompScanning nextPos (depth - 1) revAcc') afterCh
            | otherwise ->
                stepComp (CompScanning (advancePos curPos ch) depth (ch : revAcc)) afterCh

    startsRelativePath :: Text -> Bool
    startsRelativePath r =
      "/" `T.isPrefixOf` r || "\\" `T.isPrefixOf` r

    isWordChar ch =
      isAlphaNum ch || ch `elem` ['-', '_', '/', '\\', '\'', '<', '>', '%', '@', '+']

isProseToken :: Token -> Bool
isProseToken Token { tokKind } = case tokKind of
  TokProse      -> True
  TokInlineCode -> False
  TokInlineMath -> False
  TokRef {}     -> False

contractionMap :: Map Text (Text, Text)
contractionMap = Map.fromList
  [ ("don't",     ("do", "not"))
  , ("doesn't",   ("does", "not"))
  , ("didn't",    ("did", "not"))
  , ("won't",     ("will", "not"))
  , ("can't",     ("can", "not"))
  , ("cannot",    ("can", "not"))
  , ("isn't",     ("is", "not"))
  , ("aren't",    ("are", "not"))
  , ("wasn't",    ("was", "not"))
  , ("weren't",   ("were", "not"))
  , ("shouldn't", ("should", "not"))
  , ("mustn't",   ("must", "not"))
  , ("wouldn't",  ("would", "not"))
  , ("couldn't",  ("could", "not"))
  ]

expandContraction :: Text -> Maybe (Text, Text)
expandContraction w = Map.lookup w contractionMap

isNumericLiteral :: Text -> Bool
isNumericLiteral s =
  not (T.null s)
  && T.any isDigit s
  && T.all (\c -> isDigit c || c == '.') s
  && not ("." `T.isSuffixOf` s)

isNumericMeasureAtom :: Text -> Bool
isNumericMeasureAtom txt = case parseMeasureToken txt of
  Right (ParsedQuantitative {}) -> True
  Right (ParsedAsymptotic {})   -> False
  Left {}                       -> False

-- | Fuse contractions ("don't" -> "do" + "not") and multi-word quantificational
-- or discourse units ("< 10ms", "< 10 ms", "12 km", "500 MB/s", "for example", "known as").
-- Operates strictly over 'TokProse' tokens and never strips 'TokInlineCode'/'TokInlineMath'.
fuseMultiwordExpressions :: [Token] -> [Token]
fuseMultiwordExpressions = \case
  [] -> []
  -- Expand English negative contractions into Aux + "not"
  (t : ts)
    | isProseToken t
    , Just (auxBase, negSurf) <- expandContraction (tokLower t) ->
        let tAux = Token auxBase auxBase TokProse (tokFocused t) (tokSpan t)
            tNeg = Token negSurf "not" TokProse (tokFocused t) (tokSpan t)
        in tAux : tNeg : fuseMultiwordExpressions ts
  -- Fuse 3-token comparator + numeric + unit ("<" + "10" + "ms" -> "<10ms", ">" + "10" + "s" -> ">10s")
  (t1 : t2 : t3 : ts)
    | isProseToken t1
    , isProseToken t2
    , isProseToken t3
    , tokLower t1 `elem` ["<", "<=", ">", ">=", "~"]
    , isNumericLiteral (tokLower t2)
    , isStandaloneMeasureUnit (tokLower t3) ->
        let sp  = mergeSpan (tokSpan t1) (tokSpan t3)
            sf  = tokSurface t1 <> " " <> tokSurface t2 <> " " <> tokSurface t3
            foc = tokFocused t1 || tokFocused t2 || tokFocused t3
        in Token sf (T.toCaseFold sf) TokProse foc sp
             : fuseMultiwordExpressions ts
  -- Fuse comparator + numeric unit ("<" + "10ms" -> "< 10ms")
  (t1 : t2 : ts)
    | isProseToken t1
    , isProseToken t2
    , tokLower t1 `elem` ["<", "<=", ">", ">=", "~"]
    , isNumericLiteral (tokLower t2) || isNumericMeasureAtom (tokLower t2) ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> " " <> tokSurface t2
        in Token sf (T.toCaseFold sf) TokProse (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  -- Fuse numeric + unit ("10" + "ms" / "12" + "km" / "500" + "MB/s" / "64" + "bytes")
  (t1 : t2 : ts)
    | isProseToken t1
    , isProseToken t2
    , isNumericLiteral (tokLower t1)
    , isStandaloneMeasureUnit (tokLower t2) ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> " " <> tokSurface t2
        in Token sf (T.toCaseFold sf) TokProse (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  -- Fuse "for example" / "in particular" / "known as" / "other than"
  (t1 : t2 : ts)
    | isProseToken t1
    , isProseToken t2
    , (tokLower t1, tokLower t2) `elem`
        [ ("for", "example")
        , ("in", "particular")
        , ("known", "as")
        , ("other", "than")
        , ("bona", "fide")
        ] ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> " " <> tokSurface t2
        in Token sf (tokLower t1 <> " " <> tokLower t2) TokProse (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  (t : ts) -> t : fuseMultiwordExpressions ts

splitOnSentenceTerminators :: [Token] -> [NonEmpty Token]
splitOnSentenceTerminators = go ParenBalanced []
  where
    flushAcc :: [Token] -> [NonEmpty Token]
    flushAcc acc = case NE.nonEmpty (reverse acc) of
      Just sentNE -> [sentNE]
      Nothing     -> []

    go :: ParenState -> [Token] -> [Token] -> [NonEmpty Token]
    go ParenBalanced acc [] = flushAcc acc
    go (InsideParens _depth) acc [] = flushAcc acc
    go pState acc (t : ts)
      | not (isProseToken t) =
          go pState (t : acc) ts
      | tokSurface t == "(" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
              pState'  = case pState of
                ParenBalanced  -> InsideParens 1
                InsideParens d -> InsideParens (d + 1)
          in go pState' (commaTok : acc) ts
      | tokSurface t == ")" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
              pState'  = case pState of
                ParenBalanced  -> ParenBalanced
                InsideParens d -> if d <= 1 then ParenBalanced else InsideParens (d - 1)
          in go pState' (commaTok : acc) ts
      | tokSurface t == ":" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
          in go pState (commaTok : acc) ts
      | otherwise = case pState of
          InsideParens _depth
            | tokSurface t `elem` [".", ";", "!", "?"] ->
                -- Inside parenthetical citations/clauses (e.g. "(E000; E101; E201)" or "(Eisner 1996; Steedman 2000)"),
                -- never split into disjoint root sentences.
                let commaTok = t { tokSurface = ",", tokLower = "," }
                in go pState (commaTok : acc) ts
            | otherwise ->
                go pState (t : acc) ts
          ParenBalanced
            | tokSurface t == "." && isAbbreviationBefore acc ->
                -- Preserve abbreviations like `e.g.`, `i.e.`, `vs.`, `Ch.`, `Fig.`, `et al.`
                go ParenBalanced acc ts
            | tokSurface t `elem` [".", "!", "?", ";"] ->
                flushAcc acc <> go ParenBalanced [] ts
            | otherwise ->
                go ParenBalanced (t : acc) ts

    isAbbreviationBefore :: [Token] -> Bool
    isAbbreviationBefore acc = case listToMaybe acc of
      Nothing   -> False
      Just prev ->
        isProseToken prev
        && tokLower prev `elem`
             [ "e.g", "i.e", "vs", "al", "ch", "sec", "fig", "pp", "vol", "no", "cf", "approx" ]

-- | Assign one or more lexical CCG supertags ('Deriv' with 'RLex') to each token
-- in a sentence under static repository signature \Gamma.
supertagSentence :: SymbolTable -> [Token] -> [[Deriv]]
supertagSentence = supertagSentenceWith emptyLexiconPolicy

-- | Policy-aware variant of 'supertagSentence' honoring `[lexicon]`
-- allowlists and denylists from `strict.toml`.
supertagSentenceWith :: LexiconPolicy -> SymbolTable -> [Token] -> [[Deriv]]
supertagSentenceWith lexPol symTbl = map (supertagTokenWith lexPol symTbl)

supertagTokenWith :: LexiconPolicy -> SymbolTable -> Token -> [Deriv]
supertagTokenWith lexPol symTbl Token { tokSurface, tokLower, tokKind, tokFocused, tokSpan } =
  case tokKind of
    -- Inline backtick code spans (post-Quine/Potts quotation pass):
    --   * Found in \Gamma_{ext}  -> Grounded sid (can witness Fault if symSort == Fault)
    --   * Expr / env / operational literal -> StdPrimitive
    --   * Other well-formed object-language mention -> AutonymousCode (\ulcorner s \urcorner)
    TokInlineCode ->
      let (st, sSort, wit) = classifyInlineCode symTbl tokSurface tokLower tokSpan
          ent = EntityRef
            { entHeadLemma = tokSurface
            , entSurface   = tokSurface
            , entStatus    = st
            , entSort      = sSort
            , entRole      = RoleSubj
            , entMods      = []
            , entFocus     = focMark
            , entSpan      = tokSpan
            }
          nom = NomSem
            { nsHeadLemma = tokSurface
            , nsSurface   = tokSurface
            , nsStatus    = st
            , nsSort      = sSort
            , nsMods      = []
            , nsFocus     = focMark
            , nsAttaches  = []
            , nsPrecond   = False
            , nsBareNP    = True
            , nsIsCode    = True
            }
      in [ lexDeriv (CatNP sSort) (SemNP ent False []) wit
         , lexDeriv (CatN sSort) (SemNom nom) wit
         ]

    -- Inline TeX Math ("$O(n \\log n)$", "$< 5\\text{ms}$")
    TokInlineMath -> case parseMathMeasure tokSurface of
      Right pm -> measureSupertagsFrom pm
      Left {}  -> nonMeasureMathSupertags

    -- LaTeX Citations, Cross-References, and Nominal Macro Atoms
    TokRef refKind -> case refKind of
      RefParentheticalCite ->
        let modSem = plainMod tokLower Intersective TopSort AnimInanimatePassive Nothing False Nothing
            ent = EntityRef
              { entHeadLemma = "citation"
              , entSurface   = tokSurface
              , entStatus    = StdPrimitive tokSurface
              , entSort      = Data
              , entRole      = RoleObj
              , entMods      = []
              , entFocus     = focMark
              , entSpan      = tokSpan
              }
        in [ lexDeriv (Slash Bwd (plainSlash TopSort) vpCat vpCat) (SemMod modSem) emptyBag
           , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod modSem) emptyBag
           , lexDeriv (CatNP Data) (SemNP ent False []) emptyBag
           ]
      RefTextualCite ->
        nominalRefSupertags (StdPrimitive tokSurface) Agent emptyBag
      RefCrossRef ->
        nominalRefSupertags (StdPrimitive tokSurface) Data emptyBag
      RefNominalMacro ->
        let (st, sSort, wit) = case lookupCaseExactSymbol tokSurface symTbl of
              Just entry ->
                let sid = symId entry
                    srt = symSort entry
                    w   = if srt == Fault then emitWitness (WConcreteSymbol sid LocusClauseEvent tokSpan) else emptyBag
                in (Grounded sid, srt, w)
              Nothing ->
                case lookupExactSymbol tokSurface symTbl of
                  Just entry ->
                    let sid = symId entry
                        srt = symSort entry
                        w   = if srt == Fault then emitWitness (WConcreteSymbol sid LocusClauseEvent tokSpan) else emptyBag
                    in (Grounded sid, srt, w)
                  Nothing ->
                    (StdPrimitive tokSurface, Artifact, emptyBag)
        in nominalRefSupertags st sSort wit

    -- Surface Prose Tokens
    TokProse
      -- 1. Punctuation
      | tokLower == "," ->
          [ lexDeriv CatComma SemPunct emptyBag ]

      -- 2. Complexity / Quantitative Measure ("O(1)", "<10ms", "12km", "500 MB/s", "3 retries", "404")
      | Right pm <- parseMeasureToken tokSurface ->
          measureSupertagsFrom pm

      -- 3. Alias Binding Markers ("hereafter", "called", "termed", "known as")
      | tokLower `elem` ["hereafter", "called", "termed", "known as", "named"] ->
          [ lexDeriv CatAliasMarker SemAliasBind emptyBag ]

      -- 4. Closed-class Determiners & Demonstratives
      | tokLower `elem` ["the", "a", "an", "each", "every", "any", "all", "its", "their", "our", "your"] ->
          [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                     (SemDet tokLower (Just PolPos) Nothing)
                     emptyBag
          ]
      | tokLower == "no" ->
          [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                     (SemDet "no" (Just PolNeg) Nothing)
                     emptyBag
          ]
      -- Ambiguous Bare vs Determiner Demonstratives ("this", "that", "these", "those")
      -- King (2001): complex demonstrative `this N` is sortally restricted (NP/N),
      -- whereas bare `this` is discourse-deictic NP[Deictic (BareDemonstrative)].
      | tokLower `elem` ["this", "that", "these", "those"] ->
          let bareEnt = EntityRef
                { entHeadLemma = tokLower
                , entSurface   = tokSurface
                , entStatus    = Deictic (BareDemonstrative tokLower)
                , entSort      = TopSort
                , entRole      = RoleSubj
                , entMods      = []
                , entFocus     = focMark
                , entSpan      = tokSpan
                }
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                        (SemDet tokLower (Just PolPos) (Just (DetDemonstrative tokLower)))
                        emptyBag
             , lexDeriv (CatNP TopSort) (SemNP bareEnt False []) emptyBag
             ]

      -- 5. Pronouns, Discourse Participants & Expletive "there"
      | tokLower `elem` ["it", "they", "them"] ->
          let ent = EntityRef
                { entHeadLemma = tokLower
                , entSurface   = tokSurface
                , entStatus    = Deictic (PersonalAnaphor tokLower)
                , entSort      = TopSort
                , entRole      = RoleSubj
                , entMods      = []
                , entFocus     = focMark
                , entSpan      = tokSpan
                }
          in [ lexDeriv (CatNP TopSort) (SemNP ent False []) emptyBag ]
      | tokLower `elem` ["i", "we", "you"] ->
          let ent = EntityRef
                { entHeadLemma = tokLower
                , entSurface   = tokSurface
                , entStatus    = Deictic (DiscourseParticipant tokLower)
                , entSort      = Agent
                , entRole      = RoleSubj
                , entMods      = []
                , entFocus     = focMark
                , entSpan      = tokSpan
                }
          in [ lexDeriv (CatNP Agent) (SemNP ent False []) emptyBag ]
      | tokLower == "there" ->
          let ent = EntityRef
                { entHeadLemma = "there"
                , entSurface   = tokSurface
                , entStatus    = StdPrimitive "there"
                , entSort      = TopSort
                , entRole      = RoleSubj
                , entMods      = []
                , entFocus     = focMark
                , entSpan      = tokSpan
                }
          in [ lexDeriv (CatNP TopSort) (SemNP ent False []) emptyBag ]

      -- 6. Conditional Subordinators & Discourse Connectives
      | tokLower `elem` ["if", "when", "whenever"] ->
          [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Fwd (plainSlash TopSort) CatS CatS) CatS)
                     (SemCondSub False)
                     emptyBag
          , lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                     (SemCondSub False)
                     emptyBag
          ]
      | tokLower == "unless" ->
          [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Fwd (plainSlash TopSort) CatS CatS) CatS)
                     (SemCondSub True)
                     emptyBag
          , lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                     (SemCondSub True)
                     emptyBag
          ]
      | Just rel <- lookupDiscourseAdv tokLower ->
          let m = plainMod tokLower Intersective TopSort AnimInanimatePassive Nothing False Nothing
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) CatS CatS) (SemDiscourseMod rel) emptyBag ]
             <> [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag
                | tokLower `elem` ["also", "then", "instead"]
                ]
             <> [ lexDeriv (Slash Bwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag
                | tokLower `elem` ["also", "then", "instead"]
                ]
      | Just rel <- lookupCoordinator tokLower ->
          [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                     (SemCoordConj rel)
                     emptyBag
          ]

      -- 7. Auxiliaries, Modals, Copulas, and Negation
      | tokLower `elem` ["not", "never"] ->
          let m = plainMod tokLower Intersective TopSort AnimInanimatePassive (Just PolNeg) False Nothing
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag ]

      | tokLower `elem` ["will", "can", "could", "must", "should", "may", "might", "would", "shall"] ->
          let m = plainMod tokLower Intersective TopSort AnimInanimatePassive Nothing False Nothing
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag ]

      -- "do" / "does" / "did": BOTH auxiliary (VP/VP) AND light main verb ((S\NP)/NP)!
      -- Handles BOTH `"I do this."` (main verb!) and `"I do not do this."` / `"It does not accept XML."` (auxiliary!)
      | tokLower `elem` ["do", "does", "did"] ->
          let auxMod = plainMod "do" Intersective TopSort AnimInanimatePassive Nothing False Nothing
              mainVp = VPSem
                { vpPredLemma     = "do"
                , vpPredSurface   = tokSurface
                , vpPredSpan      = tokSpan
                , vpSubjReqSort   = Agent
                , vpSubjReqAnim   = AnimTeleoAutomaton
                , vpAdvAnimOrigin = Nothing
                , vpObjReqSort    = TopSort
                , vpTheme         = Nothing
                , vpObliques      = []
                , vpAttaches      = []
                , vpPolarity      = PolPos
                , vpIsFaultVerb   = False
                , vpIsSpecific    = False
                , vpIsCopula      = False
                , vpDomains       = Set.singleton "do"
                }
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod auxMod) emptyBag
             , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat (CatNP TopSort)) (SemTrans mainVp) emptyBag
             ]

      -- Copula "is" / "are" / "be" / "was" / "were":
      -- Takes either predicative NP ("there will be an error", "`X` is `Y`") or predicative Adj ("the router is stateless")!
      | tokLower `elem` ["is", "are", "be", "was", "were"] ->
          let copNP = VPSem
                { vpPredLemma     = "be"
                , vpPredSurface   = tokSurface
                , vpPredSpan      = tokSpan
                , vpSubjReqSort   = TopSort
                , vpSubjReqAnim   = AnimInanimatePassive
                , vpAdvAnimOrigin = Nothing
                , vpObjReqSort    = TopSort
                , vpTheme         = Nothing
                , vpObliques      = []
                , vpAttaches      = []
                , vpPolarity      = PolPos
                , vpIsFaultVerb   = False
                , vpIsSpecific    = False
                , vpIsCopula      = True
                , vpDomains       = Set.singleton "be"
                }
              adjCat = Slash Fwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)
              beMod  = plainMod "be" Intersective TopSort AnimInanimatePassive Nothing False Nothing
          in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat (CatNP TopSort)) (SemTrans copNP) emptyBag
             , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat adjCat) (SemCopulaAdj PolPos) emptyBag
             -- Passive auxiliary ("is rejected")
             , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod beMod) emptyBag
             ]

      -- 8. Prepositions (Controlled V-vs-N Attachment Supertags!)
      | Just prepSpecs <- lookupPreposition tokLower ->
          [ lexDeriv cat sem emptyBag | (cat, sem) <- prepSpecs ]

      -- 9. Lexical Modifiers (Evaluative vs SubsectiveGradable vs Veridical vs Intersective + TCL Animacy!)
      | Just AdjEntry { adjMode, adjReqSort, adjReqAnim, adjIsPrecond } <- lookupAdjectiveWith lexPol tokLower ->
          let foilWit = case adjMode of
                PrivativeFoil       -> Just (WPrivativeFoil tokSurface tokSpan)
                Intersective        -> Nothing
                SubsectiveGradable  -> Nothing
                EvaluativeSpeaker   -> Nothing
                VeridicalModifier {} -> Nothing
                EvidentialQuant     -> Nothing
              foilBag = maybe emptyBag emitWitness foilWit
              m       = plainMod tokLower adjMode adjReqSort adjReqAnim Nothing adjIsPrecond foilWit
              adjDrv  = lexDeriv (Slash Fwd (SlashMeta adjMode adjReqSort) (CatN adjReqSort) (CatN adjReqSort)) (SemMod m) foilBag
              -- Dual-category technical noun/adjective ("binary", plus privative foil nouns "mock", "stub", "dummy", "fake", "placeholder", "sandbox")
              dualNom =
                [ d
                | tokLower `elem` ["binary", "mock", "stub", "dummy", "fake", "placeholder", "sandbox"]
                , d <- openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
                ]
          in adjDrv : dualNom

      | Just AdvEntry { advMode, advReqSort, advReqAnim } <- lookupAdverbWith lexPol tokLower ->
          let m      = plainMod tokLower advMode advReqSort advReqAnim Nothing False Nothing
              adjCat = Slash Fwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)
              verumExtras = case advMode of
                VeridicalModifier VeridicalVerum ->
                  [ lexDeriv (Slash Fwd (SlashMeta advMode advReqSort) adjCat adjCat) (SemMod m) emptyBag
                  , lexDeriv (Slash Fwd (SlashMeta advMode advReqSort) CatS CatS) (SemMod m) emptyBag
                  ]
                VeridicalModifier VeridicalTrouser -> []
                Intersective       -> []
                SubsectiveGradable -> []
                EvaluativeSpeaker  -> []
                EvidentialQuant    -> []
                PrivativeFoil      -> []
          in [ lexDeriv (Slash Fwd (SlashMeta advMode advReqSort) vpCat vpCat) (SemMod m) emptyBag
             , lexDeriv (Slash Bwd (SlashMeta advMode advReqSort) vpCat vpCat) (SemMod m) emptyBag
             ]
             <> verumExtras

      -- 10. Known Verbs (Transitive / Intransitive frames with selectional sorts & TCL animacy)
      | Just vEntries <- lookupVerbFramesWith lexPol tokLower tokSurface focMark tokSpan ->
          let nounFallback =
                [ d
                | tokLower `elem` dualNounVerbs
                , d <- openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
                ]
          in [ lexDeriv cat sem emptyBag | (cat, sem) <- vEntries ] <> nounFallback

      -- 11. Open-class Morphological & Repository-Grounded Resolution
      | otherwise -> openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
  where
    focMark :: FocusMark
    focMark = if tokFocused then RoothFocused else Unfocused

    plainMod :: Text -> CollocMode -> OntoSort -> AnimacyGrade -> Maybe Polarity -> Bool -> Maybe Witness -> ModSem
    plainMod lemma mode reqSort reqAnim mPol isPrecond mWit = ModSem
      { msLemma      = lemma
      , msSurface    = tokSurface
      , msMode       = mode
      , msReqSort    = reqSort
      , msReqAnim    = reqAnim
      , msPolarity   = mPol
      , msPrecondAdj = isPrecond
      , msWitness    = mWit
      , msOblique    = Nothing
      , msAttaches   = []
      }

    measureSupertagsFrom :: ParsedMeasure -> [Deriv]
    measureSupertagsFrom pm =
      let wit = case pm of
            ParsedQuantitative spec -> WQuantitative spec LocusClauseEvent tokSurface tokSpan
            ParsedAsymptotic aSpec  -> WAsymptotic aSpec LocusClauseEvent tokSurface tokSpan
          bag    = emitWitness wit
          modSem = plainMod tokLower EvidentialQuant TopSort AnimInanimatePassive Nothing False (Just wit)
          ent = EntityRef
            { entHeadLemma = tokLower
            , entSurface   = tokSurface
            , entStatus    = StdPrimitive tokSurface
            , entSort      = Metric
            , entRole      = RoleObj
            , entMods      = []
            , entFocus     = focMark
            , entSpan      = tokSpan
            }
      in [ lexDeriv (Slash Bwd (SlashMeta EvidentialQuant TopSort) vpCat vpCat) (SemMod modSem) bag
         , lexDeriv (Slash Fwd (SlashMeta EvidentialQuant TopSort) (CatN TopSort) (CatN TopSort)) (SemMod modSem) bag
         , lexDeriv (CatNP Metric) (SemNP ent False []) bag
         ]

    nonMeasureMathSupertags :: [Deriv]
    nonMeasureMathSupertags =
      let modSem = plainMod tokLower Intersective TopSort AnimInanimatePassive Nothing False Nothing
          ent = EntityRef
            { entHeadLemma = tokLower
            , entSurface   = tokSurface
            , entStatus    = StdPrimitive tokSurface
            , entSort      = Abstract
            , entRole      = RoleObj
            , entMods      = []
            , entFocus     = focMark
            , entSpan      = tokSpan
            }
      in [ lexDeriv (Slash Bwd (plainSlash TopSort) vpCat vpCat) (SemMod modSem) emptyBag
         , lexDeriv (Slash Fwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)) (SemMod modSem) emptyBag
         , lexDeriv (CatNP Abstract) (SemNP ent False []) emptyBag
         ]

    nominalRefSupertags :: RefStatus -> OntoSort -> CoeffectBag -> [Deriv]
    nominalRefSupertags st sSort wit =
      let ent = EntityRef
            { entHeadLemma = tokSurface
            , entSurface   = tokSurface
            , entStatus    = st
            , entSort      = sSort
            , entRole      = RoleSubj
            , entMods      = []
            , entFocus     = focMark
            , entSpan      = tokSpan
            }
          nom = NomSem
            { nsHeadLemma = tokSurface
            , nsSurface   = tokSurface
            , nsStatus    = st
            , nsSort      = sSort
            , nsMods      = []
            , nsFocus     = focMark
            , nsAttaches  = []
            , nsPrecond   = False
            , nsBareNP    = True
            , nsIsCode    = True
            }
      in [ lexDeriv (CatNP sSort) (SemNP ent False []) wit
         , lexDeriv (CatN sSort) (SemNom nom) wit
         ]

    lexDeriv :: Cat -> SemVal -> CoeffectBag -> Deriv
    lexDeriv cat sem bag = Deriv
      { drvCat     = cat
      , drvSem     = sem
      , drvRule    = RLex
      , drvSpan    = tokSpan
      , drvSurface = tokSurface
      , drvEffects = bag
      }

discourseAdvMap :: Map Text RhetoricalRel
discourseAdvMap = Map.fromList
  [ ("however",       RContrast)
  , ("conversely",    RContrast)
  , ("instead",       RContrast)
  , ("nevertheless",  RConcession)
  , ("nonetheless",   RConcession)
  , ("therefore",     RCauseResult)
  , ("thus",          RCauseResult)
  , ("consequently",  RCauseResult)
  , ("specifically",  RElaboration)
  , ("namely",        RElaboration)
  , ("for example",   RElaboration)
  , ("in particular", RElaboration)
  , ("furthermore",   RContinuation)
  , ("moreover",      RContinuation)
  , ("additionally",  RContinuation)
  , ("also",          RContinuation)
  , ("then",          RContinuation)
  ]

lookupDiscourseAdv :: Text -> Maybe RhetoricalRel
lookupDiscourseAdv w = Map.lookup w discourseAdvMap

coordinatorMap :: Map Text RhetoricalRel
coordinatorMap = Map.fromList
  [ ("and",      RContinuation)
  , ("but",      RContrast)
  , ("yet",      RContrast)
  , ("whereas",  RContrast)
  , ("while",    RContrast)
  , ("although", RConcession)
  , ("though",   RConcession)
  , ("because",  RCauseResult)
  , ("since",    RCauseResult)
  , ("except",   RException)
  ]

lookupCoordinator :: Text -> Maybe RhetoricalRel
lookupCoordinator w = Map.lookup w coordinatorMap

prepositionMap :: Map Text [(Cat, SemVal)]
prepositionMap = Map.fromList $
  -- Mechanistic / Instrumental prepositions (VP-attaching, supply WMechanistic witness!)
  [ ( p
    , [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
        , SemPrep p Intersective TopSort True
        )
      ]
    )
  | p <- ["by", "via", "using", "through"]
  ]
  <>
  -- Temporal / Quantitative bound prepositions (VP-attaching, supply EvidentialQuant!)
  [ ( p
    , [ ( Slash Fwd (SlashMeta EvidentialQuant TopSort) (Slash Bwd (SlashMeta EvidentialQuant TopSort) vpCat vpCat) (CatNP TopSort)
        , SemPrep p EvidentialQuant TopSort False
        )
      ]
    )
  | p <- ["within", "under", "in"]
  ]
  <>
  -- Purely Adnominal prepositions ("of")
  [ ( "of"
    , [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)) (CatNP TopSort)
        , SemPrep "of" Intersective TopSort False
        )
      ]
    )
  ]
  <>
  [ ( p
    , [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
        , SemPrep p Intersective TopSort False
        )
      ]
    )
  | p <- ["to", "into", "against"]
  ]
  <>
  -- Classic V-vs-N Attachment Ambiguity Prepositions ("with", "for", "from", "on")!
  -- Generates BOTH VP-adjunct and N-adjunct supertags so genuine attachment ambiguity is caught!
  [ ( p
    , [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
        , SemPrep p Intersective TopSort (p == "with")
        )
      , ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)) (CatNP TopSort)
        , SemPrep p Intersective TopSort False
        )
      ]
    )
  | p <- ["with", "for", "from", "on", "without", "other than"]
  ]
  <>
  -- Contrastive prepositions ("unlike": sentence-initial `Unlike a mock token, S` or VP-adjunct `VP unlike NP`)
  [ ( "unlike"
    , [ ( Slash Fwd (plainSlash TopSort) (Slash Fwd (plainSlash TopSort) CatS CatS) (CatNP TopSort)
        , SemPrep "unlike" Intersective TopSort False
        )
      , ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
        , SemPrep "unlike" Intersective TopSort False
        )
      ]
    )
  ]

lookupPreposition :: Text -> Maybe [(Cat, SemVal)]
lookupPreposition w = Map.lookup w prepositionMap

-- | Policy-aware adjective lookup honoring `[lexicon]` allow/deny modifiers.
lookupAdjectiveWith :: LexiconPolicy -> Text -> Maybe AdjEntry
lookupAdjectiveWith LexiconPolicy { lpAllowModifiers, lpDenyEvaluatives, lpDenyVeridicals } w =
  let mBase = lookupAdjective w
      isJustAdj = case mBase of
        Just {} -> True
        Nothing -> False
  in if (isJustAdj || not ("ly" `T.isSuffixOf` w)) && Set.member w lpAllowModifiers
       then Just (AdjEntry Intersective TopSort AnimInanimatePassive False)
       else if (isJustAdj || not ("ly" `T.isSuffixOf` w)) && Set.member w lpDenyVeridicals
         then Just (AdjEntry (VeridicalModifier VeridicalTrouser) TopSort AnimInanimatePassive False)
         else if (isJustAdj || not ("ly" `T.isSuffixOf` w)) && Set.member w lpDenyEvaluatives
           then Just (AdjEntry EvaluativeSpeaker TopSort AnimInanimatePassive False)
           else mBase

adjectiveMap :: Map Text AdjEntry
adjectiveMap = Map.fromList $
  -- 0. Anthropomorphic / Psychological / Somatic Adjectives (TCL AnimSentient / AnimSomatic!)
  [ (w, AdjEntry Intersective TopSort AnimSentient False)
  | w <-
      [ "smart", "intelligent", "clever", "aware", "conscious", "eager"
      , "happy", "friendly", "polite", "confused", "reluctant", "willing"
      , "dumb", "opinionated", "curious", "obedient"
      ]
  ]
  <>
  [ (w, AdjEntry Intersective TopSort AnimSomatic False)
  | w <- ["lazy", "alive", "dead", "hungry", "healthy", "orphan", "zombie"]
  ]
  <>
  -- 1. Speaker-oriented Evaluative / Promotional Slop (Mode = EvaluativeSpeaker)
  [ (w, AdjEntry EvaluativeSpeaker TopSort AnimInanimatePassive False)
  | w <-
      [ "robust", "seamless", "clean", "elegant", "graceful", "comprehensive"
      , "modern", "intuitive", "flexible", "powerful", "streamlined", "holistic"
      , "cutting-edge", "effortless", "reliable", "resilient", "sophisticated"
      , "ergonomic", "world-class", "battle-tested", "first-class", "rich"
      ]
  ]
  <>
  -- 1b. Veridical / Trouser-Word Authenticity Modifiers (Austin 1962, Partee 2010, Del Pinal 2015)
  [ (w, AdjEntry (VeridicalModifier VeridicalTrouser) TopSort AnimInanimatePassive False)
  | w <-
      [ "real", "actual", "genuine", "authentic", "legitimate"
      , "bona fide", "real-world"
      ]
  ]
  <>
  -- 1c. Privative / Simulated Contrast Foils (license VeridicalTrouser modifiers in sentence!)
  [ (w, AdjEntry PrivativeFoil TopSort AnimInanimatePassive False)
  | w <-
      [ "mock", "fake", "stub", "dummy", "simulated", "synthetic"
      , "virtual", "emulated", "counterfeit", "in-memory", "dry-run"
      , "placeholder", "sandbox"
      ]
  ]
  <>
  -- 2. Subsective Relative-Gradable Modifiers (Mode = SubsectiveGradable, Kennedy 2007)
  [ (w, AdjEntry SubsectiveGradable TopSort AnimInanimatePassive False)
  | w <-
      [ "fast", "quick", "rapid", "lightweight", "compact", "tiny", "small"
      , "large", "heavy", "scalable", "efficient", "low-latency", "high-throughput"
      , "minimal", "short", "long", "brief"
      ]
  ]
  <>
  -- 3. Precondition-Violation Intersective Adjectives (trigger InfoPrecondViolation!)
  [ (w, AdjEntry Intersective Data AnimInanimatePassive True)
  | w <-
      [ "nonexistent", "non-existent", "invalid", "malformed", "missing"
      , "unknown", "unrecognized", "unauthenticated", "null", "out-of-bounds"
      ]
  ]
  <>
  [ ("empty", AdjEntry Intersective Artifact AnimInanimatePassive True) ]
  <>
  -- 4. Strictly Sort-Restricted Technical Intersective Adjectives (test T-Subsort!)
  [ ("asynchronous",  AdjEntry Intersective Eventuality AnimInanimatePassive False)
  , ("async",         AdjEntry Intersective Eventuality AnimInanimatePassive False)
  , ("synchronous",   AdjEntry Intersective Eventuality AnimInanimatePassive False)
  , ("immutable",     AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("mutable",       AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("stateless",     AdjEntry Intersective Component   AnimInanimatePassive False)
  , ("stateful",      AdjEntry Intersective Component   AnimInanimatePassive False)
  , ("idempotent",    AdjEntry Intersective Process     AnimInanimatePassive False)
  , ("utf-8",         AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("binary",        AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("static",        AdjEntry Intersective Artifact    AnimInanimatePassive False)
  , ("deterministic", AdjEntry Intersective Artifact    AnimInanimatePassive False)
  , ("atomic",        AdjEntry Intersective Process     AnimInanimatePassive False)
  , ("typed",         AdjEntry Intersective Artifact    AnimInanimatePassive False)
  , ("valid",         AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("optional",      AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("strict",        AdjEntry Intersective TopSort     AnimInanimatePassive False)
  , ("internal",      AdjEntry Intersective Component   AnimInanimatePassive False)
  , ("external",      AdjEntry Intersective Component   AnimInanimatePassive False)
  , ("incoming",      AdjEntry Intersective Data        AnimInanimatePassive False)
  , ("receiving",     AdjEntry Intersective Component   AnimInanimatePassive False)
  ]
  <>
  [ (w, AdjEntry Intersective TopSort AnimInanimatePassive False)
  | w <-
      [ "exogenous", "endogenous", "syntactic", "semantic", "pragmatic"
      , "discourse", "lexical", "formal", "technical", "inline", "bare"
      , "complex", "contrastive", "verified", "grounded", "configured"
      , "weighted", "statistical", "heuristic", "active", "analytical"
      , "monolithic", "monotonic", "quantitative", "mechanistic", "primary"
      , "academic", "bibliographic", "closed-world", "real-time"
      ]
  ]

-- | Lexical adjective classification.
lookupAdjective :: Text -> Maybe AdjEntry
lookupAdjective w = Map.lookup w adjectiveMap

explicitAdverbMap :: Map Text AdvEntry
explicitAdverbMap = Map.fromList $
  -- Subject-oriented psychological / volitional adverbs (percolate \pi_{subj} = AnimSentient!)
  [ (w, AdvEntry Intersective TopSort AnimSentient)
  | w <-
      [ "eagerly", "happily", "willingly", "reluctantly", "blindly"
      , "cleverly", "politely", "smartly", "carefully", "consciously", "knowingly"
      ]
  ]
  <>
  [ (w, AdvEntry EvaluativeSpeaker TopSort AnimInanimatePassive)
  | w <-
      [ "gracefully", "seamlessly", "cleanly", "elegantly", "effortlessly"
      , "properly", "smoothly", "robustly", "neatly", "reliably", "effectively"
      , "transparently", "intuitively", "naturally", "simply", "easily"
      ]
  ]
  <>
  -- Epistemic conversational certainty / VERUM adverbs (Romero & Han 2004)
  [ (w, AdvEntry (VeridicalModifier VeridicalVerum) TopSort AnimInanimatePassive)
  | w <-
      [ "really", "actually", "genuinely", "truly", "literally"
      , "authentically", "legitimately", "undeniably", "unquestionably"
      ]
  ]
  <>
  [ (w, AdvEntry SubsectiveGradable TopSort AnimInanimatePassive)
  | w <- ["quickly", "rapidly", "efficiently", "compactly", "lightly"]
  ]
  <>
  [ (w, AdvEntry Intersective TopSort AnimInanimatePassive)
  | w <-
      [ "synchronously", "asynchronously", "atomically", "deterministically"
      , "statically", "strictly", "recursively", "incrementally", "directly"
      , "optionally", "automatically", "manually", "locally", "globally"
      , "explicitly", "implicitly", "independently", "first", "only", "already"
      , "exclusively", "compositionally", "monotonically", "dynamically"
      , "lexically", "syntactically", "semantically", "pragmatically", "formally"
      , "typographically", "orthographically", "externally", "internally"
      ]
  ]

lookupAdverbWith :: LexiconPolicy -> Text -> Maybe AdvEntry
lookupAdverbWith lp@LexiconPolicy { lpAllowModifiers, lpDenyEvaluatives, lpDenyVeridicals } w
  | Set.member w lpAllowModifiers =
      Just (AdvEntry Intersective TopSort AnimInanimatePassive)
  | Set.member w lpDenyVeridicals =
      Just (AdvEntry (VeridicalModifier VeridicalVerum) TopSort AnimInanimatePassive)
  | Set.member w lpDenyEvaluatives =
      Just (AdvEntry EvaluativeSpeaker TopSort AnimInanimatePassive)
  | "ly" `T.isSuffixOf` w && T.length w > 4 =
      let stem = T.dropEnd 2 w
      in if Set.member stem lpAllowModifiers
           then Just (AdvEntry Intersective TopSort AnimInanimatePassive)
           else if Set.member stem lpDenyVeridicals
             then Just (AdvEntry (VeridicalModifier VeridicalVerum) TopSort AnimInanimatePassive)
             else if Set.member stem lpDenyEvaluatives
               then Just (AdvEntry EvaluativeSpeaker TopSort AnimInanimatePassive)
               else case Map.lookup w explicitAdverbMap of
                 Just entry -> Just entry
                 Nothing -> case lookupAdjectiveWith lp stem of
                   Just AdjEntry { adjMode, adjReqAnim } ->
                     let derivedMode = case adjMode of
                           VeridicalModifier VeridicalTrouser -> VeridicalModifier VeridicalVerum
                           VeridicalModifier VeridicalVerum   -> VeridicalModifier VeridicalVerum
                           Intersective                       -> Intersective
                           SubsectiveGradable                 -> SubsectiveGradable
                           EvaluativeSpeaker                  -> EvaluativeSpeaker
                           EvidentialQuant                    -> EvidentialQuant
                           PrivativeFoil                      -> PrivativeFoil
                     in Just (AdvEntry derivedMode TopSort adjReqAnim)
                   Nothing ->
                     Just (AdvEntry EvaluativeSpeaker TopSort AnimInanimatePassive)
  | otherwise = Map.lookup w explicitAdverbMap

lookupAdverb :: Text -> Maybe AdvEntry
lookupAdverb = lookupAdverbWith emptyLexiconPolicy

lookupVerbFramesWith :: LexiconPolicy -> Text -> Text -> FocusMark -> Span -> Maybe [(Cat, SemVal)]
lookupVerbFramesWith lexPol low surf focMark sp =
  case lookupVerbEntryWith lexPol (lemmatizeVerb low) of
    Just VerbEntry { veLemma, veSubjSort, veSubjAnim, veValency, veIsFault } ->
      let (objSort, isTr, isIntr) = case veValency of
            ValTransitive s     -> (s, True, False)
            ValIntransitive     -> (TopSort, False, True)
            ValAmbitransitive s -> (s, True, True)
          baseVP = VPSem
            { vpPredLemma     = veLemma
            , vpPredSurface   = surf
            , vpPredSpan      = sp
            , vpSubjReqSort   = veSubjSort
            , vpSubjReqAnim   = veSubjAnim
            , vpAdvAnimOrigin = Nothing
            , vpObjReqSort    = objSort
            , vpTheme         = Nothing
            , vpObliques      = []
            , vpAttaches      = []
            , vpPolarity      = PolPos
            , vpIsFaultVerb   = veIsFault
            , vpIsSpecific    = False
            , vpIsCopula      = False
            , vpDomains       = Set.singleton veLemma
            }
          isGerundForm = "ing" `T.isSuffixOf` low && T.length low > 5
          -- Participial `-ing` tokens project as gerund Process nominals rather than
          -- bare finite VPs so comma-participial modifiers ("..., rejecting empty signatures")
          -- do not falsely capture preceding nominals as subjects.
          trEntry =
            [ (Slash Fwd (plainSlash objSort) vpCat (CatNP objSort), SemTrans baseVP)
            | isTr && not isGerundForm
            ]
          intrEntry =
            [ (vpCat, SemVP baseVP)
            | isIntr && not isGerundForm
            ]
          gerundEnt = EntityRef
            { entHeadLemma = veLemma
            , entSurface   = surf
            , entStatus    = StdPrimitive veLemma
            , entSort      = Process
            , entRole      = RoleObj
            , entMods      = []
            , entFocus     = focMark
            , entSpan      = sp
            }
          gerundEntries
            | isGerundForm =
                [ (Slash Fwd (plainSlash objSort) (CatNP Process) (CatNP objSort), SemGerund veLemma)
                | isTr
                ]
                <> [ (CatNP Process, SemNP gerundEnt False []) ]
            | otherwise = []
      in Just (trEntry <> intrEntry <> gerundEntries)
    Nothing -> Nothing

lookupVerbEntryWith :: LexiconPolicy -> Text -> Maybe VerbEntry
lookupVerbEntryWith LexiconPolicy { lpDenyAnthropomorphicVerbs } lemma
  | Set.member lemma lpDenyAnthropomorphicVerbs =
      Just (VerbEntry lemma TopSort AnimSentient (ValAmbitransitive TopSort) False)
  | otherwise = lookupVerbEntry lemma

-- | Subcategorization & TCL Animacy Presupposition Lexicon.
dualNounVerbs :: [Text]
dualNounVerbs =
  [ "check", "checks", "rule", "rules", "route", "routes", "run", "runs"
  , "build", "builds", "update", "updates", "handle", "handles"
  , "witness", "witnesses", "support", "supports", "return", "returns"
  , "patch", "patches", "report", "reports", "limit", "limits"
  , "guard", "guards", "lock", "locks", "stream", "streams"
  , "cache", "caches", "store", "stores", "index", "indexes", "indices"
  ]

verbEntryMap :: Map Text VerbEntry
verbEntryMap = Map.fromList
  [ (veLemma e, e)
  | e <-
      -- A. Somatic / Corporal / Posture / Perception Verbs (AnimSomatic: "a directory holds files"!)
      [ VerbEntry "hold"       TopSort   AnimSomatic          (ValTransitive TopSort)     False
      , VerbEntry "live"       TopSort   AnimSomatic          ValIntransitive             False
      , VerbEntry "sit"        TopSort   AnimSomatic          ValIntransitive             False
      , VerbEntry "reside"     TopSort   AnimSomatic          ValIntransitive             False
      , VerbEntry "grab"       TopSort   AnimSomatic          (ValTransitive TopSort)     False
      , VerbEntry "swallow"    TopSort   AnimSomatic          (ValTransitive TopSort)     False
      , VerbEntry "choke"      TopSort   AnimSomatic          ValIntransitive             True
      , VerbEntry "see"        TopSort   AnimSomatic          (ValTransitive TopSort)     False
      , VerbEntry "look"       TopSort   AnimSomatic          ValIntransitive             False
      , VerbEntry "watch"      TopSort   AnimSomatic          (ValAmbitransitive TopSort) False
      , VerbEntry "hear"       TopSort   AnimSomatic          (ValTransitive TopSort)     False

      -- B. Sentient / Epistemic / Volitional / Communicative Verbs (AnimSentient!)
      , VerbEntry "know"       TopSort   AnimSentient         (ValAmbitransitive TopSort) False
      , VerbEntry "understand" TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "believe"    TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "think"      TopSort   AnimSentient         (ValAmbitransitive TopSort) False
      , VerbEntry "want"       TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "expect"     TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "need"       TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "decide"     TopSort   AnimSentient         (ValAmbitransitive TopSort) False
      , VerbEntry "choose"     TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "care"       TopSort   AnimSentient         ValIntransitive             False
      , VerbEntry "prefer"     TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "remember"   TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "forget"     TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "talk"       TopSort   AnimSentient         ValIntransitive             False
      , VerbEntry "ask"        TopSort   AnimSentient         (ValAmbitransitive TopSort) False
      , VerbEntry "tell"       TopSort   AnimSentient         (ValTransitive TopSort)     False
      , VerbEntry "enter"      TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "supply"     Agent     AnimSentient         (ValTransitive Data)        False
      , VerbEntry "pass"       Agent     AnimTeleoAutomaton   (ValAmbitransitive Data)    False

      -- C. Teleo-Automaton Computational / Algorithmic Verbs (AnimTeleoAutomaton!)
      , VerbEntry "route"      Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "validate"   Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "parse"      Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "reject"     Component AnimTeleoAutomaton   (ValAmbitransitive Data)    True
      , VerbEntry "receive"    Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "send"       Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "dispatch"   Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "process"    Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "handle"     Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "emit"       Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "raise"      Component AnimTeleoAutomaton   (ValTransitive Fault)       True
      , VerbEntry "throw"      Component AnimTeleoAutomaton   (ValTransitive Fault)       True
      , VerbEntry "crash"      Component AnimTeleoAutomaton   ValIntransitive             True
      , VerbEntry "abort"      Component AnimTeleoAutomaton   (ValAmbitransitive Process) True
      , VerbEntry "retry"      Component AnimTeleoAutomaton   (ValAmbitransitive Data)    False
      , VerbEntry "read"       Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "write"      Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "verify"     Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "check"      Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "enforce"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "serialize"  Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "decode"     Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "encode"     Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "drop"       Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "flush"      Component AnimTeleoAutomaton   (ValAmbitransitive Artifact) False
      , VerbEntry "allocate"   Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "resolve"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "execute"    Component AnimTeleoAutomaton   (ValTransitive Process)     False
      , VerbEntry "transform"  Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "select"     Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "acquire"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "suppress"   Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "discard"    Component AnimTeleoAutomaton   (ValTransitive Data)        False
      , VerbEntry "query"      Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "perform"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "collect"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "scan"       Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "replace"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "compare"    Component AnimTeleoAutomaton   (ValTransitive TopSort)     False
      , VerbEntry "communicate" Component AnimTeleoAutomaton  ValIntransitive             False

      -- D. Stative / Constitutive / Representational / Lifecycle Verbs (AnimInanimatePassive!)
      , VerbEntry "contain"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "comprise"   TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "include"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "cover"      TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "define"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "specify"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "require"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "store"      TopSort   AnimInanimatePassive (ValTransitive Data)        False
      , VerbEntry "index"      TopSort   AnimInanimatePassive (ValTransitive Data)        False
      , VerbEntry "bind"       TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "accept"     Component AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "support"    Component AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "ensure"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "guarantee"  TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "provide"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "return"     Component AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "fail"       TopSort   AnimInanimatePassive ValIntransitive             True
      , VerbEntry "use"        TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "run"        TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "rerun"      TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "launch"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "install"    TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "uninstall"  TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "build"      TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "start"      TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "stop"       TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "remove"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "delete"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "refresh"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "restore"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "manage"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "attach"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "enable"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "disable"    TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "configure"  TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      , VerbEntry "update"     TopSort   AnimInanimatePassive (ValAmbitransitive TopSort) False
      , VerbEntry "shadow"     TopSort   AnimInanimatePassive (ValTransitive TopSort)     False
      ]
  ]

lookupVerbEntry :: Text -> Maybe VerbEntry
lookupVerbEntry w = Map.lookup w verbEntryMap

-- | Open-class nominal / identifier / metaphor / morphological fallback.
openClassSupertagsWith :: LexiconPolicy -> SymbolTable -> Text -> Text -> Bool -> Span -> [Deriv]
openClassSupertagsWith lexPol symTbl surf low isFoc sp =
  let sing          = singularizeNoun low
      (status, nSort) = classifyNominalWith lexPol symTbl surf low sing
      isPrecondNoun = sing `elem` ["invalid", "null", "missing"]
      canBeBareNP   = isPluralOrMass surf low sing status
      focMark       = if isFoc then RoothFocused else Unfocused
      nom = NomSem
        { nsHeadLemma = sing
        , nsSurface   = surf
        , nsStatus    = status
        , nsSort      = nSort
        , nsMods      = []
        , nsFocus     = focMark
        , nsAttaches  = []
        , nsPrecond   = isPrecondNoun
        , nsBareNP    = canBeBareNP
        , nsIsCode    = False
        }
      ent = EntityRef
        { entHeadLemma = sing
        , entSurface   = surf
        , entStatus    = status
        , entSort      = nSort
        , entRole      = RoleSubj
        , entMods      = []
        , entFocus     = focMark
        , entSpan      = sp
        }
      -- Bare plural / mass / proper-identifier NP reading alongside N bar
      foilNomBag =
        if sing `elem` ["mock", "stub", "dummy", "fake", "placeholder", "sandbox"]
          then emitWitness (WPrivativeFoil surf sp)
          else emptyBag
      nomDerivs =
        Deriv (CatN nSort) (SemNom nom) RLex sp surf foilNomBag
        : [ Deriv (CatNP nSort) (SemNP ent False []) RLex sp surf foilNomBag
          | canBeBareNP
          ]
      -- Gerunds ("retrying", "parsing") after instrumental "by" -> Process NP!
      -- (Never emit a bare finite S\NP without auxiliary `be`, preventing false
      -- participial finite parses on nominal compounds like "AI coding agent"!)
      gerundDerivs
        | "ing" `T.isSuffixOf` low && T.length low > 5 =
            let gStem = lemmatizeVerb low
                gEnt = EntityRef
                  { entHeadLemma = gStem
                  , entSurface   = surf
                  , entStatus    = StdPrimitive gStem
                  , entSort      = Process
                  , entRole      = RoleObj
                  , entMods      = []
                  , entFocus     = focMark
                  , entSpan      = sp
                  }
            in [ Deriv (Slash Fwd (plainSlash TopSort) (CatNP Process) (CatNP TopSort))
                       (SemGerund gStem)
                       RLex sp surf emptyBag
               , Deriv (CatNP Process) (SemNP gEnt False []) RLex sp surf emptyBag
               ]
        | otherwise = []
  in nomDerivs <> gerundDerivs

-- | Orthographic & Micro-Syntactic Stratifier for well-formed inline `code` spans:
--   1. Verified symbol in \Gamma_{ext}  -> Grounded sid
--   2. Relational / assignment expression (`n=15`, `k >= 2`, `fn(x)`) ->
--      StdPrimitive (+ WQuantitative witness when numeric!)
--   3. Environment variable / screaming-snake constant (`XXX_XXXX`, `RUST_LOG`,
--      `PATH`) -> StdPrimitive of sort Config (\Gamma_{env} runtime parameter)
--   4. Non-AST operational literal (CLI commands, flags `--foo`, file extensions
--      `Cargo.toml`, kebab-case slugs `rdsh-settings`, numbers/hex, 1-char
--      math meta-variables `n`, `x`) -> StdPrimitive
--   5. Other well-formed object-language identifier (`QuantumFluxCapacitor`,
--      `mod::Item`, `/v1/users`) -> AutonymousCode (\ulcorner s \urcorner)
classifyInlineCode :: SymbolTable -> Text -> Text -> Span -> (RefStatus, OntoSort, CoeffectBag)
classifyInlineCode symTbl surf low sp
  | Just entry <- lookupCaseExactSymbol surf symTbl =
      let sid = symId entry
          srt = symSort entry
          wit = if srt == Fault then emitWitness (WConcreteSymbol sid LocusClauseEvent sp) else emptyBag
      in (Grounded sid, srt, wit)
  | isExprOrValuation surf =
      case parseCodeValuationMeasure surf of
        Right (ParsedQuantitative spec) ->
          (StdPrimitive surf, Metric, emitWitness (WQuantitative spec LocusClauseEvent surf sp))
        Right (ParsedAsymptotic aSpec) ->
          (StdPrimitive surf, Metric, emitWitness (WAsymptotic aSpec LocusClauseEvent surf sp))
        Left {} ->
          let srt = if T.any isDigit surf then Metric else Data
          in (StdPrimitive surf, srt, emptyBag)
  | isEnvOrScreamingConst surf =
      (StdPrimitive surf, Config, emptyBag)
  | isNonIdentifierCodeLiteral surf low =
      let srt = case lookupStdPrimitive low of
            Just foundSort -> foundSort
            Nothing        -> Data
      in (StdPrimitive surf, srt, emptyBag)
  | otherwise =
      (AutonymousCode surf, inferIdentifierSort surf, emptyBag)
  where
    -- Parameter valuations, equations, bounds, and call expressions (`n=15`, `x > 0`, `O(1)`)
    isExprOrValuation s =
      let withoutScope = T.replace "::" "" s
      in T.any (`elem` ("=<>+*|&;()[]{}$?,!^~" :: String)) withoutScope
         && not ("~" `T.isPrefixOf` s && T.any (== '/') s)

    -- POSIX / runtime environment variables (`RUST_LOG`, `XXX_XXXX`, `PORT`)
    isEnvOrScreamingConst s =
      (T.length s >= 2
       && T.any (== '_') s
       && T.all (\c -> isUpper c || isDigit c || c == '_') s
       && T.any isUpper s)
      || s `elem`
           [ "PATH", "HOME", "USER", "SHELL", "TERM", "LANG", "PWD"
           , "PORT", "HOST", "TZ", "CI", "TMPDIR", "EDITOR", "DISPLAY"
           ]

    -- CLI invocations, flags, filesystem paths/filenames, kebab-case package
    -- slugs, numeric/version literals, and single-letter math meta-variables.
    isNonIdentifierCodeLiteral s l =
      T.length s <= 1
      || T.all (\c -> isDigit c || c `elem` (".+-xX_%" :: String)) s
      || T.any (== ' ') s
      || "-" `T.isPrefixOf` s
      || "." `T.isPrefixOf` s
      || "%" `T.isPrefixOf` s
      || "@" `T.isPrefixOf` s
      || "#" `T.isPrefixOf` s
      || "/" `T.isSuffixOf` s
      || (T.any (== '-') s && not ("/v" `T.isPrefixOf` s || "/api/" `T.isPrefixOf` s))
      || hasFileExtension s
      || (T.any (== '/') s && not ("/v" `T.isPrefixOf` s || "/api/" `T.isPrefixOf` s || "/health" `T.isPrefixOf` s))
      || T.any (== '\\') s
      || l `elem` ["true", "false", "null", "none", "ok", "mit", "utf8", "ascii", "stdin", "stdout", "stderr"]
      || case lookupStdPrimitive l of
           Just {} -> True
           Nothing -> False

    knownFileExtensions :: Set Text
    knownFileExtensions = Set.fromList
      [ "rs", "hs", "py", "ts", "tsx", "js", "jsx", "go", "zig", "c", "h", "cpp"
      , "toml", "yaml", "yml", "json", "md", "txt", "sh", "ps1", "bat", "lock"
      , "html", "css", "svg", "png", "exe", "app", "db", "sql", "cabal", "nix"
      , "bib", "pkl"
      ]

    hasFileExtension s
      | T.any (== ':') s = False
      | otherwise = case reverse (T.splitOn "." s) of
          [] -> False
          ext : restSegs -> case listToMaybe restSegs of
            Nothing   -> False
            Just stem ->
              not (T.null stem) && Set.member (T.toCaseFold ext) knownFileExtensions

classifyNominalWith :: LexiconPolicy -> SymbolTable -> Text -> Text -> Text -> (RefStatus, OntoSort)
classifyNominalWith LexiconPolicy { lpAllowMetaphors, lpDenyTerms } symTbl surf low sing
  -- 1. Exact identifier match in exogenous \Gamma_{ext}
  | Just entry <- lookupExactSymbol surf symTbl =
      (Grounded (symId entry), symSort entry)
  | Just entry <- lookupExactSymbol sing symTbl =
      (Grounded (symId entry), symSort entry)
  -- 2. Explicit lexical denylist term (`[lexicon] deny_terms`)
  | Set.member sing lpDenyTerms || Set.member low lpDenyTerms =
      (UnboundMetaphor sing, metaphorSort sing)
  -- 3. Architectural Metaphor Blacklist (Unbound unless in \Gamma_{ext} or allowlisted!)
  | sing `elem` architecturalMetaphors && not (Set.member sing lpAllowMetaphors) =
      (UnboundMetaphor sing, metaphorSort sing)
  | sing `elem` architecturalMetaphors && Set.member sing lpAllowMetaphors =
      (StdPrimitive sing, metaphorSort sing)
  -- 4. Unambiguous single-entry head-noun resolution in \Gamma_{ext}
  --    (e.g. "router" -> `HttpRouter` iff `HttpRouter` is the UNIQUE *Router in \Gamma_{ext}!)
  | otherwise = case lookupByHeadNoun sing symTbl of
      [] -> fallbackNominal
      (uniqueEntry : moreEntries) -> case moreEntries of
        []               -> (Grounded (symId uniqueEntry), symSort uniqueEntry)
        (_second : _rest) -> fallbackNominal
  where
    fallbackNominal =
      -- 5. Standard CS Primitives & Ontological Nouns
      case lookupStdPrimitive sing of
        Just primSort -> (StdPrimitive sing, primSort)
        -- 6. Unknown open-class noun: receives passive Artifact sort (NOT Component,
        --    preventing unearned Component ~> Agent telic coercion & witness forging!)
        Nothing -> (OpenTerm sing, Artifact)

architecturalMetaphors :: [Text]
architecturalMetaphors = allArchitecturalMetaphors

stdPrimitiveMap :: Map Text OntoSort
stdPrimitiveMap = Map.fromList $
  [ (w, Data)
  | w <-
      [ "request", "response", "payload", "body", "header", "token", "name"
      , "key", "value", "string", "byte", "integer", "int", "field", "argument"
      , "input", "output", "parameter", "record", "message", "packet", "schema"
      , "query", "path", "rule", "struct", "variable", "pointer", "contract"
      , "letter", "code", "tuple", "signature", "clause", "sentence", "document"
      , "section", "heading", "metaphor", "anaphor", "modifier", "predicate"
      , "symbol", "identifier", "diagnostic", "directive", "pragma", "rationale"
      , "witness", "matrix", "transition", "citation"
      ]
  ]
  <>
  [ (w, Protocol)
  | w <- ["json", "xml", "yaml", "toml", "http", "https", "tcp", "udp", "grpc", "utf-8", "tls", "sql"]
  ]
  <>
  [ (w, Container)
  | w <-
      [ "buffer", "queue", "cache", "table", "map", "list", "array", "bucket"
      , "store", "pool", "file", "database", "directory", "folder", "archive"
      , "repository", "repo"
      ]
  ]
  <>
  [ (w, Fault)
  | w <- ["error", "exception", "failure", "fault", "panic", "timeout-error", "rejection"]
  ]
  <>
  [ (w, Metric)
  | w <- ["latency", "throughput", "timeout", "memory", "bound", "limit", "rate", "metric", "duration", "overhead"]
  ]
  <>
  [ (w, Component)
  | w <-
      [ "endpoint", "route", "handler", "router", "server", "client", "service"
      , "parser", "validator", "checker", "module", "component", "worker", "thread"
      , "task", "mutex", "lock", "semaphore", "guard", "binary", "script", "plugin"
      , "package", "app", "tool", "wrapper", "installer", "interface", "timer"
      , "runtime", "daemon", "agent", "type-checker", "linter", "analyzer"
      , "harvester", "unwrapper"
      ]
  ]
  <>
  [ (w, Agent)
  | w <- ["caller", "user", "operator", "author", "consumer", "producer"]
  ]
  <>
  [ (w, Config)
  | w <- ["config", "configuration", "option", "setting", "flag", "policy"]
  ]
  <>
  [ (w, Process)
  | w <-
      [ "operation", "execution", "request-cycle", "call", "retry", "lookup"
      , "validation", "serialization", "evaluation", "initialization", "loading"
      , "process"
      ]
  ]

lookupStdPrimitive :: Text -> Maybe OntoSort
lookupStdPrimitive w = Map.lookup w stdPrimitiveMap

isPluralOrMass :: Text -> Text -> Text -> RefStatus -> Bool
isPluralOrMass surf low sing status =
  let pluralOrProper =
        low /= sing
        || case T.uncons surf of
             Just pair -> isUpper (fst pair)
             Nothing   -> False
  in case status of
       Grounded {}        -> True
       BoundAlias {}      -> True
       StdPrimitive p     ->
         p `elem` ["json", "xml", "yaml", "toml", "http", "tcp", "grpc", "memory", "latency", "throughput", "input", "output", "error", "data"]
         || low /= sing
       UnboundMetaphor {} -> pluralOrProper
       AutonymousCode {}  -> pluralOrProper
       Deictic {}         -> pluralOrProper
       OpenTerm {}        -> pluralOrProper

lemmatizeVerb :: Text -> Text
lemmatizeVerb w
  | w `elem` ["does", "did", "done", "doing"] = "do"
  | w `elem` ["is", "are", "was", "were", "been", "being"] = "be"
  | w `elem` ["has", "had", "having"] = "have"
  | w `elem` ["passes", "passed", "passing"] = "pass"
  | w == "processes" = "process"
  | w `elem` ["sees", "saw", "seen", "seeing"] = "see"
  | w `elem` ["holds", "held", "holding"] = "hold"
  | w `elem` ["knows", "knew", "known"] = "know"
  | w `elem` ["sits", "sat", "sitting"] = "sit"
  | w `elem` ["lives", "lived", "living"] = "live"
  | "ies" `T.isSuffixOf` w && T.length w > 4 = T.dropEnd 3 w <> "y"
  | "ied" `T.isSuffixOf` w && T.length w > 4 = T.dropEnd 3 w <> "y"
  | "ing" `T.isSuffixOf` w && T.length w > 5 =
      let stem = T.dropEnd 3 w
      in if stem `elem` ["rout", "validat", "pars", "handl", "encod", "decod", "serializ", "resolv", "execut", "allocat", "enforc", "provid", "receiv", "ensur", "guarante", "us"]
           then stem <> "e"
           else if stem == "drop" || stem == "dropp" then "drop" else stem
  | "ed" `T.isSuffixOf` w && T.length w > 4 =
      let stem = T.dropEnd 2 w
      in if stem `elem` ["rout", "validat", "pars", "handl", "encod", "decod", "serializ", "resolv", "execut", "allocat", "enforc", "provid", "receiv", "ensur", "guarante", "us"]
           then stem <> "e"
           else if "t" `T.isSuffixOf` stem || "d" `T.isSuffixOf` stem || "k" `T.isSuffixOf` stem || "p" `T.isSuffixOf` stem || "l" `T.isSuffixOf` stem || "n" `T.isSuffixOf` stem || "s" `T.isSuffixOf` stem || "r" `T.isSuffixOf` stem
                  then stem
                  else T.dropEnd 1 w
  | "es" `T.isSuffixOf` w && any (`T.isSuffixOf` w) ["ches", "shes", "xes", "sses", "zes"] =
      T.dropEnd 2 w
  | "s" `T.isSuffixOf` w && not ("ss" `T.isSuffixOf` w) && T.length w > 3 =
      T.dropEnd 1 w
  | otherwise = w

singularizeNoun :: Text -> Text
singularizeNoun w
  | w `elem` ["status", "bus", "nexus", "alias", "series", "analysis", "basis", "bytes"] =
      if w == "bytes" then "byte" else w
  | "ies" `T.isSuffixOf` w && T.length w > 4 = T.dropEnd 3 w <> "y"
  | "es"  `T.isSuffixOf` w && any (`T.isSuffixOf` w) ["ches", "shes", "xes", "sses"] = T.dropEnd 2 w
  | "s"   `T.isSuffixOf` w && not ("ss" `T.isSuffixOf` w) && T.length w > 3 = T.dropEnd 1 w
  | otherwise = w
