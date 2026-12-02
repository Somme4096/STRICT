{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Tagless-final CommonMark + GFM frontend (built on John MacFarlane's
-- `commonmark` and `commonmark-extensions`).
--
-- Instantiates 'IsInline', 'IsBlock', 'HasPipeTable', 'HasStrikethrough',
-- 'HasMath', 'HasTaskList', and 'HasAlerts' directly over a span-indexed
-- discourse-segment and token-piece algebra:
--   * Zero intermediate string stripping and zero reverse offset-mapping:
--     every word, inline code span, and math expression retains its exact
--     original 'SourceRange' from the CommonMark lexer via an innermost-span
--     latch.
--   * Preserves formal-pragmatic signals that naive stripping destroys:
--     inline `code` (\Gamma grounding), *emph*/**strong** (Rooth 1992 focus
--     F-marking), `$math$` (quantitative/asymptotic witnesses), `> blockQuote`
--     (quotative/attributed speech), and `> [!NOTE]` alerts.
module Strict.Markdown.CommonMark
  ( PieceKind (..)
  , InlinePiece (..)
  , SegmentKind (..)
  , ProseSegment (..)
  , ParsedSection (..)
  , ParsedMarkdown (..)
  , parseCommonMarkDocument
  ) where

import Commonmark
  ( Attributes
  , Format
  , HasAttributes (..)
  , IsBlock (..)
  , IsInline (..)
  , ListSpacing
  , ListType
  , Rangeable (..)
  , SourcePos
  , SourceRange (..)
  , commonmarkWith
  , defaultSyntaxSpec
  , sourceColumn
  , sourceLine
  )
import Commonmark.Extensions
  ( AlertType
  , ColAlignment
  , HasAlerts (..)
  , HasMath (..)
  , HasPipeTable (..)
  , HasStrikethrough (..)
  , HasTaskList (..)
  , alertSpec
  , autolinkSpec
  , mathSpec
  , pipeTableSpec
  , strikethroughSpec
  , taskListSpec
  )
import Data.Array (Array, bounds, listArray, (!))
import Data.Functor.Identity (runIdentity)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

-- | Semantic provenance of an inline span emitted by the CommonMark parser.
data PieceKind
  = PieceText
  | PieceSpace
  | PieceCode      -- ^ Backtick inline code (`...`) -> Grounded identifier in \Gamma
  | PieceMath      -- ^ TeX math (`$...$`) -> Evidential quantitative/complexity witness
  deriving stock (Eq, Ord, Show)

data InlinePiece = InlinePiece
  { ipKind    :: !PieceKind
  , ipText    :: !Text
  , ipFocused :: !Bool -- ^ Inside *emph* or **strong** (Roothian focus F-marking)
  , ipRange   :: !(Maybe SourceRange)
  }
  deriving stock (Eq, Show)

-- | Tagless-final inline carrier.
newtype CMInlines = CMInlines { unCMInlines :: [InlinePiece] }
  deriving stock (Eq, Show)

instance Semigroup CMInlines where
  CMInlines a <> CMInlines b = CMInlines (a <> b)

instance Monoid CMInlines where
  mempty = CMInlines []

-- | Innermost-span latch: leaf `str`, `code`, and `inlineMath` nodes capture
-- their exact token-level 'SourceRange' first; outer wrappers (`emph`, `strong`,
-- `link`) do not overwrite already-latched leaf coordinates!
instance Rangeable CMInlines where
  ranged sr (CMInlines ps) =
    CMInlines
      [ p { ipRange = Just ( maybe sr id (ipRange p) ) }
      | p <- ps
      ]

instance HasAttributes CMInlines where
  addAttributes _attrs = id

instance IsInline CMInlines where
  lineBreak = CMInlines [InlinePiece PieceSpace "\n" False Nothing]
  softBreak = CMInlines [InlinePiece PieceSpace " " False Nothing]
  str t     = CMInlines [InlinePiece PieceText t False Nothing]
  entity t  = CMInlines [InlinePiece PieceText t False Nothing]
  escapedChar c = CMInlines [InlinePiece PieceText (T.singleton c) False Nothing]

  -- Rooth (1992) prosodic/typographic focus F-marking (*emph* / **strong**)
  emph (CMInlines ps)   = CMInlines [ p { ipFocused = True } | p <- ps ]
  strong (CMInlines ps) = CMInlines [ p { ipFocused = True } | p <- ps ]

  -- Unwrap link anchor inlines while discarding destination URL noise;
  -- if the anchor was an image badge (`[![ci](svg)](url)`), `image` already
  -- yielded `mempty`, so the entire badge vanishes!
  link _dest _title desc = desc

  -- Strip images/badges and raw HTML tags (`<img ...>`, `<br>`) cleanly
  image _src _title _desc = mempty
  rawInline _fmt _raw     = mempty

  -- Preserve inline code literals with exact spans
  code t = CMInlines [InlinePiece PieceCode t False Nothing]

instance HasStrikethrough CMInlines where
  -- Elide struck-through (`~~retracted~~`) spans from linting
  strikethrough _ = mempty

instance HasMath CMInlines where
  inlineMath t  = CMInlines [InlinePiece PieceMath t False Nothing]
  displayMath t = CMInlines [InlinePiece PieceMath t False Nothing]

-- | Discourse attentional segment classification (Grosz & Sidner 1986).
data SegmentKind
  = SegParagraph
  | SegListItem
  | SegAlert !AlertType
  | SegTableCell
  | SegBlockQuote -- ^ Attributed / quoted discourse (exempt from authorial DRS blame)
  deriving stock (Eq, Show)

data BlockItem
  = BlkHeading !Int !CMInlines !(Maybe SourceRange)
  | BlkSegment !SegmentKind !CMInlines !(Maybe SourceRange)
  deriving stock (Eq, Show)

-- | Tagless-final block carrier paired bijectively with 'CMInlines'.
newtype CMBlocks = CMBlocks { unCMBlocks :: [BlockItem] }
  deriving stock (Eq, Show)

instance Semigroup CMBlocks where
  CMBlocks a <> CMBlocks b = CMBlocks (a <> b)

instance Monoid CMBlocks where
  mempty = CMBlocks []

instance Rangeable CMBlocks where
  ranged sr (CMBlocks bs) =
    CMBlocks (map (latchBlockRange sr) bs)
    where
      latchBlockRange s = \case
        BlkHeading lvl il Nothing -> BlkHeading lvl il (Just s)
        BlkSegment k il Nothing   -> BlkSegment k il (Just s)
        other                     -> other

instance HasAttributes CMBlocks where
  addAttributes (_ :: Attributes) = id

instance IsBlock CMInlines CMBlocks where
  paragraph il
    | isBlankInlines il = mempty
    | otherwise         = CMBlocks [BlkSegment SegParagraph il Nothing]
  plain il
    | isBlankInlines il = mempty
    | otherwise         = CMBlocks [BlkSegment SegParagraph il Nothing]
  thematicBreak = mempty

  -- Mark plain `> quote` blocks as quotative/attributed speech
  blockQuote (CMBlocks bs) =
    CMBlocks [ markQuoted b | b <- bs ]
    where
      markQuoted = \case
        BlkSegment _ il r -> BlkSegment SegBlockQuote il r
        other             -> other

  -- Fenced and indented code blocks are skipped for prose linting
  codeBlock _info _txt = mempty

  heading lvl il = CMBlocks [BlkHeading lvl il Nothing]
  rawBlock (_ :: Format) _txt = mempty
  referenceLinkDefinition _lbl _destTitle = mempty

  list (_ :: ListType) (_ :: ListSpacing) items =
    CMBlocks
      [ toListSegment b
      | CMBlocks itemBlocks <- items
      , b <- itemBlocks
      ]
    where
      toListSegment = \case
        BlkSegment SegParagraph il r -> BlkSegment SegListItem il r
        other                        -> other

instance HasAlerts CMInlines CMBlocks where
  -- GitHub-flavored admonitions (`> [!NOTE]`, `> [!WARNING]`) are authorial prose!
  alert aType (CMBlocks bs) =
    CMBlocks
      [ case b of
          BlkSegment _ il r -> BlkSegment (SegAlert aType) il r
          other             -> other
      | b <- bs
      ]

instance HasTaskList CMInlines CMBlocks where
  taskList _lt _sp checkedItems =
    CMBlocks
      [ case b of
          BlkSegment SegParagraph il r -> BlkSegment SegListItem il r
          other                        -> other
      | (_checked, CMBlocks bs) <- checkedItems
      , b <- bs
      ]

instance HasPipeTable CMInlines CMBlocks where
  -- Extract body cells as independent attentional segments while skipping header labels
  pipeTable (_ :: [ColAlignment]) _headerCells bodyRows =
    CMBlocks
      [ BlkSegment SegTableCell cellIl Nothing
      | row <- bodyRows
      , cellIl <- row
      , not (isBlankInlines cellIl)
      ]

isBlankInlines :: CMInlines -> Bool
isBlankInlines (CMInlines ps) =
  all (\p -> ipKind p == PieceSpace || T.null (T.strip (ipText p))) ps

-- | Resolved prose segment with concrete 'Span's ready for morphosyntactic
-- supertagging.
data ProseSegment = ProseSegment
  { psegKind   :: !SegmentKind
  , psegSpan   :: !Span
  , psegPieces :: ![(Span, PieceKind, Bool, Text)] -- ^ (Span, Kind, Focused?, Text)
  }
  deriving stock (Eq, Show)

data ParsedSection = ParsedSection
  { psecLevel     :: !Int -- ^ 1..6 for ATX/Setext headings; 0 for document preamble
  , psecTitle     :: !Text
  , psecTitleSpan :: !Span
  , psecSegments  :: ![ProseSegment]
  }
  deriving stock (Eq, Show)

data ParsedMarkdown = ParsedMarkdown
  { pmSections   :: ![ParsedSection]
  , pmInlineCode :: ![(Text, Span)] -- ^ All inline `code` spans harvested directly from AST
  }
  deriving stock (Eq, Show)

-- | Parse a CommonMark + GFM document in a single tagless-final pass, returning
-- heading-delimited sections of span-exact 'ProseSegment's plus harvested
-- inline code spans.
parseCommonMarkDocument :: FilePath -> Text -> ParsedMarkdown
parseCommonMarkDocument fp docText =
  let spec =
        alertSpec
        <> pipeTableSpec
        <> taskListSpec
        <> strikethroughSpec
        <> mathSpec
        <> autolinkSpec
        <> defaultSyntaxSpec
      lineOffs = buildLineOffsetTable docText
      rawBlocks =
        case runIdentity (commonmarkWith spec fp docText) of
          Right (CMBlocks bs) -> bs
          Left _              -> []
      resolvedCode =
        [ (T.strip (ipText p), toSpan fp lineOffs (ipRange p))
        | b <- rawBlocks
        , p <- blockInlinePieces b
        , ipKind p == PieceCode
        , not (T.null (T.strip (ipText p)))
        ]
      sections = groupIntoSections fp lineOffs rawBlocks
  in ParsedMarkdown
       { pmSections   = sections
       , pmInlineCode = resolvedCode
       }
  where
    blockInlinePieces = \case
      BlkHeading _ (CMInlines ps) _ -> ps
      BlkSegment _ (CMInlines ps) _ -> ps

-- | Precompute 0-indexed character offset at the start of every 1-indexed line
-- so Parsec (line, col) pairs map to 'Pos' in O(1) time.
buildLineOffsetTable :: Text -> Array Int Int
buildLineOffsetTable txt =
  let ls = T.lines txt
      n  = max 1 (length ls + 2)
      offs = scanl (\acc l -> acc + T.length l + 1) 0 ls <> [T.length txt, T.length txt]
  in listArray (1, n) (take n offs)

sourcePosToPos :: Array Int Int -> SourcePos -> Pos
sourcePosToPos lineOffs sp =
  let ln  = sourceLine sp
      col = sourceColumn sp
      (_, maxLn) = bounds lineOffs
      clampedLn  = max 1 (min maxLn ln)
      baseOff    = lineOffs ! clampedLn
  in Pos ln col (baseOff + max 0 (col - 1))

toSpan :: FilePath -> Array Int Int -> Maybe SourceRange -> Span
toSpan fp lineOffs = \case
  Just (SourceRange ((p1, p2) : rest)) ->
    let endP = case reverse ((p1, p2) : rest) of
          ((_, pn) : _) -> pn
          []            -> p2
    in Span fp (sourcePosToPos lineOffs p1) (sourcePosToPos lineOffs endP)
  _ -> dummySpan fp

inlinesToPlainTitle :: CMInlines -> Text
inlinesToPlainTitle (CMInlines ps) =
  T.strip $ T.concat
    [ case ipKind p of
        PieceSpace -> " "
        _          -> ipText p
    | p <- ps
    ]

-- | Group linear block items into heading-delimited 'ParsedSection's, omitting
-- attributed third-party `> blockQuote` segments from authorial linting.
groupIntoSections :: FilePath -> Array Int Int -> [BlockItem] -> [ParsedSection]
groupIntoSections fp lineOffs = go Nothing []
  where
    go :: Maybe (Int, Text, Span) -> [ProseSegment] -> [BlockItem] -> [ParsedSection]
    go mHdr segsRev [] =
      emitSec mHdr (reverse segsRev)
    go mHdr segsRev (BlkHeading lvl il mRange : rest) =
      let title   = inlinesToPlainTitle il
          hdrSpan = toSpan fp lineOffs mRange
      in emitSec mHdr (reverse segsRev)
         <> go (Just (lvl, title, hdrSpan)) [] rest
    go mHdr segsRev (BlkSegment kind il mRange : rest)
      -- Skip third-party attributed `> blockQuote` prose while keeping `> [!NOTE]` alerts!
      | kind == SegBlockQuote =
          go mHdr segsRev rest
      | otherwise =
          let segSpan = toSpan fp lineOffs mRange
              pieces  = coalesceTouchingPieces fp lineOffs (unCMInlines il)
              seg     = ProseSegment kind segSpan pieces
          in if null pieces
               then go mHdr segsRev rest
               else go mHdr (seg : segsRev) rest

    emitSec :: Maybe (Int, Text, Span) -> [ProseSegment] -> [ParsedSection]
    emitSec Nothing [] = []
    emitSec Nothing segs =
      [ ParsedSection 0 "(Preamble)" (dummySpan fp) segs ]
    emitSec (Just (lvl, title, sp)) segs =
      [ ParsedSection lvl title sp segs ]

-- | Coalesce adjacent 'PieceText' runs emitted by CommonMark's fine-grained
-- symbol tokenizer (e.g. `"Node"` + `"."` + `"js"` or `"don"` + `"'"` + `"t"`)
-- ONLY when their source spans are strictly contiguous (`spanEnd a == spanStart b`)!
-- Disjoint spans across stripped delimiters (e.g. `foo` + `*bar*` or `[a](u)[b](v)`)
-- remain properly separated or retain focus provenance.
coalesceTouchingPieces
  :: FilePath
  -> Array Int Int
  -> [InlinePiece]
  -> [(Span, PieceKind, Bool, Text)]
coalesceTouchingPieces fp lineOffs rawPs =
  let located =
        [ (toSpan fp lineOffs (ipRange p), ipKind p, ipFocused p, ipText p)
        | p <- rawPs
        ]
  in dropSpaces (mergeAdjacentText located)
  where
    mergeAdjacentText = \case
      [] -> []
      (s1, PieceText, f1, t1) : (s2, PieceText, f2, t2) : rest
        | spanEnd s1 == spanStart s2 ->
            mergeAdjacentText ((mergeSpan s1 s2, PieceText, f1 || f2, t1 <> t2) : rest)
      x : xs -> x : mergeAdjacentText xs

    dropSpaces xs =
      [ item
      | item@(_, k, _, txt) <- xs
      , k /= PieceSpace
      , not (T.null txt)
      ]
