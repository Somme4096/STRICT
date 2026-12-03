{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}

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
--     (quotative/attributed speech), `> [!NOTE]` alerts, and
--     `<!-- strict-disable* -->` inline suppression pragmas.
module Strict.Markdown.CommonMark
  ( MarkdownParseError (..)
  , renderMarkdownParseError
  , HeadingLevel (..)
  , headingLevelToInt
  , parseHeadingLevel
  , SectionHeader (..)
  , PieceKind (..)
  , RangeLatch (..)
  , InlinePiece (..)
  , ProsePieceKind (..)
  , ProsePiece (..)
  , SegmentKind (..)
  , ProseSegment (..)
  , ParsedSection (..)
  , psecLevel
  , psecTitle
  , psecTitleSpan
  , SectionGroupState (..)
  , DirectiveScope (..)
  , SuppressionDirective (..)
  , ParsedMarkdown (..)
  , parseCommonMarkDocument
  ) where

import Commonmark
  ( Attributes
  , Format (..)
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
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

-- | Errors raised when CommonMark parsing fails.
data MarkdownParseError
  = CommonMarkSyntaxError !FilePath !Text
  deriving stock (Eq, Show)

-- | Render a 'MarkdownParseError' into human-readable diagnostic text.
renderMarkdownParseError :: MarkdownParseError -> Text
renderMarkdownParseError = \case
  CommonMarkSyntaxError fp msg ->
    "CommonMark syntax error in \"" <> T.pack fp <> "\": " <> msg

-- | Valid CommonMark heading levels (ATX `#`..`######` and Setext `=`/`-`).
data HeadingLevel
  = H1
  | H2
  | H3
  | H4
  | H5
  | H6
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Convert a 'HeadingLevel' to its 1-indexed integer level (@1..6@).
headingLevelToInt :: HeadingLevel -> Int
headingLevelToInt = \case
  H1 -> 1
  H2 -> 2
  H3 -> 3
  H4 -> 4
  H5 -> 5
  H6 -> 6

headingLevelMap :: Map Int HeadingLevel
headingLevelMap =
  Map.fromList [(headingLevelToInt h, h) | h <- [minBound .. maxBound]]

-- | Parse an integer into a bounded 'HeadingLevel' (@1..6@).
parseHeadingLevel :: Int -> Maybe HeadingLevel
parseHeadingLevel lvl = Map.lookup lvl headingLevelMap

clampHeadingLevel :: Int -> HeadingLevel
clampHeadingLevel lvl = case parseHeadingLevel lvl of
  Just h  -> h
  Nothing -> if lvl < 1 then H1 else H6

-- | Algebraic section header distinguishing the synthetic document preamble
-- from explicit ATX/Setext headings.
data SectionHeader
  = PreambleHeader
  | HeadingHeader !HeadingLevel !Text !Span
  deriving stock (Eq, Show)

-- | Semantic provenance of an inline span emitted by the CommonMark parser.
data PieceKind
  = PieceText
  | PieceSpace
  | PieceCode      -- ^ Backtick inline code (`...`) -> Grounded identifier in \Gamma
  | PieceMath      -- ^ TeX math (`$...$`) -> Evidential quantitative/complexity witness
  | PieceDirective -- ^ HTML inline suppression comment (`<!-- strict-... -->`)
  deriving stock (Eq, Ord, Show)

-- | Write-once innermost 'SourceRange' latch ensuring outer wrapper nodes
-- never overwrite token-level leaf coordinates.
data RangeLatch
  = RangeUnlatched
  | RangeLatched !SourceRange
  deriving stock (Eq, Show)

latchRange :: SourceRange -> RangeLatch -> RangeLatch
latchRange sr = \case
  RangeUnlatched  -> RangeLatched sr
  RangeLatched r0 -> RangeLatched r0

data InlinePiece = InlinePiece
  { ipKind    :: !PieceKind
  , ipText    :: !Text
  , ipFocused :: !Bool -- ^ Inside *emph* or **strong** (Roothian focus F-marking)
  , ipRange   :: !RangeLatch
  }
  deriving stock (Eq, Show)

-- | Semantic provenance of retained prose pieces inside a 'ProseSegment'
-- (making non-prose 'PieceSpace' and 'PieceDirective' unrepresentable).
data ProsePieceKind
  = ProseText
  | ProseCode
  | ProseMath
  deriving stock (Eq, Ord, Show)

-- | Resolved inline prose token span ready for morphosyntactic supertagging.
data ProsePiece = ProsePiece
  { ppSpan    :: !Span
  , ppKind    :: !ProsePieceKind
  , ppFocused :: !Bool
  , ppText    :: !Text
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
      [ p { ipRange = latchRange sr (ipRange p) }
      | p <- ps
      ]

instance HasAttributes CMInlines where
  addAttributes (_attrs :: Attributes) = id

instance IsInline CMInlines where
  lineBreak = CMInlines [InlinePiece PieceSpace "\n" False RangeUnlatched]
  softBreak = CMInlines [InlinePiece PieceSpace " " False RangeUnlatched]
  str t     = CMInlines [InlinePiece PieceText t False RangeUnlatched]
  entity t  = CMInlines [InlinePiece PieceText t False RangeUnlatched]
  escapedChar c = CMInlines [InlinePiece PieceText (T.singleton c) False RangeUnlatched]

  -- Rooth (1992) prosodic/typographic focus F-marking (*emph* / **strong**)
  emph (CMInlines ps)   = CMInlines [ p { ipFocused = True } | p <- ps ]
  strong (CMInlines ps) = CMInlines [ p { ipFocused = True } | p <- ps ]

  -- Unwrap link anchor inlines while discarding destination URL noise;
  -- if the anchor was an image badge (`[![ci](svg)](url)`), `image` already
  -- yielded `mempty`, so the entire badge vanishes!
  link _dest _title desc = desc

  -- Strip images/badges cleanly; capture STRICT inline HTML suppression comments
  image _src _title _desc = mempty
  rawInline (Format fmt) raw
    | T.toCaseFold fmt == "html"
    , "strict-" `T.isInfixOf` T.toCaseFold raw =
        CMInlines [InlinePiece PieceDirective raw False RangeUnlatched]
    | otherwise = mempty

  -- Preserve inline code literals with exact spans
  code t = CMInlines [InlinePiece PieceCode t False RangeUnlatched]

instance HasStrikethrough CMInlines where
  -- Elide struck-through (`~~retracted~~`) spans from linting
  strikethrough _inlines = mempty

instance HasMath CMInlines where
  inlineMath t  = CMInlines [InlinePiece PieceMath t False RangeUnlatched]
  displayMath t = CMInlines [InlinePiece PieceMath t False RangeUnlatched]

-- | Discourse attentional segment classification (Grosz & Sidner 1986).
data SegmentKind
  = SegParagraph
  | SegListItem
  | SegAlert !AlertType
  | SegTableCell
  | SegBlockQuote -- ^ Attributed / quoted discourse (exempt from authorial DRS blame)
  deriving stock (Eq, Show)

data BlockItem
  = BlkHeading !HeadingLevel !CMInlines !RangeLatch
  | BlkSegment !SegmentKind !CMInlines !RangeLatch
  | BlkDirective !Text !RangeLatch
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
        BlkHeading lvl il rng -> BlkHeading lvl il (latchRange s rng)
        BlkSegment k il rng   -> BlkSegment k il (latchRange s rng)
        BlkDirective t rng    -> BlkDirective t (latchRange s rng)

instance HasAttributes CMBlocks where
  addAttributes (_attrs :: Attributes) = id

mkParagraphBlock :: CMInlines -> CMBlocks
mkParagraphBlock il
  | isBlankInlines il =
      CMBlocks (mapMaybe extractDirective (unCMInlines il))
  | otherwise =
      CMBlocks [BlkSegment SegParagraph il RangeUnlatched]
  where
    extractDirective InlinePiece { ipKind, ipText, ipRange } = case ipKind of
      PieceDirective -> Just (BlkDirective ipText ipRange)
      PieceText      -> Nothing
      PieceSpace     -> Nothing
      PieceCode      -> Nothing
      PieceMath      -> Nothing

toListSegment :: BlockItem -> BlockItem
toListSegment = \case
  BlkHeading lvl il rng -> BlkHeading lvl il rng
  BlkDirective txt rng  -> BlkDirective txt rng
  BlkSegment segKind il rng ->
    let newKind = case segKind of
          SegParagraph   -> SegListItem
          SegListItem    -> SegListItem
          SegBlockQuote  -> SegBlockQuote
          SegAlert aType -> SegAlert aType
          SegTableCell   -> SegTableCell
    in BlkSegment newKind il rng

instance IsBlock CMInlines CMBlocks where
  paragraph     = mkParagraphBlock
  plain         = mkParagraphBlock
  thematicBreak = mempty

  -- Mark plain `> quote` blocks as quotative/attributed speech while preserving nested alerts
  blockQuote (CMBlocks bs) =
    CMBlocks (map markQuoted bs)
    where
      markQuoted = \case
        BlkHeading lvl il rng -> BlkHeading lvl il rng
        BlkDirective txt rng  -> BlkDirective txt rng
        BlkSegment segKind il rng ->
          let newKind = case segKind of
                SegParagraph        -> SegBlockQuote
                SegListItem         -> SegBlockQuote
                SegTableCell        -> SegBlockQuote
                SegBlockQuote       -> SegBlockQuote
                SegAlert innerAlert -> SegAlert innerAlert
          in BlkSegment newKind il rng

  -- Fenced and indented code blocks are skipped for prose linting (and directives inside them are ignored)
  codeBlock _info _txt = mempty

  heading lvl il = CMBlocks [BlkHeading (clampHeadingLevel lvl) il RangeUnlatched]
  rawBlock (Format fmt) txt
    | T.toCaseFold fmt == "html"
    , "strict-" `T.isInfixOf` T.toCaseFold txt =
        CMBlocks [BlkDirective txt RangeUnlatched]
    | otherwise = mempty
  referenceLinkDefinition _lbl _destTitle = mempty

  list (_lt :: ListType) (_sp :: ListSpacing) items =
    CMBlocks
      [ toListSegment b
      | CMBlocks itemBlocks <- items
      , b <- itemBlocks
      ]

instance HasAlerts CMInlines CMBlocks where
  -- GitHub-flavored admonitions (`> [!NOTE]`, `> [!WARNING]`) are authorial prose,
  -- while nested `> quote` blocks and inner alerts retain their own kinds.
  alert aType (CMBlocks bs) =
    CMBlocks (map markAlert bs)
    where
      markAlert = \case
        BlkHeading lvl il rng -> BlkHeading lvl il rng
        BlkDirective txt rng  -> BlkDirective txt rng
        BlkSegment segKind il rng ->
          let newKind = case segKind of
                SegParagraph        -> SegAlert aType
                SegListItem         -> SegAlert aType
                SegTableCell        -> SegAlert aType
                SegBlockQuote       -> SegBlockQuote
                SegAlert innerAlert -> SegAlert innerAlert
          in BlkSegment newKind il rng

instance HasTaskList CMInlines CMBlocks where
  taskList (_lt :: ListType) (_sp :: ListSpacing) checkedItems =
    CMBlocks
      [ toListSegment b
      | CMBlocks bs <- map snd checkedItems
      , b <- bs
      ]

instance HasPipeTable CMInlines CMBlocks where
  -- Extract body cells as independent attentional segments while skipping header labels
  pipeTable (_aligns :: [ColAlignment]) _headerCells bodyRows =
    CMBlocks
      [ BlkSegment SegTableCell cellIl RangeUnlatched
      | row <- bodyRows
      , cellIl <- row
      , not (isBlankInlines cellIl)
      ]

isBlankInlines :: CMInlines -> Bool
isBlankInlines (CMInlines ps) = all isBlankPiece ps
  where
    isBlankPiece InlinePiece { ipKind, ipText } = case ipKind of
      PieceSpace     -> True
      PieceDirective -> True
      PieceText      -> T.null (T.strip ipText)
      PieceCode      -> T.null (T.strip ipText)
      PieceMath      -> T.null (T.strip ipText)

-- | Scope of an inline Markdown HTML suppression directive (`<!-- strict-... -->`).
data DirectiveScope
  = DirDisableFile
  | DirDisableNextLine
  | DirDisableLine
  | DirDisableBlock
  | DirEnableBlock
  deriving stock (Eq, Ord, Show)

data SuppressionDirective = SuppressionDirective
  { sdScope     :: !DirectiveScope
  , sdSelectors :: ![Text]
  , sdLine      :: !Int
  , sdSpan      :: !Span
  }
  deriving stock (Eq, Show)

-- | Resolved prose segment with concrete 'Span's ready for morphosyntactic
-- supertagging.
data ProseSegment = ProseSegment
  { psegKind   :: !SegmentKind
  , psegSpan   :: !Span
  , psegPieces :: ![ProsePiece]
  }
  deriving stock (Eq, Show)

-- | Parsed heading-delimited section or document preamble.
data ParsedSection = ParsedSection
  { psecFile     :: !FilePath
  , psecHeader   :: !SectionHeader
  , psecSegments :: ![ProseSegment]
  }
  deriving stock (Eq, Show)

-- | Section heading level (@1..6@ for headings; @0@ for preamble).
psecLevel :: ParsedSection -> Int
psecLevel ParsedSection { psecHeader } = case psecHeader of
  PreambleHeader               -> 0
  HeadingHeader lvl _title _sp -> headingLevelToInt lvl

-- | Section heading title (or @\"(Preamble)\"@ for document preamble).
psecTitle :: ParsedSection -> Text
psecTitle ParsedSection { psecHeader } = case psecHeader of
  PreambleHeader               -> "(Preamble)"
  HeadingHeader _lvl title _sp -> title

-- | Source span of the section heading (or 'dummySpan' for preamble).
psecTitleSpan :: ParsedSection -> Span
psecTitleSpan ParsedSection { psecFile, psecHeader } = case psecHeader of
  PreambleHeader               -> dummySpan psecFile
  HeadingHeader _lvl _title sp -> sp

data ParsedMarkdown = ParsedMarkdown
  { pmSections   :: ![ParsedSection]
  , pmInlineCode :: ![(Text, Span)]        -- ^ All inline `code` spans harvested directly from AST
  , pmDirectives :: ![SuppressionDirective] -- ^ Parsed `<!-- strict-... -->` suppression directives
  }
  deriving stock (Eq, Show)

-- | Explicit state machine for partitioning linear CommonMark blocks into
-- heading-delimited 'ParsedSection's (segment lists accumulate in reverse order
-- before flushing).
data SectionGroupState
  = GroupingPreamble ![ProseSegment]
  | GroupingHeading !HeadingLevel !Text !Span ![ProseSegment]
  deriving stock (Eq, Show)

-- | Parse a CommonMark + GFM document in a single tagless-final pass, returning
-- heading-delimited sections of span-exact 'ProseSegment's, inline code spans,
-- and inline HTML suppression pragmas, or an explicit 'MarkdownParseError'.
parseCommonMarkDocument :: FilePath -> Text -> Either MarkdownParseError ParsedMarkdown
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
  in case runIdentity (commonmarkWith spec fp docText) of
       Left err ->
         Left (CommonMarkSyntaxError fp (T.pack (show err)))
       Right (CMBlocks rawBlocks) ->
         let resolvedCode =
               mapMaybe (extractInlineCode lineOffs) (concatMap blockInlinePieces rawBlocks)
             directives = extractDirectives fp lineOffs rawBlocks
             sections   = groupIntoSections fp lineOffs rawBlocks
         in Right ParsedMarkdown
              { pmSections   = sections
              , pmInlineCode = resolvedCode
              , pmDirectives = directives
              }
  where
    blockInlinePieces = \case
      BlkHeading _lvl (CMInlines ps) _rng  -> ps
      BlkSegment _kind (CMInlines ps) _rng -> ps
      BlkDirective {}                      -> []

    extractInlineCode lineOffs InlinePiece { ipKind, ipText, ipRange } = case ipKind of
      PieceCode ->
        let stripped = T.strip ipText
        in if T.null stripped
             then Nothing
             else Just (stripped, toSpan fp lineOffs ipRange)
      PieceText      -> Nothing
      PieceSpace     -> Nothing
      PieceMath      -> Nothing
      PieceDirective -> Nothing

extractDirectives :: FilePath -> Array Int Int -> [BlockItem] -> [SuppressionDirective]
extractDirectives fp lineOffs = concatMap fromBlock
  where
    fromBlock = \case
      BlkDirective rawTxt rng ->
        let sp = toSpan fp lineOffs rng
        in case parseDirectiveComment sp rawTxt of
             Just dir -> [dir]
             Nothing  -> []
      BlkHeading _lvl (CMInlines ps) _rng ->
        fromInlines ps
      BlkSegment _kind (CMInlines ps) _rng ->
        fromInlines ps

    fromInlines = mapMaybe extractInlineDir

    extractInlineDir InlinePiece { ipKind, ipText, ipRange } = case ipKind of
      PieceDirective ->
        parseDirectiveComment (toSpan fp lineOffs ipRange) ipText
      PieceText  -> Nothing
      PieceSpace -> Nothing
      PieceCode  -> Nothing
      PieceMath  -> Nothing

directiveScopeMap :: Map Text DirectiveScope
directiveScopeMap =
  Map.fromList
    [ ("strict-disable-file", DirDisableFile)
    , ("strict-disable-next-line", DirDisableNextLine)
    , ("strict-disable-line", DirDisableLine)
    , ("strict-disable", DirDisableBlock)
    , ("strict-enable", DirEnableBlock)
    ]

parseDirectiveComment :: Span -> Text -> Maybe SuppressionDirective
parseDirectiveComment sp rawHtml =
  let stripped = T.strip rawHtml
  in if "<!--" `T.isPrefixOf` stripped && "-->" `T.isSuffixOf` stripped
       then
         let inner = T.strip (T.drop 4 (T.dropEnd 3 stripped))
             -- Strip optional rationale introduced by `-- reason`
             beforeReason = fst (T.breakOn " --" inner)
             toks = filter (not . T.null) $
               T.words (T.map (\c -> if c == ',' then ' ' else c) beforeReason)
         in case toks of
              [] -> Nothing
              cmd : sels ->
                case Map.lookup (T.toCaseFold cmd) directiveScopeMap of
                  Just scope -> mk scope sels
                  Nothing    -> Nothing
       else Nothing
  where
    mk scope sels = Just SuppressionDirective
      { sdScope     = scope
      , sdSelectors = sels
      , sdLine      = posLine (spanStart sp)
      , sdSpan      = sp
      }

-- | Precompute 0-indexed character offset at the start of every 1-indexed line
-- (plus an EOF sentinel bounded by @T.length txt@) so Parsec @(line, col)@
-- pairs map to 'Pos' in O(1) time with strictly monotonic offsets.
buildLineOffsetTable :: Text -> Array Int Int
buildLineOffsetTable txt =
  let totalLen = T.length txt
      ls       = T.lines txt
      n        = length ls + 1
      offs     = scanl (\acc l -> min totalLen (acc + T.length l + 1)) 0 ls
  in listArray (1, n) offs

sourcePosToPos :: Array Int Int -> SourcePos -> Pos
sourcePosToPos lineOffs sp =
  let (minLn, maxLn) = bounds lineOffs
      clampedLn      = max minLn (min maxLn (sourceLine sp))
      rawCol         = max 1 (sourceColumn sp)
      baseOff        = lineOffs ! clampedLn
      maxOff         = lineOffs ! maxLn
      lineEndOff     =
        if clampedLn < maxLn
          then max baseOff (lineOffs ! (clampedLn + 1))
          else maxOff
      clampedOff     = min maxOff (min lineEndOff (baseOff + rawCol - 1))
      clampedCol     = max 1 (clampedOff - baseOff + 1)
  in Pos clampedLn clampedCol clampedOff

toConcreteSpan :: FilePath -> Array Int Int -> RangeLatch -> Maybe Span
toConcreteSpan fp lineOffs = \case
  RangeUnlatched ->
    Nothing
  RangeLatched (SourceRange pairs) ->
    case pairs of
      [] -> Nothing
      (pStart, pEnd) : rest ->
        let lastEnd = snd (NE.last ((pStart, pEnd) :| rest))
        in Just (Span fp (sourcePosToPos lineOffs pStart) (sourcePosToPos lineOffs lastEnd))

toSpan :: FilePath -> Array Int Int -> RangeLatch -> Span
toSpan fp lineOffs rl = case toConcreteSpan fp lineOffs rl of
  Just sp -> sp
  Nothing -> dummySpan fp

inlinesToPlainTitle :: CMInlines -> Text
inlinesToPlainTitle (CMInlines ps) =
  T.strip $ T.concat (map pieceTitleText ps)
  where
    pieceTitleText InlinePiece { ipKind, ipText } = case ipKind of
      PieceSpace     -> " "
      PieceDirective -> ""
      PieceText      -> ipText
      PieceCode      -> ipText
      PieceMath      -> ipText

-- | Group linear block items into heading-delimited 'ParsedSection's, omitting
-- attributed third-party `> blockQuote` segments and inline directives from prose.
groupIntoSections :: FilePath -> Array Int Int -> [BlockItem] -> [ParsedSection]
groupIntoSections fp lineOffs = go (GroupingPreamble [])
  where
    go :: SectionGroupState -> [BlockItem] -> [ParsedSection]
    go st [] =
      flushSection st
    go st (blk : rest) = case blk of
      BlkDirective {} ->
        go st rest
      BlkHeading lvl il rng ->
        let title   = inlinesToPlainTitle il
            hdrSpan = toSpan fp lineOffs rng
        in flushSection st <> go (GroupingHeading lvl title hdrSpan []) rest
      BlkSegment kind il rng ->
        case kind of
          -- Skip third-party attributed `> blockQuote` prose while keeping `> [!NOTE]` alerts!
          SegBlockQuote ->
            go st rest
          SegParagraph ->
            appendSeg kind il rng st rest
          SegListItem ->
            appendSeg kind il rng st rest
          SegAlert {} ->
            appendSeg kind il rng st rest
          SegTableCell ->
            appendSeg kind il rng st rest

    appendSeg :: SegmentKind -> CMInlines -> RangeLatch -> SectionGroupState -> [BlockItem] -> [ParsedSection]
    appendSeg kind il rng st rest =
      let segSpan = toSpan fp lineOffs rng
          pieces  = coalesceTouchingPieces fp lineOffs (unCMInlines il)
          seg     = ProseSegment kind segSpan pieces
      in if null pieces
           then go st rest
           else go (pushSeg seg st) rest

    pushSeg :: ProseSegment -> SectionGroupState -> SectionGroupState
    pushSeg seg = \case
      GroupingPreamble segsRev ->
        GroupingPreamble (seg : segsRev)
      GroupingHeading lvl title sp segsRev ->
        GroupingHeading lvl title sp (seg : segsRev)

    flushSection :: SectionGroupState -> [ParsedSection]
    flushSection = \case
      GroupingPreamble [] ->
        []
      GroupingPreamble segsRev ->
        [ ParsedSection
            { psecFile     = fp
            , psecHeader   = PreambleHeader
            , psecSegments = reverse segsRev
            }
        ]
      GroupingHeading lvl title sp segsRev ->
        [ ParsedSection
            { psecFile     = fp
            , psecHeader   = HeadingHeader lvl title sp
            , psecSegments = reverse segsRev
            }
        ]

data CoalesceAtom
  = AtomBarrier
  | AtomProse !(Maybe Span) !ProsePiece
  deriving stock (Eq, Show)

-- | Coalesce adjacent 'ProseText' runs emitted by CommonMark's fine-grained
-- symbol tokenizer (e.g. `"Node"` + `"."` + `"js"` or `"don"` + `"'"` + `"t"`)
-- ONLY when both pieces have concrete non-empty strictly contiguous spans
-- (`spanEnd a == spanStart b`) and identical focus flags!
coalesceTouchingPieces
  :: FilePath
  -> Array Int Int
  -> [InlinePiece]
  -> [ProsePiece]
coalesceTouchingPieces fp lineOffs rawPs =
  mergeAtoms (map toAtom rawPs)
  where
    toAtom InlinePiece { ipKind, ipText, ipFocused, ipRange } =
      let mConcreteSpan = toConcreteSpan fp lineOffs ipRange
          resolvedSpan  = case mConcreteSpan of
            Just sp -> sp
            Nothing -> dummySpan fp
      in case ipKind of
           PieceSpace     -> AtomBarrier
           PieceDirective -> AtomBarrier
           PieceText ->
             mkProseAtom mConcreteSpan resolvedSpan ProseText ipFocused ipText
           PieceCode ->
             mkProseAtom mConcreteSpan resolvedSpan ProseCode ipFocused ipText
           PieceMath ->
             mkProseAtom mConcreteSpan resolvedSpan ProseMath ipFocused ipText

    mkProseAtom mConcreteSpan resolvedSpan kind isFoc txt
      | T.null txt = AtomBarrier
      | otherwise =
          AtomProse mConcreteSpan ProsePiece
            { ppSpan    = resolvedSpan
            , ppKind    = kind
            , ppFocused = isFoc
            , ppText    = txt
            }

    mergeAtoms = \case
      [] -> []
      AtomBarrier : rest ->
        mergeAtoms rest
      AtomProse mSp1 p1 : rest ->
        case rest of
          [] ->
            [p1]
          AtomBarrier : restAfterBarrier ->
            p1 : mergeAtoms restAfterBarrier
          AtomProse mSp2 p2 : rest2 ->
            case canMergeProse (mSp1, p1) (mSp2, p2) of
              Just merged ->
                mergeAtoms (AtomProse (Just (ppSpan merged)) merged : rest2)
              Nothing ->
                p1 : mergeAtoms (AtomProse mSp2 p2 : rest2)

    canMergeProse (mSp1, p1) (mSp2, p2) =
      case mSp1 of
        Nothing -> Nothing
        Just s1 ->
          case mSp2 of
            Nothing -> Nothing
            Just s2 ->
              case ppKind p1 of
                ProseCode -> Nothing
                ProseMath -> Nothing
                ProseText ->
                  case ppKind p2 of
                    ProseCode -> Nothing
                    ProseMath -> Nothing
                    ProseText
                      | ppFocused p1 == ppFocused p2
                      , spanStart s1 /= spanEnd s1
                      , spanStart s2 /= spanEnd s2
                      , spanEnd s1 == spanStart s2 ->
                          Just ProsePiece
                            { ppSpan    = mergeSpan s1 s2
                            , ppKind    = ProseText
                            , ppFocused = ppFocused p1
                            , ppText    = ppText p1 <> ppText p2
                            }
                      | otherwise -> Nothing
