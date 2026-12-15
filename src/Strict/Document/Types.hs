{-# LANGUAGE NamedFieldPuns #-}

-- | Format-agnostic document intermediate representation shared across the
-- CommonMark and LaTeX frontends, preserving exact character-offset spans,
-- typographic focus, inline code literals, quantitative math witnesses,
-- citations and cross-references, and inline suppression directives.
module Strict.Document.Types
  ( DocumentFormat (..)
  , detectDocumentFormat
  , escapeLatexCodeText
  , formatInlineCode
  , HeadingLevel (..)
  , headingLevelToInt
  , parseHeadingLevel
  , clampHeadingLevel
  , SectionHeader (..)
  , ProseRefKind (..)
  , ProsePieceKind (..)
  , ProsePiece (..)
  , SegmentKind (..)
  , ProseSegment (..)
  , ParsedSection (..)
  , psecLevel
  , psecTitle
  , psecTitleSpan
  , DirectiveScope (..)
  , SuppressionDirective (..)
  , parseDirectiveBody
  , ParsedDocument (..)
  ) where

import Commonmark.Extensions (AlertType)
import Data.Char (toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span (Diagnostic, Pos (..), Span (..), dummySpan)
import System.FilePath (takeExtension)

-- | Source markup format of a target prose document.
data DocumentFormat
  = FormatMarkdown
  | FormatLaTeX
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Infer 'DocumentFormat' from a file path or @--stdin-filename@ extension.
detectDocumentFormat :: FilePath -> DocumentFormat
detectDocumentFormat fp =
  case map toLower (takeExtension fp) of
    ".tex"   -> FormatLaTeX
    ".latex" -> FormatLaTeX
    ".ltx"    -> FormatLaTeX
    _otherExt -> FormatMarkdown

-- | Escape TeX active characters when formatting an identifier inside @\texttt{...}@.
escapeLatexCodeText :: Text -> Text
escapeLatexCodeText = T.concatMap escOne
  where
    escOne :: Char -> Text
    escOne = \case
      '_'       -> "\\_"
      '%'       -> "\\%"
      '&'       -> "\\&"
      '#'       -> "\\#"
      '$'       -> "\\$"
      '{'       -> "\\{"
      '}'       -> "\\}"
      '\\'      -> "\\textbackslash{}"
      '^'       -> "\\textasciicircum{}"
      '~'       -> "\\textasciitilde{}"
      otherChar -> T.singleton otherChar

-- | Render an inline code symbol reference according to the document's markup format.
formatInlineCode :: DocumentFormat -> Text -> Text
formatInlineCode fmt sym = case fmt of
  FormatMarkdown -> "`" <> sym <> "`"
  FormatLaTeX    -> "\\texttt{" <> escapeLatexCodeText sym <> "}"

-- | Bounded hierarchical section heading levels (@1..6@).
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

-- | Clamp an out-of-range heading integer into @H1..H6@.
clampHeadingLevel :: Int -> HeadingLevel
clampHeadingLevel lvl = case parseHeadingLevel lvl of
  Just h  -> h
  Nothing -> if lvl < 1 then H1 else H6

-- | Algebraic section header distinguishing the synthetic document preamble
-- from explicit headings.
data SectionHeader
  = PreambleHeader
  | HeadingHeader !HeadingLevel !Text !Span
  deriving stock (Eq, Show)

-- | Syntactic and referential classification of LaTeX citations, cross-references,
-- and nominal macro atoms so CCG parses them grammatically without false code-quote lints.
data ProseRefKind
  = RefParentheticalCite -- ^ Parenthetical citation (\cite, \citep, \parencite, \autocite)
  | RefTextualCite       -- ^ Textual author citation (\citet, \textcite, \citeauthor)
  | RefCrossRef          -- ^ Symbolic cross-reference (\ref, \cref, \Cref, \autoref, \eqref)
  | RefNominalMacro      -- ^ Configured [latex] nominal_macros or opaque user macro
  deriving stock (Eq, Ord, Enum, Bounded, Show)

-- | Semantic provenance of retained prose pieces inside a 'ProseSegment'.
data ProsePieceKind
  = ProseText                -- ^ Verbatim 1-to-1 text slice scanned into surface tokens
  | ProseAtom                -- ^ Pre-spanned single surface token (such as TeX \% or \LaTeX)
  | ProseCode                -- ^ Inline code mention (`...` or \texttt{...} / \verb|...|)
  | ProseMath                -- ^ Inline or clause-embedded TeX math ($...$, \(...\), \[...\])
  | ProseRef !ProseRefKind   -- ^ Citation, cross-reference, or nominal macro atom
  deriving stock (Eq, Ord, Show)

-- | Resolved inline prose token span ready for morphosyntactic supertagging.
data ProsePiece = ProsePiece
  { ppSpan    :: !Span
  , ppKind    :: !ProsePieceKind
  , ppFocused :: !Bool
  , ppText    :: !Text
  }
  deriving stock (Eq, Show)

-- | Discourse attentional segment classification (Grosz & Sidner 1986).
data SegmentKind
  = SegParagraph
  | SegListItem
  | SegAlert !AlertType
  | SegTableCell
  | SegBlockQuote -- ^ Attributed or quoted discourse (exempt from authorial DRS blame)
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

-- | Section heading level (@1..6@ for headings, @0@ for preamble).
psecLevel :: ParsedSection -> Int
psecLevel ParsedSection { psecHeader } = case psecHeader of
  PreambleHeader               -> 0
  HeadingHeader lvl _title _sp -> headingLevelToInt lvl

-- | Section heading title (or @"(Preamble)"@ for document preamble).
psecTitle :: ParsedSection -> Text
psecTitle ParsedSection { psecHeader } = case psecHeader of
  PreambleHeader               -> "(Preamble)"
  HeadingHeader _lvl title _sp -> title

-- | Source span of the section heading (or 'dummySpan' for preamble).
psecTitleSpan :: ParsedSection -> Span
psecTitleSpan ParsedSection { psecFile, psecHeader } = case psecHeader of
  PreambleHeader               -> dummySpan psecFile
  HeadingHeader _lvl _title sp -> sp

-- | Scope of an inline suppression directive (@<!-- strict-... -->@ or @% strict-...@).
data DirectiveScope
  = DirDisableFile
  | DirDisableNextLine
  | DirDisableLine
  | DirDisableBlock
  | DirEnableBlock
  deriving stock (Eq, Ord, Show)

-- | Parsed inline suppression directive paired with its source coordinates.
data SuppressionDirective = SuppressionDirective
  { sdScope     :: !DirectiveScope
  , sdSelectors :: ![Text]
  , sdLine      :: !Int
  , sdSpan      :: !Span
  }
  deriving stock (Eq, Show)

directiveScopeMap :: Map Text DirectiveScope
directiveScopeMap =
  Map.fromList
    [ ("strict-disable-file", DirDisableFile)
    , ("strict-disable-next-line", DirDisableNextLine)
    , ("strict-disable-line", DirDisableLine)
    , ("strict-disable", DirDisableBlock)
    , ("strict-enable", DirEnableBlock)
    ]

-- | Parse the interior text of a comment body (after stripping @<!-- ... -->@
-- or leading @%@) into a 'SuppressionDirective' if it begins with a recognized
-- @strict-*@ directive keyword.
parseDirectiveBody :: Span -> Text -> Maybe SuppressionDirective
parseDirectiveBody sp rawInner =
  let inner = T.strip rawInner
      beforeReason = fst (T.breakOn " --" inner)
      toks = filter (not . T.null) $
        T.words (T.map (\c -> if c == ',' then ' ' else c) beforeReason)
  in case toks of
       [] -> Nothing
       cmd : sels ->
         case Map.lookup (T.toCaseFold cmd) directiveScopeMap of
           Just scope ->
             Just SuppressionDirective
               { sdScope     = scope
               , sdSelectors = sels
               , sdLine      = posLine (spanStart sp)
               , sdSpan      = sp
               }
           Nothing -> Nothing

-- | Format-normalized parsed document returned by any STRICT document frontend.
data ParsedDocument = ParsedDocument
  { pdFormat      :: !DocumentFormat
  , pdSections    :: ![ParsedSection]
  , pdInlineCode  :: ![(Text, Span)]
  , pdDirectives  :: ![SuppressionDirective]
  , pdDiagnostics :: ![Diagnostic]
  }
  deriving stock (Eq, Show)
