{-# LANGUAGE NamedFieldPuns #-}

-- | Zero-expansion, span-exact modal LaTeX frontend for STRICT.
--
-- Architecture:
--   1. Modal Lexer & Structural CST: scans verbatim commands (\verb, \lstinline,
--      \mintinline), raw non-prose environments (verbatim, lstlisting, minted,
--      tikzpicture), math delimiters ($...$, $$...$$, \(...\), \[...\], equation,
--      align), and % comments before balancing {...} groups and \begin/\end pairs.
--      Every 'TexText' leaf retains a 1-to-1 character slice of the original buffer
--      so downstream token scanning and right-to-left --fix splicing never drift.
--   2. Linguistic Lowering Pass: maps sectioning commands (\title, \chapter,
--      \section..\subparagraph), inline code (\texttt, \verb), Roothian focus
--      (\emph, \textit, \textbf), quantitative math witnesses, grammatical
--      citations and cross-references (\cite, \citep, \citet, \ref, \cref),
--      out-of-band footnotes and captions, lists, tables, block quotes, and
--      % strict-disable* directives into 'ParsedDocument', while emitting
--      'E104_OpaqueMacro' info diagnostics for undeclared user macros.
module Strict.LaTeX.Parser
  ( LaTeXParseError (..)
  , latexErrorSpan
  , renderLaTeXParseError
  , MathDelimiter (..)
  , TexNode (..)
  , parseLaTeXNodes
  , parseLaTeXDocument
  , parseLaTeXDocumentWith
  ) where

import Data.Char (isAlpha, isSpace)
import qualified Data.List as L
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config
  ( LatexMacroRole (..)
  , LatexPolicy (..)
  , emptyLatexPolicy
  )
import Strict.Document.Types
import Strict.Types.Span
  ( Diagnostic (..)
  , LintCode (..)
  , Pos (..)
  , Severity (..)
  , Span (..)
  , dummySpan
  , mergeSpan
  )

-- | Explicit sum of structural and lexical failures encountered while parsing LaTeX.
data LaTeXParseError
  = UnclosedBrace !Span
  | UnexpectedClosingBrace !Span
  | UnclosedMath !Text !Span
  | UnexpectedClosingMath !Text !Span
  | UnclosedVerbatim !Text !Span
  | MalformedVerbCommand !Span
  | MissingEnvironmentName !Text !Span
  | UnclosedEnvironment !Text !Span
  | MismatchedEnvironment !Text !Span !Text !Span
  deriving stock (Eq, Show)

-- | Extract the primary source 'Span' pinpointing a 'LaTeXParseError'.
latexErrorSpan :: LaTeXParseError -> Span
latexErrorSpan = \case
  UnclosedBrace sp                          -> sp
  UnexpectedClosingBrace sp                 -> sp
  UnclosedMath _delim sp                    -> sp
  UnexpectedClosingMath _delim sp           -> sp
  UnclosedVerbatim _cmd sp                  -> sp
  MalformedVerbCommand sp                   -> sp
  MissingEnvironmentName _cmd sp            -> sp
  UnclosedEnvironment _env sp               -> sp
  MismatchedEnvironment _open _osp _cl endS -> endS

-- | Render a 'LaTeXParseError' into human-readable compiler diagnostic text.
renderLaTeXParseError :: LaTeXParseError -> Text
renderLaTeXParseError = \case
  UnclosedBrace sp ->
    locPrefix sp <> "unclosed '{' brace group"
  UnexpectedClosingBrace sp ->
    locPrefix sp <> "unexpected closing '}' without matching '{'"
  UnclosedMath delim sp ->
    locPrefix sp <> "unclosed TeX math delimiter \"" <> delim <> "\""
  UnexpectedClosingMath delim sp ->
    locPrefix sp <> "unexpected closing math delimiter \"" <> delim <> "\""
  UnclosedVerbatim cmd sp ->
    locPrefix sp <> "unclosed verbatim construct \"" <> cmd <> "\""
  MalformedVerbCommand sp ->
    locPrefix sp <> "malformed \\verb command (missing delimiter character)"
  MissingEnvironmentName cmd sp ->
    locPrefix sp <> "missing {environment} name after " <> cmd
  UnclosedEnvironment env sp ->
    locPrefix sp <> "unclosed LaTeX environment \\begin{" <> env <> "}"
  MismatchedEnvironment openEnv openSp closeEnv closeSp ->
    locPrefix closeSp
      <> "mismatched LaTeX environment: \\begin{"
      <> openEnv
      <> "} at line "
      <> T.pack (show (posLine (spanStart openSp)))
      <> " closed by \\end{"
      <> closeEnv
      <> "}"
  where
    locPrefix Span { spanFile, spanStart = Pos { posLine, posCol } } =
      "LaTeX syntax error in \""
        <> T.pack spanFile
        <> "\" at "
        <> T.pack (show posLine)
        <> ":"
        <> T.pack (show posCol)
        <> ": "

-- | Delimiter provenance of a scanned TeX math region.
data MathDelimiter
  = MathDollar
  | MathDoubleDollar
  | MathParen
  | MathBracket
  | MathEnv !Text
  deriving stock (Eq, Show)

-- | Span-exact concrete syntax tree node for LaTeX documents.
data TexNode
  = TexText !Span !Text
  | TexSpace !Span !Bool
  | TexParBreak !Span
  | TexTilde !Span
  | TexAmpersand !Span
  | TexBracketChar !Span !Char
  | TexRowBreak !Span
  | TexLigature !Span !Text
  | TexEscapeChar !Span !Char
  | TexComment !Span !Text
  | TexVerb !Span !Text
  | TexMath !Span !MathDelimiter !Text
  | TexBraceGroup !Span ![TexNode]
  | TexCommand !Span !Text !Bool
  | TexEnv !Span !Text ![TexNode]
  | TexRawEnv !Span !Text !Text
  deriving stock (Eq, Show)

texNodeSpan :: TexNode -> Span
texNodeSpan = \case
  TexText sp _txt           -> sp
  TexSpace sp _nl           -> sp
  TexParBreak sp            -> sp
  TexTilde sp               -> sp
  TexAmpersand sp           -> sp
  TexBracketChar sp _ch     -> sp
  TexRowBreak sp            -> sp
  TexLigature sp _txt       -> sp
  TexEscapeChar sp _ch      -> sp
  TexComment sp _txt        -> sp
  TexVerb sp _txt           -> sp
  TexMath sp _delim _txt    -> sp
  TexBraceGroup sp _nodes   -> sp
  TexCommand sp _nm _star   -> sp
  TexEnv sp _env _nodes     -> sp
  TexRawEnv sp _env _raw    -> sp

data TexCursor = TexCursor
  { tcFile  :: !FilePath
  , tcPos   :: !Pos
  , tcInput :: !Text
  }
  deriving stock (Eq, Show)

advancePosChar :: Pos -> Char -> Pos
advancePosChar Pos { posLine, posCol, posOffset } c
  | c == '\n' = Pos (posLine + 1) 1 (posOffset + 1)
  | otherwise = Pos posLine (posCol + 1) (posOffset + 1)

stepCursor :: TexCursor -> Maybe (Char, TexCursor)
stepCursor TexCursor { tcFile, tcPos, tcInput } =
  case T.uncons tcInput of
    Nothing -> Nothing
    Just (c, rest) ->
      Just
        ( c
        , TexCursor
            { tcFile  = tcFile
            , tcPos   = advancePosChar tcPos c
            , tcInput = rest
            }
        )

advanceCursorN :: Int -> TexCursor -> TexCursor
advanceCursorN n cur
  | n <= 0 = cur
  | otherwise = case stepCursor cur of
      Nothing        -> cur
      Just (_c, nxt) -> advanceCursorN (n - 1) nxt

spanBetween :: FilePath -> Pos -> Pos -> Span
spanBetween = Span

-- | Modal stop condition when recursively lexing nested groups and environments.
data ScanScope
  = ScopeTopLevel
  | ScopeBrace !Span
  | ScopeEnv !Text !Span
  deriving stock (Eq, Show)

data ScopeTerminator
  = TermEOF
  | TermCloseBrace !Span
  | TermEndEnv !Text !Span !Span
  deriving stock (Eq, Show)

builtinRawEnvironments :: Set Text
builtinRawEnvironments =
  Set.fromList
    [ "verbatim"
    , "verbatim*"
    , "Verbatim"
    , "BVerbatim"
    , "LVerbatim"
    , "lstlisting"
    , "minted"
    , "comment"
    , "filecontents"
    , "filecontents*"
    , "tikzpicture"
    , "pgfpicture"
    , "asy"
    , "gnuplot"
    , "luacode"
    , "luacode*"
    , "pycode"
    ]

builtinMathEnvironments :: Set Text
builtinMathEnvironments =
  Set.fromList
    [ "equation"
    , "equation*"
    , "align"
    , "align*"
    , "aligned"
    , "gather"
    , "gather*"
    , "multline"
    , "multline*"
    , "flalign"
    , "flalign*"
    , "alignat"
    , "alignat*"
    , "eqnarray"
    , "eqnarray*"
    , "displaymath"
    , "math"
    ]

isHorizontalSpace :: Char -> Bool
isHorizontalSpace c = c == ' ' || c == '\t' || c == '\r'

-- | Parse a LaTeX source buffer into span-exact structural 'TexNode's.
parseLaTeXNodes :: LatexPolicy -> FilePath -> Text -> Either LaTeXParseError [TexNode]
parseLaTeXNodes latexPol fp docText = do
  let initCur = TexCursor
        { tcFile  = fp
        , tcPos   = Pos 1 1 0
        , tcInput = docText
        }
  (nodes, term, _endCur) <- scanNodes ScopeTopLevel [] initCur
  case term of
    TermEOF ->
      Right nodes
    TermCloseBrace closeSp ->
      Left (UnexpectedClosingBrace closeSp)
    TermEndEnv closeEnv _cmdSp endSp ->
      Left (MismatchedEnvironment "<document>" (dummySpan fp) closeEnv endSp)
  where
    isRawEnvName :: Text -> Bool
    isRawEnvName env =
      Set.member env builtinRawEnvironments
      || Set.member env (lxpIgnoreEnvironments latexPol)

    scanNodes
      :: ScanScope
      -> [TexNode]
      -> TexCursor
      -> Either LaTeXParseError ([TexNode], ScopeTerminator, TexCursor)
    scanNodes scope accRev cur =
      -- At column 1, check whether the current line is completely blank (paragraph break!)
      if posCol (tcPos cur) == 1
        then case consumeBlankLines cur of
          Just (afterBlank, hadBlank) | hadBlank ->
            let sp = spanBetween fp (tcPos cur) (tcPos afterBlank)
            in scanNodes scope (TexParBreak sp : accRev) afterBlank
          Just {} -> scanStep scope accRev cur
          Nothing -> scanStep scope accRev cur
        else scanStep scope accRev cur

    scanStep
      :: ScanScope
      -> [TexNode]
      -> TexCursor
      -> Either LaTeXParseError ([TexNode], ScopeTerminator, TexCursor)
    scanStep scope accRev cur =
      case T.uncons (tcInput cur) of
        Nothing ->
          case scope of
            ScopeTopLevel ->
              Right (reverse accRev, TermEOF, cur)
            ScopeBrace openSp ->
              Left (UnclosedBrace openSp)
            ScopeEnv envName openSp ->
              Left (UnclosedEnvironment envName openSp)

        Just (c, _rest)
          | c == '%' -> do
              let (commentBody, afterComment) = scanCommentLine cur
                  commentSp = spanBetween fp (tcPos cur) (tcPos afterComment)
                  afterNewline = case stepCursor afterComment of
                    Just (nlCh, nxt) | nlCh == '\n' -> nxt
                    Just {} -> afterComment
                    Nothing -> afterComment
              scanNodes scope (TexComment commentSp commentBody : accRev) afterNewline

          | c == '\n' ->
              case stepCursor cur of
                Nothing ->
                  scanNodes scope accRev cur
                Just (_nl, afterFirstNl) ->
                  case consumeBlankLines afterFirstNl of
                    Just (afterBlanks, True) ->
                      let sp = spanBetween fp (tcPos cur) (tcPos afterBlanks)
                      in scanNodes scope (TexParBreak sp : accRev) afterBlanks
                    Just {} ->
                      let sp = spanBetween fp (tcPos cur) (tcPos afterFirstNl)
                      in scanNodes scope (TexSpace sp True : accRev) afterFirstNl
                    Nothing ->
                      let sp = spanBetween fp (tcPos cur) (tcPos afterFirstNl)
                      in scanNodes scope (TexSpace sp True : accRev) afterFirstNl

          | isHorizontalSpace c ->
              let afterSpaces = consumeHorizontalSpaces cur
                  sp = spanBetween fp (tcPos cur) (tcPos afterSpaces)
              in scanNodes scope (TexSpace sp False : accRev) afterSpaces

          | c == '{' -> do
              let afterOpen = advanceCursorN 1 cur
                  openSp    = spanBetween fp (tcPos cur) (tcPos afterOpen)
              (innerNodes, innerTerm, afterGroup) <- scanNodes (ScopeBrace openSp) [] afterOpen
              case innerTerm of
                TermCloseBrace closeSp ->
                  let grpSp = mergeSpan openSp closeSp
                  in scanNodes scope (TexBraceGroup grpSp innerNodes : accRev) afterGroup
                TermEOF ->
                  Left (UnclosedBrace openSp)
                TermEndEnv {} ->
                  Left (UnclosedBrace openSp)

          | c == '}' ->
              let afterClose = advanceCursorN 1 cur
                  closeSp    = spanBetween fp (tcPos cur) (tcPos afterClose)
              in case scope of
                   ScopeBrace {} ->
                     Right (reverse accRev, TermCloseBrace closeSp, afterClose)
                   ScopeTopLevel ->
                     Left (UnexpectedClosingBrace closeSp)
                   ScopeEnv {} ->
                     Left (UnexpectedClosingBrace closeSp)

          | c == '~' ->
              let afterTilde = advanceCursorN 1 cur
                  sp         = spanBetween fp (tcPos cur) (tcPos afterTilde)
              in scanNodes scope (TexTilde sp : accRev) afterTilde

          | c == '&' ->
              let afterAmp = advanceCursorN 1 cur
                  sp       = spanBetween fp (tcPos cur) (tcPos afterAmp)
              in scanNodes scope (TexAmpersand sp : accRev) afterAmp

          | c == '[' || c == ']' ->
              let afterBrk = advanceCursorN 1 cur
                  sp       = spanBetween fp (tcPos cur) (tcPos afterBrk)
              in scanNodes scope (TexBracketChar sp c : accRev) afterBrk

          | "---" `T.isPrefixOf` tcInput cur ->
              let afterDash = advanceCursorN 3 cur
                  sp = spanBetween fp (tcPos cur) (tcPos afterDash)
              in scanNodes scope (TexLigature sp "---" : accRev) afterDash

          | "``" `T.isPrefixOf` tcInput cur ->
              let afterQuote = advanceCursorN 2 cur
                  sp = spanBetween fp (tcPos cur) (tcPos afterQuote)
              in scanNodes scope (TexLigature sp "\"" : accRev) afterQuote

          | "''" `T.isPrefixOf` tcInput cur ->
              let afterQuote = advanceCursorN 2 cur
                  sp = spanBetween fp (tcPos cur) (tcPos afterQuote)
              in scanNodes scope (TexLigature sp "\"" : accRev) afterQuote

          | "$$" `T.isPrefixOf` tcInput cur -> do
              let openCur = advanceCursorN 2 cur
                  openSp  = spanBetween fp (tcPos cur) (tcPos openCur)
              (mathBody, afterClose) <- scanDoubleDollarMath openSp openCur
              let fullSp = spanBetween fp (tcPos cur) (tcPos afterClose)
              scanNodes scope (TexMath fullSp MathDoubleDollar mathBody : accRev) afterClose

          | c == '$' -> do
              let openCur = advanceCursorN 1 cur
                  openSp  = spanBetween fp (tcPos cur) (tcPos openCur)
              (mathBody, afterClose) <- scanSingleDollarMath openSp openCur
              let fullSp = spanBetween fp (tcPos cur) (tcPos afterClose)
              scanNodes scope (TexMath fullSp MathDollar mathBody : accRev) afterClose

          | c == '\\' ->
              scanBackslash scope accRev cur

          | otherwise ->
              let (plainSlice, afterPlain) = scanPlainTextRun cur
                  sp = spanBetween fp (tcPos cur) (tcPos afterPlain)
              in scanNodes scope (TexText sp plainSlice : accRev) afterPlain

    scanBackslash
      :: ScanScope
      -> [TexNode]
      -> TexCursor
      -> Either LaTeXParseError ([TexNode], ScopeTerminator, TexCursor)
    scanBackslash scope accRev cur =
      let afterBs = advanceCursorN 1 cur
      in case T.uncons (tcInput afterBs) of
           Nothing ->
             let sp = spanBetween fp (tcPos cur) (tcPos afterBs)
             in scanNodes scope (TexSpace sp False : accRev) afterBs
           Just (nxt, _afterNxt)
             | nxt == '\\' ->
                 let afterSlashes = advanceCursorN 1 afterBs
                     afterRowBrk  = consumeOptionalRowBreakArgs afterSlashes
                     sp           = spanBetween fp (tcPos cur) (tcPos afterRowBrk)
                 in scanNodes scope (TexRowBreak sp : accRev) afterRowBrk

             | nxt `elem` ['%', '_', '&', '#', '$', '{', '}'] ->
                 let afterEsc = advanceCursorN 1 afterBs
                     sp       = spanBetween fp (tcPos cur) (tcPos afterEsc)
                 in scanNodes scope (TexEscapeChar sp nxt : accRev) afterEsc

             | nxt == '(' -> do
                 let openCur = advanceCursorN 1 afterBs
                     openSp  = spanBetween fp (tcPos cur) (tcPos openCur)
                 (mathBody, afterClose) <- scanEscapedDelimMath "\\(" "\\)" openSp openCur
                 let fullSp = spanBetween fp (tcPos cur) (tcPos afterClose)
                 scanNodes scope (TexMath fullSp MathParen mathBody : accRev) afterClose

             | nxt == '[' -> do
                 let openCur = advanceCursorN 1 afterBs
                     openSp  = spanBetween fp (tcPos cur) (tcPos openCur)
                 (mathBody, afterClose) <- scanEscapedDelimMath "\\[" "\\]" openSp openCur
                 let fullSp = spanBetween fp (tcPos cur) (tcPos afterClose)
                 scanNodes scope (TexMath fullSp MathBracket mathBody : accRev) afterClose

             | nxt == ')' ->
                 let afterClose = advanceCursorN 1 afterBs
                     sp = spanBetween fp (tcPos cur) (tcPos afterClose)
                 in Left (UnexpectedClosingMath "\\)" sp)

             | nxt == ']' ->
                 let afterClose = advanceCursorN 1 afterBs
                     sp = spanBetween fp (tcPos cur) (tcPos afterClose)
                 in Left (UnexpectedClosingMath "\\]" sp)

             | nxt `elem` [' ', '\t', '\n', ',', '\x3b', ':', '!'] ->
                 let afterSp = advanceCursorN 1 afterBs
                     sp      = spanBetween fp (tcPos cur) (tcPos afterSp)
                 in scanNodes scope (TexSpace sp (nxt == '\n') : accRev) afterSp

             | nxt `elem` ['/', '@', '-'] ->
                 -- Zero-width italic correction \/, space-factor \@, or discretionary hyphen \-
                 let afterCtrl = advanceCursorN 1 afterBs
                 in scanNodes scope accRev afterCtrl

             | nxt `elem` ['\'', '`', '^', '"', '~', '=', '.'] ->
                 let afterAcc = advanceCursorN 1 afterBs
                     sp       = spanBetween fp (tcPos cur) (tcPos afterAcc)
                 in scanNodes scope (TexCommand sp (T.singleton nxt) False : accRev) afterAcc

             | isAlpha nxt -> do
                 let wordLen    = T.length (T.takeWhile isAlpha (tcInput afterBs))
                     cmdName    = T.take wordLen (tcInput afterBs)
                     afterWord  = advanceCursorN wordLen afterBs
                     (isStar, afterCmd) =
                       case T.uncons (tcInput afterWord) of
                         Just ('*', _rest) -> (True, advanceCursorN 1 afterWord)
                         Just {}           -> (False, afterWord)
                         Nothing           -> (False, afterWord)
                     cmdSp = spanBetween fp (tcPos cur) (tcPos afterCmd)
                 handleControlWord scope accRev cur cmdSp cmdName isStar afterCmd

             | otherwise ->
                 let afterSym = advanceCursorN 1 afterBs
                     sp       = spanBetween fp (tcPos cur) (tcPos afterSym)
                 in scanNodes scope (TexEscapeChar sp nxt : accRev) afterSym

    handleControlWord
      :: ScanScope
      -> [TexNode]
      -> TexCursor
      -> Span
      -> Text
      -> Bool
      -> TexCursor
      -> Either LaTeXParseError ([TexNode], ScopeTerminator, TexCursor)
    handleControlWord scope accRev startCur cmdSp cmdName isStar afterCmd
      | cmdName == "verb" = do
          (rawCode, afterVerb) <- scanVerbLiteral cmdSp afterCmd
          let fullSp = spanBetween fp (tcPos startCur) (tcPos afterVerb)
          scanNodes scope (TexVerb fullSp rawCode : accRev) afterVerb

      | cmdName == "lstinline" = do
          let afterOpt = skipRawBracketOption afterCmd
          (rawCode, afterInline) <- scanDelimOrBraceVerb "\\lstinline" cmdSp afterOpt
          let fullSp = spanBetween fp (tcPos startCur) (tcPos afterInline)
          scanNodes scope (TexVerb fullSp rawCode : accRev) afterInline

      | cmdName == "mintinline" = do
          let afterOpt = skipRawBracketOption afterCmd
          afterLang <- skipRequiredRawBraceArg "\\mintinline" cmdSp afterOpt
          (rawCode, afterInline) <- scanDelimOrBraceVerb "\\mintinline" cmdSp afterLang
          let fullSp = spanBetween fp (tcPos startCur) (tcPos afterInline)
          scanNodes scope (TexVerb fullSp rawCode : accRev) afterInline

      | cmdName `elem` ["newcommand", "renewcommand", "providecommand", "DeclareRobustCommand", "DeclareMathOperator"] = do
          afterDef <- skipModalCommandDef 1 afterCmd
          scanNodes scope accRev afterDef

      | cmdName `elem` ["newenvironment", "renewenvironment"] = do
          afterDef <- skipModalCommandDef 2 afterCmd
          scanNodes scope accRev afterDef

      | cmdName `elem` ["def", "gdef", "edef", "xdef"] = do
          afterDef <- skipModalTeXDef afterCmd
          scanNodes scope accRev afterDef

      | cmdName == "begin" && not isStar = do
          (envName, afterEnvArg) <- readEnvironmentName "\\begin" cmdSp afterCmd
          let openEnvSp = spanBetween fp (tcPos startCur) (tcPos afterEnvArg)
          if isRawEnvName envName
            then do
              (rawBody, afterEnd) <- scanRawEnvironmentBody envName openEnvSp afterEnvArg
              let fullSp = spanBetween fp (tcPos startCur) (tcPos afterEnd)
              scanNodes scope (TexRawEnv fullSp envName rawBody : accRev) afterEnd
            else if Set.member envName builtinMathEnvironments
              then do
                (mathBody, afterEnd) <- scanRawEnvironmentBody envName openEnvSp afterEnvArg
                let fullSp = spanBetween fp (tcPos startCur) (tcPos afterEnd)
                scanNodes scope (TexMath fullSp (MathEnv envName) mathBody : accRev) afterEnd
              else do
                (envNodes, envTerm, afterEnd) <- scanNodes (ScopeEnv envName openEnvSp) [] afterEnvArg
                case envTerm of
                  TermEndEnv closeName _endCmdSp endSp
                    | closeName == envName ->
                        let fullSp = mergeSpan openEnvSp endSp
                        in scanNodes scope (TexEnv fullSp envName envNodes : accRev) afterEnd
                    | otherwise ->
                        Left (MismatchedEnvironment envName openEnvSp closeName endSp)
                  TermCloseBrace closeSp ->
                    Left (UnexpectedClosingBrace closeSp)
                  TermEOF ->
                    Left (UnclosedEnvironment envName openEnvSp)

      | cmdName == "end" && not isStar = do
          (endName, afterEndArg) <- readEnvironmentName "\\end" cmdSp afterCmd
          let endSp = spanBetween fp (tcPos startCur) (tcPos afterEndArg)
          case scope of
            ScopeEnv {} ->
              Right (reverse accRev, TermEndEnv endName cmdSp endSp, afterEndArg)
            ScopeBrace openBraceSp ->
              Left (UnclosedBrace openBraceSp)
            ScopeTopLevel ->
              Left (MismatchedEnvironment "<document>" (dummySpan fp) endName endSp)

      | otherwise =
          scanNodes scope (TexCommand cmdSp cmdName isStar : accRev) afterCmd

-- =============================================================================
-- Low-Level Modal Scanners
-- =============================================================================

consumeHorizontalSpaces :: TexCursor -> TexCursor
consumeHorizontalSpaces cur =
  let n = T.length (T.takeWhile isHorizontalSpace (tcInput cur))
  in advanceCursorN n cur

-- | Starting at column 1, consume one or more consecutive whitespace-only blank lines.
consumeBlankLines :: TexCursor -> Maybe (TexCursor, Bool)
consumeBlankLines = go False
  where
    go :: Bool -> TexCursor -> Maybe (TexCursor, Bool)
    go consumedAny cur =
      let afterH = consumeHorizontalSpaces cur
      in case stepCursor afterH of
           Just (ch, afterNl)
             | ch == '\n' ->
                 go True afterNl
             | otherwise ->
                 if consumedAny then Just (cur, True) else Nothing
           Nothing ->
             if consumedAny then Just (afterH, True) else Nothing

scanCommentLine :: TexCursor -> (Text, TexCursor)
scanCommentLine cur =
  let afterPct  = advanceCursorN 1 cur
      body      = T.takeWhile (/= '\n') (tcInput afterPct)
      afterBody = advanceCursorN (T.length body) afterPct
  in (body, afterBody)

consumeOptionalRowBreakArgs :: TexCursor -> TexCursor
consumeOptionalRowBreakArgs cur0 =
  let cur1 = case T.uncons (tcInput cur0) of
        Just (ch, _rest) | ch == '*' -> advanceCursorN 1 cur0
        Just {}                      -> cur0
        Nothing                      -> cur0
      cur2 = consumeHorizontalSpaces cur1
  in case T.uncons (tcInput cur2) of
       Just (ch, _rest) | ch == '[' -> skipRawBracketOption cur2
       Just {}                      -> cur1
       Nothing                      -> cur1

skipRawBracketOption :: TexCursor -> TexCursor
skipRawBracketOption cur0 =
  let cur1 = consumeHorizontalSpaces cur0
  in case T.uncons (tcInput cur1) of
       Just (ch, _rest)
         | ch == '[' ->
             case scanBalancedBracket cur1 of
               Just afterBrk -> afterBrk
               Nothing       -> cur0
       Just {} -> cur0
       Nothing -> cur0
  where
    scanBalancedBracket :: TexCursor -> Maybe TexCursor
    scanBalancedBracket openCur =
      go (0 :: Int) (advanceCursorN 1 openCur)

    go :: Int -> TexCursor -> Maybe TexCursor
    go braceDepth cur = case T.uncons (tcInput cur) of
      Nothing -> Nothing
      Just (c, _rest)
        | c == '\n' -> Nothing
        | c == '\\' ->
            let afterBs = advanceCursorN 1 cur
            in case stepCursor afterBs of
                 Nothing         -> Nothing
                 Just (_esc, nx) -> go braceDepth nx
        | c == '{' ->
            go (braceDepth + 1) (advanceCursorN 1 cur)
        | c == '}' ->
            go (max 0 (braceDepth - 1)) (advanceCursorN 1 cur)
        | c == ']' && braceDepth == 0 ->
            Just (advanceCursorN 1 cur)
        | otherwise ->
            go braceDepth (advanceCursorN 1 cur)

skipRequiredRawBraceArg :: Text -> Span -> TexCursor -> Either LaTeXParseError TexCursor
skipRequiredRawBraceArg cmdLabel cmdSp cur0 =
  let cur1 = consumeHorizontalSpaces cur0
  in case T.uncons (tcInput cur1) of
       Just (ch, _rest)
         | ch == '{' ->
             let openSp = spanBetween (tcFile cur1) (tcPos cur1) (tcPos (advanceCursorN 1 cur1))
             in go openSp (1 :: Int) (advanceCursorN 1 cur1)
       Just {} -> Left (UnclosedVerbatim cmdLabel cmdSp)
       Nothing -> Left (UnclosedVerbatim cmdLabel cmdSp)
  where
    go :: Span -> Int -> TexCursor -> Either LaTeXParseError TexCursor
    go openSp depth cur = case T.uncons (tcInput cur) of
      Nothing -> Left (UnclosedBrace openSp)
      Just (c, _rest)
        | c == '%' ->
            let (_commentBody, afterComment) = scanCommentLine cur
                afterNl = case stepCursor afterComment of
                  Just (nlCh, nx) | nlCh == '\n' -> nx
                  Just {} -> afterComment
                  Nothing -> afterComment
            in go openSp depth afterNl
        | c == '\\' ->
            let afterBs = advanceCursorN 1 cur
            in case stepCursor afterBs of
                 Nothing         -> Left (UnclosedBrace openSp)
                 Just (_esc, nx) -> go openSp depth nx
        | c == '{' ->
            go openSp (depth + 1) (advanceCursorN 1 cur)
        | c == '}' ->
            let nxt = advanceCursorN 1 cur
            in if depth <= 1
                 then Right nxt
                 else go openSp (depth - 1) nxt
        | otherwise ->
            go openSp depth (advanceCursorN 1 cur)

skipWhitespaceAndComments :: TexCursor -> TexCursor
skipWhitespaceAndComments cur =
  case T.uncons (tcInput cur) of
    Nothing -> cur
    Just (c, _rest)
      | isSpace c ->
          skipWhitespaceAndComments (advanceCursorN 1 cur)
      | c == '%' ->
          let (_body, afterComment) = scanCommentLine cur
              afterNl = case stepCursor afterComment of
                Just (nlCh, nx) | nlCh == '\n' -> nx
                Just {} -> afterComment
                Nothing -> afterComment
          in skipWhitespaceAndComments afterNl
      | otherwise -> cur

skipOptionalRawBraceGroup :: TexCursor -> Either LaTeXParseError (Maybe TexCursor)
skipOptionalRawBraceGroup cur0 =
  let cur = skipWhitespaceAndComments cur0
  in case T.uncons (tcInput cur) of
       Just (ch, _rest)
         | ch == '{' ->
             let openSp = spanBetween (tcFile cur) (tcPos cur) (tcPos (advanceCursorN 1 cur))
             in Just <$> skipRequiredRawBraceArg "\\newcommand" openSp cur
       Just {} -> Right Nothing
       Nothing -> Right Nothing

skipAllRawBracketOptions :: TexCursor -> TexCursor
skipAllRawBracketOptions cur0 =
  let cur1 = skipWhitespaceAndComments cur0
      cur2 = skipRawBracketOption cur1
  in if posOffset (tcPos cur2) > posOffset (tcPos cur1)
       then skipAllRawBracketOptions cur2
       else cur0

-- | Modally skip `\newcommand`, `\renewcommand`, `\newenvironment`, etc. so
-- unexpanded `\begin{...}` or `\end{...}` inside macro bodies (such as IEEEtran's
-- `\newcommand{\linebreakand}{\end{@IEEEauthorhalign}...\begin{@IEEEauthorhalign}}`)
-- never corrupt active environment scopes.
skipModalCommandDef :: Int -> TexCursor -> Either LaTeXParseError TexCursor
skipModalCommandDef numBodies cur0 = do
  let cur1 = skipWhitespaceAndComments cur0
  afterTarget <- case T.uncons (tcInput cur1) of
    Just (ch, _rest)
      | ch == '{' -> do
          mAfter <- skipOptionalRawBraceGroup cur1
          pure $ case mAfter of
            Just nx -> nx
            Nothing -> cur1
      | ch == '\\' ->
          let afterBs = advanceCursorN 1 cur1
              wLen    = T.length (T.takeWhile isAlpha (tcInput afterBs))
          in pure (advanceCursorN (max 1 wLen) afterBs)
    Just {} -> pure cur1
    Nothing -> pure cur1
  let afterOpts = skipAllRawBracketOptions afterTarget
  consumeBodies numBodies afterOpts
  where
    consumeBodies :: Int -> TexCursor -> Either LaTeXParseError TexCursor
    consumeBodies k cur
      | k <= 0 = Right cur
      | otherwise = do
          mNext <- skipOptionalRawBraceGroup cur
          case mNext of
            Just nx -> consumeBodies (k - 1) nx
            Nothing -> Right cur

skipModalTeXDef :: TexCursor -> Either LaTeXParseError TexCursor
skipModalTeXDef cur0 = do
  let cur1 = skipWhitespaceAndComments cur0
      afterTarget = case T.uncons (tcInput cur1) of
        Just (ch, _rest)
          | ch == '\\' ->
              let afterBs = advanceCursorN 1 cur1
                  wLen    = T.length (T.takeWhile isAlpha (tcInput afterBs))
              in advanceCursorN (max 1 wLen) afterBs
        Just {} -> cur1
        Nothing -> cur1
      atBody = advanceToOpenBrace afterTarget
  mAfterBody <- skipOptionalRawBraceGroup atBody
  pure $ case mAfterBody of
    Just nx -> nx
    Nothing -> afterTarget
  where
    advanceToOpenBrace :: TexCursor -> TexCursor
    advanceToOpenBrace cur = case T.uncons (tcInput cur) of
      Nothing -> cur
      Just (c, _rest)
        | c == '{'  -> cur
        | c == '\n' -> cur
        | c == '%'  -> cur
        | otherwise -> advanceToOpenBrace (advanceCursorN 1 cur)

scanVerbLiteral :: Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanVerbLiteral cmdSp cur =
  case stepCursor cur of
    Nothing -> Left (MalformedVerbCommand cmdSp)
    Just (delim, afterOpen)
      | isSpace delim -> Left (MalformedVerbCommand cmdSp)
      | otherwise     -> collectUntil delim [] afterOpen
  where
    collectUntil :: Char -> String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    collectUntil delim revAcc c =
      case stepCursor c of
        Nothing -> Left (UnclosedVerbatim "\\verb" cmdSp)
        Just (ch, nxt)
          | ch == '\n' -> Left (UnclosedVerbatim "\\verb" cmdSp)
          | ch == delim -> Right (T.pack (reverse revAcc), nxt)
          | otherwise   -> collectUntil delim (ch : revAcc) nxt

scanDelimOrBraceVerb :: Text -> Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanDelimOrBraceVerb cmdLabel cmdSp cur0 =
  let cur = consumeHorizontalSpaces cur0
  in case stepCursor cur of
       Nothing -> Left (MalformedVerbCommand cmdSp)
       Just (openCh, afterOpen)
         | openCh == '{' -> collectBrace (1 :: Int) [] afterOpen
         | isSpace openCh -> Left (MalformedVerbCommand cmdSp)
         | otherwise -> collectDelim openCh [] afterOpen
  where
    collectDelim :: Char -> String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    collectDelim delim revAcc c =
      case stepCursor c of
        Nothing -> Left (UnclosedVerbatim cmdLabel cmdSp)
        Just (ch, nxt)
          | ch == '\n'  -> Left (UnclosedVerbatim cmdLabel cmdSp)
          | ch == delim -> Right (T.pack (reverse revAcc), nxt)
          | otherwise   -> collectDelim delim (ch : revAcc) nxt

    collectBrace :: Int -> String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    collectBrace depth revAcc c =
      case stepCursor c of
        Nothing -> Left (UnclosedVerbatim cmdLabel cmdSp)
        Just (ch, nxt)
          | ch == '{' -> collectBrace (depth + 1) (ch : revAcc) nxt
          | ch == '}' ->
              if depth <= 1
                then Right (T.pack (reverse revAcc), nxt)
                else collectBrace (depth - 1) (ch : revAcc) nxt
          | otherwise -> collectBrace depth (ch : revAcc) nxt

readEnvironmentName :: Text -> Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
readEnvironmentName cmdLabel cmdSp cur0 =
  let cur1 = consumeHorizontalSpaces cur0
  in case stepCursor cur1 of
       Nothing -> Left (MissingEnvironmentName cmdLabel cmdSp)
       Just (openCh, afterOpen)
         | openCh /= '{' -> Left (MissingEnvironmentName cmdLabel cmdSp)
         | otherwise ->
             let nameTxt = T.takeWhile (\c -> c /= '}' && c /= '\n' && c /= '{') (tcInput afterOpen)
                 afterNm = advanceCursorN (T.length nameTxt) afterOpen
             in case stepCursor afterNm of
                  Just ('}', afterClose) ->
                    let trimmed = T.strip nameTxt
                    in if T.null trimmed
                         then Left (MissingEnvironmentName cmdLabel cmdSp)
                         else Right (trimmed, afterClose)
                  Just {} -> Left (MissingEnvironmentName cmdLabel cmdSp)
                  Nothing -> Left (MissingEnvironmentName cmdLabel cmdSp)

scanRawEnvironmentBody :: Text -> Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanRawEnvironmentBody envName openSp = go []
  where
    endMarkerPrefix = "\\end{"

    go :: String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    go revAcc cur =
      if endMarkerPrefix `T.isPrefixOf` tcInput cur
        then
          let afterEndCmd = advanceCursorN 4 cur
          in case readEnvironmentName "\\end" openSp afterEndCmd of
               Right (foundName, afterClose)
                 | foundName == envName ->
                     Right (T.pack (reverse revAcc), afterClose)
               Right {} ->
                 consumeOne revAcc cur
               Left {} ->
                 consumeOne revAcc cur
        else consumeOne revAcc cur

    consumeOne :: String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    consumeOne revAcc cur =
      case stepCursor cur of
        Nothing        -> Left (UnclosedEnvironment envName openSp)
        Just (ch, nxt) -> go (ch : revAcc) nxt

scanSingleDollarMath :: Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanSingleDollarMath openSp = go (0 :: Int) []
  where
    go :: Int -> String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    go braceDepth revAcc cur =
      case stepCursor cur of
        Nothing -> Left (UnclosedMath "$" openSp)
        Just (c, nxt)
          | c == '%' ->
              let (_commentTxt, afterComment) = scanCommentLine cur
                  afterNl = case stepCursor afterComment of
                    Just ('\n', nx) -> nx
                    Just {}         -> afterComment
                    Nothing         -> afterComment
              in go braceDepth revAcc afterNl
          | c == '\\' ->
              case stepCursor nxt of
                Nothing -> Left (UnclosedMath "$" openSp)
                Just (escCh, afterEsc) ->
                  go braceDepth (escCh : '\\' : revAcc) afterEsc
          | c == '{' ->
              go (braceDepth + 1) ('{' : revAcc) nxt
          | c == '}' ->
              go (max 0 (braceDepth - 1)) ('}' : revAcc) nxt
          | c == '\n' ->
              case consumeBlankLines nxt of
                Just (_afterBlank, True) -> Left (UnclosedMath "$" openSp)
                Just {}                  -> go braceDepth ('\n' : revAcc) nxt
                Nothing                  -> go braceDepth ('\n' : revAcc) nxt
          | c == '$' && braceDepth == 0 ->
              Right (T.pack (reverse revAcc), nxt)
          | otherwise ->
              go braceDepth (c : revAcc) nxt

scanDoubleDollarMath :: Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanDoubleDollarMath openSp = go []
  where
    go :: String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    go revAcc cur
      | "$$" `T.isPrefixOf` tcInput cur =
          Right (T.pack (reverse revAcc), advanceCursorN 2 cur)
      | otherwise =
          case stepCursor cur of
            Nothing -> Left (UnclosedMath "$$" openSp)
            Just (c, nxt)
              | c == '%' ->
                  let (_commentTxt, afterComment) = scanCommentLine cur
                      afterNl = case stepCursor afterComment of
                        Just ('\n', nx) -> nx
                        Just {}         -> afterComment
                        Nothing         -> afterComment
                  in go revAcc afterNl
              | c == '\\' ->
                  case stepCursor nxt of
                    Nothing -> Left (UnclosedMath "$$" openSp)
                    Just (escCh, afterEsc) ->
                      go (escCh : '\\' : revAcc) afterEsc
              | otherwise ->
                  go (c : revAcc) nxt

scanEscapedDelimMath :: Text -> Text -> Span -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
scanEscapedDelimMath openDelim closeDelim openSp = go []
  where
    closeLen = T.length closeDelim

    go :: String -> TexCursor -> Either LaTeXParseError (Text, TexCursor)
    go revAcc cur
      | closeDelim `T.isPrefixOf` tcInput cur =
          Right (T.pack (reverse revAcc), advanceCursorN closeLen cur)
      | otherwise =
          case stepCursor cur of
            Nothing -> Left (UnclosedMath openDelim openSp)
            Just (c, nxt)
              | c == '%' ->
                  let (_commentTxt, afterComment) = scanCommentLine cur
                      afterNl = case stepCursor afterComment of
                        Just ('\n', nx) -> nx
                        Just {}         -> afterComment
                        Nothing         -> afterComment
                  in go revAcc afterNl
              | c == '\\' ->
                  case stepCursor nxt of
                    Nothing -> Left (UnclosedMath openDelim openSp)
                    Just (escCh, afterEsc) ->
                      go (escCh : '\\' : revAcc) afterEsc
              | otherwise ->
                  go (c : revAcc) nxt

scanPlainTextRun :: TexCursor -> (Text, TexCursor)
scanPlainTextRun startCur =
  let len = countPlainChars (tcInput startCur) 0
  in (T.take len (tcInput startCur), advanceCursorN len startCur)
  where
    countPlainChars :: Text -> Int -> Int
    countPlainChars remTxt acc =
      case T.uncons remTxt of
        Nothing -> acc
        Just (c, rest)
          | isStopChar c remTxt -> acc
          | otherwise           -> countPlainChars rest (acc + 1)

    isStopChar :: Char -> Text -> Bool
    isStopChar c lookahead =
      c == '\\'
      || c == '{'
      || c == '}'
      || c == '$'
      || c == '%'
      || c == '~'
      || c == '&'
      || c == '['
      || c == ']'
      || c == '\n'
      || isHorizontalSpace c
      || "---" `T.isPrefixOf` lookahead
      || "``" `T.isPrefixOf` lookahead
      || "''" `T.isPrefixOf` lookahead

-- =============================================================================
-- Phase 2: Lowering Structural CST to 'ParsedDocument'
-- =============================================================================

data BuiltinCmdSpec
  = CmdSection !HeadingLevel
  | CmdTitle
  | CmdPar
  | CmdCode1            -- ^ \texttt{...}, \url{...}, \path{...}
  | CmdFocus1           -- ^ \emph{...}, \textit{...}, \textbf{...}, \textsc{...}
  | CmdFocusSwitch      -- ^ {\em ...}, {\bf ...}, {\itshape ...}, {\bfseries ...}
  | CmdNeutralSwitch    -- ^ \noindent, \centering, \small, \protect, \xspace, \maketitle
  | CmdProse1           -- ^ \textrm{...}, \mbox{...}, \enquote{...}, \underline{...}
  | CmdProse2First      -- ^ \texorpdfstring{tex}{pdf} -> keep 1st arg, drop 2nd
  | CmdProse2Second     -- ^ \href{url}{text}, \textcolor{color}{text} -> drop 1st, keep 2nd
  | CmdProse3Third      -- ^ \fcolorbox{c1}{c2}{text}, \multirow{n}{w}{text} -> keep 3rd
  | CmdMulticolumn      -- ^ \multicolumn{n}{align}{text} -> keep 3rd
  | CmdHyperref         -- ^ \hyperref[label]{text} -> keep {text}
  | CmdMath1            -- ^ \ensuremath{...}
  | CmdCiteParenthetical
  | CmdCiteTextual
  | CmdCrossRef
  | CmdFootnote
  | CmdCaption
  | CmdStrikethrough1   -- ^ \sout{...}, \st{...} -> elide retracted prose
  | CmdSymbolAtom !Text -- ^ \LaTeX -> "LaTeX", \dots -> "...", \slash -> "/"
  | CmdAccent           -- ^ \'e, \"u, \c{c}, \v{s}
  | CmdMetaIgnore !Int  -- ^ Built-in non-prose command taking up to N brace arguments
  | CmdDefIgnore        -- ^ \newcommand, \renewcommand, \def, \let
  deriving stock (Eq, Show)

builtinCommandMap :: Map Text BuiltinCmdSpec
builtinCommandMap =
  Map.fromList $
    [ ("title", CmdTitle)
    , ("part", CmdSection H1)
    , ("chapter", CmdSection H1)
    , ("section", CmdSection H2)
    , ("subsection", CmdSection H3)
    , ("subsubsection", CmdSection H4)
    , ("paragraph", CmdSection H5)
    , ("subparagraph", CmdSection H6)
    , ("par", CmdPar)
    -- Inline code
    , ("texttt", CmdCode1)
    , ("mathtt", CmdCode1)
    , ("url", CmdCode1)
    , ("path", CmdCode1)
    -- Roothian focus wrappers
    , ("emph", CmdFocus1)
    , ("textit", CmdFocus1)
    , ("textbf", CmdFocus1)
    , ("textsc", CmdFocus1)
    , ("textsl", CmdFocus1)
    , ("underline", CmdFocus1)
    -- Focus declaration switches
    , ("em", CmdFocusSwitch)
    , ("it", CmdFocusSwitch)
    , ("itshape", CmdFocusSwitch)
    , ("bf", CmdFocusSwitch)
    , ("bfseries", CmdFocusSwitch)
    , ("sc", CmdFocusSwitch)
    , ("scshape", CmdFocusSwitch)
    , ("sl", CmdFocusSwitch)
    , ("slshape", CmdFocusSwitch)
    -- Transparent prose wrappers
    , ("textrm", CmdProse1)
    , ("textsf", CmdProse1)
    , ("textup", CmdProse1)
    , ("textnormal", CmdProse1)
    , ("textmd", CmdProse1)
    , ("mbox", CmdProse1)
    , ("hbox", CmdProse1)
    , ("fbox", CmdProse1)
    , ("framebox", CmdProse1)
    , ("makebox", CmdProse1)
    , ("enquote", CmdProse1)
    , ("text", CmdProse1)
    , ("texorpdfstring", CmdProse2First)
    , ("href", CmdProse2Second)
    , ("textcolor", CmdProse2Second)
    , ("colorbox", CmdProse2Second)
    , ("parbox", CmdProse2Second)
    , ("fcolorbox", CmdProse3Third)
    , ("multirow", CmdProse3Third)
    , ("multicolumn", CmdMulticolumn)
    , ("hyperref", CmdHyperref)
    , ("ensuremath", CmdMath1)
    -- Retracted / struck-through spans
    , ("sout", CmdStrikethrough1)
    , ("st", CmdStrikethrough1)
    -- Out-of-band prose segments
    , ("footnote", CmdFootnote)
    , ("footnotetext", CmdFootnote)
    , ("caption", CmdCaption)
    , ("captionof", CmdProse2Second)
    , ("subcaption", CmdCaption)
    -- Text atoms and logos
    , ("LaTeX", CmdSymbolAtom "LaTeX")
    , ("LaTeXe", CmdSymbolAtom "LaTeX2e")
    , ("TeX", CmdSymbolAtom "TeX")
    , ("BibTeX", CmdSymbolAtom "BibTeX")
    , ("dots", CmdSymbolAtom "...")
    , ("ldots", CmdSymbolAtom "...")
    , ("cdots", CmdSymbolAtom "...")
    , ("textellipsis", CmdSymbolAtom "...")
    , ("slash", CmdSymbolAtom "/")
    , ("textbackslash", CmdSymbolAtom "\\")
    , ("textasciitilde", CmdSymbolAtom "~")
    , ("textasciicircum", CmdSymbolAtom "^")
    , ("textbar", CmdSymbolAtom "|")
    , ("textemdash", CmdSymbolAtom "---")
    , ("textendash", CmdSymbolAtom "--")
    , ("ae", CmdSymbolAtom "ae")
    , ("AE", CmdSymbolAtom "AE")
    , ("oe", CmdSymbolAtom "oe")
    , ("OE", CmdSymbolAtom "OE")
    , ("aa", CmdSymbolAtom "aa")
    , ("AA", CmdSymbolAtom "AA")
    , ("ss", CmdSymbolAtom "ss")
    , ("o", CmdSymbolAtom "o")
    , ("O", CmdSymbolAtom "O")
    , ("l", CmdSymbolAtom "l")
    , ("L", CmdSymbolAtom "L")
    , ("i", CmdSymbolAtom "i")
    , ("j", CmdSymbolAtom "j")
    -- Traditional TeX accent commands
    , ("'", CmdAccent)
    , ("`", CmdAccent)
    , ("^", CmdAccent)
    , ("\"", CmdAccent)
    , ("~", CmdAccent)
    , ("=", CmdAccent)
    , (".", CmdAccent)
    , ("c", CmdAccent)
    , ("v", CmdAccent)
    , ("u", CmdAccent)
    , ("H", CmdAccent)
    , ("k", CmdAccent)
    , ("r", CmdAccent)
    , ("b", CmdAccent)
    , ("d", CmdAccent)
    -- Macro definition commands in body
    , ("newcommand", CmdDefIgnore)
    , ("renewcommand", CmdDefIgnore)
    , ("providecommand", CmdDefIgnore)
    , ("DeclareRobustCommand", CmdDefIgnore)
    , ("DeclareMathOperator", CmdDefIgnore)
    , ("newenvironment", CmdDefIgnore)
    , ("renewenvironment", CmdDefIgnore)
    , ("newtheorem", CmdDefIgnore)
    , ("def", CmdDefIgnore)
    , ("gdef", CmdDefIgnore)
    , ("edef", CmdDefIgnore)
    , ("xdef", CmdDefIgnore)
    , ("let", CmdDefIgnore)
    ]
    <> [ (c, CmdCiteParenthetical)
       | c <-
           [ "cite", "Cite", "citep", "Citep", "parencite", "Parencite"
           , "autocite", "Autocite", "footcite", "supercite", "citealp"
           , "citeyear", "citeyearpar", "citenum"
           ]
       ]
    <> [ (c, CmdCiteTextual)
       | c <-
           [ "citet", "Citet", "textcite", "Textcite"
           , "citeauthor", "Citeauthor", "Citealp"
           ]
       ]
    <> [ (c, CmdCrossRef)
       | c <-
           [ "ref", "eqref", "pageref", "autoref", "Autoref"
           , "cref", "Cref", "cpageref", "Cpageref", "nameref", "Nameref"
           , "vref", "Vref", "fref", "Fref"
           ]
       ]
    <> [ (c, CmdNeutralSwitch)
       | c <-
           [ "rm", "rmfamily", "sf", "sffamily", "tt", "ttfamily"
           , "upshape", "mdseries", "normalfont", "centering"
           , "raggedright", "raggedleft", "noindent", "indent"
           , "tiny", "scriptsize", "footnotesize", "small", "normalsize"
           , "large", "Large", "LARGE", "huge", "Huge"
           , "protect", "relax", "xspace", "allowbreak", "linebreak"
           , "nolinebreak", "pagebreak", "nopagebreak", "newpage"
           , "clearpage", "cleardoublepage", "maketitle", "tableofcontents"
           , "listoffigures", "listoftables", "appendix", "frontmatter"
           , "mainmatter", "backmatter", "bigskip", "medskip", "smallskip"
           , "hfill", "vfill", "quad", "qquad", "enspace", "thinspace"
           , "negthinspace", "hline", "toprule", "midrule", "bottomrule"
           , "arraybackslash", "leavevmode", "strut"
           , "raggedbottom", "flushbottom", "sloppy", "fussy"
           ]
       ]
    <> [ (c, CmdMetaIgnore 1)
       | c <-
           [ "label", "index", "glossary", "nocite", "bibliography"
           , "bibliographystyle", "addbibresource", "printbibliography"
           , "usepackage", "RequirePackage", "documentclass"
           , "input", "include", "includeonly", "includegraphics"
           , "vspace", "hspace", "addvspace", "enlargethispage", "pagenumbering"
           , "pagestyle", "thispagestyle", "author", "date", "thanks"
           , "affiliation", "institute", "address", "email", "orcid"
           , "keywords", "ccsdesc", "acmConference", "acmBooktitle"
           , "acmPrice", "acmISBN", "acmDOI", "copyrightyear", "setcopyright"
           , "footnotemark", "phantom", "hphantom", "vphantom"
           , "color", "pagecolor", "cline", "cmidrule", "addlinespace"
           , "theoremstyle", "stepcounter", "refstepcounter", "newcounter"
           , "hyphenation", "selectlanguage"
           ]
       ]
    <> [ (c, CmdMetaIgnore 2)
       | c <-
           [ "setlength", "addtolength", "setcounter", "addtocounter"
           , "rule", "raisebox", "scalebox", "resizebox"
           ]
       ]

data BuiltinEnvKind
  = EnvProse !Int -- ^ Number of mandatory brace specs before prose body (0 normally, 1 for minipage)
  | EnvList
  | EnvQuote
  | EnvFloat
  | EnvTable !Int -- ^ Number of mandatory brace specs before table rows (1 for tabular, 2 for tabular*/tabularx)
  | EnvSkip
  deriving stock (Eq, Show)

builtinEnvMap :: Map Text BuiltinEnvKind
builtinEnvMap =
  Map.fromList $
    [ ("itemize", EnvList)
    , ("enumerate", EnvList)
    , ("description", EnvList)
    , ("compactitem", EnvList)
    , ("compactenum", EnvList)
    , ("inparaenum", EnvList)
    , ("quote", EnvQuote)
    , ("quotation", EnvQuote)
    , ("epigraph", EnvQuote)
    , ("verse", EnvQuote)
    , ("figure", EnvFloat)
    , ("figure*", EnvFloat)
    , ("wrapfigure", EnvFloat)
    , ("subfigure", EnvFloat)
    , ("table", EnvFloat)
    , ("table*", EnvFloat)
    , ("wraptable", EnvFloat)
    , ("subtable", EnvFloat)
    , ("algorithm", EnvFloat)
    , ("algorithm*", EnvFloat)
    , ("tabular", EnvTable 1)
    , ("longtable", EnvTable 1)
    , ("supertabular", EnvTable 1)
    , ("tabular*", EnvTable 2)
    , ("tabularx", EnvTable 2)
    , ("tabulary", EnvTable 2)
    , ("thebibliography", EnvSkip)
    , ("algorithmic", EnvSkip)
    , ("algpseudocode", EnvSkip)
    , ("titlepage", EnvSkip)
    , ("keywords", EnvSkip)
    , ("CCSXML", EnvSkip)
    , ("minipage", EnvProse 1)
    ]
    <> [ (e, EnvProse 0)
       | e <-
           [ "abstract", "theorem", "theorem*", "lemma", "lemma*"
           , "proposition", "proposition*", "corollary", "corollary*"
           , "definition", "definition*", "remark", "remark*"
           , "note", "note*", "example", "example*", "proof"
           , "claim", "conjecture", "observation", "assumption"
           , "invariant", "property", "center", "flushleft", "flushright"
           , "tcolorbox", "mdframed", "framed"
           ]
       ]

data InlineAtom
  = InlineBarrier
  | InlinePieceAtom !ProsePiece
  deriving stock (Eq, Show)

data LowerBlock
  = LBlkHeading !HeadingLevel !Text !Span
  | LBlkSegment !SegmentKind !Span ![ProsePiece]
  deriving stock (Eq, Show)

data LowerAcc = LowerAcc
  { laAtomsRev   :: ![InlineAtom]
  , laOutOfBand  :: ![LowerBlock]
  , laBlocksRev  :: ![LowerBlock]
  , laCodeRev    :: ![(Text, Span)]
  , laDiagsRev   :: ![Diagnostic]
  }
  deriving stock (Eq, Show)

emptyLowerAcc :: LowerAcc
emptyLowerAcc = LowerAcc
  { laAtomsRev  = []
  , laOutOfBand = []
  , laBlocksRev = []
  , laCodeRev   = []
  , laDiagsRev  = []
  }

-- | Parse a LaTeX document under default (empty) `[latex]` macro policy.
parseLaTeXDocument :: FilePath -> Text -> Either LaTeXParseError ParsedDocument
parseLaTeXDocument = parseLaTeXDocumentWith emptyLatexPolicy

-- | Parse a LaTeX document under project `[latex]` macro and environment policy,
-- returning section-grouped span-exact 'ProseSegment's, inline code literals,
-- `% strict-*` suppression directives, and `E104_OpaqueMacro` diagnostics.
parseLaTeXDocumentWith
  :: LatexPolicy
  -> FilePath
  -> Text
  -> Either LaTeXParseError ParsedDocument
parseLaTeXDocumentWith latexPol fp docText = do
  topNodes <- parseLaTeXNodes latexPol fp docText
  let allDirectives = extractCommentDirectives topNodes
      (mPreambleTitle, bodyNodes) = splitDocumentBody topNodes
      initBlocksRev = case mPreambleTitle of
        Just (tTxt, tSpan) -> [LBlkHeading H1 tTxt tSpan]
        Nothing            -> []
      finalAcc =
        flushParagraph SegParagraph
          (lowerNodeStream latexPol SegParagraph False bodyNodes (emptyLowerAcc { laBlocksRev = initBlocksRev }))
      blocks   = reverse (laBlocksRev finalAcc)
      sections = groupLatexSections fp blocks
  Right ParsedDocument
    { pdFormat      = FormatLaTeX
    , pdSections    = sections
    , pdInlineCode  = reverse (laCodeRev finalAcc)
    , pdDirectives  = allDirectives
    , pdDiagnostics = reverse (laDiagsRev finalAcc)
    }

-- | Extract all `% strict-*` directives recursively across comments in the CST
-- (excluding raw verbatim and math nodes, which never produce `TexComment`).
extractCommentDirectives :: [TexNode] -> [SuppressionDirective]
extractCommentDirectives = concatMap fromNode
  where
    fromNode :: TexNode -> [SuppressionDirective]
    fromNode = \case
      TexComment sp rawBody ->
        case parseDirectiveBody sp rawBody of
          Just dir -> [dir]
          Nothing  -> []
      TexBraceGroup _sp inner ->
        extractCommentDirectives inner
      TexEnv _sp _nm inner ->
        extractCommentDirectives inner
      TexText {}        -> []
      TexSpace {}       -> []
      TexParBreak {}    -> []
      TexTilde {}       -> []
      TexAmpersand {}   -> []
      TexBracketChar {} -> []
      TexRowBreak {}    -> []
      TexLigature {}    -> []
      TexEscapeChar {}  -> []
      TexVerb {}        -> []
      TexMath {}        -> []
      TexCommand {}     -> []
      TexRawEnv {}      -> []

-- | Locate `\begin{document}...\end{document}` if present, harvesting `\title{...}`
-- from the preamble while skipping preamble macro definitions. If `\begin{document}`
-- is absent (standalone fragment `.tex`), lower the entire node stream.
splitDocumentBody :: [TexNode] -> (Maybe (Text, Span), [TexNode])
splitDocumentBody topNodes =
  case break isDocEnv topNodes of
    (_allTop, []) ->
      (Nothing, topNodes)
    (preambleNodes, docNode : _afterDoc) ->
      let docBody = case docNode of
            TexEnv _sp _nm inner -> inner
            TexText {}           -> []
            TexSpace {}          -> []
            TexParBreak {}       -> []
            TexTilde {}          -> []
            TexAmpersand {}      -> []
            TexBracketChar {}    -> []
            TexRowBreak {}       -> []
            TexLigature {}       -> []
            TexEscapeChar {}     -> []
            TexComment {}        -> []
            TexVerb {}           -> []
            TexMath {}           -> []
            TexBraceGroup {}     -> []
            TexCommand {}        -> []
            TexRawEnv {}         -> []
      in (findPreambleTitle preambleNodes, docBody)
  where
    isDocEnv :: TexNode -> Bool
    isDocEnv = \case
      TexEnv _sp nm _inner -> nm == "document"
      TexText {}           -> False
      TexSpace {}          -> False
      TexParBreak {}       -> False
      TexTilde {}          -> False
      TexAmpersand {}      -> False
      TexBracketChar {}    -> False
      TexRowBreak {}       -> False
      TexLigature {}       -> False
      TexEscapeChar {}     -> False
      TexComment {}        -> False
      TexVerb {}           -> False
      TexMath {}           -> False
      TexBraceGroup {}     -> False
      TexCommand {}        -> False
      TexRawEnv {}         -> False

    findPreambleTitle :: [TexNode] -> Maybe (Text, Span)
    findPreambleTitle = \case
      [] -> Nothing
      n : rest -> case n of
        TexCommand cmdSp cmdNm _star
          | cmdNm == "title" ->
              let afterOpt = dropOptionalBracket True rest
              in case takeBraceGroup True afterOpt of
                   Just (grpSp, titleNodes, afterTitle) ->
                     let titleTxt = nodesToPlainTitle titleNodes
                         fullSp   = mergeSpan cmdSp grpSp
                     in if T.null titleTxt
                          then findPreambleTitle afterTitle
                          else Just (titleTxt, fullSp)
                   Nothing -> findPreambleTitle rest
          | otherwise -> findPreambleTitle rest
        TexText {}        -> findPreambleTitle rest
        TexSpace {}       -> findPreambleTitle rest
        TexParBreak {}    -> findPreambleTitle rest
        TexTilde {}       -> findPreambleTitle rest
        TexAmpersand {}   -> findPreambleTitle rest
        TexBracketChar {} -> findPreambleTitle rest
        TexRowBreak {}    -> findPreambleTitle rest
        TexLigature {}    -> findPreambleTitle rest
        TexEscapeChar {}  -> findPreambleTitle rest
        TexComment {}     -> findPreambleTitle rest
        TexVerb {}        -> findPreambleTitle rest
        TexMath {}        -> findPreambleTitle rest
        TexBraceGroup {}  -> findPreambleTitle rest
        TexEnv {}         -> findPreambleTitle rest
        TexRawEnv {}      -> findPreambleTitle rest

-- =============================================================================
-- Stream Argument Helpers & Lowering Machine
-- =============================================================================

skipHorizontalSpaces :: [TexNode] -> [TexNode]
skipHorizontalSpaces = \case
  [] -> []
  n : rest -> case n of
    TexSpace _sp False -> skipHorizontalSpaces rest
    TexSpace _sp True  -> n : rest
    TexText {}         -> n : rest
    TexParBreak {}     -> n : rest
    TexTilde {}        -> n : rest
    TexAmpersand {}    -> n : rest
    TexBracketChar {}  -> n : rest
    TexRowBreak {}     -> n : rest
    TexLigature {}     -> n : rest
    TexEscapeChar {}   -> n : rest
    TexComment {}      -> n : rest
    TexVerb {}         -> n : rest
    TexMath {}         -> n : rest
    TexBraceGroup {}   -> n : rest
    TexCommand {}      -> n : rest
    TexEnv {}          -> n : rest
    TexRawEnv {}       -> n : rest

skipSpacesAndSingleNewline :: [TexNode] -> [TexNode]
skipSpacesAndSingleNewline = \case
  [] -> []
  n : rest -> case n of
    TexSpace {}       -> skipSpacesAndSingleNewline rest
    TexComment {}     -> skipSpacesAndSingleNewline rest
    TexText {}        -> n : rest
    TexParBreak {}    -> n : rest
    TexTilde {}       -> n : rest
    TexAmpersand {}   -> n : rest
    TexBracketChar {} -> n : rest
    TexRowBreak {}    -> n : rest
    TexLigature {}    -> n : rest
    TexEscapeChar {}  -> n : rest
    TexVerb {}        -> n : rest
    TexMath {}        -> n : rest
    TexBraceGroup {}  -> n : rest
    TexCommand {}     -> n : rest
    TexEnv {}         -> n : rest
    TexRawEnv {}      -> n : rest

isContiguousAfter :: Span -> Span -> Bool
isContiguousAfter prevSp nextSp =
  posOffset (spanEnd prevSp) == posOffset (spanStart nextSp)

takeOptionalBracket :: Bool -> Span -> [TexNode] -> Maybe (Span, [TexNode], [TexNode])
takeOptionalBracket allowSpace prevSp nodes0 =
  let nodes = if allowSpace then skipHorizontalSpaces nodes0 else nodes0
  in case nodes of
       [] -> Nothing
       n : rest -> case n of
         TexBracketChar openSp ch
           | ch == '[' && (allowSpace || isContiguousAfter prevSp openSp) ->
               collectUntilClose [] rest
           | otherwise -> Nothing
         TexText {}        -> Nothing
         TexSpace {}       -> Nothing
         TexParBreak {}    -> Nothing
         TexTilde {}       -> Nothing
         TexAmpersand {}   -> Nothing
         TexRowBreak {}    -> Nothing
         TexLigature {}    -> Nothing
         TexEscapeChar {}  -> Nothing
         TexComment {}     -> Nothing
         TexVerb {}        -> Nothing
         TexMath {}        -> Nothing
         TexBraceGroup {}  -> Nothing
         TexCommand {}     -> Nothing
         TexEnv {}         -> Nothing
         TexRawEnv {}      -> Nothing
  where
    collectUntilClose :: [TexNode] -> [TexNode] -> Maybe (Span, [TexNode], [TexNode])
    collectUntilClose accRev = \case
      [] -> Nothing
      n : more -> case n of
        TexParBreak {} -> Nothing
        TexBracketChar closeSp ch
          | ch == ']' -> Just (closeSp, reverse accRev, more)
          | otherwise -> collectUntilClose (n : accRev) more
        TexText {}       -> collectUntilClose (n : accRev) more
        TexSpace {}      -> collectUntilClose (n : accRev) more
        TexTilde {}      -> collectUntilClose (n : accRev) more
        TexAmpersand {}  -> collectUntilClose (n : accRev) more
        TexRowBreak {}   -> collectUntilClose (n : accRev) more
        TexLigature {}   -> collectUntilClose (n : accRev) more
        TexEscapeChar {} -> collectUntilClose (n : accRev) more
        TexComment {}    -> collectUntilClose (n : accRev) more
        TexVerb {}       -> collectUntilClose (n : accRev) more
        TexMath {}       -> collectUntilClose (n : accRev) more
        TexBraceGroup {} -> collectUntilClose (n : accRev) more
        TexCommand {}    -> collectUntilClose (n : accRev) more
        TexEnv {}        -> collectUntilClose (n : accRev) more
        TexRawEnv {}     -> collectUntilClose (n : accRev) more

dropOptionalBracket :: Bool -> [TexNode] -> [TexNode]
dropOptionalBracket allowSpace nodes0 =
  let dummyPrev = case nodes0 of
        []            -> Span "" (Pos 1 1 0) (Pos 1 1 0)
        n0 : _remTail -> texNodeSpan n0
  in case takeOptionalBracket allowSpace dummyPrev nodes0 of
       Just (_sp, _inner, rest) -> rest
       Nothing                  -> nodes0

dropAllOptionalBrackets :: Bool -> Span -> [TexNode] -> (Span, [TexNode])
dropAllOptionalBrackets allowSpace curEndSp nodes0 =
  case takeOptionalBracket allowSpace curEndSp nodes0 of
    Just (closeSp, _inner, rest) ->
      dropAllOptionalBrackets allowSpace closeSp rest
    Nothing ->
      (curEndSp, nodes0)

takeBraceGroup :: Bool -> [TexNode] -> Maybe (Span, [TexNode], [TexNode])
takeBraceGroup allowSpace nodes0 =
  let nodes = if allowSpace then skipSpacesAndSingleNewline nodes0 else nodes0
  in case nodes of
       [] -> Nothing
       n : rest -> case n of
         TexBraceGroup grpSp inner -> Just (grpSp, inner, rest)
         TexText {}                -> Nothing
         TexSpace {}               -> Nothing
         TexParBreak {}            -> Nothing
         TexTilde {}               -> Nothing
         TexAmpersand {}           -> Nothing
         TexBracketChar {}         -> Nothing
         TexRowBreak {}            -> Nothing
         TexLigature {}            -> Nothing
         TexEscapeChar {}          -> Nothing
         TexComment {}             -> Nothing
         TexVerb {}                -> Nothing
         TexMath {}                -> Nothing
         TexCommand {}             -> Nothing
         TexEnv {}                 -> Nothing
         TexRawEnv {}              -> Nothing

takeContiguousBraceGroup :: Span -> [TexNode] -> Maybe (Span, [TexNode], [TexNode])
takeContiguousBraceGroup prevSp = \case
  [] -> Nothing
  n : rest -> case n of
    TexBraceGroup grpSp inner
      | isContiguousAfter prevSp grpSp -> Just (grpSp, inner, rest)
      | otherwise -> Nothing
    TexText {}        -> Nothing
    TexSpace {}       -> Nothing
    TexParBreak {}    -> Nothing
    TexTilde {}       -> Nothing
    TexAmpersand {}   -> Nothing
    TexBracketChar {} -> Nothing
    TexRowBreak {}    -> Nothing
    TexLigature {}    -> Nothing
    TexEscapeChar {}  -> Nothing
    TexComment {}     -> Nothing
    TexVerb {}        -> Nothing
    TexMath {}        -> Nothing
    TexCommand {}     -> Nothing
    TexEnv {}         -> Nothing
    TexRawEnv {}      -> Nothing

consumeContiguousArgs :: Span -> [TexNode] -> (Span, [TexNode])
consumeContiguousArgs endSp nodes0 =
  case takeOptionalBracket False endSp nodes0 of
    Just (brkCloseSp, _optInner, afterOpt) ->
      consumeContiguousArgs brkCloseSp afterOpt
    Nothing ->
      case takeContiguousBraceGroup endSp nodes0 of
        Just (grpSp, _grpInner, afterGrp) ->
          consumeContiguousArgs grpSp afterGrp
        Nothing ->
          (endSp, nodes0)

consumeUpToNBraceArgs :: Int -> Span -> [TexNode] -> (Span, [TexNode])
consumeUpToNBraceArgs n curEndSp nodes0
  | n <= 0 = (curEndSp, nodes0)
  | otherwise =
      let (afterOptsSp, afterOpts) = dropAllOptionalBrackets True curEndSp nodes0
      in case takeBraceGroup True afterOpts of
           Just (grpSp, _inner, rest) ->
             consumeUpToNBraceArgs (n - 1) grpSp rest
           Nothing ->
             (afterOptsSp, afterOpts)

consumeDefSignature :: Span -> [TexNode] -> (Span, [TexNode])
consumeDefSignature cmdSp nodes0 =
  -- Handles \newcommand*{\foo}[2][default]{body} and \def\foo#1{body}
  let trimmed = skipSpacesAndSingleNewline nodes0
      afterTarget = case trimmed of
        [] -> []
        n : rest -> case n of
          TexBraceGroup {}  -> rest
          TexCommand {}     -> dropMacroParamTokens rest
          TexText {}        -> trimmed
          TexSpace {}       -> trimmed
          TexParBreak {}    -> trimmed
          TexTilde {}       -> trimmed
          TexAmpersand {}   -> trimmed
          TexBracketChar {} -> trimmed
          TexRowBreak {}    -> trimmed
          TexLigature {}    -> trimmed
          TexEscapeChar {}  -> trimmed
          TexComment {}     -> trimmed
          TexVerb {}        -> trimmed
          TexMath {}        -> trimmed
          TexEnv {}         -> trimmed
          TexRawEnv {}      -> trimmed
      (sp1, afterOpts) = dropAllOptionalBrackets True cmdSp afterTarget
  in case takeBraceGroup True afterOpts of
       Just (bodySp, _body, rest) -> (bodySp, rest)
       Nothing                    -> (sp1, afterOpts)
  where
    dropMacroParamTokens :: [TexNode] -> [TexNode]
    dropMacroParamTokens = \case
      [] -> []
      n : rest -> case n of
        TexText _sp txt
          | "#" `T.isPrefixOf` T.stripStart txt -> dropMacroParamTokens rest
          | otherwise -> n : rest
        TexEscapeChar _sp ch
          | ch == '#' -> dropMacroParamTokens rest
          | otherwise -> n : rest
        TexSpace _sp False -> dropMacroParamTokens rest
        TexSpace _sp True  -> n : rest
        TexParBreak {}     -> n : rest
        TexTilde {}        -> n : rest
        TexAmpersand {}    -> n : rest
        TexBracketChar {}  -> n : rest
        TexRowBreak {}     -> n : rest
        TexLigature {}     -> n : rest
        TexComment {}      -> n : rest
        TexVerb {}         -> n : rest
        TexMath {}         -> n : rest
        TexBraceGroup {}   -> n : rest
        TexCommand {}      -> n : rest
        TexEnv {}          -> n : rest
        TexRawEnv {}       -> n : rest

flushParagraph :: SegmentKind -> LowerAcc -> LowerAcc
flushParagraph segKind acc@LowerAcc { laAtomsRev, laOutOfBand, laBlocksRev } =
  let pieces = finalizePieces (reverse laAtomsRev)
      mainSegs = case pieces of
        [] -> []
        pFirst : pRest ->
          let pLast  = L.foldl' (\_prev cur -> cur) pFirst pRest
              segSp  = mergeSpan (ppSpan pFirst) (ppSpan pLast)
          in [LBlkSegment segKind segSp (pFirst : pRest)]
      flushedBlocksRev = reverse (mainSegs <> reverse laOutOfBand) <> laBlocksRev
  in acc
       { laAtomsRev  = []
       , laOutOfBand = []
       , laBlocksRev = flushedBlocksRev
       }

finalizePieces :: [InlineAtom] -> [ProsePiece]
finalizePieces = \case
  [] -> []
  InlineBarrier : rest ->
    finalizePieces rest
  InlinePieceAtom p : rest ->
    p : finalizePieces rest

pushAtom :: InlineAtom -> LowerAcc -> LowerAcc
pushAtom atom acc = acc { laAtomsRev = atom : laAtomsRev acc }

pushPiece :: ProsePiece -> LowerAcc -> LowerAcc
pushPiece p = pushAtom (InlinePieceAtom p)

pushBarrier :: LowerAcc -> LowerAcc
pushBarrier = pushAtom InlineBarrier

pushCodeSpan :: Text -> Span -> LowerAcc -> LowerAcc
pushCodeSpan txt sp acc
  | T.null (T.strip txt) = acc
  | otherwise            = acc { laCodeRev = (T.strip txt, sp) : laCodeRev acc }

pushDiag :: Diagnostic -> LowerAcc -> LowerAcc
pushDiag d acc = acc { laDiagsRev = d : laDiagsRev acc }

mkOpaqueMacroDiag :: Text -> Span -> Bool -> Diagnostic
mkOpaqueMacroDiag name sp isEnv =
  let kindLabel = if isEnv then "environment" else "macro"
      texSyntax = if isEnv then "\\begin{" <> name <> "}" else "\\" <> name
      tomlHint =
        if isEnv
          then "`prose_environments` or `ignore_environments`"
          else "`nominal_macros`, `code_macros`, `focus_macros`, `prose_macros`, or `ignore_macros`"
  in Diagnostic
       { diagCode     = E104_OpaqueMacro
       , diagSeverity = SevInfo
       , diagSpan     = sp
       , diagHeadline =
           "Undeclared LaTeX " <> kindLabel <> " \"" <> texSyntax
           <> "\" treated as opaque under closed-world [latex] policy"
       , diagExplanation =
           "Rule T-MacroClosed requires custom LaTeX " <> kindLabel <> "s to be classified under "
           <> "[latex] in `strict.toml` (" <> tomlHint <> "). Undeclared macros are interpreted as "
           <> "opaque nominal atoms so surrounding clauses remain grammatical for CCG."
       , diagAlgorithm = "Closed-World LaTeX Macro Lowering (T-MacroClosed)"
       , diagPatches   = []
       }

lowerNodeStream
  :: LatexPolicy
  -> SegmentKind
  -> Bool
  -> [TexNode]
  -> LowerAcc
  -> LowerAcc
lowerNodeStream latexPol segKind isFoc nodes acc = case nodes of
  [] -> acc

  TexText sp txt : rest ->
    let acc' =
          if T.null txt
            then acc
            else pushPiece (ProsePiece sp ProseText isFoc txt) acc
    in lowerNodeStream latexPol segKind isFoc rest acc'

  TexSpace _sp _nl : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexTilde _sp : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexAmpersand _sp : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexRowBreak _sp : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexComment _sp _body : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexParBreak _sp : rest ->
    let accFlushed = flushParagraph segKind acc
    in lowerNodeStream latexPol segKind isFoc rest accFlushed

  TexBracketChar sp ch : rest ->
    let piece = ProsePiece sp ProseAtom isFoc (T.singleton ch)
    in lowerNodeStream latexPol segKind isFoc rest (pushPiece piece acc)

  TexLigature sp txt : rest ->
    let piece = ProsePiece sp ProseAtom isFoc txt
    in lowerNodeStream latexPol segKind isFoc rest (pushPiece piece acc)

  TexEscapeChar sp ch : rest ->
    let piece = ProsePiece sp ProseAtom isFoc (T.singleton ch)
    in lowerNodeStream latexPol segKind isFoc rest (pushPiece piece acc)

  TexVerb sp rawCode : rest ->
    let stripped = T.strip rawCode
        acc' =
          if T.null stripped
            then pushBarrier acc
            else
              pushCodeSpan stripped sp
                (pushPiece (ProsePiece sp ProseCode isFoc stripped) acc)
    in lowerNodeStream latexPol segKind isFoc rest acc'

  TexMath sp _delim rawMath : rest ->
    let trimmed = T.strip rawMath
        acc' =
          if T.null trimmed
            then pushBarrier acc
            else pushPiece (ProsePiece sp ProseMath isFoc trimmed) acc
    in lowerNodeStream latexPol segKind isFoc rest acc'

  TexRawEnv _sp _envName _rawBody : rest ->
    lowerNodeStream latexPol segKind isFoc rest (pushBarrier acc)

  TexBraceGroup _grpSp innerNodes : rest ->
    -- Lower `{...}` in an isolated recursive call so group-local switches like
    -- `{\em focused}` or `{\bf bold}` do not leak `isFoc` into outer prose.
    let accInner = lowerNodeStream latexPol segKind isFoc innerNodes acc
    in lowerNodeStream latexPol segKind isFoc rest accInner

  TexEnv envSp envName envNodes : rest ->
    let accAfterEnv = lowerEnvironment latexPol segKind isFoc envSp envName envNodes acc
    in lowerNodeStream latexPol segKind isFoc rest accAfterEnv

  TexCommand cmdSp cmdName _isStar : rest ->
    let (restAfterCmd, isFoc', accAfterCmd) =
          lowerCommand latexPol segKind isFoc cmdSp cmdName rest acc
    in lowerNodeStream latexPol segKind isFoc' restAfterCmd accAfterCmd

lowerEnvironment
  :: LatexPolicy
  -> SegmentKind
  -> Bool
  -> Span
  -> Text
  -> [TexNode]
  -> LowerAcc
  -> LowerAcc
lowerEnvironment latexPol outerKind isFoc envSp envName envNodes acc0
  | Set.member envName (lxpIgnoreEnvironments latexPol) =
      pushBarrier acc0
  | Set.member envName (lxpProseEnvironments latexPol) =
      lowerBlockEnv SegParagraph (dropOptionalBracket True envNodes) acc0
  | otherwise =
      case Map.lookup envName builtinEnvMap of
        Just EnvSkip ->
          pushBarrier acc0
        Just (EnvProse numSpecs) ->
          let (_endSp, bodyNodes) =
                consumeUpToNBraceArgs numSpecs envSp (dropOptionalBracket True envNodes)
          in lowerBlockEnv SegParagraph bodyNodes acc0
        Just EnvQuote ->
          lowerBlockEnv SegBlockQuote (dropOptionalBracket True envNodes) acc0
        Just EnvList ->
          let accFlushed = flushParagraph outerKind acc0
          in lowerListItems latexPol isFoc envNodes accFlushed
        Just EnvFloat ->
          let accFlushed = flushParagraph outerKind acc0
          in lowerFloatNodes latexPol envNodes accFlushed
        Just (EnvTable numBraceSpecs) ->
          let accFlushed = flushParagraph outerKind acc0
          in lowerTableEnv latexPol numBraceSpecs envNodes accFlushed
        Nothing ->
          pushBarrier (pushDiag (mkOpaqueMacroDiag envName envSp True) acc0)
  where
    lowerBlockEnv :: SegmentKind -> [TexNode] -> LowerAcc -> LowerAcc
    lowerBlockEnv innerKind body acc =
      let accFlushed = flushParagraph outerKind acc
          accBody    = lowerNodeStream latexPol innerKind isFoc body accFlushed
      in flushParagraph innerKind accBody

lowerListItems :: LatexPolicy -> Bool -> [TexNode] -> LowerAcc -> LowerAcc
lowerListItems latexPol isFoc nodes0 acc0 =
  let itemGroups = splitOnItems nodes0
  in L.foldl' lowerOneItem acc0 itemGroups
  where
    lowerOneItem :: LowerAcc -> [TexNode] -> LowerAcc
    lowerOneItem acc itemNodes =
      let body = dropOptionalBracket True itemNodes
          acc' = lowerNodeStream latexPol SegListItem isFoc body acc
      in flushParagraph SegListItem acc'

    splitOnItems :: [TexNode] -> [[TexNode]]
    splitOnItems = go [] []
      where
        go :: [[TexNode]] -> [TexNode] -> [TexNode] -> [[TexNode]]
        go groupsRev curRev = \case
          [] ->
            reverse (prependIfNonEmpty (reverse curRev) groupsRev)
          n : rest -> case n of
            TexCommand _sp cmdNm _star
              | cmdNm == "item" ->
                  let groupsRev' = prependIfNonEmpty (reverse curRev) groupsRev
                  in go groupsRev' [] rest
              | otherwise ->
                  go groupsRev (n : curRev) rest
            TexText {}        -> go groupsRev (n : curRev) rest
            TexSpace {}       -> go groupsRev (n : curRev) rest
            TexParBreak {}    -> go groupsRev (n : curRev) rest
            TexTilde {}       -> go groupsRev (n : curRev) rest
            TexAmpersand {}   -> go groupsRev (n : curRev) rest
            TexBracketChar {} -> go groupsRev (n : curRev) rest
            TexRowBreak {}    -> go groupsRev (n : curRev) rest
            TexLigature {}    -> go groupsRev (n : curRev) rest
            TexEscapeChar {}  -> go groupsRev (n : curRev) rest
            TexComment {}     -> go groupsRev (n : curRev) rest
            TexVerb {}        -> go groupsRev (n : curRev) rest
            TexMath {}        -> go groupsRev (n : curRev) rest
            TexBraceGroup {}  -> go groupsRev (n : curRev) rest
            TexEnv {}         -> go groupsRev (n : curRev) rest
            TexRawEnv {}      -> go groupsRev (n : curRev) rest

        prependIfNonEmpty :: [TexNode] -> [[TexNode]] -> [[TexNode]]
        prependIfNonEmpty xs xss =
          if all isIgnorableItemLead xs then xss else xs : xss

        isIgnorableItemLead :: TexNode -> Bool
        isIgnorableItemLead = \case
          TexSpace {}    -> True
          TexParBreak {} -> True
          TexComment {}  -> True
          TexText {}     -> False
          TexTilde {}    -> False
          TexAmpersand {} -> False
          TexBracketChar {} -> False
          TexRowBreak {} -> False
          TexLigature {} -> False
          TexEscapeChar {} -> False
          TexVerb {}     -> False
          TexMath {}     -> False
          TexBraceGroup {} -> False
          TexCommand {}  -> False
          TexEnv {}      -> False
          TexRawEnv {}   -> False

-- | Inside floating containers (`figure`, `table`, `algorithm`), extract only
-- `\caption{...}` prose, nested `tabular` environments, and nested subfloats,
-- skipping layout directives and labels.
lowerFloatNodes :: LatexPolicy -> [TexNode] -> LowerAcc -> LowerAcc
lowerFloatNodes latexPol nodes acc = case nodes of
  [] -> acc
  n : rest -> case n of
    TexCommand _cmdSp cmdName _star
      | cmdName `elem` ["caption", "subcaption"] ->
          let afterOpt = dropOptionalBracket True rest
          in case takeBraceGroup True afterOpt of
               Just (_grpSp, capNodes, afterCap) ->
                 let accCap = flushParagraph SegParagraph (lowerNodeStream latexPol SegParagraph False capNodes acc)
                 in lowerFloatNodes latexPol afterCap accCap
               Nothing ->
                 lowerFloatNodes latexPol rest acc
      | otherwise ->
          lowerFloatNodes latexPol rest acc
    TexEnv envSp envName envNodes ->
      let acc' = case Map.lookup envName builtinEnvMap of
            Just EnvFloat ->
              lowerFloatNodes latexPol envNodes acc
            Just (EnvTable numSpecs) ->
              lowerTableEnv latexPol numSpecs envNodes acc
            Just (EnvProse numSpecs) ->
              let (_endSp, bodyNodes) =
                    consumeUpToNBraceArgs numSpecs envSp (dropOptionalBracket True envNodes)
              in lowerFloatNodes latexPol bodyNodes acc
            Just EnvList ->
              lowerListItems latexPol False envNodes acc
            Just EnvQuote ->
              acc
            Just EnvSkip ->
              acc
            Nothing ->
              if Set.member envName (lxpIgnoreEnvironments latexPol)
                then acc
                else if Set.member envName (lxpProseEnvironments latexPol)
                  then flushParagraph SegParagraph (lowerNodeStream latexPol SegParagraph False envNodes acc)
                  else pushDiag (mkOpaqueMacroDiag envName envSp True) acc
      in lowerFloatNodes latexPol rest acc'
    TexBraceGroup _sp inner ->
      lowerFloatNodes latexPol rest (lowerFloatNodes latexPol inner acc)
    TexText {}        -> lowerFloatNodes latexPol rest acc
    TexSpace {}       -> lowerFloatNodes latexPol rest acc
    TexParBreak {}    -> lowerFloatNodes latexPol rest acc
    TexTilde {}       -> lowerFloatNodes latexPol rest acc
    TexAmpersand {}   -> lowerFloatNodes latexPol rest acc
    TexBracketChar {} -> lowerFloatNodes latexPol rest acc
    TexRowBreak {}    -> lowerFloatNodes latexPol rest acc
    TexLigature {}    -> lowerFloatNodes latexPol rest acc
    TexEscapeChar {}  -> lowerFloatNodes latexPol rest acc
    TexComment {}     -> lowerFloatNodes latexPol rest acc
    TexVerb {}        -> lowerFloatNodes latexPol rest acc
    TexMath {}        -> lowerFloatNodes latexPol rest acc
    TexRawEnv {}      -> lowerFloatNodes latexPol rest acc

-- | Lower a `tabular` / `tabularx` / `longtable` environment: skip alignment
-- specification argument(s), split rows on top-level `\\`, skip the header row,
-- and emit non-blank body cells as independent `SegTableCell` discourse segments.
lowerTableEnv :: LatexPolicy -> Int -> [TexNode] -> LowerAcc -> LowerAcc
lowerTableEnv latexPol numBraceSpecs nodes0 acc0 =
  let (_endSp, afterSpecs) =
        consumeUpToNBraceArgs numBraceSpecs (dummySpan "") (dropOptionalBracket True nodes0)
      rawRows  = splitTableRows afterSpecs
      nonEmptyRows = filter (any isMeaningfulCellNode) rawRows
      bodyRows = drop 1 nonEmptyRows
      cells    = concatMap splitTableCells bodyRows
  in L.foldl' lowerOneCell acc0 cells
  where
    lowerOneCell :: LowerAcc -> [TexNode] -> LowerAcc
    lowerOneCell acc cellNodes =
      let accCell = lowerNodeStream latexPol SegTableCell False cellNodes acc
      in flushParagraph SegTableCell accCell

    splitTableRows :: [TexNode] -> [[TexNode]]
    splitTableRows = go [] []
      where
        go rowsRev curRev = \case
          [] ->
            reverse (reverse curRev : rowsRev)
          n : rest -> case n of
            TexRowBreak _sp   -> go (reverse curRev : rowsRev) [] rest
            TexText {}        -> go rowsRev (n : curRev) rest
            TexSpace {}       -> go rowsRev (n : curRev) rest
            TexParBreak {}    -> go rowsRev (n : curRev) rest
            TexTilde {}       -> go rowsRev (n : curRev) rest
            TexAmpersand {}   -> go rowsRev (n : curRev) rest
            TexBracketChar {} -> go rowsRev (n : curRev) rest
            TexLigature {}    -> go rowsRev (n : curRev) rest
            TexEscapeChar {}  -> go rowsRev (n : curRev) rest
            TexComment {}     -> go rowsRev (n : curRev) rest
            TexVerb {}        -> go rowsRev (n : curRev) rest
            TexMath {}        -> go rowsRev (n : curRev) rest
            TexBraceGroup {}  -> go rowsRev (n : curRev) rest
            TexCommand {}     -> go rowsRev (n : curRev) rest
            TexEnv {}         -> go rowsRev (n : curRev) rest
            TexRawEnv {}      -> go rowsRev (n : curRev) rest

    splitTableCells :: [TexNode] -> [[TexNode]]
    splitTableCells = go [] []
      where
        go cellsRev curRev = \case
          [] ->
            reverse (reverse curRev : cellsRev)
          n : rest -> case n of
            TexAmpersand _sp  -> go (reverse curRev : cellsRev) [] rest
            TexText {}        -> go cellsRev (n : curRev) rest
            TexSpace {}       -> go cellsRev (n : curRev) rest
            TexParBreak {}    -> go cellsRev (n : curRev) rest
            TexTilde {}       -> go cellsRev (n : curRev) rest
            TexBracketChar {} -> go cellsRev (n : curRev) rest
            TexRowBreak {}    -> go cellsRev (n : curRev) rest
            TexLigature {}    -> go cellsRev (n : curRev) rest
            TexEscapeChar {}  -> go cellsRev (n : curRev) rest
            TexComment {}     -> go cellsRev (n : curRev) rest
            TexVerb {}        -> go cellsRev (n : curRev) rest
            TexMath {}        -> go cellsRev (n : curRev) rest
            TexBraceGroup {}  -> go cellsRev (n : curRev) rest
            TexCommand {}     -> go cellsRev (n : curRev) rest
            TexEnv {}         -> go cellsRev (n : curRev) rest
            TexRawEnv {}      -> go cellsRev (n : curRev) rest

    isMeaningfulCellNode :: TexNode -> Bool
    isMeaningfulCellNode = \case
      TexSpace {}    -> False
      TexParBreak {} -> False
      TexComment {}  -> False
      TexAmpersand {} -> False
      TexCommand _sp nm _st ->
        nm `notElem` ["hline", "toprule", "midrule", "bottomrule", "cline", "cmidrule", "addlinespace"]
      TexText _sp txt -> not (T.null (T.strip txt))
      TexTilde {}    -> False
      TexBracketChar {} -> True
      TexRowBreak {} -> False
      TexLigature {} -> True
      TexEscapeChar {} -> True
      TexVerb {}     -> True
      TexMath {}     -> True
      TexBraceGroup {} -> True
      TexEnv {}      -> True
      TexRawEnv {}   -> False

lowerCommand
  :: LatexPolicy
  -> SegmentKind
  -> Bool
  -> Span
  -> Text
  -> [TexNode]
  -> LowerAcc
  -> ([TexNode], Bool, LowerAcc)
lowerCommand latexPol segKind isFoc cmdSp cmdName rest acc =
  -- 1. Check user-configured `[latex]` macro roles first (allowing project overrides)
  case Map.lookup cmdName (lxpMacros latexPol) of
    Just userRole ->
      applyUserMacroRole userRole
    Nothing ->
      -- 2. Check built-in standard LaTeX command dictionary
      case Map.lookup cmdName builtinCommandMap of
        Just spec ->
          applyBuiltinSpec spec
        Nothing ->
          -- 3. Unknown user macro: consume contiguous `[opt]` / `{arg}` tokens,
          --    emit E104_OpaqueMacro (SevInfo), and project an opaque nominal atom!
          let (endSp, afterArgs) = consumeContiguousArgs cmdSp rest
              fullSp             = mergeSpan cmdSp endSp
              diag               = mkOpaqueMacroDiag cmdName fullSp False
              piece              = ProsePiece fullSp (ProseRef RefNominalMacro) isFoc cmdName
          in (afterArgs, isFoc, pushPiece piece (pushDiag diag acc))
  where
    applyUserMacroRole :: LatexMacroRole -> ([TexNode], Bool, LowerAcc)
    applyUserMacroRole = \case
      MacroCode ->
        lowerCodeWrapper
      MacroFocus ->
        lowerInlineWrapper True
      MacroProse ->
        lowerInlineWrapper isFoc
      MacroNominal ->
        let (endSp, afterArgs) = consumeContiguousArgs cmdSp rest
            fullSp             = mergeSpan cmdSp endSp
            piece              = ProsePiece fullSp (ProseRef RefNominalMacro) isFoc cmdName
        in (afterArgs, isFoc, pushPiece piece acc)
      MacroParentheticalCite ->
        lowerRefCommand RefParentheticalCite
      MacroTextualCite ->
        lowerRefCommand RefTextualCite
      MacroCrossRef ->
        lowerRefCommand RefCrossRef
      MacroIgnore ->
        let (_endSp, afterArgs) =
              case takeBraceGroup True (dropOptionalBracket True rest) of
                Just (grpSp, _in, afterOne) -> consumeContiguousArgs grpSp afterOne
                Nothing                     -> consumeContiguousArgs cmdSp rest
        in (afterArgs, isFoc, pushBarrier acc)

    applyBuiltinSpec :: BuiltinCmdSpec -> ([TexNode], Bool, LowerAcc)
    applyBuiltinSpec = \case
      CmdTitle ->
        let afterOpt = dropOptionalBracket True rest
        in case takeBraceGroup True afterOpt of
             Just (grpSp, titleNodes, afterTitle) ->
               let titleTxt   = nodesToPlainTitle titleNodes
                   fullSp     = mergeSpan cmdSp grpSp
                   accFlushed = flushParagraph segKind acc
                   alreadyHasH1 = any isH1Block (laBlocksRev accFlushed)
                   accOut =
                     if T.null titleTxt || alreadyHasH1
                       then accFlushed
                       else accFlushed { laBlocksRev = LBlkHeading H1 titleTxt fullSp : laBlocksRev accFlushed }
               in (afterTitle, isFoc, accOut)
             Nothing ->
               (rest, isFoc, pushBarrier acc)

      CmdSection lvl ->
        let afterOpt = dropOptionalBracket True rest
        in case takeBraceGroup True afterOpt of
             Just (grpSp, titleNodes, afterSec) ->
               let titleTxt   = nodesToPlainTitle titleNodes
                   fullSp     = mergeSpan cmdSp grpSp
                   accFlushed = flushParagraph segKind acc
                   accWithHdr = accFlushed { laBlocksRev = LBlkHeading lvl titleTxt fullSp : laBlocksRev accFlushed }
               in (afterSec, isFoc, accWithHdr)
             Nothing ->
               (rest, isFoc, pushBarrier acc)

      CmdPar ->
        (rest, isFoc, flushParagraph segKind acc)

      CmdCode1 ->
        lowerCodeWrapper

      CmdFocus1 ->
        lowerInlineWrapper True

      CmdFocusSwitch ->
        (rest, True, pushBarrier acc)

      CmdNeutralSwitch ->
        (rest, isFoc, pushBarrier acc)

      CmdProse1 ->
        let afterOpt = snd (dropAllOptionalBrackets True cmdSp rest)
        in case takeBraceGroup True afterOpt of
             Just (_grpSp, innerNodes, afterGrp) ->
               let acc' = lowerNodeStream latexPol segKind isFoc innerNodes acc
               in (afterGrp, isFoc, acc')
             Nothing ->
               (afterOpt, isFoc, pushBarrier acc)

      CmdProse2First ->
        case takeBraceGroup True rest of
          Just (_sp1, firstNodes, after1) ->
            let after2 = case takeBraceGroup True after1 of
                  Just (_sp2, _secondNodes, rem2) -> rem2
                  Nothing                         -> after1
                acc' = lowerNodeStream latexPol segKind isFoc firstNodes acc
            in (after2, isFoc, acc')
          Nothing ->
            (rest, isFoc, pushBarrier acc)

      CmdProse2Second ->
        let afterOpt = snd (dropAllOptionalBrackets True cmdSp rest)
        in case takeBraceGroup True afterOpt of
             Just (_sp1, _firstNodes, after1) ->
               case takeBraceGroup True after1 of
                 Just (_sp2, secondNodes, after2) ->
                   let acc' = lowerNodeStream latexPol segKind isFoc secondNodes acc
                   in (after2, isFoc, acc')
                 Nothing ->
                   (after1, isFoc, pushBarrier acc)
             Nothing ->
               (afterOpt, isFoc, pushBarrier acc)

      CmdProse3Third ->
        case takeBraceGroup True rest of
          Just (_sp1, _n1, after1) ->
            case takeBraceGroup True after1 of
              Just (_sp2, _n2, after2) ->
                case takeBraceGroup True after2 of
                  Just (_sp3, thirdNodes, after3) ->
                    let acc' = lowerNodeStream latexPol segKind isFoc thirdNodes acc
                    in (after3, isFoc, acc')
                  Nothing -> (after2, isFoc, pushBarrier acc)
              Nothing -> (after1, isFoc, pushBarrier acc)
          Nothing -> (rest, isFoc, pushBarrier acc)

      CmdMulticolumn ->
        case takeBraceGroup True rest of
          Just (_sp1, _n1, after1) ->
            case takeBraceGroup True after1 of
              Just (_sp2, _n2, after2) ->
                case takeBraceGroup True after2 of
                  Just (_sp3, cellNodes, after3) ->
                    let acc' = lowerNodeStream latexPol segKind isFoc cellNodes acc
                    in (after3, isFoc, acc')
                  Nothing -> (after2, isFoc, pushBarrier acc)
              Nothing -> (after1, isFoc, pushBarrier acc)
          Nothing -> (rest, isFoc, pushBarrier acc)

      CmdHyperref ->
        let afterOpt = dropOptionalBracket True rest
        in case takeBraceGroup True afterOpt of
             Just (_grpSp, anchorNodes, afterAnchor) ->
               let acc' = lowerNodeStream latexPol segKind isFoc anchorNodes acc
               in (afterAnchor, isFoc, acc')
             Nothing ->
               (afterOpt, isFoc, pushBarrier acc)

      CmdMath1 ->
        case takeBraceGroup True rest of
          Just (grpSp, mathNodes, afterMath) ->
            let fullSp  = mergeSpan cmdSp grpSp
                mathTxt = T.strip (nodesToCodeText mathNodes)
                acc'    =
                  if T.null mathTxt
                    then pushBarrier acc
                    else pushPiece (ProsePiece fullSp ProseMath isFoc mathTxt) acc
            in (afterMath, isFoc, acc')
          Nothing ->
            (rest, isFoc, pushBarrier acc)

      CmdCiteParenthetical ->
        lowerRefCommand RefParentheticalCite

      CmdCiteTextual ->
        lowerRefCommand RefTextualCite

      CmdCrossRef ->
        lowerRefCommand RefCrossRef

      CmdFootnote ->
        lowerOutOfBandProse

      CmdCaption ->
        lowerOutOfBandProse

      CmdStrikethrough1 ->
        case takeBraceGroup True rest of
          Just (_grpSp, _retracted, afterGrp) -> (afterGrp, isFoc, pushBarrier acc)
          Nothing                             -> (rest, isFoc, pushBarrier acc)

      CmdSymbolAtom symTxt ->
        let (endSp, afterEmptyBrace) =
              case takeContiguousBraceGroup cmdSp rest of
                Just (grpSp, [], afterEmpty) -> (grpSp, afterEmpty)
                Just {}                      -> (cmdSp, rest)
                Nothing                      -> (cmdSp, rest)
            fullSp = mergeSpan cmdSp endSp
            piece  = ProsePiece fullSp ProseAtom isFoc symTxt
        in (afterEmptyBrace, isFoc, pushPiece piece acc)

      CmdAccent ->
        case takeBraceGroup False rest of
          Just (grpSp, inner, afterGrp) ->
            let fullSp = mergeSpan cmdSp grpSp
                chTxt  = T.strip (nodesToPlainTitle inner)
                piece  = ProsePiece fullSp ProseAtom isFoc (if T.null chTxt then "a" else chTxt)
            in (afterGrp, isFoc, pushPiece piece acc)
          Nothing ->
            case rest of
              [] -> ([], isFoc, acc)
              n : afterNode -> case n of
                TexText txtSp txt ->
                  case T.uncons txt of
                    Nothing -> (afterNode, isFoc, acc)
                    Just (firstCh, remTxt) ->
                      let Pos ln col off = spanStart txtSp
                          afterChPos     = advancePosChar (Pos ln col off) firstCh
                          accFullSp      = Span (spanFile cmdSp) (spanStart cmdSp) afterChPos
                          remSpan        = Span (spanFile txtSp) afterChPos (spanEnd txtSp)
                          remNodes       =
                            if T.null remTxt
                              then afterNode
                              else TexText remSpan remTxt : afterNode
                          piece = ProsePiece accFullSp ProseAtom isFoc (T.singleton firstCh)
                      in (remNodes, isFoc, pushPiece piece acc)
                TexSpace {}       -> (rest, isFoc, acc)
                TexParBreak {}    -> (rest, isFoc, acc)
                TexTilde {}       -> (rest, isFoc, acc)
                TexAmpersand {}   -> (rest, isFoc, acc)
                TexBracketChar {} -> (rest, isFoc, acc)
                TexRowBreak {}    -> (rest, isFoc, acc)
                TexLigature {}    -> (rest, isFoc, acc)
                TexEscapeChar {}  -> (rest, isFoc, acc)
                TexComment {}     -> (rest, isFoc, acc)
                TexVerb {}        -> (rest, isFoc, acc)
                TexMath {}        -> (rest, isFoc, acc)
                TexBraceGroup {}  -> (rest, isFoc, acc)
                TexCommand {}     -> (rest, isFoc, acc)
                TexEnv {}         -> (rest, isFoc, acc)
                TexRawEnv {}      -> (rest, isFoc, acc)

      CmdMetaIgnore arity ->
        let (_endSp, afterArgs) = consumeUpToNBraceArgs arity cmdSp rest
        in (afterArgs, isFoc, pushBarrier acc)

      CmdDefIgnore ->
        let (_endSp, afterDef) = consumeDefSignature cmdSp rest
        in (afterDef, isFoc, pushBarrier acc)

    isH1Block :: LowerBlock -> Bool
    isH1Block = \case
      LBlkHeading H1 _t _s -> True
      LBlkHeading H2 _t _s -> False
      LBlkHeading H3 _t _s -> False
      LBlkHeading H4 _t _s -> False
      LBlkHeading H5 _t _s -> False
      LBlkHeading H6 _t _s -> False
      LBlkSegment {}       -> False

    lowerCodeWrapper :: ([TexNode], Bool, LowerAcc)
    lowerCodeWrapper =
      let afterOpt = dropOptionalBracket True rest
      in case takeBraceGroup True afterOpt of
           Just (grpSp, codeNodes, afterCode) ->
             let fullSp  = mergeSpan cmdSp grpSp
                 codeTxt = T.strip (nodesToCodeText codeNodes)
                 acc' =
                   if T.null codeTxt
                     then pushBarrier acc
                     else
                       pushCodeSpan codeTxt fullSp
                         (pushPiece (ProsePiece fullSp ProseCode isFoc codeTxt) acc)
             in (afterCode, isFoc, acc')
           Nothing ->
             (afterOpt, isFoc, pushBarrier acc)

    lowerInlineWrapper :: Bool -> ([TexNode], Bool, LowerAcc)
    lowerInlineWrapper innerFoc =
      let afterOpt = dropOptionalBracket True rest
      in case takeBraceGroup True afterOpt of
           Just (_grpSp, innerNodes, afterGrp) ->
             let acc' = lowerNodeStream latexPol segKind innerFoc innerNodes acc
             in (afterGrp, isFoc, acc')
           Nothing ->
             (afterOpt, isFoc, pushBarrier acc)

    lowerRefCommand :: ProseRefKind -> ([TexNode], Bool, LowerAcc)
    lowerRefCommand refKind =
      let (optEndSp, afterOpts) = dropAllOptionalBrackets True cmdSp rest
      in case takeBraceGroup True afterOpts of
           Just (grpSp, keyNodes, afterKey) ->
             let fullSp = mergeSpan cmdSp grpSp
                 keyTxt = T.strip (nodesToCodeText keyNodes)
                 label  = if T.null keyTxt then cmdName else cmdName <> ":" <> keyTxt
                 piece  = ProsePiece fullSp (ProseRef refKind) isFoc label
             in (afterKey, isFoc, pushPiece piece acc)
           Nothing ->
             let fullSp = mergeSpan cmdSp optEndSp
                 piece  = ProsePiece fullSp (ProseRef refKind) isFoc cmdName
             in (afterOpts, isFoc, pushPiece piece acc)

    -- Lift \footnote{...} and \caption{...} into out-of-band ProseSegments so they
    -- never fracture the host clause while still linting every sentence inside them!
    lowerOutOfBandProse :: ([TexNode], Bool, LowerAcc)
    lowerOutOfBandProse =
      let afterOpt = dropOptionalBracket True rest
      in case takeBraceGroup True afterOpt of
           Just (_grpSp, subNodes, afterSub) ->
             let subAcc =
                   flushParagraph SegParagraph
                     (lowerNodeStream latexPol SegParagraph False subNodes emptyLowerAcc)
                 subSegBlocksRev = filter isSegBlock (laBlocksRev subAcc)
                 acc' = acc
                   { laAtomsRev  = InlineBarrier : laAtomsRev acc
                   , laOutOfBand = subSegBlocksRev <> laOutOfBand acc
                   , laCodeRev   = laCodeRev subAcc <> laCodeRev acc
                   , laDiagsRev  = laDiagsRev subAcc <> laDiagsRev acc
                   }
             in (afterSub, isFoc, acc')
           Nothing ->
             (afterOpt, isFoc, pushBarrier acc)

    isSegBlock :: LowerBlock -> Bool
    isSegBlock = \case
      LBlkSegment {} -> True
      LBlkHeading {} -> False

-- =============================================================================
-- Text Extraction & Section Grouping
-- =============================================================================

nodesToCodeText :: [TexNode] -> Text
nodesToCodeText = T.concat . map one
  where
    one :: TexNode -> Text
    one = \case
      TexText _sp t             -> t
      TexSpace _sp _nl          -> " "
      TexParBreak _sp           -> " "
      TexTilde _sp              -> " "
      TexAmpersand _sp          -> "&"
      TexBracketChar _sp c      -> T.singleton c
      TexRowBreak _sp           -> " "
      TexLigature _sp t         -> t
      TexEscapeChar _sp c       -> T.singleton c
      TexComment _sp _b         -> ""
      TexVerb _sp t             -> t
      TexMath _sp _d t          -> t
      TexBraceGroup _sp ns      -> nodesToCodeText ns
      TexCommand _sp nm starred -> "\\" <> nm <> (if starred then "*" else "")
      TexEnv _sp _nm ns         -> nodesToCodeText ns
      TexRawEnv _sp _nm raw     -> raw

nodesToPlainTitle :: [TexNode] -> Text
nodesToPlainTitle =
  T.unwords . T.words . collect
  where
    collect :: [TexNode] -> Text
    collect = \case
      [] -> ""
      n : rest -> case n of
        TexText _sp t        -> t <> collect rest
        TexSpace _sp _nl     -> " " <> collect rest
        TexParBreak _sp      -> " " <> collect rest
        TexTilde _sp         -> " " <> collect rest
        TexAmpersand _sp     -> "&" <> collect rest
        TexBracketChar _sp c -> T.singleton c <> collect rest
        TexRowBreak _sp      -> " " <> collect rest
        TexLigature _sp t    -> t <> collect rest
        TexEscapeChar _sp c  -> T.singleton c <> collect rest
        TexComment {}        -> collect rest
        TexVerb _sp t        -> t <> collect rest
        TexMath _sp _d t     -> t <> collect rest
        TexBraceGroup _sp ns -> collect ns <> collect rest
        TexEnv _sp _nm ns    -> collect ns <> collect rest
        TexRawEnv {}         -> collect rest
        TexCommand cmdSp nm _s ->
          case Map.lookup nm builtinCommandMap of
            Nothing ->
              nm <> collect rest
            Just spec -> case spec of
              CmdSymbolAtom sym ->
                sym <> collect rest
              CmdMetaIgnore arity ->
                let (_endSp, afterMeta) = consumeUpToNBraceArgs arity cmdSp rest
                in collect afterMeta
              CmdDefIgnore ->
                let (_endSp, afterDef) = consumeDefSignature cmdSp rest
                in collect afterDef
              CmdFootnote ->
                let (_endSp, afterFn) = consumeUpToNBraceArgs 1 cmdSp rest
                in collect afterFn
              CmdStrikethrough1 ->
                let (_endSp, afterSt) = consumeUpToNBraceArgs 1 cmdSp rest
                in collect afterSt
              CmdProse2First ->
                case takeBraceGroup True rest of
                  Just (_sp1, firstNodes, after1) ->
                    let after2 = case takeBraceGroup True after1 of
                          Just (_sp2, _secondNodes, rem2) -> rem2
                          Nothing                         -> after1
                    in collect firstNodes <> collect after2
                  Nothing -> collect rest
              CmdProse2Second ->
                case takeBraceGroup True (snd (dropAllOptionalBrackets True cmdSp rest)) of
                  Just (_sp1, _firstNodes, after1) ->
                    case takeBraceGroup True after1 of
                      Just (_sp2, secondNodes, after2) ->
                        collect secondNodes <> collect after2
                      Nothing -> collect after1
                  Nothing -> collect rest
              CmdSection {}         -> collect rest
              CmdTitle              -> collect rest
              CmdPar                -> " " <> collect rest
              CmdCode1              -> collect rest
              CmdFocus1             -> collect rest
              CmdFocusSwitch        -> collect rest
              CmdNeutralSwitch      -> collect rest
              CmdProse1             -> collect rest
              CmdProse3Third        -> collect rest
              CmdMulticolumn        -> collect rest
              CmdHyperref           -> collect rest
              CmdMath1              -> collect rest
              CmdCiteParenthetical  -> collect rest
              CmdCiteTextual        -> collect rest
              CmdCrossRef           -> collect rest
              CmdCaption            -> collect rest
              CmdAccent             -> collect rest

data LatexGroupState
  = LGroupPreamble ![ProseSegment]
  | LGroupHeading !HeadingLevel !Text !Span ![ProseSegment]
  deriving stock (Eq, Show)

groupLatexSections :: FilePath -> [LowerBlock] -> [ParsedSection]
groupLatexSections fp = go (LGroupPreamble [])
  where
    go :: LatexGroupState -> [LowerBlock] -> [ParsedSection]
    go st [] = flush st
    go st (blk : rest) = case blk of
      LBlkHeading lvl title hdrSpan ->
        flush st <> go (LGroupHeading lvl title hdrSpan []) rest
      LBlkSegment kind segSpan pieces ->
        case kind of
          SegBlockQuote ->
            go st rest
          SegParagraph ->
            go (push (ProseSegment kind segSpan pieces) st) rest
          SegListItem ->
            go (push (ProseSegment kind segSpan pieces) st) rest
          SegAlert {} ->
            go (push (ProseSegment kind segSpan pieces) st) rest
          SegTableCell ->
            go (push (ProseSegment kind segSpan pieces) st) rest

    push :: ProseSegment -> LatexGroupState -> LatexGroupState
    push seg = \case
      LGroupPreamble segsRev ->
        LGroupPreamble (seg : segsRev)
      LGroupHeading lvl title sp segsRev ->
        LGroupHeading lvl title sp (seg : segsRev)

    flush :: LatexGroupState -> [ParsedSection]
    flush = \case
      LGroupPreamble [] ->
        []
      LGroupPreamble segsRev ->
        [ ParsedSection
            { psecFile     = fp
            , psecHeader   = PreambleHeader
            , psecSegments = reverse segsRev
            }
        ]
      LGroupHeading lvl title sp segsRev ->
        [ ParsedSection
            { psecFile     = fp
            , psecHeader   = HeadingHeader lvl title sp
            , psecSegments = reverse segsRev
            }
        ]
