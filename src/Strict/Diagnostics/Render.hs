-- | Compiler-grade diagnostic formatter displaying source locations, formal
-- typing judgments, source-line carets, algorithm provenance, and AST-guided
-- rewrite patches.
module Strict.Diagnostics.Render
  ( RenderOptions (..)
  , defaultRenderOptions
  , renderDiagnostics
  , renderDiagnosticOne
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Types.Span

data RenderOptions = RenderOptions
  { roShowExplanations :: !Bool
  , roShowPatches      :: !Bool
  , roUseColor         :: !Bool
  }
  deriving stock (Eq, Show)

defaultRenderOptions :: RenderOptions
defaultRenderOptions = RenderOptions
  { roShowExplanations = True
  , roShowPatches      = True
  , roUseColor         = True
  }

renderDiagnostics :: RenderOptions -> Text -> [Diagnostic] -> Text
renderDiagnostics opts sourceDoc diags =
  let srcLines = T.lines sourceDoc
      sorted   = sortOn (spanStart . diagSpan) diags
  in if null sorted
       then cGreen opts "OK" <> " -- 0 type/discourse errors detected.\n"
       else
         T.intercalate "\n" (map (renderDiagnosticOne opts srcLines) sorted)
         <> "\n" <> renderSummary opts sorted

renderDiagnosticOne :: RenderOptions -> [Text] -> Diagnostic -> Text
renderDiagnosticOne opts srcLines Diagnostic {..} =
  let Span {..} = diagSpan
      ln        = posLine spanStart
      col       = posCol spanStart
      endCol    = if posLine spanEnd == ln
                    then max (col + 1) (posCol spanEnd)
                    else col + 6
      sevBadge  = case diagSeverity of
        SevError   -> cRed opts   ("error[" <> lintCodeTag diagCode <> "]")
        SevWarning -> cYellow opts ("warning[" <> lintCodeTag diagCode <> "]")
        SevInfo    -> cCyan opts  ("info[" <> lintCodeTag diagCode <> "]")
      locHeader =
        cBold opts (T.pack spanFile <> ":" <> T.pack (show ln) <> ":" <> T.pack (show col))
        <> ": " <> sevBadge <> " " <> cBold opts diagHeadline
      ruleLine =
        "  " <> cDim opts ("|- Rule: " <> lintFormalRule diagCode <> "  [" <> diagAlgorithm <> "]")
      snippetLines =
        if ln >= 1 && ln <= length srcLines
          then
            let rawLn   = srcLines !! (ln - 1)
                lnStr   = T.pack (show ln)
                pad     = T.replicate (T.length lnStr) " "
                carets  = T.replicate (max 0 (col - 1)) " "
                          <> cRed opts (T.replicate (max 1 (min 40 (endCol - col))) "^")
            in [ "  " <> pad   <> " |"
               , "  " <> lnStr <> " | " <> rawLn
               , "  " <> pad   <> " | " <> carets
               ]
          else []
      explLines =
        if roShowExplanations opts
          then [ "  " <> cCyan opts "= note: " <> diagExplanation ]
          else []
      patchLines =
        if roShowPatches opts && not (null diagPatches)
          then
            [ "  " <> cGreen opts "= fix:  " <> patchSummary p
              <> (if T.null (patchReplacement p)
                    then " (delete span)"
                    else "  =>  " <> patchReplacement p)
            | p <- take 2 diagPatches
            ]
          else []
  in T.unlines ([locHeader, ruleLine] <> snippetLines <> explLines <> patchLines)

renderSummary :: RenderOptions -> [Diagnostic] -> Text
renderSummary opts diags =
  let errs  = length [() | d <- diags, diagSeverity d == SevError]
      warns = length [() | d <- diags, diagSeverity d == SevWarning]
  in cBold opts "Summary: "
     <> cRed opts (T.pack (show errs) <> " error(s)")
     <> ", "
     <> cYellow opts (T.pack (show warns) <> " warning(s)")
     <> " across " <> T.pack (show (length diags)) <> " static-analysis violation(s).\n"

cRed, cYellow, cGreen, cCyan, cBold, cDim :: RenderOptions -> Text -> Text
cRed    o t = if roUseColor o then "\ESC[31;1m" <> t <> "\ESC[0m" else t
cYellow o t = if roUseColor o then "\ESC[33;1m" <> t <> "\ESC[0m" else t
cGreen  o t = if roUseColor o then "\ESC[32;1m" <> t <> "\ESC[0m" else t
cCyan   o t = if roUseColor o then "\ESC[36m"   <> t <> "\ESC[0m" else t
cBold   o t = if roUseColor o then "\ESC[1m"    <> t <> "\ESC[0m" else t
cDim    o t = if roUseColor o then "\ESC[2m"    <> t <> "\ESC[0m" else t
