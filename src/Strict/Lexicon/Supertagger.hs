-- | Morphosyntactic tokenizer and CCG supertagger assigning refined directional
-- lexical categories, ontological sorts, and modification modes to surface tokens.
module Strict.Lexicon.Supertagger
  ( Token (..)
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
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Strict.Config (LexiconPolicy (..), emptyLexiconPolicy)
import Strict.Env.SymbolTable
import Strict.Markdown.CommonMark
  ( ParsedMarkdown (..)
  , ParsedSection (..)
  , PieceKind (..)
  , ProseSegment (..)
  , parseCommonMarkDocument
  )
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Semantics.TCL
import Strict.Syntax.CCG
import Strict.Types.Span

data Token = Token
  { tokSurface  :: !Text
  , tokLower    :: !Text
  , tokIsCode   :: !Bool -- ^ Backtick-quoted literal identifier from CommonMark `code`
  , tokIsMath   :: !Bool -- ^ TeX math literal from CommonMark `$...$`
  , tokFocused  :: !Bool -- ^ Rooth (1992) focus F-marking from `*emph*` / `**strong**`
  , tokSpan     :: !Span
  }
  deriving stock (Eq, Show)

-- | Convert span-indexed CommonMark 'ProseSegment's directly into sentence
-- token streams paired with Grosz & Sidner (1986) discourse-segment boundaries
-- (zero intermediate string stripping and zero reverse coordinate mapping!).
tokenizeProseSegments :: [ProseSegment] -> [(Bool, [Token])]
tokenizeProseSegments segs =
  concat
    [ zip (True : repeat False) sents
    | ProseSegment {..} <- segs
    , let rawToks = concatMap pieceToTokens psegPieces
          sents   = splitOnSentenceTerminators (fuseMultiwordExpressions rawToks)
    , not (null sents)
    ]
  where
    pieceToTokens :: (Span, PieceKind, Bool, Text) -> [Token]
    pieceToTokens (sp, kind, isFoc, txt) = case kind of
      PieceSpace     -> []
      PieceDirective -> []
      PieceCode      ->
        [ Token txt (T.toCaseFold txt) True False isFoc sp ]
      PieceMath      ->
        [ Token txt (T.toCaseFold txt) False True isFoc sp ]
      PieceText      ->
        let Pos startLn startCol startOff = spanStart sp
        in scanTokens (spanFile sp) isFoc startLn startCol startOff txt

-- | Tokenize a raw Markdown snippet via the CommonMark tagless-final frontend.
tokenizeSentences :: FilePath -> Int -> Text -> [[Token]]
tokenizeSentences fp startLine rawBlock =
  map snd (tokenizeSegmentedSentences fp startLine rawBlock)

tokenizeSegmentedSentences :: FilePath -> Int -> Text -> [(Bool, [Token])]
tokenizeSegmentedSentences fp startLine rawBlock =
  let padded = T.replicate (max 0 (startLine - 1)) "\n" <> rawBlock
      pm     = parseCommonMarkDocument fp padded
      segs   = concatMap psecSegments (pmSections pm)
  in tokenizeProseSegments segs

scanTokens :: FilePath -> Bool -> Int -> Int -> Int -> Text -> [Token]
scanTokens fp isFoc = go
  where
    go line col off txt =
      case T.uncons txt of
        Nothing -> []
        Just (c, rest) ->
          if c == '\n'
           then go (line + 1) 1 (off + 1) rest
           else if isSpace c
             then go line (col + 1) (off + 1) rest
             else if c `elem` [';', '!', '?', ',', '(', ')', ':']
               then
                 let s  = T.singleton c
                     sp = Span fp (Pos line col off) (Pos line (col + 1) (off + 1))
                 in Token s s False False isFoc sp : go line (col + 1) (off + 1) rest
             else if c == '.' && not (startsRelativePath rest)
               then
                 let s  = "."
                     sp = Span fp (Pos line col off) (Pos line (col + 1) (off + 1))
                 in Token s s False False isFoc sp : go line (col + 1) (off + 1) rest
             else
               -- Check measure / complexity prefix like "O(1)", "O(n)"
               if (c == 'O' && "(" `T.isPrefixOf` rest)
                 then
                   let (inside, afterParen) = T.break (== ')') rest
                       full = "O" <> inside <> T.take 1 afterParen
                       len  = T.length full
                       sp   = Span fp (Pos line col off) (Pos line (col + len) (off + len))
                   in Token full (T.toCaseFold full) False False isFoc sp
                        : go line (col + len) (off + len) (T.drop 1 afterParen)
                 else
                   let (word, afterWord) = spanTokenWithInternalDots txt
                       wFinal = if T.null word then T.singleton c else word
                       afterFinal = if T.null word then rest else afterWord
                       len = T.length wFinal
                       sp  = Span fp (Pos line col off) (Pos line (col + len) (off + len))
                   in Token wFinal (T.toCaseFold wFinal) False False isFoc sp
                        : go line (col + len) (off + len) afterFinal

    startsRelativePath :: Text -> Bool
    startsRelativePath r =
      "/" `T.isPrefixOf` r || "\\" `T.isPrefixOf` r

    spanTokenWithInternalDots :: Text -> (Text, Text)
    spanTokenWithInternalDots = collect ""
      where
        collect acc remTxt =
          case T.uncons remTxt of
            Nothing -> (acc, "")
            Just (ch, afterCh)
              | isWordChar ch ->
                  collect (acc <> T.singleton ch) afterCh
              | ch == '.'
              , Just (nxt, _) <- T.uncons afterCh
              , isWordChar nxt ->
                  collect (acc <> ".") afterCh
              | otherwise -> (acc, remTxt)

    isWordChar ch =
      isAlphaNum ch || ch `elem` ['-', '_', '/', '\\', '\'', '<', '>', '%', '@', '+']

-- | Fuse contractions ("don't" -> "do" + "not") and multi-word quantificational
-- or discourse units ("< 10ms", "for example", "known as", "there will be").
fuseMultiwordExpressions :: [Token] -> [Token]
fuseMultiwordExpressions = \case
  [] -> []
  -- Expand English negative contractions into Aux + "not"
  (t : ts)
    | Just (auxBase, negSurf) <- expandContraction (tokLower t) ->
        let tAux = Token auxBase auxBase False False (tokFocused t) (tokSpan t)
            tNeg = Token negSurf "not" False False (tokFocused t) (tokSpan t)
        in tAux : tNeg : fuseMultiwordExpressions ts
  -- Fuse comparator + numeric unit ("<" + "10ms" -> "<10ms")
  (t1 : t2 : ts)
    | tokLower t1 `elem` ["<", "<=", ">", ">=", "~"]
    , T.any isDigit (tokLower t2) ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> tokSurface t2
        in Token sf (T.toCaseFold sf) False False (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  -- Fuse numeric + unit ("10" + "ms" / "retries" / "bytes")
  (t1 : t2 : ts)
    | T.all isDigit (tokLower t1)
    , tokLower t2 `elem` ["ms", "us", "ns", "s", "sec", "bytes", "kb", "mb", "gb", "retries", "threads", "ops", "rps"] ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> " " <> tokSurface t2
        in Token sf (T.toCaseFold sf) False False (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  -- Fuse "for example" / "in particular" / "known as" / "other than"
  (t1 : t2 : ts)
    | (tokLower t1, tokLower t2) `elem`
        [ ("for", "example")
        , ("in", "particular")
        , ("known", "as")
        , ("other", "than")
        ] ->
        let sp = mergeSpan (tokSpan t1) (tokSpan t2)
            sf = tokSurface t1 <> " " <> tokSurface t2
        in Token sf (tokLower t1 <> " " <> tokLower t2) False False (tokFocused t1 || tokFocused t2) sp
             : fuseMultiwordExpressions ts
  (t : ts) -> t : fuseMultiwordExpressions ts
  where
    expandContraction = \case
      "don't"    -> Just ("do", "not")
      "doesn't"  -> Just ("does", "not")
      "didn't"   -> Just ("did", "not")
      "won't"    -> Just ("will", "not")
      "can't"    -> Just ("can", "not")
      "cannot"   -> Just ("can", "not")
      "isn't"    -> Just ("is", "not")
      "aren't"   -> Just ("are", "not")
      "wasn't"   -> Just ("was", "not")
      "shouldn't"-> Just ("should", "not")
      "mustn't"  -> Just ("must", "not")
      _          -> Nothing

splitOnSentenceTerminators :: [Token] -> [[Token]]
splitOnSentenceTerminators = go 0 []
  where
    go :: Int -> [Token] -> [Token] -> [[Token]]
    go _ acc [] = [reverse acc | not (null acc)]
    go pDepth acc (t : ts)
      | tokSurface t == "(" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
          in go (pDepth + 1) (commaTok : acc) ts
      | tokSurface t == ")" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
          in go (max 0 (pDepth - 1)) (commaTok : acc) ts
      | tokSurface t == ":" =
          let commaTok = t { tokSurface = ",", tokLower = "," }
          in go pDepth (commaTok : acc) ts
      | pDepth > 0 && tokSurface t `elem` [".", ";", "!", "?"] =
          -- Inside parenthetical citations/clauses (e.g. "(E000; E101; E201)" or "(Eisner 1996; Steedman 2000)"),
          -- never split into disjoint root sentences.
          let commaTok = t { tokSurface = ",", tokLower = "," }
          in go pDepth (commaTok : acc) ts
      | tokSurface t == "." && isAbbreviationBefore acc =
          -- Preserve abbreviations like `e.g.`, `i.e.`, `vs.`, `Ch.`, `Fig.`, `et al.`
          go pDepth acc ts
      | tokSurface t `elem` [".", "!", "?", ";"] =
          let sent = reverse acc
          in (if null sent then id else (sent :)) (go pDepth [] ts)
      | otherwise = go pDepth (t : acc) ts

    isAbbreviationBefore :: [Token] -> Bool
    isAbbreviationBefore (prev : _) =
      tokLower prev `elem`
        [ "e.g", "i.e", "vs", "al", "ch", "sec", "fig", "pp", "vol", "no", "cf", "approx" ]
    isAbbreviationBefore [] = False

-- | Assign one or more lexical CCG supertags ('Deriv' with 'RLex') to each token
-- in a sentence under static repository signature \Gamma.
supertagSentence :: SymbolTable -> [Token] -> [[Deriv]]
supertagSentence = supertagSentenceWith emptyLexiconPolicy

-- | Policy-aware variant of 'supertagSentence' honoring `[lexicon]`
-- allowlists and denylists from `strict.toml`.
supertagSentenceWith :: LexiconPolicy -> SymbolTable -> [Token] -> [[Deriv]]
supertagSentenceWith lexPol symTbl = map (supertagTokenWith lexPol symTbl)

supertagTokenWith :: LexiconPolicy -> SymbolTable -> Token -> [Deriv]
supertagTokenWith lexPol symTbl Token {..}
  -- 1. Punctuation
  | tokLower == "," =
      [ lexDeriv CatComma SemPunct emptyBag ]

  -- 2. Inline backtick code spans (post-Quine/Potts quotation pass):
  --    * Found in \Gamma_{ext}  -> Grounded sid (can witness Fault if symSort == Fault)
  --    * Expr / env / operational literal -> StdPrimitive
  --    * Other well-formed object-language mention -> AutonymousCode (\ulcorner s \urcorner)
  | tokIsCode =
      let (st, sSort, wit) = classifyInlineCode symTbl tokSurface tokLower tokSpan
          focTag = ["[F]" | tokFocused]
          ent    = EntityRef tokSurface tokSurface st sSort RoleSubj focTag tokSpan
          nom    = NomSem tokSurface tokSurface st sSort focTag [] False True True
      in [ lexDeriv (CatNP sSort) (SemNP ent False []) wit
         , lexDeriv (CatN sSort) (SemNom nom) wit
         ]

  -- 3. Complexity / Quantitative Measure / Inline TeX Math ("$O(n \\log n)$", "O(1)", "<10ms", "3 retries", "404")
  | tokIsMath || isMeasureToken tokSurface tokLower =
      let wit = if "o(" `T.isPrefixOf` tokLower
                  then WAsymptotic tokSurface tokSpan
                  else WQuantitative tokSurface tokSpan
          bag = emitWitness wit
          modSem = ModSem tokLower tokSurface EvidentialQuant TopSort AnimInanimatePassive Nothing False (Just wit) Nothing
          ent = EntityRef tokLower tokSurface (StdPrimitive tokSurface) Metric RoleObj [] tokSpan
      in [ lexDeriv (Slash Bwd (SlashMeta EvidentialQuant TopSort) vpCat vpCat) (SemMod modSem) bag
         , lexDeriv (Slash Fwd (SlashMeta EvidentialQuant TopSort) (CatN TopSort) (CatN TopSort)) (SemMod modSem) bag
         , lexDeriv (CatNP Metric) (SemNP ent False []) bag
         ]

  -- 4. Alias Binding Markers ("hereafter", "called", "termed", "known as")
  | tokLower `elem` ["hereafter", "called", "termed", "known as", "named"] =
      [ lexDeriv CatAliasMarker SemAliasBind emptyBag ]

  -- 5. Closed-class Determiners & Demonstratives
  | tokLower `elem` ["the", "a", "an", "each", "every", "any", "all", "its", "their", "our", "your"] =
      [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                 (SemDet tokLower (Just PolPos) Nothing)
                 emptyBag
      ]
  | tokLower == "no" =
      [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                 (SemDet "no" (Just PolNeg) Nothing)
                 emptyBag
      ]
  -- Ambiguous Bare vs Determiner Demonstratives ("this", "that", "these", "those")
  -- King (2001): complex demonstrative `this N` is sortally restricted (NP/N),
  -- whereas bare `this` is discourse-deictic NP[Deictic (BareDemonstrative)].
  | tokLower `elem` ["this", "that", "these", "those"] =
      let bareEnt = EntityRef tokLower tokSurface (Deictic (BareDemonstrative tokLower)) TopSort RoleSubj [] tokSpan
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) (CatNP TopSort) (CatN TopSort))
                    (SemDet tokLower (Just PolPos) (Just (DetDemonstrative tokLower)))
                    emptyBag
         , lexDeriv (CatNP TopSort) (SemNP bareEnt False []) emptyBag
         ]

  -- 6. Pronouns, Discourse Participants & Expletive "there"
  | tokLower `elem` ["it", "they", "them"] =
      let ent = EntityRef tokLower tokSurface (Deictic (PersonalAnaphor tokLower)) TopSort RoleSubj [] tokSpan
      in [ lexDeriv (CatNP TopSort) (SemNP ent False []) emptyBag ]
  | tokLower `elem` ["i", "we", "you"] =
      let ent = EntityRef tokLower tokSurface (Deictic (DiscourseParticipant tokLower)) Agent RoleSubj [] tokSpan
      in [ lexDeriv (CatNP Agent) (SemNP ent False []) emptyBag ]
  | tokLower == "there" =
      let ent = EntityRef "there" tokSurface (StdPrimitive "there") TopSort RoleSubj [] tokSpan
      in [ lexDeriv (CatNP TopSort) (SemNP ent False []) emptyBag ]

  -- 7. Conditional Subordinators & Discourse Connectives
  | tokLower `elem` ["if", "when", "whenever"] =
      [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Fwd (plainSlash TopSort) CatS CatS) CatS)
                 (SemCondSub False)
                 emptyBag
      , lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                 (SemCondSub False)
                 emptyBag
      ]
  | tokLower == "unless" =
      [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Fwd (plainSlash TopSort) CatS CatS) CatS)
                 (SemCondSub True)
                 emptyBag
      , lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                 (SemCondSub True)
                 emptyBag
      ]
  | Just rel <- lookupDiscourseAdv tokLower =
      let m = ModSem tokLower tokSurface Intersective TopSort AnimInanimatePassive Nothing False Nothing Nothing
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) CatS CatS) (SemDiscourseMod rel) emptyBag ]
         <> [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag
            | tokLower `elem` ["also", "then", "instead"]
            ]
         <> [ lexDeriv (Slash Bwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag
            | tokLower `elem` ["also", "then", "instead"]
            ]
  | Just rel <- lookupCoordinator tokLower =
      [ lexDeriv (Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) CatS CatS) CatS)
                 (SemCoordConj rel)
                 emptyBag
      ]

  -- 8. Auxiliaries, Modals, Copulas, and Negation
  | tokLower `elem` ["not", "never"] =
      let m = ModSem tokLower tokSurface Intersective TopSort AnimInanimatePassive (Just PolNeg) False Nothing Nothing
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag ]

  | tokLower `elem` ["will", "can", "could", "must", "should", "may", "might", "would", "shall"] =
      let m = ModSem tokLower tokSurface Intersective TopSort AnimInanimatePassive Nothing False Nothing Nothing
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod m) emptyBag ]

  -- "do" / "does" / "did": BOTH auxiliary (VP/VP) AND light main verb ((S\NP)/NP)!
  -- Handles BOTH `"I do this."` (main verb!) and `"I do not do this."` / `"It does not accept XML."` (auxiliary!)
  | tokLower `elem` ["do", "does", "did"] =
      let auxMod = ModSem "do" tokSurface Intersective TopSort AnimInanimatePassive Nothing False Nothing Nothing
          mainVp = VPSem "do" tokSurface tokSpan Agent AnimTeleoAutomaton Nothing TopSort Nothing [] [] PolPos False False False (Set.singleton "do")
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat) (SemMod auxMod) emptyBag
         , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat (CatNP TopSort)) (SemTrans mainVp) emptyBag
         ]

  -- Copula "is" / "are" / "be" / "was" / "were":
  -- Takes either predicative NP ("there will be an error", "`X` is `Y`") or predicative Adj ("the router is stateless")!
  | tokLower `elem` ["is", "are", "be", "was", "were"] =
      let copNP = VPSem "be" tokSurface tokSpan TopSort AnimInanimatePassive Nothing TopSort Nothing [] [] PolPos False False True (Set.singleton "be")
          adjCat = Slash Fwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)
      in [ lexDeriv (Slash Fwd (plainSlash TopSort) vpCat (CatNP TopSort)) (SemTrans copNP) emptyBag
         , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat adjCat) (SemCopulaAdj PolPos) emptyBag
         -- Passive auxiliary ("is rejected")
         , lexDeriv (Slash Fwd (plainSlash TopSort) vpCat vpCat)
                    (SemMod (ModSem "be" tokSurface Intersective TopSort AnimInanimatePassive Nothing False Nothing Nothing))
                    emptyBag
         ]

  -- 9. Prepositions (Controlled V-vs-N Attachment Supertags!)
  | Just prepSpecs <- lookupPreposition tokLower =
      [ lexDeriv cat sem emptyBag | (cat, sem) <- prepSpecs ]

  -- 10. Lexical Modifiers (Evaluative vs SubsectiveGradable vs Intersective + TCL Animacy!)
  | Just (mode, reqSort, reqAnim, isPrecond) <- lookupAdjectiveWith lexPol tokLower =
      let m = ModSem tokLower tokSurface mode reqSort reqAnim Nothing isPrecond Nothing Nothing
          adjDrv = lexDeriv (Slash Fwd (SlashMeta mode reqSort) (CatN reqSort) (CatN reqSort)) (SemMod m) emptyBag
          -- Dual-category technical noun/adjective ("binary": `binary payload` vs `the original binary`)
          dualNom =
            [ d
            | tokLower == "binary"
            , d <- openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
            ]
      in adjDrv : dualNom

  | Just (mode, reqSort, reqAnim) <- lookupAdverbWith lexPol tokLower =
      let m = ModSem tokLower tokSurface mode reqSort reqAnim Nothing False Nothing Nothing
      in [ lexDeriv (Slash Fwd (SlashMeta mode reqSort) vpCat vpCat) (SemMod m) emptyBag
         , lexDeriv (Slash Bwd (SlashMeta mode reqSort) vpCat vpCat) (SemMod m) emptyBag
         ]

  -- 11. Known Verbs (Transitive / Intransitive frames with selectional sorts & TCL animacy)
  | Just vEntries <- lookupVerbFramesWith lexPol tokLower tokSurface tokSpan =
      let nounFallback =
            [ d
            | tokLower `elem` dualNounVerbs
            , d <- openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
            ]
      in [ lexDeriv cat sem emptyBag | (cat, sem) <- vEntries ] <> nounFallback

  -- 12. Open-class Morphological & Repository-Grounded Resolution
  | otherwise = openClassSupertagsWith lexPol symTbl tokSurface tokLower tokFocused tokSpan
  where
    lexDeriv cat sem bag = Deriv
      { drvCat     = cat
      , drvSem     = sem
      , drvRule    = RLex
      , drvSpan    = tokSpan
      , drvSurface = tokSurface
      , drvEffects = bag
      }

isMeasureToken :: Text -> Text -> Bool
isMeasureToken surf low
  | "o(" `T.isPrefixOf` low && ")" `T.isSuffixOf` low = True
  | any (`T.isPrefixOf` low) ["<", "<=", ">", ">=", "~"] && T.any isDigit low = True
  | T.any isDigit low && any (`T.isSuffixOf` low)
      ["ms", "us", "ns", "s", "kb", "mb", "gb", "bytes", "retries", "threads", "rps", "%", "bit"] = True
  | low `elem` ["400", "401", "403", "404", "409", "422", "429", "500", "502", "503", "504"] = True
  | "/" `T.isPrefixOf` surf && T.length surf > 2 = True
  | otherwise = False

lookupDiscourseAdv :: Text -> Maybe RhetoricalRel
lookupDiscourseAdv = \case
  "however"       -> Just RContrast
  "conversely"    -> Just RContrast
  "instead"       -> Just RContrast
  "nevertheless"  -> Just RConcession
  "nonetheless"   -> Just RConcession
  "therefore"     -> Just RCauseResult
  "thus"          -> Just RCauseResult
  "consequently"  -> Just RCauseResult
  "specifically"  -> Just RElaboration
  "namely"        -> Just RElaboration
  "for example"   -> Just RElaboration
  "in particular" -> Just RElaboration
  "furthermore"   -> Just RContinuation
  "moreover"      -> Just RContinuation
  "additionally"  -> Just RContinuation
  "also"          -> Just RContinuation
  "then"          -> Just RContinuation
  _               -> Nothing

lookupCoordinator :: Text -> Maybe RhetoricalRel
lookupCoordinator = \case
  "and"      -> Just RContinuation
  "but"      -> Just RContrast
  "yet"      -> Just RContrast
  "whereas"  -> Just RContrast
  "while"    -> Just RContrast
  "although" -> Just RConcession
  "though"   -> Just RConcession
  "because"  -> Just RCauseResult
  "since"    -> Just RCauseResult
  "except"   -> Just RException
  _          -> Nothing

lookupPreposition :: Text -> Maybe [(Cat, SemVal)]
lookupPreposition = \case
  -- Mechanistic / Instrumental prepositions (VP-attaching, supply WMechanistic witness!)
  p | p `elem` ["by", "via", "using", "through"] ->
      Just [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
             , SemPrep p Intersective TopSort True
             )
           ]
  -- Temporal / Quantitative bound prepositions (VP-attaching, supply EvidentialQuant!)
  p | p `elem` ["within", "under", "in"] ->
      Just [ ( Slash Fwd (SlashMeta EvidentialQuant TopSort) (Slash Bwd (SlashMeta EvidentialQuant TopSort) vpCat vpCat) (CatNP TopSort)
             , SemPrep p EvidentialQuant TopSort False
             )
           ]
  -- Purely Adnominal prepositions ("of")
  "of" ->
      Just [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)) (CatNP TopSort)
             , SemPrep "of" Intersective TopSort False
             )
           ]
  -- Classic V-vs-N Attachment Ambiguity Prepositions ("with", "for", "from", "on")!
  -- Generates BOTH VP-adjunct and N-adjunct supertags so genuine attachment ambiguity is caught!
  p | p `elem` ["to", "into", "against"] ->
      Just [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
             , SemPrep p Intersective TopSort False
             )
           ]
  p | p `elem` ["with", "for", "from", "on", "without", "other than"] ->
      Just [ ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) vpCat vpCat) (CatNP TopSort)
             , SemPrep p Intersective TopSort (p == "with")
             )
           , ( Slash Fwd (plainSlash TopSort) (Slash Bwd (plainSlash TopSort) (CatN TopSort) (CatN TopSort)) (CatNP TopSort)
             , SemPrep p Intersective TopSort False
             )
           ]
  _ -> Nothing

-- | Policy-aware adjective lookup honoring `[lexicon]` allow/deny modifiers.
lookupAdjectiveWith :: LexiconPolicy -> Text -> Maybe (CollocMode, OntoSort, AnimacyGrade, Bool)
lookupAdjectiveWith LexiconPolicy {..} w
  | isJustAdj || not ("ly" `T.isSuffixOf` w)
  , Set.member w lpAllowModifiers =
      Just (Intersective, TopSort, AnimInanimatePassive, False)
  | isJustAdj || not ("ly" `T.isSuffixOf` w)
  , Set.member w lpDenyEvaluatives =
      Just (EvaluativeSpeaker, TopSort, AnimInanimatePassive, False)
  | otherwise = lookupAdjective w
  where
    isJustAdj = case lookupAdjective w of Just _ -> True; Nothing -> False

-- | Lexical adjective classification:
-- (CollocMode, RequiredHeadSort, RequiredTCLAnimacy, IsPrecondViolationAdj).
lookupAdjective :: Text -> Maybe (CollocMode, OntoSort, AnimacyGrade, Bool)
lookupAdjective = \case
  -- 0. Anthropomorphic / Psychological / Somatic Adjectives (TCL AnimSentient / AnimSomatic!)
  w | w `elem`
      [ "smart", "intelligent", "clever", "aware", "conscious", "eager"
      , "happy", "friendly", "polite", "confused", "reluctant", "willing"
      , "dumb", "opinionated", "curious", "obedient"
      ] -> Just (Intersective, TopSort, AnimSentient, False)
  w | w `elem`
      [ "lazy", "alive", "dead", "hungry", "healthy", "orphan", "zombie" ] ->
      Just (Intersective, TopSort, AnimSomatic, False)

  -- 1. Speaker-oriented Evaluative / Promotional Slop (Mode = EvaluativeSpeaker)
  w | w `elem`
      [ "robust", "seamless", "clean", "elegant", "graceful", "comprehensive"
      , "modern", "intuitive", "flexible", "powerful", "streamlined", "holistic"
      , "cutting-edge", "effortless", "reliable", "resilient", "sophisticated"
      , "ergonomic", "world-class", "battle-tested", "first-class", "rich"
      ] -> Just (EvaluativeSpeaker, TopSort, AnimInanimatePassive, False)

  -- 2. Subsective Relative-Gradable Modifiers (Mode = SubsectiveGradable; Kennedy 2007)
  w | w `elem`
      [ "fast", "quick", "rapid", "lightweight", "compact", "tiny", "small"
      , "large", "heavy", "scalable", "efficient", "low-latency", "high-throughput"
      , "minimal", "short", "long", "brief"
      ] -> Just (SubsectiveGradable, TopSort, AnimInanimatePassive, False)

  -- 3. Precondition-Violation Intersective Adjectives (trigger InfoPrecondViolation!)
  w | w `elem`
      [ "nonexistent", "non-existent", "invalid", "malformed", "missing"
      , "unknown", "unrecognized", "unauthenticated", "null", "out-of-bounds"
      ] -> Just (Intersective, Data, AnimInanimatePassive, True)
  "empty" -> Just (Intersective, Artifact, AnimInanimatePassive, True)

  -- 4. Strictly Sort-Restricted Technical Intersective Adjectives (test T-Subsort!)
  "asynchronous" -> Just (Intersective, Eventuality, AnimInanimatePassive, False)
  "async"        -> Just (Intersective, Eventuality, AnimInanimatePassive, False)
  "synchronous"  -> Just (Intersective, Eventuality, AnimInanimatePassive, False)
  "immutable"    -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "mutable"      -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "stateless"    -> Just (Intersective, Component,   AnimInanimatePassive, False)
  "stateful"     -> Just (Intersective, Component,   AnimInanimatePassive, False)
  "idempotent"   -> Just (Intersective, Process,     AnimInanimatePassive, False)
  "utf-8"        -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "binary"       -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "static"       -> Just (Intersective, Artifact,    AnimInanimatePassive, False)
  "deterministic"-> Just (Intersective, Artifact,    AnimInanimatePassive, False)
  "atomic"       -> Just (Intersective, Process,     AnimInanimatePassive, False)
  "typed"        -> Just (Intersective, Artifact,    AnimInanimatePassive, False)
  "valid"        -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "optional"     -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "strict"       -> Just (Intersective, TopSort,     AnimInanimatePassive, False)
  "internal"     -> Just (Intersective, Component,   AnimInanimatePassive, False)
  "external"     -> Just (Intersective, Component,   AnimInanimatePassive, False)
  "incoming"     -> Just (Intersective, Data,        AnimInanimatePassive, False)
  "receiving"    -> Just (Intersective, Component,   AnimInanimatePassive, False)
  w | w `elem`
      [ "exogenous", "endogenous", "syntactic", "semantic", "pragmatic"
      , "discourse", "lexical", "formal", "technical", "inline", "bare"
      , "complex", "contrastive", "verified", "grounded", "configured"
      , "weighted", "statistical", "heuristic", "active", "analytical"
      , "monolithic", "monotonic", "quantitative", "mechanistic", "primary"
      , "academic", "bibliographic", "closed-world"
      ] -> Just (Intersective, TopSort, AnimInanimatePassive, False)
  _              -> Nothing

lookupAdverbWith :: LexiconPolicy -> Text -> Maybe (CollocMode, OntoSort, AnimacyGrade)
lookupAdverbWith lp@LexiconPolicy {..} w
  | Set.member w lpAllowModifiers =
      Just (Intersective, TopSort, AnimInanimatePassive)
  | Set.member w lpDenyEvaluatives =
      Just (EvaluativeSpeaker, TopSort, AnimInanimatePassive)
  | "ly" `T.isSuffixOf` w && T.length w > 4
  , Nothing <- lookupAdverb w
  , Just (m, _, anim, _) <- lookupAdjectiveWith lp (T.dropEnd 2 w) =
      Just (m, TopSort, anim)
  | otherwise = lookupAdverb w

lookupAdverb :: Text -> Maybe (CollocMode, OntoSort, AnimacyGrade)
lookupAdverb w
  -- Subject-oriented psychological / volitional adverbs (percolate \pi_{subj} = AnimSentient!)
  | w `elem`
      [ "eagerly", "happily", "willingly", "reluctantly", "blindly"
      , "cleverly", "politely", "smartly", "carefully", "consciously", "knowingly"
      ] = Just (Intersective, TopSort, AnimSentient)
  | w `elem`
      [ "gracefully", "seamlessly", "cleanly", "elegantly", "effortlessly"
      , "properly", "smoothly", "robustly", "neatly", "reliably", "effectively"
      , "transparently", "intuitively", "naturally", "simply", "easily"
      ] = Just (EvaluativeSpeaker, TopSort, AnimInanimatePassive)
  | w `elem` ["quickly", "rapidly", "efficiently", "compactly", "lightly"] =
      Just (SubsectiveGradable, TopSort, AnimInanimatePassive)
  | w `elem`
      [ "synchronously", "asynchronously", "atomically", "deterministically"
      , "statically", "strictly", "recursively", "incrementally", "directly"
      , "optionally", "automatically", "manually", "locally", "globally"
      , "explicitly", "implicitly", "independently", "first", "only", "already"
      , "exclusively", "compositionally", "monotonically", "dynamically"
      , "lexically", "syntactically", "semantically", "pragmatically", "formally"
      , "typographically", "orthographically", "externally", "internally"
      ] =
      Just (Intersective, TopSort, AnimInanimatePassive)
  | "ly" `T.isSuffixOf` w && T.length w > 4 =
      let stem = T.dropEnd 2 w
      in case lookupAdjective stem of
           Just (m, _, anim, _) -> Just (m, TopSort, anim)
           Nothing              -> Just (EvaluativeSpeaker, TopSort, AnimInanimatePassive)
  | otherwise = Nothing

lookupVerbFramesWith :: LexiconPolicy -> Text -> Text -> Span -> Maybe [(Cat, SemVal)]
lookupVerbFramesWith lexPol low surf sp =
  case lookupVerbEntryWith lexPol (lemmatizeVerb low) of
    Just (lemma, subjSort, subjAnim, objSort, isTr, isIntr, isFault) ->
      let baseVP = VPSem
            { vpPredLemma     = lemma
            , vpPredSurface   = surf
            , vpPredSpan      = sp
            , vpSubjReqSort   = subjSort
            , vpSubjReqAnim   = subjAnim
            , vpAdvAnimOrigin = Nothing
            , vpObjReqSort    = objSort
            , vpTheme         = Nothing
            , vpObliques      = []
            , vpAttaches      = []
            , vpPolarity      = PolPos
            , vpIsFaultVerb   = isFault
            , vpIsSpecific    = False
            , vpIsCopula      = False
            , vpDomains       = Set.singleton lemma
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
          gerundEntries
            | isGerundForm =
                [ (Slash Fwd (plainSlash objSort) (CatNP Process) (CatNP objSort), SemGerund lemma)
                | isTr
                ]
                <> [ (CatNP Process, SemNP (EntityRef lemma surf (StdPrimitive lemma) Process RoleObj [] (dummySpan "")) False [])
                   ]
            | otherwise = []
      in Just (trEntry <> intrEntry <> gerundEntries)
    Nothing -> Nothing

lookupVerbEntryWith :: LexiconPolicy -> Text -> Maybe (Text, OntoSort, AnimacyGrade, OntoSort, Bool, Bool, Bool)
lookupVerbEntryWith LexiconPolicy {..} lemma
  | Set.member lemma lpDenyAnthropomorphicVerbs =
      Just (lemma, TopSort, AnimSentient, TopSort, True, True, False)
  | otherwise = lookupVerbEntry lemma

-- | Subcategorization & TCL Animacy Presupposition Lexicon:
-- (lemma, SubjSort, SubjAnimacyReq, ObjSort, Transitive?, Intransitive?, IsFaultPredicate?)
dualNounVerbs :: [Text]
dualNounVerbs =
  [ "check", "checks", "rule", "rules", "route", "routes", "run", "runs"
  , "build", "builds", "update", "updates", "handle", "handles"
  , "witness", "witnesses", "support", "supports", "return", "returns"
  , "patch", "patches", "report", "reports", "limit", "limits"
  , "guard", "guards", "lock", "locks", "stream", "streams"
  , "cache", "caches", "store", "stores", "index", "indexes", "indices"
  ]

lookupVerbEntry :: Text -> Maybe (Text, OntoSort, AnimacyGrade, OntoSort, Bool, Bool, Bool)
lookupVerbEntry = \case
  -- A. Somatic / Corporal / Posture / Perception Verbs (AnimSomatic: "a directory holds files"!)
  "hold"       -> Just ("hold",       TopSort,   AnimSomatic,          TopSort,  True,  False, False)
  "live"       -> Just ("live",       TopSort,   AnimSomatic,          TopSort,  False, True,  False)
  "sit"        -> Just ("sit",        TopSort,   AnimSomatic,          TopSort,  False, True,  False)
  "reside"     -> Just ("reside",     TopSort,   AnimSomatic,          TopSort,  False, True,  False)
  "grab"       -> Just ("grab",       TopSort,   AnimSomatic,          TopSort,  True,  False, False)
  "swallow"    -> Just ("swallow",    TopSort,   AnimSomatic,          TopSort,  True,  False, False)
  "choke"      -> Just ("choke",      TopSort,   AnimSomatic,          TopSort,  False, True,  True)
  "see"        -> Just ("see",        TopSort,   AnimSomatic,          TopSort,  True,  False, False)
  "look"       -> Just ("look",       TopSort,   AnimSomatic,          TopSort,  False, True,  False)
  "watch"      -> Just ("watch",      TopSort,   AnimSomatic,          TopSort,  True,  True,  False)
  "hear"       -> Just ("hear",       TopSort,   AnimSomatic,          TopSort,  True,  False, False)

  -- B. Sentient / Epistemic / Volitional / Communicative Verbs (AnimSentient!)
  "know"       -> Just ("know",       TopSort,   AnimSentient,         TopSort,  True,  True,  False)
  "understand" -> Just ("understand", TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "believe"    -> Just ("believe",    TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "think"      -> Just ("think",      TopSort,   AnimSentient,         TopSort,  True,  True,  False)
  "want"       -> Just ("want",       TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "expect"     -> Just ("expect",     TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "need"       -> Just ("need",       TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "decide"     -> Just ("decide",     TopSort,   AnimSentient,         TopSort,  True,  True,  False)
  "choose"     -> Just ("choose",     TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "care"       -> Just ("care",       TopSort,   AnimSentient,         TopSort,  False, True,  False)
  "prefer"     -> Just ("prefer",     TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "remember"   -> Just ("remember",   TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "forget"     -> Just ("forget",     TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "talk"       -> Just ("talk",       TopSort,   AnimSentient,         TopSort,  False, True,  False)
  "ask"        -> Just ("ask",        TopSort,   AnimSentient,         TopSort,  True,  True,  False)
  "tell"       -> Just ("tell",       TopSort,   AnimSentient,         TopSort,  True,  False, False)
  "enter"      -> Just ("enter",      TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "supply"     -> Just ("supply",     Agent,     AnimSentient,         Data,     True,  False, False)
  "pass"       -> Just ("pass",       Agent,     AnimTeleoAutomaton,   Data,     True,  True,  False)

  -- C. Teleo-Automaton Computational / Algorithmic Verbs (AnimTeleoAutomaton!)
  "route"      -> Just ("route",      Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "validate"   -> Just ("validate",   Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "parse"      -> Just ("parse",      Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "reject"     -> Just ("reject",     Component, AnimTeleoAutomaton,   Data,     True,  True,  True)
  "receive"    -> Just ("receive",    Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "send"       -> Just ("send",       Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "dispatch"   -> Just ("dispatch",   Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "process"    -> Just ("process",    Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "handle"     -> Just ("handle",     Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "emit"       -> Just ("emit",       Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "raise"      -> Just ("raise",      Component, AnimTeleoAutomaton,   Fault,    True,  False, True)
  "throw"      -> Just ("throw",      Component, AnimTeleoAutomaton,   Fault,    True,  False, True)
  "crash"      -> Just ("crash",      Component, AnimTeleoAutomaton,   TopSort,  False, True,  True)
  "abort"      -> Just ("abort",      Component, AnimTeleoAutomaton,   Process,  True,  True,  True)
  "retry"      -> Just ("retry",      Component, AnimTeleoAutomaton,   Data,     True,  True,  False)
  "read"       -> Just ("read",       Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "write"      -> Just ("write",      Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "verify"     -> Just ("verify",     Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "check"      -> Just ("check",      Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "enforce"    -> Just ("enforce",    Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "serialize"  -> Just ("serialize",  Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "decode"     -> Just ("decode",     Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "encode"     -> Just ("encode",     Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "drop"       -> Just ("drop",       Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "flush"      -> Just ("flush",      Component, AnimTeleoAutomaton,   Artifact, True,  True,  False)
  "allocate"   -> Just ("allocate",   Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "resolve"    -> Just ("resolve",    Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "execute"    -> Just ("execute",    Component, AnimTeleoAutomaton,   Process,  True,  False, False)
  "transform"  -> Just ("transform",  Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "select"     -> Just ("select",     Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "acquire"    -> Just ("acquire",    Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "suppress"   -> Just ("suppress",   Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "discard"    -> Just ("discard",    Component, AnimTeleoAutomaton,   Data,     True,  False, False)
  "query"      -> Just ("query",      Component, AnimTeleoAutomaton,   TopSort,  True,  False, False)
  "communicate"-> Just ("communicate",Component, AnimTeleoAutomaton,   TopSort,  False, True,  False)

  -- D. Stative / Constitutive / Representational / Lifecycle Verbs (AnimInanimatePassive!)
  "contain"    -> Just ("contain",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "comprise"   -> Just ("comprise",   TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "include"    -> Just ("include",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "cover"      -> Just ("cover",      TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "define"     -> Just ("define",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "specify"    -> Just ("specify",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "require"    -> Just ("require",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "store"      -> Just ("store",      TopSort,   AnimInanimatePassive, Data,     True,  False, False)
  "index"      -> Just ("index",      TopSort,   AnimInanimatePassive, Data,     True,  False, False)
  "bind"       -> Just ("bind",       TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "accept"     -> Just ("accept",     Component, AnimInanimatePassive, TopSort,  True,  False, False)
  "support"    -> Just ("support",    Component, AnimInanimatePassive, TopSort,  True,  False, False)
  "ensure"     -> Just ("ensure",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "guarantee"  -> Just ("guarantee",  TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "provide"    -> Just ("provide",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "return"     -> Just ("return",     Component, AnimInanimatePassive, TopSort,  True,  True,  False)
  "fail"       -> Just ("fail",       TopSort,   AnimInanimatePassive, TopSort,  False, True,  True)
  "use"        -> Just ("use",        TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "run"        -> Just ("run",        TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "rerun"      -> Just ("rerun",      TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "launch"     -> Just ("launch",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "install"    -> Just ("install",    TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "uninstall"  -> Just ("uninstall",  TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "build"      -> Just ("build",      TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "start"      -> Just ("start",      TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "stop"       -> Just ("stop",       TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "remove"     -> Just ("remove",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "delete"     -> Just ("delete",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "refresh"    -> Just ("refresh",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "restore"    -> Just ("restore",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "manage"     -> Just ("manage",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "attach"     -> Just ("attach",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "enable"     -> Just ("enable",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "disable"    -> Just ("disable",    TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "configure"  -> Just ("configure",  TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  "update"     -> Just ("update",     TopSort,   AnimInanimatePassive, TopSort,  True,  True,  False)
  "shadow"     -> Just ("shadow",     TopSort,   AnimInanimatePassive, TopSort,  True,  False, False)
  _            -> Nothing

-- | Open-class nominal / identifier / metaphor / morphological fallback.
openClassSupertagsWith :: LexiconPolicy -> SymbolTable -> Text -> Text -> Bool -> Span -> [Deriv]
openClassSupertagsWith lexPol symTbl surf low isFoc sp =
  let sing = singularizeNoun low
      (status, nSort) = classifyNominalWith lexPol symTbl surf low sing
      isPrecondNoun = sing `elem` ["invalid", "null", "missing"]
      canBeBareNP =
        isPluralOrMass surf low sing status
      focTag = ["[F]" | isFoc]
      nom = NomSem sing surf status nSort focTag [] isPrecondNoun canBeBareNP False
      ent = EntityRef sing surf status nSort RoleSubj focTag sp
      -- Bare plural / mass / proper-identifier NP reading alongside N bar
      nomDerivs =
        Deriv (CatN nSort) (SemNom nom) RLex sp surf emptyBag
        : [ Deriv (CatNP nSort) (SemNP ent False []) RLex sp surf emptyBag
          | canBeBareNP
          ]
      -- Gerunds ("retrying", "parsing") after instrumental "by" -> Process NP!
      -- (Never emit a bare finite S\NP without auxiliary `be`, preventing false
      -- participial finite parses on nominal compounds like "AI coding agent"!)
      gerundDerivs
        | "ing" `T.isSuffixOf` low && T.length low > 5 =
            let gStem = lemmatizeVerb low
                gEnt  = EntityRef gStem surf (StdPrimitive gStem) Process RoleObj [] sp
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
          wit = if srt == Fault then emitWitness (WConcreteSymbol sid sp) else emptyBag
      in (Grounded sid, srt, wit)
  | isExprOrValuation surf =
      let hasNum = T.any isDigit surf
          srt    = if hasNum then Metric else Data
          wit    = if hasNum then emitWitness (WQuantitative surf sp) else emptyBag
      in (StdPrimitive surf, srt, wit)
  | isEnvOrScreamingConst surf =
      (StdPrimitive surf, Config, emptyBag)
  | isNonIdentifierCodeLiteral surf low =
      let srt = maybe Data id (lookupStdPrimitive low)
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
      || case lookupStdPrimitive l of Just _ -> True; Nothing -> False

    hasFileExtension s =
      case T.splitOn "." s of
        (_ : ext : _) | not (T.any (== ':') s) ->
          T.toCaseFold ext `elem`
            [ "rs", "hs", "py", "ts", "tsx", "js", "jsx", "go", "zig", "c", "h", "cpp"
            , "toml", "yaml", "yml", "json", "md", "txt", "sh", "ps1", "bat", "lock"
            , "html", "css", "svg", "png", "exe", "app", "db", "sql", "cabal", "nix"
            ]
        _ -> False

classifyNominalWith :: LexiconPolicy -> SymbolTable -> Text -> Text -> Text -> (RefStatus, OntoSort)
classifyNominalWith LexiconPolicy {..} symTbl surf low sing
  -- 1. Exact identifier match in exogenous \Gamma_{ext}
  | Just entry <- lookupExactSymbol surf symTbl =
      (Grounded (symId entry), symSort entry)
  | Just entry <- lookupExactSymbol sing symTbl =
      (Grounded (symId entry), symSort entry)
  -- 2. Explicit lexical denylist term (`[lexicon] deny_terms`)
  | Set.member sing lpDenyTerms || Set.member low lpDenyTerms =
      (UnboundMetaphor sing, inferMetaphorSort sing)
  -- 3. Architectural Metaphor Blacklist (Unbound unless in \Gamma_{ext} or allowlisted!)
  | sing `elem` architecturalMetaphors && not (Set.member sing lpAllowMetaphors) =
      (UnboundMetaphor sing, inferMetaphorSort sing)
  | sing `elem` architecturalMetaphors && Set.member sing lpAllowMetaphors =
      (StdPrimitive sing, inferMetaphorSort sing)
  -- 4. Unambiguous single-entry head-noun resolution in \Gamma_{ext}
  --    (e.g. "router" -> `HttpRouter` iff `HttpRouter` is the UNIQUE *Router in \Gamma_{ext}!)
  | [uniqueEntry] <- lookupByHeadNoun sing symTbl =
      (Grounded (symId uniqueEntry), symSort uniqueEntry)
  -- 5. Standard CS Primitives & Ontological Nouns
  | Just primSort <- lookupStdPrimitive sing =
      (StdPrimitive sing, primSort)
  -- 6. Unknown open-class noun: receives passive Artifact sort (NOT Component,
  --    preventing unearned Component ~> Agent telic coercion & witness forging!)
  | otherwise =
      (OpenTerm sing, Artifact)

architecturalMetaphors :: [Text]
architecturalMetaphors =
  [ "gateway", "boundary", "layer", "orchestrator", "engine", "fabric"
  , "mesh", "pipeline", "bridge", "facade", "hub", "bus", "pillar"
  , "ecosystem", "landscape", "paradigm", "synergy", "backbone", "portal"
  , "sentinel", "conductor", "nexus", "scaffold", "substratum", "machinery"
  ]

inferMetaphorSort :: Text -> OntoSort
inferMetaphorSort = \case
  "gateway"      -> Endpoint
  "boundary"     -> Endpoint
  "bridge"       -> Channel
  "bus"          -> Channel
  "fabric"       -> Channel
  "mesh"         -> Channel
  "orchestrator" -> Component
  "engine"       -> Component
  "pipeline"     -> Process
  "layer"        -> Component
  _              -> Component

lookupStdPrimitive :: Text -> Maybe OntoSort
lookupStdPrimitive = \case
  w | w `elem` ["request", "response", "payload", "body", "header", "token", "name", "key", "value", "string", "byte", "integer", "int", "field", "argument", "input", "output", "parameter", "record", "message", "packet", "schema", "query", "path", "rule", "struct", "variable", "pointer", "contract", "letter", "code", "tuple", "signature", "clause", "sentence", "document", "section", "heading", "metaphor", "anaphor", "modifier", "predicate", "symbol", "identifier", "diagnostic", "directive", "pragma", "rationale", "witness", "matrix", "transition", "citation"] ->
      Just Data
  w | w `elem` ["json", "xml", "yaml", "toml", "http", "https", "tcp", "udp", "grpc", "utf-8", "tls", "sql"] ->
      Just Protocol
  w | w `elem` ["buffer", "queue", "cache", "table", "map", "list", "array", "bucket", "store", "pool", "file", "database", "directory", "folder", "archive", "repository", "repo"] ->
      Just Container
  w | w `elem` ["error", "exception", "failure", "fault", "panic", "timeout-error", "rejection"] ->
      Just Fault
  w | w `elem` ["latency", "throughput", "timeout", "memory", "bound", "limit", "rate", "metric", "duration", "overhead"] ->
      Just Metric
  w | w `elem` ["endpoint", "route", "handler", "router", "server", "client", "service", "parser", "validator", "checker", "module", "component", "worker", "thread", "task", "mutex", "lock", "semaphore", "guard", "binary", "script", "plugin", "package", "app", "tool", "wrapper", "installer", "interface", "timer", "runtime", "daemon", "agent", "type-checker", "linter", "analyzer", "harvester", "unwrapper"] ->
      Just Component
  w | w `elem` ["caller", "user", "operator", "author", "consumer", "producer"] ->
      Just Agent
  w | w `elem` ["config", "configuration", "option", "setting", "flag", "policy"] ->
      Just Config
  w | w `elem` ["operation", "execution", "request-cycle", "call", "retry", "lookup", "validation", "serialization", "evaluation", "initialization", "loading", "process"] ->
      Just Process
  _ -> Nothing

isPluralOrMass :: Text -> Text -> Text -> RefStatus -> Bool
isPluralOrMass surf low sing status =
  case status of
    Grounded _      -> True
    StdPrimitive p  -> p `elem` ["json", "xml", "yaml", "toml", "http", "tcp", "grpc", "memory", "latency", "throughput", "input", "output", "error", "data"]
                       || low /= sing
    _               -> low /= sing || (case T.uncons surf of Just (c, _) -> isUpper c; Nothing -> False)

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
