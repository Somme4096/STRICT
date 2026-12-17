{-# LANGUAGE DataKinds, GADTs, NamedFieldPuns #-}

module Main (main) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import Data.Char (chr, isDigit, ord)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Data.Version (makeVersion)
import Strict.CLI
import Strict.Config
import Strict.Diagnostics.Explain
import Strict.Diagnostics.Fix
import Strict.Diagnostics.Render
import Strict.Discourse.CenteringQUD
import Strict.Document.Types
import Strict.Env.Harvester
import Strict.Env.SymbolTable
import Strict.LaTeX.Parser
import Strict.Lexicon.Supertagger
import Strict.Markdown.CommonMark
import Strict.Pipeline
import Strict.Semantics.LogicalForm
import Strict.Semantics.Sort
import Strict.Semantics.TCL
import Strict.Structure.SectionTree
import Strict.Syntax.ChartNF
import Strict.Syntax.ShiftReduce
import Strict.Types.Span
import System.Directory
  ( createDirectoryIfMissing
  , getTemporaryDirectory
  , removePathForcibly
  )
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stdout, utf8)

-- =============================================================================
-- Explicit Test Harness ADTs & Accumulator
-- =============================================================================

data TestResult
  = TestPass
  | TestFail !Text
  deriving stock (Eq, Show)

data TestCase = TestCase
  { tcName   :: !Text
  , tcAction :: !(IO TestResult)
  }

data TestSummary = TestSummary
  { tsPassed   :: !Int
  , tsFailures :: ![(Text, Text)]
  }
  deriving stock (Eq, Show)

testPure :: Text -> TestResult -> TestCase
testPure name res = TestCase { tcName = name, tcAction = pure res }

testIO :: Text -> IO TestResult -> TestCase
testIO name act = TestCase { tcName = name, tcAction = act }

assertBool :: Text -> Bool -> TestResult
assertBool detail cond =
  if cond
    then TestPass
    else TestFail ("expected True, got False (" <> detail <> ")")

assertEq :: (Eq a, Show a) => Text -> a -> a -> TestResult
assertEq detail expected actual =
  if expected == actual
    then TestPass
    else
      TestFail
        ( detail
            <> ": expected "
            <> T.pack (show expected)
            <> ", got "
            <> T.pack (show actual)
        )

assertMember :: (Eq a, Show a) => Text -> a -> [a] -> TestResult
assertMember detail needle haystack =
  if needle `elem` haystack
    then TestPass
    else
      TestFail
        ( detail
            <> ": expected element "
            <> T.pack (show needle)
            <> " in "
            <> T.pack (show haystack)
        )

assertNotMember :: (Eq a, Show a) => Text -> a -> [a] -> TestResult
assertNotMember detail needle haystack =
  if needle `notElem` haystack
    then TestPass
    else
      TestFail
        ( detail
            <> ": expected element "
            <> T.pack (show needle)
            <> " NOT to be in "
            <> T.pack (show haystack)
        )

assertAll :: Text -> [TestResult] -> TestResult
assertAll detail = go 1
  where
    go :: Int -> [TestResult] -> TestResult
    go _idx [] = TestPass
    go idx (res : rest) = case res of
      TestPass     -> go (idx + 1) rest
      TestFail msg -> TestFail (detail <> " [subcheck #" <> T.pack (show idx) <> "]: " <> msg)

expectRight :: Show e => Text -> (a -> TestResult) -> Either e a -> TestResult
expectRight detail checkVal = \case
  Left err  -> TestFail (detail <> ": expected Right, got Left " <> T.pack (show err))
  Right val -> checkVal val

expectLeftEq :: (Eq e, Show e, Show a) => Text -> e -> Either e a -> TestResult
expectLeftEq detail expectedErr = \case
  Left actualErr -> assertEq detail expectedErr actualErr
  Right val      -> TestFail (detail <> ": expected Left " <> T.pack (show expectedErr) <> ", got Right " <> T.pack (show val))

runTestSuite :: [TestCase] -> IO ()
runTestSuite cases = do
  summary <- foldl runOne (pure (TestSummary 0 [])) cases
  let passedCount = tsPassed summary
      failures    = reverse (tsFailures summary)
      failedCount = length failures
      totalCount  = passedCount + failedCount
  TIO.putStrLn
    ( "\n=== Summary: "
        <> T.pack (show passedCount)
        <> " passed, "
        <> T.pack (show failedCount)
        <> " failed, "
        <> T.pack (show totalCount)
        <> " total ==="
    )
  case failures of
    [] -> do
      TIO.putStrLn "All STRICT formal type-system, negative-path, JSON, CLI, and multi-algorithm assertions passed!"
      exitSuccess
    (firstFail : moreFails) -> do
      TIO.putStrLn "Failing tests:"
      mapM_
        (\(nm, msg) -> TIO.putStrLn ("  - " <> nm <> ": " <> msg))
        (firstFail : moreFails)
      exitFailure
  where
    runOne :: IO TestSummary -> TestCase -> IO TestSummary
    runOne accIO TestCase { tcName, tcAction } = do
      TestSummary { tsPassed, tsFailures } <- accIO
      res <- tcAction
      case res of
        TestPass -> do
          TIO.putStrLn ("  [PASS] " <> tcName)
          pure TestSummary { tsPassed = tsPassed + 1, tsFailures }
        TestFail reason -> do
          TIO.putStrLn ("  [FAIL] " <> tcName <> " -- " <> reason)
          pure TestSummary { tsPassed, tsFailures = (tcName, reason) : tsFailures }

-- =============================================================================
-- Pure-Haskell Strict RFC-8259 JSON Parser
-- =============================================================================

data JsonSyntaxError
  = JsonUnexpectedEOF !Text
  | JsonUnexpectedChar !Int !Char !Text
  | JsonUnterminatedString !Int
  | JsonUnescapedControlChar !Int !Char
  | JsonInvalidEscape !Int !Char
  | JsonInvalidHexEscape !Int !Text
  | JsonLoneSurrogate !Int !Int
  | JsonInvalidNumber !Int !Text
  | JsonNonIntegerOrOutOfRange !Int !Text
  | JsonTrailingComma !Int !Text
  | JsonTrailingContent !Int !Text
  deriving stock (Eq, Show)

data JsonCursor = JsonCursor
  { jcOffset    :: !Int
  , jcRemaining :: !Text
  }
  deriving stock (Eq, Show)

data JsonStrLexState
  = JStrText ![Char]
  | JStrBackslash ![Char]
  deriving stock (Eq, Show)

data NumParsePhase
  = NumFracOrExp
  | NumExpOnly
  | NumDone
  deriving stock (Eq, Show)

isJsonWhitespace :: Char -> Bool
isJsonWhitespace ch =
  ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r'

isAsciiDecDigit :: Char -> Bool
isAsciiDecDigit = isDigit

asciiDigitValue :: Char -> Maybe Int
asciiDigitValue ch
  | isDigit ch = Just (ord ch - ord '0')
  | otherwise  = Nothing

hexDigitValue :: Char -> Maybe Int
hexDigitValue ch
  | isDigit ch               = Just (ord ch - ord '0')
  | ch >= 'a' && ch <= 'f'   = Just (10 + ord ch - ord 'a')
  | ch >= 'A' && ch <= 'F'   = Just (10 + ord ch - ord 'A')
  | otherwise                = Nothing

skipJsonWs :: JsonCursor -> JsonCursor
skipJsonWs cur@JsonCursor { jcOffset, jcRemaining } =
  case T.uncons jcRemaining of
    Nothing -> cur
    Just (ch, rest)
      | isJsonWhitespace ch ->
          skipJsonWs JsonCursor { jcOffset = jcOffset + 1, jcRemaining = rest }
      | otherwise -> cur

parseJsonStrict :: Text -> Either JsonSyntaxError JsonValue
parseJsonStrict raw = do
  (val, afterVal) <- parseJsonValue (skipJsonWs (JsonCursor 0 raw))
  let JsonCursor { jcOffset, jcRemaining } = skipJsonWs afterVal
  if T.null jcRemaining
    then Right val
    else Left (JsonTrailingContent jcOffset jcRemaining)

parseJsonValue :: JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
parseJsonValue cur@JsonCursor { jcOffset, jcRemaining } =
  case T.uncons jcRemaining of
    Nothing -> Left (JsonUnexpectedEOF "JSON value")
    Just (ch, rest)
      | ch == '{' ->
          parseJsonObject (JsonCursor (jcOffset + 1) rest)
      | ch == '[' ->
          parseJsonArray (JsonCursor (jcOffset + 1) rest)
      | ch == '"' -> do
          (txt, curAfter) <- parseJsonStringAfterOpen (jcOffset + 1) rest
          Right (JString txt, curAfter)
      | ch == 't' ->
          expectKeyword "true" (JBool True) cur
      | ch == 'f' ->
          expectKeyword "false" (JBool False) cur
      | ch == 'n' ->
          expectKeyword "null" JNull cur
      | ch == '-' || isAsciiDecDigit ch ->
          parseJsonNumber cur
      | otherwise ->
          Left (JsonUnexpectedChar jcOffset ch "JSON value")

expectKeyword :: Text -> JsonValue -> JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
expectKeyword kw val JsonCursor { jcOffset, jcRemaining } =
  case T.stripPrefix kw jcRemaining of
    Just rest -> Right (val, JsonCursor (jcOffset + T.length kw) rest)
    Nothing   -> Left (JsonUnexpectedEOF ("literal " <> kw <> " at offset " <> T.pack (show jcOffset)))

parseJsonStringAfterOpen :: Int -> Text -> Either JsonSyntaxError (Text, JsonCursor)
parseJsonStringAfterOpen startOff = go (JStrText []) startOff
  where
    go :: JsonStrLexState -> Int -> Text -> Either JsonSyntaxError (Text, JsonCursor)
    go lexSt off remTxt = case T.uncons remTxt of
      Nothing -> Left (JsonUnterminatedString startOff)
      Just (ch, rest) -> case lexSt of
        JStrText revAcc
          | ch == '"' ->
              Right (T.pack (reverse revAcc), JsonCursor (off + 1) rest)
          | ch == '\\' ->
              go (JStrBackslash revAcc) (off + 1) rest
          | ord ch < 0x20 ->
              Left (JsonUnescapedControlChar off ch)
          | otherwise ->
              go (JStrText (ch : revAcc)) (off + 1) rest
        JStrBackslash revAcc -> case ch of
          '"'  -> go (JStrText ('"' : revAcc)) (off + 1) rest
          '\\' -> go (JStrText ('\\' : revAcc)) (off + 1) rest
          '/'  -> go (JStrText ('/' : revAcc)) (off + 1) rest
          'b'  -> go (JStrText ('\b' : revAcc)) (off + 1) rest
          'f'  -> go (JStrText ('\f' : revAcc)) (off + 1) rest
          'n'  -> go (JStrText ('\n' : revAcc)) (off + 1) rest
          'r'  -> go (JStrText ('\r' : revAcc)) (off + 1) rest
          't'  -> go (JStrText ('\t' : revAcc)) (off + 1) rest
          'u'  -> do
            (unit1, offAfterU1, restAfterU1) <- readHex4 (off + 1) rest
            if unit1 >= 0xD800 && unit1 <= 0xDBFF
              then case T.stripPrefix "\\u" restAfterU1 of
                Nothing -> Left (JsonLoneSurrogate off unit1)
                Just afterLowPrefix -> do
                  (unit2, offAfterU2, restAfterU2) <- readHex4 (offAfterU1 + 2) afterLowPrefix
                  if unit2 >= 0xDC00 && unit2 <= 0xDFFF
                    then
                      let scalar = 0x10000 + ((unit1 - 0xD800) * 0x400) + (unit2 - 0xDC00)
                      in case safeCodePointToChar off scalar of
                           Left err       -> Left err
                           Right decodedC -> go (JStrText (decodedC : revAcc)) offAfterU2 restAfterU2
                    else Left (JsonLoneSurrogate off unit1)
              else if unit1 >= 0xDC00 && unit1 <= 0xDFFF
                then Left (JsonLoneSurrogate off unit1)
                else case safeCodePointToChar off unit1 of
                  Left err       -> Left err
                  Right decodedC -> go (JStrText (decodedC : revAcc)) offAfterU1 restAfterU1
          otherEsc -> Left (JsonInvalidEscape off otherEsc)

    readHex4 :: Int -> Text -> Either JsonSyntaxError (Int, Int, Text)
    readHex4 hexOff txt =
      let (digits, rest) = T.splitAt 4 txt
      in if T.length digits /= 4
           then Left (JsonInvalidHexEscape hexOff digits)
           else case foldHex 0 (T.unpack digits) of
             Just val -> Right (val, hexOff + 4, rest)
             Nothing  -> Left (JsonInvalidHexEscape hexOff digits)

    foldHex :: Int -> String -> Maybe Int
    foldHex acc [] = Just acc
    foldHex acc (d : ds) = case hexDigitValue d of
      Just v  -> foldHex (acc * 16 + v) ds
      Nothing -> Nothing

    safeCodePointToChar :: Int -> Int -> Either JsonSyntaxError Char
    safeCodePointToChar off cp
      | cp >= 0 && cp <= 0x10FFFF && not (cp >= 0xD800 && cp <= 0xDFFF) =
          Right (chr cp)
      | otherwise =
          Left (JsonLoneSurrogate off cp)

parseJsonNumber :: JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
parseJsonNumber JsonCursor { jcOffset = startOff, jcRemaining } = do
  let (isNeg, offAfterSign, remAfterSign) = case T.uncons jcRemaining of
        Just ('-', rest) -> (True, startOff + 1, rest)
        Just _otherPair  -> (False, startOff, jcRemaining)
        Nothing          -> (False, startOff, jcRemaining)
  (intDigitsRev, offAfterInt, remAfterInt) <- scanIntDigits offAfterSign remAfterSign
  (hasFrac, fracDigitsRev, offAfterFrac, remAfterFrac) <-
    scanFraction offAfterInt remAfterInt
  (hasExp, expDigitsRev, offAfterExp, remAfterExp) <-
    scanExponent offAfterFrac remAfterFrac
  let consumedLen = offAfterExp - startOff
      rawNum      = T.take consumedLen jcRemaining
  if hasFrac || hasExp
    then
      let dummyCheck = length fracDigitsRev + length expDigitsRev
      in if dummyCheck >= 0
           then Left (JsonNonIntegerOrOutOfRange startOff rawNum)
           else Left (JsonInvalidNumber startOff rawNum)
    else
      case digitsToInteger (reverse intDigitsRev) of
        Nothing -> Left (JsonInvalidNumber startOff rawNum)
        Just mag ->
          let signedVal = if isNeg then negate mag else mag
              minInt    = toInteger (minBound :: Int)
              maxInt    = toInteger (maxBound :: Int)
          in if signedVal >= minInt && signedVal <= maxInt
               then Right (JInt (fromInteger signedVal), JsonCursor offAfterExp remAfterExp)
               else Left (JsonNonIntegerOrOutOfRange startOff rawNum)
  where
    scanIntDigits :: Int -> Text -> Either JsonSyntaxError ([Char], Int, Text)
    scanIntDigits off txt = case T.uncons txt of
      Nothing -> Left (JsonInvalidNumber startOff (T.take (off - startOff + 1) jcRemaining))
      Just (d0, rest0)
        | d0 == '0' -> case T.uncons rest0 of
            Just (dNext, _rest1)
              | isAsciiDecDigit dNext ->
                  Left (JsonInvalidNumber startOff (T.take 2 txt))
              | otherwise -> Right (['0'], off + 1, rest0)
            Nothing -> Right (['0'], off + 1, rest0)
        | isAsciiDecDigit d0 ->
            let (moreDigits, remAfter) = T.span isAsciiDecDigit rest0
                allDigitsRev           = reverse (T.unpack moreDigits) <> [d0]
            in Right (allDigitsRev, off + 1 + T.length moreDigits, remAfter)
        | otherwise ->
            Left (JsonInvalidNumber startOff (T.singleton d0))

    scanFraction :: Int -> Text -> Either JsonSyntaxError (Bool, [Char], Int, Text)
    scanFraction off txt = case T.uncons txt of
      Just ('.', restAfterDot) ->
        let (fracDigits, remAfter) = T.span isAsciiDecDigit restAfterDot
        in if T.null fracDigits
             then Left (JsonInvalidNumber startOff (T.take (off - startOff + 2) jcRemaining))
             else Right (True, reverse (T.unpack fracDigits), off + 1 + T.length fracDigits, remAfter)
      Just _otherPair ->
        Right (False, [], off, txt)
      Nothing ->
        Right (False, [], off, txt)

    scanExponent :: Int -> Text -> Either JsonSyntaxError (Bool, [Char], Int, Text)
    scanExponent off txt = case T.uncons txt of
      Just (eCh, restAfterE)
        | eCh == 'e' || eCh == 'E' ->
            let (signLen, restAfterSign) = case T.uncons restAfterE of
                  Just (sCh, afterSign)
                    | sCh == '+' || sCh == '-' -> (1, afterSign)
                    | otherwise                -> (0, restAfterE)
                  Nothing -> (0, restAfterE)
                (expDigits, remAfter) = T.span isAsciiDecDigit restAfterSign
            in if T.null expDigits
                 then Left (JsonInvalidNumber startOff (T.take (off - startOff + 2 + signLen) jcRemaining))
                 else
                   Right
                     ( True
                     , reverse (T.unpack expDigits)
                     , off + 1 + signLen + T.length expDigits
                     , remAfter
                     )
        | otherwise ->
            Right (False, [], off, txt)
      Nothing ->
        Right (False, [], off, txt)

    digitsToInteger :: [Char] -> Maybe Integer
    digitsToInteger = foldl stepDigit (Just 0)
      where
        stepDigit :: Maybe Integer -> Char -> Maybe Integer
        stepDigit mAcc ch = case mAcc of
          Nothing  -> Nothing
          Just acc -> case asciiDigitValue ch of
            Nothing -> Nothing
            Just d  -> Just (acc * 10 + toInteger d)

parseJsonArray :: JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
parseJsonArray cur0 =
  let curWs = skipJsonWs cur0
  in case T.uncons (jcRemaining curWs) of
       Nothing -> Left (JsonUnexpectedEOF "JSON array")
       Just (']', rest) ->
         Right (JArray [], JsonCursor (jcOffset curWs + 1) rest)
       Just _otherPair ->
         goArray [] curWs
  where
    goArray :: [JsonValue] -> JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
    goArray revAcc cur = do
      (elemVal, afterElem) <- parseJsonValue cur
      let nextWs = skipJsonWs afterElem
          nextAcc = elemVal : revAcc
      case T.uncons (jcRemaining nextWs) of
        Nothing -> Left (JsonUnexpectedEOF "']' or ',' in JSON array")
        Just (']', rest) ->
          Right (JArray (reverse nextAcc), JsonCursor (jcOffset nextWs + 1) rest)
        Just (',', restAfterComma) ->
          let afterCommaWs = skipJsonWs (JsonCursor (jcOffset nextWs + 1) restAfterComma)
          in case T.uncons (jcRemaining afterCommaWs) of
               Nothing -> Left (JsonUnexpectedEOF "array element after ','")
               Just (']', _restClose) ->
                 Left (JsonTrailingComma (jcOffset nextWs) "array")
               Just _nextElem ->
                 goArray nextAcc afterCommaWs
        Just (otherCh, _rest) ->
          Left (JsonUnexpectedChar (jcOffset nextWs) otherCh "JSON array")

parseJsonObject :: JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
parseJsonObject cur0 =
  let curWs = skipJsonWs cur0
  in case T.uncons (jcRemaining curWs) of
       Nothing -> Left (JsonUnexpectedEOF "JSON object")
       Just ('}', rest) ->
         Right (JObject [], JsonCursor (jcOffset curWs + 1) rest)
       Just _otherPair ->
         goObject [] curWs
  where
    goObject :: [(Text, JsonValue)] -> JsonCursor -> Either JsonSyntaxError (JsonValue, JsonCursor)
    goObject revAcc cur = do
      let keyCur = skipJsonWs cur
      (keyTxt, afterKey) <- case T.uncons (jcRemaining keyCur) of
        Nothing -> Left (JsonUnexpectedEOF "object key string")
        Just ('"', restAfterQuote) ->
          parseJsonStringAfterOpen (jcOffset keyCur + 1) restAfterQuote
        Just (otherCh, _rest) ->
          Left (JsonUnexpectedChar (jcOffset keyCur) otherCh "object key string")
      let colonCur = skipJsonWs afterKey
      afterColon <- case T.uncons (jcRemaining colonCur) of
        Nothing -> Left (JsonUnexpectedEOF "':' in JSON object")
        Just (':', restAfterColon) ->
          Right (skipJsonWs (JsonCursor (jcOffset colonCur + 1) restAfterColon))
        Just (otherCh, _rest) ->
          Left (JsonUnexpectedChar (jcOffset colonCur) otherCh "':' in JSON object")
      (val, afterVal) <- parseJsonValue afterColon
      let nextWs  = skipJsonWs afterVal
          nextAcc = (keyTxt, val) : revAcc
      case T.uncons (jcRemaining nextWs) of
        Nothing -> Left (JsonUnexpectedEOF "'}' or ',' in JSON object")
        Just ('}', rest) ->
          Right (JObject (reverse nextAcc), JsonCursor (jcOffset nextWs + 1) rest)
        Just (',', restAfterComma) ->
          let afterCommaWs = skipJsonWs (JsonCursor (jcOffset nextWs + 1) restAfterComma)
          in case T.uncons (jcRemaining afterCommaWs) of
               Nothing -> Left (JsonUnexpectedEOF "object member after ','")
               Just ('}', _restClose) ->
                 Left (JsonTrailingComma (jcOffset nextWs) "object")
               Just _nextMember ->
                 goObject nextAcc afterCommaWs
        Just (otherCh, _rest) ->
          Left (JsonUnexpectedChar (jcOffset nextWs) otherCh "JSON object")

-- =============================================================================
-- Shared Test Fixtures
-- =============================================================================

mockRepoSymbols :: SymbolTable
mockRepoSymbols =
  foldr insertSymbol emptySymbolTable
    [ SymbolEntry (SymbolId "HttpRouter")   Endpoint  ["Http", "Router"]    (OriginSourceCode "src/Router.hs")
    , SymbolEntry (SymbolId "UserEndpoint") Endpoint  ["User", "Endpoint"]  (OriginSourceCode "src/Api.hs")
    , SymbolEntry (SymbolId "RingBuffer")   Container ["Ring", "Buffer"]    (OriginSourceCode "src/Buffer.hs")
    , SymbolEntry (SymbolId "ErrNotFound")  Fault     ["Err", "Not", "Found"] (OriginSourceCode "src/Error.hs")
    , SymbolEntry (SymbolId "PayloadCodec") Component ["Payload", "Codec"]  (OriginSourceCode "src/Codec.hs")
    ]

lintCodes :: Text -> [LintCode]
lintCodes doc =
  map diagCode $ frDiagnostics $
    analyzeDocument defaultPipelineConfig mockRepoSymbols "test.md" doc

lintDiags :: FilePath -> Text -> [Diagnostic]
lintDiags fp doc =
  frDiagnostics (analyzeDocument defaultPipelineConfig mockRepoSymbols fp doc)

lintWithConfig :: StrictConfig -> SymbolTable -> Text -> FileReport
lintWithConfig cfg tbl =
  analyzeDocument (defaultPipelineConfig { pcStrictConfig = cfg }) tbl "test.md"

withTempPolyglotDir :: (FilePath -> IO a) -> IO a
withTempPolyglotDir action = do
  tmpBase <- getTemporaryDirectory
  let tmpDir = tmpBase </> "strict-polyglot-test"
  bracket
    (do removePathForcibly tmpDir
        createDirectoryIfMissing True tmpDir
        pure tmpDir)
    removePathForcibly
    action

-- =============================================================================
-- Test Sections
-- =============================================================================

existingLinguisticTests :: [TestCase]
existingLinguisticTests =
  let unboundDoc = "## Routing\nThe gateway receives incoming requests."
      groundedDoc = "## Routing\n`HttpRouter` receives incoming requests."
      boundAliasDoc =
        "## Routing\n`HttpRouter`, hereafter the gateway, receives incoming requests. The gateway validates payloads."
      clashDoc = "## Types\n`PayloadCodec` parses the asynchronous integer."
      unwitnessedEvalDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests."
      witnessedQuantDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests within 5ms."
      witnessedMechDoc = "## Routing\n`HttpRouter` gracefully handles packets by retrying requests."
      multiModText = "The fast stateless internal router validates incoming UTF-8 requests."
      ppAmbigDoc = "## Routing\n`HttpRouter` validates the request with the token."
      paratacticSlop = "## Overview\n`HttpRouter` accepts JSON.\nI do this. I don't do this."
      hypotacticClean = "## Overview\n`HttpRouter` accepts JSON, whereas `PayloadCodec` does not accept XML."
      unlicensedNeg = "## Overview\n`HttpRouter` routes incoming packets. `PayloadCodec` does not support XML."
      licensedNegHeading = "## Limitations\n`PayloadCodec` does not support XML."
      broadThisDoc = "## Routing\n`HttpRouter` sends the payload to `PayloadCodec`. This ensures validity."
      vacuousCondDoc = "## Validation\nIf you enter the nonexistent name, there will be an error."
      specificCondDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrNotFound`."
      overlappingSectionsDoc = T.unlines
        [ "# Architecture"
        , "## Request Routing"
        , "`HttpRouter` validates incoming JSON payloads. `HttpRouter` dispatches requests."
        , "## Packet Routing"
        , "`HttpRouter` validates incoming JSON requests. `HttpRouter` dispatches payloads."
        ]
      cmp = compareAlgorithmsOnDoc mockRepoSymbols "overlap.md" overlappingSectionsDoc
      readmeGenreDoc = T.unlines
        [ "# HttpRouter"
        , "`HttpRouter` routes incoming HTTP requests."
        , "## Installation"
        , "### CLI"
        , "Run `./install.sh` to install `HttpRouter`."
        , "### Desktop"
        , "Build `HttpRouter` for desktop."
        , "### Update"
        , "Rerun `./install.sh` to update `HttpRouter`."
        , "### Uninstall"
        , "Run `./install.sh` to remove `HttpRouter`."
        , "## Quick start"
        , "Launch `HttpRouter` on `/v1/users`."
        , "## Plugins"
        , "- `PayloadCodec` encodes packets."
        , "- `UserEndpoint` validates tokens."
        , "- `RingBuffer` stores frames."
        , "- `ErrNotFound` signals missing keys."
        , "## License"
        , "MIT License."
        ]
      readmeCodes = lintCodes readmeGenreDoc
      cmSpanDoc = "## Overview\nThe **robust** [gateway](https://example.com/a.b) receives requests."
      cmDiags = lintDiags "cm.md" cmSpanDoc
      robustCols =
        [ (posLine (spanStart (diagSpan d)), posCol (spanStart (diagSpan d)), posCol (spanEnd (diagSpan d)))
        | d <- cmDiags
        , diagCode d == E303_UnwitnessedEvaluative
        ]
      cmStrikethroughDoc = "## Overview\n`HttpRouter` ~~seamlessly routes via the gateway~~ receives requests."
      cmMathWitnessDoc = "## Overview\n`HttpRouter` *gracefully* rejects malformed requests within $< 5\\text{ms}$."
      cmFocusBindDoc = "## Overview\n`HttpRouter`, the **gateway**, receives incoming requests. The gateway validates payloads."
      cmFocusNegDoc = "## Overview\n`HttpRouter` accepts JSON. `PayloadCodec` does not support *XML*."
      cmQuoteVsAlertDoc = T.unlines
        [ "## Overview"
        , "> The robust gateway fails."
        , ""
        , "> [!WARNING]"
        , "> The seamless orchestrator crashes."
        ]
      qaLines = [ posLine (spanStart (diagSpan d)) | d <- lintDiags "qa.md" cmQuoteVsAlertDoc ]
      emptySigCodes =
        map diagCode $ frDiagnostics $
          analyzeDocument defaultPipelineConfig emptySymbolTable "isolated.md"
            "## Overview\n`HttpRouter` routes requests."
      autonymousCodeDoc = "## Routing\n`QuantumFluxCapacitor` routes incoming requests."
      fakeFaultWitnessDoc = "## Validation\nIf you enter the nonexistent name, `HttpRouter` raises `ErrHallucinated`."
      commentDecls =
        extractDecls ".hs" "-- data SecretGateway = SecretGateway"
        <> extractDecls ".rs" "// pub struct GhostOrchestrator;"
      fakeMechDoc = "## Routing\n`HttpRouter` gracefully rejects payloads via magic."
      dirHoldsDiags = lintDiags "anim.md" "## Storage\nA directory holds files."
      dirPatches = [ patchReplacement p | d <- dirHoldsDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
      varHoldsDiags = lintDiags "anim2.md" "## Storage\nThe variable holds an integer."
      varPatches = [ patchReplacement p | d <- varHoldsDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
      lockHoldDoc = "## Concurrency\nThe thread holds the mutex."
      coCompLazyDoc = "## Execution\n`PayloadCodec` uses lazy evaluation."
      badLazyDoc = "## Routing\nThe lazy router drops packets."
      advPercolateDoc = "## Routing\n`HttpRouter` eagerly rejects malformed payloads."
      sentientVerbDiags = lintDiags "psych.md" "## Routing\n`PayloadCodec` expects UTF-8 payloads."
      sentientPatches = [ patchReplacement p | d <- sentientVerbDiags, diagCode d == E302_AnthropomorphicAnimacy, p <- diagPatches d ]
      passiveSubjActionDoc = "## Storage\nThe directory validates incoming payloads."
      exprAndEnvDoc = T.unlines
        [ "## Configuration"
        , "- Configure `XXX_XXXX` and `PORT` in `Cargo.toml`."
        , "- `HttpRouter` gracefully rejects payloads with `n=15`."
        ]
      proseMetaDiags = lintDiags "meta.md" "## Routing\nA gateway receives incoming requests."
      prosePatches = [ patchReplacement p | d <- proseMetaDiags, diagCode d == E201_UnboundMetaphor, p <- diagPatches d ]
      poplackDiags = lintDiags "poplack.md" "## Routing\n`HttpRouter`s validate incoming payloads."
      poplackPatches = [ patchReplacement p | d <- poplackDiags, diagCode d == E101_QuotationalAbuse, p <- diagPatches d ]
      poplackCliticDoc = "## Routing\n`PayloadCodec`'s buffer stores bytes."
      potts2DCodes = lintCodes "## Storage\nA `directory` `holds` `files` `seamlessly`."
      longobardiDiags =
        [ d
        | d <- lintDiags "det.md" "## Routing\nThe `server` sends a `response` to the `user`."
        , diagCode d == E101_QuotationalAbuse
        ]
      launderCodes = lintCodes "## Routing\nA `gateway` receives incoming requests."
      legitPrenomDoc = "## Configuration\nThe `async` keyword and the `web` client configure `HttpRouter` on `desktop`."
      closeApposDoc = "## Credits\nExternal runtime `@deepseek-ai/dsh` supports `HttpRouter`."
      mlfSaturatedDoc =
        "## Architecture\n`HttpRouter` reads `MAX_CONNS` from `router.toml` via `--strict` into `RingBuffer` before calling `PayloadCodec` on `/v1/ingest`."
      mlfCoordinatedCleanDoc =
        "## Architecture\n`HttpRouter` supports `JSON`, `TOML`, `YAML`, `CSV`, `XML`, and `UTF8`."
      fullToml = T.unlines
        [ "# Config with quoted # hash and multi-line arrays"
        , "[terms]"
        , "gateway = \"Endpoint\" # inline comment"
        , "\"@org/router#v2\" = \"Endpoint\""
        , ""
        , "[rules]"
        , "profile = \"strict\""
        , "deny_warnings = false"
        , "allow = [\"E405\"]"
        , "forbid = [\"E303\", \"E101\"]"
        , "E501 = \"allow\""
        , ""
        , "[lexicon]"
        , "allow_metaphors = [\"pipeline\"]"
        , "deny_terms = [\"leverage\", \"magic\"]"
        , "allow_modifiers = [\"fast\"]"
        , "deny_evaluatives = [\"blazingly\"]"
        , "allow_idioms = ["
        , "  \"smart router\","
        , "  \"lazy worker\""
        , "]"
        , "allow_code_atoms = [\"foobar\"]"
        , "deny_anthropomorphic_verbs = [\"dream\"]"
        , ""
        , "[files]"
        , "include = [\"**/*.md\"]"
        , "exclude = [\"docs/drafts/**\", \"CHANGELOG.md\"]"
        , ""
        , "[harvest]"
        , "include_dirs = [\"src\"]"
        , "exclude_dirs = [\"vendor\"]"
        , ""
        , "[sections]"
        , "ignore_headings = [\"Scratchpad\"]"
        , "negative_qud_headings = [\"Exceptions\"]"
        , ""
        , "[thresholds]"
        , "mlf_max_islands = 6"
        ]
      parsedCfgRes = parseStrictConfig "strict.toml" fullToml
      disableNextDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -- benchmarked externally -->"
        , "`HttpRouter` gracefully rejects malformed requests."
        ]
      forbidOverrideDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -->"
        , "`HttpRouter` gracefully rejects malformed requests."
        ]
      disableBlockDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable E303, E201 -->"
        , "The robust gateway receives requests."
        , "<!-- strict-enable E303, E201 -->"
        , "The robust gateway rejects requests."
        ]
      blockLines = [ posLine (spanStart (diagSpan d)) | d <- lintDiags "blk.md" disableBlockDoc ]
      disableFileDoc = T.unlines
        [ "<!-- strict-disable-file unbound-metaphor -->"
        , "## Routing"
        , "The gateway receives incoming requests."
        ]
      fencedCommentDoc = T.unlines
        [ "## Routing"
        , "```markdown"
        , "<!-- strict-disable-file E201 -->"
        , "```"
        , "The gateway receives incoming requests."
        ]
      unusedDirDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable-next-line E303 -->"
        , "`HttpRouter` receives incoming requests."
        ]
      unusedRep =
        analyzeDocument
          (defaultPipelineConfig { pcReportUnusedDirectives = True })
          mockRepoSymbols
          "u.md"
          unusedDirDoc
      sampleRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "sample.md" unwitnessedEvalDoc
      jsonTxt = renderReportsJson "0.1.0.0" [sampleRep]
      sarifTxt = renderReportsSarif "0.1.0.0" [sampleRep]
      ghTxt = renderDiagnostics (defaultRenderOptions { roFormat = FmtGithub }) unwitnessedEvalDoc (frDiagnostics sampleRep)
      compTxt = renderDiagnostics (defaultRenderOptions { roFormat = FmtCompact }) unwitnessedEvalDoc (frDiagnostics sampleRep)
      fixableDoc = "## Routing\nThe robust gateway holds `HttpRouter`s and `server`."
      fixInitRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "fix.md" fixableDoc
      fixResult = applySafeFixes fixableDoc (frDiagnostics fixInitRep)
      fixAfter = analyzeDocument defaultPipelineConfig mockRepoSymbols "fix.md" (frFixedText fixResult)
      abbrevAndParenDoc =
        "## Architecture\n`HttpRouter` compares normal forms (Eisner 1996; Steedman 2000), vs. naive CKY, e.g. within 5ms."
      emptySigProse = "## Storage\n`HttpRouter` rejects an empty signature with `ErrNotFound`."
      enterProse = "## Routing\nTokens enter `RingBuffer`."
      bulletGridDoc = T.unlines
        [ "## Features"
        , "- `HttpRouter` validates tokens."
        , "- `UserEndpoint` parses JSON."
        , "- `RingBuffer` stores frames."
        , "- `PayloadCodec` encodes responses."
        ]
  in [ testPure "01. E201 fires on unbound architectural metaphor 'gateway'"
         (assertMember "E201" E201_UnboundMetaphor (lintCodes unboundDoc))
     , testPure "02. E201 absent when grounded identifier `HttpRouter` is used"
         (assertNotMember "E201" E201_UnboundMetaphor (lintCodes groundedDoc))
     , testPure "03. Appositive binding frame licenses subsequent 'gateway' in \\Delta_def"
         (assertNotMember "E201" E201_UnboundMetaphor (lintCodes boundAliasDoc))
     , testPure "04. E301 fires on selectional sort clash 'asynchronous integer' (Data </: Eventuality)"
         (assertMember "E301" E301_SelectionalClash (lintCodes clashDoc))
     , testPure "05. E303 fires on unwitnessed speaker-oriented evaluative 'gracefully'"
         (assertMember "E303" E303_UnwitnessedEvaluative (lintCodes unwitnessedEvalDoc))
     , testPure "06. Quantitative measure witness 'within 5ms' discharges evaluative obligation"
         (assertNotMember "E303" E303_UnwitnessedEvaluative (lintCodes witnessedQuantDoc))
     , testPure "07. Mechanistic 'by retrying...' adjunct discharges evaluative obligation"
         (assertNotMember "E303" E303_UnwitnessedEvaluative (lintCodes witnessedMechDoc))
     , testIO "08. Eisner (1996) NF strictly compresses Catalan composition blowup to 1 canonical tree" $
         case tokenizeSentences "test.md" 1 multiModText of
           Left mdErr -> pure (TestFail (renderMarkdownParseError mdErr))
           Right []   -> pure (TestFail "tokenizeSentences returned empty list")
           Right (multiModSent : _extra) -> do
             let nfOut = parseSentenceChartNF mockRepoSymbols True multiModSent
                 st    = poStats nfOut
             TIO.putStrLn
               ( "  [INFO] Multi-modifier sentence: raw CKY = "
                   <> T.pack (show (csRawCKYRootParses st))
                   <> " trees -> Eisner NF = "
                   <> T.pack (show (csEisnerNFRootParses st))
                   <> " tree(s), SemSig classes = "
                   <> T.pack (show (csSemanticClasses st))
               )
             pure $ assertBool "Eisner compression"
               (csRawCKYRootParses st > csEisnerNFRootParses st
                && csEisnerNFRootParses st == 1
                && csSemanticClasses st == 1)
     , testPure "09. E102 fires on genuine V-vs-N PP attachment ambiguity"
         (assertMember "E102" E102_StructuralAmbiguity (lintCodes ppAmbigDoc))
     , testPure "10. Beam-16 Shift-Reduce agrees with CKY NF on canonical logical form" $
         expectRight "tokenizeSentences"
           (\case
             [] -> TestFail "tokenizeSentences returned empty list"
             (multiModSent : _extra) ->
               let nfOut = parseSentenceChartNF mockRepoSymbols True multiModSent
                   srOut = parseSentenceShiftReduce mockRepoSymbols beamWidth16 multiModSent
               in assertEq "Beam-16 SR LF == CKY NF LF" (poPrimaryLF nfOut) (sroPrimaryLF srOut))
           (tokenizeSentences "test.md" 1 multiModText)
     , testPure "11. E403 catches classic paratactic antithesis 'I do this. I don't do this.'"
         (assertMember "E403" E403_ParatacticAntithesis (lintCodes paratacticSlop))
     , testPure "12. Hypotactic 'whereas' contrastive coordinator licenses polarity flip without E403"
         (assertNotMember "E403" E403_ParatacticAntithesis (lintCodes hypotacticClean))
     , testPure "13. E404 catches out-of-the-blue negation absent from active QUD"
         (assertMember "E404" E404_UnlicensedNegation (lintCodes unlicensedNeg))
     , testPure "14. Negative-specification heading '## Limitations' licenses negative assertions in QUD"
         (assertNotMember "E404" E404_UnlicensedNegation (lintCodes licensedNegHeading))
     , testPure "15. E204 catches bare discourse-deictic 'This ensures...' over multi-entity frontier"
         (assertMember "E204" E204_BroadDemonstrative (lintCodes broadThisDoc))
     , testPure "16. E401 catches vacuous precondition conditional"
         (assertMember "E401" E401_VacuousConditional (lintCodes vacuousCondDoc))
     , testPure "17. Concrete Fault symbol `ErrNotFound` upgrades consequent to SpecificFault (no E401)"
         (assertNotMember "E401" E401_VacuousConditional (lintCodes specificCondDoc))
     , testPure "18. Both Neo-Davidsonian Jaccard and Referent-Sort JSD detect redundant sibling sections (E501)"
         (assertAll "E501 in both algorithms"
            [ assertMember "JaccardGini" E501_SiblingOverlap (map diagCode (srDiagnostics (cmpJaccardGiniResult cmp)))
            , assertMember "SortalJSD" E501_SiblingOverlap (map diagCode (srDiagnostics (cmpSortalJSDResult cmp)))
            ])
     , testPure "19. Explicit declaration of `gateway` in `strict.toml` discharges E201" $
         expectRight "parseGlossaryToml"
           (\glossEntries ->
             let tblWithGloss = foldr insertSymbol mockRepoSymbols glossEntries
                 codesWithGloss =
                   map diagCode $ frDiagnostics $
                     analyzeDocument defaultPipelineConfig tblWithGloss "test.md" unboundDoc
             in assertNotMember "E201 discharged" E201_UnboundMetaphor codesWithGloss)
           (parseGlossaryToml "strict.toml" "[terms]\ngateway = \"Endpoint\"\n")
     , testPure "20. README H1 DocRoot + Lifecycle/Platform/Catalog/Paratext hierarchy emits zero false E501/E502"
         (assertAll "README no false structure"
            [ assertNotMember "E501" E501_SiblingOverlap readmeCodes
            , assertNotMember "E502" E502_SiblingImbalance readmeCodes
            ])
     , testPure "21. CommonMark innermost SourceRange latch pinpoints 'robust' inside '**robust**' at (2,7)-(2,13)"
         (assertEq "robust span coords" [(2, 7, 13)] robustCols)
     , testPure "22. CommonMark strikethrough extension elides retracted `~~...~~` spans cleanly"
         (assertEq "strikethrough clean" [] (lintCodes cmStrikethroughDoc))
     , testPure "23. CommonMark TeX math extension (`$...$`) supplies quantitative witness discharging E303"
         (assertNotMember "E303" E303_UnwitnessedEvaluative (lintCodes cmMathWitnessDoc))
     , testPure "24. Potts/Rooth [F]-marked appositive binds metaphor in \\Delta_def"
         (assertNotMember "E201" E201_UnboundMetaphor (lintCodes cmFocusBindDoc))
     , testPure "25. Rooth (1992) contrastive focus (`*XML*`) licenses negation against sortal alternative JSON in C_f"
         (assertNotMember "E404" E404_UnlicensedNegation (lintCodes cmFocusNegDoc))
     , testPure "26. Plain `> blockQuote` is exempt while GFM `> [!WARNING]` alert is linted on line 5"
         (assertAll "blockquote vs alert"
            [ assertNotMember "line 2 exempt" 2 qaLines
            , assertMember "line 5 linted" 5 qaLines
            ])
     , testPure "27. E000_EmptySignature rejects isolated Markdown when \\Gamma_ext = \\emptyset"
         (assertEq "empty signature" [E000_EmptySignature] emptySigCodes)
     , testPure "28. Well-formed object-language identifier `QuantumFluxCapacitor` accepted as AutonymousCode"
         (assertAll "autonymous code"
            [ assertNotMember "E201" E201_UnboundMetaphor (lintCodes autonymousCodeDoc)
            , assertNotMember "E101" E101_QuotationalAbuse (lintCodes autonymousCodeDoc)
            ])
     , testPure "29. Ungrounded AutonymousCode `ErrHallucinated` cannot forge WConcreteSymbol witness (E401)"
         (assertMember "E401" E401_VacuousConditional (lintCodes fakeFaultWitnessDoc))
     , testPure "30. Source harvester strips comments so comment words never leak into \\Gamma_ext"
         (assertEq "comment decls empty" [] commentDecls)
     , testPure "31. Ungrounded OpenTerm ('via magic') cannot forge WMechanistic witness (E303)"
         (assertMember "E303" E303_UnwitnessedEvaluative (lintCodes fakeMechDoc))
     , testPure "32. E302 catches somatic 'A directory holds files' and projects Q_C(directory) => 'contains'"
         (assertAll "directory holds"
            [ assertMember "E302" E302_AnthropomorphicAnimacy (map diagCode dirHoldsDiags)
            , assertMember "contains patch" "contains" dirPatches
            ])
     , testPure "33. E302 projects Q_C(variable) => 'binds' on 'The variable holds an integer'"
         (assertMember "binds patch" "binds" varPatches)
     , testPure "34. GL/TCL lock-holding co-composition licenses 'The thread holds the mutex' without E302"
         (assertNotMember "E302" E302_AnthropomorphicAnimacy (lintCodes lockHoldDoc))
     , testPure "35. GL/TCL lexicalized co-composition licenses 'lazy evaluation' without E302"
         (assertNotMember "E302" E302_AnthropomorphicAnimacy (lintCodes coCompLazyDoc))
     , testPure "36. Uncoercible somatic modifier 'lazy router' fails TCL presupposition (E302)"
         (assertMember "E302" E302_AnthropomorphicAnimacy (lintCodes badLazyDoc))
     , testPure "37. TCL lambda-presupposition percolation catches psych adverb 'eagerly' against inanimate `HttpRouter`"
         (assertMember "E302" E302_AnthropomorphicAnimacy (lintCodes advPercolateDoc))
     , testPure "38. E302 catches mental/volitional verb 'expects' on `PayloadCodec` and repairs to 'requires'"
         (assertAll "expects -> requires"
            [ assertMember "E302" E302_AnthropomorphicAnimacy (map diagCode sentientVerbDiags)
            , assertMember "requires patch" "requires" sentientPatches
            ])
     , testPure "39. Passive InanimatePassive container ('directory') cannot satisfy TeleoAutomaton verb 'validates' (E302)"
         (assertMember "E302" E302_AnthropomorphicAnimacy (lintCodes passiveSubjActionDoc))
     , testPure "40. Expressions (`n=15`), env vars, and filenames emit zero false E201, and `n=15` witnesses E303"
         (assertAll "micro-syntax stratification"
            [ assertNotMember "E201" E201_UnboundMetaphor (lintCodes exprAndEnvDoc)
            , assertNotMember "E303" E303_UnwitnessedEvaluative (lintCodes exprAndEnvDoc)
            ])
     , testPure "41. Prose metaphor repair prioritizes plain-English hypernym ('An endpoint')" $
         case prosePatches of
           ("An endpoint" : _morePatches) -> TestPass
           []                             -> TestFail "expected non-empty patches starting with 'An endpoint', got []"
           (firstPatch : _morePatches)    -> TestFail ("expected 'An endpoint' first, got " <> firstPatch)
     , testPure "42. Poplack Free-Morpheme Constraint catches `HttpRouter`s (E101) and suggests analytic plural"
         (assertAll "poplack plural"
            [ assertMember "E101" E101_QuotationalAbuse (map diagCode poplackDiags)
            , assertMember "analytic plural" "`HttpRouter` instances" poplackPatches
            ])
     , testPure "43. Poplack Free-Morpheme Constraint catches genitive clitic `PayloadCodec`'s (E101)"
         (assertMember "E101" E101_QuotationalAbuse (lintCodes poplackCliticDoc))
     , testPure "44. Potts 2D unwrapping flags abusive backticks (E101) AND composes E302 + E303"
         (assertAll "potts 2D"
            [ assertMember "E101" E101_QuotationalAbuse potts2DCodes
            , assertMember "E302" E302_AnthropomorphicAnimacy potts2DCodes
            , assertMember "E303" E303_UnwitnessedEvaluative potts2DCodes
            ])
     , testPure "45. Longobardi D^0-selection catches all 3 vacuous common-noun code quotes"
         (assertEq "3 E101 diagnostics" 3 (length longobardiDiags))
     , testPure "46. Metalinguistic metaphor laundering fires BOTH E101 and E201"
         (assertAll "laundering"
            [ assertMember "E101" E101_QuotationalAbuse launderCodes
            , assertMember "E201" E201_UnboundMetaphor launderCodes
            ])
     , testPure "47. Metalinguistic prenominals and bare atoms emit zero E101"
         (assertNotMember "E101" E101_QuotationalAbuse (lintCodes legitPrenomDoc))
     , testPure "48. Jackendoff N-E apposition preserves left head sort Component (no E301)"
         (assertNotMember "E301" E301_SelectionalClash (lintCodes closeApposDoc))
     , testPure "49. Myers-Scotton MLF saturation fires E103 on >= 5 disjoint code islands"
         (assertMember "E103" E103_CodeSwitchingSaturation (lintCodes mlfSaturatedDoc))
     , testPure "50. Coordinated code enumeration collapses into 1 EL archipelago (no false MLF E103)"
         (assertNotMember "E103" E103_CodeSwitchingSaturation (lintCodes mlfCoordinatedCleanDoc))
     , testPure "51. LintCode enum & tags are strictly monotonic across bands E0xx..E5xx"
         (assertBool "monotonic tags"
            (and (zipWith (<) (map lintCodeTag allLintCodes) (drop 1 (map lintCodeTag allLintCodes)))))
     , testPure "52. Pillars are strictly monotonic along allLintCodes"
         (assertBool "monotonic pillars"
            (and (zipWith (<=) (map lintPillar allLintCodes) (drop 1 (map lintPillar allLintCodes)))))
     , testPure "53. parseLintSelector resolves exact code, slug, band, pillar, and rejects bogus codes"
         (assertAll "parseLintSelector"
            [ assertEq "E201" (Right (E201_UnboundMetaphor :| [])) (parseLintSelector "E201")
            , assertEq "slug" (Right (E201_UnboundMetaphor :| [])) (parseLintSelector "unbound-metaphor")
            , assertEq "band"
                (Right (E101_QuotationalAbuse :| [E102_StructuralAmbiguity, E103_CodeSwitchingSaturation, E104_OpaqueMacro]))
                (parseLintSelector "E1xx")
            , assertEq "pillar"
                (Right (E501_SiblingOverlap :| [E502_SiblingImbalance, E503_PropositionalDilution]))
                (parseLintSelector "structure")
            , expectLeftEq "unknown E999" (UnknownRuleSelector "E999") (parseLintSelector "E999")
            ])
     , testPure "54. TOML parser preserves quoted # inside keys and strips inline comments" $
         expectRight "parseStrictConfig fullToml"
           (assertMember "quoted key" ("@org/router#v2", Endpoint) . scTerms)
           parsedCfgRes
     , testPure "55. TOML parser rejects unknown rule selectors loudly" $
         case parseStrictConfig "bad.toml" "[rules]\nE999 = \"allow\"" of
           Left ConfigParseError { cpeReason = ErrLintSelector (UnknownRuleSelector "E999") } -> TestPass
           Left otherErr -> TestFail ("expected ErrLintSelector (UnknownRuleSelector \"E999\"), got " <> T.pack (show otherErr))
           Right cfg     -> TestFail ("expected Left ConfigParseError, got Right " <> T.pack (show cfg))
     , testPure "56. TOML parser rejects malformed idiom pairs" $
         case parseStrictConfig "bad2.toml" "[lexicon]\nallow_idioms = [\"singleword\"]" of
           Left ConfigParseError { cpeReason = ErrMalformedIdiom "singleword" } -> TestPass
           Left otherErr -> TestFail ("expected ErrMalformedIdiom \"singleword\", got " <> T.pack (show otherErr))
           Right cfg     -> TestFail ("expected Left ConfigParseError, got Right " <> T.pack (show cfg))
     , testPure "57. LevelForbid monotonicity prevents CLI --allow from weakening a forbidden rule" $
         expectRight "parseStrictConfig fullToml"
           ( expectRight "mergeRuleCLI"
               (\rp' -> assertEq "E303 stays LevelForbid" LevelForbid (effectiveLintLevel rp' E303_UnwitnessedEvaluative))
               . mergeRuleCLI [LintLevelOverride "E303" LevelAllow]
               . scRules
           )
           parsedCfgRes
     , testPure "58. ProfileRelaxed suppresses heuristic rules (E405, E501) while keeping core rules active" $
         let relaxedCfg = defaultStrictConfig { scRules = defaultRulePolicy { rpProfile = ProfileRelaxed } }
         in assertAll "ProfileRelaxed"
              [ assertEq "E405 LevelAllow" LevelAllow (effectiveLintLevel (scRules relaxedCfg) E405_RoughShift)
              , assertEq "E201 LevelDeny" LevelDeny (effectiveLintLevel (scRules relaxedCfg) E201_UnboundMetaphor)
              ]
     , testPure "59. --select allowlist mode suppresses unselected rules" $
         let selectOnlyCfg = defaultStrictConfig { scRules = defaultRulePolicy { rpSelect = SelectOnly (Set.singleton E201_UnboundMetaphor) } }
         in assertNotMember "E303 suppressed"
              E303_UnwitnessedEvaluative
              (map diagCode (frDiagnostics (lintWithConfig selectOnlyCfg mockRepoSymbols unwitnessedEvalDoc)))
     , testPure "60. Lexicon allow_metaphors exempts 'pipeline' from E201" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertNotMember "pipeline allowed" E201_UnboundMetaphor
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` sends JSON into the pipeline."))))
           parsedCfgRes
     , testPure "61. Lexicon deny_terms flags banned term 'leverage' with E201" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertMember "leverage denied" E201_UnboundMetaphor
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe leverage parses JSON."))))
           parsedCfgRes
     , testPure "62. Lexicon allow_modifiers exempts 'fast' from E304" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertNotMember "fast allowed" E304_UnmeasuredGradable
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe fast router parses JSON."))))
           parsedCfgRes
     , testPure "63. Lexicon deny_evaluatives flags custom evaluative 'blazingly' with E303" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertMember "blazingly denied" E303_UnwitnessedEvaluative
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` blazingly parses JSON."))))
           parsedCfgRes
     , testPure "64. Lexicon allow_idioms licenses custom 'smart router' without E302" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertNotMember "smart router idiom" E302_AnthropomorphicAnimacy
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\nThe smart router parses JSON."))))
           parsedCfgRes
     , testPure "65. Lexicon allow_code_atoms permits lowercase `foobar` without E101" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertNotMember "foobar allowed" E101_QuotationalAbuse
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` uses `foobar`."))))
           parsedCfgRes
     , testPure "66. Lexicon deny_anthropomorphic_verbs flags custom verb 'dreams' on inanimate subject with E302" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertMember "dreams denied" E302_AnthropomorphicAnimacy
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Routing\n`HttpRouter` dreams about packets."))))
           parsedCfgRes
     , testPure "67. Section ignore_headings skips excluded section completely" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertEq "Scratchpad skipped" []
                  (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Scratchpad\nThe robust gateway seamlessly fails.")))
           parsedCfgRes
     , testPure "68. Section negative_qud_headings licenses negative assertions under configured heading" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let lexCfg = parsedCfg { scRules = defaultRulePolicy }
             in assertNotMember "Exceptions heading" E404_UnlicensedNegation
                  (map diagCode (frDiagnostics (lintWithConfig lexCfg mockRepoSymbols "## Exceptions\n`PayloadCodec` does not support XML."))))
           parsedCfgRes
     , testPure "69. Glob matcher matches recursive ** patterns and nested basenames"
         (assertAll "matchGlob"
            [ assertBool "**/*.md" (matchGlob "**/*.md" "docs/guide/intro.md")
            , assertBool "docs/drafts/**" (matchGlob "docs/drafts/**" "docs/drafts/wip.md")
            , assertBool "CHANGELOG.md" (matchGlob "CHANGELOG.md" "packages/core/CHANGELOG.md")
            , assertBool "not docs/final/spec.md" (not (matchGlob "docs/drafts/**" "docs/final/spec.md"))
            ])
     , testPure "70. <!-- strict-disable-next-line E303 --> suppresses E303 on the next line"
         (assertNotMember "E303 suppressed" E303_UnwitnessedEvaluative (lintCodes disableNextDoc))
     , testPure "71. `forbid` policy prevents inline suppression and records override note" $
         expectRight "parseStrictConfig"
           (\parsedCfg ->
             let forbidDiags = frDiagnostics (lintWithConfig parsedCfg mockRepoSymbols forbidOverrideDoc)
             in assertBool "forbid note"
                  (any (\d -> diagCode d == E303_UnwitnessedEvaluative
                              && "forbid: inline suppression ignored" `T.isInfixOf` diagExplanation d)
                       forbidDiags))
           parsedCfgRes
     , testPure "72. <!-- strict-disable --> / <!-- strict-enable --> scopes suppression strictly to lines 3..4"
         (assertAll "block scope"
            [ assertNotMember "line 3 suppressed" 3 blockLines
            , assertMember "line 5 active" 5 blockLines
            ])
     , testPure "73. <!-- strict-disable-file unbound-metaphor --> suppresses E201 by slug across entire file"
         (assertNotMember "E201 suppressed" E201_UnboundMetaphor (lintCodes disableFileDoc))
     , testPure "74. Suppression comments inside fenced code blocks are ignored"
         (assertMember "E201 not suppressed" E201_UnboundMetaphor (lintCodes fencedCommentDoc))
     , testPure "75. --report-unused-directives detects unmatched suppression comments"
         (assertAll "unused directives"
            [ assertEq "unused count" 1 (length (frUnusedDirectives unusedRep))
            , assertBool "unused diagnostic"
                (any (\d -> "Unused inline suppression" `T.isInfixOf` diagHeadline d) (frDiagnostics unusedRep))
            ])
     , testPure "76. JSON, SARIF 2.1.0, GitHub Actions, and Compact formatters emit expected structured schemas"
         (assertAll "output formats"
            [ assertBool "json code" ("\"code\": \"E303\"" `T.isInfixOf` jsonTxt)
            , assertBool "sarif version" ("\"version\": \"2.1.0\"" `T.isInfixOf` sarifTxt)
            , assertBool "sarif ruleId" ("\"ruleId\": \"E303\"" `T.isInfixOf` sarifTxt)
            , assertBool "github prefix" ("::error " `T.isPrefixOf` ghTxt)
            , assertBool "compact line" ("error[E303] (unwitnessed-evaluative)" `T.isInfixOf` compTxt)
            ])
     , testPure "77. rules table & explain catalog cover all 22 rules with literature citations"
         (assertAll "rules and explain"
            [ assertBool "all tags in rules table"
                (all (\c -> lintCodeTag c `T.isInfixOf` renderRulesTable defaultRulePolicy) allLintCodes)
            , expectRight "renderRuleExplanation E302"
                (\txt -> assertAll "E302 citations"
                  [ assertBool "Asher (2011)" ("Asher (2011)" `T.isInfixOf` txt)
                  , assertBool "Pustejovsky (1995)" ("Pustejovsky (1995)" `T.isInfixOf` txt)
                  ])
                (renderRuleExplanation "E302")
            , expectRight "renderRuleExplanation E305"
                (\txt -> assertAll "E305 citations"
                  [ assertBool "Austin (1962)" ("Austin (1962)" `T.isInfixOf` txt)
                  , assertBool "Partee (2010)" ("Partee (2010)" `T.isInfixOf` txt)
                  , assertBool "Del Pinal (2015)" ("Del Pinal (2015)" `T.isInfixOf` txt)
                  , assertBool "Romero & Han (2004)" ("Romero & Han (2004)" `T.isInfixOf` txt)
                  ])
                (renderRuleExplanation "E305")
            ])
     , testPure "78. Auto-fix applies deterministic safe rewrites cleanly without leaving double spaces"
         (assertAll "auto-fix"
            [ assertBool "applied >= 2" (frAppliedCount fixResult >= 2)
            , assertBool "no double spaces" (not ("  " `T.isInfixOf` frFixedText fixResult))
            , assertBool "analytic plural present" ("`HttpRouter` instances" `T.isInfixOf` frFixedText fixResult)
            , assertNotMember "E303 eliminated" E303_UnwitnessedEvaluative (map diagCode (frDiagnostics fixAfter))
            , assertNotMember "E101 eliminated" E101_QuotationalAbuse (map diagCode (frDiagnostics fixAfter))
            ])
     , testPure "79. Tokenizer keeps parenthetical semicolons and abbreviations in a single sentence" $
         expectRight "tokenizeSentences abbrev"
           (assertEq "sentence count" 1 . length)
           (tokenizeSentences "abbr.md" 1 abbrevAndParenDoc)
     , testPure "80. Adjective 'empty' applies cleanly to Artifact nouns without false E301"
         (assertNotMember "no E301" E301_SelectionalClash (lintCodes emptySigProse))
     , testPure "81. Verb 'enter' accepts inanimate data subjects without false E302"
         (assertNotMember "no E302" E302_AnthropomorphicAnimacy (lintCodes enterProse))
     , testPure "82. Segmented Entity Grid avoids false E406 across distinct bullet list items"
         (assertNotMember "no E406" E406_EntityGridIncoherence (lintCodes bulletGridDoc))
     , testIO "83. Polyglot harvester extracts symbols from package.json, pyproject.toml, and go.mod" $
         withTempPolyglotDir $ \tmpDir -> do
           BS.writeFile (tmpDir </> "package.json")
             (TE.encodeUtf8 "{\n  \"name\": \"@acme/widget-cli\",\n  \"version\": \"1.0.0\"\n}\n")
           BS.writeFile (tmpDir </> "pyproject.toml")
             (TE.encodeUtf8 "[project]\nname = \"py-strict-helper\"\n[project.scripts]\npy-strict = \"pkg:main\"\n")
           BS.writeFile (tmpDir </> "go.mod")
             (TE.encodeUtf8 "module github.com/acme/gostrict\n")
           polyTbl <- harvestRepository tmpDir
           pure $ case ( lookupExactSymbol "widget-cli" polyTbl
                       , lookupExactSymbol "py-strict-helper" polyTbl
                       , lookupExactSymbol "gostrict" polyTbl
                       ) of
             (Just SymbolEntry {}, Just SymbolEntry {}, Just SymbolEntry {}) -> TestPass
             (Nothing, Just {}, Just {}) -> TestFail "missing widget-cli from package.json"
             (Just {}, Nothing, Just {}) -> TestFail "missing py-strict-helper from pyproject.toml"
             (Just {}, Just {}, Nothing) -> TestFail "missing gostrict from go.mod"
             (Nothing, Nothing, Just {}) -> TestFail "missing widget-cli and py-strict-helper"
             (Nothing, Just {}, Nothing) -> TestFail "missing widget-cli and gostrict"
             (Just {}, Nothing, Nothing) -> TestFail "missing py-strict-helper and gostrict"
             (Nothing, Nothing, Nothing) -> TestFail "missing all polyglot symbols"
     , testIO "84. End-to-end project context and analysis on examples/clean_spec.md yields 0 errors" $ do
         ctxRes <- discoverProjectContext (Just "examples/mock_repo") (Just "examples/strict.toml") "examples/clean_spec.md"
         cleanTxt <- TE.decodeUtf8With lenientDecode <$> BS.readFile "examples/clean_spec.md"
         case ctxRes of
           Left harvErr ->
             pure (TestFail ("discoverProjectContext failed: " <> renderHarvesterError harvErr))
           Right ProjectContext { pcConfig, pcSymbols } -> do
             let cleanRep = analyzeDocument (defaultPipelineConfig { pcStrictConfig = pcConfig }) pcSymbols "examples/clean_spec.md" cleanTxt
                 cleanErrs = [ d | d <- frDiagnostics cleanRep, diagSeverity d == SevError ]
             case cleanErrs of
               [] -> pure ()
               (firstErr : moreErrs) -> do
                 TIO.putStrLn "  [DEBUG] examples/clean_spec.md errors:"
                 TIO.putStrLn (renderDiagnostics (defaultRenderOptions { roUseColor = False }) cleanTxt (firstErr : moreErrs))
             pure $ assertAll "examples/clean_spec.md"
               [ assertEq "zero error diagnostics" [] cleanErrs
               , assertBool "frSymbolCount > 0" (frSymbolCount cleanRep > 0)
               , assertBool "no E000" (not ("E000" `isInfixOf` show (map diagCode (frDiagnostics cleanRep))))
               ]
     ]

-- =============================================================================
-- Strict RFC-8259 JSON Validation Tests
-- =============================================================================

jsonParserAndSerializationTests :: [TestCase]
jsonParserAndSerializationTests =
  let sampleDoc = "## Routing\n`HttpRouter` gracefully rejects malformed requests."
      sampleRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "sample.md" sampleDoc
      secondDoc = "## Routing\nThe gateway fails."
      secondRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "second.md" secondDoc
      weirdSpan = Span
        { spanFile  = "dir\"with\\slashes\nctrl\x07.md"
        , spanStart = Pos 1 1 0
        , spanEnd   = Pos 1 10 9
        }
      weirdDiag = Diagnostic
        { diagCode        = E303_UnwitnessedEvaluative
        , diagSeverity    = SevError
        , diagSpan        = weirdSpan
        , diagHeadline    = "Quote \"here\", backslash \\, newline\nand tab\t!"
        , diagExplanation = "Controls: \b\f\r\x00\x07\x1b and unicode \x2713"
        , diagAlgorithm   = "RFC8259-Stress\\Test"
        , diagPatches     =
            [ EditPatch
                { patchSummary       = "Replace \"a\\b\nc\""
                , patchTargetSpan    = weirdSpan
                , patchReplacement   = "fixed\t\"val\"\x1b"
                , patchApplicability = PatchSafe
                }
            ]
        }
      weirdRep = FileReport
        { frFilePath         = spanFile weirdSpan
        , frSymbolCount      = 5
        , frSections         = []
        , frStructure        = StructureResult [] (StructureStats 0 [] [] 0.0 1.0 0.0 1.0 [])
        , frDiagnostics      = [weirdDiag]
        , frUnusedDirectives = []
        }
      weirdHarvestEntries =
        [ SymbolEntry
            { symId         = SymbolId "Sym\"With\\Escapes\n\x07"
            , symSort       = Endpoint
            , symHeadTokens = ["Sym"]
            , symOrigin     = OriginSourceCode "src/\"weird\"\\file\n.hs"
            }
        , SymbolEntry
            { symId         = SymbolId "SecondSym"
            , symSort       = Fault
            , symHeadTokens = ["Second", "Sym"]
            , symOrigin     = OriginGlossary "strict\t.toml"
            }
        ]
  in [ testPure "JSON parser parses valid nested objects, arrays, numbers, literals, escapes & surrogate pairs" $
         let payload =
               "  { \"ok\": true, \"no\": false, \"empty\": null, \"num\": -42, "
                 <> "\"arr\": [0, 123, []], "
                 <> "\"str\": \"a\\\"b\\\\c\\/d\\be\\ff\\ng\\rh\\ti\\u001bj\\uD83D\\uDE00\" } \r\n"
             expected = JObject
               [ ("ok", JBool True)
               , ("no", JBool False)
               , ("empty", JNull)
               , ("num", JInt (-42))
               , ("arr", JArray [JInt 0, JInt 123, JArray []])
               , ("str", JString "a\"b\\c/d\be\ff\ng\rh\ti\x1bj\x1F600")
               ]
         in assertEq "strict JSON parse" (Right expected) (parseJsonStrict payload)

     , testPure "JSON parser rejects trailing commas in arrays and objects"
         (assertAll "trailing commas"
            [ assertBool "array trailing comma" $ case parseJsonStrict "[1, 2,]" of
                Left JsonTrailingComma {} -> True
                Left {}                   -> False
                Right {}                  -> False
            , assertBool "object trailing comma" $ case parseJsonStrict "{\"a\": 1,}" of
                Left JsonTrailingComma {} -> True
                Left {}                   -> False
                Right {}                  -> False
            ])

     , testPure "JSON parser rejects unescaped control chars, invalid escapes, lone surrogates, leading zeros & trailing tokens"
         (assertAll "strict JSON rejections"
            [ assertBool "unescaped newline" $ case parseJsonStrict "\"hello\nworld\"" of
                Left JsonUnescapedControlChar {} -> True
                Left {}                          -> False
                Right {}                         -> False
            , assertBool "unescaped NUL" $ case parseJsonStrict "\"a\x00b\"" of
                Left JsonUnescapedControlChar {} -> True
                Left {}                          -> False
                Right {}                         -> False
            , assertBool "invalid escape \\q" $ case parseJsonStrict "\"bad\\q\"" of
                Left JsonInvalidEscape {} -> True
                Left {}                   -> False
                Right {}                  -> False
            , assertBool "lone surrogate" $ case parseJsonStrict "\"\\uD800\"" of
                Left JsonLoneSurrogate {} -> True
                Left {}                   -> False
                Right {}                  -> False
            , assertBool "leading zero number" $ case parseJsonStrict "01" of
                Left JsonInvalidNumber {} -> True
                Left {}                   -> False
                Right {}                  -> False
            , assertBool "trailing tokens after object" $ case parseJsonStrict "{} []" of
                Left JsonTrailingContent {} -> True
                Left {}                     -> False
                Right {}                    -> False
            , assertBool "trailing tokens after literal" $ case parseJsonStrict "true false" of
                Left JsonTrailingContent {} -> True
                Left {}                     -> False
                Right {}                    -> False
            ])

     , testPure "renderReportsJson passes strict RFC-8259 parser for empty, single, multi-file & escaped control chars"
         (assertAll "renderReportsJson strict roundtrip"
            [ assertEq "empty reports JSON"
                (Right (reportsToJsonValue "0.1.0.0" []))
                (parseJsonStrict (renderReportsJson "0.1.0.0" []))
            , assertEq "single report JSON"
                (Right (reportsToJsonValue "0.1.0.0" [sampleRep]))
                (parseJsonStrict (renderReportsJson "0.1.0.0" [sampleRep]))
            , assertEq "multi-file reports JSON"
                (Right (reportsToJsonValue "0.1.0.0" [sampleRep, secondRep]))
                (parseJsonStrict (renderReportsJson "0.1.0.0" [sampleRep, secondRep]))
            , assertEq "escaped quotes/newlines/backslashes/controls JSON"
                (Right (reportsToJsonValue "0.1.0.0" [weirdRep]))
                (parseJsonStrict (renderReportsJson "0.1.0.0" [weirdRep]))
            ])

     , testPure "renderReportsSarif passes strict RFC-8259 parser for empty, single, multi-file & escaped control chars"
         (assertAll "renderReportsSarif strict roundtrip"
            [ assertEq "empty SARIF"
                (Right (reportsToSarifValue "0.1.0.0" []))
                (parseJsonStrict (renderReportsSarif "0.1.0.0" []))
            , assertEq "single SARIF"
                (Right (reportsToSarifValue "0.1.0.0" [sampleRep]))
                (parseJsonStrict (renderReportsSarif "0.1.0.0" [sampleRep]))
            , assertEq "multi-file SARIF"
                (Right (reportsToSarifValue "0.1.0.0" [sampleRep, secondRep]))
                (parseJsonStrict (renderReportsSarif "0.1.0.0" [sampleRep, secondRep]))
            , assertEq "escaped quotes/newlines/backslashes/controls SARIF"
                (Right (reportsToSarifValue "0.1.0.0" [weirdRep]))
                (parseJsonStrict (renderReportsSarif "0.1.0.0" [weirdRep]))
            ])

     , testPure "renderHarvestJson passes strict RFC-8259 parser for empty and escaped control-char entries"
         (assertAll "renderHarvestJson strict validation"
            [ assertEq "empty harvest JSON"
                (Right (JObject [("count", JInt 0), ("symbols", JArray [])]))
                (parseJsonStrict (renderHarvestJson []))
            , expectRight "weird harvest JSON"
                (\jv -> case jv of
                   JObject [("count", JInt 2), ("symbols", JArray [JObject s1, JObject s2])] ->
                     assertAll "harvest fields"
                       [ assertMember "escaped id" ("id", JString "Sym\"With\\Escapes\n\x07") s1
                       , assertMember "sort1" ("sort", JString "Endpoint") s1
                       , assertMember "second id" ("id", JString "SecondSym") s2
                       ]
                   JObject {} -> TestFail ("unexpected harvest JSON object shape: " <> T.pack (show jv))
                   JNull      -> TestFail "unexpected JNull"
                   JBool {}   -> TestFail "unexpected JBool"
                   JInt {}    -> TestFail "unexpected JInt"
                   JString {} -> TestFail "unexpected JString"
                   JArray {}  -> TestFail "unexpected JArray")
                (parseJsonStrict (renderHarvestJson weirdHarvestEntries))
            ])
     ]

-- =============================================================================
-- Span, Selector, Sort & TCL Negative Tests
-- =============================================================================

spanSortTclNegativeTests :: [TestCase]
spanSortTclNegativeTests =
  let validSpanA = Span "a.md" (Pos 1 1 0) (Pos 1 5 4)
      validSpanB = Span "b.md" (Pos 1 1 0) (Pos 1 3 2)
      botQ       = resolveNominalQualia "x" (OpenTerm "x") BotSort
      threadQ    = resolveNominalQualia "thread" (StdPrimitive "thread") Component
      threadRes  = justifySubjectTCL AnimSentient Nothing "thread" Component threadQ (OriginVerb "expect" "expects" validSpanA)
      telicOnlyQ = Qualia Component AnimTeleoAutomaton Nothing (Just "execute")
      telicRes   = justifySubjectTCL AnimSentient Nothing "worker" Component telicOnlyQ (OriginVerb "expect" "expects" validSpanA)
      mechMeasureOut =
        dischargeCoeffects
          (OpenCoeffects
            (emitObligation (NeedMeasureWitness (lookupGradableScale "fast" (TargetNominal "router")) "fast" validSpanA "router" validSpanA)
              <> emitWitness (WMechanistic LocusClauseEvent "by retrying" validSpanA)))
      quantMeasureOut =
        dischargeCoeffects
          (OpenCoeffects
            (emitObligation (NeedMeasureWitness (lookupGradableScale "fast" (TargetNominal "router")) "fast" validSpanA "router" validSpanA)
              <> emitWitness (WQuantitative (MeasureSpec dimTime ScaleRatio BoundExact) LocusClauseEvent "5ms" validSpanA)))
      mechEvalOut =
        dischargeCoeffects
          (OpenCoeffects
            (emitObligation (NeedEvaluativeWitness (lookupEvaluativeRequirement "gracefully" TargetClauseEvent) "gracefully" validSpanA "routes" validSpanA)
              <> emitWitness (WMechanistic LocusClauseEvent "by retrying" validSpanA)))
  in [ testPure "Span negative tests: mkPos, mkSpan, mergeSpanChecked, parseLintSelector"
         (assertAll "Span & Selector"
            [ expectLeftEq "mkPos 0 1 0" (InvalidPosCoords 0 1 0) (mkPos 0 1 0)
            , expectLeftEq "mkPos 1 0 0" (InvalidPosCoords 1 0 0) (mkPos 1 0 0)
            , expectLeftEq "mkPos 1 1 (-1)" (InvalidPosCoords 1 1 (-1)) (mkPos 1 1 (-1))
            , expectLeftEq "mkSpan inverted"
                (InvertedSpan (Pos 2 5 20) (Pos 2 1 16))
                (mkSpan "a.md" (Pos 2 5 20) (Pos 2 1 16))
            , expectLeftEq "mergeSpanChecked cross-file"
                (CrossFileSpanMerge "a.md" "b.md")
                (mergeSpanChecked validSpanA validSpanB)
            , expectLeftEq "parseLintSelector empty" EmptyRuleSelector (parseLintSelector "")
            , expectLeftEq "parseLintSelector whitespace" EmptyRuleSelector (parseLintSelector "   ")
            , expectLeftEq "parseLintSelector E999" (UnknownRuleSelector "E999") (parseLintSelector "E999")
            ])

     , testPure "Sort negative tests: mkSymbolId, parseOntoSort, checkSelection"
         (assertAll "Sort"
            [ expectLeftEq "mkSymbolId empty" EmptySymbolId (mkSymbolId "")
            , expectLeftEq "mkSymbolId blank" BlankSymbolId (mkSymbolId "   ")
            , assertEq "mkSymbolId trims" (Right (SymbolId "HttpRouter")) (mkSymbolId " HttpRouter ")
            , expectLeftEq "parseOntoSort Widget" (UnknownSortName "Widget") (parseOntoSort "Widget")
            , assertEq "checkSelection Container Endpoint"
                (SortClash Container Endpoint)
                (checkSelection Container Endpoint)
            , assertEq "checkSelection Container BotSort"
                (SortClash Container BotSort)
                (checkSelection Container BotSort)
            ])

     , testPure "TCL negative tests: BotSort animacy & telic-only Q_T explanation"
         (assertAll "TCL"
            [ assertEq "BotSort qAnimacy" AnimInanimatePassive (qAnimacy botQ)
            , case threadRes of
                TclSubjViolation Diagnostic { diagExplanation } ->
                  assertBool "thread Q_T note" ("Q_T = `execute`" `T.isInfixOf` diagExplanation)
                TclSubjTrivial               -> TestFail "expected TclSubjViolation, got TclSubjTrivial"
                TclSubjSatisfied             -> TestFail "expected TclSubjViolation, got TclSubjSatisfied"
                TclSubjLockHoldCoComposition -> TestFail "expected TclSubjViolation, got TclSubjLockHoldCoComposition"
            , case telicRes of
                TclSubjViolation Diagnostic { diagExplanation } ->
                  assertBool "telic-only Q_T note" ("Q_T = `execute`" `T.isInfixOf` diagExplanation)
                TclSubjTrivial               -> TestFail "expected TclSubjViolation, got TclSubjTrivial"
                TclSubjSatisfied             -> TestFail "expected TclSubjViolation, got TclSubjSatisfied"
                TclSubjLockHoldCoComposition -> TestFail "expected TclSubjViolation, got TclSubjLockHoldCoComposition"
            ])

     , testPure "Coeffects: NeedMeasureWitness stays undischarged under MechanisticOnly witness"
         (assertAll "dischargeCoeffects"
            [ case mechMeasureOut of
                DischargedCoeffects [Diagnostic { diagCode = E304_UnmeasuredGradable }] -> TestPass
                DischargedCoeffects otherDiags ->
                  TestFail ("expected [E304_UnmeasuredGradable], got " <> T.pack (show (map diagCode otherDiags)))
            , case quantMeasureOut of
                DischargedCoeffects [] -> TestPass
                DischargedCoeffects otherDiags ->
                  TestFail ("expected [], got " <> T.pack (show (map diagCode otherDiags)))
            , case mechEvalOut of
                DischargedCoeffects [] -> TestPass
                DischargedCoeffects otherDiags ->
                  TestFail ("expected [], got " <> T.pack (show (map diagCode otherDiags)))
            ])
     ]

-- =============================================================================
-- Config, TOML & Discovery Negative Tests
-- =============================================================================

expectConfigReason :: Text -> ConfigErrorReason -> Text -> TestResult
expectConfigReason label expectedReason tomlTxt =
  case parseStrictConfig "bad.toml" tomlTxt of
    Left ConfigParseError { cpeReason } -> assertEq label expectedReason cpeReason
    Right cfg -> TestFail (label <> ": expected Left ConfigParseError, got Right " <> T.pack (show cfg))

configAndTomlNegativeTests :: [TestCase]
configAndTomlNegativeTests =
  [ testPure "TOML parser surfaces all 19 exact ConfigErrorReason constructors"
      (assertAll "all ConfigErrorReason cases"
         [ expectConfigReason "ErrUnknownSection"
             (ErrUnknownSection "bogus")
             "[bogus]\na = \"b\""
         , expectConfigReason "ErrMalformedSectionHeader"
             ErrMalformedSectionHeader
             "[terms\na = \"b\""
         , expectConfigReason "ErrUnterminatedArray"
             (ErrUnterminatedArray "deny_terms = [\"a\"")
             "[lexicon]\ndeny_terms = [\"a\""
         , expectConfigReason "ErrUnterminatedQuote"
             ErrUnterminatedQuote
             "[terms]\nfoo = \"bar"
         , expectConfigReason "ErrMissingEquals"
             (ErrMissingEquals "foo")
             "[terms]\nfoo"
         , expectConfigReason "ErrEmptyKey"
             ErrEmptyKey
             "[terms]\n\"\" = \"Component\""
         , expectConfigReason "ErrEmptyValue"
             (ErrEmptyValue "foo")
             "[terms]\nfoo ="
         , expectConfigReason "ErrUnknownKey SecLexicon"
             (ErrUnknownKey SecLexicon "bogus_key")
             "[lexicon]\nbogus_key = [\"x\"]"
         , expectConfigReason "ErrUnknownKey SecThresholds"
             (ErrUnknownKey SecThresholds "bogus")
             "[thresholds]\nbogus = 1"
         , expectConfigReason "ErrInvalidBool"
             (ErrInvalidBool "\"yes\"")
             "[rules]\ndeny_warnings = \"yes\""
         , expectConfigReason "ErrInvalidInt"
             (ErrInvalidInt "\"abc\"")
             "[thresholds]\nmlf_max_islands = \"abc\""
         , expectConfigReason "ErrInvalidDouble"
             (ErrInvalidDouble "\"nan_text\"")
             "[thresholds]\njaccard_overlap = \"nan_text\""
         , expectConfigReason "ErrOutOfRange mlf_max_islands"
             (ErrOutOfRange "mlf_max_islands" "must be >= 1")
             "[thresholds]\nmlf_max_islands = 0"
         , expectConfigReason "ErrOutOfRange mlf_min_code_pct"
             (ErrOutOfRange "mlf_min_code_pct" "must be between 0 and 100")
             "[thresholds]\nmlf_min_code_pct = 101"
         , expectConfigReason "ErrOutOfRange jaccard_overlap"
             (ErrOutOfRange "jaccard_overlap" "must be in [0.0, 1.0]")
             "[thresholds]\njaccard_overlap = 1.5"
         , expectConfigReason "ErrExpectedString"
             (ErrExpectedString "123")
             "[terms]\nfoo = 123"
         , expectConfigReason "ErrExpectedArray"
             (ErrExpectedArray "\"magic\"")
             "[lexicon]\ndeny_terms = \"magic\""
         , expectConfigReason "ErrMalformedIdiom singleword"
             (ErrMalformedIdiom "singleword")
             "[lexicon]\nallow_idioms = [\"singleword\"]"
         , expectConfigReason "ErrMalformedIdiom 3 words"
             (ErrMalformedIdiom "three word idiom")
             "[lexicon]\nallow_idioms = [\"three word idiom\"]"
         , expectConfigReason "ErrLintSelector"
             (ErrLintSelector (UnknownRuleSelector "E999"))
             "[rules]\nE999 = \"allow\""
         , expectConfigReason "ErrLintLevel"
             (ErrLintLevel (UnknownLintLevel "bogus"))
             "[rules]\nE201 = \"bogus\""
         , expectConfigReason "ErrRuleProfile"
             (ErrRuleProfile (UnknownRuleProfile "ultra"))
             "[rules]\nprofile = \"ultra\""
         , expectConfigReason "ErrUnknownSort"
             (ErrUnknownSort (UnknownSortName "NotASort"))
             "[terms]\nGateway = \"NotASort\""
         ])

  , testIO "discoverTargetFiles returns Left (MissingTargetPath ...) for nonexistent path" $ do
      res <- discoverTargetFiles defaultFilePolicy False ["/nonexistent/strict/path.md"]
      pure (expectLeftEq "missing target path" (MissingTargetPath "/nonexistent/strict/path.md") res)
  ]

-- =============================================================================
-- Harvester, Render & Explain Negative Tests
-- =============================================================================

harvesterRenderExplainNegativeTests :: [TestCase]
harvesterRenderExplainNegativeTests =
  [ testIO "discoverProjectContext returns ExplicitRepoNotFound for nonexistent --repo" $ do
      res <- discoverProjectContext (Just "/nonexistent/strict/repo") Nothing "."
      pure (expectLeftEq "ExplicitRepoNotFound" (ExplicitRepoNotFound "/nonexistent/strict/repo") res)

  , testIO "discoverProjectContext returns ExplicitConfigNotFound for nonexistent --config" $ do
      res <- discoverProjectContext Nothing (Just "/nonexistent/strict/toml") "."
      pure (expectLeftEq "ExplicitConfigNotFound" (ExplicitConfigNotFound "/nonexistent/strict/toml") res)

  , testPure "parseGlossaryToml rejects invalid sort names with ConfigParseError" $
      case parseGlossaryToml "bad.toml" "[terms]\nX = \"InvalidSort\"" of
        Left ConfigParseError { cpeReason = ErrUnknownSort (UnknownSortName "InvalidSort") } -> TestPass
        Left otherErr -> TestFail ("expected ErrUnknownSort, got " <> T.pack (show otherErr))
        Right entries -> TestFail ("expected Left, got Right " <> T.pack (show entries))

  , testPure "stripSourceComments LangHaskell strips nested block & line comments while preserving string literals" $
      let src = T.unlines
            [ "data X = X {- outer {- inner -} -}"
            , "url = \"https://example.com -- safe\" -- trailing comment"
            ]
          stripped = stripSourceComments LangHaskell src
      in assertAll "Haskell comment stripping"
           [ assertBool "preserves declaration" ("data X = X" `T.isInfixOf` stripped)
           , assertBool "strips outer block" (not ("outer" `T.isInfixOf` stripped))
           , assertBool "strips inner block" (not ("inner" `T.isInfixOf` stripped))
           , assertBool "preserves string literal" ("\"https://example.com -- safe\"" `T.isInfixOf` stripped)
           , assertBool "strips trailing line comment" (not ("trailing comment" `T.isInfixOf` stripped))
           ]

  , testPure "extractDecls '.hs' ignores JS/C keywords ('export struct Fake = 1')"
      (assertEq "no JS/C keyword leaks in .hs" [] (extractDecls ".hs" "export struct Fake = 1"))

  , testPure "parseOutputFormat & renderRuleExplanation negative cases"
      (assertAll "Render & Explain negative"
         [ expectLeftEq "parseOutputFormat yaml" (UnknownOutputFormat "yaml") (parseOutputFormat "yaml")
         , expectLeftEq "renderRuleExplanation empty" EmptyRuleSelector (renderRuleExplanation "")
         , expectLeftEq "renderRuleExplanation E999" (UnknownRuleSelector "E999") (renderRuleExplanation "E999")
         ])
  ]

-- =============================================================================
-- Syntax, Lexicon & Parsers Negative Tests
-- =============================================================================

syntaxAndParserNegativeTests :: [TestCase]
syntaxAndParserNegativeTests =
  let dummySp = dummySpan "frag.md"
      junkToks = Token "," "," TokProse False dummySp :| [Token "," "," TokProse False dummySp]
      npToks   = Token "The" "the" TokProse False dummySp :| [Token "router" "router" TokProse False dummySp]
      chartJunkOut = parseSentenceChartNF mockRepoSymbols True junkToks
      chartNpOut   = parseSentenceChartNF mockRepoSymbols True npToks
      srJunkOut    = parseSentenceShiftReduce mockRepoSymbols beamWidth16 junkToks
      srNpOut      = parseSentenceShiftReduce mockRepoSymbols beamWidth16 npToks
      rawNewlineComplexitySeg =
        [ ProseSegment
            { psegKind   = SegParagraph
            , psegSpan   = dummySp
            , psegPieces =
                [ ProsePiece
                    { ppSpan    = dummySp
                    , ppKind    = ProseText
                    , ppFocused = False
                    , ppText    = "Runs in O(n\n`HttpRouter` handles requests."
                    }
                ]
            }
        ]
      unterminatedOComplexity = "## S\n`HttpRouter` runs in O(n"
      unclosedParenDoc = "## S\n`HttpRouter` (opens parens."
      backtickedPunctDoc = "## S\n`HttpRouter` handles `(` and `.` cleanly."
      multiDotFileDoc = "## Configuration\nEdit `my.config.toml` directly."
      k8sEvalDoc = "## Routing\n`HttpRouter` gracefully routes `k8s`."
      routeEvalDoc = "## Routing\n`HttpRouter` gracefully routes /v1/users."
      asymptoticEvalDoc = "## Routing\n`HttpRouter` gracefully validates requests in O(n)."
      condWithErrAndO1 = "## Validation\nIf you pass an invalid key, `HttpRouter` fails with `ErrNotFound` in O(1)."
      condWithO1Only = "## Validation\nIf you pass an invalid key, `HttpRouter` fails in O(1)."
      simpleO1FaultSent = "HttpRouter fails in O(1)."
  in [ testPure "mkBeamWidth rejects 0 and negative values"
         (assertAll "mkBeamWidth"
            [ expectLeftEq "beamWidth 0" (NonPositiveBeamWidth 0) (mkBeamWidth 0)
            , expectLeftEq "beamWidth -3" (NonPositiveBeamWidth (-3)) (mkBeamWidth (-3))
            , assertEq "beamWidth 8" (Right (BeamWidth 8)) (mkBeamWidth 8)
            ])

     , testPure "parseSentenceChartNF & parseSentenceShiftReduce handle unparseable fragments without crashing"
         (assertAll "safe fragment handling"
            [ assertEq "ChartNF punctuation junk" ParseFailedNoFragment (poStatus chartJunkOut)
            , assertEq "ChartNF junk LF" Nothing (poPrimaryLF chartJunkOut)
            , case poStatus chartNpOut of
                ParseRecovered {}     -> TestPass
                ParseFailedNoFragment -> TestPass
                ParseUnique {}        -> TestFail "expected ParseRecovered or ParseFailedNoFragment for bare NP"
                ParseAmbiguous {}     -> TestFail "expected ParseRecovered or ParseFailedNoFragment for bare NP"
            , case sroStatus srJunkOut of
                SRNoParse {} -> TestPass
                SRParsed {}  -> TestFail "expected SRNoParse for punctuation junk"
            , assertEq "SR junk LF" Nothing (sroPrimaryLF srJunkOut)
            , case sroStatus srNpOut of
                SRNoParse {} -> TestPass
                SRParsed {}  -> TestFail "expected SRNoParse for bare NP"
            ])

     , testPure "tokenizeSentences handles unterminated O(n across newline, unclosed '(', and backticked '(' / '.'"
         (assertAll "tokenizer edge cases"
            [ assertEq "unterminated O(n across newline" 1 (length (tokenizeProseSegments rawNewlineComplexitySeg))
            , expectRight "unterminated O(n at EOF"
                (assertEq "1 sentence" 1 . length)
                (tokenizeSentences "o.md" 1 unterminatedOComplexity)
            , expectRight "unclosed '('"
                (assertEq "1 sentence" 1 . length)
                (tokenizeSentences "p.md" 1 unclosedParenDoc)
            , expectRight "backticked '(' and '.'"
                (assertEq "does not split prematurely" 1 . length)
                (tokenizeSentences "bp.md" 1 backtickedPunctDoc)
            ])

     , testPure "Multi-dot filename `my.config.toml` emits zero false E101"
         (assertNotMember "no E101" E101_QuotationalAbuse (lintCodes multiDotFileDoc))

     , testPure "`k8s` and `/v1/users` cannot forge WQuantitative witness (E303 fires on both)"
         (assertAll "anti-witness forging"
            [ assertMember "E303 on k8s" E303_UnwitnessedEvaluative (lintCodes k8sEvalDoc)
            , assertMember "E303 on /v1/users" E303_UnwitnessedEvaluative (lintCodes routeEvalDoc)
            ])

     , testPure "WAsymptotic O(n)/O(1) and EvidentialQuant upgrade vpIsSpecific and discharge E303/E401"
         (assertAll "asymptotic & EvidentialQuant"
            [ assertNotMember "E303 discharged by in O(n)" E303_UnwitnessedEvaluative (lintCodes asymptoticEvalDoc)
            , assertNotMember "E401 absent with ErrNotFound in O(1)" E401_VacuousConditional (lintCodes condWithErrAndO1)
            , assertNotMember "E303 absent with ErrNotFound in O(1)" E303_UnwitnessedEvaluative (lintCodes condWithErrAndO1)
            , assertNotMember "E401 discharged by in O(1) alone" E401_VacuousConditional (lintCodes condWithO1Only)
            , expectRight "tokenize simpleO1FaultSent"
                (\case
                   [] -> TestFail "empty sentence list"
                   (sent : _more) -> case poPrimaryLF (parseSentenceChartNF mockRepoSymbols False sent) of
                     Nothing -> TestFail "expected parse for 'HttpRouter fails in O(1).'"
                     Just lf ->
                       let clauses = NE.toList (sentenceClauses lf)
                       in assertAll "vpIsSpecific & WAsymptotic"
                            [ assertBool "InfoSpecificFault"
                                (any (\c -> case clfInfo c of
                                        InfoSpecificFault {}    -> True
                                        InfoAssertion {}        -> False
                                        InfoPrecondViolation {} -> False
                                        InfoGenericFault {}     -> False
                                        InfoExistentialIntro {} -> False
                                        InfoAliasDefinition {}  -> False)
                                     clauses)
                            , assertBool "QuantitativeCapable witness"
                                (any (\c -> case classifyWitnesses (bagWitnesses (clfEffects c)) of
                                        QuantitativeCapable {} -> True
                                        NoWitness              -> False
                                        MechanisticOnly {}     -> False)
                                     clauses)
                            ])
                (tokenizeSentences "o1.md" 1 simpleO1FaultSent)
            ])
     ]

-- =============================================================================
-- Discourse, Pragmatics, Bug-Fix Regressions & Complete LintCode Coverage
-- =============================================================================

discourseAndAllLintCodeTests :: [TestCase]
discourseAndAllLintCodeTests =
  let partOnlyThisDoc = "## Routing\nI run. This fails."
      partOnlyItDoc   = "## Routing\nI run. It fails."
      consecUnresDoc  = "## Routing\nThis fails. This crashes."
      consecRep       = analyzeDocument defaultPipelineConfig mockRepoSymbols "unres.md" consecUnresDoc
      noThemeNegDoc   = "## Routing\n`HttpRouter` routes packets. `PayloadCodec` does not run."
      noThemeNegDiags = [ d | d <- lintDiags "neg.md" noThemeNegDoc, diagCode d == E404_UnlicensedNegation ]
      ifCondDoc       = "## Validation\nIf you enter the nonexistent name, there will be an error."
      ifCondDiags     = [ d | d <- lintDiags "cond.md" ifCondDoc, diagCode d == E401_VacuousConditional ]
      e202Doc         = "## Routing\nThe server `HttpRouter` routes packets. The router drops packets."
      e203Doc         = "## Routing\nThis ensures validity."
      e304Doc         = "## Routing\nThe fast router processes packets."
      e402PosDoc      = "## Routing\nThe validator validates inputs."
      e402NegModDoc   = "## Routing\nThe strict validator validates inputs."
      e402NegSymDoc   = "## Routing\nThe validator validates `RingBuffer`."
      e405Doc         = "## Routing\n`HttpRouter` validates payloads. `PayloadCodec` encodes tokens."
      e405RingDoc     = "## Routing\n`HttpRouter` validates payloads. `RingBuffer` allocates bytes."
      e406Doc         = "## Routing\n`HttpRouter` validates payloads. `PayloadCodec` encodes tokens. `UserEndpoint` rejects schemas."
      e502Doc = T.unlines
        [ "# Spec"
        , "## Alpha"
        , "`HttpRouter` routes payloads."
        , "`HttpRouter` validates requests."
        , "`PayloadCodec` encodes tokens."
        , "`PayloadCodec` decodes payloads."
        , "`RingBuffer` stores frames."
        , "`UserEndpoint` checks schemas."
        , "## Beta"
        , "## Gamma"
        ]
      e503Doc = T.unlines
        [ "## Overview"
        , "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi."
        ]
  in [ testPure "Participant-only frontier ('I run. This fails.' / 'I run. It fails.') fires E203_DanglingAnaphor"
         (assertAll "participant-only frontier"
            [ assertMember "This after I" E203_DanglingAnaphor (lintCodes partOnlyThisDoc)
            , assertMember "It after I" E203_DanglingAnaphor (lintCodes partOnlyItDoc)
            ])

     , testPure "Consecutive unresolved bare demonstratives yield TransNullCb, NOT TransContinue" $
         case frSections consecRep of
           [sec] ->
             let transitions = map stTransition (drTraces (saCentering sec))
             in assertEq "transitions" [TransInitial, TransNullCb] transitions
           otherSecs ->
             TestFail ("expected 1 section, got " <> T.pack (show (length otherSecs)))

     , testPure "E404_UnlicensedNegation with clfTheme == Nothing never emits literal 'theme \"\"'"
         (assertAll "no empty theme string"
            [ assertBool "E404 fires" (not (null noThemeNegDiags))
            , assertBool "no theme \"\""
                (all (\d -> not ("theme \"\"" `T.isInfixOf` diagExplanation d)) noThemeNegDiags)
            ])

     , testPure "E401 conditional patch replacement never double-prefixes 'If If '"
         (assertAll "no If If prefix"
            [ assertBool "E401 fires" (not (null ifCondDiags))
            , assertBool "no If If in patches"
                (all (all (\p -> not ("If If " `T.isPrefixOf` patchReplacement p)) . diagPatches) ifCondDiags)
            ])

     , testPure "E202_AliasCollision fires on distinct head nouns for the same SymbolId"
         (assertMember "E202 fires" E202_AliasCollision (lintCodes e202Doc))

     , testPure "E203_DanglingAnaphor fires at section start ('This ensures validity.')"
         (assertMember "E203 fires" E203_DanglingAnaphor (lintCodes e203Doc))

     , testPure "E304_UnmeasuredGradable fires on unmeasured 'The fast router processes packets.'"
         (assertMember "E304 fires" E304_UnmeasuredGradable (lintCodes e304Doc))

     , testPure "E402_PleonasticPredication fires on 'The validator validates inputs.' and avoids false positives"
         (assertAll "E402 positive & negative"
            [ assertMember "E402 fires" E402_PleonasticPredication (lintCodes e402PosDoc)
            , assertNotMember "E402 absent with synthetic modifier" E402_PleonasticPredication (lintCodes e402NegModDoc)
            , assertNotMember "E402 absent with grounded theme" E402_PleonasticPredication (lintCodes e402NegSymDoc)
            ])

     , testPure "E405_RoughShift fires on disjoint consecutive sentences without rhetorical connective"
         (assertAll "E405"
            [ assertMember "E405 on HttpRouter/PayloadCodec" E405_RoughShift (lintCodes e405Doc)
            , assertMember "E405 on HttpRouter/RingBuffer" E405_RoughShift (lintCodes e405RingDoc)
            ])

     , testPure "E406_EntityGridIncoherence fires on 3 unrelated consecutive sentences in one segment"
         (assertMember "E406 fires" E406_EntityGridIncoherence (lintCodes e406Doc))

     , testPure "E502_SiblingImbalance fires on skewed conceptual sibling assertion counts"
         (assertMember "E502 fires" E502_SiblingImbalance (lintCodes e502Doc))

     , testPure "E503_PropositionalDilution fires on >= 40 filler tokens with zero grounded assertions"
         (assertMember "E503 fires" E503_PropositionalDilution (lintCodes e503Doc))
     ]

-- =============================================================================
-- Veridical Trouser-Word, GL Co-Composition & VERUM Tests (E305)
-- =============================================================================

veridicalTclTests :: [TestCase]
veridicalTclTests =
  let realSymbolClauseDoc = "## Symbols\n`HttpRouter` resolves a real symbol in the code."
      realSymbolFragDoc   = "## Symbols\nA real symbol in the code."
      realChecksClauseDoc = "## Validation\n`HttpRouter` performs real checks."
      realChecksFragDoc   = "## Validation\nReal checks."
      realCheckDetFrag    = "## Validation\nA real check."
      broaderTrouserDoc   = T.unlines
        [ "## Validation"
        , "`HttpRouter` scans your actual repository."
        , "`PayloadCodec` emits a genuine error on authentic requests."
        , "`UserEndpoint` validates legitimate payloads and bona fide tokens."
        , "`RingBuffer` stores real-world packets."
        ]
      broaderVeridDiags =
        [ d
        | d <- lintDiags "verid.md" broaderTrouserDoc
        , diagCode d == E305_UnlicensedVeridical
        ]
      quantDoesNotDischargeReal = "## Validation\n`HttpRouter` performs real checks within 5ms."
      foilDoesNotDischargeEval  = "## Validation\nThe robust mock router drops packets."
      foilDoesNotDischargeGrad  = "## Validation\nThe fast mock router drops packets."
      glCoComposedDoc = T.unlines
        [ "## Semantics"
        , "`PayloadCodec` encodes real numbers and inspects the real part."
        , "`HttpRouter` dispatches packets in real time using the real-time parser."
        , "`UserEndpoint` binds actual parameters and actual arguments to the actual type."
        , "`RingBuffer` checks the real uid and real gid in real mode."
        ]
      foilSameClauseDoc = "## Testing\n`HttpRouter` replaces mock tokens with real tokens."
      foilUnlikeAdjDoc  = "## Testing\nUnlike a mock router, the real router validates requests."
      foilUnlikeNounDoc = "## Testing\nUnlike a mock, the real router validates requests."
      foilCoordDoc      = "## Testing\n`HttpRouter` uses a mock buffer, whereas `PayloadCodec` uses a real buffer."
      verumVpDoc        = "## Routing\n`HttpRouter` really validates requests."
      verumActuallyDoc  = "## Routing\n`HttpRouter` actually parses JSON."
      verumLiterallyDoc = "## Routing\n`HttpRouter` literally rejects malformed tokens."
      verumAdjIntDoc    = "## Routing\n`HttpRouter` is truly stateless."
      verumAttrIntDoc   = "## Routing\nThe genuinely deterministic router validates payloads."
      verumInitialDoc   = "## Routing\nActually, `HttpRouter` validates payloads."
      verumInitialFix   = applySafeFixes verumInitialDoc (lintDiags "init.md" verumInitialDoc)
      verumWithFoilDoc  = "## Routing\n`HttpRouter` really validates mock tokens."
      predRealNoFoilDoc = "## Routing\n`HttpRouter` is real."
      predRealDiags     = [ d | d <- lintDiags "pred.md" predRealNoFoilDoc, diagCode d == E305_UnlicensedVeridical ]
      predRealFixRes    = applySafeFixes predRealNoFoilDoc predRealDiags
      predRealFoilDoc   = "## Routing\nUnlike a mock router, `HttpRouter` is real."
      pottsRealBacktick = "## Routing\n`HttpRouter` `actually` performs `real` checks."
      pottsRealCodes    = lintCodes pottsRealBacktick
      legitRealTypeDoc  = "## Types\nThe `real` type and the `true` literal configure `PayloadCodec`."
      srRealRep =
        analyzeDocument
          (defaultPipelineConfig { pcParser = UseShiftReduce beamWidth16 })
          mockRepoSymbols
          "sr.md"
          realChecksClauseDoc
      attrRealDoc = "## Symbols\n`HttpRouter` collects the real symbols."
      attrRealFix = applySafeFixes attrRealDoc (lintDiags "attr.md" attrRealDoc)
  in [ testPure "E305 catches 'a real symbol in the code' and 'real checks' in both full clauses and fragments"
         (assertAll "E305 core real examples"
            [ assertMember "clause real symbol" E305_UnlicensedVeridical (lintCodes realSymbolClauseDoc)
            , assertMember "fragment A real symbol in the code" E305_UnlicensedVeridical (lintCodes realSymbolFragDoc)
            , assertMember "clause performs real checks" E305_UnlicensedVeridical (lintCodes realChecksClauseDoc)
            , assertMember "fragment Real checks" E305_UnlicensedVeridical (lintCodes realChecksFragDoc)
            , assertMember "fragment A real check" E305_UnlicensedVeridical (lintCodes realCheckDetFrag)
            , assertMember "ShiftReduce beam-16 parity" E305_UnlicensedVeridical (map diagCode (frDiagnostics srRealRep))
            ])

     , testPure "E305 catches broader trouser-word validity modifiers (actual, genuine, authentic, legitimate, bona fide, real-world)"
         (assertEq "6 E305 diagnostics across broader validity modifiers" 6 (length broaderVeridDiags))

     , testPure "Orthogonality of coeffect witnesses: quantitative bounds do not discharge E305, and mock foils do not discharge E303/E304"
         (assertAll "witness orthogonality"
            [ assertMember "5ms does not discharge real" E305_UnlicensedVeridical (lintCodes quantDoesNotDischargeReal)
            , assertMember "mock does not discharge robust (E303)" E303_UnwitnessedEvaluative (lintCodes foilDoesNotDischargeEval)
            , assertMember "mock does not discharge fast (E304)" E304_UnmeasuredGradable (lintCodes foilDoesNotDischargeGrad)
            ])

     , testPure "GL / TCL Co-Composition licenses real number, real part, real time, real-time, real uid/gid/mode, and actual parameter/argument/type"
         (assertNotMember "zero false E305 on GL co-composed terms" E305_UnlicensedVeridical (lintCodes glCoComposedDoc))

     , testPure "Austin-Partee-Del Pinal privative foils (mock, stub, virtual) license trouser-words across clause and coordination"
         (assertAll "privative foil licensing"
            [ assertNotMember "same-clause mock -> real" E305_UnlicensedVeridical (lintCodes foilSameClauseDoc)
            , assertNotMember "Unlike a mock router -> real router" E305_UnlicensedVeridical (lintCodes foilUnlikeAdjDoc)
            , assertNotMember "Unlike a mock (noun) -> real router" E305_UnlicensedVeridical (lintCodes foilUnlikeNounDoc)
            , assertNotMember "coordinated mock buffer -> real buffer" E305_UnlicensedVeridical (lintCodes foilCoordDoc)
            , assertNotMember "Unlike a mock router -> is real" E305_UnlicensedVeridical (lintCodes predRealFoilDoc)
            ])

     , testPure "Romero & Han VERUM adverbs (really, actually, truly, genuinely, literally) fire E305 and resist foil licensing"
         (assertAll "VERUM adverbs"
            [ assertMember "really validates" E305_UnlicensedVeridical (lintCodes verumVpDoc)
            , assertMember "actually parses" E305_UnlicensedVeridical (lintCodes verumActuallyDoc)
            , assertMember "literally rejects" E305_UnlicensedVeridical (lintCodes verumLiterallyDoc)
            , assertMember "is truly stateless" E305_UnlicensedVeridical (lintCodes verumAdjIntDoc)
            , assertNotMember "no E102 on is truly stateless" E102_StructuralAmbiguity (lintCodes verumAdjIntDoc)
            , assertMember "genuinely deterministic" E305_UnlicensedVeridical (lintCodes verumAttrIntDoc)
            , assertMember "Actually, S" E305_UnlicensedVeridical (lintCodes verumInitialDoc)
            , assertMember "really NOT licensed by mock foil" E305_UnlicensedVeridical (lintCodes verumWithFoilDoc)
            ])

     , testPure "Auto-fix safely elides attributive and clausal veridicals while keeping predicative 'is real' placeholder-safe"
         (assertAll "E305 auto-fix safety"
            [ assertEq "elide attributive real" "## Symbols\n`HttpRouter` collects the symbols." (frFixedText attrRealFix)
            , assertEq "elide sentence-initial Actually," "## Routing\n`HttpRouter` validates payloads." (frFixedText verumInitialFix)
            , assertMember "predicative is real fires E305" E305_UnlicensedVeridical (map diagCode predRealDiags)
            , assertEq "predicative is real untouched by safe auto-fix" predRealNoFoilDoc (frFixedText predRealFixRes)
            , assertEq "predicative skipped count" 1 (frSkippedCount predRealFixRes)
            ])

     , testPure "Potts 2D unwrapping catches backtick-laundered `actually` and `real` (E101 + E305) while permitting `real` type"
         (assertAll "Potts 2D + E305"
            [ assertMember "E101 on backticked real/actually" E101_QuotationalAbuse pottsRealCodes
            , assertMember "E305 after 2D unwrap" E305_UnlicensedVeridical pottsRealCodes
            , assertNotMember "no E101 on the `real` type" E101_QuotationalAbuse (lintCodes legitRealTypeDoc)
            , assertNotMember "no E305 on the `real` type" E305_UnlicensedVeridical (lintCodes legitRealTypeDoc)
            ])

     , testPure "strict.toml [lexicon] allow_idioms, allow_modifiers, and deny_veridicals customize E305" $
         let customToml = T.unlines
               [ "[lexicon]"
               , "allow_idioms = [\"real dom\"]"
               , "allow_modifiers = [\"genuine\"]"
               , "deny_veridicals = [\"definitely\"]"
               ]
         in expectRight "parseStrictConfig custom veridical toml"
              (\cfg ->
                let runDoc txt = map diagCode (frDiagnostics (lintWithConfig cfg mockRepoSymbols txt))
                in assertAll "custom lexicon E305"
                     [ assertNotMember "allow_idioms real dom" E305_UnlicensedVeridical
                         (runDoc "## UI\n`HttpRouter` updates the real dom.")
                     , assertNotMember "allow_modifiers genuine" E305_UnlicensedVeridical
                         (runDoc "## UI\n`HttpRouter` parses genuine payloads.")
                     , assertMember "deny_veridicals definitely" E305_UnlicensedVeridical
                         (runDoc "## UI\n`HttpRouter` definitely validates payloads.")
                     ])
              (parseStrictConfig "custom.toml" customToml)

     , testIO "End-to-end self-check on STRICT's own README.md yields 0 diagnostics" $ do
         ctxRes <- discoverProjectContext (Just ".") (Just "strict.toml") "README.md"
         readmeTxt <- TE.decodeUtf8With lenientDecode <$> BS.readFile "README.md"
         case ctxRes of
           Left harvErr ->
             pure (TestFail ("discoverProjectContext on repo root failed: " <> renderHarvesterError harvErr))
           Right ProjectContext { pcConfig, pcSymbols } -> do
             let readmeRep = analyzeDocument (defaultPipelineConfig { pcStrictConfig = pcConfig }) pcSymbols "README.md" readmeTxt
                 diags     = frDiagnostics readmeRep
             case diags of
               [] -> pure TestPass
               (firstDiag : moreDiags) -> do
                 TIO.putStrLn "  [DEBUG] README.md diagnostics:"
                 TIO.putStrLn (renderDiagnostics (defaultRenderOptions { roUseColor = False }) readmeTxt (firstDiag : moreDiags))
                 pure (TestFail ("expected 0 diagnostics on README.md, got " <> T.pack (show (map diagCode diags))))
     ]

-- =============================================================================
-- Directives, Auto-Fix & CLI Negative Tests
-- =============================================================================

directivesAutoFixAndCliTests :: [TestCase]
directivesAutoFixAndCliTests =
  let badSelDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable E999 -->"
        , "`HttpRouter` receives incoming requests."
        ]
      badSelDiags = lintDiags "badsel.md" badSelDoc
      partialEnableDoc = T.unlines
        [ "## Routing"
        , "<!-- strict-disable E201, E303 -->"
        , "The robust gateway receives requests."
        , "<!-- strict-enable E201 -->"
        , "The robust gateway rejects requests."
        ]
      partialDiags = lintDiags "partial.md" partialEnableDoc
      sp = Span "dir.md" (Pos 2 1 10) (Pos 2 25 34)
      unmatchedEnableRes =
        applyInlineDirectivesDetailed
          defaultRulePolicy
          [SuppressionDirective DirEnableBlock ["E201"] 2 sp]
          []
      invalidDirDetailRes =
        applyInlineDirectivesDetailed
          defaultRulePolicy
          [SuppressionDirective DirDisableBlock ["E999"] 2 sp]
          []
      mkDiag :: [EditPatch] -> Diagnostic
      mkDiag ps = Diagnostic
        { diagCode        = E303_UnwitnessedEvaluative
        , diagSeverity    = SevError
        , diagSpan        = sp
        , diagHeadline    = "test"
        , diagExplanation = "test"
        , diagAlgorithm   = "test"
        , diagPatches     = ps
        }
      mkPatch :: Int -> Int -> Text -> PatchApplicability -> EditPatch
      mkPatch sOff eOff rep app = EditPatch
        { patchSummary       = "patch"
        , patchTargetSpan    = Span "fix.md" (Pos 1 (sOff + 1) sOff) (Pos 1 (eOff + 1) eOff)
        , patchReplacement   = rep
        , patchApplicability = app
        }
      doc5 = "hello"
      noPatchDiag      = mkDiag []
      placeholderDiag  = mkDiag [mkPatch 0 2 "hi" PatchPlaceholder]
      negStartPatch    = mkPatch (-1) 2 "hi" PatchSafe
      invertedPatch    = mkPatch 4 1 "hi" PatchSafe
      emptySpanPatch   = mkPatch 2 2 "hi" PatchSafe
      oobPatch         = mkPatch 1 99 "hi" PatchSafe
      overlapDiagA     = mkDiag [mkPatch 0 3 "XYZ" PatchSafe]
      overlapDiagB     = mkDiag [mkPatch 2 5 "UVW" PatchSafe]
      touchingDoc      = "a b c"
      touchingLeftDiag = mkDiag [mkPatch 0 1 "x" PatchSafe]
      touchingDelDiag  = mkDiag [mkPatch 2 3 "" PatchSafe]
      touchingRes      = applySafeFixes touchingDoc [touchingLeftDiag, touchingDelDiag]
      adjDelDoc        = "a b c"
      adjDelLeft       = mkDiag [mkPatch 0 1 "" PatchSafe]
      adjDelRight      = mkDiag [mkPatch 2 3 "" PatchSafe]
      adjDelRes        = applySafeFixes adjDelDoc [adjDelLeft, adjDelRight]
  in [ testPure "Inline directives: invalid selector emits warning + DirInvalidSelector; unmatched enable emits DirUnmatchedEnable"
         (assertAll "inline directive edge cases"
            [ assertBool "bad selector warning in analyzeDocument"
                (any (\d -> diagSeverity d == SevWarning && "Unknown rule selector" `T.isInfixOf` diagExplanation d) badSelDiags)
            , assertMember "DirInvalidSelector" (DirInvalidSelector sp (UnknownRuleSelector "E999")) (derIssues invalidDirDetailRes)
            , assertMember "DirUnmatchedEnable"
                (DirUnmatchedEnable (SuppressionDirective DirEnableBlock ["E201"] 2 sp))
                (derIssues unmatchedEnableRes)
            ])

     , testPure "Partial <!-- strict-enable E201 --> after <!-- strict-disable E201, E303 --> keeps E303 suppressed"
         (assertAll "partial strict-enable"
            [ assertBool "E201 active on line 5"
                (any (\d -> diagCode d == E201_UnboundMetaphor && posLine (spanStart (diagSpan d)) == 5) partialDiags)
            , assertBool "E303 stays suppressed on line 5"
                (all (\d -> diagCode d /= E303_UnwitnessedEvaluative) partialDiags)
            ])

     , testPure "applySafeFixes negative tests: SkipNoPatches, SkipPlaceholderOnly, SkipInvalidSpan, SkipOverlapsApplied"
         (assertAll "applySafeFixes skip reasons"
            [ assertEq "SkipNoPatches"
                [(noPatchDiag, SkipNoPatches)]
                (frSkipped (applySafeFixes doc5 [noPatchDiag]))
            , assertEq "SkipPlaceholderOnly"
                [(placeholderDiag, SkipPlaceholderOnly (mkPatch 0 2 "hi" PatchPlaceholder :| []))]
                (frSkipped (applySafeFixes doc5 [placeholderDiag]))
            , assertEq "NegativeStartOffset"
                [(mkDiag [negStartPatch], SkipInvalidSpan negStartPatch (NegativeStartOffset (-1)))]
                (frSkipped (applySafeFixes doc5 [mkDiag [negStartPatch]]))
            , assertEq "InvertedSpanOffsets"
                [(mkDiag [invertedPatch], SkipInvalidSpan invertedPatch (InvertedSpanOffsets 4 1))]
                (frSkipped (applySafeFixes doc5 [mkDiag [invertedPatch]]))
            , assertEq "EmptyEditSpan"
                [(mkDiag [emptySpanPatch], SkipInvalidSpan emptySpanPatch (EmptyEditSpan 2))]
                (frSkipped (applySafeFixes doc5 [mkDiag [emptySpanPatch]]))
            , assertEq "OutOfBoundsEndOffset"
                [(mkDiag [oobPatch], SkipInvalidSpan oobPatch (OutOfBoundsEndOffset 99 5))]
                (frSkipped (applySafeFixes doc5 [mkDiag [oobPatch]]))
            , let ovRes = applySafeFixes doc5 [overlapDiagA, overlapDiagB]
              in assertAll "SkipOverlapsApplied"
                   [ assertEq "applied count 1" 1 (frAppliedCount ovRes)
                   , assertEq "skipped overlap"
                       [(overlapDiagB, SkipOverlapsApplied (mkPatch 2 5 "UVW" PatchSafe) (mkPatch 0 3 "XYZ" PatchSafe))]
                       (frSkipped ovRes)
                   ]
            ])

     , testPure "applySafeFixes touching deletion edits do not corrupt adjacent left edit"
         (assertAll "touching deletion safety"
            [ assertEq "applied count 2" 2 (frAppliedCount touchingRes)
            , assertEq "clean left replacement + normalized right deletion" "x c" (frFixedText touchingRes)
            , assertEq "overlapping normalized adjacent deletions skip cleanly" 1 (frAppliedCount adjDelRes)
            , assertEq "clean single deletion result" "b c" (frFixedText adjDelRes)
            ])

     , testPure "Strict.CLI.parseCliArgs & mergeCliConfig comprehensive positive and negative tests"
         (assertAll "CLI parser & merger"
            [ assertEq "--help" (Right ActionHelp) (parseCliArgs ["--help"])
            , assertEq "--version" (Right ActionVersion) (parseCliArgs ["--version"])
            , expectLeftEq "--bogus" (UnknownOption "--bogus") (parseCliArgs ["--bogus"])
            , expectLeftEq "--repo missing" (MissingOptionValue "--repo") (parseCliArgs ["--repo"])
            , expectLeftEq "--repo --format" (UnexpectedFlagAsValue "--repo" "--format")
                (parseCliArgs ["--repo", "--format", "json", "doc.md"])
            , expectLeftEq "--parser bogus" (InvalidOptionValue "--parser" "bogus")
                (parseCliArgs ["--parser", "bogus", "doc.md"])
            , expectLeftEq "--format yaml" (UnknownFormatOption (UnknownOutputFormat "yaml"))
                (parseCliArgs ["--format", "yaml", "doc.md"])
            , expectLeftEq "--profile ultra" (UnknownProfileOption (UnknownRuleProfile "ultra"))
                (parseCliArgs ["--profile", "ultra", "doc.md"])
            , expectLeftEq "--stdin doc.md" (ConflictingInputModes "doc.md")
                (parseCliArgs ["--stdin", "doc.md"])
            , case parseCliArgs ["check", "compare", "foo.md"] of
                Right (ActionRun args) ->
                  assertAll "check compare foo.md"
                    [ assertEq "cmd is CmdCheck" CmdCheck (cliCmd args)
                    , assertEq "inputs include compare" (InputFiles ["compare", "foo.md"]) (cliInput args)
                    ]
                Right ActionHelp    -> TestFail "expected ActionRun, got ActionHelp"
                Right ActionVersion -> TestFail "expected ActionRun, got ActionVersion"
                Left err            -> TestFail ("expected ActionRun, got Left " <> T.pack (show err))
            , case parseCliArgs ["check", "--", "-weird.md"] of
                Right (ActionRun args) ->
                  assertAll "check -- -weird.md"
                    [ assertEq "cmd is CmdCheck" CmdCheck (cliCmd args)
                    , assertEq "dash filename preserved" (InputFiles ["-weird.md"]) (cliInput args)
                    ]
                Right ActionHelp    -> TestFail "expected ActionRun, got ActionHelp"
                Right ActionVersion -> TestFail "expected ActionRun, got ActionVersion"
                Left err            -> TestFail ("expected ActionRun, got Left " <> T.pack (show err))
            , expectLeftEq "mergeCliConfig invalid selector E999"
                (UnknownRuleSelector "E999")
                (mergeCliConfig (defaultCLI { cliSelectSelectors = ["E999"] }) defaultStrictConfig)
            ])
     , testPure "Strict.CLI.renderVersionBanner renders red ASCII art, inverted italic expansion, and version"
         (let ver = makeVersion [0, 9, 17]
              colored = renderVersionBanner defaultRenderOptions ver
              plain = renderVersionBanner (defaultRenderOptions { roUseColor = False }) ver
          in assertAll "renderVersionBanner"
               [ assertBool "colored banner has red ANSI logo" ("\ESC[31m" `T.isInfixOf` colored)
               , assertBool "colored banner keeps initials upright and italicizes remainder"
                   ("S\ESC[3myntactic \ESC[0mT\ESC[3mype-checker" `T.isInfixOf` colored)
               , assertBool "colored banner omits markdown bold" (not ("**" `T.isInfixOf` colored))
               , assertBool "colored banner ends with version line" ("\nversion 0.9.17\n" `T.isSuffixOf` colored)
               , assertBool "plain banner has no ANSI escapes" (not ("\ESC[" `T.isInfixOf` plain))
               , assertBool "plain banner includes attribution" ("by @Somme4096" `T.isInfixOf` plain)
               , assertBool "plain banner includes clean expansion and version"
                   ("Syntactic Type-checker for Relational Inference, Collocation, and Terminology\nversion 0.9.17\n" `T.isSuffixOf` plain)
               ])
     ]

-- =============================================================================
-- Scale Structure, Dimension Algebra & Witness Soundness Tests
-- =============================================================================

scaleAndDimensionWitnessTests :: [TestCase]
scaleAndDimensionWitnessTests =
  let validSp = Span "scale.md" (Pos 1 1 0) (Pos 1 5 4)
      kmFastLinterDoc = "## Linting\nA 12km fast linter checks files."
      fastBytesDoc = "## Routing\nThe fast linter allocates 64 bytes."
      compactMsDoc = "## Routing\nThe compact router runs within 5ms."
      gracefulKmDoc = "## Routing\n`HttpRouter` gracefully rejects payloads within 12km."
      gracefulWithKmDoc = "## Routing\n`HttpRouter` gracefully rejects payloads with 12km."
      resilientBytesDoc = "## Routing\nThe resilient router allocates 64 bytes."
      fast404Doc = "## Routing\nThe fast router returns 404."
      cond404Doc = "## Validation\nIf you enter a nonexistent name, `HttpRouter` returns 404."
      fastGt10sDoc = "## Routing\nThe fast router processes packets in > 10s."
      fastExpDoc = "## Routing\nThe fast router processes packets in O(2^n)."
      throughputLtDoc = "## Routing\nThe high-throughput router handles < 2 rps."
      gracefulWithinGtDoc = "## Routing\n`HttpRouter` gracefully rejects payloads within > 10s."
      fastTimeoutObjDoc = "## Routing\nThe fast linter parses 5ms timeouts."
      compactPayloadObjDoc = "## Routing\nThe compact parser reads 4MB payloads."
      fastInRustDoc = "## Routing\nThe fast linter runs in Rust."
      robustInProdDoc = "## Routing\nThe robust router runs in production."
      fastNonMeasureMathDoc = "## Routing\nThe fast router parses $\\alpha$."
      fastWithin5msDoc = "## Routing\nThe fast router processes packets within 5ms."
      fastNLogNDoc = "## Routing\nThe fast router processes packets in O(n log n)."
      fastBandwidthDoc = "## Routing\nThe fast router handles 500 MB/s."
      throughputGtDoc = "## Routing\nThe high-throughput router handles > 10000 rps."
      compact64ByteDoc = "## Storage\nThe 64-byte compact buffer stores frames."
      compactAllocDoc = "## Storage\nThe compact router allocates 64 bytes."
      fastTexMsDoc = "## Routing\nThe fast router processes packets within $< 5\\text{ms}$."
      fastObl = NeedMeasureWitness (lookupGradableScale "fast" (TargetNominal "linter")) "fast" validSp "linter" validSp
      kmWit = WQuantitative (MeasureSpec dimLength ScaleRatio BoundExact) (LocusEntity "linter") "12km" validSp
      gt10sWit = WQuantitative (MeasureSpec dimTime ScaleRatio BoundLower) LocusClauseEvent "> 10s" validSp
      expWit = WAsymptotic (AsympSpec AsympExp ResUnspecified) LocusClauseEvent "O(2^n)" validSp
      http404Wit = WQuantitative (MeasureSpec dimOne ScaleNominal BoundExact) LocusClauseEvent "404" validSp
      otherEntWit = WQuantitative (MeasureSpec dimTime ScaleRatio BoundExact) (LocusEntity "timeout") "5ms" validSp
  in [ testPure "Andrew Kennedy (1994, 1996) abelian dimension algebra and unit parsing"
         (assertAll "dimension algebra & unit parser"
            [ assertEq "mul/div cancellation" dimMemory (dimDiv (dimMul dimMemory dimTime) dimTime)
            , assertEq "dimPow 0 is identity" dimOne (dimPow 0 dimTime)
            , assertEq "dimMul inverse is identity" dimOne (dimMul dimRate (dimInv dimRate))
            , assertEq "parseUnitDim MB/s" (Right (dimBandwidth, ScaleRatio)) (parseUnitDim "MB/s")
            , assertEq "parseUnitDim ops/ms" (Right (dimRate, ScaleRatio)) (parseUnitDim "ops/ms")
            , assertEq "parseUnitDim km/h" (Right (dimVelocity, ScaleRatio)) (parseUnitDim "km/h")
            , assertEq "parseMeasureToken 12km"
                (Right (ParsedQuantitative (MeasureSpec dimLength ScaleRatio BoundExact)))
                (parseMeasureToken "12km")
            , assertEq "parseMeasureToken 64-byte"
                (Right (ParsedQuantitative (MeasureSpec dimMemory ScaleRatio BoundExact)))
                (parseMeasureToken "64-byte")
            , assertEq "parseMeasureToken > 10s"
                (Right (ParsedQuantitative (MeasureSpec dimTime ScaleRatio BoundLower)))
                (parseMeasureToken "> 10s")
            , assertEq "parseMeasureToken 404 is Nominal"
                (Right (ParsedQuantitative (MeasureSpec dimOne ScaleNominal BoundExact)))
                (parseMeasureToken "404")
            , assertEq "parseMathMeasure $< 5\\text{ms}$"
                (Right (ParsedQuantitative (MeasureSpec dimTime ScaleRatio BoundUpper)))
                (parseMathMeasure "$< 5\\text{ms}$")
            , assertEq "parseAsympSpec O(2^n)"
                (Right (AsympSpec AsympExp ResUnspecified))
                (parseAsympSpec "O(2^n)")
            , expectLeftEq "parseUnitDim empty" EmptyUnitText (parseUnitDim "")
            , expectLeftEq "parseUnitDim bogus" (UnknownUnitAtom "furlongs") (parseUnitDim "furlongs")
            , expectLeftEq "parseUnitDim triple slash" (MalformedCompoundUnit "a/b/c") (parseUnitDim "a/b/c")
            , expectLeftEq "parseMeasureToken empty" EmptyWitnessText (parseMeasureToken "")
            , expectLeftEq "parseMeasureToken prose word" (NotAMeasureToken "rust") (parseMeasureToken "rust")
            , expectLeftEq "parseAsympSpec invalid" (InvalidAsymptoticExpr "O(") (parseAsympSpec "O(")
            ])

     , testPure "E303 and E304 default to SevError and evaluateObligation surfaces explicit DischargeOutcome constructors"
         (assertAll "severity & DischargeOutcome"
            [ assertEq "E303 default severity" SevError (lintDefaultSeverity E303_UnwitnessedEvaluative)
            , assertEq "E304 default severity" SevError (lintDefaultSeverity E304_UnmeasuredGradable)
            , assertEq "DimensionMismatch outcome"
                (FailedDimensionMismatch dimLength kmWit)
                (evaluateObligation [kmWit] fastObl)
            , assertEq "PolarityClash outcome"
                (FailedPolarityClash PreferLower BoundLower gt10sWit)
                (evaluateObligation [gt10sWit] fastObl)
            , assertEq "AsymptoticIncompatible outcome"
                (FailedAsymptoticIncompatible (AsympSpec AsympExp ResUnspecified) expWit)
                (evaluateObligation [expWit] fastObl)
            , assertEq "ScaleTypeInvalid outcome"
                (FailedScaleTypeInvalid ScaleNominal http404Wit)
                (evaluateObligation [http404Wit] fastObl)
            , assertEq "TargetMismatch outcome"
                (FailedTargetMismatch (TargetNominal "linter") (LocusEntity "timeout") otherEntWit)
                (evaluateObligation [otherEntWit] fastObl)
            ])

     , testPure "Incommensurable dimensions fail E304/E303 as SevError and trigger E301 on physical-vs-computational nominals"
         (assertAll "dimensional rejection"
            [ assertMember "E301 on 12km linter" E301_SelectionalClash (lintCodes kmFastLinterDoc)
            , assertMember "E304 on 12km fast linter" E304_UnmeasuredGradable (lintCodes kmFastLinterDoc)
            , assertBool "E304 emitted as SevError"
                (any (\d -> diagCode d == E304_UnmeasuredGradable && diagSeverity d == SevError)
                     (lintDiags "km.md" kmFastLinterDoc))
            , assertMember "E304 on fast + 64 bytes" E304_UnmeasuredGradable (lintCodes fastBytesDoc)
            , assertMember "E304 on compact + 5ms" E304_UnmeasuredGradable (lintCodes compactMsDoc)
            , assertMember "E303 on gracefully + 12km" E303_UnwitnessedEvaluative (lintCodes gracefulKmDoc)
            , assertMember "E303 on gracefully with 12km (no mechanistic bypass)" E303_UnwitnessedEvaluative (lintCodes gracefulWithKmDoc)
            , assertMember "E303 on resilient + 64 bytes" E303_UnwitnessedEvaluative (lintCodes resilientBytesDoc)
            ])

     , testPure "Nominal codes (404), inverted polarities (> 10s, < 2 rps, O(2^n)), misscoped targets, and non-metric 'in' PPs cannot discharge E303/E304"
         (assertAll "scale, polarity, target & prep soundness"
            [ assertMember "E304 on fast + 404" E304_UnmeasuredGradable (lintCodes fast404Doc)
            , assertNotMember "404 still satisfies E401 fault specificity" E401_VacuousConditional (lintCodes cond404Doc)
            , assertMember "E304 on fast + > 10s" E304_UnmeasuredGradable (lintCodes fastGt10sDoc)
            , assertMember "E304 on fast + O(2^n)" E304_UnmeasuredGradable (lintCodes fastExpDoc)
            , assertMember "E304 on high-throughput + < 2 rps" E304_UnmeasuredGradable (lintCodes throughputLtDoc)
            , assertMember "E303 on gracefully within > 10s" E303_UnwitnessedEvaluative (lintCodes gracefulWithinGtDoc)
            , assertMember "E304 on fast linter + 5ms timeouts" E304_UnmeasuredGradable (lintCodes fastTimeoutObjDoc)
            , assertMember "E304 on compact parser + 4MB payloads" E304_UnmeasuredGradable (lintCodes compactPayloadObjDoc)
            , assertMember "E304 on fast linter in Rust" E304_UnmeasuredGradable (lintCodes fastInRustDoc)
            , assertMember "E303 on robust router in production" E303_UnwitnessedEvaluative (lintCodes robustInProdDoc)
            , assertMember "E304 on fast + non-measure math" E304_UnmeasuredGradable (lintCodes fastNonMeasureMathDoc)
            ])

     , testPure "Commensurable typed witnesses cleanly discharge E304 (Time, Bandwidth, Rate, Memory, Asymptotic, TeX math)"
         (assertAll "valid typed discharge"
            [ assertNotMember "fast discharged by within 5ms" E304_UnmeasuredGradable (lintCodes fastWithin5msDoc)
            , assertNotMember "fast discharged by O(n log n)" E304_UnmeasuredGradable (lintCodes fastNLogNDoc)
            , assertNotMember "fast discharged by 500 MB/s" E304_UnmeasuredGradable (lintCodes fastBandwidthDoc)
            , assertNotMember "high-throughput discharged by > 10000 rps" E304_UnmeasuredGradable (lintCodes throughputGtDoc)
            , assertNotMember "compact discharged by 64-byte on same noun" E304_UnmeasuredGradable (lintCodes compact64ByteDoc)
            , assertNotMember "compact discharged by allocates 64 bytes" E304_UnmeasuredGradable (lintCodes compactAllocDoc)
            , assertNotMember "fast discharged by $< 5\\text{ms}$" E304_UnmeasuredGradable (lintCodes fastTexMsDoc)
            ])
     ]

-- =============================================================================
-- LaTeX (.tex) Modal Frontend, Citations, [latex] Policy & Auto-Fix Tests
-- =============================================================================

latexFrontendTests :: [TestCase]
latexFrontendTests =
  let texCleanPaper =
        T.unlines
          [ "\\documentclass{article}"
          , "\\usepackage{amsmath,booktabs,hyperref}"
          , "\\newcommand{\\R}{\\mathbb{R}}"
          , "\\title{HttpRouter Specification}"
          , "\\begin{document}"
          , "\\maketitle"
          , "\\begin{abstract}"
          , "\\texttt{HttpRouter} validates incoming requests within 5ms."
          , "\\end{abstract}"
          , ""
          , "\\section{Routing\\label{sec:routing}}"
          , "\\texttt{HttpRouter} routes payloads~\\cite{rfc9110}."
          , "% mid-paragraph TeX comment does not split the discourse segment"
          , "This endpoint sends payloads to \\verb|PayloadCodec| in $O(1)$ time."
          , "Specifically, \\citet{asher2011} specifies \\verb|PayloadCodec| in Section~\\ref{sec:routing}."
          , ""
          , "See \\cref{sec:routing}."
          , ""
          , "\\begin{verbatim}"
          , "Unbalanced { % and seamless robust gateway holds files"
          , "% strict-disable-file"
          , "\\end{verbatim}"
          , ""
          , "\\begin{quote}"
          , "The robust gateway seamlessly holds real files."
          , "\\end{quote}"
          , ""
          , "\\section{Limitations}"
          , "\\begin{itemize}"
          , "  \\item \\texttt{PayloadCodec} does not support XML."
          , "\\end{itemize}"
          , "\\end{document}"
          ]
      texCleanRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "paper.tex" texCleanPaper

      texFixInput =
        T.unlines
          [ "\\section{Routing}"
          , "The \\texttt{server} sends a \\texttt{response} to \\texttt{HttpRouter}s."
          , ""
          , "\\texttt{HttpRouter} gracefully rejects malformed requests."
          ]
      texFixRep0 = analyzeDocument defaultPipelineConfig mockRepoSymbols "fixme.tex" texFixInput
      texFixRes  = applySafeFixes texFixInput (frDiagnostics texFixRep0)
      texFixRep1 = analyzeDocument defaultPipelineConfig mockRepoSymbols "fixme.tex" (frFixedText texFixRes)

      texFootnoteDoc =
        T.unlines
          [ "\\section{Storage}"
          , "\\texttt{HttpRouter}\\footnote{A directory holds files.} validates payloads."
          ]
      texFootnoteRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "fn.tex" texFootnoteDoc
      texFootnoteFix = applySafeFixes texFootnoteDoc (frDiagnostics texFootnoteRep)

      texOpaqueDoc =
        T.unlines
          [ "\\section{Routing}"
          , "\\sysname{} validates payloads via \\customcode{PayloadCodec}."
          , "\\begin{customdsl}"
          , "raw non-prose dsl tokens"
          , "\\end{customdsl}"
          ]
      texOpaqueRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "opaque.tex" texOpaqueDoc
      denyWarnCfg =
        defaultStrictConfig
          { scRules = defaultRulePolicy { rpDenyWarnings = True }
          }
      texOpaqueDenyWarnRep =
        analyzeDocument (defaultPipelineConfig { pcStrictConfig = denyWarnCfg }) mockRepoSymbols "opaque.tex" texOpaqueDoc

      latexToml =
        T.unlines
          [ "[terms]"
          , "sysname = \"Component\""
          , "foo_bar = \"Component\""
          , ""
          , "[latex]"
          , "nominal_macros = [\"sysname\"]"
          , "code_macros = [\"\\\\customcode\"]"
          , "focus_macros = [\"term\"]"
          , "prose_macros = [\"mywrap\"]"
          , "ignore_macros = [\"todo\"]"
          , "ignore_environments = [\"customdsl\"]"
          ]
      parsedLatexCfgRes = parseStrictConfig "strict.toml" latexToml

      texConfiguredDoc =
        T.unlines
          [ "\\section{Routing}"
          , "\\sysname{} validates \\mywrap{incoming payloads} via \\customcode{foo\\_bar}."
          , "\\customcode{foo\\_bar} accepts JSON, whereas \\sysname{} does not accept \\term{XML}."
          , "\\todo{The seamless gateway holds real files.}"
          , "\\begin{customdsl}"
          , "unparsed custom dsl"
          , "\\end{customdsl}"
          ]

      texDirectiveDoc =
        T.unlines
          [ "\\section{Routing}"
          , "% strict-disable-next-line E303 -- benchmark in appendix"
          , "\\texttt{HttpRouter} gracefully rejects malformed payloads."
          , "% strict-disable E104"
          , "\\undeclaredmacro{} validates payloads."
          , "% strict-enable E104"
          , "\\anotheropaque{} validates payloads."
          ]
      texDirectiveRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "dir.tex" texDirectiveDoc
  in [ testPure "LaTeX clean paper with preamble, citations, cross-refs, math, verbatim, and quote yields 0 diagnostics"
         (assertAll "clean .tex paper"
            [ assertEq "0 diagnostics" [] (map diagCode (frDiagnostics texCleanRep))
            , assertBool "parsed >= 5 sentences" (sum (map (length . saSentences) (frSections texCleanRep)) >= 5)
            ])

     , testPure "LaTeX --fix synthesizes \\texttt{...} patches, unwraps vacuous \\texttt, and converges to 0 errors"
         (assertAll "tex auto-fix"
            [ assertMember "E101 detected" E101_QuotationalAbuse (map diagCode (frDiagnostics texFixRep0))
            , assertMember "E303 detected" E303_UnwitnessedEvaluative (map diagCode (frDiagnostics texFixRep0))
            , assertBool "uses \\texttt{HttpRouter} instances"
                ("\\texttt{HttpRouter} instances" `T.isInfixOf` frFixedText texFixRes)
            , assertBool "unquotes server"
                ("The server sends a response" `T.isInfixOf` frFixedText texFixRes)
            , assertBool "no Markdown backticks injected"
                (not ("`HttpRouter`" `T.isInfixOf` frFixedText texFixRes))
            , assertEq "0 diagnostics after fix" [] (map diagCode (frDiagnostics texFixRep1))
            ])

     , testPure "LaTeX out-of-band \\footnote extraction preserves host clause and fixes E302 in-place inside footnote"
         (assertAll "tex footnote"
            [ assertEq "only E302 inside footnote" [E302_AnthropomorphicAnimacy] (map diagCode (frDiagnostics texFootnoteRep))
            , assertBool "host clause & fixed footnote preserved"
                ("\\texttt{HttpRouter}\\footnote{A directory contains files.} validates payloads." `T.isInfixOf` frFixedText texFootnoteFix)
            ])

     , testPure "Undeclared LaTeX macros and environments emit E104_OpaqueMacro as SevInfo (not promoted by --deny-warnings)"
         (assertAll "E104 SevInfo behavior"
            [ assertMember "E104 emitted" E104_OpaqueMacro (map diagCode (frDiagnostics texOpaqueRep))
            , assertBool "all E104 have SevInfo under standard profile"
                (all (\d -> diagCode d /= E104_OpaqueMacro || diagSeverity d == SevInfo) (frDiagnostics texOpaqueRep))
            , assertBool "SevInfo stays SevInfo under --deny-warnings"
                (all (\d -> diagCode d /= E104_OpaqueMacro || diagSeverity d == SevInfo) (frDiagnostics texOpaqueDenyWarnRep))
            , assertEq "3 opaque notices (\\sysname, \\customcode, customdsl)"
                3
                (length [d | d <- frDiagnostics texOpaqueRep, diagCode d == E104_OpaqueMacro])
            ])

     , testPure "[latex] table in strict.toml classifies custom nominal, code (with \\_ unescaping), focus, prose, and ignored macros" $
         expectRight "parseStrictConfig [latex]"
           (\cfg ->
             let symTbl =
                   foldr insertSymbol mockRepoSymbols (glossaryEntriesFromConfig "strict.toml" cfg)
                 rep =
                   analyzeDocument (defaultPipelineConfig { pcStrictConfig = cfg }) symTbl "configured.tex" texConfiguredDoc
             in assertEq "0 diagnostics with [latex] policy" [] (map diagCode (frDiagnostics rep)))
           parsedLatexCfgRes

     , testPure "LaTeX % strict-disable* and % strict-enable inline directives scope suppression accurately"
         (assertAll "tex directives"
            [ assertNotMember "E303 suppressed on line 3" E303_UnwitnessedEvaluative (map diagCode (frDiagnostics texDirectiveRep))
            , assertEq "only line 7 triggers E104"
                [7]
                [posLine (spanStart (diagSpan d)) | d <- frDiagnostics texDirectiveRep, diagCode d == E104_OpaqueMacro]
            ])

     , testPure "LaTeX parser surfaces explicit LaTeXParseError constructors on every malformed TeX construct"
         (assertAll "LaTeXParseError negative paths"
            [ case parseLaTeXDocument "bad.tex" "\\section{Unclosed" of
                Left (UnclosedBrace {}) -> TestPass
                Left otherErr -> TestFail ("expected UnclosedBrace, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnclosedBrace, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "stray } brace" of
                Left (UnexpectedClosingBrace {}) -> TestPass
                Left otherErr -> TestFail ("expected UnexpectedClosingBrace, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnexpectedClosingBrace, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "unclosed $x + 1 math" of
                Left (UnclosedMath d _sp) | d == "$" -> TestPass
                Left otherErr -> TestFail ("expected UnclosedMath $, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnclosedMath, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "unclosed \\(x + 1 math" of
                Left (UnclosedMath d _sp) | d == "\\(" -> TestPass
                Left otherErr -> TestFail ("expected UnclosedMath \\(, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnclosedMath, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "stray \\] math" of
                Left (UnexpectedClosingMath d _sp) | d == "\\]" -> TestPass
                Left otherErr -> TestFail ("expected UnexpectedClosingMath \\], got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnexpectedClosingMath, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "\\verb|unclosed" of
                Left (UnclosedVerbatim {}) -> TestPass
                Left otherErr -> TestFail ("expected UnclosedVerbatim, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnclosedVerbatim, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "\\verb   " of
                Left (MalformedVerbCommand {}) -> TestPass
                Left otherErr -> TestFail ("expected MalformedVerbCommand, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left MalformedVerbCommand, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "\\begin" of
                Left (MissingEnvironmentName {}) -> TestPass
                Left otherErr -> TestFail ("expected MissingEnvironmentName, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left MissingEnvironmentName, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "\\begin{itemize} \\item x" of
                Left (UnclosedEnvironment env _sp) | env == "itemize" -> TestPass
                Left otherErr -> TestFail ("expected UnclosedEnvironment itemize, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left UnclosedEnvironment, got Right " <> T.pack (show okDoc))
            , case parseLaTeXDocument "bad.tex" "\\begin{itemize} \\end{enumerate}" of
                Left (MismatchedEnvironment o _osp c _csp) | o == "itemize" && c == "enumerate" -> TestPass
                Left otherErr -> TestFail ("expected MismatchedEnvironment, got " <> T.pack (show otherErr))
                Right okDoc   -> TestFail ("expected Left MismatchedEnvironment, got Right " <> T.pack (show okDoc))
            , case parseStrictConfig "bad.toml" "[latex]\nbogus_key = [\"foo\"]" of
                Left ConfigParseError { cpeReason = ErrUnknownKey SecLatex "bogus_key" } -> TestPass
                Left otherErr -> TestFail ("expected ErrUnknownKey SecLatex, got " <> T.pack (show otherErr))
                Right okCfg   -> TestFail ("expected Left ConfigParseError, got Right " <> T.pack (show okCfg))
            , case parseStrictConfig "bad.toml" "[latex]\ncode_macros = [\"   \"]" of
                Left ConfigParseError { cpeReason = ErrMalformedLatexName "   " } -> TestPass
                Left otherErr -> TestFail ("expected ErrMalformedLatexName, got " <> T.pack (show otherErr))
                Right okCfg   -> TestFail ("expected Left ConfigParseError, got Right " <> T.pack (show okCfg))
            ])

     , testIO "defaultFilePolicy discovers .tex and .latex files alongside .md files" $
         withTempPolyglotDir $ \tmpDir -> do
           BS.writeFile (tmpDir </> "guide.md") (TE.encodeUtf8 "# Guide\n")
           BS.writeFile (tmpDir </> "paper.tex") (TE.encodeUtf8 "\\section{Intro}\n")
           BS.writeFile (tmpDir </> "appendix.latex") (TE.encodeUtf8 "\\section{Appendix}\n")
           BS.writeFile (tmpDir </> "notes.txt") (TE.encodeUtf8 "ignored\n")
           discRes <- discoverTargetFiles defaultFilePolicy False [tmpDir]
           pure $ case discRes of
             Left err ->
               TestFail ("discoverTargetFiles failed: " <> renderDiscoveryError err)
             Right found ->
               assertAll "discovered extensions"
                 [ assertEq "3 matching docs (.md, .tex, .latex)" 3 (length found)
                 , assertBool "contains paper.tex" (any ("paper.tex" `isInfixOf`) found)
                 , assertBool "contains appendix.latex" (any ("appendix.latex" `isInfixOf`) found)
                 ]

     , testPure "IEEEtran preamble \\newcommand with unmatched \\end/\\begin and minipage{\\linewidth} parse cleanly" $
         let ieeeDoc =
               T.unlines
                 [ "\\documentclass[conference]{IEEEtran}"
                 , "\\makeatletter"
                 , "\\newcommand{\\linebreakand}{%"
                 , "  \\end{@IEEEauthorhalign}"
                 , "  \\hfill\\mbox{}\\par"
                 , "  \\mbox{}\\hfill\\begin{@IEEEauthorhalign}"
                 , "}"
                 , "\\makeatother"
                 , "\\begin{document}"
                 , "\\title{HttpRouter}"
                 , "\\section{Routing}"
                 , "\\par\\addvspace{0.65\\baselineskip}\\noindent\\begin{minipage}{\\linewidth}"
                 , "\\texttt{HttpRouter} validates incoming requests within 5ms."
                 , "\\end{minipage}"
                 , "\\raggedbottom"
                 , "\\end{document}"
                 ]
             ieeeRep = analyzeDocument defaultPipelineConfig mockRepoSymbols "ieee.tex" ieeeDoc
         in assertEq "0 diagnostics on IEEEtran macro & minipage" [] (map diagCode (frDiagnostics ieeeRep))
     ]

-- =============================================================================
-- Entry Point
-- =============================================================================

main :: IO ()
main = do
  hSetEncoding stdout utf8
  TIO.putStrLn "=== STRICT Formal Type, Discourse & Negative-Path Test Suite ==="
  runTestSuite
    ( existingLinguisticTests
        <> jsonParserAndSerializationTests
        <> spanSortTclNegativeTests
        <> configAndTomlNegativeTests
        <> harvesterRenderExplainNegativeTests
        <> syntaxAndParserNegativeTests
        <> discourseAndAllLintCodeTests
        <> veridicalTclTests
        <> directivesAutoFixAndCliTests
        <> scaleAndDimensionWitnessTests
        <> latexFrontendTests
    )
