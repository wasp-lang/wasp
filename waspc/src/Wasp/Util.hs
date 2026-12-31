module Wasp.Util
  ( Checksum,
    camelToKebabCase,
    camelToSnakeCase,
    checksumFromString,
    getEnvVarDefinition,
    checksumFromText,
    checksumFromByteString,
    onFirst,
    isBlank,
    isCapitalized,
    toLowerFirst,
    toUpperFirst,
    second3,
    jsonSet,
    indent,
    concatShortPrefixAndText,
    concatPrefixAndText,
    alignColumns,
    insertAt,
    leftPad,
    rightPad,
    trim,
    wrapString,
    zipMaps,
    (<++>),
    (<:>),
    bytestringToHex,
    hexFromString,
    hexToString,
    checksumFromFilePath,
    checksumFromChecksums,
    ifM,
    unlessM,
    fromMaybeM,
    orIfNothing,
    orIfNothingM,
    kebabToCamelCase,
    orElse,
    whenM,
    naiveTrimJSON,
    textToLazyBS,
    secondsToMicroSeconds,
    findDuplicateElems,
    checkExitSuccess,
    isOlderThanNHours,
    checkIfOnCi,
    -- NOTE: Exported only for testing purposes
    checkIfEnvValueIsTruthy,
  )
where

import Control.Monad (unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BSL
import Data.ByteString.UTF8 qualified as BSU
import Data.Char (isSpace, isUpper, toLower, toUpper)
import Data.List (intercalate, sort, transpose)
import Data.List.NonEmpty qualified as NE
import Data.List.Split (splitOn, wordsBy)
import Data.Map (Map)
import Data.Map.Merge.Lazy qualified as Map.Merge
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TextEncoding
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Time qualified as T
import Numeric.Natural (Natural)
import StrongPath (File, Path')
import StrongPath qualified as SP
import System.Environment qualified as ENV
import System.Exit (ExitCode (..))
import Text.Printf (printf)
import Wasp.Util.TextStyle (styleLiteral)

camelToKebabCase :: String -> String
camelToKebabCase = camelToSeparatedCase '-'

camelToSnakeCase :: String -> String
camelToSnakeCase = camelToSeparatedCase '_'

camelToSeparatedCase :: Char -> String -> String
camelToSeparatedCase _ "" = ""
camelToSeparatedCase separator camel@(camelHead : camelTail) = headChar : tailChars
  where
    headChar = toLower camelHead
    tailChars =
      concatMap
        (\(a, b) -> ([separator | isCamelHump (a, b)]) ++ [toLower b])
        (zip camel camelTail)
    isCamelHump (a, b) = (not . isUpper) a && isUpper b

kebabToCamelCase :: String -> String
kebabToCamelCase = concat . capitalizeAllWordsExceptForTheFirstOne . wordsBy (== '-')
  where
    capitalizeAllWordsExceptForTheFirstOne = \case
      [] -> []
      (firstWord : otherWords) -> firstWord : map toUpperFirst otherWords

-- | Applies given function to the first element of the list.
--   If list is empty, returns empty list.
onFirst :: (a -> a) -> [a] -> [a]
onFirst _ [] = []
onFirst f (x : xs) = f x : xs

isBlank :: String -> Bool
isBlank = all isSpace

isCapitalized :: String -> Bool
isCapitalized [] = False
isCapitalized (x : _) = isUpper x

toLowerFirst :: String -> String
toLowerFirst = onFirst toLower

toUpperFirst :: String -> String
toUpperFirst = onFirst toUpper

second3 :: (b -> d) -> (a, b, c) -> (a, d, c)
second3 f (x, y, z) = (x, f y, z)

jsonSet :: Key.Key -> Aeson.Value -> Aeson.Value -> Aeson.Value
jsonSet key value (Aeson.Object o) = Aeson.Object $ KM.insert key value o
jsonSet _ _ _ = error "Input JSON must be an object"

indent :: Int -> String -> String
indent numSpaces = intercalate "\n" . map (toEmptyStringIfAllWhiteSpace . (indentation ++)) . splitOn "\n"
  where
    indentation = replicate numSpaces ' '
    toEmptyStringIfAllWhiteSpace str
      | all isSpace str = ""
      | otherwise = str

-- | Given a prefix and text, concatenates them in the following manner:
-- <prefix> <text_line_1>
--          <text_line_2>
--              ...
--          <text_line_N>
--
-- __Examples__
--
-- @
-- >>> putStrLn $ concatShortPrefixAndText "Log: " "Written to file foo.txt"
-- Log: Written to file foo.txt
-- @
--
-- @
-- >>> putStrLn $ concatShortPrefixAndText "Log: " "Written to file foo.txt\nWritten to file bar.txt"
-- Log: Written to file foo.txt
--      Written to file bar.txt
-- @
concatShortPrefixAndText :: String -> String -> String
concatShortPrefixAndText prefix text =
  prefix <> case lines text of
    [] -> ""
    [l] -> l
    (l : ls) -> l <> "\n" <> indent (length prefix) (intercalate "\n" ls)

-- | Given a prefix and text, concatenates them in the following manner:
-- - If just one line of text:
-- <prefix> <one_and_only_line_of_text>
-- - If multiple lines of text:
-- <prefix>
--   <text_line_1>
--   <text_line_2>
--       ...
--   <text_line_N>
--
-- __Examples__
--
-- @
-- >>> putStrLn $ concatPrefixAndText "Log messages from the somelog.txt file: " "Written to file foo.txt"
-- Log messages from the somelog.txt file: Written to file foo.txt
-- @
--
-- @
-- >>> putStrLn $ concatPrefixAndText "Log messages from the somelog.txt file:" "Written to file foo.txt\nWritten to file bar.txt"
-- Log messages from the somelog.txt file:
--   Written to file foo.txt
--   Written to file bar.txt
-- @
concatPrefixAndText :: String -> String -> String
concatPrefixAndText prefix text =
  if length (lines text) <= 1 then prefix ++ text else prefix ++ "\n" ++ indent 2 text

-- | Formats a table (list of rows of cells) so every column is padded to its
-- widest line. Cells containing newlines expand into multiple output rows.
--
-- __Example__
--
-- @
-- alignColumns
--   [ ["#", "Message"],
--     ["1", "Line 1\nLine 2"],
--     ["2", "End"]
--   ]
-- -- [ "#  Message",
-- --   "1  Line 1 ",
-- --   "   Line 2 ",
-- --   "2  End    "
-- -- ]
-- @
alignColumns :: [[String]] -> [String]
alignColumns rows = map renderRow singleLineRows
  where
    singleLineRows = concatMap splitMultilineRow rows
    columnWidths = map (maximum . map length) $ transpose singleLineRows

    renderRow :: [String] -> String
    renderRow = intercalate "  " . zipWith (rightPad ' ') columnWidths

    splitMultilineRow :: [String] -> [[String]]
    splitMultilineRow [] = [[]]
    splitMultilineRow cells = transpose $ map (rightPad "" rowHeight) cellLines
      where
        cellLines = map splitCellLines cells
        rowHeight = maximum $ map length cellLines

    -- `lines ""` returns `[]`, which would drop an empty cell when transposing.
    splitCellLines :: String -> [String]
    splitCellLines "" = [""]
    splitCellLines cell = lines cell

-- | Adds given element to the start of the given list until the list is of specified length.
-- leftPad ' ' 4 "hi" == "  hi"
-- leftPad ' ' 4 "hihihi" == "hihihi"
leftPad :: a -> Int -> [a] -> [a]
leftPad padElem n list = replicate (max 0 (n - length list)) padElem ++ list

-- | Adds given element to the end of the given list until the list is of specified length.
-- rightPad ' ' 4 "hi" == "hi  "
-- rightPad ' ' 4 "hihihi" == "hihihi"
rightPad :: a -> Int -> [a] -> [a]
rightPad padElem n list = list ++ replicate (max 0 (n - length list)) padElem

-- | Inserts a given @theInsert@ list into the given @host@ list so that @theInsert@
-- starts at index @idx@ in the @host@.
-- Example: @insertAt "hi" 2 "hoho" == "hohiho"@
insertAt :: [a] -> Int -> [a] -> [a]
insertAt theInsert idx host =
  let (before, after) = splitAt idx host
   in before ++ theInsert ++ after

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

wrapString :: Int -> String -> String
wrapString lineLength = intercalate "\n" . map unwords . groupWordsIntoLines . words
  where
    groupWordsIntoLines :: [String] -> [[String]]
    groupWordsIntoLines [] = []
    groupWordsIntoLines (firstWord : restWords) =
      let remainingLength = lineLength - length firstWord - 1
          (moreWords, leftover) = takeWordsUpToLength remainingLength restWords
          line = firstWord : moreWords
       in line : groupWordsIntoLines leftover

    takeWordsUpToLength :: Int -> [String] -> ([String], [String])
    takeWordsUpToLength _ [] = ([], [])
    takeWordsUpToLength remainingLength (w : ws)
      | length w > remainingLength = ([], w : ws)
      | otherwise =
          let (taken, leftover) = takeWordsUpToLength (remainingLength - length w - 1) ws
           in (w : taken, leftover)

-- | It will call the given function for each key in both maps, with `Maybe`s
-- representing the presence of the key in each map. The resulting value will be
-- used to create a new Map.
zipMaps :: (Ord k) => (k -> Maybe a -> Maybe b -> Maybe c) -> Map k a -> Map k b -> Map k c
zipMaps f =
  Map.Merge.merge
    (Map.Merge.mapMaybeMissing $ \k x -> f k (Just x) Nothing)
    (Map.Merge.mapMaybeMissing $ \k y -> f k Nothing (Just y))
    (Map.Merge.zipWithMaybeMatched $ \k x y -> f k (Just x) (Just y))

infixr 5 <++>

(<++>) :: (Applicative f) => f [a] -> f [a] -> f [a]
(<++>) = liftA2 (++)

infixr 5 <:>

(<:>) :: (Applicative f) => f a -> f [a] -> f [a]
(<:>) = liftA2 (:)

ifM :: (Monad m) => m Bool -> m a -> m a -> m a
ifM p x y = p >>= \b -> if b then x else y

whenM :: (Monad m) => m Bool -> m () -> m ()
whenM ma mb = ma >>= (`when` mb)

unlessM :: (Monad m) => m Bool -> m () -> m ()
unlessM ma mb = ma >>= (`unless` mb)

type Checksum = Hex

checksumFromString :: String -> Checksum
checksumFromString = bytestringToHex . SHA256.hash . BSU.fromString

checksumFromText :: Text -> Checksum
checksumFromText = bytestringToHex . SHA256.hash . TextEncoding.encodeUtf8

checksumFromByteString :: BSU.ByteString -> Checksum
checksumFromByteString = bytestringToHex . SHA256.hash

checksumFromFilePath :: Path' r (File f) -> IO Checksum
checksumFromFilePath = fmap checksumFromByteString . B.readFile . SP.toFilePath

checksumFromChecksums :: [Checksum] -> Checksum
checksumFromChecksums = checksumFromString . concatMap (\(Hex s) -> s)

newtype Hex = Hex String
  deriving (Show, Eq, Ord, Aeson.ToJSON, Aeson.FromJSON)

bytestringToHex :: B.ByteString -> Hex
bytestringToHex = Hex . concatMap (printf "%02x") . B.unpack

hexFromString :: String -> Hex
hexFromString = Hex

hexToString :: Hex -> String
hexToString (Hex s) = s

fromMaybeM :: (Monad m) => m a -> m (Maybe a) -> m a
fromMaybeM ma = (>>= maybe ma return)

orIfNothing :: Maybe a -> a -> a
orIfNothing = flip fromMaybe

orIfNothingM :: (Monad m) => m (Maybe a) -> m a -> m a
orIfNothingM = flip fromMaybeM

orElse :: Maybe a -> a -> a
orElse = flip fromMaybe

getEnvVarDefinition :: (String, String) -> String
getEnvVarDefinition (name, value) = concat [name, "=", value]

-- | Given a text containing a single instance of JSON and some text around it but no { or }, trim
-- it until just JSON is left.
-- Examples
--   naiveTrimJson "some text { \"a\": 5 } yay" == "{\"a\": 5 }"
--   naiveTrimJson "some {text} { \"a\": 5 }" -> won't work correctly.
naiveTrimJSON :: Text -> Text
naiveTrimJSON = T.reverse . T.dropWhile (/= '}') . T.reverse . T.dropWhile (/= '{')

textToLazyBS :: Text -> BSL.ByteString
textToLazyBS = TLE.encodeUtf8 . TL.fromStrict

secondsToMicroSeconds :: Int -> Int
secondsToMicroSeconds = (* 1000000)

findDuplicateElems :: (Ord a) => [a] -> [a]
findDuplicateElems = map NE.head . filter ((> 1) . length) . NE.group . sort

-- | Checks that a process exited successfully, or returns an error message naming the step that failed.
-- E.g. @checkExitSuccess "SDK build" (ExitFailure 1)@ is @Left "SDK build failed with exit code: 1"@.
checkExitSuccess :: String -> ExitCode -> Either String ()
checkExitSuccess _ ExitSuccess = Right ()
checkExitSuccess failedStep (ExitFailure code) = Left $ failedStep <> " failed with exit code: " <> styleLiteral (show code)

isOlderThanNHours :: Natural -> T.UTCTime -> IO Bool
isOlderThanNHours nHours time = do
  now <- T.getCurrentTime
  let diffSeconds = T.nominalDiffTimeToSeconds (now `T.diffUTCTime` time)
  return $ diffSeconds > fromIntegral nHours * numSecondsInHour
  where
    numSecondsInHour = 3600

-- This function was inspired by https://github.com/watson/ci-info/blob/master/index.js .
-- We also replicate this logic in our wasp installer script (installer.sh in get-wasp-sh repo).
checkIfOnCi :: IO Bool
checkIfOnCi =
  any checkIfEnvValueIsTruthy
    <$> mapM
      ENV.lookupEnv
      -- Keep in sync with the same list in:
      -- - https://github.com/wasp-lang/get-wasp-sh/blob/master/installer.sh
      [ "BUILD_ID", -- Jenkins, Codeship
        "BUILD_NUMBER", -- Jenkins, TeamCity
        "CI", -- Github actions, Travis CI, CircleCI, Cirrus CI, Gitlab CI, Appveyor, Codeship, dsari
        "CI_APP_ID", -- Appflow
        "CI_BUILD_ID", -- Appflow
        "CI_BUILD_NUMBER", -- Appflow
        "CI_NAME", -- Codeship and others
        "CONTINUOUS_INTEGRATION", -- Travis CI, Cirrus CI
        "RUN_ID" -- TaskCluster, dsari
      ]

checkIfEnvValueIsTruthy :: Maybe String -> Bool
checkIfEnvValueIsTruthy Nothing = False
checkIfEnvValueIsTruthy (Just v)
  | null v = False
  | (toLower <$> v) == "false" = False
  | otherwise = True
