module Wasp.Util.WebRouterPath
  ( Segment (StaticSegment, ParamSegment),
    StaticSegment (RequiredStaticSegment, OptionalStaticSegment),
    ParamSegment (RequiredParamSegment, OptionalParamSegment, OptionalParamValueSegment, OptionalParamValueAndSegment),
    getRouteSegments,
    doesConcretePathMatchRoutePattern,
  )
where

import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.List.Split (splitOn)
import qualified Data.Text as T

data Segment
  = StaticSegment StaticSegment
  | ParamSegment ParamSegment
  deriving (Show, Eq)

data StaticSegment
  = RequiredStaticSegment StaticSegmentValue
  | OptionalStaticSegment StaticSegmentValue
  deriving (Show, Eq)

data ParamSegment
  = RequiredParamSegment ParamName ParamSegmentSuffix
  | -- A trailing '?' makes the whole segment optional, as in ':name.xml?'.
    OptionalParamSegment ParamName ParamSegmentSuffix
  | -- A '?' immediately after the param name makes only the value optional,
    -- as in ':name?.xml'.
    OptionalParamValueSegment ParamName ParamSegmentSuffix
  | -- A '?' immediately after the param name and another after the suffix make
    -- both the value and the whole segment optional, as in ':name?.xml?'.
    OptionalParamValueAndSegment ParamName ParamSegmentSuffix
  deriving (Show, Eq)

type StaticSegmentValue = String

type ParamName = String

type ParamSegmentSuffix = String

getRouteSegments :: String -> [Segment]
getRouteSegments = map parseSegment . splitOn "/"
  where
    parseSegment :: String -> Segment
    parseSegment "*" = ParamSegment $ RequiredParamSegment "*" ""
    parseSegment segment@(':' : restOfSegment) =
      case span isParamNameChar restOfSegment of
        ("", _) -> parseStaticSegment segment
        (paramName, remainder) ->
          ParamSegment $ case stripPrefix "?" remainder of
            Just remainderAfterValueMarker ->
              if isOptionalSegment
                then OptionalParamValueAndSegment paramName suffix
                else OptionalParamValueSegment paramName suffix
              where
                (suffix, isOptionalSegment) = dropOptionalSegmentMarker remainderAfterValueMarker
            Nothing ->
              if isOptionalSegment
                then OptionalParamSegment paramName suffix
                else RequiredParamSegment paramName suffix
              where
                (suffix, isOptionalSegment) = dropOptionalSegmentMarker remainder
    parseSegment segment = parseStaticSegment segment

    parseStaticSegment segmentValue =
      StaticSegment $
        if isSegmentOptional segmentValue
          then OptionalStaticSegment segmentValue
          else RequiredStaticSegment segmentValue

    isSegmentOptional = isSuffixOf "?"

    dropOptionalSegmentMarker segmentValue =
      if isSegmentOptional segmentValue
        then (init segmentValue, True)
        else (segmentValue, False)

    -- React Router param names are made of ASCII letters, digits, underscores,
    -- and hyphens. The rest of the segment is a literal suffix.
    isParamNameChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

-- | Returns whether a concrete path (e.g. @\/blog\/intro@) is matched by a
-- route's path pattern (e.g. @\/blog\/:slug@).
--
-- The route pattern may contain dynamic params (@:param@), optional segments
-- (trailing @?@) and a trailing splat (@*@). The concrete path is expected to
-- be fully static. This is used to check that a prerender path actually belongs
-- to the route it is declared on.
doesConcretePathMatchRoutePattern :: String -> String -> Bool
doesConcretePathMatchRoutePattern routePattern concretePath =
  -- A leading '//' is interpreted as a URL authority, not as path segments.
  not ("//" `isPrefixOf` concretePath)
    && matchSegments (getRouteSegments routePattern) (splitOn "/" concretePath)
  where
    matchSegments :: [Segment] -> [String] -> Bool
    -- A trailing slash leaves one empty segment after the route pattern has
    -- been fully matched. Multiple empty segments are not valid prerender paths.
    matchSegments [] [] = True
    matchSegments [] [""] = True
    -- A trailing splat matches any number (including zero) of remaining segments.
    matchSegments [ParamSegment (RequiredParamSegment "*" "")] _ = True
    matchSegments [] _ = False
    matchSegments (segment : segments) concreteSegments = case segment of
      ParamSegment (OptionalParamSegment _ suffix) ->
        consume (matchesParamSegment False suffix) segments concreteSegments
          || matchSegments segments concreteSegments
      ParamSegment (OptionalParamValueSegment _ suffix) ->
        consume (matchesParamSegment True suffix) segments concreteSegments
          || (null suffix && matchSegments segments concreteSegments)
      ParamSegment (OptionalParamValueAndSegment _ suffix) ->
        consume (matchesParamSegment True suffix) segments concreteSegments
          || matchSegments segments concreteSegments
      StaticSegment (OptionalStaticSegment value) ->
        consume (== dropOptionalMarker value) segments concreteSegments
          || matchSegments segments concreteSegments
      ParamSegment (RequiredParamSegment _ suffix) ->
        consume (matchesParamSegment False suffix) segments concreteSegments
      StaticSegment (RequiredStaticSegment value) ->
        consume (== value) segments concreteSegments

    matchesParamSegment :: Bool -> ParamSegmentSuffix -> String -> Bool
    matchesParamSegment allowEmptyParam suffix concreteSegment =
      not (null concreteSegment)
        && canonicalizedSuffix `isSuffixOf` canonicalizedConcrete
        && (allowEmptyParam || length concreteUnits > length suffixUnits)
      where
        concreteUnits = toUtf16CodeUnits concreteSegment
        suffixUnits = toUtf16CodeUnits suffix
        canonicalizedConcrete = map canonicalizeUtf16CodeUnit concreteUnits
        canonicalizedSuffix = map canonicalizeUtf16CodeUnit suffixUnits

    -- JavaScript regexps created without the Unicode flag, like React Router's,
    -- match UTF-16 code units. They canonicalize a code unit to its uppercase
    -- form when that form is a single code unit, except for non-ASCII code
    -- units whose uppercase form is ASCII.
    canonicalizeUtf16CodeUnit :: Int -> Int
    canonicalizeUtf16CodeUnit unit
      | 0xd800 <= unit && unit <= 0xdfff = unit
      | otherwise =
          case T.uncons (T.toUpper (T.singleton (chr unit))) of
            Just (uppercase, rest)
              | T.null rest
                  && ord uppercase < 0x10000
                  && not (unit >= 128 && ord uppercase < 128) ->
                  ord uppercase
            _ -> unit

    toUtf16CodeUnits :: String -> [Int]
    toUtf16CodeUnits = concatMap encodeChar
      where
        encodeChar c
          | n < 0x10000 = [n]
          | otherwise =
              let n' = n - 0x10000
               in [0xd800 + n' `div` 0x400, 0xdc00 + n' `mod` 0x400]
          where
            n = ord c

    -- Consume one concrete segment if it satisfies the predicate, then match
    -- the remaining pattern segments against the rest.
    consume :: (String -> Bool) -> [Segment] -> [String] -> Bool
    consume _ _ [] = False
    consume isMatch segments (concreteSegment : rest) =
      isMatch concreteSegment && matchSegments segments rest

    dropOptionalMarker = init -- strips the trailing '?' kept by getRouteSegments
