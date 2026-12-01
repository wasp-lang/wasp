module Util.WebRouterPathTest where

import Test.Hspec (Spec, describe, it, shouldBe)
import Wasp.Util.WebRouterPath
  ( ParamSegment (OptionalParamSegment, OptionalParamValueAndSegment, OptionalParamValueSegment, RequiredParamSegment),
    Segment (ParamSegment, StaticSegment),
    StaticSegment (RequiredStaticSegment),
    doesConcretePathMatchRoutePattern,
    getRouteSegments,
  )

spec_WebRouterPathTest :: Spec
spec_WebRouterPathTest = do
  describe "getRouteSegments" $ do
    it "parses a param name up to the first character outside React Router's param name characters" $ do
      getRouteSegments "/feed/:name.xml"
        `shouldBe` [ StaticSegment $ RequiredStaticSegment "",
                     StaticSegment $ RequiredStaticSegment "feed",
                     ParamSegment $ RequiredParamSegment "name" ".xml"
                   ]

    it "allows hyphens, underscores, letters, and digits in param names" $ do
      getRouteSegments "/feed/:user-name_2.xml"
        `shouldBe` [ StaticSegment $ RequiredStaticSegment "",
                     StaticSegment $ RequiredStaticSegment "feed",
                     ParamSegment $ RequiredParamSegment "user-name_2" ".xml"
                   ]

    it "parses the optional segment marker after the literal suffix" $ do
      getRouteSegments "/feed/:name.xml?"
        `shouldBe` [ StaticSegment $ RequiredStaticSegment "",
                     StaticSegment $ RequiredStaticSegment "feed",
                     ParamSegment $ OptionalParamSegment "name" ".xml"
                   ]

    it "parses the optional param marker immediately after the param name" $ do
      getRouteSegments "/feed/:name?.xml"
        `shouldBe` [ StaticSegment $ RequiredStaticSegment "",
                     StaticSegment $ RequiredStaticSegment "feed",
                     ParamSegment $ OptionalParamValueSegment "name" ".xml"
                   ]

    it "parses optional markers after both the param name and literal suffix" $ do
      getRouteSegments "/feed/:name?.xml?"
        `shouldBe` [ StaticSegment $ RequiredStaticSegment "",
                     StaticSegment $ RequiredStaticSegment "feed",
                     ParamSegment $ OptionalParamValueAndSegment "name" ".xml"
                   ]

  describe "doesConcretePathMatchRoutePattern" $ do
    it "matches identical static paths" $ do
      matches "/about" "/about"
      matches "/" "/"
      matches "/foo/bar" "/foo/bar"

    it "does not match different static paths" $ do
      doesNotMatch "/about" "/contact"
      doesNotMatch "/foo/bar" "/foo/baz"

    it "does not match when the number of segments differs" $ do
      doesNotMatch "/foo" "/foo/bar"
      doesNotMatch "/foo/bar" "/foo"

    it "matches a dynamic param against any single non-empty segment" $ do
      matches "/blog/:slug" "/blog/intro"
      matches "/users/:id/posts/:postId" "/users/42/posts/7"

    it "does not match a dynamic param against the wrong static prefix" $ do
      doesNotMatch "/blog/:slug" "/not-blog/intro"

    it "does not match a dynamic param against extra segments" $ do
      doesNotMatch "/blog/:slug" "/blog/intro/extra"

    it "matches a trailing splat against any number of remaining segments" $ do
      matches "/files/*" "/files/readme.md"
      matches "/files/*" "/files/docs/readme.md"
      matches "/files/*" "/files"

    it "matches optional segments whether present or absent" $ do
      matches "/photo/:id/edit?" "/photo/42/edit"
      matches "/photo/:id/edit?" "/photo/42"
      matches "/users/:id?" "/users/42"
      matches "/users/:id?" "/users"

    it "matches a param with a literal suffix only when the concrete segment has that suffix" $ do
      matches "/feed/:name.xml" "/feed/release.xml"
      doesNotMatch "/feed/:name.xml" "/feed/release"
      doesNotMatch "/feed/:name.xml" "/feed/release.json"
      doesNotMatch "/feed/:name.xml" "/feed/.xml"

    it "matches an optional param value with a literal suffix even when the value is empty" $ do
      matches "/feed/:name?.xml" "/feed/release.xml"
      matches "/feed/:name?.xml" "/feed/.xml"

    it "matches literal param suffixes case-insensitively" $ do
      matches "/feed/:name.xml" "/feed/release.XML"
      matches "/feed/:name.xml" "/feed/RELEASE.XML"

    it "matches an optional param value and segment whether the segment is present or absent" $ do
      matches "/feed/:name?.xml?/entries" "/feed/entries"
      matches "/feed/:name?.xml?/entries" "/feed/.xml/entries"
      matches "/feed/:name?.xml?/entries" "/feed/release.xml/entries"

    it "matches the root path when the only optional param segment is omitted" $ do
      matches "/:name?.xml?" "/"

    it "does not match multiple trailing empty segments at the root" $ do
      doesNotMatch "/:name?.xml?" "//"
      doesNotMatch "/" "//"

    it "does not match an empty concrete segment as an omitted optional param value" $ do
      doesNotMatch "/feed/:name?/entries" "/feed//entries"

    it "matches param suffixes with JavaScript regexp case-insensitive semantics" $ do
      matches "/feed/:name.k" "/feed/release.K"
      doesNotMatch "/feed/:name.k" "/feed/release.K"
      matches "/feed/:name.Σ" "/feed/release.ς"
      matches "/feed/:name.ς" "/feed/release.Σ"
      doesNotMatch "/feed/:name.ſ" "/feed/release.s"
      doesNotMatch "/feed/:name.𐐀" "/feed/release.𐐨"

    it "matches an optional param segment with a literal suffix whether present or absent" $ do
      matches "/feed/:name.xml?" "/feed/release.xml"
      matches "/feed/:name.xml?" "/feed"
      doesNotMatch "/feed/:name.xml?" "/feed/.xml"
  where
    matches routePattern path = doesConcretePathMatchRoutePattern routePattern path `shouldBe` True
    doesNotMatch routePattern path = doesConcretePathMatchRoutePattern routePattern path `shouldBe` False
