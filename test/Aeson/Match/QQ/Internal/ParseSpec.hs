{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
module Aeson.Match.QQ.Internal.ParseSpec (spec) where

import Data.Aeson qualified as Aeson
import Test.Hspec

import Aeson.Match.QQ hiding (qq)
import Aeson.Match.QQ.Internal.Parse.CollectNames
  ( CollectNamesError(..)
  , collectNames
  )

import SpecHelper.NoCaptureQQ (qq)


spec :: Spec
spec = do
  describe "collectNames" $ do
    let
      collect input = do
        let
          Right parsed =
            parse [] input
        collectNames parsed

    it "a top-level hole" $
      collect "_name" `shouldBe` Right ["name"]

    it "nested arrays, objects, and signatures" $
      collect "{z: [_z : string?, {a: _a}], b: (unordered) [_b : number, ...]}"
        `shouldBe` Right ["a", "b", "z"]

    it "repeated object keys" $ do
      collect "{a: _first, a: _second}" `shouldBe` Right ["first", "second"]
      collect "{a: _first, a: _second, ...}" `shouldBe` Right ["first", "second"]

    it "quoted names and treats names as case-sensitive" $
      collect "_\"a fancy-name\""
        `shouldBe` Right ["a fancy-name"]

    it "case-sensitive" $
      collect "[_Name, _name]"
        `shouldBe` Right ["Name", "name"]

    it "empty and spread-only containers" $
      collect "[[], {}, (unordered) [], [...], {...}, (unordered) [...]]"
        `shouldBe` Right []

    it "ignores anonymous holes" $
      collect "[_, _ : string?, {a: _, b: (unordered) [_, ...]}, ...]"
        `shouldBe` Right []

    it "ignores literals, interpolation, and object keys" $
      collect "{_key: [null, true, 1, \"_name\", (ci) \"_name\", #{value}, \"#{value}\"]}"
        `shouldBe` Right []

    context "duplicates" $ do
      it "in arrays" $
        collect "[_name, _name]" `shouldBe`
          Left (DuplicateHoleName "name")

      it "in unordered arrays" $
        collect "(unordered) [_name, _name]" `shouldBe`
          Left (DuplicateHoleName "name")

      it "across object keys" $
        collect "{a: _name, b: _name}" `shouldBe`
          Left (DuplicateHoleName "name")

      it "under the same object key" $
        collect "{a: _name, a: _name}" `shouldBe`
          Left (DuplicateHoleName "name")

      it "under the same key with a spread" $
        collect "{a: _name, a: _name, ...}" `shouldBe`
          Left (DuplicateHoleName "name")

      it "across nested branches" $
        collect "[{a: _name : number}, (unordered) [_name : string]]" `shouldBe`
          Left (DuplicateHoleName "name")

  it "specs" $ do
    [qq| _ |] `shouldBe` Sig AnyT False (Var "")
    [qq| _hole |] `shouldBe` Sig AnyT False (Var "hole")
    [qq| _"fancy hole" |] `shouldBe` Sig AnyT False (Var "fancy hole")
    [qq| _typed-hole : number |] `shouldBe` Sig NumberT False (Var "typed-hole")
    [qq| _typed-?-hole : number? |] `shouldBe` Sig NumberT True (Var "typed-?-hole")
    [qq| _ : any |] `shouldBe` Sig AnyT False (Var "")

    [qq| null |] `shouldBe` Null

    [qq| false |] `shouldBe` Bool False
    [qq| true |] `shouldBe` Bool True

    [qq| 4 |] `shouldBe` Number 4
    [qq| -7 |] `shouldBe` Number (-7)

    [qq| "" |] `shouldBe` String ""
    [qq| (ci) "" |] `shouldBe` StringCI ""
    [qq| "#{\"foo\" <> \"bar\"}" |] `shouldBe` String "foobar"
    [qq| (ci) "#{\"foo\" <> \"bar\"}" |] `shouldBe` StringCI "foobar"

    [qq| [] |] `shouldBe`
      Array Box {values = [], extra = False}
    [qq| [1, 2, 3] |] `shouldBe`
      Array Box {values = [Number 1, Number 2, Number 3], extra = False}
    [qq| [1, _, 3] |] `shouldBe`
      Array Box {values = [Number 1, Sig AnyT False (Var ""), Number 3], extra = False}
    [qq| [1, _, 3, ...] |] `shouldBe`
      Array Box {values = [Number 1, Sig AnyT False (Var ""), Number 3], extra = True}

    [qq| (unordered) [] |] `shouldBe`
      ArrayUO Box {values = [], extra = False}
    [qq| (unordered) [1, 2, 3] |] `shouldBe`
      ArrayUO Box {values = [Number 1, Number 2, Number 3], extra = False}
    [qq| (unordered) [1, _, 3] |] `shouldBe`
      ArrayUO Box {values = [Number 1, Sig AnyT False (Var ""), Number 3], extra = False}
    [qq| (unordered) [1, _, 3, ...] |] `shouldBe`
      ArrayUO Box {values = [Number 1, Sig AnyT False (Var ""), Number 3], extra = True}

    [qq| {} |] `shouldBe`
      Object Box {values = [], extra = False}
    [qq| {foo: 4} |] `shouldBe`
      Object Box {values = [("foo", [Number 4])], extra = False}
    [qq| {foo: 4, "bar": 7} |] `shouldBe`
      Object Box {values = [("foo", [Number 4]), ("bar", [Number 7])], extra = False}
    [qq| {foo: 4, "bar": 7, ...} |] `shouldBe`
      Object Box {values = [("foo", [Number 4]), ("bar", [Number 7])], extra = True}
    [qq| {foo: 4, foo: _name, "bar": 7} |] `shouldBe`
      Object Box
        { values =
          [ ("foo", [Number 4, Sig AnyT False (Var "name")])
          , ("bar", [Number 7])
          ]
        , extra = False
        }

    [qq| {foo: #{4 + 7 :: Int}} |] `shouldBe`
      Object Box {values = [("foo", [Ext (Aeson.Number 11)])], extra = False}
    [qq| {foo: #{4 + 7 :: ToEncodingInt}} |] `shouldBe`
      Object Box {values = [("foo", [Ext (Aeson.Number 11)])], extra = False}

  it "comments" $ do
    [qq| _ # a nice hole |] `shouldBe` Sig AnyT False (Var "")
    [qq|
      [ 1
      # , 2
      , 3
      ]
    |] `shouldBe`
      Array Box {values = [Number 1, Number 3], extra = False}
    [qq|
      [ 1 # one
      , 2 # two
      , 3 # three
      ]
    |] `shouldBe`
      Array Box {values = [Number 1, Number 2, Number 3], extra = False}
    [qq|
      # it's an object!
      { foo: 4
      , bar: 7
      }
    |] `shouldBe`
      Object Box {values = [("foo", [Number 4]), ("bar", [Number 7])], extra = False}
    [qq|
      # multiline
      # comment
      { foo: 4
      # in the middle of
      # object definition
      , bar: 7
      }
      # and at the end
      # too
    |] `shouldBe`
      Object Box {values = [("foo", [Number 4]), ("bar", [Number 7])], extra = False}

  it "overloaded-record-dot" $ do
    let
      foo = Foo 4
    -- note that for this to work -XOverloadedRecordDot
    -- needs to be enabled in the module
    [qq|
      #{foo.bar}
    |] `shouldBe` Ext (Aeson.Number 4)


data Foo = Foo { bar :: Int }

-- ghc-hs-meta regression
type ToEncodingInt = ToEncoding Int

newtype ToEncoding a = ToEncoding { unToEncoding :: a }
    deriving (Show, Eq, Num)

instance Aeson.ToJSON a => Aeson.ToJSON (ToEncoding a) where
  toJSON =
    error "ToJSON is undefined"
  toEncoding =
    Aeson.toEncoding . unToEncoding
