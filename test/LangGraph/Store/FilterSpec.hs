module LangGraph.Store.FilterSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import Data.Text (Text)
import LangGraph.Store.Base (StoreError (..))
import LangGraph.Store.Filter
  ( Filter (..)
  , FilterValue (..)
  , filterFromValue
  , matchesFilter
  )
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  )

-- | The tests of the filter language of a search.
spec :: Spec
spec = do
  describe "LangGraph.Store.Filter.filterFromValue" $ do
    it "reads an exact string as a single exact entry" $ do
      filterFromValue (object ["author" .= ("Alice" :: Text)])
        `shouldBe` Right (Filter [("author", FilterExact (String "Alice"))])

    it "rejects a filter that is not a JSON object" $ do
      shouldBeFilterError (filterFromValue (String "not a filter"))

    it "Unknown operator is an error: rejects an unknown operator" $ do
      shouldBeFilterError
        (filterFromValue (object ["score" .= object ["$foo" .= (1 :: Int)]]))

  describe "LangGraph.Store.Filter.matchesFilter" $ do
    it "Exact and nested filters: matches an exact string and a nested object" $ do
      let alice = object ["author" .= ("Alice" :: Text)]
          bob = object ["author" .= ("Bob" :: Text)]
          authorFilter = filterOf (object ["author" .= ("Alice" :: Text)])
      matchesFilter authorFilter alice `shouldBe` True
      matchesFilter authorFilter bob `shouldBe` False
      let nested =
            object
              [ "info"
                  .= object
                    [ "age" .= (25 :: Int)
                    , "name" .= ("test" :: Text)
                    ]
              ]
          ageFilter = filterOf (object ["info" .= object ["age" .= (25 :: Int)]])
          otherAgeFilter = filterOf (object ["info" .= object ["age" .= (30 :: Int)]])
      matchesFilter ageFilter nested `shouldBe` True
      matchesFilter otherAgeFilter nested `shouldBe` False

    it "Filter on an array: compares an array element by element with the same length" $ do
      let draft = object ["tags" .= (["draft"] :: [Text])]
          final = object ["tags" .= (["final"] :: [Text])]
          longer = object ["tags" .= (["draft", "extra"] :: [Text])]
          draftFilter = filterOf (object ["tags" .= (["draft"] :: [Text])])
      matchesFilter draftFilter draft `shouldBe` True
      matchesFilter draftFilter final `shouldBe` False
      matchesFilter draftFilter longer `shouldBe` False
      let itemList =
            [ object ["id" .= (1 :: Int)]
            , object ["id" .= (2 :: Int)]
            ]
          items = object ["items" .= (itemList :: [Value])]
          itemsFilter = filterOf (object ["items" .= (itemList :: [Value])])
          otherItemsFilter =
            filterOf
              ( object
                  [ "items"
                      .= [ object ["id" .= (1 :: Int)]
                         , object ["id" .= (3 :: Int)]
                         ]
                  ]
              )
      matchesFilter itemsFilter items `shouldBe` True
      matchesFilter otherItemsFilter items `shouldBe` False

    it "Numeric comparison operators: applies the six operators and numeric comparisons" $ do
      let scores = map (\score -> object ["score" .= (score :: Double)]) [4.5, 3.0, 4.0, 3.5]
          scoreFilter operator operand =
            filterOf
              (object ["score" .= object [Key.fromText operator .= (operand :: Double)]])
          value = 4.0 :: Double
      matchesFilter (scoreFilter "$eq" value) (object ["score" .= value]) `shouldBe` True
      matchesFilter (scoreFilter "$ne" value) (object ["score" .= (4.5 :: Double)])
        `shouldBe` True
      matchesFilter (scoreFilter "$gt" 3.2) (object ["score" .= (4.5 :: Double)])
        `shouldBe` True
      matchesFilter (scoreFilter "$gte" 4.0) (object ["score" .= value]) `shouldBe` True
      matchesFilter (scoreFilter "$lt" 3.2) (object ["score" .= (3.0 :: Double)])
        `shouldBe` True
      matchesFilter (scoreFilter "$lte" 3.2) (object ["score" .= (3.0 :: Double)])
        `shouldBe` True
      matchesFilter (scoreFilter "$gt" 3.2) (object ["score" .= (3.0 :: Double)])
        `shouldBe` False
      length (filter (matchesFilter (scoreFilter "$gt" 3.2)) scores) `shouldBe` 3
      let green = object ["score" .= (4.0 :: Double), "color" .= ("green" :: Text)]
          red = object ["score" .= (5.0 :: Double), "color" .= ("red" :: Text)]
          combined =
            filterOf
              ( object
                  [ "score" .= object ["$gte" .= (4.0 :: Double)]
                  , "color" .= ("green" :: Text)
                  ]
              )
      filter (matchesFilter combined) [green, red] `shouldBe` [green]

-- | Build a filter and fail the test if the JSON shape is not a valid one.
filterOf :: Value -> Filter
filterOf value =
  case filterFromValue value of
    Right parsed -> parsed
    Left failure -> error ("unexpected filter error: " <> show failure)

-- | Assert that a filter parse failed with a filter error.
shouldBeFilterError :: Either StoreError a -> IO ()
shouldBeFilterError result =
  case result of
    Left StoreFilterError {} -> pure ()
    Left other ->
      expectationFailure ("expected a filter error, got " <> show other)
    Right _ ->
      expectationFailure "expected a filter error, got a successful parse"
