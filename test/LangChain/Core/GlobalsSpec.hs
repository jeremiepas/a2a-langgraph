module LangChain.Core.GlobalsSpec (spec) where

import Data.Text (Text)
import LangChain.Core.Caches (Cache (..), newInMemoryCache)
import LangChain.Core.Globals
  ( getDebug
  , getLlmCache
  , getVerbose
  , setDebug
  , setLlmCache
  , setVerbose
  )
import LangChain.Core.Outputs.ChatResult (GenerationValue (..))
import LangChain.Core.Outputs.Generation (Generation (..))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldReturn
  )

-- | The tests of the process-wide settings.
spec :: Spec
spec = describe "LangChain.Core.Globals" $ do
  it "The global cache can be set and cleared: returns the cache after setLlmCache and Nothing after setLlmCache Nothing" $ do
    cache <- newInMemoryCache Nothing
    cacheUpdate cache "prompt" "llm_string" [generation "hello"]
    setLlmCache (Just cache)
    first <- getLlmCache
    case first of
      Nothing -> expectationFailure "the global cache is Nothing after setLlmCache"
      Just cached ->
        cacheLookup cached "prompt" "llm_string"
          `shouldReturn` Just [generation "hello"]
    setLlmCache Nothing
    second <- getLlmCache
    case second of
      Nothing -> pure ()
      Just _ -> expectationFailure "the global cache is set after setLlmCache Nothing"

  it "sets and reads the verbose and debug flags" $ do
    setVerbose True
    getVerbose `shouldReturn` True
    setVerbose False
    getVerbose `shouldReturn` False
    setDebug True
    getDebug `shouldReturn` True
    setDebug False
    getDebug `shouldReturn` False

-- | Build a plain generation value from its text.
generation :: Text -> GenerationValue
generation text = PlainGeneration (Generation text Nothing)
