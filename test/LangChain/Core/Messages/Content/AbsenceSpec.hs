module LangChain.Core.Messages.Content.AbsenceSpec (spec) where

import Control.Monad (forM_, when)
import Data.Text (isInfixOf, Text, unpack)
import qualified Data.Text.IO as TIO
import Test.Hspec (Spec, describe, expectationFailure, it)

-- | The tests that the content-block modules carry no artifact of the upstream
-- Python implementation they were adapted from.
spec :: Spec
spec = describe "LangChain.Core.Messages.Content portability" $ do
  forM_ contentModules $ \path ->
    it (path <> " carries no upstream-only artifact") $ do
      source <- TIO.readFile path
      forM_ forbiddenPatterns $ \pattern -> do
        when (source `isInfixOf` pattern) $
          expectationFailure (path <> " contains forbidden pattern " <> unpack pattern)

-- | The content-block modules, excluding the aggregator @Content.hs@.
contentModules :: [FilePath]
contentModules =
  [ "src/LangChain/Core/Messages/Content/Translate.hs"
  , "src/LangChain/Core/Messages/Content/OpenAI.hs"
  , "src/LangChain/Core/Messages/Content/Anthropic.hs"
  , "src/LangChain/Core/Messages/Content/Bedrock.hs"
  , "src/LangChain/Core/Messages/Content/BedrockConverse.hs"
  , "src/LangChain/Core/Messages/Content/GoogleGenAI.hs"
  , "src/LangChain/Core/Messages/Content/GoogleVertexAI.hs"
  , "src/LangChain/Core/Messages/Content/Groq.hs"
  , "src/LangChain/Core/Messages/Content/LangChainV0.hs"
  , "src/LangChain/Core/Messages/Content/Registry.hs"
  , "src/LangChain/Core/Messages/Content/Normalize.hs"
  ]

-- | The substrings whose presence in a content-block module would signal that it
-- still carries an upstream-only artifact rather than the Haskell port.
forbiddenPatterns :: [Text]
forbiddenPatterns =
  -- Upstream-only dependency: the content blocks never import the Python @cross_encoders@.
  [ "cross_encoders"
  -- An async-style twin (for example @AIMessageAsync@) would surface as @Async@; the only
  -- @async@ in the port is the OpenAI JSON field name, written lowercase.
  , "Async"
  -- Pydantic reflection or base machinery would surface as @Reflect@, @Pydantic@ or @Encoder@.
  , "Reflect"
  , "Pydantic"
  , "Encoder"
  -- A deprecated alias would surface as @deprecated@ or @DEPRECATED@.
  , "deprecated"
  , "DEPRECATED"
  ]
