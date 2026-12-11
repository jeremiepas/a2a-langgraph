module LangChain.Core.Utils.FunctionCallingSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import LangChain.Core.Tools.Base
  ( ArgSpec (..)
  , ArgsSchema (..)
  , BaseTool (..)
  , ResponseFormat (..)
  , ToolErrorHandler (..)
  , ToolResult (..)
  , ValidationErrorHandler (..)
  )
import LangChain.Core.Tools.Simple (SimpleTool (..), simpleTool)
import LangChain.Core.Utils.FunctionCalling
  ( ConversionError
  , FunctionDescription (..)
  , ToolDefinition (..)
  , convertToJsonSchema
  , convertToOpenAIFunction
  , convertToOpenAITool
  , functionToValue
  , removeTitles
  , setAdditionalPropertiesFalse
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The callable of a tool whose call is never exercised by a conversion test.
unusedRun :: Value -> IO Value
unusedRun = pure

-- | A tool with the given name, description and argument schema.
toolWithSchema :: Text -> Text -> Value -> BaseTool
toolWithSchema name description schema =
  BaseTool
    { baseToolName = name
    , baseToolDescription = description
    , baseToolArgsSchema = ArgsJson schema
    , baseToolReturnDirect = False
    , baseToolResponseFormat = Content
    , baseToolExtras = Nothing
    , baseToolHandleToolError = ToolErrorRaise
    , baseToolHandleValidationError = ValidationErrorRaise
    , baseToolRun = \_ arguments -> ToolResultValue <$> unusedRun arguments
    }

-- | The argument schema of Python's @dummy_structured_tool_args_schema_dict@.
dummyArgumentsSchema :: Value
dummyArgumentsSchema =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "arg1"
              .= object
                [ "type" .= ("integer" :: Text)
                , "description" .= ("foo" :: Text)
                ]
          , "arg2"
              .= object
                [ "type" .= ("string" :: Text)
                , "enum" .= (["bar", "baz"] :: [Text])
                , "description" .= ("one of 'bar', 'baz'" :: Text)
                ]
          ]
    , "required" .= (["arg1", "arg2"] :: [Text])
    ]

-- | The @dummy_function@ tool of the conversion scenario.
dummyTool :: BaseTool
dummyTool =
  toolWithSchema "dummy_function" "Dummy function." dummyArgumentsSchema

-- | The expected OpenAI function of 'dummyTool'.
expectedDummyFunction :: FunctionDescription
expectedDummyFunction =
  FunctionDescription
    { functionName = "dummy_function"
    , functionDescription = Just "Dummy function."
    , functionParameters = dummyArgumentsSchema
    , functionStrict = Nothing
    }

-- | A schema whose reference, definitions, titles and top-level metadata must be
-- reduced before it becomes the parameters.
referencedSchema :: Value
referencedSchema =
  object
    [ "title" .= ("dummy_function" :: Text)
    , "description" .= ("Dummy function." :: Text)
    , "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "arg1"
              .= object
                [ "$ref" .= ("#/$defs/integer" :: Text)
                , "description" .= ("foo" :: Text)
                ]
          , "title"
              .= object
                [ "title" .= ("A property called title" :: Text)
                , "type" .= ("string" :: Text)
                ]
          ]
    , "required" .= (["arg1", "title"] :: [Text])
    , "$defs"
        .= object
          [ "integer"
              .= object
                [ "title" .= ("Integer" :: Text)
                , "type" .= ("integer" :: Text)
                ]
          ]
    , "definitions" .= object []
    ]

-- | The parameters of 'referencedSchema' after dereferencing and metadata
-- removal: the reference is inlined, the definitions are gone, the titles are
-- removed and a property named @title@ survives.
expectedReferencedParameters :: Value
expectedReferencedParameters =
  object
    [ "type" .= ("object" :: Text)
    , "properties"
        .= object
          [ "arg1"
              .= object
                [ "type" .= ("integer" :: Text)
                , "description" .= ("foo" :: Text)
                ]
          , "title"
              .= object
                [ "type" .= ("string" :: Text)
                ]
          ]
    , "required" .= (["arg1", "title"] :: [Text])
    ]

-- | The tests of the OpenAI function conversion.
spec :: Spec
spec = describe "LangChain.Core.Utils.FunctionCalling" $ do
  describe "convertToOpenAIFunction" $ do
    it "converts dummy_function to the expected name, description and parameters" $ do
      convertToOpenAIFunction (DefinitionTool dummyTool) Nothing
        `shouldBe` (Right expectedDummyFunction :: Either ConversionError FunctionDescription)

    it "inlines references, drops definitions and titles and keeps a title property" $ do
      let expected =
            FunctionDescription
              { functionName = "dummy_function"
              , functionDescription = Just "Dummy function."
              , functionParameters = expectedReferencedParameters
              , functionStrict = Nothing
              }
      convertToOpenAIFunction (DefinitionSchema referencedSchema) Nothing
        `shouldBe` (Right expected :: Either ConversionError FunctionDescription)

    it "adds strict true and additionalProperties false to empty_tool" $ do
      let emptyTool =
            BaseTool
              { baseToolName = "empty_tool"
              , baseToolDescription = "No args."
              , baseToolArgsSchema = ArgsDeclared Nothing Nothing []
              , baseToolReturnDirect = False
              , baseToolResponseFormat = Content
              , baseToolExtras = Nothing
              , baseToolHandleToolError = ToolErrorRaise
              , baseToolHandleValidationError = ValidationErrorRaise
              , baseToolRun = \_ arguments ->
                  ToolResultValue <$> unusedRun arguments
              }
          expected =
            FunctionDescription
              { functionName = "empty_tool"
              , functionDescription = Just "No args."
              , functionParameters =
                  object
                    [ "type" .= ("object" :: Text)
                    , "properties" .= object []
                    , "additionalProperties" .= False
                    ]
              , functionStrict = Just True
              }
      let result =
            convertToOpenAIFunction (DefinitionTool emptyTool) (Just True)
      result
        `shouldBe` (Right expected :: Either ConversionError FunctionDescription)
      functionToValue <$> result
        `shouldBe` ( Right
                       ( object
                           [ "name" .= ("empty_tool" :: Text)
                           , "description" .= ("No args." :: Text)
                           , "parameters"
                               .= object
                                 [ "properties" .= object []
                                 , "additionalProperties" .= False
                                 , "type" .= ("object" :: Text)
                                 ]
                           , "strict" .= True
                           ]
                       )
                       :: Either ConversionError Value
                   )

    it "converts a simple dummy_function to the required string parameter __arg1" $ do
      let simple =
            simpleTool "dummy_function" "test description" (\_ -> pure Null)
          expectedParameters =
            object
              [ "properties"
                  .= object
                    [ "__arg1"
                        .= object
                          [ "title" .= ("__arg1" :: Text)
                          , "type" .= ("string" :: Text)
                          ]
                    ]
              , "required" .= (["__arg1"] :: [Text])
              , "type" .= ("object" :: Text)
              ]
          expected =
            FunctionDescription
              { functionName = "dummy_function"
              , functionDescription = Just "test description"
              , functionParameters = expectedParameters
              , functionStrict = Nothing
              }
      convertToOpenAIFunction (DefinitionTool (simpleBase simple)) Nothing
        `shouldBe` (Right expected :: Either ConversionError FunctionDescription)
      functionToValue <$> convertToOpenAIFunction (DefinitionTool (simpleBase simple)) Nothing
        `shouldBe` ( Right
                       ( object
                           [ "name" .= ("dummy_function" :: Text)
                           , "description" .= ("test description" :: Text)
                           , "parameters" .= expectedParameters
                           ]
                       )
                       :: Either ConversionError Value
                   )

    it "falls back to the __arg1 string parameter for a tool without a schema" $ do
      let noSchema = toolWithSchema "dummy_function" "test description" Null
          expectedParameters =
            object
              [ "properties"
                  .= object
                    [ "__arg1"
                        .= object
                          [ "title" .= ("__arg1" :: Text)
                          , "type" .= ("string" :: Text)
                          ]
                    ]
              , "required" .= (["__arg1"] :: [Text])
              , "type" .= ("object" :: Text)
              ]
          expected =
            FunctionDescription
              { functionName = "dummy_function"
              , functionDescription = Just "test description"
              , functionParameters = expectedParameters
              , functionStrict = Nothing
              }
      convertToOpenAIFunction (DefinitionTool noSchema) Nothing
        `shouldBe` (Right expected :: Either ConversionError FunctionDescription)

  describe "convertToOpenAITool" $ do
    it "returns {\"type\": \"apply_patch\"} unchanged and passes the computer tool through" $ do
      let applyPatch =
            object ["type" .= ("apply_patch" :: Text)]
          computerTool =
            object
              [ "type" .= ("computer" :: Text)
              , "display_width" .= (1024 :: Int)
              , "display_height" .= (768 :: Int)
              , "environment" .= ("browser" :: Text)
              ]
      convertToOpenAITool (DefinitionSchema applyPatch) Nothing
        `shouldBe` (Right applyPatch :: Either ConversionError Value)
      convertToOpenAITool (DefinitionSchema computerTool) Nothing
        `shouldBe` (Right computerTool :: Either ConversionError Value)

    it "wraps dummy_function as type function with its OpenAI function" $ do
      let expected =
            object
              [ "type" .= ("function" :: Text)
              , "function" .= functionToValue expectedDummyFunction
              ]
      convertToOpenAITool (DefinitionTool dummyTool) Nothing
        `shouldBe` (Right expected :: Either ConversionError Value)

    it "turns a custom tool into type custom with its name, description and optional format" $ do
      let customBase =
            (simpleBase (simpleTool "mycustom" "Custom tool." (\_ -> pure Null)))
              { baseToolExtras =
                  Just
                    ( object
                        [ "type" .= ("custom_tool" :: Text)
                        , "format" .= object ["type" .= ("grammar" :: Text)]
                        ]
                    )
              }
          expected =
            object
              [ "type" .= ("custom" :: Text)
              , "name" .= ("mycustom" :: Text)
              , "description" .= ("Custom tool." :: Text)
              , "format" .= object ["type" .= ("grammar" :: Text)]
              ]
      convertToOpenAITool (DefinitionTool customBase) Nothing
        `shouldBe` (Right expected :: Either ConversionError Value)

  describe "convertToJsonSchema" $ do
    it "sets title dummy_function and merges the parameters at the top level" $ do
      let definition =
            DefinitionFunction
              "dummy_function"
              (Just "Dummy function.")
              [ ArgSpec
                  { argSpecName = "arg1"
                  , argSpecType = "integer"
                  , argSpecRequired = True
                  , argSpecDescription = Just "foo"
                  , argSpecInjected = Nothing
                  }
              ]
          expected =
            object
              [ "title" .= ("dummy_function" :: Text)
              , "description" .= ("Dummy function." :: Text)
              , "type" .= ("object" :: Text)
              , "properties"
                  .= object
                    [ "arg1"
                        .= object
                          [ "type" .= ("integer" :: Text)
                          , "description" .= ("foo" :: Text)
                          ]
                    ]
              , "required" .= (["arg1"] :: [Text])
              ]
      convertToJsonSchema definition Nothing
        `shouldBe` (Right expected :: Either ConversionError Value)

  describe "removeTitles" $ do
    it "removes titles but keeps a property named title" $ do
      removeTitles
        ( object
            [ "title" .= ("Schema" :: Text)
            , "properties"
                .= object
                  [ "title"
                      .= object
                        [ "title" .= ("Property title" :: Text)
                        , "type" .= ("string" :: Text)
                        ]
                  , "other"
                      .= object
                        [ "title" .= ("Other" :: Text)
                        , "type" .= ("integer" :: Text)
                        ]
                  ]
            ]
        )
        `shouldBe` object
          [ "properties"
              .= object
                [ "title"
                    .= object ["type" .= ("string" :: Text)]
                , "other"
                    .= object ["type" .= ("integer" :: Text)]
                ]
          ]

  describe "setAdditionalPropertiesFalse" $ do
    it "makes a nested object strict and lists its properties as required" $ do
      let schema =
            object
              [ "type" .= ("object" :: Text)
              , "properties"
                  .= object
                    [ "inner"
                        .= object
                          [ "type" .= ("object" :: Text)
                          , "properties"
                              .= object
                                [ "value"
                                    .= object
                                      ["type" .= ("string" :: Text)]
                                ]
                          ]
                    ]
              ]
          expected =
            object
              [ "type" .= ("object" :: Text)
              , "properties"
                  .= object
                    [ "inner"
                        .= object
                          [ "type" .= ("object" :: Text)
                          , "properties"
                              .= object
                                [ "value"
                                    .= object
                                      ["type" .= ("string" :: Text)]
                                ]
                          , "required" .= (["value"] :: [Text])
                          , "additionalProperties" .= False
                          ]
                    ]
              , "required" .= (["inner"] :: [Text])
              , "additionalProperties" .= False
              ]
      setAdditionalPropertiesFalse schema `shouldBe` expected

    it "leaves an object outside the schema locations untouched" $ do
      let schema =
            object
              [ "type" .= ("object" :: Text)
              , "default"
                  .= object
                    ["properties" .= object []]
              ]
      setAdditionalPropertiesFalse schema `shouldBe` schema
