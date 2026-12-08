-- Copyright (c) 2024 LangChain, Inc.
-- Adapted from langchain-core <https://github.com/langchain-ai/langchain>, commit b76f7c3.
-- Licensed under the MIT License; see LICENSE.
--
-- | Conversion to the OpenAI function form.
--
-- This module follows the schema side of
-- @libs/core/langchain_core/utils/function_calling.py@. A tool, a JSON schema
-- or a declared function is turned into a 'FunctionDescription' whose
-- parameters are the dereferenced schema without its definitions and without
-- its schema titles. The caller may ask for the strict form, which also sets
-- @additionalProperties = false@ on every object of the parameters.
--
-- A tool without a schema, such as a simple single-input tool, is converted to
-- the single required string parameter @__arg1@, as the Python conversion does.
module LangChain.Core.Utils.FunctionCalling
  ( FunctionDescription (..)
  , ToolDefinition (..)
  , ConversionError (..)
  , convertToOpenAIFunction
  , convertToOpenAITool
  , convertToJsonSchema
  , functionToValue
  , removeTitles
  , setAdditionalPropertiesFalse
  ) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Data.Text as Text
import LangChain.Core.Tools.Base
  ( ArgSpec
  , ArgsSchema (..)
  , BaseTool (..)
  , argsSchema
  , toolArgs
  , toolCallSchema
  )
import LangChain.Core.Utils.JsonSchema
  ( JsonSchemaError
  , dereferenceRefs
  )

-- | The OpenAI function form of a tool, schema or declared function.
--
-- The name is always present. The description is present when the source has
-- one and the parameters always are. The strict flag is present only when the
-- caller asked for it.
data FunctionDescription = FunctionDescription
  { functionName :: !Text
  -- ^ The name of the function.
  , functionDescription :: !(Maybe Text)
  -- ^ The optional description of the function.
  , functionParameters :: !Value
  -- ^ The JSON schema of the function's parameters.
  , functionStrict :: !(Maybe Bool)
  -- ^ The optional strict flag of the function.
  }
  deriving stock (Eq, Show)

-- | A value that can be converted to the OpenAI function form.
--
-- A 'DefinitionTool' is a whole tool, a 'DefinitionSchema' is a JSON schema
-- whose top-level @title@ names the function and a 'DefinitionFunction' is a
-- name, an optional description and a declared argument list.
data ToolDefinition
  = -- | A tool of the library.
    DefinitionTool !BaseTool
  | -- | A JSON schema whose @title@ names the function.
    DefinitionSchema !Value
  | -- | A named, declared function.
    DefinitionFunction !Text !(Maybe Text) ![ArgSpec]

-- | A conversion that cannot be carried out.
--
-- 'ConversionUnsupported' names a definition form that is not an OpenAI
-- function, 'ConversionSchemaError' carries a failure of the schema
-- dereferencing and 'ConversionStrictConflict' records an existing strict flag
-- that differs from the requested one.
data ConversionError
  = -- | The definition form is not an OpenAI function.
    ConversionUnsupported !Text
  | -- | The schema references could not be resolved.
    ConversionSchemaError !JsonSchemaError
  | -- | An existing strict flag conflicts with the requested one.
    ConversionStrictConflict !Bool !Bool
  deriving stock (Eq, Show)

-- | Convert a tool, schema or declared function to the OpenAI function form.
--
-- The parameters are the schema with its references inlined, its
-- @definitions@ and @$defs@ sections removed and its schema titles removed,
-- except a property literally named @title@. A tool without a schema is
-- converted to the single required string parameter @__arg1@.
--
-- The strict argument is 'Nothing' to leave the key out. 'Just' a flag writes
-- that flag, and a 'True' flag also sets @additionalProperties = false@ on
-- every object of the parameters. When a schema already carries a different
-- strict flag, the conversion fails with 'ConversionStrictConflict'.
convertToOpenAIFunction
  :: ToolDefinition
  -> Maybe Bool
  -> Either ConversionError FunctionDescription
convertToOpenAIFunction definition strict =
  case definition of
    DefinitionTool tool -> applyStrict strict <$> toolFunction tool
    DefinitionSchema schema -> do
      checkStrict strict schema
      applyStrict strict <$> schemaFunction schema
    DefinitionFunction name description args ->
      Right
        ( applyStrict
            strict
            FunctionDescription
              { functionName = name
              , functionDescription = description
              , functionParameters = declaredParameters name args
              , functionStrict = Nothing
              }
        )

-- | Convert a tool, schema or declared function to the OpenAI tool form.
--
-- A function is wrapped as @{"type": "function", "function": ...}@ around the
-- result of 'convertToOpenAIFunction'. A schema whose @type@ is a known OpenAI
-- built-in tool, such as @apply_patch@ or @computer@, is already a provider
-- tool and is returned unchanged. A tool marked as a custom tool in its
-- provider extras becomes @{"type": "custom", "name": ..., "description": ...}@
-- and carries the optional @format@ of the marker. The strict argument is
-- passed through to the function conversion and is ignored by the two
-- passthrough forms.
convertToOpenAITool
  :: ToolDefinition
  -> Maybe Bool
  -> Either ConversionError Value
convertToOpenAITool definition strict =
  case definition of
    DefinitionSchema schema
      | Just tool <- builtinTool schema -> Right tool
    DefinitionTool tool
      | Just custom <- customTool tool -> Right custom
    _ -> do
      function <- convertToOpenAIFunction definition strict
      Right
        ( object
            [ "type" .= ("function" :: Text)
            , "function" .= functionToValue function
            ]
        )

-- | Convert a tool, schema or declared function to the JSON schema form.
--
-- The tool is first converted to the OpenAI tool form, as
-- 'convertToOpenAITool' does. Its @function@ object is then flattened: the
-- function's name becomes the schema's @title@, its description is carried at
-- the top level and its parameters are merged at the top level, the parameter
-- fields taking precedence. A definition that does not yield a function tool,
-- such as an already-formatted provider tool, fails with
-- 'ConversionUnsupported'.
convertToJsonSchema
  :: ToolDefinition
  -> Maybe Bool
  -> Either ConversionError Value
convertToJsonSchema definition strict = do
  openaiTool <- convertToOpenAITool definition strict
  (name, function) <- toolFunctionValue openaiTool
  let metadata =
        object
          ( [ "title" .= name ]
              <> case lookupField function "description" of
                Just (String description) -> ["description" .= description]
                _ -> []
          )
      parameters =
        case lookupField function "parameters" of
          Just value -> value
          Nothing -> object []
  Right (mergeAtTopLevel metadata parameters)

-- | The name and @function@ object of an OpenAI tool, when it has both.
toolFunctionValue :: Value -> Either ConversionError (Text, Value)
toolFunctionValue openaiTool =
  case lookupField openaiTool "function" of
    Just function
      | Just (String name) <- lookupField function "name" ->
          Right (name, function)
    _ ->
      Left
        ( ConversionUnsupported
            "Input must be a valid OpenAI-format tool."
        )

-- | Merge the fields of two JSON objects, the second object winning.
--
-- A non-object parameter value replaces the metadata, as the Python
-- @dict.update@ would be given a mapping.
mergeAtTopLevel :: Value -> Value -> Value
mergeAtTopLevel metadata parameters =
  case (metadata, parameters) of
    (Object metadataFields, Object parameterFields) ->
      Object (KeyMap.union parameterFields metadataFields)
    (_, _) -> parameters

-- | Render the OpenAI function form as a JSON object.
--
-- The object carries @name@, @parameters@ and whichever of @description@ and
-- @strict@ the function has.
functionToValue :: FunctionDescription -> Value
functionToValue function =
  object
    ( [ "name" .= functionName function ]
        <> maybeField "description" (functionDescription function)
        <> ["parameters" .= functionParameters function]
        <> maybeField "strict" (functionStrict function)
    )
  where
    maybeField key = \case
      Just value -> [(key .= value)]
      Nothing -> []

-- | The OpenAI function form of a tool.
--
-- A tool without a schema gets the required @__arg1@ string parameter. Every
-- other tool contributes its tool-call schema, which already leaves out the
-- injected arguments and carries the tool description; the schema metadata is
-- removed by 'parametersFromJson'.
toolFunction :: BaseTool -> Either ConversionError FunctionDescription
toolFunction tool
  | isSchemaLess tool =
      Right
        FunctionDescription
          { functionName = baseToolName tool
          , functionDescription = optionalText (baseToolDescription tool)
          , functionParameters = defaultParameters
          , functionStrict = Nothing
          }
  | otherwise = do
      parameters <- parametersFromJson (toolCallSchema tool)
      Right
        FunctionDescription
          { functionName = baseToolName tool
          , functionDescription = optionalText (baseToolDescription tool)
          , functionParameters = parameters
          , functionStrict = Nothing
          }

-- | Whether a tool has no argument schema the model should see.
--
-- An argument schema is a JSON object. A ready-made schema that is any other
-- JSON value, such as the JSON @null@ value, therefore declares no arguments
-- at all. The simple tool of the library carries the single default
-- @tool_input@ string instead, so that schema is treated as schema-less too,
-- following the Python @Tool@ that exposes no @args_schema@. A declared schema,
-- even an empty one, is a real schema and keeps its parameters.
isSchemaLess :: BaseTool -> Bool
isSchemaLess tool =
  case baseToolArgsSchema tool of
    ArgsJson (Object _) -> toolArgs tool == simpleInputProperties
    ArgsJson _ -> True
    ArgsDeclared {} -> False

-- | The @properties@ object of a simple tool's default argument.
simpleInputProperties :: Value
simpleInputProperties =
  object
    [ "tool_input"
        .= object ["type" .= ("string" :: Text)]
    ]

-- | The fallback parameters of a tool without a schema.
defaultParameters :: Value
defaultParameters =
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

-- | The OpenAI function form of a JSON schema.
--
-- The top-level @title@ names the function and the top-level @description@
-- describes it. The parameters are the rest of the schema after dereferencing
-- and metadata removal.
schemaFunction :: Value -> Either ConversionError FunctionDescription
schemaFunction schema =
  case lookupField schema "title" of
    Just (String name) -> do
      parameters <- parametersFromJson schema
      Right
        FunctionDescription
          { functionName = name
          , functionDescription = schemaDescription schema
          , functionParameters = parameters
          , functionStrict = Nothing
          }
    _ ->
      Left
        ( ConversionUnsupported
            "A JSON schema needs a top-level title to name the function."
        )

-- | The description carried by a JSON schema, when it has one.
schemaDescription :: Value -> Maybe Text
schemaDescription schema =
  case lookupField schema "description" of
    Just (String description) -> Just description
    Just _ -> Nothing
    Nothing -> Nothing

-- | The parameters of a declared argument list.
--
-- The declaration supplies a titled object schema; the title, the schema
-- titles and an empty @required@ list are then removed as they are for a JSON
-- schema.
declaredParameters :: Text -> [ArgSpec] -> Value
declaredParameters name args =
  removeTitles
    ( dropEmptyRequired
        (removeField (argsSchema (Just name) Nothing args) "title")
    )

-- | The parameters of a JSON schema.
--
-- The schema is dereferenced first, then its @definitions@ and @$defs@
-- sections and its top-level title and description are removed. The remaining
-- schema titles are dropped by 'removeTitles' and an empty @required@ list is
-- dropped so that an empty argument list matches the Python output.
parametersFromJson :: Value -> Either ConversionError Value
parametersFromJson schema = do
  resolved <- first ConversionSchemaError (dereferenceRefs schema Nothing)
  Right
    ( removeTitles
        ( dropEmptyRequired
            ( removeField
                (removeField (removeDefinitions resolved) "title")
                "description"
            )
        )
    )

-- | Remove the top-level @definitions@ and @$defs@ sections of a schema.
removeDefinitions :: Value -> Value
removeDefinitions schema =
  removeField (removeField schema "definitions") "$defs"

-- | Drop a top-level @required@ list when it is empty.
dropEmptyRequired :: Value -> Value
dropEmptyRequired schema =
  case lookupField schema "required" of
    Just (Array names) | null names -> removeField schema "required"
    _ -> schema

-- | Remove a top-level field from a JSON object.
removeField :: Value -> Text -> Value
removeField (Object fields) key =
  Object (KeyMap.delete (Key.fromText key) fields)
removeField value _ = value

-- | Look a top-level field up in a JSON object.
lookupField :: Value -> Text -> Maybe Value
lookupField (Object fields) key =
  KeyMap.lookup (Key.fromText key) fields
lookupField _ _ = Nothing

-- | Check a requested strict flag against the one a schema already carries.
checkStrict :: Maybe Bool -> Value -> Either ConversionError ()
checkStrict strict schema =
  case (strict, existingStrict schema) of
    (Just requested, Just existing)
      | requested /= existing ->
          Left (ConversionStrictConflict existing requested)
    _ -> Right ()

-- | The strict flag a schema already carries, when it carries one.
existingStrict :: Value -> Maybe Bool
existingStrict schema =
  case lookupField schema "strict" of
    Just (Bool flag) -> Just flag
    _ -> Nothing

-- | Write the requested strict flag into a function form.
--
-- 'Nothing' leaves the function unchanged. 'Just' a flag records the flag, and
-- a 'True' flag also makes every object of the parameters strict.
applyStrict :: Maybe Bool -> FunctionDescription -> FunctionDescription
applyStrict strict function =
  case strict of
    Nothing -> function
    Just flag ->
      function
        { functionStrict = Just flag
        , functionParameters =
            if flag
              then setAdditionalPropertiesFalse (functionParameters function)
              else functionParameters function
        }

-- | Remove the schema titles of a JSON value.
--
-- Every @title@ field is dropped, following Python's @_rm_titles@, except a
-- property literally named @title@ under a @properties@ object. Arrays are
-- left untouched, as the Python helper leaves them.
removeTitles :: Value -> Value
removeTitles = removeTitlesWith ""

-- | Remove the schema titles of a value, remembering the parent key.
removeTitlesWith :: Text -> Value -> Value
removeTitlesWith previous (Object fields) =
  Object
    ( KeyMap.fromList
        (concatMap removeEntry (KeyMap.toList fields))
    )
  where
    removeEntry (key, value)
      | Key.toText key == "title" =
          case value of
            Object _
              | previous == "properties" ->
                  [(key, removeTitlesWith "title" value)]
            _ -> []
      | otherwise =
          case value of
            Object _ ->
              [(key, removeTitlesWith (Key.toText key) value)]
            _ -> [(key, value)]
removeTitlesWith _ value = value

-- | Set @additionalProperties = false@ on every object of a schema.
--
-- Following Python's recursive helper, an object with a non-empty @properties@
-- object first lists every property in its @required@ list. An object then
-- receives @additionalProperties = false@ when it has a @required@ list, an
-- empty @properties@ object or an @additionalProperties@ key. The nested
-- schemas of @anyOf@, @allOf@, @properties@, @items@, @$defs@ and
-- @definitions@ are walked, as the Python helper walks them, so nested objects
-- are made strict without touching unrelated values.
setAdditionalPropertiesFalse :: Value -> Value
setAdditionalPropertiesFalse schema =
  case schema of
    Object fields ->
      let requiredAdded =
            case KeyMap.lookup "properties" fields of
              Just (Object properties)
                | not (KeyMap.null properties) ->
                    KeyMap.insert
                      "required"
                      (toJSON (map Key.toText (KeyMap.keys properties)))
                      fields
              _ -> fields
          hasRequired = KeyMap.member "required" requiredAdded
          hasEmptyProperties =
            case KeyMap.lookup "properties" requiredAdded of
              Just (Object properties) -> KeyMap.null properties
              _ -> False
          hasAdditional =
            KeyMap.member "additionalProperties" requiredAdded
          withAdditional =
            if hasRequired || hasEmptyProperties || hasAdditional
              then
                KeyMap.insert
                  "additionalProperties"
                  (Bool False)
                  requiredAdded
              else requiredAdded
       in Object (descend withAdditional)
    value -> value
  where
    descend =
      adjust "definitions" recurseValues
        . adjust "$defs" recurseValues
        . adjust "items" setAdditionalPropertiesFalse
        . adjust "properties" recurseValues
        . adjust "allOf" recurseList
        . adjust "anyOf" recurseList
    adjust key transform fields =
      case KeyMap.lookup (Key.fromText key) fields of
        Nothing -> fields
        Just value ->
          KeyMap.insert (Key.fromText key) (transform value) fields
    recurseValues = \case
      Object fields ->
        Object (KeyMap.map setAdditionalPropertiesFalse fields)
      value -> value
    recurseList = \case
      Array values -> Array (fmap setAdditionalPropertiesFalse values)
      value -> value

-- | The OpenAI built-in tool types that pass through unchanged.
--
-- The list follows Python's @_WellKnownOpenAITools@. The @web_search_preview@
-- family is recognised by its prefix as well, as the Python conversion does.
builtinToolTypes :: [Text]
builtinToolTypes =
  [ "function"
  , "file_search"
  , "computer"
  , "computer_use_preview"
  , "code_interpreter"
  , "mcp"
  , "image_generation"
  , "web_search_preview"
  , "web_search"
  , "tool_search"
  , "apply_patch"
  , "namespace"
  ]

-- | Whether a tool type is a known OpenAI built-in tool type.
isBuiltinToolType :: Text -> Bool
isBuiltinToolType typeName =
  typeName `elem` builtinToolTypes
    || "web_search_preview" `Text.isPrefixOf` typeName

-- | A value that is already a built-in OpenAI tool, returned unchanged.
builtinTool :: Value -> Maybe Value
builtinTool schema =
  case lookupField schema "type" of
    Just (String typeName)
      | isBuiltinToolType typeName -> Just schema
    _ -> Nothing

-- | The custom-tool form of a tool marked as a custom tool.
--
-- A tool whose provider extras carry @type = "custom_tool"@ becomes
-- @{"type": "custom", "name": ..., "description": ...}@. The optional @format@
-- of the extras is carried over when it is present.
customTool :: BaseTool -> Maybe Value
customTool tool =
  case baseToolExtras tool of
    Just extras ->
      case lookupField extras "type" of
        Just (String "custom_tool") ->
          Just
            ( object
                ( [ "type" .= ("custom" :: Text)
                  , "name" .= baseToolName tool
                  , "description" .= baseToolDescription tool
                  ]
                    <> formatField extras
                )
            )
        _ -> Nothing
    Nothing -> Nothing
  where
    formatField extras =
      case lookupField extras "format" of
        Just format -> ["format" .= format]
        Nothing -> []

-- | A text description, when it is not empty.
optionalText :: Text -> Maybe Text
optionalText text =
  if Text.null text then Nothing else Just text
