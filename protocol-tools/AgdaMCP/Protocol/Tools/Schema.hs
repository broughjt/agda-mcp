{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Tools.Schema (codecSchema, schemaKeywords) where

import Autodocodec (Bounds (..), HasCodec, StringBounds (..))
import Autodocodec.Schema (
  JSONSchema (..),
  KeyRequirement (..),
  ObjectSchema (..),
  jsonSchemaViaCodec,
 )
import Data.Aeson (Object, ToJSON, Value (String), (.=))
import Data.Aeson.Key qualified as Key
import Data.Map (Map)
import Data.Text (Text)

-- Alright, you, like me when I was looking into this, might need a short primer
-- on JSON Schemas to make sense of the following mess.
--
-- JSON Schema is a standard maintained here: https://json-schema.org/. Roughly
-- (I only looked into this enough to write this and not any more than that), a
-- JSON Schema is itself a JSON object that contains key-value pairs that
-- describe the expected shape of some set of JSON values. The keys in the
-- schema object are called "keywords". Apparently there are many kinds
-- (https://json-schema.org/draft/2020-12/json-schema-core#name-json-schema-objects-and-key),
-- but the ones we care about are:
--
-- - assertions, which constrain a value. Examples include @type@, @const@,
--   @enum@, @maximum@, @required@.
-- - applicators, which apply a schema to a part of a value. Examples include
--   @properties@, @items@, @additionalProperties@, @anyOf@, @oneOf@, @allOf@,
--   @$ref@.
-- - annotations, which only provide information and do not affect validation.
--   Examples include @description@, @title@, @default@, @examples@.
--
-- An MCP server provides the MCP client with a name, description, and input
-- schema (using JSON Schema) for each tool. The client then presents these to
-- the model. Inside the input schema, the @description@ keyword is used for
-- each parameter's documentation.
--
-- Okay great. The autodocodec-schema package we're using has a conversion from
-- a codec to @JSONSchema@, which works totally fine. However, its conversion
-- from @JSONSchema@ to JSON turns the documentation included in the codec into
-- the @$comment@ keyword, and the JSON Schema spec tells consumers not to use
-- @$comment@ for anything externally.
--
-- So, as a result, we need to write our own conversion from @JSONSchema@ to the
-- MCP package's @Schema@ type. Our conversion makes sure that documentation
-- becomes the @description@ annotation keyword and also makes sure that default
-- parameters become @default@ annotation keywords, since autodocodec-schema
-- leaves those out (there is a "TODO deal with the default value somehow"
-- comment in the source).
--
-- That's it, nothing worse than that, but probably this is more detail than you
-- wanted to know. A bit like this:
-- https://youtu.be/LIb3L4vKZ7U?si=hGbA_7Q-Cfnib8IL&t=872. "Every knowledge
-- about near and far ends up on your face".

codecSchema :: forall a. (HasCodec a) => Object
codecSchema = definitionsKeyword <> schemaKeywords schema
 where
  (definitions, schema) = hoistDefinitions $ jsonSchemaViaCodec @a
  definitionsKeyword
    | null definitions = mempty
    | otherwise = "$defs" .= fmap schemaKeywords definitions

-- autodocodec-schema puts each definition where its type is first used, but a
-- @#/$defs/@ reference is resolved from the root.
hoistDefinitions :: JSONSchema -> (Map Text JSONSchema, JSONSchema)
hoistDefinitions AnySchema = pure AnySchema
hoistDefinitions NullSchema = pure NullSchema
hoistDefinitions BoolSchema = pure BoolSchema
hoistDefinitions (StringSchema bounds) = pure $ StringSchema bounds
hoistDefinitions (IntegerSchema bounds) = pure $ IntegerSchema bounds
hoistDefinitions (NumberSchema bounds) = pure $ NumberSchema bounds
hoistDefinitions (ArraySchema items) = ArraySchema <$> hoistDefinitions items
hoistDefinitions (MapSchema values) = MapSchema <$> hoistDefinitions values
hoistDefinitions (ObjectSchema fields) = ObjectSchema <$> hoistObjectDefinitions fields
hoistDefinitions (ValueSchema value) = pure $ ValueSchema value
hoistDefinitions (AnyOfSchema choices) = AnyOfSchema <$> traverse hoistDefinitions choices
hoistDefinitions (OneOfSchema choices) = OneOfSchema <$> traverse hoistDefinitions choices
hoistDefinitions (CommentSchema comment schema) =
  CommentSchema comment <$> hoistDefinitions schema
hoistDefinitions (RefSchema name) = pure $ RefSchema name
hoistDefinitions (WithDefSchema definitions schema) =
  let (nested, definitions') = traverse hoistDefinitions definitions
      (outer, schema') = hoistDefinitions schema
   in (definitions' <> nested <> outer, schema')

hoistObjectDefinitions :: ObjectSchema -> (Map Text JSONSchema, ObjectSchema)
hoistObjectDefinitions ObjectAnySchema = pure ObjectAnySchema
hoistObjectDefinitions (ObjectKeySchema key requirement schema documentation) =
  (\schema' -> ObjectKeySchema key requirement schema' documentation)
    <$> hoistDefinitions schema
hoistObjectDefinitions (ObjectAllOfSchema parts) =
  ObjectAllOfSchema <$> traverse hoistObjectDefinitions parts
hoistObjectDefinitions (ObjectAnyOfSchema choices) =
  ObjectAnyOfSchema <$> traverse hoistObjectDefinitions choices
hoistObjectDefinitions (ObjectOneOfSchema choices) =
  ObjectOneOfSchema <$> traverse hoistObjectDefinitions choices

-- This roughly tracks the conversion from @JSONSchema@ to JSON here:
-- https://hackage.haskell.org/package/autodocodec-schema-0.2.0.2/docs/src/Autodocodec.Schema.html#line-87
schemaKeywords :: JSONSchema -> Object
schemaKeywords AnySchema = mempty
schemaKeywords NullSchema = "type" .= String "null"
schemaKeywords BoolSchema = "type" .= String "boolean"
schemaKeywords (StringSchema bounds) =
  "type" .= String "string"
    <> foldMap ("minLength" .=) (stringBoundsMinLength bounds)
    <> foldMap ("maxLength" .=) (stringBoundsMaxLength bounds)
schemaKeywords (IntegerSchema bounds) = "type" .= String "integer" <> boundsKeywords bounds
schemaKeywords (NumberSchema bounds) = "type" .= String "number" <> boundsKeywords bounds
schemaKeywords (ArraySchema items) =
  "type" .= String "array" <> "items" .= schemaKeywords items
schemaKeywords (MapSchema values) =
  "type" .= String "object" <> "additionalProperties" .= schemaKeywords values
schemaKeywords (ObjectSchema fields) = objectKeywords fields
schemaKeywords (ValueSchema value) = "const" .= value
schemaKeywords (AnyOfSchema choices) = "anyOf" .= fmap schemaKeywords choices
schemaKeywords (OneOfSchema choices) = "oneOf" .= fmap schemaKeywords choices
schemaKeywords (CommentSchema outer (CommentSchema inner schema)) =
  schemaKeywords $ CommentSchema (outer <> "\n" <> inner) schema
schemaKeywords (CommentSchema comment schema) =
  "description" .= comment <> schemaKeywords schema
schemaKeywords (RefSchema name) = "$ref" .= ("#/$defs/" <> name)
schemaKeywords (WithDefSchema definitions schema) =
  "$defs" .= fmap schemaKeywords definitions <> schemaKeywords schema

objectKeywords :: ObjectSchema -> Object
objectKeywords fields = "type" .= String "object" <> keywords
 where
  keywords = case (objectKeys fields, fields) of
    (Just keys, _) ->
      let required = [key | (key, Required, _, _) <- keys]
       in "properties" .= foldMap property keys
            <> if null required then mempty else "required" .= required
    (Nothing, ObjectAnyOfSchema choices) -> "anyOf" .= fmap objectKeywords choices
    (Nothing, ObjectOneOfSchema choices) -> "oneOf" .= fmap objectKeywords choices
    (Nothing, ObjectAllOfSchema parts) -> "allOf" .= fmap objectKeywords parts
    (Nothing, _) -> mempty

  property :: (Text, KeyRequirement, JSONSchema, Maybe Text) -> Object
  property (key, requirement, schema, documentation) =
    Key.fromText key
      .= ( defaultKeyword requirement
             <> schemaKeywords (maybe id CommentSchema documentation schema)
         )

  defaultKeyword :: KeyRequirement -> Object
  defaultKeyword Required = mempty
  defaultKeyword (Optional value) = foldMap ("default" .=) value

-- The keys of an object whose shape is fixed, which become one @properties@
-- keyword. An object holding a choice has no such list.
objectKeys ::
  ObjectSchema -> Maybe [(Text, KeyRequirement, JSONSchema, Maybe Text)]
objectKeys ObjectAnySchema = Just []
objectKeys (ObjectKeySchema key requirement schema documentation) =
  Just [(key, requirement, schema, documentation)]
objectKeys (ObjectAllOfSchema parts) = concat <$> traverse objectKeys parts
objectKeys (ObjectAnyOfSchema _) = Nothing
objectKeys (ObjectOneOfSchema _) = Nothing

boundsKeywords :: (ToJSON a) => Bounds a -> Object
boundsKeywords bounds =
  foldMap ("minimum" .=) (boundsLower bounds)
    <> foldMap ("maximum" .=) (boundsUpper bounds)
