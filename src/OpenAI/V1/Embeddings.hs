-- | @\/v1\/embeddings@
module OpenAI.V1.Embeddings
    ( -- * Main types
      CreateEmbeddings(..)
    , _CreateEmbeddings
    , CreateEmbeddingsResponse(..)
    , EmbeddingObject(..)
      -- * Other types
    , EncodingFormat(..)
    , EmbeddingUsage(..)
    , OneOrMany(..)
      -- * Servant
    , API
    ) where

import           Control.Applicative ((<|>))

import           OpenAI.Prelude
import           OpenAI.V1.Models    (Model)

-- | A value accepted either on its own or as a non-empty JSON array.
data OneOrMany a
    = One a
    | Many (NonEmpty a)
    deriving stock (Generic, Show)

instance FromJSON a => FromJSON (OneOrMany a) where
    parseJSON value = (One <$> parseJSON value) <|> (Many <$> parseJSON value)

instance ToJSON a => ToJSON (OneOrMany a) where
    toJSON (One value)   = toJSON value
    toJSON (Many values) = toJSON values

-- | The format to return the embeddings in
data EncodingFormat = Float | Base64
    deriving stock (Generic, Show)

instance FromJSON EncodingFormat where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON EncodingFormat where
    toJSON = genericToJSON aesonOptions

-- | Request body for @\/v1\/embeddings@
data CreateEmbeddings = CreateEmbeddings
    { input           :: OneOrMany Text
    , model           :: Model
    , encoding_format :: Maybe EncodingFormat
    , dimensions      :: Maybe Natural
    , user            :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Default `CreateEmbeddings`
_CreateEmbeddings :: CreateEmbeddings
_CreateEmbeddings = CreateEmbeddings
    { encoding_format = Nothing
    , dimensions = Nothing
    , user = Nothing
    }

-- | Response body for @\/v1\/embeddings@.
data CreateEmbeddingsResponse = CreateEmbeddingsResponse
    { data_  :: Vector EmbeddingObject
    , model  :: Model
    , object :: Text
    , usage  :: EmbeddingUsage
    } deriving stock (Generic, Show)

instance FromJSON CreateEmbeddingsResponse where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON CreateEmbeddingsResponse where
    toJSON = genericToJSON aesonOptions

-- | Token usage for an embeddings request.
data EmbeddingUsage = EmbeddingUsage
    { prompt_tokens :: Natural
    , total_tokens  :: Natural
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | The embedding object
data EmbeddingObject = EmbbeddingObject
    { index     :: Natural
    , embedding :: Vector Double
    , object    :: Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

-- | Servant API
type API =
        "embeddings"
    :>  ReqBody '[JSON] CreateEmbeddings
    :>  Post '[JSON] CreateEmbeddingsResponse
