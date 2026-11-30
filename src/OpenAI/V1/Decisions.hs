-- | @\/v1\/decisions@
module OpenAI.V1.Decisions
    ( CreateDecision(..)
    , _CreateDecision
    , Decision(..)
    , DecisionInput(..)
    , DecisionInputItem(..)
    , DecisionInputPart(..)
    , DecisionInputText(..)
    , DecisionTextContent(..)
    , DecisionUserContent(..)
    , DecisionAssistantContent(..)
    , DecisionAssistantContentPart(..)
    , DecisionToolOutput(..)
    , DecisionToolOutputPart(..)
    , DecisionItemStatus(..)
    , DecisionAssistantPhase(..)
    , DecisionImageDetail(..)
    , DecisionQuestion(..)
    , DecisionQuestionInstructions(..)
    , DecisionQuestionInputPart(..)
    , DecisionChoiceOption(..)
    , DecisionChoiceValue(..)
    , DecisionScoreLevel(..)
    , DecisionAnswer(..)
    , DecisionChoiceProbability(..)
    , DecisionScoreProbability(..)
    , DecisionUsage(..)
    , DecisionInputTokensDetails(..)
    , DecisionOutputTokensDetails(..)
    , PromptCacheBreakpoint(..)
    , PromptCacheBreakpointMode(..)
    , PromptCacheOptions(..)
    , PromptCacheMode(..)
    , PromptCacheTTL(..)
    , API
    ) where

import Data.Aeson ((.:), (.:?), (.=))
import OpenAI.Prelude hiding (input)
import OpenAI.V1.Models (Model)

import qualified Data.Aeson as Aeson

-- | Input shared by all questions in a decision request.
data DecisionInput
    = DecisionInputText Text
    | DecisionInputItems (Vector DecisionInputItem)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionInput where
    parseJSON (String text) = pure (DecisionInputText text)
    parseJSON value         = DecisionInputItems <$> parseJSON value

instance ToJSON DecisionInput where
    toJSON (DecisionInputText text)   = toJSON text
    toJSON (DecisionInputItems items) = toJSON items

-- | Message content for developer and system messages.
data DecisionTextContent
    = DecisionTextContentText Text
    | DecisionTextContentParts (Vector DecisionInputText)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionTextContent where
    parseJSON (String text) = pure (DecisionTextContentText text)
    parseJSON value         = DecisionTextContentParts <$> parseJSON value

instance ToJSON DecisionTextContent where
    toJSON (DecisionTextContentText text)   = toJSON text
    toJSON (DecisionTextContentParts parts) = toJSON parts

-- | A text input part. Developer and system messages only accept this part.
data DecisionInputText = DecisionInputTextPart
    { text                    :: Text
    , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
    } deriving stock (Eq, Generic, Show)

decisionInputTextOptions :: Options
decisionInputTextOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = const "input_text"
    }

instance FromJSON DecisionInputText where
    parseJSON = genericParseJSON decisionInputTextOptions

instance ToJSON DecisionInputText where
    toJSON = genericToJSON decisionInputTextOptions

-- | Message content for user messages.
data DecisionUserContent
    = DecisionUserContentText Text
    | DecisionUserContentParts (Vector DecisionInputPart)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionUserContent where
    parseJSON (String text) = pure (DecisionUserContentText text)
    parseJSON value         = DecisionUserContentParts <$> parseJSON value

instance ToJSON DecisionUserContent where
    toJSON (DecisionUserContentText text)   = toJSON text
    toJSON (DecisionUserContentParts parts) = toJSON parts

-- | Content parts accepted in shared input messages.
data DecisionInputPart
    = DecisionInputPartText
        { text                    :: Text
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    | DecisionInputPartImage
        { image_url               :: Text
        , detail                  :: Maybe DecisionImageDetail
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    | DecisionInputPartJSON
        { json_data :: Value
        }
    deriving stock (Eq, Generic, Show)

decisionInputPartOptions :: Options
decisionInputPartOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = decisionInputPartTag
    , fieldLabelModifier = decisionJSONField
    }

decisionInputPartTag :: String -> String
decisionInputPartTag "DecisionInputPartText"  = "input_text"
decisionInputPartTag "DecisionInputPartImage" = "input_image"
decisionInputPartTag "DecisionInputPartJSON"  = "input_json"
decisionInputPartTag other                    = other

decisionJSONField :: String -> String
decisionJSONField "json_data" = "data"
decisionJSONField other       = other

instance FromJSON DecisionInputPart where
    parseJSON = genericParseJSON decisionInputPartOptions

instance ToJSON DecisionInputPart where
    toJSON = genericToJSON decisionInputPartOptions

-- | Content of an assistant message used as decision evidence.
data DecisionAssistantContent
    = DecisionAssistantContentText Text
    | DecisionAssistantContentParts (Vector DecisionAssistantContentPart)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionAssistantContent where
    parseJSON (String text) = pure (DecisionAssistantContentText text)
    parseJSON value         = DecisionAssistantContentParts <$> parseJSON value

instance ToJSON DecisionAssistantContent where
    toJSON (DecisionAssistantContentText text)   = toJSON text
    toJSON (DecisionAssistantContentParts parts) = toJSON parts

data DecisionAssistantContentPart
    = DecisionAssistantOutputText { text :: Text }
    | DecisionAssistantRefusal { refusal :: Text }
    deriving stock (Eq, Generic, Show)

decisionAssistantContentPartOptions :: Options
decisionAssistantContentPartOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = decisionAssistantContentPartTag
    }

decisionAssistantContentPartTag :: String -> String
decisionAssistantContentPartTag "DecisionAssistantOutputText" = "output_text"
decisionAssistantContentPartTag "DecisionAssistantRefusal"    = "refusal"
decisionAssistantContentPartTag other                          = other

instance FromJSON DecisionAssistantContentPart where
    parseJSON = genericParseJSON decisionAssistantContentPartOptions

instance ToJSON DecisionAssistantContentPart where
    toJSON = genericToJSON decisionAssistantContentPartOptions

-- | Output from a function or custom tool call.
data DecisionToolOutput
    = DecisionToolOutputText Text
    | DecisionToolOutputParts (Vector DecisionToolOutputPart)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionToolOutput where
    parseJSON (String text) = pure (DecisionToolOutputText text)
    parseJSON value         = DecisionToolOutputParts <$> parseJSON value

instance ToJSON DecisionToolOutput where
    toJSON (DecisionToolOutputText text)   = toJSON text
    toJSON (DecisionToolOutputParts parts) = toJSON parts

data DecisionToolOutputPart
    = DecisionToolOutputPartText
        { text                    :: Text
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    | DecisionToolOutputPartImage
        { image_url               :: Text
        , detail                  :: Maybe DecisionImageDetail
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    deriving stock (Eq, Generic, Show)

decisionToolOutputPartOptions :: Options
decisionToolOutputPartOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = decisionToolOutputPartTag
    }

decisionToolOutputPartTag :: String -> String
decisionToolOutputPartTag "DecisionToolOutputPartText"  = "input_text"
decisionToolOutputPartTag "DecisionToolOutputPartImage" = "input_image"
decisionToolOutputPartTag other                         = other

instance FromJSON DecisionToolOutputPart where
    parseJSON = genericParseJSON decisionToolOutputPartOptions

instance ToJSON DecisionToolOutputPart where
    toJSON = genericToJSON decisionToolOutputPartOptions

data DecisionInputItem
    = DecisionInputUserMessage
        { user_content :: DecisionUserContent
        }
    | DecisionInputDeveloperMessage
        { developer_content :: DecisionTextContent
        }
    | DecisionInputSystemMessage
        { system_content :: DecisionTextContent
        }
    | DecisionInputAssistantMessage
        { assistant_content :: DecisionAssistantContent
        , assistant_phase   :: Maybe DecisionAssistantPhase
        }
    | DecisionInputFunctionCall
        { function_arguments :: Text
        , function_call_id   :: Text
        , function_name      :: Text
        , function_id        :: Maybe Text
        , function_namespace :: Maybe Text
        , function_status    :: Maybe DecisionItemStatus
        }
    | DecisionInputFunctionCallOutput
        { function_output_call_id :: Text
        , function_output         :: DecisionToolOutput
        , function_output_id      :: Maybe Text
        , function_output_status  :: Maybe DecisionItemStatus
        }
    | DecisionInputCustomToolCall
        { custom_call_id   :: Text
        , custom_input     :: Text
        , custom_name      :: Text
        , custom_id        :: Maybe Text
        , custom_namespace :: Maybe Text
        , custom_status    :: Maybe DecisionItemStatus
        }
    | DecisionInputCustomToolCallOutput
        { custom_output_call_id :: Text
        , custom_output         :: DecisionToolOutput
        , custom_output_id      :: Maybe Text
        , custom_output_status  :: Maybe DecisionItemStatus
        }
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionInputItem where
    parseJSON = Aeson.withObject "DecisionInputItem" $ \object -> do
        itemType <- object .: "type"
        case itemType :: Text of
            "message" -> do
                role <- object .: "role"
                case role :: Text of
                    "user" -> DecisionInputUserMessage <$> object .: "content"
                    "developer" -> DecisionInputDeveloperMessage <$> object .: "content"
                    "system" -> DecisionInputSystemMessage <$> object .: "content"
                    "assistant" -> DecisionInputAssistantMessage
                        <$> object .: "content"
                        <*> object .:? "phase"
                    _ -> fail "Unknown decision input message role"
            "function_call" -> DecisionInputFunctionCall
                <$> object .: "arguments"
                <*> object .: "call_id"
                <*> object .: "name"
                <*> object .:? "id"
                <*> object .:? "namespace"
                <*> object .:? "status"
            "function_call_output" -> DecisionInputFunctionCallOutput
                <$> object .: "call_id"
                <*> object .: "output"
                <*> object .:? "id"
                <*> object .:? "status"
            "custom_tool_call" -> DecisionInputCustomToolCall
                <$> object .: "call_id"
                <*> object .: "input"
                <*> object .: "name"
                <*> object .:? "id"
                <*> object .:? "namespace"
                <*> object .:? "status"
            "custom_tool_call_output" -> DecisionInputCustomToolCallOutput
                <$> object .: "call_id"
                <*> object .: "output"
                <*> object .:? "id"
                <*> object .:? "status"
            _ -> fail "Unknown decision input item type"

instance ToJSON DecisionInputItem where
    toJSON DecisionInputUserMessage{..} = Aeson.object
        [ "type" .= ("message" :: Text)
        , "role" .= ("user" :: Text)
        , "content" .= user_content
        ]
    toJSON DecisionInputDeveloperMessage{..} = Aeson.object
        [ "type" .= ("message" :: Text)
        , "role" .= ("developer" :: Text)
        , "content" .= developer_content
        ]
    toJSON DecisionInputSystemMessage{..} = Aeson.object
        [ "type" .= ("message" :: Text)
        , "role" .= ("system" :: Text)
        , "content" .= system_content
        ]
    toJSON DecisionInputAssistantMessage{..} = Aeson.object $
        [ "type" .= ("message" :: Text)
        , "role" .= ("assistant" :: Text)
        , "content" .= assistant_content
        ] <> maybe [] (\value -> ["phase" .= value]) assistant_phase
    toJSON DecisionInputFunctionCall{..} = Aeson.object $
        [ "type" .= ("function_call" :: Text)
        , "arguments" .= function_arguments
        , "call_id" .= function_call_id
        , "name" .= function_name
        ]
        <> maybe [] (\value -> ["id" .= value]) function_id
        <> maybe [] (\value -> ["namespace" .= value]) function_namespace
        <> maybe [] (\value -> ["status" .= value]) function_status
    toJSON DecisionInputFunctionCallOutput{..} = Aeson.object $
        [ "type" .= ("function_call_output" :: Text)
        , "call_id" .= function_output_call_id
        , "output" .= function_output
        ]
        <> maybe [] (\value -> ["id" .= value]) function_output_id
        <> maybe [] (\value -> ["status" .= value]) function_output_status
    toJSON DecisionInputCustomToolCall{..} = Aeson.object $
        [ "type" .= ("custom_tool_call" :: Text)
        , "call_id" .= custom_call_id
        , "input" .= custom_input
        , "name" .= custom_name
        ]
        <> maybe [] (\value -> ["id" .= value]) custom_id
        <> maybe [] (\value -> ["namespace" .= value]) custom_namespace
        <> maybe [] (\value -> ["status" .= value]) custom_status
    toJSON DecisionInputCustomToolCallOutput{..} = Aeson.object $
        [ "type" .= ("custom_tool_call_output" :: Text)
        , "call_id" .= custom_output_call_id
        , "output" .= custom_output
        ]
        <> maybe [] (\value -> ["id" .= value]) custom_output_id
        <> maybe [] (\value -> ["status" .= value]) custom_output_status

data DecisionItemStatus
    = DecisionItemStatusInProgress
    | DecisionItemStatusCompleted
    | DecisionItemStatusIncomplete
    deriving stock (Eq, Generic, Show)

decisionItemStatusOptions :: Options
decisionItemStatusOptions = aesonOptions
    { constructorTagModifier = decisionItemStatusTag }

decisionItemStatusTag :: String -> String
decisionItemStatusTag "DecisionItemStatusInProgress" = "in_progress"
decisionItemStatusTag "DecisionItemStatusCompleted"  = "completed"
decisionItemStatusTag "DecisionItemStatusIncomplete" = "incomplete"
decisionItemStatusTag other                          = other

instance FromJSON DecisionItemStatus where
    parseJSON = genericParseJSON decisionItemStatusOptions

instance ToJSON DecisionItemStatus where
    toJSON = genericToJSON decisionItemStatusOptions

data DecisionAssistantPhase
    = DecisionAssistantPhaseCommentary
    | DecisionAssistantPhaseFinalAnswer
    deriving stock (Eq, Generic, Show)

decisionAssistantPhaseOptions :: Options
decisionAssistantPhaseOptions = aesonOptions
    { constructorTagModifier = decisionAssistantPhaseTag }

decisionAssistantPhaseTag :: String -> String
decisionAssistantPhaseTag "DecisionAssistantPhaseCommentary" = "commentary"
decisionAssistantPhaseTag "DecisionAssistantPhaseFinalAnswer" = "final_answer"
decisionAssistantPhaseTag other = other

instance FromJSON DecisionAssistantPhase where
    parseJSON = genericParseJSON decisionAssistantPhaseOptions

instance ToJSON DecisionAssistantPhase where
    toJSON = genericToJSON decisionAssistantPhaseOptions

data DecisionImageDetail
    = DecisionImageDetailLow
    | DecisionImageDetailHigh
    | DecisionImageDetailAuto
    | DecisionImageDetailOriginal
    deriving stock (Eq, Generic, Show)

decisionImageDetailOptions :: Options
decisionImageDetailOptions = aesonOptions
    { constructorTagModifier = stripPrefix "DecisionImageDetail" }

instance FromJSON DecisionImageDetail where
    parseJSON = genericParseJSON decisionImageDetailOptions

instance ToJSON DecisionImageDetail where
    toJSON = genericToJSON decisionImageDetailOptions

-- | Instructions for one question.
data DecisionQuestionInstructions
    = DecisionQuestionInstructionsText Text
    | DecisionQuestionInstructionsParts (Vector DecisionQuestionInputPart)
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionQuestionInstructions where
    parseJSON (String text) = pure (DecisionQuestionInstructionsText text)
    parseJSON value = DecisionQuestionInstructionsParts <$> parseJSON value

instance ToJSON DecisionQuestionInstructions where
    toJSON (DecisionQuestionInstructionsText text)   = toJSON text
    toJSON (DecisionQuestionInstructionsParts parts) = toJSON parts

-- | Content parts accepted in question-specific instructions. Prompt cache
-- breakpoints are intentionally unavailable here.
data DecisionQuestionInputPart
    = DecisionQuestionInputText { text :: Text }
    | DecisionQuestionInputImage
        { image_url :: Text
        , detail    :: Maybe DecisionImageDetail
        }
    | DecisionQuestionInputJSON { json_data :: Value }
    deriving stock (Eq, Generic, Show)

decisionQuestionInputPartOptions :: Options
decisionQuestionInputPartOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = decisionQuestionInputPartTag
    , fieldLabelModifier = decisionJSONField
    }

decisionQuestionInputPartTag :: String -> String
decisionQuestionInputPartTag "DecisionQuestionInputText"  = "input_text"
decisionQuestionInputPartTag "DecisionQuestionInputImage" = "input_image"
decisionQuestionInputPartTag "DecisionQuestionInputJSON"  = "input_json"
decisionQuestionInputPartTag other                        = other

instance FromJSON DecisionQuestionInputPart where
    parseJSON = genericParseJSON decisionQuestionInputPartOptions

instance ToJSON DecisionQuestionInputPart where
    toJSON = genericToJSON decisionQuestionInputPartOptions

data DecisionChoiceValue
    = DecisionChoiceText Text
    | DecisionChoiceBool Bool
    deriving stock (Eq, Generic, Show)

instance FromJSON DecisionChoiceValue where
    parseJSON (String text) = pure (DecisionChoiceText text)
    parseJSON (Bool value) = pure (DecisionChoiceBool value)
    parseJSON _ = fail "Decision choice values must be strings or booleans"

instance ToJSON DecisionChoiceValue where
    toJSON (DecisionChoiceText text)  = toJSON text
    toJSON (DecisionChoiceBool value) = toJSON value

data DecisionChoiceOption = DecisionChoiceOption
    { value       :: DecisionChoiceValue
    , description :: Maybe Text
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data DecisionScoreLevel = DecisionScoreLevel
    { label       :: Text
    , description :: Maybe Text
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data DecisionQuestion
    = DecisionQuestionPredicate
        { instructions :: DecisionQuestionInstructions
        , name         :: Maybe Text
        }
    | DecisionQuestionChoice
        { choices      :: Vector DecisionChoiceOption
        , instructions :: DecisionQuestionInstructions
        , name         :: Maybe Text
        }
    | DecisionQuestionScore
        { instructions :: DecisionQuestionInstructions
        , levels       :: Vector DecisionScoreLevel
        , name         :: Maybe Text
        }
    deriving stock (Eq, Generic, Show)

decisionQuestionOptions :: Options
decisionQuestionOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = stripPrefix "DecisionQuestion"
    }

instance FromJSON DecisionQuestion where
    parseJSON = genericParseJSON decisionQuestionOptions

instance ToJSON DecisionQuestion where
    toJSON = genericToJSON decisionQuestionOptions

data DecisionChoiceProbability = DecisionChoiceProbability
    { probability :: Double
    , value       :: DecisionChoiceValue
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data DecisionScoreProbability = DecisionScoreProbability
    { label       :: Text
    , probability :: Double
    , value       :: Natural
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data DecisionAnswer
    = DecisionAnswerPredicate
        { name        :: Maybe Text
        , probability :: Double
        }
    | DecisionAnswerChoice
        { choice               :: DecisionChoiceValue
        , confidence           :: Double
        , name                 :: Maybe Text
        , choice_probabilities :: Vector DecisionChoiceProbability
        }
    | DecisionAnswerScore
        { confidence          :: Double
        , name                :: Maybe Text
        , score_probabilities :: Vector DecisionScoreProbability
        , score               :: Double
        }
    | DecisionAnswerRefusal
        { name :: Maybe Text
        }
    deriving stock (Eq, Generic, Show)

decisionAnswerOptions :: Options
decisionAnswerOptions = aesonOptions
    { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
    , tagSingleConstructors = True
    , constructorTagModifier = stripPrefix "DecisionAnswer"
    , fieldLabelModifier = decisionAnswerField
    }

decisionAnswerField :: String -> String
decisionAnswerField "choice_probabilities" = "probabilities"
decisionAnswerField "score_probabilities"  = "probabilities"
decisionAnswerField other                  = other

instance FromJSON DecisionAnswer where
    parseJSON = genericParseJSON decisionAnswerOptions

instance ToJSON DecisionAnswer where
    toJSON = genericToJSON decisionAnswerOptions

data DecisionInputTokensDetails = DecisionInputTokensDetails
    { cache_write_tokens :: Natural
    , cached_tokens      :: Natural
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

newtype DecisionOutputTokensDetails = DecisionOutputTokensDetails
    { reasoning_tokens :: Natural
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data DecisionUsage = DecisionUsage
    { input_tokens          :: Natural
    , input_tokens_details  :: DecisionInputTokensDetails
    , output_tokens         :: Natural
    , output_tokens_details :: DecisionOutputTokensDetails
    , total_tokens          :: Natural
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data Decision = Decision
    { answers :: Vector DecisionAnswer
    , model   :: Model
    , usage   :: DecisionUsage
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data PromptCacheBreakpointMode = PromptCacheBreakpointModeExplicit
    deriving stock (Eq, Generic, Show)

promptCacheBreakpointModeOptions :: Options
promptCacheBreakpointModeOptions = aesonOptions
    { constructorTagModifier = stripPrefix "PromptCacheBreakpointMode" }

instance FromJSON PromptCacheBreakpointMode where
    parseJSON = genericParseJSON promptCacheBreakpointModeOptions

instance ToJSON PromptCacheBreakpointMode where
    toJSON = genericToJSON promptCacheBreakpointModeOptions

newtype PromptCacheBreakpoint = PromptCacheBreakpoint
    { mode :: PromptCacheBreakpointMode
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data PromptCacheMode
    = PromptCacheModeImplicit
    | PromptCacheModeExplicit
    deriving stock (Eq, Generic, Show)

promptCacheModeOptions :: Options
promptCacheModeOptions = aesonOptions
    { constructorTagModifier = stripPrefix "PromptCacheMode" }

instance FromJSON PromptCacheMode where
    parseJSON = genericParseJSON promptCacheModeOptions

instance ToJSON PromptCacheMode where
    toJSON = genericToJSON promptCacheModeOptions

data PromptCacheTTL = PromptCacheTTL_30m
    deriving stock (Eq, Generic, Show)

promptCacheTTLOptions :: Options
promptCacheTTLOptions = aesonOptions
    { constructorTagModifier = stripPrefix "PromptCacheTTL_" }

instance FromJSON PromptCacheTTL where
    parseJSON = genericParseJSON promptCacheTTLOptions

instance ToJSON PromptCacheTTL where
    toJSON = genericToJSON promptCacheTTLOptions

data PromptCacheOptions = PromptCacheOptions
    { mode :: Maybe PromptCacheMode
    , ttl  :: Maybe PromptCacheTTL
    } deriving stock (Eq, Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

data CreateDecision = CreateDecision
    { input                :: DecisionInput
    , model                :: Model
    , questions            :: Vector DecisionQuestion
    , prompt_cache_key     :: Maybe Text
    , prompt_cache_options :: Maybe PromptCacheOptions
    , safety_identifier    :: Maybe Text
    } deriving stock (Generic, Show)
      deriving anyclass (FromJSON, ToJSON)

_CreateDecision :: CreateDecision
_CreateDecision = CreateDecision
    { prompt_cache_key = Nothing
    , prompt_cache_options = Nothing
    , safety_identifier = Nothing
    }

type API = "decisions" :> ReqBody '[JSON] CreateDecision :> Post '[JSON] Decision
