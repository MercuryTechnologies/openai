-- | @\/v1\/decisions@
module OpenAI.V1.Decisions
    ( -- * Main types
      CreateDecision(..)
    , _CreateDecision
    , Decision(..)
      -- * Other types
    , InputItem(..)
    , Role(..)
    , Phase(..)
    , Status(..)
    , ContentPart(..)
    , ImageDetail(..)
    , PromptCacheBreakpoint(..)
    , PromptCacheBreakpointMode(..)
    , Question(..)
    , Choice(..)
    , ChoiceValue(..)
    , Level(..)
    , Answer(..)
    , ChoiceProbability(..)
    , LevelProbability(..)
    , Usage(..)
    , InputTokensDetails(..)
    , OutputTokensDetails(..)
    , PromptCacheOptions(..)
    , PromptCacheMode(..)
    , PromptCacheTTL(..)
      -- * Servant
    , API
    ) where

import OpenAI.Prelude hiding (Input(..), input)
import OpenAI.V1.Models (Model)

-- | Image detail level
data ImageDetail
    = ImageDetail_Low
    | ImageDetail_High
    | ImageDetail_Auto
    | ImageDetail_Original
    deriving stock (Eq, Generic, Show)

imageDetailOptions :: Options
imageDetailOptions =
    aesonOptions
        { constructorTagModifier = stripPrefix "ImageDetail_" }

instance FromJSON ImageDetail where
    parseJSON = genericParseJSON imageDetailOptions

instance ToJSON ImageDetail where
    toJSON = genericToJSON imageDetailOptions

-- | Mode of an explicit prompt cache breakpoint
data PromptCacheBreakpointMode = PromptCacheBreakpointMode_Explicit
    deriving stock (Eq, Generic, Show)

promptCacheBreakpointModeOptions :: Options
promptCacheBreakpointModeOptions =
    aesonOptions
        { constructorTagModifier = stripPrefix "PromptCacheBreakpointMode_"
        , tagSingleConstructors = True
        }

instance FromJSON PromptCacheBreakpointMode where
    parseJSON = genericParseJSON promptCacheBreakpointModeOptions

instance ToJSON PromptCacheBreakpointMode where
    toJSON = genericToJSON promptCacheBreakpointModeOptions

-- | Marks the end of a reusable prompt prefix
data PromptCacheBreakpoint = PromptCacheBreakpoint
    { mode :: PromptCacheBreakpointMode
    } deriving stock (Eq, Generic, Show)

instance FromJSON PromptCacheBreakpoint where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON PromptCacheBreakpoint where
    toJSON = genericToJSON aesonOptions

-- | Content parts for input items and question instructions
--
-- User messages accept @Input_Text@, @Input_Image@, and @Input_JSON@.
-- Developer and system messages accept only @Input_Text@.  Assistant messages
-- accept @Output_Text@ and @Refusal@.  Tool call outputs accept @Input_Text@
-- and @Input_Image@.  Question instructions accept @Input_Text@,
-- @Input_Image@, and @Input_JSON@, without prompt cache breakpoints.
data ContentPart
    = Input_Text
        { text :: Text
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    | Input_Image
        { image_url :: Text
        , detail :: Maybe ImageDetail
        , prompt_cache_breakpoint :: Maybe PromptCacheBreakpoint
        }
    | Input_JSON
        { data_ :: Value
        }
    | Output_Text
        { text :: Text
        }
    | Refusal
        { refusal :: Text
        }
    deriving stock (Eq, Generic, Show)

contentPartOptions :: Options
contentPartOptions =
    aesonOptions
        { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
        , tagSingleConstructors = True
        }

instance FromJSON ContentPart where
    parseJSON = genericParseJSON contentPartOptions

instance ToJSON ContentPart where
    toJSON = genericToJSON contentPartOptions

instance IsString ContentPart where
    fromString string =
        Input_Text{ text = fromString string, prompt_cache_breakpoint = Nothing }

-- | Role of an input message
data Role = User | Developer | System | Assistant
    deriving stock (Eq, Generic, Show)

instance FromJSON Role where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Role where
    toJSON = genericToJSON aesonOptions

-- | Phase of an assistant message
data Phase = Phase_Commentary | Phase_Final_Answer
    deriving stock (Eq, Generic, Show)

phaseOptions :: Options
phaseOptions = aesonOptions{ constructorTagModifier = stripPrefix "Phase_" }

instance FromJSON Phase where
    parseJSON = genericParseJSON phaseOptions

instance ToJSON Phase where
    toJSON = genericToJSON phaseOptions

-- | Status of a tool call or tool call output
data Status = Status_In_Progress | Status_Completed | Status_Incomplete
    deriving stock (Eq, Generic, Show)

statusOptions :: Options
statusOptions = aesonOptions{ constructorTagModifier = stripPrefix "Status_" }

instance FromJSON Status where
    parseJSON = genericParseJSON statusOptions

instance ToJSON Status where
    toJSON = genericToJSON statusOptions

-- | An item of shared evidence for every question
data InputItem
    = Item_Message
        { role :: Role
        , content :: Vector ContentPart
        , phase :: Maybe Phase
        }
    | Item_Function_Call
        { id :: Maybe Text
        , call_id :: Text
        , namespace :: Maybe Text
        , name :: Text
        , arguments :: Text
        , status :: Maybe Status
        }
    | Item_Function_Call_Output
        { id :: Maybe Text
        , call_id :: Text
        , output :: Vector ContentPart
        , status :: Maybe Status
        }
    | Item_Custom_Tool_Call
        { id :: Maybe Text
        , call_id :: Text
        , namespace :: Maybe Text
        , name :: Text
        , input :: Text
        , status :: Maybe Status
        }
    | Item_Custom_Tool_Call_Output
        { id :: Maybe Text
        , call_id :: Text
        , output :: Vector ContentPart
        , status :: Maybe Status
        }
    deriving stock (Eq, Generic, Show)

inputItemOptions :: Options
inputItemOptions =
    aesonOptions
        { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
        , tagSingleConstructors = True
        , constructorTagModifier = stripPrefix "Item_"
        }

instance FromJSON InputItem where
    parseJSON = genericParseJSON inputItemOptions

instance ToJSON InputItem where
    toJSON = genericToJSON inputItemOptions

-- | A value a choice question can select
data ChoiceValue = ChoiceValue_Text Text | ChoiceValue_Bool Bool
    deriving stock (Eq, Generic, Show)

instance FromJSON ChoiceValue where
    parseJSON (Bool bool) = pure (ChoiceValue_Bool bool)
    parseJSON value = fmap ChoiceValue_Text (parseJSON value)

instance ToJSON ChoiceValue where
    toJSON (ChoiceValue_Text text) = toJSON text
    toJSON (ChoiceValue_Bool bool) = toJSON bool

instance IsString ChoiceValue where
    fromString string = ChoiceValue_Text (fromString string)

-- | An option for a choice question
data Choice = Choice
    { value :: ChoiceValue
    , description :: Maybe Text
    } deriving stock (Eq, Generic, Show)

instance FromJSON Choice where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Choice where
    toJSON = genericToJSON aesonOptions

-- | A level of a score question, ordered from lowest to highest
data Level = Level
    { label :: Text
    , description :: Maybe Text
    } deriving stock (Eq, Generic, Show)

instance FromJSON Level where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Level where
    toJSON = genericToJSON aesonOptions

-- | A question about the input
data Question
    = Question_Predicate
        { name :: Maybe Text
        , instructions :: Vector ContentPart
        }
    | Question_Choice
        { name :: Maybe Text
        , instructions :: Vector ContentPart
        , choices :: Vector Choice
        }
    | Question_Score
        { name :: Maybe Text
        , instructions :: Vector ContentPart
        , levels :: Vector Level
        }
    deriving stock (Eq, Generic, Show)

questionOptions :: Options
questionOptions =
    aesonOptions
        { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
        , tagSingleConstructors = True
        , constructorTagModifier = stripPrefix "Question_"
        }

instance FromJSON Question where
    parseJSON = genericParseJSON questionOptions

instance ToJSON Question where
    toJSON = genericToJSON questionOptions

-- | Probability of one choice
data ChoiceProbability = ChoiceProbability
    { probability :: Double
    , value :: ChoiceValue
    } deriving stock (Eq, Generic, Show)

instance FromJSON ChoiceProbability where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON ChoiceProbability where
    toJSON = genericToJSON aesonOptions

-- | Probability of one score level
data LevelProbability = LevelProbability
    { label :: Text
    , probability :: Double
    , value :: Natural
    -- ^ Index of the level
    } deriving stock (Eq, Generic, Show)

instance FromJSON LevelProbability where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON LevelProbability where
    toJSON = genericToJSON aesonOptions

-- | The answer to one question
data Answer
    = Answer_Predicate
        { name :: Maybe Text
        , probability :: Double
        }
    | Answer_Choice
        { name :: Maybe Text
        , choice :: ChoiceValue
        , confidence :: Double
        , choice_probabilities :: Vector ChoiceProbability
        }
    | Answer_Score
        { name :: Maybe Text
        , score :: Double
        , confidence :: Double
        , score_probabilities :: Vector LevelProbability
        }
    | Answer_Refusal
        { name :: Maybe Text
        }
    deriving stock (Eq, Generic, Show)

answerOptions :: Options
answerOptions =
    aesonOptions
        { sumEncoding = TaggedObject{ tagFieldName = "type", contentsFieldName = "" }
        , tagSingleConstructors = True
        , constructorTagModifier = stripPrefix "Answer_"
        , fieldLabelModifier = stripPrefix "choice_" . stripPrefix "score_"
        }

instance FromJSON Answer where
    parseJSON = genericParseJSON answerOptions

instance ToJSON Answer where
    toJSON = genericToJSON answerOptions

-- | Input token details
data InputTokensDetails = InputTokensDetails
    { cached_tokens :: Natural
    , cache_write_tokens :: Natural
    } deriving stock (Eq, Generic, Show)

instance FromJSON InputTokensDetails where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON InputTokensDetails where
    toJSON = genericToJSON aesonOptions

-- | Output token details
data OutputTokensDetails = OutputTokensDetails
    { reasoning_tokens :: Natural
    } deriving stock (Eq, Generic, Show)

instance FromJSON OutputTokensDetails where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON OutputTokensDetails where
    toJSON = genericToJSON aesonOptions

-- | Token usage for a decision request
data Usage = Usage
    { input_tokens :: Natural
    , input_tokens_details :: InputTokensDetails
    , output_tokens :: Natural
    , output_tokens_details :: OutputTokensDetails
    , total_tokens :: Natural
    } deriving stock (Eq, Generic, Show)

instance FromJSON Usage where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Usage where
    toJSON = genericToJSON aesonOptions

-- | Whether OpenAI creates an implicit prompt cache breakpoint
data PromptCacheMode = PromptCacheMode_Implicit | PromptCacheMode_Explicit
    deriving stock (Eq, Generic, Show)

promptCacheModeOptions :: Options
promptCacheModeOptions =
    aesonOptions{ constructorTagModifier = stripPrefix "PromptCacheMode_" }

instance FromJSON PromptCacheMode where
    parseJSON = genericParseJSON promptCacheModeOptions

instance ToJSON PromptCacheMode where
    toJSON = genericToJSON promptCacheModeOptions

-- | Minimum lifetime of prompt cache breakpoints
data PromptCacheTTL = PromptCacheTTL_30m
    deriving stock (Eq, Generic, Show)

promptCacheTTLOptions :: Options
promptCacheTTLOptions =
    aesonOptions
        { constructorTagModifier = stripPrefix "PromptCacheTTL_"
        , tagSingleConstructors = True
        }

instance FromJSON PromptCacheTTL where
    parseJSON = genericParseJSON promptCacheTTLOptions

instance ToJSON PromptCacheTTL where
    toJSON = genericToJSON promptCacheTTLOptions

-- | Prompt caching options
data PromptCacheOptions = PromptCacheOptions
    { mode :: Maybe PromptCacheMode
    , ttl :: Maybe PromptCacheTTL
    } deriving stock (Eq, Generic, Show)

instance FromJSON PromptCacheOptions where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON PromptCacheOptions where
    toJSON = genericToJSON aesonOptions

-- | Request body for @\/v1\/decisions@
data CreateDecision = CreateDecision
    { model :: Model
    , input :: Vector InputItem
    , questions :: Vector Question
    , prompt_cache_key :: Maybe Text
    , prompt_cache_options :: Maybe PromptCacheOptions
    , safety_identifier :: Maybe Text
    } deriving stock (Generic, Show)

instance FromJSON CreateDecision where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON CreateDecision where
    toJSON = genericToJSON aesonOptions

-- | Default `CreateDecision`
_CreateDecision :: CreateDecision
_CreateDecision = CreateDecision
    { prompt_cache_key = Nothing
    , prompt_cache_options = Nothing
    , safety_identifier = Nothing
    }

-- | Response body for @\/v1\/decisions@
data Decision = Decision
    { answers :: Vector Answer
    -- ^ Answers in question order
    , model :: Model
    , usage :: Usage
    } deriving stock (Generic, Show)

instance FromJSON Decision where
    parseJSON = genericParseJSON aesonOptions

instance ToJSON Decision where
    toJSON = genericToJSON aesonOptions

-- | Servant API
type API =
        "decisions"
    :>  ReqBody '[JSON] CreateDecision
    :>  Post '[JSON] Decision
