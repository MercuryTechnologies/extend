-- | Extract endpoints for the Extend API (@2026-02-09@).
module Extend.V20260209.Extract
  ( -- * Types
    ExtractorRef (..),
    ExtractorSummary (..),
    ExtractorVersionSummary (..),
    ExtractionFieldResult (..),
    ExtractOutput (..),
    ExtractRequest (..),
    CreateExtractRunRequest (..),
    BatchExtractRunInput (..),
    CreateBatchExtractRunRequest (..),
    ExtractRun (..),
    ExtractRunSummary (..),

    -- * Servant API
    ExtractAPI,
    extractFile,
    createExtractRun,
    getExtractRun,
    cancelExtractRun,
    deleteExtractRun,
    listExtractRuns,
    createBatchExtractRuns,
  )
where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Common

-- | Reference to an existing extractor with optional version and partial config override.
data ExtractorRef = ExtractorRef
  { extractorRefId :: Text,
    extractorRefVersion :: Maybe Text,
    extractorRefOverrideConfig :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractorRef where
  parseJSON = withObject "ExtractorRef" $ \v ->
    ExtractorRef
      <$> v .: "id"
      <*> v .:? "version"
      <*> v .:? "overrideConfig"

instance ToJSON ExtractorRef where
  toJSON ExtractorRef {..} =
    Aeson.object $
      ["id" .= extractorRefId]
        <> catMaybes
          [ ("version" .=) <$> extractorRefVersion,
            ("overrideConfig" .=) <$> extractorRefOverrideConfig
          ]

-- | Summary representation of an extractor.
data ExtractorSummary = ExtractorSummary
  { extractorSummaryId :: Text,
    extractorSummaryName :: Text,
    extractorSummaryCreatedAt :: UTCTime,
    extractorSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractorSummary where
  parseJSON = withObject "ExtractorSummary" $ \v ->
    ExtractorSummary
      <$> v .: "id"
      <*> v .: "name"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ExtractorSummary where
  toJSON ExtractorSummary {..} =
    Aeson.object
      [ "object" .= ("extractor" :: Text),
        "id" .= extractorSummaryId,
        "name" .= extractorSummaryName,
        "createdAt" .= extractorSummaryCreatedAt,
        "updatedAt" .= extractorSummaryUpdatedAt
      ]

-- | Summary representation of an extractor version.
data ExtractorVersionSummary = ExtractorVersionSummary
  { extractorVersionSummaryId :: Text,
    extractorVersionSummaryDescription :: Maybe Text,
    extractorVersionSummaryVersion :: Text,
    extractorVersionSummaryExtractorId :: Text,
    extractorVersionSummaryCreatedAt :: UTCTime,
    extractorVersionSummaryCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractorVersionSummary where
  parseJSON = withObject "ExtractorVersionSummary" $ \v ->
    ExtractorVersionSummary
      <$> v .: "id"
      <*> v .:? "description"
      <*> v .: "version"
      <*> v .: "extractorId"
      <*> v .: "createdAt"
      <*> v .:? "createdBy"

instance ToJSON ExtractorVersionSummary where
  toJSON ExtractorVersionSummary {..} =
    Aeson.object
      [ "object" .= ("extractor_version" :: Text),
        "id" .= extractorVersionSummaryId,
        "description" .= extractorVersionSummaryDescription,
        "version" .= extractorVersionSummaryVersion,
        "extractorId" .= extractorVersionSummaryExtractorId,
        "createdAt" .= extractorVersionSummaryCreatedAt,
        "createdBy" .= extractorVersionSummaryCreatedBy
      ]

-- | Single field result in a legacy fields-array extraction output.
data ExtractionFieldResult = ExtractionFieldResult
  { extractionFieldResultId :: Text,
    extractionFieldResultType :: Text,
    extractionFieldResultValue :: Maybe Value,
    extractionFieldResultConfidence :: Maybe Double,
    extractionFieldResultSchema :: Maybe [Value],
    extractionFieldResultInsights :: Maybe [Value],
    extractionFieldResultReferences :: [Value],
    extractionFieldResultEnum :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractionFieldResult where
  parseJSON = withObject "ExtractionFieldResult" $ \v ->
    ExtractionFieldResult
      <$> v .: "id"
      <*> v .: "type"
      <*> v .:? "value"
      <*> v .:? "confidence"
      <*> v .:? "schema"
      <*> v .:? "insights"
      <*> v .: "references"
      <*> v .:? "enum"

instance ToJSON ExtractionFieldResult where
  toJSON ExtractionFieldResult {..} =
    Aeson.object $
      [ "id" .= extractionFieldResultId,
        "type" .= extractionFieldResultType,
        "value" .= extractionFieldResultValue,
        "references" .= extractionFieldResultReferences
      ]
        <> catMaybes
          [ ("confidence" .=) <$> extractionFieldResultConfidence,
            ("schema" .=) <$> extractionFieldResultSchema,
            ("insights" .=) <$> extractionFieldResultInsights,
            ("enum" .=) <$> extractionFieldResultEnum
          ]

-- | Extraction output supporting both the JSON-schema shape (@{value, metadata}@)
-- and the legacy fields-array map (@{fieldName: ExtractionFieldResult}@).
data ExtractOutput
  = ExtractOutputJson
      { extractOutputValue :: Value,
        extractOutputMetadata :: Maybe Value
      }
  | ExtractOutputLegacy
      { extractOutputFields :: Map Text ExtractionFieldResult
      }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractOutput where
  parseJSON val = withObject "ExtractOutput" parseOutput val
    where
      parseOutput obj
        | KeyMap.null obj = pure (ExtractOutputLegacy mempty)
        | otherwise =
            (ExtractOutputLegacy <$> parseJSON val)
              <|> parseJsonOutput obj
      parseJsonOutput obj = do
        let keys = Key.toText <$> KeyMap.keys obj
        if all (`elem` (["value", "metadata"] :: [Text])) keys
          then
            ExtractOutputJson
              <$> obj .: "value"
              <*> obj .:? "metadata"
          else fail "ExtractOutput must be either {value, metadata} or a legacy ExtractionFieldResult map"

instance ToJSON ExtractOutput where
  toJSON = \case
    ExtractOutputJson {..} ->
      Aeson.object $
        ["value" .= extractOutputValue]
          <> catMaybes [("metadata" .=) <$> extractOutputMetadata]
    ExtractOutputLegacy {..} -> toJSON extractOutputFields

-- | Request payload for synchronous extraction (@POST /extract@).
data ExtractRequest = ExtractRequest
  { extractRequestExtractor :: Maybe ExtractorRef,
    extractRequestConfig :: Maybe Value,
    extractRequestFile :: Maybe FileInput,
    extractRequestPackage :: Maybe MultiFileRunPackage,
    extractRequestMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractRequest where
  parseJSON = withObject "ExtractRequest" $ \v ->
    ExtractRequest
      <$> v .:? "extractor"
      <*> v .:? "config"
      <*> v .:? "file"
      <*> v .:? "package"
      <*> v .:? "metadata"

instance ToJSON ExtractRequest where
  toJSON ExtractRequest {..} =
    Aeson.object $
      catMaybes
        [ ("extractor" .=) <$> extractRequestExtractor,
          ("config" .=) <$> extractRequestConfig,
          ("file" .=) <$> extractRequestFile,
          ("package" .=) <$> extractRequestPackage,
          ("metadata" .=) <$> extractRequestMetadata
        ]

-- | Request payload for asynchronous extraction (@POST /extract_runs@).
data CreateExtractRunRequest = CreateExtractRunRequest
  { createExtractRunExtractor :: Maybe ExtractorRef,
    createExtractRunConfig :: Maybe Value,
    createExtractRunFile :: Maybe FileInput,
    createExtractRunPackage :: Maybe MultiFileRunPackage,
    createExtractRunPriority :: Maybe Int,
    createExtractRunMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateExtractRunRequest where
  parseJSON = withObject "CreateExtractRunRequest" $ \v ->
    CreateExtractRunRequest
      <$> v .:? "extractor"
      <*> v .:? "config"
      <*> v .:? "file"
      <*> v .:? "package"
      <*> v .:? "priority"
      <*> v .:? "metadata"

instance ToJSON CreateExtractRunRequest where
  toJSON CreateExtractRunRequest {..} =
    Aeson.object $
      catMaybes
        [ ("extractor" .=) <$> createExtractRunExtractor,
          ("config" .=) <$> createExtractRunConfig,
          ("file" .=) <$> createExtractRunFile,
          ("package" .=) <$> createExtractRunPackage,
          ("priority" .=) <$> createExtractRunPriority,
          ("metadata" .=) <$> createExtractRunMetadata
        ]

-- | Single input item for @POST /extract_runs/batch@.
data BatchExtractRunInput = BatchExtractRunInput
  { batchExtractRunInputFile :: FileInput,
    batchExtractRunInputMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchExtractRunInput where
  parseJSON = withObject "BatchExtractRunInput" $ \v ->
    BatchExtractRunInput
      <$> v .: "file"
      <*> v .:? "metadata"

instance ToJSON BatchExtractRunInput where
  toJSON BatchExtractRunInput {..} =
    Aeson.object $
      ["file" .= batchExtractRunInputFile]
        <> catMaybes [("metadata" .=) <$> batchExtractRunInputMetadata]

-- | Request payload for @POST /extract_runs/batch@.
data CreateBatchExtractRunRequest = CreateBatchExtractRunRequest
  { createBatchExtractRunExtractor :: ExtractorRef,
    createBatchExtractRunInputs :: [BatchExtractRunInput],
    createBatchExtractRunPriority :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchExtractRunRequest where
  parseJSON = withObject "CreateBatchExtractRunRequest" $ \v ->
    CreateBatchExtractRunRequest
      <$> v .: "extractor"
      <*> v .: "inputs"
      <*> v .:? "priority"

instance ToJSON CreateBatchExtractRunRequest where
  toJSON CreateBatchExtractRunRequest {..} =
    Aeson.object $
      [ "extractor" .= createBatchExtractRunExtractor,
        "inputs" .= createBatchExtractRunInputs
      ]
        <> catMaybes [("priority" .=) <$> createBatchExtractRunPriority]

-- | Full extract run returned by @POST /extract@, @POST /extract_runs@,
-- @GET /extract_runs/{id}@, and @POST /extract_runs/{id}/cancel@.
data ExtractRun = ExtractRun
  { extractRunId :: Text,
    extractRunStatus :: ProcessorRunStatus,
    extractRunOutput :: Maybe ExtractOutput,
    extractRunInitialOutput :: Maybe ExtractOutput,
    extractRunReviewedOutput :: Maybe ExtractOutput,
    extractRunFailureReason :: Maybe Text,
    extractRunFailureMessage :: Maybe Text,
    extractRunMetadata :: Maybe (Map Text Value),
    extractRunReviewed :: Bool,
    extractRunEdited :: Bool,
    extractRunEdits :: Maybe Value,
    extractRunConfig :: Maybe Value,
    extractRunExtractor :: Maybe ExtractorSummary,
    extractRunExtractorVersion :: Maybe ExtractorVersionSummary,
    extractRunFile :: Maybe FileSummary,
    extractRunFiles :: Maybe [FileSummary],
    extractRunParseRunId :: Maybe Text,
    extractRunDashboardUrl :: Text,
    extractRunUsage :: Maybe RunUsage,
    extractRunCreatedAt :: UTCTime,
    extractRunUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractRun where
  parseJSON = withObject "ExtractRun" $ \v ->
    ExtractRun
      <$> v .: "id"
      <*> v .: "status"
      <*> v .:? "output"
      <*> v .:? "initialOutput"
      <*> v .:? "reviewedOutput"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .: "reviewed"
      <*> v .: "edited"
      <*> v .:? "edits"
      <*> v .:? "config"
      <*> v .:? "extractor"
      <*> v .:? "extractorVersion"
      <*> v .:? "file"
      <*> v .:? "files"
      <*> v .:? "parseRunId"
      <*> v .: "dashboardUrl"
      <*> v .:? "usage"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ExtractRun where
  toJSON ExtractRun {..} =
    Aeson.object
      [ "object" .= ("extract_run" :: Text),
        "id" .= extractRunId,
        "status" .= extractRunStatus,
        "output" .= extractRunOutput,
        "initialOutput" .= extractRunInitialOutput,
        "reviewedOutput" .= extractRunReviewedOutput,
        "failureReason" .= extractRunFailureReason,
        "failureMessage" .= extractRunFailureMessage,
        "metadata" .= extractRunMetadata,
        "reviewed" .= extractRunReviewed,
        "edited" .= extractRunEdited,
        "edits" .= extractRunEdits,
        "config" .= extractRunConfig,
        "extractor" .= extractRunExtractor,
        "extractorVersion" .= extractRunExtractorVersion,
        "file" .= extractRunFile,
        "files" .= extractRunFiles,
        "parseRunId" .= extractRunParseRunId,
        "dashboardUrl" .= extractRunDashboardUrl,
        "usage" .= extractRunUsage,
        "createdAt" .= extractRunCreatedAt,
        "updatedAt" .= extractRunUpdatedAt
      ]

-- | Summary representation of an extract run returned by @GET /extract_runs@.
data ExtractRunSummary = ExtractRunSummary
  { extractRunSummaryId :: Text,
    extractRunSummaryExtractor :: Maybe ExtractorSummary,
    extractRunSummaryExtractorVersion :: Maybe ExtractorVersionSummary,
    extractRunSummaryStatus :: ProcessorRunStatus,
    extractRunSummaryFailureReason :: Maybe Text,
    extractRunSummaryFailureMessage :: Maybe Text,
    extractRunSummaryMetadata :: Maybe (Map Text Value),
    extractRunSummaryReviewed :: Bool,
    extractRunSummaryEdited :: Bool,
    extractRunSummaryFile :: Maybe FileSummary,
    extractRunSummaryFiles :: Maybe [FileSummary],
    extractRunSummaryParseRunId :: Maybe Text,
    extractRunSummaryDashboardUrl :: Text,
    extractRunSummaryUsage :: Maybe RunUsage,
    extractRunSummaryCreatedAt :: UTCTime,
    extractRunSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ExtractRunSummary where
  parseJSON = withObject "ExtractRunSummary" $ \v ->
    ExtractRunSummary
      <$> v .: "id"
      <*> v .:? "extractor"
      <*> v .:? "extractorVersion"
      <*> v .: "status"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .: "reviewed"
      <*> v .: "edited"
      <*> v .:? "file"
      <*> v .:? "files"
      <*> v .:? "parseRunId"
      <*> v .: "dashboardUrl"
      <*> v .:? "usage"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ExtractRunSummary where
  toJSON ExtractRunSummary {..} =
    Aeson.object
      [ "object" .= ("extract_run" :: Text),
        "id" .= extractRunSummaryId,
        "extractor" .= extractRunSummaryExtractor,
        "extractorVersion" .= extractRunSummaryExtractorVersion,
        "status" .= extractRunSummaryStatus,
        "failureReason" .= extractRunSummaryFailureReason,
        "failureMessage" .= extractRunSummaryFailureMessage,
        "metadata" .= extractRunSummaryMetadata,
        "reviewed" .= extractRunSummaryReviewed,
        "edited" .= extractRunSummaryEdited,
        "file" .= extractRunSummaryFile,
        "files" .= extractRunSummaryFiles,
        "parseRunId" .= extractRunSummaryParseRunId,
        "dashboardUrl" .= extractRunSummaryDashboardUrl,
        "usage" .= extractRunSummaryUsage,
        "createdAt" .= extractRunSummaryCreatedAt,
        "updatedAt" .= extractRunSummaryUpdatedAt
      ]

-- | Servant API for @2026-02-09@ extract endpoints.
type ExtractAPI =
  "extract"
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> ReqBody '[JSON] ExtractRequest
    :> Post '[JSON] ExtractRun
    :<|> "extract_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateExtractRunRequest
      :> Post '[JSON] ExtractRun
    :<|> "extract_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] ExtractRun
    :<|> "extract_runs"
      :> Capture "id" Text
      :> "cancel"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Post '[JSON] ExtractRun
    :<|> "extract_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse
    :<|> "extract_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "status" ProcessorRunStatus
      :> QueryParam "extractorId" Text
      :> QueryParam "batchId" Text
      :> QueryParam "sourceId" Text
      :> QueryParam "source" Text
      :> QueryParam "fileNameContains" Text
      :> QueryParam "sortBy" SortBy
      :> QueryParam "sortDir" SortDir
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse ExtractRunSummary)
    :<|> "extract_runs"
      :> "batch"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateBatchExtractRunRequest
      :> Post '[JSON] BatchRun

extractAPI :: Proxy ExtractAPI
extractAPI = Proxy

extractFileClient :: Text -> Text -> Maybe WorkspaceId -> ExtractRequest -> ClientM ExtractRun
createExtractRunClient :: Text -> Text -> Maybe WorkspaceId -> CreateExtractRunRequest -> ClientM ExtractRun
getExtractRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM ExtractRun
cancelExtractRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM ExtractRun
deleteExtractRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM DeleteResponse
listExtractRunsClient ::
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe ProcessorRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SortBy ->
  Maybe SortDir ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse ExtractRunSummary)
createBatchExtractRunsClient :: Text -> Text -> Maybe WorkspaceId -> CreateBatchExtractRunRequest -> ClientM BatchRun
extractFileClient
  :<|> createExtractRunClient
  :<|> getExtractRunClient
  :<|> cancelExtractRunClient
  :<|> deleteExtractRunClient
  :<|> listExtractRunsClient
  :<|> createBatchExtractRunsClient = client extractAPI

-- | Extract structured data from a file synchronously (@POST /extract@).
extractFile :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> ExtractRequest -> ClientM ExtractRun
extractFile (ApiToken token) (ApiVersion version) mWs req =
  extractFileClient ("Bearer " <> token) version mWs req

-- | Start an asynchronous extract run (@POST /extract_runs@).
createExtractRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateExtractRunRequest -> ClientM ExtractRun
createExtractRun (ApiToken token) (ApiVersion version) mWs req =
  createExtractRunClient ("Bearer " <> token) version mWs req

-- | Fetch an extract run by ID (@GET /extract_runs/{id}@).
getExtractRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM ExtractRun
getExtractRun (ApiToken token) (ApiVersion version) mWs runId =
  getExtractRunClient runId ("Bearer " <> token) version mWs

-- | Cancel an in-progress extract run (@POST /extract_runs/{id}/cancel@).
cancelExtractRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM ExtractRun
cancelExtractRun (ApiToken token) (ApiVersion version) mWs runId =
  cancelExtractRunClient runId ("Bearer " <> token) version mWs

-- | Delete an extract run (@DELETE /extract_runs/{id}@).
deleteExtractRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM DeleteResponse
deleteExtractRun (ApiToken token) (ApiVersion version) mWs runId =
  deleteExtractRunClient runId ("Bearer " <> token) version mWs

-- | List extract runs (@GET /extract_runs@).
listExtractRuns ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  Maybe ProcessorRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SortBy ->
  Maybe SortDir ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse ExtractRunSummary)
listExtractRuns (ApiToken token) (ApiVersion version) mWs status extractorId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize =
  listExtractRunsClient ("Bearer " <> token) version mWs status extractorId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize

-- | Start a batch of extract runs (@POST /extract_runs/batch@).
createBatchExtractRuns :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateBatchExtractRunRequest -> ClientM BatchRun
createBatchExtractRuns (ApiToken token) (ApiVersion version) mWs req =
  createBatchExtractRunsClient ("Bearer " <> token) version mWs req
