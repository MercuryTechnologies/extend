-- | Classify endpoints for the Extend API (@2026-02-09@).
module Extend.V20260209.Classify
  ( -- * Types
    ClassifierRef (..),
    ClassifierSummary (..),
    ClassifierVersionSummary (..),
    ClassifyOutput (..),
    ClassifyRequest (..),
    CreateClassifyRunRequest (..),
    BatchClassifyRunInput (..),
    CreateBatchClassifyRunRequest (..),
    ClassifyRun (..),
    ClassifyRunSummary (..),

    -- * Servant API
    ClassifyAPI,
    classifyFile,
    createClassifyRun,
    getClassifyRun,
    cancelClassifyRun,
    deleteClassifyRun,
    listClassifyRuns,
    createBatchClassifyRuns,
  )
where

import qualified Data.Aeson as Aeson
import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Common

-- | Reference to an existing classifier with optional version and partial config override.
data ClassifierRef = ClassifierRef
  { classifierRefId :: Text,
    classifierRefVersion :: Maybe Text,
    classifierRefOverrideConfig :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifierRef where
  parseJSON = withObject "ClassifierRef" $ \v ->
    ClassifierRef
      <$> v .: "id"
      <*> v .:? "version"
      <*> v .:? "overrideConfig"

instance ToJSON ClassifierRef where
  toJSON ClassifierRef {..} =
    Aeson.object $
      ["id" .= classifierRefId]
        <> catMaybes
          [ ("version" .=) <$> classifierRefVersion,
            ("overrideConfig" .=) <$> classifierRefOverrideConfig
          ]

-- | Summary representation of a classifier.
data ClassifierSummary = ClassifierSummary
  { classifierSummaryId :: Text,
    classifierSummaryName :: Text,
    classifierSummaryCreatedAt :: UTCTime,
    classifierSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifierSummary where
  parseJSON = withObject "ClassifierSummary" $ \v ->
    ClassifierSummary
      <$> v .: "id"
      <*> v .: "name"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ClassifierSummary where
  toJSON ClassifierSummary {..} =
    Aeson.object
      [ "object" .= ("classifier" :: Text),
        "id" .= classifierSummaryId,
        "name" .= classifierSummaryName,
        "createdAt" .= classifierSummaryCreatedAt,
        "updatedAt" .= classifierSummaryUpdatedAt
      ]

-- | Summary representation of a classifier version.
data ClassifierVersionSummary = ClassifierVersionSummary
  { classifierVersionSummaryId :: Text,
    classifierVersionSummaryDescription :: Maybe Text,
    classifierVersionSummaryVersion :: Text,
    classifierVersionSummaryClassifierId :: Text,
    classifierVersionSummaryCreatedAt :: UTCTime,
    classifierVersionSummaryCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifierVersionSummary where
  parseJSON = withObject "ClassifierVersionSummary" $ \v ->
    ClassifierVersionSummary
      <$> v .: "id"
      <*> v .:? "description"
      <*> v .: "version"
      <*> v .: "classifierId"
      <*> v .: "createdAt"
      <*> v .:? "createdBy"

instance ToJSON ClassifierVersionSummary where
  toJSON ClassifierVersionSummary {..} =
    Aeson.object
      [ "object" .= ("classifier_version" :: Text),
        "id" .= classifierVersionSummaryId,
        "description" .= classifierVersionSummaryDescription,
        "version" .= classifierVersionSummaryVersion,
        "classifierId" .= classifierVersionSummaryClassifierId,
        "createdAt" .= classifierVersionSummaryCreatedAt,
        "createdBy" .= classifierVersionSummaryCreatedBy
      ]

-- | Classification output produced by a classify run.
data ClassifyOutput = ClassifyOutput
  { classifyOutputId :: Text,
    classifyOutputType :: Text,
    classifyOutputConfidence :: Scientific,
    classifyOutputInsights :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifyOutput where
  parseJSON = withObject "ClassifyOutput" $ \v ->
    ClassifyOutput
      <$> v .: "id"
      <*> v .: "type"
      <*> v .: "confidence"
      <*> v .:? "insights"

instance ToJSON ClassifyOutput where
  toJSON ClassifyOutput {..} =
    Aeson.object $
      [ "id" .= classifyOutputId,
        "type" .= classifyOutputType,
        "confidence" .= classifyOutputConfidence
      ]
        <> catMaybes [("insights" .=) <$> classifyOutputInsights]

-- | Request payload for synchronous classification (@POST /classify@).
data ClassifyRequest = ClassifyRequest
  { classifyRequestClassifier :: Maybe ClassifierRef,
    classifyRequestConfig :: Maybe Value,
    classifyRequestFile :: FileInput,
    classifyRequestMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifyRequest where
  parseJSON = withObject "ClassifyRequest" $ \v ->
    ClassifyRequest
      <$> v .:? "classifier"
      <*> v .:? "config"
      <*> v .: "file"
      <*> v .:? "metadata"

instance ToJSON ClassifyRequest where
  toJSON ClassifyRequest {..} =
    Aeson.object $
      ["file" .= classifyRequestFile]
        <> catMaybes
          [ ("classifier" .=) <$> classifyRequestClassifier,
            ("config" .=) <$> classifyRequestConfig,
            ("metadata" .=) <$> classifyRequestMetadata
          ]

-- | Request payload for asynchronous classification (@POST /classify_runs@).
data CreateClassifyRunRequest = CreateClassifyRunRequest
  { createClassifyRunClassifier :: Maybe ClassifierRef,
    createClassifyRunConfig :: Maybe Value,
    createClassifyRunFile :: FileInput,
    createClassifyRunPriority :: Maybe Int,
    createClassifyRunMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateClassifyRunRequest where
  parseJSON = withObject "CreateClassifyRunRequest" $ \v ->
    CreateClassifyRunRequest
      <$> v .:? "classifier"
      <*> v .:? "config"
      <*> v .: "file"
      <*> v .:? "priority"
      <*> v .:? "metadata"

instance ToJSON CreateClassifyRunRequest where
  toJSON CreateClassifyRunRequest {..} =
    Aeson.object $
      ["file" .= createClassifyRunFile]
        <> catMaybes
          [ ("classifier" .=) <$> createClassifyRunClassifier,
            ("config" .=) <$> createClassifyRunConfig,
            ("priority" .=) <$> createClassifyRunPriority,
            ("metadata" .=) <$> createClassifyRunMetadata
          ]

-- | Single input item for @POST /classify_runs/batch@.
data BatchClassifyRunInput = BatchClassifyRunInput
  { batchClassifyRunInputFile :: FileInput,
    batchClassifyRunInputMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchClassifyRunInput where
  parseJSON = withObject "BatchClassifyRunInput" $ \v ->
    BatchClassifyRunInput
      <$> v .: "file"
      <*> v .:? "metadata"

instance ToJSON BatchClassifyRunInput where
  toJSON BatchClassifyRunInput {..} =
    Aeson.object $
      ["file" .= batchClassifyRunInputFile]
        <> catMaybes [("metadata" .=) <$> batchClassifyRunInputMetadata]

-- | Request payload for @POST /classify_runs/batch@.
data CreateBatchClassifyRunRequest = CreateBatchClassifyRunRequest
  { createBatchClassifyRunClassifier :: ClassifierRef,
    createBatchClassifyRunInputs :: [BatchClassifyRunInput],
    createBatchClassifyRunPriority :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchClassifyRunRequest where
  parseJSON = withObject "CreateBatchClassifyRunRequest" $ \v ->
    CreateBatchClassifyRunRequest
      <$> v .: "classifier"
      <*> v .: "inputs"
      <*> v .:? "priority"

instance ToJSON CreateBatchClassifyRunRequest where
  toJSON CreateBatchClassifyRunRequest {..} =
    Aeson.object $
      [ "classifier" .= createBatchClassifyRunClassifier,
        "inputs" .= createBatchClassifyRunInputs
      ]
        <> catMaybes [("priority" .=) <$> createBatchClassifyRunPriority]

-- | Full classify run returned by @POST /classify@, @POST /classify_runs@,
-- @GET /classify_runs/{id}@, and @POST /classify_runs/{id}/cancel@.
data ClassifyRun = ClassifyRun
  { classifyRunId :: Text,
    classifyRunStatus :: ProcessorRunStatus,
    classifyRunOutput :: Maybe ClassifyOutput,
    classifyRunClassifier :: Maybe ClassifierSummary,
    classifyRunClassifierVersion :: Maybe ClassifierVersionSummary,
    classifyRunInitialOutput :: Maybe ClassifyOutput,
    classifyRunReviewedOutput :: Maybe ClassifyOutput,
    classifyRunFailureReason :: Maybe Text,
    classifyRunFailureMessage :: Maybe Text,
    classifyRunMetadata :: Maybe (Map Text Value),
    classifyRunReviewed :: Bool,
    classifyRunEdited :: Bool,
    classifyRunConfig :: Maybe Value,
    classifyRunFile :: Maybe FileSummary,
    classifyRunParseRunId :: Maybe Text,
    classifyRunDashboardUrl :: Text,
    classifyRunUsage :: Maybe RunUsage,
    classifyRunCreatedAt :: UTCTime,
    classifyRunUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifyRun where
  parseJSON = withObject "ClassifyRun" $ \v ->
    ClassifyRun
      <$> v .: "id"
      <*> v .: "status"
      <*> v .:? "output"
      <*> v .:? "classifier"
      <*> v .:? "classifierVersion"
      <*> v .:? "initialOutput"
      <*> v .:? "reviewedOutput"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .: "reviewed"
      <*> v .: "edited"
      <*> v .:? "config"
      <*> v .:? "file"
      <*> v .:? "parseRunId"
      <*> v .: "dashboardUrl"
      <*> v .:? "usage"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ClassifyRun where
  toJSON ClassifyRun {..} =
    Aeson.object
      [ "object" .= ("classify_run" :: Text),
        "id" .= classifyRunId,
        "status" .= classifyRunStatus,
        "output" .= classifyRunOutput,
        "classifier" .= classifyRunClassifier,
        "classifierVersion" .= classifyRunClassifierVersion,
        "initialOutput" .= classifyRunInitialOutput,
        "reviewedOutput" .= classifyRunReviewedOutput,
        "failureReason" .= classifyRunFailureReason,
        "failureMessage" .= classifyRunFailureMessage,
        "metadata" .= classifyRunMetadata,
        "reviewed" .= classifyRunReviewed,
        "edited" .= classifyRunEdited,
        "config" .= classifyRunConfig,
        "file" .= classifyRunFile,
        "parseRunId" .= classifyRunParseRunId,
        "dashboardUrl" .= classifyRunDashboardUrl,
        "usage" .= classifyRunUsage,
        "createdAt" .= classifyRunCreatedAt,
        "updatedAt" .= classifyRunUpdatedAt
      ]

-- | Summary representation of a classify run returned by @GET /classify_runs@.
data ClassifyRunSummary = ClassifyRunSummary
  { classifyRunSummaryId :: Text,
    classifyRunSummaryClassifier :: Maybe ClassifierSummary,
    classifyRunSummaryClassifierVersion :: Maybe ClassifierVersionSummary,
    classifyRunSummaryStatus :: ProcessorRunStatus,
    classifyRunSummaryFailureReason :: Maybe Text,
    classifyRunSummaryFailureMessage :: Maybe Text,
    classifyRunSummaryMetadata :: Maybe (Map Text Value),
    classifyRunSummaryReviewed :: Bool,
    classifyRunSummaryEdited :: Bool,
    classifyRunSummaryFile :: Maybe FileSummary,
    classifyRunSummaryParseRunId :: Maybe Text,
    classifyRunSummaryDashboardUrl :: Text,
    classifyRunSummaryUsage :: Maybe RunUsage,
    classifyRunSummaryCreatedAt :: UTCTime,
    classifyRunSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ClassifyRunSummary where
  parseJSON = withObject "ClassifyRunSummary" $ \v ->
    ClassifyRunSummary
      <$> v .: "id"
      <*> v .:? "classifier"
      <*> v .:? "classifierVersion"
      <*> v .: "status"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .: "reviewed"
      <*> v .: "edited"
      <*> v .:? "file"
      <*> v .:? "parseRunId"
      <*> v .: "dashboardUrl"
      <*> v .:? "usage"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON ClassifyRunSummary where
  toJSON ClassifyRunSummary {..} =
    Aeson.object
      [ "object" .= ("classify_run" :: Text),
        "id" .= classifyRunSummaryId,
        "classifier" .= classifyRunSummaryClassifier,
        "classifierVersion" .= classifyRunSummaryClassifierVersion,
        "status" .= classifyRunSummaryStatus,
        "failureReason" .= classifyRunSummaryFailureReason,
        "failureMessage" .= classifyRunSummaryFailureMessage,
        "metadata" .= classifyRunSummaryMetadata,
        "reviewed" .= classifyRunSummaryReviewed,
        "edited" .= classifyRunSummaryEdited,
        "file" .= classifyRunSummaryFile,
        "parseRunId" .= classifyRunSummaryParseRunId,
        "dashboardUrl" .= classifyRunSummaryDashboardUrl,
        "usage" .= classifyRunSummaryUsage,
        "createdAt" .= classifyRunSummaryCreatedAt,
        "updatedAt" .= classifyRunSummaryUpdatedAt
      ]

-- | Servant API for @2026-02-09@ classify endpoints.
type ClassifyAPI =
  "classify"
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> ReqBody '[JSON] ClassifyRequest
    :> Post '[JSON] ClassifyRun
    :<|> "classify_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateClassifyRunRequest
      :> Post '[JSON] ClassifyRun
    :<|> "classify_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] ClassifyRun
    :<|> "classify_runs"
      :> Capture "id" Text
      :> "cancel"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Post '[JSON] ClassifyRun
    :<|> "classify_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse
    :<|> "classify_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "status" ProcessorRunStatus
      :> QueryParam "classifierId" Text
      :> QueryParam "batchId" Text
      :> QueryParam "sourceId" Text
      :> QueryParam "source" Text
      :> QueryParam "fileNameContains" Text
      :> QueryParam "sortBy" SortBy
      :> QueryParam "sortDir" SortDir
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse ClassifyRunSummary)
    :<|> "classify_runs"
      :> "batch"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateBatchClassifyRunRequest
      :> Post '[JSON] BatchRun

classifyAPI :: Proxy ClassifyAPI
classifyAPI = Proxy

classifyFileClient :: Text -> Text -> Maybe WorkspaceId -> ClassifyRequest -> ClientM ClassifyRun
createClassifyRunClient :: Text -> Text -> Maybe WorkspaceId -> CreateClassifyRunRequest -> ClientM ClassifyRun
getClassifyRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM ClassifyRun
cancelClassifyRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM ClassifyRun
deleteClassifyRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM DeleteResponse
listClassifyRunsClient ::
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
  ClientM (ListResponse ClassifyRunSummary)
createBatchClassifyRunsClient :: Text -> Text -> Maybe WorkspaceId -> CreateBatchClassifyRunRequest -> ClientM BatchRun
classifyFileClient
  :<|> createClassifyRunClient
  :<|> getClassifyRunClient
  :<|> cancelClassifyRunClient
  :<|> deleteClassifyRunClient
  :<|> listClassifyRunsClient
  :<|> createBatchClassifyRunsClient = client classifyAPI

-- | Classify a file synchronously (@POST /classify@).
classifyFile :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> ClassifyRequest -> ClientM ClassifyRun
classifyFile (ApiToken token) (ApiVersion version) mWs req =
  classifyFileClient ("Bearer " <> token) version mWs req

-- | Start an asynchronous classify run (@POST /classify_runs@).
createClassifyRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateClassifyRunRequest -> ClientM ClassifyRun
createClassifyRun (ApiToken token) (ApiVersion version) mWs req =
  createClassifyRunClient ("Bearer " <> token) version mWs req

-- | Fetch a classify run by ID (@GET /classify_runs/{id}@).
getClassifyRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM ClassifyRun
getClassifyRun (ApiToken token) (ApiVersion version) mWs runId =
  getClassifyRunClient runId ("Bearer " <> token) version mWs

-- | Cancel an in-progress classify run (@POST /classify_runs/{id}/cancel@).
cancelClassifyRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM ClassifyRun
cancelClassifyRun (ApiToken token) (ApiVersion version) mWs runId =
  cancelClassifyRunClient runId ("Bearer " <> token) version mWs

-- | Delete a classify run (@DELETE /classify_runs/{id}@).
deleteClassifyRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM DeleteResponse
deleteClassifyRun (ApiToken token) (ApiVersion version) mWs runId =
  deleteClassifyRunClient runId ("Bearer " <> token) version mWs

-- | List classify runs (@GET /classify_runs@).
listClassifyRuns ::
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
  ClientM (ListResponse ClassifyRunSummary)
listClassifyRuns (ApiToken token) (ApiVersion version) mWs status classifierId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize =
  listClassifyRunsClient ("Bearer " <> token) version mWs status classifierId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize

-- | Start a batch of classify runs (@POST /classify_runs/batch@).
createBatchClassifyRuns :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateBatchClassifyRunRequest -> ClientM BatchRun
createBatchClassifyRuns (ApiToken token) (ApiVersion version) mWs req =
  createBatchClassifyRunsClient ("Bearer " <> token) version mWs req
