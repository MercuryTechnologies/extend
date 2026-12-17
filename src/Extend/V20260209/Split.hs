-- | Split endpoints for the Extend API (@2026-02-09@).
module Extend.V20260209.Split
  ( -- * Types
    SplitterRef (..),
    SplitterSummary (..),
    SplitterVersionSummary (..),
    SplitConfidence (..),
    SplitSegment (..),
    SplitOutput (..),
    SplitRequest (..),
    CreateSplitRunRequest (..),
    BatchSplitRunInput (..),
    CreateBatchSplitRunRequest (..),
    SplitRun (..),
    SplitRunSummary (..),

    -- * Servant API
    SplitAPI,
    splitFile,
    createSplitRun,
    getSplitRun,
    cancelSplitRun,
    deleteSplitRun,
    listSplitRuns,
    createBatchSplitRuns,
  )
where

import Data.Aeson (withText)
import qualified Data.Aeson as Aeson
import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Common

-- | Reference to an existing splitter with optional version and partial config override.
data SplitterRef = SplitterRef
  { splitterRefId :: Text,
    splitterRefVersion :: Maybe Text,
    splitterRefOverrideConfig :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitterRef where
  parseJSON = withObject "SplitterRef" $ \v ->
    SplitterRef
      <$> v .: "id"
      <*> v .:? "version"
      <*> v .:? "overrideConfig"

instance ToJSON SplitterRef where
  toJSON SplitterRef {..} =
    Aeson.object $
      ["id" .= splitterRefId]
        <> catMaybes
          [ ("version" .=) <$> splitterRefVersion,
            ("overrideConfig" .=) <$> splitterRefOverrideConfig
          ]

-- | Summary representation of a splitter.
data SplitterSummary = SplitterSummary
  { splitterSummaryId :: Text,
    splitterSummaryName :: Text,
    splitterSummaryCreatedAt :: UTCTime,
    splitterSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitterSummary where
  parseJSON = withObject "SplitterSummary" $ \v ->
    SplitterSummary
      <$> v .: "id"
      <*> v .: "name"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON SplitterSummary where
  toJSON SplitterSummary {..} =
    Aeson.object
      [ "object" .= ("splitter" :: Text),
        "id" .= splitterSummaryId,
        "name" .= splitterSummaryName,
        "createdAt" .= splitterSummaryCreatedAt,
        "updatedAt" .= splitterSummaryUpdatedAt
      ]

-- | Summary representation of a splitter version.
data SplitterVersionSummary = SplitterVersionSummary
  { splitterVersionSummaryId :: Text,
    splitterVersionSummaryDescription :: Maybe Text,
    splitterVersionSummaryVersion :: Text,
    splitterVersionSummarySplitterId :: Text,
    splitterVersionSummaryCreatedAt :: UTCTime,
    splitterVersionSummaryCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitterVersionSummary where
  parseJSON = withObject "SplitterVersionSummary" $ \v ->
    SplitterVersionSummary
      <$> v .: "id"
      <*> v .:? "description"
      <*> v .: "version"
      <*> v .: "splitterId"
      <*> v .: "createdAt"
      <*> v .:? "createdBy"

instance ToJSON SplitterVersionSummary where
  toJSON SplitterVersionSummary {..} =
    Aeson.object
      [ "object" .= ("splitter_version" :: Text),
        "id" .= splitterVersionSummaryId,
        "description" .= splitterVersionSummaryDescription,
        "version" .= splitterVersionSummaryVersion,
        "splitterId" .= splitterVersionSummarySplitterId,
        "createdAt" .= splitterVersionSummaryCreatedAt,
        "createdBy" .= splitterVersionSummaryCreatedBy
      ]

-- | Confidence bucket returned when split confidence scoring is enabled.
data SplitConfidence
  = SplitConfidenceLow
  | SplitConfidenceMedium
  | SplitConfidenceHigh
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitConfidence where
  parseJSON = withText "SplitConfidence" $ \case
    "low" -> pure SplitConfidenceLow
    "medium" -> pure SplitConfidenceMedium
    "high" -> pure SplitConfidenceHigh
    other -> fail ("Unknown SplitConfidence: " <> unpack other)

instance ToJSON SplitConfidence where
  toJSON = \case
    SplitConfidenceLow -> String "low"
    SplitConfidenceMedium -> String "medium"
    SplitConfidenceHigh -> String "high"

-- | Single split segment produced by a split run.
data SplitSegment = SplitSegment
  { splitSegmentId :: Text,
    splitSegmentClassificationId :: Text,
    splitSegmentType :: Text,
    splitSegmentIdentifier :: Text,
    splitSegmentObservation :: Text,
    splitSegmentStartPage :: Int,
    splitSegmentEndPage :: Int,
    splitSegmentName :: Maybe Text,
    splitSegmentFileId :: Text,
    splitSegmentConfidence :: Maybe SplitConfidence
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitSegment where
  parseJSON = withObject "SplitSegment" $ \v ->
    SplitSegment
      <$> v .: "id"
      <*> v .: "classificationId"
      <*> v .: "type"
      <*> v .: "identifier"
      <*> v .: "observation"
      <*> v .: "startPage"
      <*> v .: "endPage"
      <*> v .:? "name"
      <*> v .: "fileId"
      <*> v .:? "confidence"

instance ToJSON SplitSegment where
  toJSON SplitSegment {..} =
    Aeson.object $
      [ "id" .= splitSegmentId,
        "classificationId" .= splitSegmentClassificationId,
        "type" .= splitSegmentType,
        "identifier" .= splitSegmentIdentifier,
        "observation" .= splitSegmentObservation,
        "startPage" .= splitSegmentStartPage,
        "endPage" .= splitSegmentEndPage,
        "fileId" .= splitSegmentFileId
      ]
        <> catMaybes
          [ ("name" .=) <$> splitSegmentName,
            ("confidence" .=) <$> splitSegmentConfidence
          ]

-- | Output produced by a split run.
data SplitOutput = SplitOutput
  { splitOutputSplits :: [SplitSegment],
    splitOutputIsExternal :: Maybe Bool
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitOutput where
  parseJSON = withObject "SplitOutput" $ \v ->
    SplitOutput
      <$> v .: "splits"
      <*> v .:? "isExternal"

instance ToJSON SplitOutput where
  toJSON SplitOutput {..} =
    Aeson.object $
      ["splits" .= splitOutputSplits]
        <> catMaybes [("isExternal" .=) <$> splitOutputIsExternal]

-- | Request payload for synchronous splitting (@POST /split@).
data SplitRequest = SplitRequest
  { splitRequestSplitter :: Maybe SplitterRef,
    splitRequestConfig :: Maybe Value,
    splitRequestFile :: FileRef,
    splitRequestMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitRequest where
  parseJSON = withObject "SplitRequest" $ \v ->
    SplitRequest
      <$> v .:? "splitter"
      <*> v .:? "config"
      <*> v .: "file"
      <*> v .:? "metadata"

instance ToJSON SplitRequest where
  toJSON SplitRequest {..} =
    Aeson.object $
      ["file" .= splitRequestFile]
        <> catMaybes
          [ ("splitter" .=) <$> splitRequestSplitter,
            ("config" .=) <$> splitRequestConfig,
            ("metadata" .=) <$> splitRequestMetadata
          ]

-- | Request payload for asynchronous splitting (@POST /split_runs@).
data CreateSplitRunRequest = CreateSplitRunRequest
  { createSplitRunSplitter :: Maybe SplitterRef,
    createSplitRunConfig :: Maybe Value,
    createSplitRunFile :: FileRef,
    createSplitRunPriority :: Maybe Int,
    createSplitRunMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateSplitRunRequest where
  parseJSON = withObject "CreateSplitRunRequest" $ \v ->
    CreateSplitRunRequest
      <$> v .:? "splitter"
      <*> v .:? "config"
      <*> v .: "file"
      <*> v .:? "priority"
      <*> v .:? "metadata"

instance ToJSON CreateSplitRunRequest where
  toJSON CreateSplitRunRequest {..} =
    Aeson.object $
      ["file" .= createSplitRunFile]
        <> catMaybes
          [ ("splitter" .=) <$> createSplitRunSplitter,
            ("config" .=) <$> createSplitRunConfig,
            ("priority" .=) <$> createSplitRunPriority,
            ("metadata" .=) <$> createSplitRunMetadata
          ]

-- | Single input item for @POST /split_runs/batch@.
data BatchSplitRunInput = BatchSplitRunInput
  { batchSplitRunInputFile :: FileRef,
    batchSplitRunInputMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchSplitRunInput where
  parseJSON = withObject "BatchSplitRunInput" $ \v ->
    BatchSplitRunInput
      <$> v .: "file"
      <*> v .:? "metadata"

instance ToJSON BatchSplitRunInput where
  toJSON BatchSplitRunInput {..} =
    Aeson.object $
      ["file" .= batchSplitRunInputFile]
        <> catMaybes [("metadata" .=) <$> batchSplitRunInputMetadata]

-- | Request payload for @POST /split_runs/batch@.
data CreateBatchSplitRunRequest = CreateBatchSplitRunRequest
  { createBatchSplitRunSplitter :: SplitterRef,
    createBatchSplitRunInputs :: [BatchSplitRunInput],
    createBatchSplitRunPriority :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchSplitRunRequest where
  parseJSON = withObject "CreateBatchSplitRunRequest" $ \v ->
    CreateBatchSplitRunRequest
      <$> v .: "splitter"
      <*> v .: "inputs"
      <*> v .:? "priority"

instance ToJSON CreateBatchSplitRunRequest where
  toJSON CreateBatchSplitRunRequest {..} =
    Aeson.object $
      [ "splitter" .= createBatchSplitRunSplitter,
        "inputs" .= createBatchSplitRunInputs
      ]
        <> catMaybes [("priority" .=) <$> createBatchSplitRunPriority]

-- | Full split run returned by @POST /split@, @POST /split_runs@,
-- @GET /split_runs/{id}@, and @POST /split_runs/{id}/cancel@.
data SplitRun = SplitRun
  { splitRunId :: Text,
    splitRunStatus :: ProcessorRunStatus,
    splitRunOutput :: Maybe SplitOutput,
    splitRunSplitter :: Maybe SplitterSummary,
    splitRunSplitterVersion :: Maybe SplitterVersionSummary,
    splitRunInitialOutput :: Maybe SplitOutput,
    splitRunReviewedOutput :: Maybe SplitOutput,
    splitRunFailureReason :: Maybe Text,
    splitRunFailureMessage :: Maybe Text,
    splitRunMetadata :: Maybe (Map Text Value),
    splitRunReviewed :: Bool,
    splitRunEdited :: Bool,
    splitRunConfig :: Maybe Value,
    splitRunFile :: Maybe FileSummary,
    splitRunParseRunId :: Maybe Text,
    splitRunDashboardUrl :: Text,
    splitRunUsage :: Maybe RunUsage,
    splitRunCreatedAt :: UTCTime,
    splitRunUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitRun where
  parseJSON = withObject "SplitRun" $ \v ->
    SplitRun
      <$> v .: "id"
      <*> v .: "status"
      <*> v .:? "output"
      <*> v .:? "splitter"
      <*> v .:? "splitterVersion"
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

instance ToJSON SplitRun where
  toJSON SplitRun {..} =
    Aeson.object
      [ "object" .= ("split_run" :: Text),
        "id" .= splitRunId,
        "status" .= splitRunStatus,
        "output" .= splitRunOutput,
        "splitter" .= splitRunSplitter,
        "splitterVersion" .= splitRunSplitterVersion,
        "initialOutput" .= splitRunInitialOutput,
        "reviewedOutput" .= splitRunReviewedOutput,
        "failureReason" .= splitRunFailureReason,
        "failureMessage" .= splitRunFailureMessage,
        "metadata" .= splitRunMetadata,
        "reviewed" .= splitRunReviewed,
        "edited" .= splitRunEdited,
        "config" .= splitRunConfig,
        "file" .= splitRunFile,
        "parseRunId" .= splitRunParseRunId,
        "dashboardUrl" .= splitRunDashboardUrl,
        "usage" .= splitRunUsage,
        "createdAt" .= splitRunCreatedAt,
        "updatedAt" .= splitRunUpdatedAt
      ]

-- | Summary representation of a split run returned by @GET /split_runs@.
data SplitRunSummary = SplitRunSummary
  { splitRunSummaryId :: Text,
    splitRunSummarySplitter :: Maybe SplitterSummary,
    splitRunSummarySplitterVersion :: Maybe SplitterVersionSummary,
    splitRunSummaryStatus :: ProcessorRunStatus,
    splitRunSummaryFailureReason :: Maybe Text,
    splitRunSummaryFailureMessage :: Maybe Text,
    splitRunSummaryMetadata :: Maybe (Map Text Value),
    splitRunSummaryReviewed :: Bool,
    splitRunSummaryEdited :: Bool,
    splitRunSummaryFile :: Maybe FileSummary,
    splitRunSummaryParseRunId :: Maybe Text,
    splitRunSummaryDashboardUrl :: Text,
    splitRunSummaryUsage :: Maybe RunUsage,
    splitRunSummaryCreatedAt :: UTCTime,
    splitRunSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON SplitRunSummary where
  parseJSON = withObject "SplitRunSummary" $ \v ->
    SplitRunSummary
      <$> v .: "id"
      <*> v .:? "splitter"
      <*> v .:? "splitterVersion"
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

instance ToJSON SplitRunSummary where
  toJSON SplitRunSummary {..} =
    Aeson.object
      [ "object" .= ("split_run" :: Text),
        "id" .= splitRunSummaryId,
        "splitter" .= splitRunSummarySplitter,
        "splitterVersion" .= splitRunSummarySplitterVersion,
        "status" .= splitRunSummaryStatus,
        "failureReason" .= splitRunSummaryFailureReason,
        "failureMessage" .= splitRunSummaryFailureMessage,
        "metadata" .= splitRunSummaryMetadata,
        "reviewed" .= splitRunSummaryReviewed,
        "edited" .= splitRunSummaryEdited,
        "file" .= splitRunSummaryFile,
        "parseRunId" .= splitRunSummaryParseRunId,
        "dashboardUrl" .= splitRunSummaryDashboardUrl,
        "usage" .= splitRunSummaryUsage,
        "createdAt" .= splitRunSummaryCreatedAt,
        "updatedAt" .= splitRunSummaryUpdatedAt
      ]

-- | Servant API for @2026-02-09@ split endpoints.
type SplitAPI =
  "split"
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> ReqBody '[JSON] SplitRequest
    :> Post '[JSON] SplitRun
    :<|> "split_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateSplitRunRequest
      :> Post '[JSON] SplitRun
    :<|> "split_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] SplitRun
    :<|> "split_runs"
      :> Capture "id" Text
      :> "cancel"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Post '[JSON] SplitRun
    :<|> "split_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse
    :<|> "split_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "status" ProcessorRunStatus
      :> QueryParam "splitterId" Text
      :> QueryParam "batchId" Text
      :> QueryParam "sourceId" Text
      :> QueryParam "source" Text
      :> QueryParam "fileNameContains" Text
      :> QueryParam "sortBy" SortBy
      :> QueryParam "sortDir" SortDir
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse SplitRunSummary)
    :<|> "split_runs"
      :> "batch"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateBatchSplitRunRequest
      :> Post '[JSON] BatchRun

splitAPI :: Proxy SplitAPI
splitAPI = Proxy

splitFileClient :: Text -> Text -> Maybe WorkspaceId -> SplitRequest -> ClientM SplitRun
createSplitRunClient :: Text -> Text -> Maybe WorkspaceId -> CreateSplitRunRequest -> ClientM SplitRun
getSplitRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM SplitRun
cancelSplitRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM SplitRun
deleteSplitRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM DeleteResponse
listSplitRunsClient ::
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
  ClientM (ListResponse SplitRunSummary)
createBatchSplitRunsClient :: Text -> Text -> Maybe WorkspaceId -> CreateBatchSplitRunRequest -> ClientM BatchRun
splitFileClient
  :<|> createSplitRunClient
  :<|> getSplitRunClient
  :<|> cancelSplitRunClient
  :<|> deleteSplitRunClient
  :<|> listSplitRunsClient
  :<|> createBatchSplitRunsClient = client splitAPI

-- | Split a file synchronously (@POST /split@).
splitFile :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> SplitRequest -> ClientM SplitRun
splitFile (ApiToken token) (ApiVersion version) mWs req =
  splitFileClient ("Bearer " <> token) version mWs req

-- | Start an asynchronous split run (@POST /split_runs@).
createSplitRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateSplitRunRequest -> ClientM SplitRun
createSplitRun (ApiToken token) (ApiVersion version) mWs req =
  createSplitRunClient ("Bearer " <> token) version mWs req

-- | Fetch a split run by ID (@GET /split_runs/{id}@).
getSplitRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM SplitRun
getSplitRun (ApiToken token) (ApiVersion version) mWs runId =
  getSplitRunClient runId ("Bearer " <> token) version mWs

-- | Cancel an in-progress split run (@POST /split_runs/{id}/cancel@).
cancelSplitRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM SplitRun
cancelSplitRun (ApiToken token) (ApiVersion version) mWs runId =
  cancelSplitRunClient runId ("Bearer " <> token) version mWs

-- | Delete a split run (@DELETE /split_runs/{id}@).
deleteSplitRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM DeleteResponse
deleteSplitRun (ApiToken token) (ApiVersion version) mWs runId =
  deleteSplitRunClient runId ("Bearer " <> token) version mWs

-- | List split runs (@GET /split_runs@).
listSplitRuns ::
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
  ClientM (ListResponse SplitRunSummary)
listSplitRuns (ApiToken token) (ApiVersion version) mWs status splitterId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize =
  listSplitRunsClient ("Bearer " <> token) version mWs status splitterId batchId sourceId source fileNameContains sortBy sortDir nextPageToken maxPageSize

-- | Start a batch of split runs (@POST /split_runs/batch@).
createBatchSplitRuns :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateBatchSplitRunRequest -> ClientM BatchRun
createBatchSplitRuns (ApiToken token) (ApiVersion version) mWs req =
  createBatchSplitRunsClient ("Bearer " <> token) version mWs req
