-- | Parse endpoints for the Extend API (@2026-02-09@).
module Extend.V20260209.Parse
  ( -- * Types
    ParseResponseType (..),
    ParseRequest (..),
    BatchParseRunInput (..),
    CreateBatchParseRunRequest (..),
    ParseChunk (..),
    ParseRunOutput (..),
    ParseRun (..),
    ParseRunSummary (..),

    -- * Servant API
    ParseAPI,
    parseFile,
    createParseRun,
    getParseRun,
    cancelParseRun,
    deleteParseRun,
    listParseRuns,
    createBatchParseRuns,
  )
where

import qualified Data.Aeson as Aeson
import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Common

-- | Response delivery mode for parse results (@inline@ or @url@).
data ParseResponseType
  = ParseResponseInline
  | ParseResponseUrl
  deriving stock (Show, Eq, Generic)

instance ToHttpApiData ParseResponseType where
  toUrlPiece = \case
    ParseResponseInline -> "inline"
    ParseResponseUrl -> "url"

-- | Request payload for @POST /parse@ (sync) and @POST /parse_runs@ (async).
data ParseRequest = ParseRequest
  { parseRequestFile :: FileRef,
    parseRequestConfig :: Maybe Value,
    parseRequestMetadata :: Maybe (Map Text Value),
    parseRequestDataRetention :: Maybe DataRetention
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParseRequest where
  parseJSON = withObject "ParseRequest" $ \v ->
    ParseRequest
      <$> v .: "file"
      <*> v .:? "config"
      <*> v .:? "metadata"
      <*> v .:? "dataRetention"

instance ToJSON ParseRequest where
  toJSON ParseRequest {..} =
    Aeson.object $
      ["file" .= parseRequestFile]
        <> catMaybes
          [ ("config" .=) <$> parseRequestConfig,
            ("metadata" .=) <$> parseRequestMetadata,
            ("dataRetention" .=) <$> parseRequestDataRetention
          ]

-- | Single input item for @POST /parse_runs/batch@.
data BatchParseRunInput = BatchParseRunInput
  { batchParseRunInputFile :: FileRef,
    batchParseRunInputMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchParseRunInput where
  parseJSON = withObject "BatchParseRunInput" $ \v ->
    BatchParseRunInput
      <$> v .: "file"
      <*> v .:? "metadata"

instance ToJSON BatchParseRunInput where
  toJSON BatchParseRunInput {..} =
    Aeson.object $
      ["file" .= batchParseRunInputFile]
        <> catMaybes [("metadata" .=) <$> batchParseRunInputMetadata]

-- | Request payload for @POST /parse_runs/batch@.
data CreateBatchParseRunRequest = CreateBatchParseRunRequest
  { createBatchParseRunInputs :: [BatchParseRunInput],
    createBatchParseRunConfig :: Maybe Value,
    createBatchParseRunPriority :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchParseRunRequest where
  parseJSON = withObject "CreateBatchParseRunRequest" $ \v ->
    CreateBatchParseRunRequest
      <$> v .: "inputs"
      <*> v .:? "config"
      <*> v .:? "priority"

instance ToJSON CreateBatchParseRunRequest where
  toJSON CreateBatchParseRunRequest {..} =
    Aeson.object $
      ["inputs" .= createBatchParseRunInputs]
        <> catMaybes
          [ ("config" .=) <$> createBatchParseRunConfig,
            ("priority" .=) <$> createBatchParseRunPriority
          ]

-- | Parsed document chunk returned inside 'ParseRunOutput'.
data ParseChunk = ParseChunk
  { parseChunkType :: Text,
    parseChunkContent :: Text,
    parseChunkMetadata :: Value,
    parseChunkBlocks :: [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParseChunk where
  parseJSON = withObject "ParseChunk" $ \v ->
    ParseChunk
      <$> v .: "type"
      <*> v .: "content"
      <*> v .: "metadata"
      <*> (fromMaybe [] <$> v .:? "blocks")

instance ToJSON ParseChunk where
  toJSON ParseChunk {..} =
    Aeson.object
      [ "object" .= ("chunk" :: Text),
        "type" .= parseChunkType,
        "content" .= parseChunkContent,
        "metadata" .= parseChunkMetadata,
        "blocks" .= parseChunkBlocks
      ]

-- | Parsed document output returned on a completed 'ParseRun'.
data ParseRunOutput = ParseRunOutput
  { parseRunOutputChunks :: [ParseChunk],
    parseRunOutputOcr :: Maybe Value,
    parseRunOutputSource :: Maybe Value,
    parseRunOutputMetadata :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParseRunOutput where
  parseJSON = withObject "ParseRunOutput" $ \v ->
    ParseRunOutput
      <$> v .: "chunks"
      <*> v .:? "ocr"
      <*> v .:? "source"
      <*> v .:? "metadata"

instance ToJSON ParseRunOutput where
  toJSON ParseRunOutput {..} =
    Aeson.object $
      ["chunks" .= parseRunOutputChunks]
        <> catMaybes
          [ ("ocr" .=) <$> parseRunOutputOcr,
            ("source" .=) <$> parseRunOutputSource,
            ("metadata" .=) <$> parseRunOutputMetadata
          ]

-- | Full parse run returned by @POST /parse@, @POST /parse_runs@, @GET /parse_runs/{id}@,
-- and @POST /parse_runs/{id}/cancel@.
data ParseRun = ParseRun
  { parseRunId :: Text,
    parseRunBatchId :: Maybe Text,
    parseRunFile :: Maybe FileSummary,
    parseRunStatus :: ProcessorRunStatus,
    parseRunFailureReason :: Maybe Text,
    parseRunFailureMessage :: Maybe Text,
    parseRunMetadata :: Maybe (Map Text Value),
    parseRunOutput :: Maybe ParseRunOutput,
    parseRunOutputUrl :: Maybe Text,
    parseRunMetrics :: Maybe Value,
    parseRunConfig :: Maybe Value,
    parseRunUsage :: Maybe RunUsage,
    parseRunDataRetention :: Maybe DataRetentionState,
    parseRunCacheHit :: Bool
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParseRun where
  parseJSON = withObject "ParseRun" $ \v ->
    ParseRun
      <$> v .: "id"
      <*> v .:? "batchId"
      <*> v .:? "file"
      <*> v .: "status"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .:? "output"
      <*> v .:? "outputUrl"
      <*> v .:? "metrics"
      <*> v .:? "config"
      <*> v .:? "usage"
      <*> v .:? "dataRetention"
      <*> (fromMaybe False <$> v .:? "cacheHit")

instance ToJSON ParseRun where
  toJSON ParseRun {..} =
    Aeson.object $
      [ "object" .= ("parse_run" :: Text),
        "id" .= parseRunId,
        "batchId" .= parseRunBatchId,
        "file" .= parseRunFile,
        "status" .= parseRunStatus,
        "failureReason" .= parseRunFailureReason,
        "failureMessage" .= parseRunFailureMessage,
        "metadata" .= parseRunMetadata,
        "output" .= parseRunOutput,
        "outputUrl" .= parseRunOutputUrl,
        "metrics" .= parseRunMetrics,
        "config" .= parseRunConfig,
        "usage" .= parseRunUsage,
        "cacheHit" .= parseRunCacheHit
      ]
        <> catMaybes [("dataRetention" .=) <$> parseRunDataRetention]

-- | Summary representation of a parse run returned by @GET /parse_runs@.
data ParseRunSummary = ParseRunSummary
  { parseRunSummaryId :: Text,
    parseRunSummaryBatchId :: Maybe Text,
    parseRunSummaryFile :: Maybe FileSummary,
    parseRunSummaryStatus :: ProcessorRunStatus,
    parseRunSummaryFailureReason :: Maybe Text,
    parseRunSummaryFailureMessage :: Maybe Text,
    parseRunSummaryMetadata :: Maybe (Map Text Value),
    parseRunSummaryMetrics :: Maybe Value,
    parseRunSummaryUsage :: Maybe RunUsage,
    parseRunSummaryDataRetention :: Maybe DataRetentionState,
    parseRunSummaryCreatedAt :: UTCTime,
    parseRunSummaryUpdatedAt :: UTCTime,
    parseRunSummaryCacheHit :: Bool
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParseRunSummary where
  parseJSON = withObject "ParseRunSummary" $ \v ->
    ParseRunSummary
      <$> v .: "id"
      <*> v .:? "batchId"
      <*> v .:? "file"
      <*> v .: "status"
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "metadata"
      <*> v .:? "metrics"
      <*> v .:? "usage"
      <*> v .:? "dataRetention"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"
      <*> (fromMaybe False <$> v .:? "cacheHit")

instance ToJSON ParseRunSummary where
  toJSON ParseRunSummary {..} =
    Aeson.object $
      [ "object" .= ("parse_run" :: Text),
        "id" .= parseRunSummaryId,
        "batchId" .= parseRunSummaryBatchId,
        "file" .= parseRunSummaryFile,
        "status" .= parseRunSummaryStatus,
        "failureReason" .= parseRunSummaryFailureReason,
        "failureMessage" .= parseRunSummaryFailureMessage,
        "metadata" .= parseRunSummaryMetadata,
        "metrics" .= parseRunSummaryMetrics,
        "usage" .= parseRunSummaryUsage,
        "createdAt" .= parseRunSummaryCreatedAt,
        "updatedAt" .= parseRunSummaryUpdatedAt,
        "cacheHit" .= parseRunSummaryCacheHit
      ]
        <> catMaybes [("dataRetention" .=) <$> parseRunSummaryDataRetention]

-- | Servant API for @2026-02-09@ parse endpoints.
type ParseAPI =
  "parse"
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> QueryParam "responseType" ParseResponseType
    :> ReqBody '[JSON] ParseRequest
    :> Post '[JSON] ParseRun
    :<|> "parse_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] ParseRequest
      :> Post '[JSON] ParseRun
    :<|> "parse_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "responseType" ParseResponseType
      :> Get '[JSON] ParseRun
    :<|> "parse_runs"
      :> Capture "id" Text
      :> "cancel"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Post '[JSON] ParseRun
    :<|> "parse_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse
    :<|> "parse_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "status" ProcessorRunStatus
      :> QueryParam "batchId" Text
      :> QueryParam "source" Text
      :> QueryParam "sourceId" Text
      :> QueryParam "fileNameContains" Text
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse ParseRunSummary)
    :<|> "parse_runs"
      :> "batch"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateBatchParseRunRequest
      :> Post '[JSON] BatchRun

parseAPI :: Proxy ParseAPI
parseAPI = Proxy

parseFileClient :: Text -> Text -> Maybe WorkspaceId -> Maybe ParseResponseType -> ParseRequest -> ClientM ParseRun
createParseRunClient :: Text -> Text -> Maybe WorkspaceId -> ParseRequest -> ClientM ParseRun
getParseRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> Maybe ParseResponseType -> ClientM ParseRun
cancelParseRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM ParseRun
deleteParseRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM DeleteResponse
listParseRunsClient ::
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe ProcessorRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse ParseRunSummary)
createBatchParseRunsClient :: Text -> Text -> Maybe WorkspaceId -> CreateBatchParseRunRequest -> ClientM BatchRun
parseFileClient
  :<|> createParseRunClient
  :<|> getParseRunClient
  :<|> cancelParseRunClient
  :<|> deleteParseRunClient
  :<|> listParseRunsClient
  :<|> createBatchParseRunsClient = client parseAPI

-- | Parse a file synchronously (@POST /parse@).
parseFile :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Maybe ParseResponseType -> ParseRequest -> ClientM ParseRun
parseFile (ApiToken token) (ApiVersion version) mWs responseType req =
  parseFileClient ("Bearer " <> token) version mWs responseType req

-- | Start an asynchronous parse run (@POST /parse_runs@).
createParseRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> ParseRequest -> ClientM ParseRun
createParseRun (ApiToken token) (ApiVersion version) mWs req =
  createParseRunClient ("Bearer " <> token) version mWs req

-- | Fetch a parse run by ID (@GET /parse_runs/{id}@).
getParseRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> Maybe ParseResponseType -> ClientM ParseRun
getParseRun (ApiToken token) (ApiVersion version) mWs runId responseType =
  getParseRunClient runId ("Bearer " <> token) version mWs responseType

-- | Cancel an in-progress parse run (@POST /parse_runs/{id}/cancel@).
cancelParseRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM ParseRun
cancelParseRun (ApiToken token) (ApiVersion version) mWs runId =
  cancelParseRunClient runId ("Bearer " <> token) version mWs

-- | Delete a parse run (@DELETE /parse_runs/{id}@).
deleteParseRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM DeleteResponse
deleteParseRun (ApiToken token) (ApiVersion version) mWs runId =
  deleteParseRunClient runId ("Bearer " <> token) version mWs

-- | List parse runs (@GET /parse_runs@).
listParseRuns ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  Maybe ProcessorRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse ParseRunSummary)
listParseRuns (ApiToken token) (ApiVersion version) mWs status batchId source sourceId fileNameContains nextPageToken maxPageSize =
  listParseRunsClient ("Bearer " <> token) version mWs status batchId source sourceId fileNameContains nextPageToken maxPageSize

-- | Start a batch of parse runs (@POST /parse_runs/batch@).
createBatchParseRuns :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateBatchParseRunRequest -> ClientM BatchRun
createBatchParseRuns (ApiToken token) (ApiVersion version) mWs req =
  createBatchParseRunsClient ("Bearer " <> token) version mWs req
