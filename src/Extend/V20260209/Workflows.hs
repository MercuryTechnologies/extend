-- | Workflow and workflow-run operations for the Extend API (@2026-02-09@).
module Extend.V20260209.Workflows
  ( -- * Statuses
    WorkflowRunStatus (..),
    StepRunStatus (..),

    -- * Workflow definitions
    WorkflowReference (..),
    WorkflowSummary (..),
    WorkflowVersionSummary (..),
    WorkflowVersion (..),
    Workflow (..),
    CreateWorkflowRequest (..),
    UpdateWorkflowRequest (..),
    CreateWorkflowVersionRequest (..),

    -- * Workflow runs
    WorkflowStepRun (..),
    WorkflowRun (..),
    WorkflowRunSummary (..),
    PredeterminedOutput (..),
    CreateWorkflowRunRequest (..),
    BatchWorkflowRunInput (..),
    CreateBatchWorkflowRunRequest (..),
    CreateBatchWorkflowRunResponse (..),
    UpdateWorkflowRunRequest (..),

    -- * Servant API
    WorkflowsAPI,
    createWorkflowRun,
    createBatchWorkflowRuns,
    getWorkflowRun,
    updateWorkflowRun,
    cancelWorkflowRun,
    deleteWorkflowRun,
    listWorkflowRuns,
    listWorkflows,
    getWorkflow,
    createWorkflow,
    updateWorkflow,
    listWorkflowVersions,
    getWorkflowVersion,
    createWorkflowVersion,
  )
where

import Data.Aeson (withText)
import qualified Data.Aeson as Aeson
import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Common

-- | Status of a workflow run in @2026-02-09@.
data WorkflowRunStatus
  = WorkflowPending
  | WorkflowProcessing
  | WorkflowNeedsReview
  | WorkflowRejected
  | WorkflowProcessed
  | WorkflowFailed
  | WorkflowCancelled
  | WorkflowCancelling
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowRunStatus where
  parseJSON = withText "WorkflowRunStatus" $ \case
    "PENDING" -> pure WorkflowPending
    "PROCESSING" -> pure WorkflowProcessing
    "NEEDS_REVIEW" -> pure WorkflowNeedsReview
    "REJECTED" -> pure WorkflowRejected
    "PROCESSED" -> pure WorkflowProcessed
    "FAILED" -> pure WorkflowFailed
    "CANCELLED" -> pure WorkflowCancelled
    "CANCELLING" -> pure WorkflowCancelling
    other -> fail ("Unknown WorkflowRunStatus: " <> unpack other)

instance ToJSON WorkflowRunStatus where
  toJSON = \case
    WorkflowPending -> String "PENDING"
    WorkflowProcessing -> String "PROCESSING"
    WorkflowNeedsReview -> String "NEEDS_REVIEW"
    WorkflowRejected -> String "REJECTED"
    WorkflowProcessed -> String "PROCESSED"
    WorkflowFailed -> String "FAILED"
    WorkflowCancelled -> String "CANCELLED"
    WorkflowCancelling -> String "CANCELLING"

instance ToHttpApiData WorkflowRunStatus where
  toUrlPiece = \case
    WorkflowPending -> "PENDING"
    WorkflowProcessing -> "PROCESSING"
    WorkflowNeedsReview -> "NEEDS_REVIEW"
    WorkflowRejected -> "REJECTED"
    WorkflowProcessed -> "PROCESSED"
    WorkflowFailed -> "FAILED"
    WorkflowCancelled -> "CANCELLED"
    WorkflowCancelling -> "CANCELLING"

-- | Status of an individual step run inside a workflow run.
data StepRunStatus
  = StepPending
  | StepWaiting
  | StepProcessing
  | StepProcessed
  | StepFailed
  | StepInvalidated
  | StepCancelled
  deriving stock (Show, Eq, Generic)

instance FromJSON StepRunStatus where
  parseJSON = withText "StepRunStatus" $ \case
    "PENDING" -> pure StepPending
    "WAITING" -> pure StepWaiting
    "PROCESSING" -> pure StepProcessing
    "PROCESSED" -> pure StepProcessed
    "FAILED" -> pure StepFailed
    "INVALIDATED" -> pure StepInvalidated
    "CANCELLED" -> pure StepCancelled
    other -> fail ("Unknown StepRunStatus: " <> unpack other)

instance ToJSON StepRunStatus where
  toJSON = \case
    StepPending -> String "PENDING"
    StepWaiting -> String "WAITING"
    StepProcessing -> String "PROCESSING"
    StepProcessed -> String "PROCESSED"
    StepFailed -> String "FAILED"
    StepInvalidated -> String "INVALIDATED"
    StepCancelled -> String "CANCELLED"

-- | Reference to a workflow and optional version (e.g. @"draft"@ or @"3"@).
data WorkflowReference = WorkflowReference
  { workflowReferenceId :: Text,
    workflowReferenceVersion :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowReference where
  parseJSON = withObject "WorkflowReference" $ \v ->
    WorkflowReference
      <$> v .: "id"
      <*> v .:? "version"

instance ToJSON WorkflowReference where
  toJSON WorkflowReference {..} =
    Aeson.object $
      ["id" .= workflowReferenceId]
        <> catMaybes [("version" .=) <$> workflowReferenceVersion]

-- | Summary representation of a workflow.
data WorkflowSummary = WorkflowSummary
  { workflowSummaryId :: Text,
    workflowSummaryName :: Text,
    workflowSummaryCreatedAt :: UTCTime,
    workflowSummaryUpdatedAt :: UTCTime,
    workflowSummaryCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowSummary where
  parseJSON = withObject "WorkflowSummary" $ \v ->
    WorkflowSummary
      <$> v .: "id"
      <*> v .: "name"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"
      <*> v .:? "createdBy"

instance ToJSON WorkflowSummary where
  toJSON WorkflowSummary {..} =
    Aeson.object
      [ "object" .= ("workflow" :: Text),
        "id" .= workflowSummaryId,
        "name" .= workflowSummaryName,
        "createdAt" .= workflowSummaryCreatedAt,
        "updatedAt" .= workflowSummaryUpdatedAt,
        "createdBy" .= workflowSummaryCreatedBy
      ]

-- | Summary representation of a workflow version (without step definitions).
data WorkflowVersionSummary = WorkflowVersionSummary
  { workflowVersionSummaryId :: Text,
    workflowVersionSummaryVersion :: Text,
    workflowVersionSummaryName :: Maybe Text,
    workflowVersionSummaryCreatedAt :: UTCTime,
    workflowVersionSummaryCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowVersionSummary where
  parseJSON = withObject "WorkflowVersionSummary" $ \v ->
    WorkflowVersionSummary
      <$> v .: "id"
      <*> v .: "version"
      <*> v .:? "name"
      <*> v .: "createdAt"
      <*> v .:? "createdBy"

instance ToJSON WorkflowVersionSummary where
  toJSON WorkflowVersionSummary {..} =
    Aeson.object
      [ "object" .= ("workflow_version" :: Text),
        "id" .= workflowVersionSummaryId,
        "version" .= workflowVersionSummaryVersion,
        "name" .= workflowVersionSummaryName,
        "createdAt" .= workflowVersionSummaryCreatedAt,
        "createdBy" .= workflowVersionSummaryCreatedBy
      ]

-- | Full workflow version including step definitions.
data WorkflowVersion = WorkflowVersion
  { workflowVersionId :: Text,
    workflowVersionVersion :: Text,
    workflowVersionName :: Maybe Text,
    workflowVersionSteps :: [Value],
    workflowVersionCreatedAt :: UTCTime,
    workflowVersionCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowVersion where
  parseJSON = withObject "WorkflowVersion" $ \v ->
    WorkflowVersion
      <$> v .: "id"
      <*> v .: "version"
      <*> v .:? "name"
      <*> v .: "steps"
      <*> v .: "createdAt"
      <*> v .:? "createdBy"

instance ToJSON WorkflowVersion where
  toJSON WorkflowVersion {..} =
    Aeson.object
      [ "object" .= ("workflow_version" :: Text),
        "id" .= workflowVersionId,
        "version" .= workflowVersionVersion,
        "name" .= workflowVersionName,
        "steps" .= workflowVersionSteps,
        "createdAt" .= workflowVersionCreatedAt,
        "createdBy" .= workflowVersionCreatedBy
      ]

-- | Full workflow object including its draft version.
data Workflow = Workflow
  { workflowId :: Text,
    workflowName :: Text,
    workflowCreatedAt :: UTCTime,
    workflowUpdatedAt :: UTCTime,
    workflowDraftVersion :: WorkflowVersion,
    workflowCreatedBy :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON Workflow where
  parseJSON = withObject "Workflow" $ \v ->
    Workflow
      <$> v .: "id"
      <*> v .: "name"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"
      <*> v .: "draftVersion"
      <*> v .:? "createdBy"

instance ToJSON Workflow where
  toJSON Workflow {..} =
    Aeson.object
      [ "object" .= ("workflow" :: Text),
        "id" .= workflowId,
        "name" .= workflowName,
        "createdAt" .= workflowCreatedAt,
        "updatedAt" .= workflowUpdatedAt,
        "draftVersion" .= workflowDraftVersion,
        "createdBy" .= workflowCreatedBy
      ]

-- | Request payload for @POST /workflows@.
data CreateWorkflowRequest = CreateWorkflowRequest
  { createWorkflowName :: Text,
    createWorkflowSteps :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateWorkflowRequest where
  parseJSON = withObject "CreateWorkflowRequest" $ \v ->
    CreateWorkflowRequest
      <$> v .: "name"
      <*> v .:? "steps"

instance ToJSON CreateWorkflowRequest where
  toJSON CreateWorkflowRequest {..} =
    Aeson.object $
      ["name" .= createWorkflowName]
        <> catMaybes [("steps" .=) <$> createWorkflowSteps]

-- | Request payload for @POST /workflows/{id}@.
data UpdateWorkflowRequest = UpdateWorkflowRequest
  { updateWorkflowName :: Maybe Text,
    updateWorkflowSteps :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON UpdateWorkflowRequest where
  parseJSON = withObject "UpdateWorkflowRequest" $ \v ->
    UpdateWorkflowRequest
      <$> v .:? "name"
      <*> v .:? "steps"

instance ToJSON UpdateWorkflowRequest where
  toJSON UpdateWorkflowRequest {..} =
    Aeson.object $
      catMaybes
        [ ("name" .=) <$> updateWorkflowName,
          ("steps" .=) <$> updateWorkflowSteps
        ]

-- | Request payload for @POST /workflows/{id}/versions@.
data CreateWorkflowVersionRequest = CreateWorkflowVersionRequest
  { createWorkflowVersionName :: Maybe Text,
    createWorkflowVersionSteps :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateWorkflowVersionRequest where
  parseJSON = withObject "CreateWorkflowVersionRequest" $ \v ->
    CreateWorkflowVersionRequest
      <$> v .:? "name"
      <*> v .:? "steps"

instance ToJSON CreateWorkflowVersionRequest where
  toJSON CreateWorkflowVersionRequest {..} =
    Aeson.object $
      catMaybes
        [ ("name" .=) <$> createWorkflowVersionName,
          ("steps" .=) <$> createWorkflowVersionSteps
        ]

-- | Individual step execution inside a 'WorkflowRun'.
--
-- @workflowStepRunResult@ carries the step-type-specific result (e.g. @extractRun@,
-- @classifyRun@, @parseRun@, @splitRun@) as raw JSON.
data WorkflowStepRun = WorkflowStepRun
  { workflowStepRunId :: Text,
    workflowStepRunWorkflowRunId :: Text,
    workflowStepRunStepType :: Text,
    workflowStepRunStatus :: StepRunStatus,
    workflowStepRunFiles :: [FileSummary],
    workflowStepRunStep :: Value,
    workflowStepRunResult :: Maybe Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowStepRun where
  parseJSON = withObject "WorkflowStepRun" $ \v ->
    WorkflowStepRun
      <$> v .: "id"
      <*> v .: "workflowRunId"
      <*> v .: "stepType"
      <*> v .: "status"
      <*> (fromMaybe [] <$> v .:? "files")
      <*> v .: "step"
      <*> v .:? "result"

instance ToJSON WorkflowStepRun where
  toJSON WorkflowStepRun {..} =
    Aeson.object
      [ "object" .= ("workflow_step_run" :: Text),
        "id" .= workflowStepRunId,
        "workflowRunId" .= workflowStepRunWorkflowRunId,
        "stepType" .= workflowStepRunStepType,
        "status" .= workflowStepRunStatus,
        "files" .= workflowStepRunFiles,
        "step" .= workflowStepRunStep,
        "result" .= workflowStepRunResult
      ]

-- | Full workflow run returned by @POST /workflow_runs@, @GET /workflow_runs/{id}@,
-- @POST /workflow_runs/{id}@, and @POST /workflow_runs/{id}/cancel@.
data WorkflowRun = WorkflowRun
  { workflowRunId :: Text,
    workflowRunWorkflow :: WorkflowSummary,
    workflowRunWorkflowVersion :: WorkflowVersionSummary,
    workflowRunDashboardUrl :: Text,
    workflowRunStatus :: WorkflowRunStatus,
    workflowRunMetadata :: Map Text Value,
    workflowRunBatchId :: Maybe Text,
    workflowRunFiles :: [FileSummary],
    workflowRunFailureReason :: Maybe Text,
    workflowRunFailureMessage :: Maybe Text,
    workflowRunInitialRunAt :: Maybe UTCTime,
    workflowRunReviewedByUser :: Maybe Text,
    workflowRunReviewed :: Bool,
    workflowRunRejectionNote :: Maybe Text,
    workflowRunReviewedAt :: Maybe UTCTime,
    workflowRunStartTime :: Maybe UTCTime,
    workflowRunEndTime :: Maybe UTCTime,
    workflowRunStepRuns :: [WorkflowStepRun],
    workflowRunUsage :: Maybe RunUsage
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowRun where
  parseJSON = withObject "WorkflowRun" $ \v ->
    WorkflowRun
      <$> v .: "id"
      <*> v .: "workflow"
      <*> v .: "workflowVersion"
      <*> v .: "dashboardUrl"
      <*> v .: "status"
      <*> (fromMaybe mempty <$> v .:? "metadata")
      <*> v .:? "batchId"
      <*> (fromMaybe [] <$> v .:? "files")
      <*> v .:? "failureReason"
      <*> v .:? "failureMessage"
      <*> v .:? "initialRunAt"
      <*> v .:? "reviewedByUser"
      <*> v .: "reviewed"
      <*> v .:? "rejectionNote"
      <*> v .:? "reviewedAt"
      <*> v .:? "startTime"
      <*> v .:? "endTime"
      <*> (fromMaybe [] <$> v .:? "stepRuns")
      <*> v .:? "usage"

instance ToJSON WorkflowRun where
  toJSON WorkflowRun {..} =
    Aeson.object
      [ "object" .= ("workflow_run" :: Text),
        "id" .= workflowRunId,
        "workflow" .= workflowRunWorkflow,
        "workflowVersion" .= workflowRunWorkflowVersion,
        "dashboardUrl" .= workflowRunDashboardUrl,
        "status" .= workflowRunStatus,
        "metadata" .= workflowRunMetadata,
        "batchId" .= workflowRunBatchId,
        "files" .= workflowRunFiles,
        "failureReason" .= workflowRunFailureReason,
        "failureMessage" .= workflowRunFailureMessage,
        "initialRunAt" .= workflowRunInitialRunAt,
        "reviewedByUser" .= workflowRunReviewedByUser,
        "reviewed" .= workflowRunReviewed,
        "rejectionNote" .= workflowRunRejectionNote,
        "reviewedAt" .= workflowRunReviewedAt,
        "startTime" .= workflowRunStartTime,
        "endTime" .= workflowRunEndTime,
        "stepRuns" .= workflowRunStepRuns,
        "usage" .= workflowRunUsage
      ]

-- | Summary representation of a workflow run returned by @GET /workflow_runs@.
data WorkflowRunSummary = WorkflowRunSummary
  { workflowRunSummaryId :: Text,
    workflowRunSummaryStatus :: WorkflowRunStatus,
    workflowRunSummaryWorkflow :: WorkflowSummary,
    workflowRunSummaryWorkflowVersion :: WorkflowVersionSummary,
    workflowRunSummaryDashboardUrl :: Text,
    workflowRunSummaryReviewedByUser :: Maybe Text,
    workflowRunSummaryReviewedAt :: Maybe UTCTime,
    workflowRunSummaryInitialRunAt :: Maybe UTCTime,
    workflowRunSummaryStartTime :: Maybe UTCTime,
    workflowRunSummaryEndTime :: Maybe UTCTime,
    workflowRunSummaryBatchId :: Maybe Text,
    workflowRunSummaryRejectionNote :: Maybe Text,
    workflowRunSummaryFiles :: [FileSummary],
    workflowRunSummaryCreatedAt :: UTCTime,
    workflowRunSummaryUpdatedAt :: UTCTime,
    workflowRunSummaryUsage :: Maybe RunUsage
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON WorkflowRunSummary where
  parseJSON = withObject "WorkflowRunSummary" $ \v ->
    WorkflowRunSummary
      <$> v .: "id"
      <*> v .: "status"
      <*> v .: "workflow"
      <*> v .: "workflowVersion"
      <*> v .: "dashboardUrl"
      <*> v .:? "reviewedByUser"
      <*> v .:? "reviewedAt"
      <*> v .:? "initialRunAt"
      <*> v .:? "startTime"
      <*> v .:? "endTime"
      <*> v .:? "batchId"
      <*> v .:? "rejectionNote"
      <*> (fromMaybe [] <$> v .:? "files")
      <*> v .: "createdAt"
      <*> v .: "updatedAt"
      <*> v .:? "usage"

instance ToJSON WorkflowRunSummary where
  toJSON WorkflowRunSummary {..} =
    Aeson.object
      [ "object" .= ("workflow_run" :: Text),
        "id" .= workflowRunSummaryId,
        "status" .= workflowRunSummaryStatus,
        "workflow" .= workflowRunSummaryWorkflow,
        "workflowVersion" .= workflowRunSummaryWorkflowVersion,
        "dashboardUrl" .= workflowRunSummaryDashboardUrl,
        "reviewedByUser" .= workflowRunSummaryReviewedByUser,
        "reviewedAt" .= workflowRunSummaryReviewedAt,
        "initialRunAt" .= workflowRunSummaryInitialRunAt,
        "startTime" .= workflowRunSummaryStartTime,
        "endTime" .= workflowRunSummaryEndTime,
        "batchId" .= workflowRunSummaryBatchId,
        "rejectionNote" .= workflowRunSummaryRejectionNote,
        "files" .= workflowRunSummaryFiles,
        "createdAt" .= workflowRunSummaryCreatedAt,
        "updatedAt" .= workflowRunSummaryUpdatedAt,
        "usage" .= workflowRunSummaryUsage
      ]

-- | Predetermined output to override a processor step inside a workflow run.
data PredeterminedOutput = PredeterminedOutput
  { predeterminedOutputProcessorId :: Text,
    predeterminedOutputValue :: Value
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON PredeterminedOutput where
  parseJSON = withObject "PredeterminedOutput" $ \v ->
    PredeterminedOutput
      <$> v .: "processorId"
      <*> v .: "output"

instance ToJSON PredeterminedOutput where
  toJSON PredeterminedOutput {..} =
    Aeson.object
      [ "processorId" .= predeterminedOutputProcessorId,
        "output" .= predeterminedOutputValue
      ]

-- | Request payload for @POST /workflow_runs@.
--
-- Provide either 'createWorkflowRunFile' or 'createWorkflowRunPackage' (mutually exclusive).
data CreateWorkflowRunRequest = CreateWorkflowRunRequest
  { createWorkflowRunWorkflow :: WorkflowReference,
    createWorkflowRunFile :: Maybe FileInput,
    createWorkflowRunPackage :: Maybe RunPackage,
    createWorkflowRunOutputs :: Maybe [PredeterminedOutput],
    createWorkflowRunPriority :: Maybe Int,
    createWorkflowRunMetadata :: Maybe (Map Text Value),
    createWorkflowRunSecrets :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateWorkflowRunRequest where
  parseJSON = withObject "CreateWorkflowRunRequest" $ \v ->
    CreateWorkflowRunRequest
      <$> v .: "workflow"
      <*> v .:? "file"
      <*> v .:? "package"
      <*> v .:? "outputs"
      <*> v .:? "priority"
      <*> v .:? "metadata"
      <*> v .:? "secrets"

instance ToJSON CreateWorkflowRunRequest where
  toJSON CreateWorkflowRunRequest {..} =
    Aeson.object $
      ["workflow" .= createWorkflowRunWorkflow]
        <> catMaybes
          [ ("file" .=) <$> createWorkflowRunFile,
            ("package" .=) <$> createWorkflowRunPackage,
            ("outputs" .=) <$> createWorkflowRunOutputs,
            ("priority" .=) <$> createWorkflowRunPriority,
            ("metadata" .=) <$> createWorkflowRunMetadata,
            ("secrets" .=) <$> createWorkflowRunSecrets
          ]

-- | Single input item for @POST /workflow_runs/batch@.
data BatchWorkflowRunInput = BatchWorkflowRunInput
  { batchWorkflowRunInputFile :: FileInput,
    batchWorkflowRunInputMetadata :: Maybe (Map Text Value),
    batchWorkflowRunInputSecrets :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchWorkflowRunInput where
  parseJSON = withObject "BatchWorkflowRunInput" $ \v ->
    BatchWorkflowRunInput
      <$> v .: "file"
      <*> v .:? "metadata"
      <*> v .:? "secrets"

instance ToJSON BatchWorkflowRunInput where
  toJSON BatchWorkflowRunInput {..} =
    Aeson.object $
      ["file" .= batchWorkflowRunInputFile]
        <> catMaybes
          [ ("metadata" .=) <$> batchWorkflowRunInputMetadata,
            ("secrets" .=) <$> batchWorkflowRunInputSecrets
          ]

-- | Request payload for @POST /workflow_runs/batch@.
data CreateBatchWorkflowRunRequest = CreateBatchWorkflowRunRequest
  { createBatchWorkflowRunWorkflow :: WorkflowReference,
    createBatchWorkflowRunInputs :: [BatchWorkflowRunInput],
    createBatchWorkflowRunPriority :: Maybe Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchWorkflowRunRequest where
  parseJSON = withObject "CreateBatchWorkflowRunRequest" $ \v ->
    CreateBatchWorkflowRunRequest
      <$> v .: "workflow"
      <*> v .: "inputs"
      <*> v .:? "priority"

instance ToJSON CreateBatchWorkflowRunRequest where
  toJSON CreateBatchWorkflowRunRequest {..} =
    Aeson.object $
      [ "workflow" .= createBatchWorkflowRunWorkflow,
        "inputs" .= createBatchWorkflowRunInputs
      ]
        <> catMaybes [("priority" .=) <$> createBatchWorkflowRunPriority]

-- | Response payload for @POST /workflow_runs/batch@.
newtype CreateBatchWorkflowRunResponse = CreateBatchWorkflowRunResponse
  { createBatchWorkflowRunBatchId :: Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON CreateBatchWorkflowRunResponse where
  parseJSON = withObject "CreateBatchWorkflowRunResponse" $ \v ->
    CreateBatchWorkflowRunResponse <$> v .: "batchId"

instance ToJSON CreateBatchWorkflowRunResponse where
  toJSON CreateBatchWorkflowRunResponse {..} =
    Aeson.object ["batchId" .= createBatchWorkflowRunBatchId]

-- | Request payload for @POST /workflow_runs/{id}@.
data UpdateWorkflowRunRequest = UpdateWorkflowRunRequest
  { updateWorkflowRunName :: Maybe Text,
    updateWorkflowRunMetadata :: Maybe (Map Text Value)
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON UpdateWorkflowRunRequest where
  parseJSON = withObject "UpdateWorkflowRunRequest" $ \v ->
    UpdateWorkflowRunRequest
      <$> v .:? "name"
      <*> v .:? "metadata"

instance ToJSON UpdateWorkflowRunRequest where
  toJSON UpdateWorkflowRunRequest {..} =
    Aeson.object $
      catMaybes
        [ ("name" .=) <$> updateWorkflowRunName,
          ("metadata" .=) <$> updateWorkflowRunMetadata
        ]

-- | Servant API for @2026-02-09@ workflows and workflow runs.
type WorkflowsAPI =
  "workflow_runs"
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> ReqBody '[JSON] CreateWorkflowRunRequest
    :> Post '[JSON] WorkflowRun
    :<|> "workflow_runs"
      :> "batch"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateBatchWorkflowRunRequest
      :> Post '[JSON] CreateBatchWorkflowRunResponse
    :<|> "workflow_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] WorkflowRun
    :<|> "workflow_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] UpdateWorkflowRunRequest
      :> Post '[JSON] WorkflowRun
    :<|> "workflow_runs"
      :> Capture "id" Text
      :> "cancel"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Post '[JSON] WorkflowRun
    :<|> "workflow_runs"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse
    :<|> "workflow_runs"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "status" WorkflowRunStatus
      :> QueryParam "workflowId" Text
      :> QueryParam "batchId" Text
      :> QueryParam "fileNameContains" Text
      :> QueryParam "sortBy" SortBy
      :> QueryParam "sortDir" SortDir
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse WorkflowRunSummary)
    :<|> "workflows"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> QueryParam "sortBy" SortBy
      :> QueryParam "sortDir" SortDir
      :> Get '[JSON] (ListResponse WorkflowSummary)
    :<|> "workflows"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] Workflow
    :<|> "workflows"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateWorkflowRequest
      :> Post '[JSON] Workflow
    :<|> "workflows"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] UpdateWorkflowRequest
      :> Post '[JSON] Workflow
    :<|> "workflows"
      :> Capture "id" Text
      :> "versions"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> QueryParam "sortDir" SortDir
      :> Get '[JSON] (ListResponse WorkflowVersionSummary)
    :<|> "workflows"
      :> Capture "id" Text
      :> "versions"
      :> Capture "versionId" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Get '[JSON] WorkflowVersion
    :<|> "workflows"
      :> Capture "id" Text
      :> "versions"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> ReqBody '[JSON] CreateWorkflowVersionRequest
      :> Post '[JSON] WorkflowVersion

workflowsAPI :: Proxy WorkflowsAPI
workflowsAPI = Proxy

createWorkflowRunClient :: Text -> Text -> Maybe WorkspaceId -> CreateWorkflowRunRequest -> ClientM WorkflowRun
createBatchWorkflowRunsClient :: Text -> Text -> Maybe WorkspaceId -> CreateBatchWorkflowRunRequest -> ClientM CreateBatchWorkflowRunResponse
getWorkflowRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM WorkflowRun
updateWorkflowRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> UpdateWorkflowRunRequest -> ClientM WorkflowRun
cancelWorkflowRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM WorkflowRun
deleteWorkflowRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM DeleteResponse
listWorkflowRunsClient ::
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe WorkflowRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SortBy ->
  Maybe SortDir ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse WorkflowRunSummary)
listWorkflowsClient ::
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe Text ->
  Maybe Int ->
  Maybe SortBy ->
  Maybe SortDir ->
  ClientM (ListResponse WorkflowSummary)
getWorkflowClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM Workflow
createWorkflowClient :: Text -> Text -> Maybe WorkspaceId -> CreateWorkflowRequest -> ClientM Workflow
updateWorkflowClient :: Text -> Text -> Text -> Maybe WorkspaceId -> UpdateWorkflowRequest -> ClientM Workflow
listWorkflowVersionsClient ::
  Text ->
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe Text ->
  Maybe Int ->
  Maybe SortDir ->
  ClientM (ListResponse WorkflowVersionSummary)
getWorkflowVersionClient :: Text -> Text -> Text -> Text -> Maybe WorkspaceId -> ClientM WorkflowVersion
createWorkflowVersionClient :: Text -> Text -> Text -> Maybe WorkspaceId -> CreateWorkflowVersionRequest -> ClientM WorkflowVersion
createWorkflowRunClient
  :<|> createBatchWorkflowRunsClient
  :<|> getWorkflowRunClient
  :<|> updateWorkflowRunClient
  :<|> cancelWorkflowRunClient
  :<|> deleteWorkflowRunClient
  :<|> listWorkflowRunsClient
  :<|> listWorkflowsClient
  :<|> getWorkflowClient
  :<|> createWorkflowClient
  :<|> updateWorkflowClient
  :<|> listWorkflowVersionsClient
  :<|> getWorkflowVersionClient
  :<|> createWorkflowVersionClient = client workflowsAPI

-- | Start a workflow run (@POST /workflow_runs@).
createWorkflowRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateWorkflowRunRequest -> ClientM WorkflowRun
createWorkflowRun (ApiToken token) (ApiVersion version) mWs req =
  createWorkflowRunClient ("Bearer " <> token) version mWs req

-- | Start a batch of workflow runs (@POST /workflow_runs/batch@).
createBatchWorkflowRuns :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateBatchWorkflowRunRequest -> ClientM CreateBatchWorkflowRunResponse
createBatchWorkflowRuns (ApiToken token) (ApiVersion version) mWs req =
  createBatchWorkflowRunsClient ("Bearer " <> token) version mWs req

-- | Fetch a workflow run by ID (@GET /workflow_runs/{id}@).
getWorkflowRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM WorkflowRun
getWorkflowRun (ApiToken token) (ApiVersion version) mWs runId =
  getWorkflowRunClient runId ("Bearer " <> token) version mWs

-- | Update a workflow run's name or metadata (@POST /workflow_runs/{id}@).
updateWorkflowRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> UpdateWorkflowRunRequest -> ClientM WorkflowRun
updateWorkflowRun (ApiToken token) (ApiVersion version) mWs runId req =
  updateWorkflowRunClient runId ("Bearer " <> token) version mWs req

-- | Cancel an in-progress workflow run (@POST /workflow_runs/{id}/cancel@).
cancelWorkflowRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM WorkflowRun
cancelWorkflowRun (ApiToken token) (ApiVersion version) mWs runId =
  cancelWorkflowRunClient runId ("Bearer " <> token) version mWs

-- | Delete a workflow run (@DELETE /workflow_runs/{id}@).
deleteWorkflowRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM DeleteResponse
deleteWorkflowRun (ApiToken token) (ApiVersion version) mWs runId =
  deleteWorkflowRunClient runId ("Bearer " <> token) version mWs

-- | List workflow runs (@GET /workflow_runs@).
listWorkflowRuns ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  Maybe WorkflowRunStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SortBy ->
  Maybe SortDir ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse WorkflowRunSummary)
listWorkflowRuns (ApiToken token) (ApiVersion version) mWs status workflowId batchId fileNameContains sortBy sortDir nextPageToken maxPageSize =
  listWorkflowRunsClient ("Bearer " <> token) version mWs status workflowId batchId fileNameContains sortBy sortDir nextPageToken maxPageSize

-- | List workflows (@GET /workflows@).
listWorkflows ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  Maybe Text ->
  Maybe Int ->
  Maybe SortBy ->
  Maybe SortDir ->
  ClientM (ListResponse WorkflowSummary)
listWorkflows (ApiToken token) (ApiVersion version) mWs nextPageToken maxPageSize sortBy sortDir =
  listWorkflowsClient ("Bearer " <> token) version mWs nextPageToken maxPageSize sortBy sortDir

-- | Fetch a workflow by ID (@GET /workflows/{id}@).
getWorkflow :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM Workflow
getWorkflow (ApiToken token) (ApiVersion version) mWs wfId =
  getWorkflowClient wfId ("Bearer " <> token) version mWs

-- | Create a workflow (@POST /workflows@).
createWorkflow :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> CreateWorkflowRequest -> ClientM Workflow
createWorkflow (ApiToken token) (ApiVersion version) mWs req =
  createWorkflowClient ("Bearer " <> token) version mWs req

-- | Update a workflow (@POST /workflows/{id}@).
updateWorkflow :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> UpdateWorkflowRequest -> ClientM Workflow
updateWorkflow (ApiToken token) (ApiVersion version) mWs wfId req =
  updateWorkflowClient wfId ("Bearer " <> token) version mWs req

-- | List deployed versions of a workflow (@GET /workflows/{id}/versions@).
listWorkflowVersions ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe SortDir ->
  ClientM (ListResponse WorkflowVersionSummary)
listWorkflowVersions (ApiToken token) (ApiVersion version) mWs wfId nextPageToken maxPageSize sortDir =
  listWorkflowVersionsClient wfId ("Bearer " <> token) version mWs nextPageToken maxPageSize sortDir

-- | Fetch a specific workflow version (@GET /workflows/{id}/versions/{versionId}@).
getWorkflowVersion :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> Text -> ClientM WorkflowVersion
getWorkflowVersion (ApiToken token) (ApiVersion version) mWs wfId versionId =
  getWorkflowVersionClient wfId versionId ("Bearer " <> token) version mWs

-- | Deploy a new version of a workflow (@POST /workflows/{id}/versions@).
createWorkflowVersion :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> CreateWorkflowVersionRequest -> ClientM WorkflowVersion
createWorkflowVersion (ApiToken token) (ApiVersion version) mWs wfId req =
  createWorkflowVersionClient wfId ("Bearer " <> token) version mWs req
