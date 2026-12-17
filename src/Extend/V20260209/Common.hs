-- | Shared types for the Extend API (@2026-02-09@).
module Extend.V20260209.Common
  ( -- * Headers
    WorkspaceId (..),

    -- * File inputs and metadata
    FileType (..),
    FileFromUrlSettings (..),
    FileInput (..),
    FileRef (..),
    ParentSplit (..),
    FileMetadata (..),
    FileSummary (..),

    -- * Multi-file packages & page ranges
    PageRange (..),
    RunPackage (..),
    MultiFilePackageItem (..),
    MultiFileRunPackage (..),

    -- * Statuses, sorting & pagination
    ProcessorRunStatus (..),
    BatchRunStatus (..),
    SortDir (..),
    SortBy (..),
    ListResponse (..),
    DeleteResponse (..),

    -- * Usage & data retention
    RunUsage (..),
    DataRetentionMode (..),
    DataRetentionStatus (..),
    DataRetention (..),
    DataRetentionState (..),

    -- * Batch runs
    BatchRun (..),
  )
where

import Data.Aeson (withText)
import qualified Data.Aeson as Aeson
import Extend.Prelude

-- | Target workspace ID for organization-scoped API keys (@x-extend-workspace-id@).
newtype WorkspaceId = WorkspaceId {unWorkspaceId :: Text}
  deriving stock (Show, Eq, Generic)
  deriving newtype (FromJSON, ToJSON, ToHttpApiData, FromHttpApiData)

-- | Detected file type returned by the Extend API.
data FileType
  = FileTypePDF
  | FileTypeCSV
  | FileTypeIMG
  | FileTypeTXT
  | FileTypeDOCX
  | FileTypeEXCEL
  | FileTypeXML
  | FileTypeHTML
  | FileTypeOther Text
  deriving stock (Show, Eq, Generic)

instance FromJSON FileType where
  parseJSON = withText "FileType" $ \case
    "PDF" -> pure FileTypePDF
    "CSV" -> pure FileTypeCSV
    "IMG" -> pure FileTypeIMG
    "TXT" -> pure FileTypeTXT
    "DOCX" -> pure FileTypeDOCX
    "EXCEL" -> pure FileTypeEXCEL
    "XML" -> pure FileTypeXML
    "HTML" -> pure FileTypeHTML
    other -> pure (FileTypeOther other)

instance ToJSON FileType where
  toJSON = \case
    FileTypePDF -> String "PDF"
    FileTypeCSV -> String "CSV"
    FileTypeIMG -> String "IMG"
    FileTypeTXT -> String "TXT"
    FileTypeDOCX -> String "DOCX"
    FileTypeEXCEL -> String "EXCEL"
    FileTypeXML -> String "XML"
    FileTypeHTML -> String "HTML"
    FileTypeOther other -> String other

-- | Optional settings when passing a file by URL.
newtype FileFromUrlSettings = FileFromUrlSettings
  { fileFromUrlPassword :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON FileFromUrlSettings where
  parseJSON = withObject "FileFromUrlSettings" $ \v ->
    FileFromUrlSettings <$> v .:? "password"

instance ToJSON FileFromUrlSettings where
  toJSON FileFromUrlSettings {..} =
    Aeson.object $
      catMaybes [("password" .=) <$> fileFromUrlPassword]

-- | File input supporting URL, existing Extend file ID, or raw text.
data FileInput
  = FileInputUrl
      { fileInputUrl :: Text,
        fileInputName :: Maybe Text,
        fileInputSettings :: Maybe FileFromUrlSettings
      }
  | FileInputId
      { fileInputId :: Text
      }
  | FileInputText
      { fileInputText :: Text,
        fileInputTextName :: Maybe Text
      }
  deriving stock (Show, Eq, Generic)

instance FromJSON FileInput where
  parseJSON = withObject "FileInput" $ \v ->
    (FileInputUrl <$> v .: "url" <*> v .:? "name" <*> v .:? "settings")
      <|> (FileInputId <$> v .: "id")
      <|> (FileInputText <$> v .: "text" <*> v .:? "name")

instance ToJSON FileInput where
  toJSON = \case
    FileInputUrl {..} ->
      Aeson.object $
        catMaybes
          [ Just ("url" .= fileInputUrl),
            ("name" .=) <$> fileInputName,
            ("settings" .=) <$> fileInputSettings
          ]
    FileInputId {..} ->
      Aeson.object ["id" .= fileInputId]
    FileInputText {..} ->
      Aeson.object $
        catMaybes
          [ Just ("text" .= fileInputText),
            ("name" .=) <$> fileInputTextName
          ]

-- | File reference for endpoints that accept a URL or Extend file ID (no raw text).
data FileRef
  = FileRefUrl
      { fileRefUrl :: Text,
        fileRefName :: Maybe Text,
        fileRefSettings :: Maybe FileFromUrlSettings
      }
  | FileRefId
      { fileRefId :: Text
      }
  deriving stock (Show, Eq, Generic)

instance FromJSON FileRef where
  parseJSON = withObject "FileRef" $ \v ->
    (FileRefUrl <$> v .: "url" <*> v .:? "name" <*> v .:? "settings")
      <|> (FileRefId <$> v .: "id")

instance ToJSON FileRef where
  toJSON = \case
    FileRefUrl {..} ->
      Aeson.object $
        catMaybes
          [ Just ("url" .= fileRefUrl),
            ("name" .=) <$> fileRefName,
            ("settings" .=) <$> fileRefSettings
          ]
    FileRefId {..} ->
      Aeson.object ["id" .= fileRefId]

-- | 1-based inclusive page range.
data PageRange = PageRange
  { pageRangeStart :: Int,
    pageRangeEnd :: Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON PageRange where
  parseJSON = withObject "PageRange" $ \v ->
    PageRange <$> v .: "start" <*> v .: "end"

instance ToJSON PageRange where
  toJSON PageRange {..} =
    Aeson.object
      [ "start" .= pageRangeStart,
        "end" .= pageRangeEnd
      ]

-- | Ordered set of files processed together in a single workflow run.
newtype RunPackage = RunPackage
  { runPackageFiles :: [FileRef]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON RunPackage where
  parseJSON = withObject "RunPackage" $ \v ->
    RunPackage <$> v .: "files"

instance ToJSON RunPackage where
  toJSON RunPackage {..} =
    Aeson.object ["files" .= runPackageFiles]

-- | Single file entry inside a 'MultiFileRunPackage', with optional page ranges.
data MultiFilePackageItem = MultiFilePackageItem
  { multiFilePackageItemFile :: FileRef,
    multiFilePackageItemPageRanges :: Maybe [PageRange]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON MultiFilePackageItem where
  parseJSON val = do
    ref <- parseJSON val
    ranges <- withObject "MultiFilePackageItem" (.:? "pageRanges") val
    pure
      MultiFilePackageItem
        { multiFilePackageItemFile = ref,
          multiFilePackageItemPageRanges = ranges
        }

instance ToJSON MultiFilePackageItem where
  toJSON MultiFilePackageItem {..} =
    case toJSON multiFilePackageItemFile of
      Object obj ->
        case multiFilePackageItemPageRanges of
          Nothing -> Object obj
          Just ranges ->
            case toJSON (Aeson.object ["pageRanges" .= ranges]) of
              Object extra -> Object (obj <> extra)
              _ -> Object obj
      other -> other

-- | Multi-file package for extraction runs.
newtype MultiFileRunPackage = MultiFileRunPackage
  { multiFileRunPackageFiles :: [MultiFilePackageItem]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON MultiFileRunPackage where
  parseJSON = withObject "MultiFileRunPackage" $ \v ->
    MultiFileRunPackage <$> v .: "files"

instance ToJSON MultiFileRunPackage where
  toJSON MultiFileRunPackage {..} =
    Aeson.object ["files" .= multiFileRunPackageFiles]

-- | Parent split metadata for a file created by a Splitter.
data ParentSplit = ParentSplit
  { parentSplitId :: Text,
    parentSplitType :: Text,
    parentSplitIdentifier :: Text,
    parentSplitStartPage :: Int,
    parentSplitEndPage :: Int
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ParentSplit where
  parseJSON = withObject "ParentSplit" $ \v ->
    ParentSplit
      <$> v .: "id"
      <*> v .: "type"
      <*> v .: "identifier"
      <*> v .: "startPage"
      <*> v .: "endPage"

instance ToJSON ParentSplit where
  toJSON ParentSplit {..} =
    Aeson.object
      [ "id" .= parentSplitId,
        "type" .= parentSplitType,
        "identifier" .= parentSplitIdentifier,
        "startPage" .= parentSplitStartPage,
        "endPage" .= parentSplitEndPage
      ]

-- | Metadata associated with a file.
data FileMetadata = FileMetadata
  { fileMetadataPageCount :: Maybe Scientific,
    fileMetadataParentSplit :: Maybe ParentSplit
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON FileMetadata where
  parseJSON = withObject "FileMetadata" $ \v ->
    FileMetadata
      <$> v .:? "pageCount"
      <*> v .:? "parentSplit"

instance ToJSON FileMetadata where
  toJSON FileMetadata {..} =
    Aeson.object $
      catMaybes
        [ ("pageCount" .=) <$> fileMetadataPageCount,
          ("parentSplit" .=) <$> fileMetadataParentSplit
        ]

-- | Data retention mode.
data DataRetentionMode
  = DataRetentionWorkspaceDefault
  | DataRetentionZero
  deriving stock (Show, Eq, Generic)

instance FromJSON DataRetentionMode where
  parseJSON = withText "DataRetentionMode" $ \case
    "workspace_default" -> pure DataRetentionWorkspaceDefault
    "zero" -> pure DataRetentionZero
    other -> fail ("Unknown DataRetentionMode: " <> unpack other)

instance ToJSON DataRetentionMode where
  toJSON = \case
    DataRetentionWorkspaceDefault -> String "workspace_default"
    DataRetentionZero -> String "zero"

-- | Data retention availability status.
data DataRetentionStatus
  = DataRetentionAvailable
  | DataRetentionPurged
  deriving stock (Show, Eq, Generic)

instance FromJSON DataRetentionStatus where
  parseJSON = withText "DataRetentionStatus" $ \case
    "available" -> pure DataRetentionAvailable
    "purged" -> pure DataRetentionPurged
    other -> fail ("Unknown DataRetentionStatus: " <> unpack other)

instance ToJSON DataRetentionStatus where
  toJSON = \case
    DataRetentionAvailable -> String "available"
    DataRetentionPurged -> String "purged"

-- | Data retention configuration for a run request.
newtype DataRetention = DataRetention
  { dataRetentionMode :: Maybe DataRetentionMode
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON DataRetention where
  parseJSON = withObject "DataRetention" $ \v ->
    DataRetention <$> v .:? "mode"

instance ToJSON DataRetention where
  toJSON DataRetention {..} =
    Aeson.object $ catMaybes [("mode" .=) <$> dataRetentionMode]

-- | Current data retention state on a file or parse run.
data DataRetentionState = DataRetentionState
  { dataRetentionStateMode :: DataRetentionMode,
    dataRetentionStateStatus :: DataRetentionStatus
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON DataRetentionState where
  parseJSON = withObject "DataRetentionState" $ \v ->
    DataRetentionState
      <$> v .: "mode"
      <*> v .: "status"

instance ToJSON DataRetentionState where
  toJSON DataRetentionState {..} =
    Aeson.object
      [ "mode" .= dataRetentionStateMode,
        "status" .= dataRetentionStateStatus
      ]

-- | Summary representation of a file embedded in runs and list responses.
data FileSummary = FileSummary
  { fileSummaryId :: Text,
    fileSummaryName :: Text,
    fileSummaryType :: Maybe FileType,
    fileSummaryParentFileId :: Maybe Text,
    fileSummaryMetadata :: FileMetadata,
    fileSummaryDataRetention :: Maybe DataRetentionState,
    fileSummaryCreatedAt :: UTCTime,
    fileSummaryUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON FileSummary where
  parseJSON = withObject "FileSummary" $ \v ->
    FileSummary
      <$> v .: "id"
      <*> v .: "name"
      <*> v .:? "type"
      <*> v .:? "parentFileId"
      <*> v .: "metadata"
      <*> v .:? "dataRetention"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON FileSummary where
  toJSON FileSummary {..} =
    Aeson.object $
      [ "object" .= ("file" :: Text),
        "id" .= fileSummaryId,
        "name" .= fileSummaryName,
        "type" .= fileSummaryType,
        "parentFileId" .= fileSummaryParentFileId,
        "metadata" .= fileSummaryMetadata,
        "createdAt" .= fileSummaryCreatedAt,
        "updatedAt" .= fileSummaryUpdatedAt
      ]
        <> catMaybes [("dataRetention" .=) <$> fileSummaryDataRetention]

-- | Status of a parse, extract, classify, or split run.
data ProcessorRunStatus
  = RunPending
  | RunProcessing
  | RunProcessed
  | RunFailed
  | RunCancelled
  deriving stock (Show, Eq, Generic)

instance FromJSON ProcessorRunStatus where
  parseJSON = withText "ProcessorRunStatus" $ \case
    "PENDING" -> pure RunPending
    "PROCESSING" -> pure RunProcessing
    "PROCESSED" -> pure RunProcessed
    "FAILED" -> pure RunFailed
    "CANCELLED" -> pure RunCancelled
    other -> fail ("Unknown ProcessorRunStatus: " <> unpack other)

instance ToJSON ProcessorRunStatus where
  toJSON = \case
    RunPending -> String "PENDING"
    RunProcessing -> String "PROCESSING"
    RunProcessed -> String "PROCESSED"
    RunFailed -> String "FAILED"
    RunCancelled -> String "CANCELLED"

instance ToHttpApiData ProcessorRunStatus where
  toUrlPiece = \case
    RunPending -> "PENDING"
    RunProcessing -> "PROCESSING"
    RunProcessed -> "PROCESSED"
    RunFailed -> "FAILED"
    RunCancelled -> "CANCELLED"

-- | Status of a batch run.
data BatchRunStatus
  = BatchPending
  | BatchProcessing
  | BatchProcessed
  | BatchFailed
  | BatchCancelled
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchRunStatus where
  parseJSON = withText "BatchRunStatus" $ \case
    "PENDING" -> pure BatchPending
    "PROCESSING" -> pure BatchProcessing
    "PROCESSED" -> pure BatchProcessed
    "FAILED" -> pure BatchFailed
    "CANCELLED" -> pure BatchCancelled
    other -> fail ("Unknown BatchRunStatus: " <> unpack other)

instance ToJSON BatchRunStatus where
  toJSON = \case
    BatchPending -> String "PENDING"
    BatchProcessing -> String "PROCESSING"
    BatchProcessed -> String "PROCESSED"
    BatchFailed -> String "FAILED"
    BatchCancelled -> String "CANCELLED"

-- | Sort direction for list endpoints.
data SortDir
  = SortAsc
  | SortDesc
  deriving stock (Show, Eq, Generic)

instance FromJSON SortDir where
  parseJSON = withText "SortDir" $ \case
    "asc" -> pure SortAsc
    "desc" -> pure SortDesc
    other -> fail ("Unknown SortDir: " <> unpack other)

instance ToJSON SortDir where
  toJSON = \case
    SortAsc -> String "asc"
    SortDesc -> String "desc"

instance ToHttpApiData SortDir where
  toUrlPiece = \case
    SortAsc -> "asc"
    SortDesc -> "desc"

-- | Sort field for list endpoints.
data SortBy
  = SortByUpdatedAt
  | SortByCreatedAt
  deriving stock (Show, Eq, Generic)

instance FromJSON SortBy where
  parseJSON = withText "SortBy" $ \case
    "updatedAt" -> pure SortByUpdatedAt
    "createdAt" -> pure SortByCreatedAt
    other -> fail ("Unknown SortBy: " <> unpack other)

instance ToJSON SortBy where
  toJSON = \case
    SortByUpdatedAt -> String "updatedAt"
    SortByCreatedAt -> String "createdAt"

instance ToHttpApiData SortBy where
  toUrlPiece = \case
    SortByUpdatedAt -> "updatedAt"
    SortByCreatedAt -> "createdAt"

-- | Standard cursor-paginated list response in @2026-02-09@.
data ListResponse a = ListResponse
  { listResponseObject :: Text,
    listResponseData :: [a],
    listResponseNextPageToken :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance (FromJSON a) => FromJSON (ListResponse a) where
  parseJSON = withObject "ListResponse" $ \v ->
    ListResponse
      <$> v .: "object"
      <*> v .: "data"
      <*> v .:? "nextPageToken"

instance (ToJSON a) => ToJSON (ListResponse a) where
  toJSON ListResponse {..} =
    Aeson.object $
      [ "object" .= listResponseObject,
        "data" .= listResponseData
      ]
        <> catMaybes [("nextPageToken" .=) <$> listResponseNextPageToken]

-- | Standard response for @DELETE@ endpoints.
newtype DeleteResponse = DeleteResponse
  { deleteResponseId :: Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON DeleteResponse where
  parseJSON = withObject "DeleteResponse" $ \v ->
    DeleteResponse <$> v .: "id"

instance ToJSON DeleteResponse where
  toJSON DeleteResponse {..} =
    Aeson.object ["id" .= deleteResponseId]

-- | Credit usage details returned on runs.
data RunUsage = RunUsage
  { runUsageCredits :: Scientific,
    runUsageTotalCredits :: Maybe Scientific,
    runUsageBreakdown :: Maybe [Value]
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON RunUsage where
  parseJSON = withObject "RunUsage" $ \v ->
    RunUsage
      <$> v .: "credits"
      <*> v .:? "totalCredits"
      <*> v .:? "breakdown"

instance ToJSON RunUsage where
  toJSON RunUsage {..} =
    Aeson.object $
      ["credits" .= runUsageCredits]
        <> catMaybes
          [ ("totalCredits" .=) <$> runUsageTotalCredits,
            ("breakdown" .=) <$> runUsageBreakdown
          ]

-- | Batch run status returned by batch creation endpoints and @GET /batch_runs/{id}@.
data BatchRun = BatchRun
  { batchRunId :: Text,
    batchRunStatus :: BatchRunStatus,
    batchRunCount :: Int,
    batchRunCreatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON BatchRun where
  parseJSON = withObject "BatchRun" $ \v ->
    BatchRun
      <$> v .: "id"
      <*> v .: "status"
      <*> v .: "runCount"
      <*> v .: "createdAt"

instance ToJSON BatchRun where
  toJSON BatchRun {..} =
    Aeson.object
      [ "object" .= ("batch_run" :: Text),
        "id" .= batchRunId,
        "status" .= batchRunStatus,
        "runCount" .= batchRunCount,
        "createdAt" .= batchRunCreatedAt
      ]
