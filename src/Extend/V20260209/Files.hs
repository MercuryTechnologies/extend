-- | File operations for the Extend API (@2026-02-09@), including multipart
-- upload with @convertToPdf@.
module Extend.V20260209.Files
  ( -- * Types
    File (..),
    UploadFileRequest (..),

    -- * Multipart upload
    buildUploadFileRequest,
    uploadFile,

    -- * Servant API
    FilesAPI,
    getFile,
    listFiles,
    deleteFile,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad.Trans.Except (ExceptT (..))
import Control.Monad.Trans.Reader (ReaderT (..))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as BS8
import Data.Proxy (Proxy (..))
import qualified Data.Sequence as Seq
import Extend.Prelude
import Extend.V20260209.Common
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.MultipartFormData as Multipart
import Network.HTTP.Types.Method (methodPost)
import Network.HTTP.Types.Status (statusIsSuccessful)
import Servant.Client.Core (BaseUrl (..), ClientError (..), Scheme (..))
import qualified Servant.Client.Core as ClientCore
import Servant.Client.Internal.HttpClient (ClientEnv (..), ClientM (..))

-- | File resource returned by @POST /files/upload@ and @GET /files/{id}@.
--
-- @filePresignedUrl@ is populated on @GET /files/{id}@ (valid for 15 minutes)
-- and is @Nothing@ on @POST /files/upload@.
data File = File
  { fileId :: Text,
    fileName :: Text,
    fileType :: Maybe FileType,
    filePresignedUrl :: Maybe Text,
    fileParentFileId :: Maybe Text,
    fileContents :: Maybe Value,
    fileMetadata :: FileMetadata,
    fileDataRetention :: Maybe DataRetentionState,
    fileCreatedAt :: UTCTime,
    fileUpdatedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON File where
  parseJSON = withObject "File" $ \v ->
    File
      <$> v .: "id"
      <*> v .: "name"
      <*> v .:? "type"
      <*> v .:? "presignedUrl"
      <*> v .:? "parentFileId"
      <*> v .:? "contents"
      <*> v .: "metadata"
      <*> v .:? "dataRetention"
      <*> v .: "createdAt"
      <*> v .: "updatedAt"

instance ToJSON File where
  toJSON File {..} =
    Aeson.object $
      [ "object" .= ("file" :: Text),
        "id" .= fileId,
        "name" .= fileName,
        "type" .= fileType,
        "presignedUrl" .= filePresignedUrl,
        "parentFileId" .= fileParentFileId,
        "contents" .= fileContents,
        "metadata" .= fileMetadata,
        "createdAt" .= fileCreatedAt,
        "updatedAt" .= fileUpdatedAt
      ]
        <> catMaybes [("dataRetention" .=) <$> fileDataRetention]

-- | Request payload for @POST /files/upload@ (@multipart/form-data@).
data UploadFileRequest = UploadFileRequest
  { -- | File name sent in the multipart @Content-Disposition@ header (e.g. @"email.html"@).
    uploadFileName :: Text,
    -- | Raw file bytes.
    uploadFileContents :: ByteString,
    -- | Optional MIME type override for the @file@ part (e.g. @"text/html"@).
    uploadFileContentType :: Maybe ByteString,
    -- | Optional password to unlock a password-protected PDF.
    uploadFilePassword :: Maybe Text,
    -- | When @Just True@, Extend converts supported formats (HTML, images including HEIC/HEIF,
    -- Word, PowerPoint, Excel) to PDF.
    uploadFileConvertToPdf :: Maybe Bool
  }
  deriving stock (Show, Eq, Generic)

-- | Build the multipart @POST /files/upload@ 'HTTP.Request'.
--
-- Exported so callers with their own instrumented HTTP stack can execute the
-- request directly while reusing the exact wire format.
buildUploadFileRequest ::
  BaseUrl ->
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  UploadFileRequest ->
  IO HTTP.Request
buildUploadFileRequest targetBaseUrl (ApiToken token) (ApiVersion version) mWorkspaceId UploadFileRequest {..} = do
  let schemePrefix = case baseUrlScheme targetBaseUrl of
        Http -> "http://"
        Https -> "https://"
      stripSlashes = reverse . dropWhile (== '/') . reverse . dropWhile (== '/')
      trimmedBasePath = stripSlashes (baseUrlPath targetBaseUrl)
      basePath =
        if null trimmedBasePath
          then "/files/upload"
          else "/" <> trimmedBasePath <> "/files/upload"
      urlStr =
        schemePrefix
          <> baseUrlHost targetBaseUrl
          <> ":"
          <> show (baseUrlPort targetBaseUrl)
          <> basePath
  initReq <- HTTP.parseRequest urlStr
  let queryParams = case uploadFileConvertToPdf of
        Just True -> [("convertToPdf", Just "true")]
        Just False -> [("convertToPdf", Just "false")]
        Nothing -> []
      authHeaders =
        [ ("Authorization", encodeUtf8 ("Bearer " <> token)),
          ("x-extend-api-version", encodeUtf8 version)
        ]
          <> maybeToList ((\ws -> ("x-extend-workspace-id", encodeUtf8 (unWorkspaceId ws))) <$> mWorkspaceId)
      baseFilePart =
        Multipart.partFileRequestBody
          "file"
          (unpack uploadFileName)
          (HTTP.RequestBodyBS uploadFileContents)
      filePart = case uploadFileContentType of
        Nothing -> baseFilePart
        Just ct -> baseFilePart {Multipart.partContentType = Just ct}
      parts =
        filePart
          : maybeToList (Multipart.partBS "password" . encodeUtf8 <$> uploadFilePassword)
      reqWithMeta =
        HTTP.setQueryString queryParams $
          initReq
            { HTTP.method = methodPost,
              HTTP.requestHeaders = authHeaders <> HTTP.requestHeaders initReq
            }
  Multipart.formDataBody parts reqWithMeta

-- | Upload a file via @POST /files/upload@ (@multipart/form-data@) inside 'ClientM'.
uploadFile ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  UploadFileRequest ->
  ClientM File
uploadFile token version mWorkspaceId uploadReq =
  ClientM . ReaderT $ \env -> ExceptT $ do
    let reqUrl = baseUrl env
    httpResult <- try @SomeException $ do
      req <- buildUploadFileRequest reqUrl token version mWorkspaceId uploadReq
      HTTP.httpLbs req (manager env)
    case httpResult of
      Left exc -> pure (Left (ConnectionError exc))
      Right resp -> do
        let status = HTTP.responseStatus resp
            body = HTTP.responseBody resp
            servantResp =
              ClientCore.Response
                { ClientCore.responseStatusCode = status,
                  ClientCore.responseHeaders = Seq.fromList (HTTP.responseHeaders resp),
                  ClientCore.responseHttpVersion = HTTP.responseVersion resp,
                  ClientCore.responseBody = body
                }
            reqPath = BS8.pack (baseUrlPath reqUrl) <> "/files/upload"
            dummyReq =
              ClientCore.defaultRequest
                { ClientCore.requestPath = (reqUrl, reqPath),
                  ClientCore.requestMethod = methodPost,
                  ClientCore.requestBody = Nothing
                }
        if not (statusIsSuccessful status)
          then pure (Left (FailureResponse dummyReq servantResp))
          else case Aeson.eitherDecode body of
            Left decodeErr -> pure (Left (DecodeFailure (pack decodeErr) servantResp))
            Right file -> pure (Right file)

-- | Servant API for JSON file endpoints (@GET /files/{id}@, @GET /files@, @DELETE /files/{id}@).
type FilesAPI =
  "files"
    :> Capture "id" Text
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> QueryParam "rawText" Bool
    :> QueryParam "markdown" Bool
    :> QueryParam "html" Bool
    :> Get '[JSON] File
    :<|> "files"
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> QueryParam "nameContains" Text
      :> QueryParam "sortDir" SortDir
      :> QueryParam "nextPageToken" Text
      :> QueryParam "maxPageSize" Int
      :> Get '[JSON] (ListResponse FileSummary)
    :<|> "files"
      :> Capture "id" Text
      :> Header' '[Required, Strict] "Authorization" Text
      :> Header' '[Required, Strict] "x-extend-api-version" Text
      :> Header "x-extend-workspace-id" WorkspaceId
      :> Delete '[JSON] DeleteResponse

filesAPI :: Proxy FilesAPI
filesAPI = Proxy

getFileClient ::
  Text ->
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  ClientM File
listFilesClient ::
  Text ->
  Text ->
  Maybe WorkspaceId ->
  Maybe Text ->
  Maybe SortDir ->
  Maybe Text ->
  Maybe Int ->
  ClientM (ListResponse FileSummary)
deleteFileClient ::
  Text ->
  Text ->
  Text ->
  Maybe WorkspaceId ->
  ClientM DeleteResponse
getFileClient :<|> listFilesClient :<|> deleteFileClient = client filesAPI

-- | Fetch a file by ID (@GET /files/{id}@), including its 15-minute @presignedUrl@.
getFile ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  -- | File ID (@file_...@)
  Text ->
  -- | Deprecated in @2026-02-09@: include raw text content
  Maybe Bool ->
  -- | Deprecated in @2026-02-09@: include markdown content
  Maybe Bool ->
  -- | Deprecated in @2026-02-09@: include HTML content
  Maybe Bool ->
  ClientM File
getFile (ApiToken token) (ApiVersion version) mWorkspaceId fId rawText markdown html =
  getFileClient fId ("Bearer " <> token) version mWorkspaceId rawText markdown html

-- | List files in the workspace (@GET /files@).
listFiles ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  -- | Filter by substring in file name
  Maybe Text ->
  -- | Sort direction
  Maybe SortDir ->
  -- | Cursor token for pagination
  Maybe Text ->
  -- | Max items per page
  Maybe Int ->
  ClientM (ListResponse FileSummary)
listFiles (ApiToken token) (ApiVersion version) mWorkspaceId nameContains sortDir nextPageToken maxPageSize =
  listFilesClient ("Bearer " <> token) version mWorkspaceId nameContains sortDir nextPageToken maxPageSize

-- | Permanently delete a file (@DELETE /files/{id}@).
deleteFile ::
  ApiToken ->
  ApiVersion ->
  Maybe WorkspaceId ->
  -- | File ID (@file_...@)
  Text ->
  ClientM DeleteResponse
deleteFile (ApiToken token) (ApiVersion version) mWorkspaceId fId =
  deleteFileClient fId ("Bearer " <> token) version mWorkspaceId
