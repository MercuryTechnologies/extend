-- | Extend AI API (@2026-02-09@).
--
-- This module hierarchy implements Extend's @2026-02-09@ API version alongside
-- the legacy 'Extend.V1' (@2025-04-21@) bindings without breaking existing
-- callers.
module Extend.V20260209
  ( -- * API Client
    getClientEnv,
    baseUrlFromString,

    -- * Auth & API Version
    ApiToken (..),
    ApiVersion (..),
    apiVersion20260209,

    -- * Batch run lookup
    BatchRunsAPI,
    getBatchRun,

    -- * Submodules
    module Extend.V20260209.Common,
    module Extend.V20260209.Error,
    module Extend.V20260209.Files,
    module Extend.V20260209.Workflows,
    module Extend.V20260209.Parse,
    module Extend.V20260209.Extract,
    module Extend.V20260209.Classify,
    module Extend.V20260209.Split,

    -- * Combined Servant API
    ExtendAPI,
  )
where

import Data.Proxy (Proxy (..))
import Extend.Prelude
import Extend.V20260209.Classify
import Extend.V20260209.Common
import Extend.V20260209.Error
import Extend.V20260209.Extract
import Extend.V20260209.Files
import Extend.V20260209.Parse
import Extend.V20260209.Split
import Extend.V20260209.Workflows
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as TLS
import Servant.Client (BaseUrl (..), Scheme (..))
import qualified Servant.Client as Client

-- | Parse a BaseUrl from a string, defaulting to HTTPS on port 443.
baseUrlFromString :: String -> IO BaseUrl
baseUrlFromString baseUrlStr = do
  parsedUrl <- Client.parseBaseUrl baseUrlStr
  pure
    parsedUrl
      { baseUrlScheme = Https,
        baseUrlPort = 443
      }

-- | Create a 'ClientEnv' for the Extend API.
getClientEnv :: String -> IO ClientEnv
getClientEnv baseUrlStr = do
  parsedUrl <- baseUrlFromString baseUrlStr
  let managerSettings =
        TLS.tlsManagerSettings
          { HTTP.managerResponseTimeout = HTTP.responseTimeoutNone
          }
  mgr <- TLS.newTlsManagerWith managerSettings
  pure (Client.mkClientEnv mgr parsedUrl)

-- | Servant API for @GET /batch_runs/{id}@.
type BatchRunsAPI =
  "batch_runs"
    :> Capture "id" Text
    :> Header' '[Required, Strict] "Authorization" Text
    :> Header' '[Required, Strict] "x-extend-api-version" Text
    :> Header "x-extend-workspace-id" WorkspaceId
    :> Get '[JSON] BatchRun

batchRunsAPI :: Proxy BatchRunsAPI
batchRunsAPI = Proxy

getBatchRunClient :: Text -> Text -> Text -> Maybe WorkspaceId -> ClientM BatchRun
getBatchRunClient = client batchRunsAPI

-- | Fetch a batch run status by ID (@GET /batch_runs/{id}@).
getBatchRun :: ApiToken -> ApiVersion -> Maybe WorkspaceId -> Text -> ClientM BatchRun
getBatchRun (ApiToken token) (ApiVersion version) mWs batchId =
  getBatchRunClient batchId ("Bearer " <> token) version mWs

-- | Combined Servant API for JSON endpoints in @2026-02-09@.
type ExtendAPI =
  FilesAPI
    :<|> WorkflowsAPI
    :<|> ParseAPI
    :<|> ExtractAPI
    :<|> ClassifyAPI
    :<|> SplitAPI
    :<|> BatchRunsAPI
