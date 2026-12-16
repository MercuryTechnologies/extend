-- | Structured error responses for the Extend API (@2026-02-09@).
module Extend.V20260209.Error
  ( ApiError (..),
    parseApiError,
  )
where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Extend.Prelude

-- | Standard error payload returned by all @2026-02-09@ endpoints.
data ApiError = ApiError
  { apiErrorCode :: Text,
    apiErrorMessage :: Text,
    apiErrorRetryable :: Bool,
    apiErrorRequestId :: Maybe Text,
    apiErrorDocUrl :: Maybe Text,
    apiErrorRunId :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

instance FromJSON ApiError where
  parseJSON = withObject "ApiError" $ \v ->
    ApiError
      <$> v .: "code"
      <*> v .: "message"
      <*> v .: "retryable"
      <*> v .:? "requestId"
      <*> v .:? "docUrl"
      <*> v .:? "runId"

instance ToJSON ApiError where
  toJSON ApiError {..} =
    Aeson.object $
      [ "code" .= apiErrorCode,
        "message" .= apiErrorMessage,
        "retryable" .= apiErrorRetryable
      ]
        <> catMaybes
          [ ("requestId" .=) <$> apiErrorRequestId,
            ("docUrl" .=) <$> apiErrorDocUrl,
            ("runId" .=) <$> apiErrorRunId
          ]

-- | Decode an 'ApiError' from a raw HTTP error body (such as 'responseBody' on a 'FailureResponse').
parseApiError :: LBS.ByteString -> Maybe ApiError
parseApiError = Aeson.decode
