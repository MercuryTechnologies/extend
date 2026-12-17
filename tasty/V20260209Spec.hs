{-# LANGUAGE OverloadedStrings #-}

module V20260209Spec (v20260209Tests) where

import Data.Aeson (Result (Error, Success), Value (..), fromJSON, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Extend.V20260209
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Method (methodPost)
import Servant.Client (BaseUrl (..), Scheme (..))
import Test.Tasty
import Test.Tasty.HUnit
import Web.HttpApiData (toUrlPiece)

v20260209Tests :: TestTree
v20260209Tests =
  testGroup
    "Extend API 2026-02-09 Tests"
    [ testCase "apiVersion20260209 constant" $
        unApiVersion apiVersion20260209 @?= "2026-02-09",
      testGroup
        "ApiError"
        [ testCase "decodes structured 2026-02-09 error body" $
            let raw =
                  Aeson.encode $
                    Aeson.object
                      [ "code" .= ("RATE_LIMIT_EXCEEDED" :: Text),
                        "message" .= ("Too many requests" :: Text),
                        "retryable" .= True,
                        "requestId" .= ("req_123" :: Text),
                        "docUrl" .= ("https://docs.extend.ai/errors" :: Text),
                        "runId" .= ("workflow_run_123" :: Text)
                      ]
             in case parseApiError raw of
                  Just err -> do
                    apiErrorCode err @?= "RATE_LIMIT_EXCEEDED"
                    apiErrorRetryable err @?= True
                    apiErrorRequestId err @?= Just "req_123"
                    apiErrorRunId err @?= Just "workflow_run_123"
                  Nothing -> assertFailure "Failed to decode ApiError"
        ],
      testGroup
        "FileInput & FileRef"
        [ testCase "FileInputId JSON round trip" $
            let inp = FileInputId "file_abc"
             in fromJSON (toJSON inp) @?= Success inp,
          testCase "FileInputUrl with password settings JSON round trip" $
            let inp =
                  FileInputUrl
                    { fileInputUrl = "https://example.com/receipt.pdf",
                      fileInputName = Just "receipt.pdf",
                      fileInputSettings = Just (FileFromUrlSettings (Just "secret"))
                    }
             in fromJSON (toJSON inp) @?= Success inp,
          testCase "FileInputText JSON round trip" $
            let inp = FileInputText "Receipt text" (Just "receipt.txt")
             in fromJSON (toJSON inp) @?= Success inp,
          testCase "MultiFilePackageItem preserves pageRanges" $
            let item =
                  MultiFilePackageItem
                    { multiFilePackageItemFile = FileRefId "file_123",
                      multiFilePackageItemPageRanges = Just [PageRange 1 2]
                    }
             in fromJSON (toJSON item) @?= Success item
        ],
      testGroup
        "Files"
        [ testCase "decodes flat 2026-02-09 File response with presignedUrl" $
            let json =
                  Aeson.object
                    [ "object" .= ("file" :: Text),
                      "id" .= ("file_xK9mLPqRtN3vS8wF5hB2cQ" :: Text),
                      "name" .= ("email.pdf" :: Text),
                      "type" .= ("PDF" :: Text),
                      "presignedUrl" .= ("https://s3.example.com/converted.pdf?sig=abc" :: Text),
                      "parentFileId" .= Null,
                      "contents" .= Null,
                      "metadata" .= Aeson.object ["pageCount" .= (2 :: Int)],
                      "dataRetention"
                        .= Aeson.object
                          [ "mode" .= ("workspace_default" :: Text),
                            "status" .= ("available" :: Text)
                          ],
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
             in case fromJSON json of
                  Success file -> do
                    fileId file @?= "file_xK9mLPqRtN3vS8wF5hB2cQ"
                    fileName file @?= "email.pdf"
                    fileType file @?= Just FileTypePDF
                    filePresignedUrl file @?= Just "https://s3.example.com/converted.pdf?sig=abc"
                    fileDataRetention file
                      @?= Just (DataRetentionState DataRetentionWorkspaceDefault DataRetentionAvailable)
                  Error err -> assertFailure ("Failed to decode File: " <> err),
          testCase "buildUploadFileRequest sets multipart, convertToPdf=true, and headers" $ do
            let target = BaseUrl Https "api.extend.ai" 443 ""
                uploadReq =
                  UploadFileRequest
                    { uploadFileName = "email.html",
                      uploadFileContents = "<html><body>Receipt $12.34</body></html>",
                      uploadFileContentType = Just "text/html",
                      uploadFilePassword = Just "pw123",
                      uploadFileConvertToPdf = Just True
                    }
            req <-
              buildUploadFileRequest
                target
                (ApiToken "ext_test_key")
                apiVersion20260209
                (Just (WorkspaceId "ws_123"))
                uploadReq
            HTTP.method req @?= methodPost
            HTTP.path req @?= "/files/upload"
            HTTP.queryString req @?= "?convertToPdf=true"
            lookup "Authorization" (HTTP.requestHeaders req) @?= Just "Bearer ext_test_key"
            lookup "x-extend-api-version" (HTTP.requestHeaders req) @?= Just "2026-02-09"
            lookup "x-extend-workspace-id" (HTTP.requestHeaders req) @?= Just "ws_123"
            case lookup "Content-Type" (HTTP.requestHeaders req) of
              Just ct -> assertBool "Expected multipart/form-data Content-Type" (BS.isPrefixOf "multipart/form-data" ct)
              Nothing -> assertFailure "Missing Content-Type header",
          testCase "decodes ListResponse FileSummary and DeleteResponse" $ do
            let listJson =
                  Aeson.object
                    [ "object" .= ("list" :: Text),
                      "data"
                        .= [ Aeson.object
                               [ "object" .= ("file" :: Text),
                                 "id" .= ("file_1" :: Text),
                                 "name" .= ("receipt.pdf" :: Text),
                                 "type" .= ("PDF" :: Text),
                                 "parentFileId" .= Null,
                                 "metadata" .= Aeson.object [],
                                 "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                                 "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                               ]
                           ],
                      "nextPageToken" .= ("tok_next" :: Text)
                    ]
            case fromJSON listJson :: Result (ListResponse FileSummary) of
              Success res -> do
                listResponseObject res @?= "list"
                length (listResponseData res) @?= 1
                listResponseNextPageToken res @?= Just "tok_next"
              Error err -> assertFailure ("Failed to decode ListResponse: " <> err)
            case fromJSON (Aeson.object ["id" .= ("file_1" :: Text)]) of
              Success del -> deleteResponseId del @?= "file_1"
              Error err -> assertFailure ("Failed to decode DeleteResponse: " <> err)
        ],
      testGroup
        "Workflows"
        [ testCase "CreateWorkflowRunRequest JSON round trip" $
            let req =
                  CreateWorkflowRunRequest
                    { createWorkflowRunWorkflow = WorkflowReference "workflow_abc" (Just "3"),
                      createWorkflowRunFile = Just (FileInputId "file_123"),
                      createWorkflowRunPackage = Nothing,
                      createWorkflowRunOutputs = Nothing,
                      createWorkflowRunPriority = Just 50,
                      createWorkflowRunMetadata = Just (Map.fromList [("documentType", String "receipt")]),
                      createWorkflowRunSecrets = Nothing
                    }
             in fromJSON (toJSON req) @?= Success req,
          testCase "decodes flat 2026-02-09 WorkflowRun with stepRuns" $
            let json =
                  Aeson.object
                    [ "object" .= ("workflow_run" :: Text),
                      "id" .= ("workflow_run_123" :: Text),
                      "workflow"
                        .= Aeson.object
                          [ "object" .= ("workflow" :: Text),
                            "id" .= ("workflow_abc" :: Text),
                            "name" .= ("Receipt Parsing" :: Text),
                            "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                            "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text),
                            "createdBy" .= Null
                          ],
                      "workflowVersion"
                        .= Aeson.object
                          [ "object" .= ("workflow_version" :: Text),
                            "id" .= ("workflow_version_1" :: Text),
                            "version" .= ("3" :: Text),
                            "name" .= Null,
                            "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                            "createdBy" .= Null
                          ],
                      "dashboardUrl" .= ("https://dashboard.extend.ai/workflows/workflow_run_123" :: Text),
                      "status" .= ("PROCESSED" :: Text),
                      "metadata" .= Aeson.object ["documentType" .= ("receipt" :: Text)],
                      "batchId" .= Null,
                      "files" .= ([] :: [Value]),
                      "failureReason" .= Null,
                      "failureMessage" .= Null,
                      "initialRunAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "reviewedByUser" .= Null,
                      "reviewed" .= False,
                      "rejectionNote" .= Null,
                      "reviewedAt" .= Null,
                      "startTime" .= ("2026-02-09T12:00:01Z" :: Text),
                      "endTime" .= ("2026-02-09T12:00:05Z" :: Text),
                      "stepRuns"
                        .= [ Aeson.object
                               [ "object" .= ("workflow_step_run" :: Text),
                                 "id" .= ("workflow_step_run_1" :: Text),
                                 "workflowRunId" .= ("workflow_run_123" :: Text),
                                 "stepType" .= ("EXTRACT" :: Text),
                                 "status" .= ("PROCESSED" :: Text),
                                 "files" .= ([] :: [Value]),
                                 "step" .= Aeson.object ["name" .= ("Extract Receipt" :: Text)],
                                 "result" .= Aeson.object ["extractRun" .= Aeson.object ["status" .= ("PROCESSED" :: Text)]]
                               ]
                           ],
                      "usage" .= Aeson.object ["credits" .= (1.5 :: Double)]
                    ]
             in case fromJSON json of
                  Success run -> do
                    workflowRunId run @?= "workflow_run_123"
                    workflowRunStatus run @?= WorkflowProcessed
                    length (workflowRunStepRuns run) @?= 1
                    case workflowRunStepRuns run of
                      [step] -> do
                        workflowStepRunStepType step @?= "EXTRACT"
                        workflowStepRunStatus step @?= StepProcessed
                      _ -> assertFailure "Expected exactly one step run"
                  Error err -> assertFailure ("Failed to decode WorkflowRun: " <> err)
        ],
      testGroup
        "Parse, Extract, Classify, Split"
        [ testCase "decodes ParseRun with chunks" $
            let json =
                  Aeson.object
                    [ "object" .= ("parse_run" :: Text),
                      "id" .= ("pr_123" :: Text),
                      "batchId" .= Null,
                      "file" .= Null,
                      "status" .= ("PROCESSED" :: Text),
                      "failureReason" .= Null,
                      "failureMessage" .= Null,
                      "metadata" .= Aeson.object [],
                      "output"
                        .= Aeson.object
                          [ "chunks"
                              .= [ Aeson.object
                                     [ "object" .= ("chunk" :: Text),
                                       "type" .= ("page" :: Text),
                                       "content" .= ("Total: $12.34" :: Text),
                                       "metadata" .= Aeson.object ["pageRange" .= Aeson.object ["start" .= (1 :: Int), "end" .= (1 :: Int)]],
                                       "blocks" .= ([] :: [Value])
                                     ]
                                 ]
                          ],
                      "outputUrl" .= Null,
                      "metrics" .= Null,
                      "config" .= Aeson.object [],
                      "usage" .= Aeson.object ["credits" .= (1 :: Int)],
                      "cacheHit" .= True
                    ]
             in case fromJSON json of
                  Success run -> do
                    parseRunId run @?= "pr_123"
                    parseRunStatus run @?= RunProcessed
                    parseRunCacheHit run @?= True
                    case parseRunOutput run of
                      Just out -> length (parseRunOutputChunks out) @?= 1
                      Nothing -> assertFailure "Expected ParseRunOutput"
                  Error err -> assertFailure ("Failed to decode ParseRun: " <> err),
          testCase "ParseResponseType encodes to json and url query values" $ do
            toUrlPiece ParseResponseJson @?= "json"
            toUrlPiece ParseResponseUrl @?= "url",
          testCase "ExtractOutput decodes both JSON-schema and legacy field-map variants" $ do
            let jsonOut =
                  Aeson.object
                    [ "value" .= Aeson.object ["total" .= ("12.34" :: Text)],
                      "metadata" .= Aeson.object []
                    ]
            case fromJSON jsonOut of
              Success (ExtractOutputJson val mMeta) -> do
                val @?= Aeson.object ["total" .= ("12.34" :: Text)]
                mMeta @?= Just (Aeson.object [])
              other -> assertFailure ("Expected ExtractOutputJson, got: " <> show other)

            let legacyField =
                  Aeson.object
                    [ "id" .= ("field_total" :: Text),
                      "type" .= ("string" :: Text),
                      "value" .= ("12.34" :: Text),
                      "confidence" .= (0.95 :: Double),
                      "references" .= ([] :: [Value])
                    ]
                legacyRunJson =
                  Aeson.object
                    [ "object" .= ("extract_run" :: Text),
                      "id" .= ("er_legacy" :: Text),
                      "status" .= ("PROCESSED" :: Text),
                      "output" .= Aeson.object ["total" .= legacyField],
                      "initialOutput" .= Aeson.object ["value" .= legacyField],
                      "reviewedOutput" .= Aeson.object ["total" .= legacyField],
                      "reviewed" .= True,
                      "edited" .= False,
                      "dashboardUrl" .= ("https://dashboard.extend.ai/extract/er_legacy" :: Text),
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
            case fromJSON legacyRunJson of
              Success er -> do
                case extractRunOutput er of
                  Just (ExtractOutputLegacy fields) -> Map.member "total" fields @?= True
                  other -> assertFailure ("Expected ExtractOutputLegacy output, got: " <> show other)
                case extractRunInitialOutput er of
                  Just (ExtractOutputLegacy fields) -> Map.member "value" fields @?= True
                  other -> assertFailure ("Expected ExtractOutputLegacy initialOutput, got: " <> show other)
                case extractRunReviewedOutput er of
                  Just (ExtractOutputLegacy fields) -> Map.member "total" fields @?= True
                  other -> assertFailure ("Expected ExtractOutputLegacy reviewedOutput, got: " <> show other)
              Error err -> assertFailure ("Failed to decode legacy ExtractRun: " <> err),
          testCase "ExtractRequest JSON round trip with overrideConfig" $
            let req =
                  ExtractRequest
                    { extractRequestExtractor =
                        Just
                          ExtractorRef
                            { extractorRefId = "ex_stmt",
                              extractorRefVersion = Just "latest",
                              extractorRefOverrideConfig = Just (Aeson.object ["baseProcessor" .= ("extraction_light" :: Text)])
                            },
                      extractRequestConfig = Nothing,
                      extractRequestFile = Just (FileInputId "file_123"),
                      extractRequestPackage = Nothing,
                      extractRequestMetadata = Nothing
                    }
             in fromJSON (toJSON req) @?= Success req,
          testCase "decodes ExtractRun, ClassifyRun, SplitRun, and BatchRun" $ do
            let extractJson =
                  Aeson.object
                    [ "object" .= ("extract_run" :: Text),
                      "id" .= ("er_1" :: Text),
                      "status" .= ("PROCESSED" :: Text),
                      "output" .= Aeson.object ["value" .= Aeson.object ["total" .= ("12.34" :: Text)]],
                      "reviewed" .= False,
                      "edited" .= False,
                      "dashboardUrl" .= ("https://dashboard.extend.ai/extract/er_1" :: Text),
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
            case fromJSON extractJson of
              Success er -> do
                extractRunId er @?= "er_1"
                extractRunStatus er @?= RunProcessed
              Error err -> assertFailure ("Failed to decode ExtractRun: " <> err)

            let classifyJson =
                  Aeson.object
                    [ "object" .= ("classify_run" :: Text),
                      "id" .= ("clr_1" :: Text),
                      "status" .= ("PROCESSED" :: Text),
                      "output"
                        .= Aeson.object
                          [ "id" .= ("cls_receipt" :: Text),
                            "type" .= ("receipt" :: Text),
                            "confidence" .= (0.98 :: Double)
                          ],
                      "reviewed" .= False,
                      "edited" .= False,
                      "dashboardUrl" .= ("https://dashboard.extend.ai/classify/clr_1" :: Text),
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
            case fromJSON classifyJson of
              Success cr -> do
                classifyRunId cr @?= "clr_1"
                (classifyOutputType <$> classifyRunOutput cr) @?= Just "receipt"
              Error err -> assertFailure ("Failed to decode ClassifyRun: " <> err)

            let splitJson =
                  Aeson.object
                    [ "object" .= ("split_run" :: Text),
                      "id" .= ("sr_1" :: Text),
                      "status" .= ("PROCESSED" :: Text),
                      "output"
                        .= Aeson.object
                          [ "splits"
                              .= [ Aeson.object
                                     [ "id" .= ("spl_1" :: Text),
                                       "classificationId" .= ("cls_1" :: Text),
                                       "type" .= ("receipt" :: Text),
                                       "identifier" .= ("1" :: Text),
                                       "observation" .= ("Page 1 is a receipt" :: Text),
                                       "startPage" .= (1 :: Int),
                                       "endPage" .= (1 :: Int),
                                       "fileId" .= ("file_sub_1" :: Text),
                                       "confidence" .= ("high" :: Text)
                                     ]
                                 ]
                          ],
                      "reviewed" .= False,
                      "edited" .= False,
                      "dashboardUrl" .= ("https://dashboard.extend.ai/split/sr_1" :: Text),
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text),
                      "updatedAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
            case fromJSON splitJson of
              Success sr -> do
                splitRunId sr @?= "sr_1"
                case splitOutputSplits <$> splitRunOutput sr of
                  Just [seg] -> splitSegmentConfidence seg @?= Just SplitConfidenceHigh
                  other -> assertFailure ("Expected one split segment, got: " <> show other)
              Error err -> assertFailure ("Failed to decode SplitRun: " <> err)
            fromJSON (toJSON SplitConfidenceLow) @?= Success SplitConfidenceLow
            fromJSON (toJSON SplitConfidenceMedium) @?= Success SplitConfidenceMedium
            fromJSON (toJSON SplitConfidenceHigh) @?= Success SplitConfidenceHigh

            let batchJson =
                  Aeson.object
                    [ "object" .= ("batch_run" :: Text),
                      "id" .= ("bpr_1" :: Text),
                      "status" .= ("PROCESSING" :: Text),
                      "runCount" .= (10 :: Int),
                      "createdAt" .= ("2026-02-09T12:00:00Z" :: Text)
                    ]
            case fromJSON batchJson of
              Success br -> do
                batchRunId br @?= "bpr_1"
                batchRunStatus br @?= BatchProcessing
                batchRunCount br @?= 10
              Error err -> assertFailure ("Failed to decode BatchRun: " <> err)
        ]
    ]
