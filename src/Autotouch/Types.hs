{-# LANGUAGE OverloadedStrings #-}

-- | Core request, response, query, configuration, and error types for the
-- Autotouch AI REST API SDK.
module Autotouch.Types
  ( -- * Transport types
    AutotouchRequest (..)
  , AutotouchResponse (..)
  , Transport

    -- * Configuration
  , ClientConfig (..)
  , defaultBaseUrl
  , sdkVersion
  , defaultUserAgent
  , envApiKey
  , envBaseUrl
  , defaultClientConfig

    -- * Errors
  , ApiErrorDetail (..)
  , AutotouchError (..)
  , formatError
  , extractApiErrorMessage
  , isAuthError
  , isForbidden
  , isNotFound
  , isValidationError
  , isRateLimited
  , isServerError

    -- * Query builders
  , LeadQuery (..)
  , defaultLeadQuery
  , CompanyQuery (..)
  , defaultCompanyQuery
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

-- | Default Autotouch REST API base URL.
defaultBaseUrl :: Text
defaultBaseUrl = "https://app.autotouch.ai/api"

-- | Current SDK version.
sdkVersion :: Text
sdkVersion = "0.1.0"

-- | Default @User-Agent@ header sent by the SDK.
defaultUserAgent :: Text
defaultUserAgent = "autotouch-haskell/" <> sdkVersion

-- | Environment variable read for the Developer API Key.
envApiKey :: String
envApiKey = "AUTOTOUCH_API_KEY"

-- | Optional environment variable read for overriding the API base URL.
envBaseUrl :: String
envBaseUrl = "AUTOTOUCH_BASE_URL"

-- | Low-level HTTP request passed to a 'Transport'.
data AutotouchRequest = AutotouchRequest
  { reqMethod :: !ByteString
    -- ^ Uppercase HTTP method (e.g. @"GET"@, @"POST"@, @"PUT"@, @"PATCH"@).
  , reqUrl :: !Text
    -- ^ Full request URL.
  , reqHeaders :: ![(ByteString, ByteString)]
    -- ^ Request headers as name/value pairs.
  , reqBody :: !(Maybe LBS.ByteString)
    -- ^ Optional UTF-8 JSON request body.
  }
  deriving (Eq, Show)

-- | Low-level HTTP response returned by a 'Transport'.
data AutotouchResponse = AutotouchResponse
  { respStatus :: !Int
    -- ^ HTTP status code.
  , respHeaders :: ![(ByteString, ByteString)]
    -- ^ Response headers as name/value pairs.
  , respBody :: !LBS.ByteString
    -- ^ Raw response body bytes.
  }
  deriving (Eq, Show)

-- | Pluggable HTTP transport function used by 'Autotouch.Client.Client'.
type Transport = AutotouchRequest -> IO (Either Text AutotouchResponse)

-- | Configuration used to construct an 'Autotouch.Client.Client'.
data ClientConfig = ClientConfig
  { cfgApiKey :: !Text
    -- ^ Scoped Autotouch Developer API Key.
  , cfgBaseUrl :: !Text
    -- ^ Base API URL (defaults to 'defaultBaseUrl').
  , cfgTimeoutSeconds :: !Int
    -- ^ Request timeout in seconds (defaults to @30@).
  , cfgUserAgent :: !Text
    -- ^ @User-Agent@ header value (defaults to 'defaultUserAgent').
  , cfgTransport :: !(Maybe Transport)
    -- ^ Optional custom transport; when 'Nothing', TLS @http-client@ is used.
  }

-- | Build a 'ClientConfig' with default base URL, 30-second timeout, and
-- default TLS HTTP transport.
defaultClientConfig :: Text -> ClientConfig
defaultClientConfig apiKey = ClientConfig
  { cfgApiKey = apiKey
  , cfgBaseUrl = defaultBaseUrl
  , cfgTimeoutSeconds = 30
  , cfgUserAgent = defaultUserAgent
  , cfgTransport = Nothing
  }

-- | Details of a non-2xx HTTP response returned by the Autotouch API.
data ApiErrorDetail = ApiErrorDetail
  { apiErrorStatus :: !Int
    -- ^ HTTP status code.
  , apiErrorMessage :: !Text
    -- ^ Extracted error message.
  , apiErrorRawBody :: !Text
    -- ^ Raw response body text.
  , apiErrorBody :: !(Maybe Value)
    -- ^ Parsed JSON response body when valid JSON was returned.
  }
  deriving (Eq, Show)

-- | Structured SDK error covering configuration, client-side validation,
-- transport failures, JSON decoding failures, and API errors.
data AutotouchError
  = ConfigError !Text
  | ValidationError !Text
  | TransportError !Text
  | DecodeError !Text !Text
  | ApiError !ApiErrorDetail
  deriving (Eq, Show)

-- | Format an 'AutotouchError' as a human-readable string.
formatError :: AutotouchError -> Text
formatError err = case err of
  ConfigError msg -> "autotouch config error: " <> msg
  ValidationError msg -> "autotouch validation error: " <> msg
  TransportError msg -> "autotouch transport error: " <> msg
  DecodeError msg _ -> "autotouch decode error: " <> msg
  ApiError ae ->
    "autotouch API error ("
      <> T.pack (show (apiErrorStatus ae))
      <> "): "
      <> apiErrorMessage ae

nonEmptyText :: Value -> Maybe Text
nonEmptyText (String s) =
  let t = T.strip s
  in if T.null t then Nothing else Just t
nonEmptyText _ = Nothing

extractDetailArray :: V.Vector Value -> Maybe Text
extractDetailArray arr =
  let parts = mapMaybe extractItem (V.toList arr)
  in if null parts then Nothing else Just (T.intercalate "; " parts)
  where
    extractItem v = case v of
      String _ -> nonEmptyText v
      Object obj ->
        case KM.lookup (Key.fromText "msg") obj >>= nonEmptyText of
          Just m -> Just m
          Nothing -> KM.lookup (Key.fromText "message") obj >>= nonEmptyText
      _ -> Nothing

-- | Extract a concise error message from an API response body.
extractApiErrorMessage :: Int -> Text -> Maybe Value -> Text
extractApiErrorMessage status rawBody mJson =
  case mJson >>= fromJson of
    Just msg -> msg
    Nothing ->
      let trimmed = T.strip rawBody
      in if not (T.null trimmed)
           then trimmed
           else "HTTP " <> T.pack (show status)
  where
    fromJson (Object obj) =
      case KM.lookup (Key.fromText "detail") obj of
        Just (String s) -> nonEmptyText (String s)
        Just (Array arr) -> extractDetailArray arr
        _ ->
          case KM.lookup (Key.fromText "message") obj >>= nonEmptyText of
            Just m -> Just m
            Nothing -> KM.lookup (Key.fromText "error") obj >>= nonEmptyText
    fromJson _ = Nothing

-- | Returns 'True' for HTTP 401 authentication errors.
isAuthError :: AutotouchError -> Bool
isAuthError (ApiError ae) = apiErrorStatus ae == 401
isAuthError _ = False

-- | Returns 'True' for HTTP 403 permission errors.
isForbidden :: AutotouchError -> Bool
isForbidden (ApiError ae) = apiErrorStatus ae == 403
isForbidden _ = False

-- | Returns 'True' for HTTP 404 not-found errors.
isNotFound :: AutotouchError -> Bool
isNotFound (ApiError ae) = apiErrorStatus ae == 404
isNotFound _ = False

-- | Returns 'True' for client-side 'ValidationError' or HTTP 400 / 422 errors.
isValidationError :: AutotouchError -> Bool
isValidationError (ValidationError _) = True
isValidationError (ApiError ae) = apiErrorStatus ae == 400 || apiErrorStatus ae == 422
isValidationError _ = False

-- | Returns 'True' for HTTP 429 rate-limit errors.
isRateLimited :: AutotouchError -> Bool
isRateLimited (ApiError ae) = apiErrorStatus ae == 429
isRateLimited _ = False

-- | Returns 'True' for HTTP 5xx server errors.
isServerError :: AutotouchError -> Bool
isServerError (ApiError ae) = apiErrorStatus ae >= 500 && apiErrorStatus ae < 600
isServerError _ = False

-- | Options for @POST /leads/query@.
data LeadQuery = LeadQuery
  { leadQuerySearch :: !(Maybe Text)
  , leadQueryFilter :: !(Maybe Value)
  , leadQuerySort :: !(Maybe Value)
  , leadQueryLimit :: !Int
  , leadQueryCursor :: !(Maybe Text)
  , leadQueryIncludeCount :: !(Maybe Bool)
  , leadQueryIncludeResearchData :: !(Maybe Bool)
  , leadQueryVisibleColumns :: ![Text]
  }
  deriving (Eq, Show)

-- | Default lead query with a page size of 25.
defaultLeadQuery :: LeadQuery
defaultLeadQuery = LeadQuery
  { leadQuerySearch = Nothing
  , leadQueryFilter = Nothing
  , leadQuerySort = Nothing
  , leadQueryLimit = 25
  , leadQueryCursor = Nothing
  , leadQueryIncludeCount = Nothing
  , leadQueryIncludeResearchData = Nothing
  , leadQueryVisibleColumns = []
  }

-- | Options for @POST /companies/query@.
data CompanyQuery = CompanyQuery
  { companyQuerySearch :: !(Maybe Text)
  , companyQueryQualifiedOnly :: !Bool
  , companyQueryFilter :: !(Maybe Value)
  , companyQuerySort :: !(Maybe Text)
  , companyQueryOrder :: !(Maybe Text)
  , companyQueryLimit :: !Int
  , companyQueryOffset :: !(Maybe Int)
  , companyQueryCursor :: !(Maybe Text)
  , companyQueryIncludeMemory :: !(Maybe Bool)
  , companyQueryColumns :: ![Text]
  }
  deriving (Eq, Show)

-- | Default company query with @qualified_only = False@ and limit 25.
defaultCompanyQuery :: CompanyQuery
defaultCompanyQuery = CompanyQuery
  { companyQuerySearch = Nothing
  , companyQueryQualifiedOnly = False
  , companyQueryFilter = Nothing
  , companyQuerySort = Nothing
  , companyQueryOrder = Nothing
  , companyQueryLimit = 25
  , companyQueryOffset = Nothing
  , companyQueryCursor = Nothing
  , companyQueryIncludeMemory = Nothing
  , companyQueryColumns = []
  }
