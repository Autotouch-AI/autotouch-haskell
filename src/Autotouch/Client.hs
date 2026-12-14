{-# LANGUAGE OverloadedStrings #-}

-- | HTTP client and endpoint functions for the Autotouch AI REST API.
module Autotouch.Client
  ( -- * Client construction
    Client
  , newClient
  , newClientWithKey
  , newClientFromEnv
  , newClientWithTransport
  , defaultHttpTransport

    -- * Client inspection
  , clientBaseUrl
  , clientUserAgent
  , clientTimeoutSeconds

    -- * Low-level requests
  , percentEncodeSegment
  , buildRequest
  , executeRequest

    -- * Authentication
  , authCheck

    -- * Leads
  , createLead
  , getLead
  , updateLead
  , addLeadContactChannels
  , queryLeads
  , deleteLeads
  , primaryEmail

    -- * Companies
  , createCompany
  , getCompany
  , updateCompany
  , queryCompanies
  , deleteCompanies
  ) where

import Autotouch.Types
import Control.Exception (try)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPTLS
import qualified Network.HTTP.Types.Status as HTTPStatus
import qualified Network.HTTP.Types.URI as HTTPURI
import System.Environment (lookupEnv)

-- | Authenticated client for the Autotouch AI REST API.
--
-- The 'Show' instance intentionally omits the API key.
data Client = Client
  { clientApiKey :: !Text
  , clientBaseUrl :: !Text
    -- ^ Normalized API base URL without trailing slashes.
  , clientUserAgent :: !Text
    -- ^ Configured @User-Agent@ header.
  , clientTimeoutSeconds :: !Int
    -- ^ Configured request timeout in seconds.
  , clientTransport :: !Transport
  }

instance Show Client where
  show c = "Client {clientBaseUrl = " <> show (clientBaseUrl c) <> "}"

leadContactChannelKeys :: [Text]
leadContactChannelKeys =
  [ "email"
  , "email_addresses"
  , "phone"
  , "phone_number"
  , "primary_phone"
  , "phone_numbers"
  ]

stripTrailingSlashes :: Text -> Text
stripTrailingSlashes = T.dropWhileEnd (== '/')

validateConfig :: ClientConfig -> Either AutotouchError (Text, Text, Text, Int)
validateConfig cfg =
  let cleanKey = T.strip (cfgApiKey cfg)
      cleanBase = stripTrailingSlashes (T.strip (cfgBaseUrl cfg))
      cleanAgent = T.strip (cfgUserAgent cfg)
      timeout = cfgTimeoutSeconds cfg
  in if T.null cleanKey
       then Left (ConfigError ("missing API key; pass cfgApiKey or set " <> T.pack envApiKey))
       else if T.null cleanBase
         then Left (ConfigError "cfgBaseUrl must not be empty")
         else if timeout <= 0
           then Left (ConfigError "cfgTimeoutSeconds must be positive")
           else if T.null cleanAgent
             then Left (ConfigError "cfgUserAgent must not be empty")
             else Right (cleanKey, cleanBase, cleanAgent, timeout)

-- | Default HTTPS transport backed by @http-client@ and @http-client-tls@.
defaultHttpTransport :: Int -> IO Transport
defaultHttpTransport timeoutSecs = do
  mgr <- HTTPTLS.newTlsManager
  let timeoutMicros = max 1 timeoutSecs * 1000000
  pure $ \req -> do
    res <- try $ do
      initReq <- HTTP.parseRequest (T.unpack (reqUrl req))
      let hdrs = map (\(k, v) -> (CI.mk k, v)) (reqHeaders req)
          httpReq = initReq
            { HTTP.method = reqMethod req
            , HTTP.requestHeaders = hdrs
            , HTTP.requestBody =
                maybe (HTTP.RequestBodyBS "") HTTP.RequestBodyLBS (reqBody req)
            , HTTP.responseTimeout = HTTP.responseTimeoutMicro timeoutMicros
            }
      HTTP.httpLbs httpReq mgr
    case res of
      Left ex ->
        pure (Left (T.pack (show (ex :: HTTP.HttpException))))
      Right resp ->
        let status = HTTPStatus.statusCode (HTTP.responseStatus resp)
            respHdrs =
              map (\(k, v) -> (CI.original k, v)) (HTTP.responseHeaders resp)
            body = HTTP.responseBody resp
        in pure (Right (AutotouchResponse status respHdrs body))

-- | Construct a 'Client' from a 'ClientConfig'.
newClient :: ClientConfig -> IO (Either AutotouchError Client)
newClient cfg =
  case validateConfig cfg of
    Left err -> pure (Left err)
    Right (cleanKey, cleanBase, cleanAgent, timeout) -> do
      transport <- case cfgTransport cfg of
        Just t -> pure t
        Nothing -> defaultHttpTransport timeout
      pure $ Right Client
        { clientApiKey = cleanKey
        , clientBaseUrl = cleanBase
        , clientUserAgent = cleanAgent
        , clientTimeoutSeconds = timeout
        , clientTransport = transport
        }

-- | Construct a 'Client' with default settings and the given Developer API Key.
newClientWithKey :: Text -> IO (Either AutotouchError Client)
newClientWithKey = newClient . defaultClientConfig

-- | Construct a 'Client' using @AUTOTOUCH_API_KEY@ and optional
-- @AUTOTOUCH_BASE_URL@.
newClientFromEnv :: IO (Either AutotouchError Client)
newClientFromEnv = do
  mKey <- lookupEnv envApiKey
  mBase <- lookupEnv envBaseUrl
  let key = maybe "" T.pack mKey
      base = case fmap (T.strip . T.pack) mBase of
        Just b | not (T.null b) -> b
        _ -> defaultBaseUrl
  newClient (defaultClientConfig key) { cfgBaseUrl = base }

-- | Purely construct a 'Client' with an explicit 'Transport' (useful for
-- offline tests and custom HTTP backends).
newClientWithTransport
  :: Text
  -> Transport
  -> Either AutotouchError Client
newClientWithTransport apiKey transport =
  let cfg = (defaultClientConfig apiKey) { cfgTransport = Just transport }
  in case validateConfig cfg of
       Left err -> Left err
       Right (cleanKey, cleanBase, cleanAgent, timeout) ->
         Right Client
           { clientApiKey = cleanKey
           , clientBaseUrl = cleanBase
           , clientUserAgent = cleanAgent
           , clientTimeoutSeconds = timeout
           , clientTransport = transport
           }

-- | Percent-encode a single URL path segment per RFC 3986.
percentEncodeSegment :: Text -> Text
percentEncodeSegment =
  TE.decodeUtf8With TEE.lenientDecode . HTTPURI.urlEncode False . TE.encodeUtf8

-- | Build an authenticated 'AutotouchRequest' for an API path.
buildRequest :: Client -> ByteString -> Text -> Maybe Value -> AutotouchRequest
buildRequest client meth path mBody =
  let normalizedPath =
        if "/" `T.isPrefixOf` path then path else "/" <> path
      url = clientBaseUrl client <> normalizedPath
      encodedBody = fmap Aeson.encode mBody
      baseHeaders =
        [ ("Authorization", TE.encodeUtf8 ("Bearer " <> clientApiKey client))
        , ("Accept", "application/json")
        , ("User-Agent", TE.encodeUtf8 (clientUserAgent client))
        ]
      headers = case encodedBody of
        Just _ -> baseHeaders <> [("Content-Type", "application/json")]
        Nothing -> baseHeaders
  in AutotouchRequest
       { reqMethod = meth
       , reqUrl = url
       , reqHeaders = headers
       , reqBody = encodedBody
       }

-- | Execute a raw JSON request against the Autotouch REST API.
executeRequest
  :: Client
  -> ByteString
  -> Text
  -> Maybe Value
  -> IO (Either AutotouchError Value)
executeRequest client meth path mBody = do
  let req = buildRequest client meth path mBody
  eResp <- clientTransport client req
  case eResp of
    Left msg -> pure (Left (TransportError msg))
    Right resp ->
      let rawText =
            TE.decodeUtf8With TEE.lenientDecode (LBS.toStrict (respBody resp))
          trimmed = T.strip rawText
          parsed =
            if T.null trimmed
              then Right Null
              else Aeson.eitherDecode (respBody resp)
      in if respStatus resp < 200 || respStatus resp >= 300
           then
             let mJson = case parsed of
                   Right v | not (T.null trimmed) -> Just v
                   _ -> Nothing
                 msg = extractApiErrorMessage (respStatus resp) rawText mJson
             in pure $ Left $ ApiError ApiErrorDetail
                  { apiErrorStatus = respStatus resp
                  , apiErrorMessage = msg
                  , apiErrorRawBody = rawText
                  , apiErrorBody = mJson
                  }
           else case parsed of
             Right val -> pure (Right val)
             Left errMsg ->
               pure (Left (DecodeError (T.pack errMsg) rawText))

requireNonEmpty :: Text -> Text -> Either AutotouchError Text
requireNonEmpty raw label =
  let trimmed = T.strip raw
  in if T.null trimmed
       then Left (ValidationError (label <> " must not be empty"))
       else Right trimmed

dedupNonEmpty :: [Text] -> Text -> Either AutotouchError [Text]
dedupNonEmpty rawIds label =
  let clean = go [] rawIds
  in if null clean
       then Left (ValidationError (label <> " must contain at least one non-empty ID"))
       else Right clean
  where
    go _ [] = []
    go seen (x : xs) =
      let t = T.strip x
      in if T.null t || t `elem` seen
           then go seen xs
           else t : go (t : seen) xs

isScalarValue :: Value -> Bool
isScalarValue (Object _) = False
isScalarValue (Array _) = False
isScalarValue _ = True

coerceEmployeeCount :: KM.KeyMap Value -> KM.KeyMap Value
coerceEmployeeCount obj =
  case KM.lookup (Key.fromText "employee_count") obj of
    Just (Number n) ->
      let encoded =
            TE.decodeUtf8With
              TEE.lenientDecode
              (LBS.toStrict (Aeson.encode (Number n)))
      in KM.insert (Key.fromText "employee_count") (String encoded) obj
    _ -> obj

-- | Verify API key validity and scopes via @GET /auth/check@.
authCheck :: Client -> IO (Either AutotouchError Value)
authCheck client = executeRequest client "GET" "/auth/check" Nothing

-- | Create a lead via @POST /leads/@.
createLead :: Client -> Value -> IO (Either AutotouchError Value)
createLead client payload@(Object _) =
  executeRequest client "POST" "/leads/" (Just payload)
createLead _ _ =
  pure (Left (ValidationError "lead payload must be a JSON object"))

-- | Fetch a lead by ID via @GET /leads/{id}@.
getLead :: Client -> Text -> IO (Either AutotouchError Value)
getLead client leadId =
  case requireNonEmpty leadId "leadId" of
    Left err -> pure (Left err)
    Right cleanId ->
      executeRequest
        client
        "GET"
        ("/leads/" <> percentEncodeSegment cleanId)
        Nothing

-- | Update scalar profile fields on an existing lead via @PUT /leads/{id}@.
--
-- Contact channel keys (@email@, @email_addresses@, @phone@, @phone_number@,
-- @primary_phone@, @phone_numbers@) and non-scalar values are omitted; use
-- 'addLeadContactChannels' to attach emails or phone numbers.
updateLead :: Client -> Text -> Value -> IO (Either AutotouchError Value)
updateLead client leadId payload =
  case requireNonEmpty leadId "leadId" of
    Left err -> pure (Left err)
    Right cleanId -> case payload of
      Object obj ->
        let filtered =
              KM.filterWithKey
                (\k v ->
                  (Key.toText k `notElem` leadContactChannelKeys)
                    && isScalarValue v)
                obj
        in executeRequest
             client
             "PUT"
             ("/leads/" <> percentEncodeSegment cleanId)
             (Just (Object filtered))
      _ ->
        pure (Left (ValidationError "lead update payload must be a JSON object"))

-- | Attach additional emails and/or phone numbers to an existing lead via
-- @POST /leads/{id}/contact-channels@.
addLeadContactChannels
  :: Client
  -> Text
  -> [Text]
  -> [Text]
  -> IO (Either AutotouchError Value)
addLeadContactChannels client leadId emails phones =
  case requireNonEmpty leadId "leadId" of
    Left err -> pure (Left err)
    Right cleanId ->
      let cleanEmails = filter (not . T.null) (map T.strip emails)
          cleanPhones = filter (not . T.null) (map T.strip phones)
      in if null cleanEmails && null cleanPhones
           then pure $ Left $ ValidationError
             "provide at least one non-empty email or phone contact channel"
           else
             let fields = catMaybes
                   [ if null cleanEmails then Nothing else Just ("emails" .= cleanEmails)
                   , if null cleanPhones then Nothing else Just ("phones" .= cleanPhones)
                   ]
             in executeRequest
                  client
                  "POST"
                  ("/leads/" <> percentEncodeSegment cleanId <> "/contact-channels")
                  (Just (object fields))

-- | Search, filter, and paginate leads via @POST /leads/query@.
queryLeads :: Client -> LeadQuery -> IO (Either AutotouchError Value)
queryLeads client q
  | leadQueryLimit q < 1 =
      pure (Left (ValidationError "leadQueryLimit must be at least 1"))
  | otherwise =
      let cursorPair = case fmap T.strip (leadQueryCursor q) of
            Just c | not (T.null c) -> Just ("cursor" .= c)
            _ -> Nothing
          pagination = object $ ("limit" .= leadQueryLimit q) : catMaybes [cursorPair]
          searchPair = case fmap T.strip (leadQuerySearch q) of
            Just s | not (T.null s) -> Just ("search" .= s)
            _ -> Nothing
          colsPair =
            if null (leadQueryVisibleColumns q)
              then Nothing
              else Just ("visible_columns" .= leadQueryVisibleColumns q)
          fields =
            ("pagination" .= pagination)
              : catMaybes
                  [ searchPair
                  , fmap ("filter" .=) (leadQueryFilter q)
                  , fmap ("sort" .=) (leadQuerySort q)
                  , fmap ("include_count" .=) (leadQueryIncludeCount q)
                  , fmap ("include_research_data" .=) (leadQueryIncludeResearchData q)
                  , colsPair
                  ]
      in executeRequest client "POST" "/leads/query" (Just (object fields))

-- | Delete leads by ID via @POST /leads/delete@ using the canonical
-- @{"selection":{"mode":"ids","ids":[...]}}@ payload.
deleteLeads :: Client -> [Text] -> IO (Either AutotouchError Value)
deleteLeads client leadIds =
  case dedupNonEmpty leadIds "leadIds" of
    Left err -> pure (Left err)
    Right cleanIds ->
      let body = object
            [ "selection" .= object
                [ "mode" .= ("ids" :: Text)
                , "ids" .= cleanIds
                ]
            ]
      in executeRequest client "POST" "/leads/delete" (Just body)

-- | Extract a lead's primary email address from @email@ or @email_addresses@.
primaryEmail :: Value -> Maybe Text
primaryEmail (Object obj) =
  case KM.lookup (Key.fromText "email") obj of
    Just (String s) | not (T.null (T.strip s)) -> Just (T.strip s)
    _ -> case KM.lookup (Key.fromText "email_addresses") obj of
      Just (Array arr) -> pickEmail Nothing (V.toList arr)
      _ -> Nothing
  where
    pickEmail first [] = first
    pickEmail first (entry : rest) =
      let (addr, isPrim) = parseEntry entry
      in if T.null addr
           then pickEmail first rest
           else if isPrim
             then Just addr
             else pickEmail (maybe (Just addr) Just first) rest

    parseEntry (String s) = (T.strip s, False)
    parseEntry (Object m) =
      let addr = case KM.lookup (Key.fromText "address") m of
            Just (String s) -> T.strip s
            _ -> case KM.lookup (Key.fromText "email") m of
              Just (String s) -> T.strip s
              _ -> ""
          isPrim = case KM.lookup (Key.fromText "is_primary") m of
            Just (Bool b) -> b
            _ -> case KM.lookup (Key.fromText "primary") m of
              Just (Bool b) -> b
              _ -> False
      in (addr, isPrim)
    parseEntry _ = ("", False)
primaryEmail _ = Nothing

-- | Create a company via @POST /companies/@. Numeric @employee_count@ values
-- are coerced to strings as required by the API.
createCompany :: Client -> Value -> IO (Either AutotouchError Value)
createCompany client (Object obj) =
  executeRequest client "POST" "/companies/" (Just (Object (coerceEmployeeCount obj)))
createCompany _ _ =
  pure (Left (ValidationError "company payload must be a JSON object"))

-- | Fetch a company by ID via @GET /companies/{id}@.
getCompany :: Client -> Text -> IO (Either AutotouchError Value)
getCompany client companyId =
  case requireNonEmpty companyId "companyId" of
    Left err -> pure (Left err)
    Right cleanId ->
      executeRequest
        client
        "GET"
        ("/companies/" <> percentEncodeSegment cleanId)
        Nothing

-- | Update mutable fields on a company via @PATCH /companies/{id}@.
-- The immutable @domain@ field is omitted automatically and numeric
-- @employee_count@ values are coerced to strings.
updateCompany :: Client -> Text -> Value -> IO (Either AutotouchError Value)
updateCompany client companyId payload =
  case requireNonEmpty companyId "companyId" of
    Left err -> pure (Left err)
    Right cleanId -> case payload of
      Object obj ->
        let filtered = coerceEmployeeCount (KM.delete (Key.fromText "domain") obj)
        in executeRequest
             client
             "PATCH"
             ("/companies/" <> percentEncodeSegment cleanId)
             (Just (Object filtered))
      _ ->
        pure (Left (ValidationError "company update payload must be a JSON object"))

-- | Search, filter, and paginate companies via @POST /companies/query@.
queryCompanies :: Client -> CompanyQuery -> IO (Either AutotouchError Value)
queryCompanies client q
  | companyQueryLimit q < 1 =
      pure (Left (ValidationError "companyQueryLimit must be at least 1"))
  | otherwise =
      let nonEmptyPair k mv = case fmap T.strip mv of
            Just s | not (T.null s) -> Just (k .= s)
            _ -> Nothing
          colsPair =
            if null (companyQueryColumns q)
              then Nothing
              else Just ("columns" .= companyQueryColumns q)
          fields =
            [ "qualified_only" .= companyQueryQualifiedOnly q
            , "limit" .= companyQueryLimit q
            ]
              <> catMaybes
                   [ nonEmptyPair "search" (companyQuerySearch q)
                   , fmap ("filter" .=) (companyQueryFilter q)
                   , nonEmptyPair "sort" (companyQuerySort q)
                   , nonEmptyPair "order" (companyQueryOrder q)
                   , fmap ("offset" .=) (companyQueryOffset q)
                   , nonEmptyPair "cursor" (companyQueryCursor q)
                   , fmap ("include_memory" .=) (companyQueryIncludeMemory q)
                   , colsPair
                   ]
      in executeRequest client "POST" "/companies/query" (Just (object fields))

-- | Delete companies by ID via @POST /companies/delete@ using the canonical
-- @{"selection":{"mode":"ids","ids":[...]}}@ payload.
deleteCompanies :: Client -> [Text] -> IO (Either AutotouchError Value)
deleteCompanies client companyIds =
  case dedupNonEmpty companyIds "companyIds" of
    Left err -> pure (Left err)
    Right cleanIds ->
      let body = object
            [ "selection" .= object
                [ "mode" .= ("ids" :: Text)
                , "ids" .= cleanIds
                ]
            ]
      in executeRequest client "POST" "/companies/delete" (Just body)
