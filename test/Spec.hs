{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Autotouch
import Control.Monad (forM_, when)
import Data.Aeson (Value (..), eitherDecode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Text (Text)
import System.Exit (exitFailure)

type TestState = (IORef Int, IORef Int)

assertTrue :: TestState -> String -> Bool -> IO ()
assertTrue (runRef, failRef) label cond = do
  modifyIORef' runRef (+ 1)
  when (not cond) $ do
    modifyIORef' failRef (+ 1)
    putStrLn ("FAIL: " <> label)

assertEq :: (Eq a, Show a) => TestState -> String -> a -> a -> IO ()
assertEq st label expected actual =
  assertTrue
    st
    (label <> " (expected " <> show expected <> ", got " <> show actual <> ")")
    (expected == actual)

makeMockClient
  :: (AutotouchRequest -> IO (Either Text AutotouchResponse))
  -> IO (Client, IORef [AutotouchRequest])
makeMockClient handler = do
  ref <- newIORef []
  let transport req = do
        modifyIORef' ref (\xs -> xs <> [req])
        handler req
  case newClientWithTransport "at_test_key_123" transport of
    Left err -> error ("failed to construct mock client: " <> show err)
    Right client -> pure (client, ref)

okJson :: LBS.ByteString -> IO (Either Text AutotouchResponse)
okJson body =
  pure $ Right $ AutotouchResponse 200 [("content-type", "application/json")] body

decodeReqBody :: AutotouchRequest -> Value
decodeReqBody req =
  case reqBody req of
    Nothing -> error "expected request body"
    Just bs -> case eitherDecode bs of
      Left e -> error ("failed to decode request body: " <> e)
      Right v -> v

lookupField :: Text -> Value -> Maybe Value
lookupField k (Object m) = KM.lookup (Key.fromText k) m
lookupField _ _ = Nothing

testConfigAndRedaction :: TestState -> IO ()
testConfigAndRedaction st = do
  eBlank <- newClient (defaultClientConfig "   ")
  case eBlank of
    Left (ConfigError _) -> assertTrue st "rejects blank API key" True
    _ -> assertTrue st "rejects blank API key" False

  eZeroTimeout <- newClient (defaultClientConfig "key") { cfgTimeoutSeconds = 0 }
  case eZeroTimeout of
    Left (ConfigError _) -> assertTrue st "rejects non-positive timeout" True
    _ -> assertTrue st "rejects non-positive timeout" False

  eClient <- newClient (defaultClientConfig "super_secret_key")
    { cfgBaseUrl = "https://app.autotouch.ai/api///"
    , cfgTransport = Just (\_ -> okJson "{}")
    }
  case eClient of
    Left err -> assertTrue st ("unexpected config error: " <> show err) False
    Right client -> do
      assertEq st "strips trailing slashes" "https://app.autotouch.ai/api" (clientBaseUrl client)
      assertTrue st "Show redacts API key" (not ("super_secret_key" `isInfixOf` show client))

testAuthCheck :: TestState -> IO ()
testAuthCheck st = do
  (client, ref) <- makeMockClient (\_ -> okJson "{\"authenticated\":true}")
  res <- authCheck client
  assertEq st "authCheck parses response" (Right (object ["authenticated" .= True])) res
  reqs <- readIORef ref
  case reqs of
    [req] -> do
      assertEq st "authCheck method" "GET" (reqMethod req)
      assertEq st "authCheck URL" "https://app.autotouch.ai/api/auth/check" (reqUrl req)
      assertEq
        st
        "authCheck Authorization header"
        (Just "Bearer at_test_key_123")
        (lookup "Authorization" (reqHeaders req))
      assertEq
        st
        "authCheck User-Agent header"
        (Just "autotouch-haskell/0.1.0")
        (lookup "User-Agent" (reqHeaders req))
      assertEq st "authCheck omits Content-Type" Nothing (lookup "Content-Type" (reqHeaders req))
      assertEq st "authCheck omits body" Nothing (reqBody req)
    _ -> assertTrue st "expected 1 request for authCheck" False

testLeadsLifecycle :: TestState -> IO ()
testLeadsLifecycle st = do
  (client, ref) <- makeMockClient (\_ -> okJson "{\"id\":\"lead_123\"}")
  _ <- createLead client $ object
    [ "email" .= ("alex@acme.com" :: Text)
    , "first_name" .= ("Alex" :: Text)
    ]
  _ <- getLead client "lead/123 45"
  _ <- updateLead client "lead_123" $ object
    [ "title" .= ("SVP of Sales" :: Text)
    , "lead_status" .= ("active" :: Text)
    , "email" .= ("blocked@acme.com" :: Text)
    , "phone" .= ("+14155550100" :: Text)
    , "email_addresses" .= (["blocked@acme.com"] :: [Text])
    , "nested" .= object ["k" .= (1 :: Int)]
    , "tags" .= (["vip"] :: [Text])
    ]
  _ <- addLeadContactChannels client "lead_123" ["  alex.rivera@acme.com ", ""] ["+14155550199"]
  _ <- queryLeads client defaultLeadQuery
    { leadQuerySearch = Just "Acme"
    , leadQueryLimit = 10
    , leadQueryCursor = Just "cur_1"
    , leadQueryIncludeCount = Just True
    , leadQueryVisibleColumns = ["email", "title"]
    }
  _ <- deleteLeads client ["lead_1", " lead_1 ", "lead_2"]

  reqs <- readIORef ref
  case reqs of
    [rCreate, rGet, rUpdate, rChannels, rQuery, rDelete] -> do
      assertEq st "createLead method" "POST" (reqMethod rCreate)
      assertEq st "createLead URL" "https://app.autotouch.ai/api/leads/" (reqUrl rCreate)
      assertEq
        st
        "createLead Content-Type"
        (Just "application/json")
        (lookup "Content-Type" (reqHeaders rCreate))

      assertEq st "getLead method" "GET" (reqMethod rGet)
      assertEq
        st
        "getLead percent-encodes ID"
        "https://app.autotouch.ai/api/leads/lead%2F123%2045"
        (reqUrl rGet)

      assertEq st "updateLead method" "PUT" (reqMethod rUpdate)
      assertEq
        st
        "updateLead filters to scalar profile fields only"
        (object ["title" .= ("SVP of Sales" :: Text), "lead_status" .= ("active" :: Text)])
        (decodeReqBody rUpdate)

      assertEq st "addLeadContactChannels method" "POST" (reqMethod rChannels)
      assertEq
        st
        "addLeadContactChannels URL"
        "https://app.autotouch.ai/api/leads/lead_123/contact-channels"
        (reqUrl rChannels)
      assertEq
        st
        "addLeadContactChannels body"
        (object
          [ "emails" .= (["alex.rivera@acme.com"] :: [Text])
          , "phones" .= (["+14155550199"] :: [Text])
          ])
        (decodeReqBody rChannels)

      assertEq st "queryLeads method" "POST" (reqMethod rQuery)
      assertEq st "queryLeads URL" "https://app.autotouch.ai/api/leads/query" (reqUrl rQuery)
      let qBody = decodeReqBody rQuery
      assertEq
        st
        "queryLeads pagination"
        (Just (object ["limit" .= (10 :: Int), "cursor" .= ("cur_1" :: Text)]))
        (lookupField "pagination" qBody)
      assertEq st "queryLeads search" (Just (String "Acme")) (lookupField "search" qBody)

      assertEq st "deleteLeads method" "POST" (reqMethod rDelete)
      assertEq st "deleteLeads URL" "https://app.autotouch.ai/api/leads/delete" (reqUrl rDelete)
      assertEq
        st
        "deleteLeads canonical selection payload"
        (object
          [ "selection" .= object
              [ "mode" .= ("ids" :: Text)
              , "ids" .= (["lead_1", "lead_2"] :: [Text])
              ]
          ])
        (decodeReqBody rDelete)
    _ -> assertTrue st "expected 6 requests for leads lifecycle" False

testCompaniesLifecycle :: TestState -> IO ()
testCompaniesLifecycle st = do
  (client, ref) <- makeMockClient (\_ -> okJson "{\"id\":\"co_123\"}")
  _ <- createCompany client $ object
    [ "name" .= ("Acme Corp" :: Text)
    , "domain" .= ("acme.com" :: Text)
    , "employee_count" .= (150 :: Int)
    ]
  _ <- getCompany client "co_123"
  _ <- updateCompany client "co_123" $ object
    [ "domain" .= ("should-be-omitted.com" :: Text)
    , "industry" .= ("B2B Software" :: Text)
    , "employee_count" .= (200 :: Int)
    ]
  _ <- queryCompanies client defaultCompanyQuery
    { companyQuerySearch = Just "Acme"
    , companyQueryQualifiedOnly = True
    , companyQuerySort = Just "name"
    , companyQueryOrder = Just "asc"
    , companyQueryLimit = 20
    , companyQueryOffset = Just 5
    }
  _ <- deleteCompanies client ["co_1", "co_2"]

  reqs <- readIORef ref
  case reqs of
    [rCreate, rGet, rUpdate, rQuery, rDelete] -> do
      assertEq st "createCompany method" "POST" (reqMethod rCreate)
      assertEq st "createCompany URL" "https://app.autotouch.ai/api/companies/" (reqUrl rCreate)
      assertEq
        st
        "createCompany coerces employee_count to string"
        (Just (String "150"))
        (lookupField "employee_count" (decodeReqBody rCreate))

      assertEq st "getCompany method" "GET" (reqMethod rGet)
      assertEq st "getCompany URL" "https://app.autotouch.ai/api/companies/co_123" (reqUrl rGet)

      assertEq st "updateCompany method" "PATCH" (reqMethod rUpdate)
      let updBody = decodeReqBody rUpdate
      assertEq st "updateCompany omits domain" Nothing (lookupField "domain" updBody)
      assertEq
        st
        "updateCompany coerces employee_count to string"
        (Just (String "200"))
        (lookupField "employee_count" updBody)

      assertEq st "queryCompanies method" "POST" (reqMethod rQuery)
      assertEq st "queryCompanies URL" "https://app.autotouch.ai/api/companies/query" (reqUrl rQuery)
      let qBody = decodeReqBody rQuery
      assertEq st "queryCompanies qualified_only" (Just (Bool True)) (lookupField "qualified_only" qBody)
      assertEq st "queryCompanies limit" (Just (Number 20)) (lookupField "limit" qBody)

      assertEq st "deleteCompanies method" "POST" (reqMethod rDelete)
      assertEq st "deleteCompanies URL" "https://app.autotouch.ai/api/companies/delete" (reqUrl rDelete)
      assertEq
        st
        "deleteCompanies canonical selection payload"
        (object
          [ "selection" .= object
              [ "mode" .= ("ids" :: Text)
              , "ids" .= (["co_1", "co_2"] :: [Text])
              ]
          ])
        (decodeReqBody rDelete)
    _ -> assertTrue st "expected 5 requests for companies lifecycle" False

testPrimaryEmailAndErrors :: TestState -> IO ()
testPrimaryEmailAndErrors st = do
  assertEq
    st
    "primaryEmail direct"
    (Just "direct@acme.com")
    (primaryEmail (object ["email" .= ("direct@acme.com" :: Text)]))
  assertEq
    st
    "primaryEmail is_primary"
    (Just "primary@acme.com")
    (primaryEmail $ object
      [ "email_addresses" .=
          [ object ["address" .= ("first@acme.com" :: Text), "is_primary" .= False]
          , object ["address" .= ("primary@acme.com" :: Text), "is_primary" .= True]
          ]
      ])
  assertEq st "primaryEmail missing" Nothing (primaryEmail (object []))

  (client, _) <- makeMockClient (\_ -> okJson "{}")
  r1 <- getLead client "   "
  assertTrue st "rejects empty leadId" (either isValidationError (const False) r1)
  r2 <- addLeadContactChannels client "lead_1" [] []
  assertTrue st "rejects empty contact channels" (either isValidationError (const False) r2)
  r3 <- queryLeads client defaultLeadQuery { leadQueryLimit = 0 }
  assertTrue st "rejects limit < 1" (either isValidationError (const False) r3)
  r4 <- deleteLeads client ["", "  "]
  assertTrue st "rejects empty delete IDs" (either isValidationError (const False) r4)

  let cases =
        [ (401, "{\"detail\":\"Invalid API key\"}", isAuthError, "Invalid API key" :: Text)
        , (403, "{\"message\":\"Missing scope\"}", isForbidden, "Missing scope")
        , (404, "{\"error\":\"Lead not found\"}", isNotFound, "Lead not found")
        , (422, "{\"detail\":[{\"msg\":\"field required\"}]}", isValidationError, "field required")
        , (429, "{\"detail\":\"Rate limit exceeded\"}", isRateLimited, "Rate limit exceeded")
        , (503, "Service Unavailable", isServerError, "Service Unavailable")
        ]
  forM_ cases $ \(status, body, predFn, expectedMsg) -> do
    (errClient, _) <- makeMockClient (\_ -> pure (Right (AutotouchResponse status [] body)))
    res <- authCheck errClient
    case res of
      Left err@(ApiError ae) -> do
        assertTrue st ("status predicate " <> show status) (predFn err)
        assertEq st ("error message " <> show status) expectedMsg (apiErrorMessage ae)
      _ -> assertTrue st ("expected ApiError for " <> show status) False

  (badClient, _) <- makeMockClient (\_ -> pure (Right (AutotouchResponse 200 [] "not json")))
  badRes <- authCheck badClient
  case badRes of
    Left (DecodeError _ _) -> assertTrue st "invalid JSON returns DecodeError" True
    _ -> assertTrue st "invalid JSON returns DecodeError" False

  (txClient, _) <- makeMockClient (\_ -> pure (Left "connection refused"))
  txRes <- authCheck txClient
  case txRes of
    Left (TransportError "connection refused") -> assertTrue st "propagates TransportError" True
    _ -> assertTrue st "propagates TransportError" False

main :: IO ()
main = do
  runRef <- newIORef 0
  failRef <- newIORef 0
  let st = (runRef, failRef)
  testConfigAndRedaction st
  testAuthCheck st
  testLeadsLifecycle st
  testCompaniesLifecycle st
  testPrimaryEmailAndErrors st
  ran <- readIORef runRef
  failed <- readIORef failRef
  putStrLn ("Ran " <> show ran <> " assertions (" <> show failed <> " failed).")
  when (failed > 0) exitFailure
