# Autotouch Haskell SDK

[![CI](https://github.com/Autotouch-AI/autotouch-haskell/actions/workflows/ci.yml/badge.svg)](https://github.com/Autotouch-AI/autotouch-haskell/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

Official Haskell SDK for [Autotouch AI](https://www.autotouch.ai).

Autotouch is the AI-first sales engagement platform for growing sales teams. AI agents research accounts, find verified emails and mobiles, build sequences and queue parallel-dialer calls. Reps approve every email and message before it goes out, and have the conversations.

- **Full REST API coverage** — auth checks, leads CRUD, scalar-only updates, contact channels, company CRUD, search queries, and canonical bulk deletes.
- **TLS HTTPS client built in** — powered by `http-client`, `http-client-tls`, and `aeson`.
- **Injectable HTTP transport** — pass a custom `Transport` function for fast, deterministic offline unit tests.
- **Structured errors** — inspect HTTP status codes, raw response bodies, parsed JSON payloads, and extracted server error messages via `AutotouchError`.

## Installation

Add `autotouch` to `build-depends` in your `.cabal` file:

```cabal
build-depends:
    base >= 4.16 && < 5
  , aeson >= 2.0 && < 2.3
  , autotouch >= 0.1 && < 0.2
```

## Authentication

Generate a scoped Developer API Key in [Autotouch](https://app.autotouch.ai) (**Settings -> Developer API Keys**). See the [Autotouch documentation](https://www.autotouch.ai/docs) for required scopes (`leads:read`, `leads:write`, `companies:read`, `companies:write`).

Export `AUTOTOUCH_API_KEY` and call `newClientFromEnv`, or pass your key directly to `newClientWithKey`:

```bash
export AUTOTOUCH_API_KEY="your-api-key"
```

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Autotouch

main :: IO ()
main = do
  eClient <- Autotouch.newClientFromEnv
  case eClient of
    Left err -> putStrLn (show err)
    Right client -> do
      res <- Autotouch.authCheck client
      print res
```

## Quickstart

### Leads

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Aeson (object, (.=))
import qualified Autotouch

leadWorkflow :: Autotouch.Client -> IO ()
leadWorkflow client = do
  -- Create a lead (POST /leads/)
  _created <- Autotouch.createLead client $ object
    [ "email" .= ("alex@acme.com" :: String)
    , "first_name" .= ("Alex" :: String)
    , "last_name" .= ("Rivera" :: String)
    , "title" .= ("VP of Sales" :: String)
    , "company_name" .= ("Acme Corp" :: String)
    , "company_domain" .= ("acme.com" :: String)
    , "lead_status" .= ("qualified" :: String)
    ]

  -- Fetch a lead (GET /leads/{id})
  _fetched <- Autotouch.getLead client "lead_123"

  -- Update scalar profile fields only (PUT /leads/{id})
  _updated <- Autotouch.updateLead client "lead_123" $ object
    [ "title" .= ("SVP of Sales" :: String)
    , "lead_status" .= ("active" :: String)
    ]

  -- Add additional emails or phones (POST /leads/{id}/contact-channels)
  _channels <- Autotouch.addLeadContactChannels
    client
    "lead_123"
    ["alex.rivera@acme.com"]
    ["+14155550199"]

  -- Query leads (POST /leads/query)
  _results <- Autotouch.queryLeads client Autotouch.defaultLeadQuery
    { Autotouch.leadQuerySearch = Just "Acme"
    , Autotouch.leadQueryLimit = 25
    }

  -- Bulk delete leads (POST /leads/delete)
  _deleted <- Autotouch.deleteLeads client ["lead_123"]
  pure ()
```

### Companies

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Data.Aeson (object, (.=))
import qualified Autotouch

companyWorkflow :: Autotouch.Client -> IO ()
companyWorkflow client = do
  -- Create a company (POST /companies/)
  _created <- Autotouch.createCompany client $ object
    [ "name" .= ("Acme Corp" :: String)
    , "domain" .= ("acme.com" :: String)
    , "industry" .= ("B2B Software" :: String)
    , "employee_count" .= (150 :: Int)
    ]

  -- Fetch a company (GET /companies/{id})
  _fetched <- Autotouch.getCompany client "co_123"

  -- Update mutable fields; domain is omitted automatically (PATCH /companies/{id})
  _updated <- Autotouch.updateCompany client "co_123" $ object
    [ "industry" .= ("Enterprise SaaS" :: String)
    , "employee_count" .= (200 :: Int)
    ]

  -- Query companies (POST /companies/query)
  _results <- Autotouch.queryCompanies client Autotouch.defaultCompanyQuery
    { Autotouch.companyQuerySearch = Just "Acme"
    , Autotouch.companyQueryQualifiedOnly = True
    , Autotouch.companyQueryLimit = 25
    }

  -- Bulk delete companies (POST /companies/delete)
  _deleted <- Autotouch.deleteCompanies client ["co_123"]
  pure ()
```

## Development

```bash
cabal update
cabal build
cabal test
cabal check
cabal haddock
cabal sdist
```

## Links

- Website: [https://www.autotouch.ai](https://www.autotouch.ai)
- Documentation: [https://www.autotouch.ai/docs](https://www.autotouch.ai/docs)
- Source: [https://github.com/Autotouch-AI/autotouch-haskell](https://github.com/Autotouch-AI/autotouch-haskell)

## License

MIT — see [LICENSE](LICENSE).
