# Changelog

All notable changes to `autotouch` will be documented in this file.

## 0.1.0 - 2026-12-14

### Added

- Initial Haskell SDK for the Autotouch AI REST API (`https://app.autotouch.ai/api`).
- Authenticated client with TLS transport (`http-client-tls`) and injectable `Transport` callback for offline testing.
- Typed helpers for auth checks, leads CRUD, scalar-only lead updates, lead contact channels, lead queries, canonical lead bulk deletes, companies CRUD, company updates omitting `domain`, company queries, and canonical company bulk deletes.
- Structured error type (`AutotouchError`) with HTTP status predicates and server error message extraction.
