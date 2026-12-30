# Autotouch AI — Official Racket SDK

[Autotouch](https://www.autotouch.ai) is the outbound harness that puts account research, buying signals, verified emails and mobile numbers, multichannel sequences, a parallel dialer (up to 6 lines at once), and a unified inbox in one workspace—so both AI agents and reps work from the full context, whether you automate outreach or keep rep approval in the loop.

This repository provides the official Racket client SDK for the Autotouch Developer REST API (`https://app.autotouch.ai/api`), packaged for the [Racket Package Catalog](https://pkgs.racket-lang.org).

## Features

- Depends only on Racket's standard `base` package (`net/http-client`, `net/url`, `net/uri-codec`, `json`)
- Injectable `#:transport` hook for deterministic unit tests and custom HTTP pipelines
- Enforces Autotouch REST API rules client-side:
  - `PUT /leads/{id}` accepts scalar profile fields only and directs email/phone additions to `POST /leads/{id}/contact-channels`
  - `POST /leads/delete` and `POST /companies/delete` send the canonical `{"selection":{"mode":"ids","ids":[...]}}` payload
  - `POST /companies/` and `PATCH /companies/{id}` convert numeric `employee_count` values to strings
  - `PATCH /companies/{id}` rejects `domain` mutations

## Installation

Install from the Racket Package Catalog (or directly from GitHub):

```bash
raco pkg install autotouch
# Or directly from GitHub:
raco pkg install https://github.com/Autotouch-AI/autotouch-racket.git
```

## Quick Start

Generate a scoped Developer API Key (`stk_...`) in Autotouch Settings (see the [API Quickstart](https://www.autotouch.ai/docs/api/quickstart)) and set `AUTOTOUCH_API_KEY`:

```racket
#lang racket/base

(require autotouch)

;; Uses AUTOTOUCH_API_KEY by default, or pass #:api-key explicitly
(define client (make-autotouch-client))

;; Verify credentials and granted scopes (GET /auth/check)
(define auth (autotouch-auth-check client))

;; Create a company (POST /companies/ — numeric employee_count is stringified)
(define company
  (autotouch-create-company client
                            (hasheq 'name "Acme Corp"
                                    'domain "acme.com"
                                    'employee_count 150)))

;; Create a lead (POST /leads/)
(define lead
  (autotouch-create-lead client
                         (hasheq 'first_name "Ada"
                                 'last_name "Lovelace"
                                 'email "ada@acme.com"
                                 'company_domain "acme.com")))

(define lead-id (hash-ref lead 'id))

;; Update scalar profile fields (PUT /leads/{id})
(autotouch-update-lead client lead-id (hasheq 'job_title "VP of Sales"))

;; Add email or phone contact channels (POST /leads/{id}/contact-channels)
(autotouch-add-lead-contact-channels
 client
 lead-id
 (hasheq 'phones (list (hasheq 'number "+14155550100"))))

;; Query leads (POST /leads/query)
(define page
  (autotouch-query-leads client (hasheq 'search "acme.com" 'limit 25)))

;; Delete leads with canonical selection body (POST /leads/delete)
(autotouch-delete-leads client (list lead-id))
```

## API Coverage

| Method | Endpoint | SDK Procedure |
| --- | --- | --- |
| `GET` | `/auth/check` | `(autotouch-auth-check client)` |
| `POST` | `/leads/` | `(autotouch-create-lead client attrs)` |
| `GET` | `/leads/{id}` | `(autotouch-get-lead client lead-id)` |
| `PUT` | `/leads/{id}` | `(autotouch-update-lead client lead-id scalar-attrs)` |
| `POST` | `/leads/{id}/contact-channels` | `(autotouch-add-lead-contact-channels client lead-id channels)` |
| `POST` | `/leads/query` | `(autotouch-query-leads client [params])` |
| `POST` | `/leads/delete` | `(autotouch-delete-leads client lead-ids)` |
| — | Helper (`query` + `update`/`create`) | `(autotouch-upsert-lead-by-email client email [attrs])` |
| `POST` | `/companies/` | `(autotouch-create-company client attrs)` |
| `GET` | `/companies/{id}` | `(autotouch-get-company client company-id [#:query query])` |
| `PATCH` | `/companies/{id}` | `(autotouch-update-company client company-id attrs)` |
| `POST` | `/companies/query` | `(autotouch-query-companies client [params])` |
| `POST` | `/companies/delete` | `(autotouch-delete-companies client company-ids)` |

## Custom Transport

Pass `#:transport` to stub HTTP requests in unit tests or plug in a custom client:

```racket
(define client
  (make-autotouch-client
   #:api-key "stk_test"
   #:transport (lambda (method url headers body)
                 (values 200 "{\"ok\":true}" '()))))
```

## Error Handling

All validation, transport, JSON, and non-2xx HTTP failures raise `exn:fail:autotouch` with:

- `(exn:fail:autotouch-type e)`: `'validation-error`, `'http-error`, `'transport-error`, `'encode-error`, or `'decode-error`
- `(exn:fail:autotouch-status e)`: HTTP status code integer (or `#f`)
- `(exn:fail:autotouch-body e)`: Parsed response JSON or raw body (or `#f`)

## Development & Testing

```bash
raco pkg install --auto --batch --name autotouch
raco test autotouch/tests.rkt
raco setup --check-pkg-deps autotouch
```

## Documentation & Links

- Website: https://www.autotouch.ai
- API Quickstart: https://www.autotouch.ai/docs/api/quickstart
- CLI Documentation: https://www.autotouch.ai/docs/api/cli

## License

MIT License — see [LICENSE](./LICENSE).
