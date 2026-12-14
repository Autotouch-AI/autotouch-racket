#lang racket/base

(module+ test
  (require json
           racket/list
           rackunit
           "main.rkt")

  (define (make-recorder-transport [responder (lambda (_req) (values 200 "{\"ok\":true}" '()))])
    (define recorded '())
    (define (transport method url headers body)
      (define parsed-body (and body (string->jsexpr body)))
      (define req (hasheq 'method method
                          'url url
                          'headers headers
                          'raw-body body
                          'body parsed-body))
      (set! recorded (append recorded (list req)))
      (responder req))
    (values transport (lambda () recorded)))

  (define (header-ref headers name)
    (define entry (assoc name headers))
    (and entry (cdr entry)))

  (test-case "Client construction validates api-key and strips trailing slash"
    (check-exn
     (lambda (e)
       (and (exn:fail:autotouch? e)
            (eq? (exn:fail:autotouch-type e) 'validation-error)))
     (lambda ()
       (make-autotouch-client #:api-key "   ")))
    (define client
      (make-autotouch-client #:api-key "  stk_test_123  "
                             #:base-url "https://app.autotouch.ai/api///"))
    (check-equal? (autotouch-client-api-key client) "stk_test_123")
    (check-equal? (autotouch-client-base-url client) "https://app.autotouch.ai/api"))

  (test-case "GET /auth/check sends Bearer auth header and parses JSON"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"authenticated\":true,\"scopes\":[\"leads:read\"]}" '()))))
    (define client (make-autotouch-client #:api-key "stk_live_abc" #:transport transport))
    (define res (autotouch-auth-check client))
    (check-equal? (hash-ref res 'authenticated) #t)
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "GET")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/auth/check")
    (check-equal? (header-ref (hash-ref req 'headers) "Authorization") "Bearer stk_live_abc")
    (check-equal? (header-ref (hash-ref req 'headers) "Accept") "application/json")
    (check-false (header-ref (hash-ref req 'headers) "Content-Type"))
    (check-false (hash-ref req 'raw-body)))

  (test-case "POST /leads/ and GET /leads/{id}"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"id\":\"lead_1\",\"email\":\"ada@acme.com\"}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (define created
      (autotouch-create-lead client (hasheq 'first_name "Ada"
                                            'last_name "Lovelace"
                                            'email "ada@acme.com")))
    (check-equal? (hash-ref created 'id) "lead_1")
    (define fetched (autotouch-get-lead client "lead_1"))
    (check-equal? (hash-ref fetched 'email) "ada@acme.com")
    (define reqs (get-recorded))
    (check-equal? (hash-ref (first reqs) 'method) "POST")
    (check-equal? (hash-ref (first reqs) 'url) "https://app.autotouch.ai/api/leads/")
    (check-equal? (header-ref (hash-ref (first reqs) 'headers) "Content-Type") "application/json")
    (check-equal? (hash-ref (hash-ref (first reqs) 'body) 'email) "ada@acme.com")
    (check-equal? (hash-ref (second reqs) 'method) "GET")
    (check-equal? (hash-ref (second reqs) 'url) "https://app.autotouch.ai/api/leads/lead_1"))

  (test-case "PUT /leads/{id} allows scalar fields and rejects contact-channel keys"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"id\":\"lead_1\",\"job_title\":\"VP of Sales\"}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (define updated (autotouch-update-lead client "lead_1" (hasheq 'job_title "VP of Sales")))
    (check-equal? (hash-ref updated 'job_title) "VP of Sales")
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "PUT")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/leads/lead_1")
    (for ([forbidden (in-list '(email emails email_addresses emailAddresses
                                phone phones phone_number primary_phone
                                phone_numbers phoneNumbers))])
      (check-exn
       (lambda (e)
         (and (exn:fail:autotouch? e)
              (eq? (exn:fail:autotouch-type e) 'validation-error)))
       (lambda ()
         (autotouch-update-lead client "lead_1" (hasheq forbidden "val")))))
    (check-equal? (length (get-recorded)) 1))

  (test-case "POST /leads/{id}/contact-channels validates channel aliases"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"id\":\"lead_1\",\"ok\":true}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (define res
      (autotouch-add-lead-contact-channels
       client
       "lead_1"
       (hasheq 'phones (list (hasheq 'number "+14155550100")))))
    (check-equal? (hash-ref res 'ok) #t)
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "POST")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/leads/lead_1/contact-channels")
    (check-exn
     exn:fail:autotouch?
     (lambda () (autotouch-add-lead-contact-channels client "lead_1" (hasheq))))
    (check-exn
     exn:fail:autotouch?
     (lambda ()
       (autotouch-add-lead-contact-channels
        client
        "lead_1"
        (hasheq 'emails (list "a@b.com") 'email_addresses (list "a@b.com"))))))

  (test-case "POST /leads/query wraps limit/cursor into pagination"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"leads\":[],\"next_cursor\":null}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (autotouch-query-leads client (hasheq 'search "acme.com" 'limit 50 'cursor "cur_1"))
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "POST")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/leads/query")
    (define body (hash-ref req 'body))
    (check-equal? (hash-ref body 'search) "acme.com")
    (check-false (hash-has-key? body 'limit))
    (check-equal? (hash-ref (hash-ref body 'pagination) 'limit) 50)
    (check-equal? (hash-ref (hash-ref body 'pagination) 'cursor) "cur_1"))

  (test-case "POST /leads/delete sends canonical selection body"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"deleted\":2}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (define res (autotouch-delete-leads client '("lead_1" "lead_2")))
    (check-equal? (hash-ref res 'deleted) 2)
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "POST")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/leads/delete")
    (check-equal? (hash-ref req 'body)
                  (hasheq 'selection (hasheq 'mode "ids" 'ids '("lead_1" "lead_2"))))
    (check-exn exn:fail:autotouch?
               (lambda () (autotouch-delete-leads client '()))))

  (test-case "POST /companies/ stringifies numeric employee_count and GET /companies/{id} supports query"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"id\":\"comp_1\",\"name\":\"Acme Corp\",\"employee_count\":\"150\"}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (autotouch-create-company client (hasheq 'name "Acme Corp"
                                             'domain "acme.com"
                                             'employee_count 150))
    (autotouch-get-company client "comp_1" #:query (hasheq 'include_leads #t))
    (define reqs (get-recorded))
    (check-equal? (hash-ref (first reqs) 'method) "POST")
    (check-equal? (hash-ref (first reqs) 'url) "https://app.autotouch.ai/api/companies/")
    (check-equal? (hash-ref (hash-ref (first reqs) 'body) 'employee_count) "150")
    (check-equal? (hash-ref (second reqs) 'method) "GET")
    (check-equal? (hash-ref (second reqs) 'url)
                  "https://app.autotouch.ai/api/companies/comp_1?include_leads=true"))

  (test-case "PATCH /companies/{id} rejects domain and stringifies employee_count"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"id\":\"comp_1\",\"employee_count\":\"250\"}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (check-exn
     (lambda (e)
       (and (exn:fail:autotouch? e)
            (eq? (exn:fail:autotouch-type e) 'validation-error)))
     (lambda ()
       (autotouch-update-company client "comp_1" (hasheq 'domain "newacme.com"))))
    (autotouch-update-company client "comp_1" (hasheq 'employee_count 250))
    (define req (car (get-recorded)))
    (check-equal? (hash-ref req 'method) "PATCH")
    (check-equal? (hash-ref req 'url) "https://app.autotouch.ai/api/companies/comp_1")
    (check-equal? (hash-ref (hash-ref req 'body) 'employee_count) "250"))

  (test-case "POST /companies/query and POST /companies/delete"
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 200 "{\"companies\":[],\"deleted\":1}" '()))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (autotouch-query-companies client (hasheq 'search "acme"))
    (autotouch-delete-companies client '("comp_1"))
    (define reqs (get-recorded))
    (check-equal? (hash-ref (first reqs) 'method) "POST")
    (check-equal? (hash-ref (first reqs) 'url) "https://app.autotouch.ai/api/companies/query")
    (check-equal? (hash-ref (hash-ref (first reqs) 'body) 'qualified_only) #f)
    (check-equal? (hash-ref (hash-ref (first reqs) 'body) 'limit) 25)
    (check-equal? (hash-ref (second reqs) 'method) "POST")
    (check-equal? (hash-ref (second reqs) 'url) "https://app.autotouch.ai/api/companies/delete")
    (check-equal? (hash-ref (second reqs) 'body)
                  (hasheq 'selection (hasheq 'mode "ids" 'ids '("comp_1")))))

  (test-case "HTTP errors raise exn:fail:autotouch with status and detail message"
    (define-values (transport _get-recorded)
      (make-recorder-transport
       (lambda (_req)
         (values 401 "{\"detail\":\"Invalid API key\"}" '()))))
    (define client (make-autotouch-client #:api-key "stk_bad" #:transport transport))
    (check-exn
     (lambda (e)
       (and (exn:fail:autotouch? e)
            (eq? (exn:fail:autotouch-type e) 'http-error)
            (= (exn:fail:autotouch-status e) 401)
            (string=? (exn-message e) "Invalid API key")))
     (lambda ()
       (autotouch-auth-check client))))

  (test-case "autotouch-upsert-lead-by-email updates existing match or creates new lead"
    (define call-count 0)
    (define-values (transport get-recorded)
      (make-recorder-transport
       (lambda (req)
         (set! call-count (add1 call-count))
         (cond
           [(string=? (hash-ref req 'url) "https://app.autotouch.ai/api/leads/query")
            (if (= call-count 1)
                (values 200 "{\"leads\":[{\"id\":\"lead_9\",\"email\":\"ada@acme.com\"}]}" '())
                (values 200 "{\"leads\":[]}" '()))]
           [else
            (values 200 "{\"id\":\"lead_9\",\"job_title\":\"VP\"}" '())]))))
    (define client (make-autotouch-client #:api-key "stk_1" #:transport transport))
    (autotouch-upsert-lead-by-email client
                                    "ada@acme.com"
                                    (hasheq 'job_title "VP" 'phone "+14155550100"))
    (autotouch-upsert-lead-by-email client
                                    "grace@acme.com"
                                    (hasheq 'first_name "Grace"))
    (define reqs (get-recorded))
    (check-equal? (length reqs) 4)
    (check-equal? (hash-ref (list-ref reqs 1) 'method) "PUT")
    (check-equal? (hash-ref (list-ref reqs 1) 'url) "https://app.autotouch.ai/api/leads/lead_9")
    (check-false (hash-has-key? (hash-ref (list-ref reqs 1) 'body) 'phone))
    (check-equal? (hash-ref (list-ref reqs 3) 'method) "POST")
    (check-equal? (hash-ref (list-ref reqs 3) 'url) "https://app.autotouch.ai/api/leads/")
    (check-equal? (hash-ref (hash-ref (list-ref reqs 3) 'body) 'email) "grace@acme.com")))
