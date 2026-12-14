#lang racket/base

(require json
         net/http-client
         net/uri-codec
         net/url
         racket/list
         racket/port
         racket/string)

(provide autotouch-sdk-version
         default-base-url
         (struct-out autotouch-client)
         (struct-out exn:fail:autotouch)
         make-autotouch-client
         autotouch-request
         autotouch-auth-check
         autotouch-create-lead
         autotouch-get-lead
         autotouch-update-lead
         autotouch-add-lead-contact-channels
         autotouch-query-leads
         autotouch-delete-leads
         autotouch-upsert-lead-by-email
         autotouch-create-company
         autotouch-get-company
         autotouch-update-company
         autotouch-query-companies
         autotouch-delete-companies)

(define autotouch-sdk-version "0.1.0")
(define default-base-url "https://app.autotouch.ai/api")

(struct autotouch-client (api-key base-url user-agent transport)
  #:transparent)

(struct exn:fail:autotouch exn:fail (type status body)
  #:transparent)

(define (raise-autotouch-error type message #:status [status #f] #:body [body #f])
  (raise (exn:fail:autotouch message
                             (current-continuation-marks)
                             type
                             status
                             body)))

(define (raise-validation-error message)
  (raise-autotouch-error 'validation-error message))

(define (non-empty-trimmed-string val field-name)
  (unless (string? val)
    (raise-validation-error (format "~a must be a non-empty string." field-name)))
  (define cleaned (string-trim val))
  (when (string=? cleaned "")
    (raise-validation-error (format "~a must be a non-empty string." field-name)))
  cleaned)

(define (normalize-id-list ids field-name)
  (cond
    [(string? ids)
     (list (non-empty-trimmed-string ids field-name))]
    [(list? ids)
     (when (null? ids)
       (raise-validation-error (format "~a must contain at least one ID." field-name)))
     (for/list ([id (in-list ids)]
                [idx (in-naturals 1)])
       (non-empty-trimmed-string id (format "~a[~a]" field-name idx)))]
    [else
     (raise-validation-error
      (format "~a must be a non-empty string or list of strings." field-name))]))

(define (normalize-key k)
  (cond
    [(symbol? k) k]
    [(string? k) (string->symbol k)]
    [else
     (raise-validation-error
      (format "JSON object keys must be symbols or strings, got: ~s" k))]))

(define (normalize-jsexpr val)
  (cond
    [(hash? val)
     (for/hasheq ([(k v) (in-hash val)])
       (values (normalize-key k) (normalize-jsexpr v)))]
    [(list? val)
     (map normalize-jsexpr val)]
    [else val]))

(define (ensure-hash-object val field-name)
  (unless (hash? val)
    (raise-validation-error (format "~a must be a hash table." field-name)))
  (normalize-jsexpr val))

(define (positive-exact-integer? v)
  (and (exact-integer? v) (>= v 1)))

(define (format-employee-count v)
  (cond
    [(exact-integer? v) (number->string v)]
    [(real? v)
     (if (= v (truncate v))
         (number->string (inexact->exact (truncate v)))
         (number->string v))]
    [else v]))

(define (stringify-employee-count body)
  (if (hash-has-key? body 'employee_count)
      (hash-set body 'employee_count (format-employee-count (hash-ref body 'employee_count)))
      body))

(define contact-channel-fields
  '(email
    emails
    email_addresses
    emailAddresses
    phone
    phones
    phone_number
    primary_phone
    phone_numbers
    phoneNumbers))

(define (reject-contact-channel-fields body)
  (for ([k (in-hash-keys body)])
    (when (memq k contact-channel-fields)
      (raise-validation-error
       (format "Field \"~a\" cannot be updated via PUT /leads/{id}. Use autotouch-add-lead-contact-channels instead."
               k)))))

(define (validate-contact-channels body)
  (define has-emails-short (hash-has-key? body 'emails))
  (define has-emails-long (or (hash-has-key? body 'email_addresses)
                              (hash-has-key? body 'emailAddresses)))
  (define has-phones-short (hash-has-key? body 'phones))
  (define has-phones-long (or (hash-has-key? body 'phone_numbers)
                              (hash-has-key? body 'phoneNumbers)))
  (define has-emails (or has-emails-short has-emails-long))
  (define has-phones (or has-phones-short has-phones-long))
  (when (and (not has-emails) (not has-phones))
    (raise-validation-error
     "Provide at least one of emails, email_addresses, phones, or phone_numbers."))
  (when (and has-emails-short has-emails-long)
    (raise-validation-error "Provide emails or email_addresses, not both."))
  (when (and has-phones-short has-phones-long)
    (raise-validation-error "Provide phones or phone_numbers, not both.")))

(define (query-param->string v)
  (cond
    [(boolean? v) (if v "true" "false")]
    [(string? v) v]
    [(symbol? v) (symbol->string v)]
    [(number? v) (number->string v)]
    [else (format "~a" v)]))

(define (build-query-string query)
  (cond
    [(or (not query) (and (hash? query) (zero? (hash-count query))) (null? query))
     ""]
    [(hash? query)
     (define normalized (normalize-jsexpr query))
     (define keys (sort (hash-keys normalized) symbol<?))
     (define pairs
       (for/list ([k (in-list keys)]
                  #:unless (eq? (hash-ref normalized k) 'null))
         (cons k (query-param->string (hash-ref normalized k)))))
     (if (null? pairs)
         ""
         (string-append "?" (alist->form-urlencoded pairs)))]
    [(list? query)
     (define pairs
       (for/list ([entry (in-list query)])
         (cons (normalize-key (car entry))
               (query-param->string (cdr entry)))))
     (if (null? pairs)
         ""
         (string-append "?" (alist->form-urlencoded pairs)))]
    [else
     (raise-validation-error "query must be a hash table, association list, or #f.")]))

(define (parse-status-code status-line)
  (define m (regexp-match #px"^HTTP/[0-9.]+\\s+([0-9]{3})" status-line))
  (unless m
    (raise-autotouch-error 'transport-error
                           (format "Unexpected HTTP status line: ~s" status-line)))
  (string->number (bytes->string/utf-8 (cadr m))))

(define (parse-response-headers raw-headers)
  (for/list ([line (in-list raw-headers)])
    (define s (bytes->string/utf-8 line))
    (define m (regexp-match #px"^([^:]+):\\s*(.*)$" s))
    (if m
        (cons (string-trim (cadr m)) (string-trim (caddr m)))
        (cons s ""))))

(define (default-http-transport method url-str headers body)
  (define parsed (string->url url-str))
  (define scheme (or (url-scheme parsed) "https"))
  (define ssl? (string=? (string-downcase scheme) "https"))
  (define host (url-host parsed))
  (unless (and (string? host) (not (string=? host "")))
    (raise-autotouch-error 'transport-error (format "Invalid URL host: ~a" url-str)))
  (define port (or (url-port parsed) (if ssl? 443 80)))
  (define relative-uri
    (let ([u (url->string (url #f #f #f #f
                               (url-path-absolute? parsed)
                               (url-path parsed)
                               (url-query parsed)
                               #f))])
      (if (string=? u "") "/" u)))
  (define header-lines
    (for/list ([h (in-list headers)])
      (format "~a: ~a" (car h) (cdr h))))
  (define data-bytes (and body (string->bytes/utf-8 body)))
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (raise-autotouch-error 'transport-error (exn-message e)))])
    (define-values (status-line raw-headers in-port)
      (http-sendrecv host
                     relative-uri
                     #:ssl? ssl?
                     #:port port
                     #:method method
                     #:headers header-lines
                     #:data data-bytes))
    (define response-body
      (dynamic-wind
        void
        (lambda () (port->string in-port))
        (lambda () (close-input-port in-port))))
    (values (parse-status-code status-line)
            response-body
            (parse-response-headers raw-headers))))

(define (make-autotouch-client #:api-key [api-key (getenv "AUTOTOUCH_API_KEY")]
                               #:base-url [base-url default-base-url]
                               #:user-agent [user-agent (format "autotouch-racket/~a"
                                                                autotouch-sdk-version)]
                               #:transport [transport default-http-transport])
  (define cleaned-key
    (if (and (string? api-key) (not (string=? (string-trim api-key) "")))
        (string-trim api-key)
        (raise-validation-error
         "api-key is required (pass #:api-key or set AUTOTOUCH_API_KEY).")))
  (define cleaned-base
    (regexp-replace #rx"/+$"
                    (non-empty-trimmed-string base-url "base-url")
                    ""))
  (unless (procedure? transport)
    (raise-validation-error "transport must be a procedure."))
  (autotouch-client cleaned-key cleaned-base user-agent transport))

(define (extract-error-message parsed raw-body status)
  (cond
    [(hash? parsed)
     (define detail (hash-ref parsed 'detail #f))
     (define message (hash-ref parsed 'message #f))
     (define err (hash-ref parsed 'error #f))
     (cond
       [(and (string? detail) (not (string=? (string-trim detail) ""))) detail]
       [(and (list? detail)
             (pair? detail)
             (hash? (car detail))
             (string? (hash-ref (car detail) 'msg #f)))
        (hash-ref (car detail) 'msg)]
       [(and (string? message) (not (string=? (string-trim message) ""))) message]
       [(and (string? err) (not (string=? (string-trim err) ""))) err]
       [(and (hash? err) (string? (hash-ref err 'message #f)))
        (hash-ref err 'message)]
       [(and (string? raw-body) (not (string=? (string-trim raw-body) "")))
        (string-trim raw-body)]
       [else (format "HTTP ~a" status)])]
    [(and (string? raw-body) (not (string=? (string-trim raw-body) "")))
     (string-trim raw-body)]
    [else (format "HTTP ~a" status)]))

(define (autotouch-request client method path #:query [query #f] #:body [body #f])
  (unless (autotouch-client? client)
    (raise-validation-error "client must be an autotouch-client."))
  (define query-str (build-query-string query))
  (define full-url (string-append (autotouch-client-base-url client) path query-str))
  (define encoded-body
    (if (eq? body #f)
        #f
        (with-handlers ([exn:fail?
                         (lambda (e)
                           (raise-autotouch-error
                            'encode-error
                            (format "Failed to encode request body as JSON: ~a"
                                    (exn-message e))))])
          (jsexpr->string (normalize-jsexpr body)))))
  (define base-headers
    (list (cons "Authorization" (string-append "Bearer " (autotouch-client-api-key client)))
          (cons "Accept" "application/json")
          (cons "User-Agent" (autotouch-client-user-agent client))))
  (define headers
    (if encoded-body
        (append base-headers (list (cons "Content-Type" "application/json")))
        base-headers))
  (define-values (status raw-body _resp-headers)
    ((autotouch-client-transport client) method full-url headers encoded-body))
  (define trimmed-body (if (string? raw-body) (string-trim raw-body) ""))
  (define-values (parsed decode-err)
    (if (string=? trimmed-body "")
        (values #f #f)
        (with-handlers ([exn:fail? (lambda (e) (values #f e))])
          (values (string->jsexpr raw-body) #f))))
  (when (or (< status 200) (>= status 300))
    (raise-autotouch-error 'http-error
                           (extract-error-message parsed raw-body status)
                           #:status status
                           #:body (or parsed raw-body)))
  (cond
    [(or (= status 204) (string=? trimmed-body ""))
     (hasheq)]
    [decode-err
     (raise-autotouch-error 'decode-error
                            (format "Failed to decode JSON response: ~a"
                                    (exn-message decode-err))
                            #:status status
                            #:body raw-body)]
    [else parsed]))

;; ============================================================================
;; Auth endpoint
;; ============================================================================

(define (autotouch-auth-check client)
  (autotouch-request client "GET" "/auth/check"))

;; ============================================================================
;; Leads endpoints
;; ============================================================================

(define (autotouch-create-lead client attrs)
  (define body (ensure-hash-object attrs "attrs"))
  (autotouch-request client "POST" "/leads/" #:body body))

(define (autotouch-get-lead client lead-id)
  (define id (non-empty-trimmed-string lead-id "lead-id"))
  (autotouch-request client "GET" (string-append "/leads/" (uri-encode id))))

(define (autotouch-update-lead client lead-id attrs)
  (define id (non-empty-trimmed-string lead-id "lead-id"))
  (define body (ensure-hash-object attrs "attrs"))
  (reject-contact-channel-fields body)
  (autotouch-request client "PUT" (string-append "/leads/" (uri-encode id)) #:body body))

(define (autotouch-add-lead-contact-channels client lead-id channels)
  (define id (non-empty-trimmed-string lead-id "lead-id"))
  (define body (ensure-hash-object channels "channels"))
  (validate-contact-channels body)
  (autotouch-request client
                     "POST"
                     (string-append "/leads/" (uri-encode id) "/contact-channels")
                     #:body body))

(define (autotouch-query-leads client [params (hasheq)])
  (define raw (ensure-hash-object params "params"))
  (define base-pagination
    (let ([p (hash-ref raw 'pagination #f)])
      (if (hash? p) p (hasheq))))
  (define with-limit
    (if (hash-has-key? raw 'limit)
        (hash-set base-pagination 'limit (hash-ref raw 'limit))
        base-pagination))
  (define with-cursor
    (if (hash-has-key? raw 'cursor)
        (hash-set with-limit 'cursor (hash-ref raw 'cursor))
        with-limit))
  (define pagination
    (if (hash-has-key? with-cursor 'limit)
        with-cursor
        (hash-set with-cursor 'limit 25)))
  (unless (positive-exact-integer? (hash-ref pagination 'limit))
    (raise-validation-error "limit must be an integer greater than or equal to 1."))
  (define body
    (hash-set (hash-remove (hash-remove raw 'limit) 'cursor)
              'pagination
              pagination))
  (autotouch-request client "POST" "/leads/query" #:body body))

(define (autotouch-delete-leads client lead-ids)
  (define ids (normalize-id-list lead-ids "lead-ids"))
  (autotouch-request client
                     "POST"
                     "/leads/delete"
                     #:body (hasheq 'selection (hasheq 'mode "ids" 'ids ids))))

(define (lead-matches-email? lead target-lower)
  (and (hash? lead)
       (or (let ([e (hash-ref lead 'email #f)])
             (and (string? e) (string=? (string-downcase (string-trim e)) target-lower)))
           (let ([addrs (hash-ref lead 'email_addresses #f)])
             (and (list? addrs)
                  (for/or ([entry (in-list addrs)])
                    (cond
                      [(string? entry)
                       (string=? (string-downcase (string-trim entry)) target-lower)]
                      [(hash? entry)
                       (define addr (or (hash-ref entry 'address #f)
                                        (hash-ref entry 'email #f)
                                        (hash-ref entry 'value #f)))
                       (and (string? addr)
                            (string=? (string-downcase (string-trim addr)) target-lower))]
                      [else #f])))))))

(define (autotouch-upsert-lead-by-email client email [attrs (hasheq)])
  (define normalized-email (non-empty-trimmed-string email "email"))
  (define input (ensure-hash-object attrs "attrs"))
  (define page (autotouch-query-leads client (hasheq 'search normalized-email 'limit 25)))
  (define target-lower (string-downcase normalized-email))
  (define leads (if (hash? page) (hash-ref page 'leads '()) '()))
  (define match
    (and (list? leads)
         (for/first ([lead (in-list leads)]
                     #:when (lead-matches-email? lead target-lower))
           lead)))
  (cond
    [match
     (define raw-id (or (hash-ref match 'id #f) (hash-ref match '_id #f)))
     (define existing-id (non-empty-trimmed-string raw-id "lead.id"))
     (define scalar-updates
       (for/hasheq ([(k v) (in-hash input)]
                    #:unless (or (memq k contact-channel-fields) (eq? k 'custom_fields)))
         (values k v)))
     (if (zero? (hash-count scalar-updates))
         match
         (autotouch-update-lead client existing-id scalar-updates))]
    [else
     (autotouch-create-lead client (hash-set input 'email normalized-email))]))

;; ============================================================================
;; Companies endpoints
;; ============================================================================

(define (autotouch-create-company client attrs)
  (define body (stringify-employee-count (ensure-hash-object attrs "attrs")))
  (autotouch-request client "POST" "/companies/" #:body body))

(define (autotouch-get-company client company-id #:query [query #f])
  (define id (non-empty-trimmed-string company-id "company-id"))
  (autotouch-request client
                     "GET"
                     (string-append "/companies/" (uri-encode id))
                     #:query query))

(define (autotouch-update-company client company-id attrs)
  (define id (non-empty-trimmed-string company-id "company-id"))
  (define raw (ensure-hash-object attrs "attrs"))
  (when (hash-has-key? raw 'domain)
    (raise-validation-error
     "Field \"domain\" cannot be updated via PATCH /companies/{id}."))
  (define body (stringify-employee-count raw))
  (autotouch-request client
                     "PATCH"
                     (string-append "/companies/" (uri-encode id))
                     #:body body))

(define (autotouch-query-companies client [params (hasheq)])
  (define raw (ensure-hash-object params "params"))
  (define qualified-only
    (if (hash-has-key? raw 'qualified_only)
        (and (hash-ref raw 'qualified_only) #t)
        #f))
  (define limit
    (if (hash-has-key? raw 'limit)
        (hash-ref raw 'limit)
        25))
  (unless (positive-exact-integer? limit)
    (raise-validation-error "limit must be an integer greater than or equal to 1."))
  (define body
    (hash-set (hash-set raw 'qualified_only qualified-only) 'limit limit))
  (autotouch-request client "POST" "/companies/query" #:body body))

(define (autotouch-delete-companies client company-ids)
  (define ids (normalize-id-list company-ids "company-ids"))
  (autotouch-request client
                     "POST"
                     "/companies/delete"
                     #:body (hasheq 'selection (hasheq 'mode "ids" 'ids ids))))
