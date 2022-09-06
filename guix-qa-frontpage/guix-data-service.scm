(define-module (guix-qa-frontpage guix-data-service)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (web uri)
  #:use-module (web client)
  #:use-module (web response)
  #:use-module (rnrs bytevectors)
  #:use-module (json)
  #:use-module (guix-build-coordinator utils)
  #:use-module (guix-qa-frontpage patchwork)
  #:export (patch-series-derivation-changes-url
            patch-series-derivation-changes

            patch-series-compare-url
            patch-series-comparison))

(define* (patch-series-derivation-changes-url series #:key systems)
  (define comparison-check
    (find (lambda (check)
            (string=? (assoc-ref check "context")
                      "comparison"))
          (patchwork-patch-checks
           (assoc-ref (first (assoc-ref series "patches"))
                      "checks"))))

  (and comparison-check
       (let ((url-query-params
              (uri-query
               (string->uri
                (assoc-ref comparison-check "target_url")))))

         (string-append
          "https://data.qa.guix.gnu.org/compare/package-derivations.json?"
          url-query-params
          (string-join
           (map (lambda (system)
                  (simple-format #f "&system=~A" system))
                (or systems '()))
           "")
          "&target=none"
          "&field=builds&limit_results=&all_results=on"))))

(define (patch-series-derivation-changes url)
  (retry-on-error
   (lambda ()
     (let-values (((response body)
                   (http-get (string->uri url))))
       (if (eq? (peek "CODE" (response-code response))
                404)
           (values #f #f)
           (let ((json-body
                  (json-string->scm (utf8->string body))))
             (if (assoc-ref json-body "error")
                 (values #f #f)
                 (values (vector->list
                          (assoc-ref json-body
                                     "derivation_changes"))
                         (alist-delete "derivation_changes"
                                       json-body)))))))
   #:times 6
   #:delay 30))

(define (patch-series-compare-url series)
  (define comparison-check
    (find (lambda (check)
            (string=? (assoc-ref check "context")
                      "comparison"))
          (patchwork-patch-checks
           (assoc-ref (first (assoc-ref series "patches"))
                      "checks"))))

  (and comparison-check
       (let ((url-query-params
              (uri-query
               (string->uri
                (assoc-ref comparison-check "target_url")))))

         (string-append
          "https://data.qa.guix.gnu.org/compare.json?"
          url-query-params))))

(define (patch-series-comparison url)
  (peek "COMP URL" url)
  (retry-on-error
   (lambda ()
     (let-values (((response body)
                   (http-get (string->uri url))))
       (if (eq? (response-code response)
                404)
           (peek response #f)
           (let ((json-body
                  (json-string->scm (utf8->string body))))
             (if (assoc-ref json-body "error")
                 (peek json-body #f)
                 json-body)))))
   #:times 6
   #:delay 30))
