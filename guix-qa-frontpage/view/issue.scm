(define-module (guix-qa-frontpage view issue)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:use-module (guix-qa-frontpage view util)
  #:export (issue-view))

(define (issue-view issue-number series derivation-changes
                    change-details comparison-details)
  (define (builds-by-system-excluding-cross-builds side)
    (fold (lambda (package result)
            (fold
             (lambda (change result)
               (if (string=? (assoc-ref change "target")
                             "")
                   (let ((system (assoc-ref change "system")))
                     `((,system . ,(append
                                    (vector->list (assoc-ref change "builds"))
                                    (or (assoc-ref result system)
                                        '())))
                       ,@(alist-delete system result)))
                   result))
             result
             (vector->list
              (assoc-ref package side))))
          '()
          derivation-changes))

  (define base-builds
    (builds-by-system-excluding-cross-builds "base"))

  (define target-builds
    (builds-by-system-excluding-cross-builds "target"))

  (define comparison-link
    (let ((revisions
           (assoc-ref change-details "revisions")))
      (simple-format #f "https://data.qa.guix.gnu.org/compare?base_commit=~A&target_commit=~A"
                     (assoc-ref (assoc-ref revisions "base")
                                "commit")
                     (assoc-ref (assoc-ref revisions "target")
                                "commit"))))

  (define (package-derivations-comparison-link system)
    (let ((revisions
           (assoc-ref change-details "revisions")))
      (simple-format #f "https://data.qa.guix.gnu.org/compare/package-derivations?base_commit=~A&target_commit=~A&system=~A"
                     (assoc-ref (assoc-ref revisions "base")
                                "commit")
                     (assoc-ref (assoc-ref revisions "target")
                                "commit")
                     system)))

  (define (count-builds-by-status builds status)
    (fold
     (lambda (build result)
       (+ result
          (if (string=? status
                        (assoc-ref build "status"))
              1
              0)))
     0
     builds))

  (layout
   #:title (simple-format #f "Issue ~A" issue-number)
   #:body
   `((main
      (div
       (a (@ (href ,(simple-format #f "https://issues.guix.gnu.org/~A"
                                   issue-number)))
          "View issue on issues.guix.gnu.org"))

      (div
       (a (@ (href ,(assoc-ref series "web_url")))
          "View series on Patchwork"))

      (div
       (a (@ (href ,comparison-link))
          "View Guix Data Service comparison"))

      (div
       (table
        (thead
         (tr
          (th)
          (th "Linter")
          (th "Message")))
        (tbody
         ,@(append-map
            (lambda (package-warnings)
              (map
               (lambda (warning)
                 `(tr
                   (td ,(assoc-ref warning "change"))
                   (td ,@(let ((checker (assoc-ref warning "checker")))
                           `((span (@ (class "monospace")
                                      (style "display: block;"))
                                   ,(assoc-ref checker "name"))
                             (p (@ (style "font-size: small;"))
                                ,(assoc-ref checker "description")))))
                   (td ,(assoc-ref warning "message"))))
               (vector->list
                (assoc-ref package-warnings "warnings"))))
            (vector->list
             (assoc-ref (peek comparison-details) "lint_warnings"))))))

      (div
       (table
        (thead
         (tr
          (th (@ (rowspan 3)) "System")
          (th (@ (colspan 6)) "Package builds")
          (th))
         (tr
          (th (@ (colspan 3)) "Base")
          (th (@ (colspan 3)) "With patches applied")
          (th))
         (tr
          (th "Succeeding")
          (th "Failing")
          (th "Unknown")
          (th "Succeeding")
          (th "Failing")
          (th "Unknown")
          (th)))
        (tbody
         ,@(map
            (match-lambda
              ((system . builds)
               (peek "BUILDS" builds)
               `(tr
                 (td (@ (class "monospace")) ,system)
                 ,@(append-map
                    (lambda (builds)
                      (map
                       (lambda (status)
                         `(td ,(count-builds-by-status
                                (or (assoc-ref builds system)
                                    '())
                                status)))
                       '("succeeded" "failed" "scheduled")))
                    (list base-builds
                          target-builds))
                 (td (a (@ (href ,(package-derivations-comparison-link system)))
                        "View comparison")))))
            target-builds))))))))
