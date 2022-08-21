(define-module (guix-qa-frontpage view issue)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:use-module (guix-qa-frontpage view util)
  #:export (issue-view))

(define (issue-view series derivation-changes)
  (define builds-by-system-excluding-cross-builds
    (fold (lambda (package result)
            (fold
             (lambda (change result)
               (if (string=? (assoc-ref change "target")
                             "")
                   (let ((system (assoc-ref change "system")))
                     `((,system . ,(+ 1
                                      (or (assoc-ref result system)
                                          0)))
                       ,@(alist-delete system result)))
                   result))
             result
             (vector->list
              (assoc-ref package "target"))))
          '()
          derivation-changes))

  (layout
   #:description "Guix Quality Assurance"
   #:body
   `((main

      (table
       (tbody
        ,@(map
           (match-lambda
             ((system . build-count)
              `(tr
                (td ,system)
                (td ,build-count))))
           builds-by-system-excluding-cross-builds)))

      ,(assoc-ref series "web_url")))))

