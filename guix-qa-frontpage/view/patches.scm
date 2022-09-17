(define-module (guix-qa-frontpage view patches)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:use-module (guix-qa-frontpage view util)
  #:export (patches-view))

(define (patches-view latest-series statuses)
  (layout
   #:title "Patches"
   #:body
   `((main
      (table
       (tbody
        ,@(map (match-lambda*
                 (((id . details) status)
                  `(tr
                    (td (a (@ (href ,(simple-format #f "/issue/~A" id)))
                           ,id))
                    (td
                     (@ (style "vertical-align: middle;"))
                     ,@(if (eq? status 'important-checks-passing)
                           `((span (@ (aria-label "status: green")
                                      (class "green-dot"))))
                           '()))
                    (td (@ (style "text-align: left;"))
                        ,(assoc-ref details "name")))))
               latest-series
               statuses)))))))
