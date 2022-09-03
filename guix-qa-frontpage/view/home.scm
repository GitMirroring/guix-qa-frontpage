(define-module (guix-qa-frontpage view home)
  #:use-module (guix-qa-frontpage view util)
  #:export (home))

(define (home)
  (layout
   #:description "Guix Quality Assurance"
   #:body
   `((main
      ;; (div (@ (class "row"))
      ;;      (section
      ;;       (h2 "branch: master")))
      ;; (h2 "Branches")
      ;; (div
      ;;  (@ (class "row two-element-row"))
      ;;  (section
      ;;   (h3 "branch: staging"))
      ;;  (section
      ;;   (h3 "branch: staging")))
      (h2 "Patches")
      (div
       (@ (class "row two-element-row"))
       (section
        (h3 "Checks passing"))
       (section
        (h3 "Unreviewed")))))))

