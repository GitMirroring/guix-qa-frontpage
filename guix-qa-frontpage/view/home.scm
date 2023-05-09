(define-module (guix-qa-frontpage view home)
  #:use-module (guix-qa-frontpage view util)
  #:export (home))

(define (home)
  (layout
   #:description "Guix Quality Assurance"
   #:body
   `((main
      (p
       (@ (style "width: unset; text-align: center; padding: 2rem; border: 0.3rem dashed red;"))
       "This service is in the very early stages of development. "
       (br)
       "Find the code in "
       (a (@ (href "https://git.savannah.gnu.org/cgit/guix/qa-frontpage.git/"))
          "this git repository")
       " and send patches to "
       (a (@ (href "mailto:guix-devel@gnu.org"))
          "guix-devel@gnu.org")
       ".")
      (div
       (@ (class "row"))
       (section
        (a (@ (href "/branch/master"))
           (h2 "branch: master"))))

      (h2 "Branches")
      (div
       (@ (class "row two-element-row"))
       (section
        (a (@ (href "/branch/gnome-team"))
           (h3 "branch: gnome-team")))
       (section
        (a (@ (href "/branch/rust-team"))
           (h3 "branch: rust-team"))))

      (h2 ,(gettext "Patches" "guix-qa-frontpage"))
      (a (@ (href "/patches"))
         "List of issues for patches")
      ;; (div
      ;;  (@ (class "row two-element-row"))
      ;;  (section
      ;;   (h3 "Checks passing"))
      ;;  (section
      ;;   (h3 "Unreviewed")))
      ))))
