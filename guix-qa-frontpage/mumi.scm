;;; Guix QA Frontpage
;;;
;;; Copyright © 2022 Christopher Baines <mail@cbaines.net>
;;;
;;; This program is free software: you can redistribute it and/or
;;; modify it under the terms of the GNU Affero General Public License
;;; as published by the Free Software Foundation, either version 3 of
;;; the License, or (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; Affero General Public License for more details.
;;;
;;; You should have received a copy of the GNU Affero General Public
;;; License along with this program.  If not, see
;;; <http://www.gnu.org/licenses/>.

(define-module (guix-qa-frontpage mumi)
  #:use-module (srfi srfi-1)
  #:use-module (kolam http)
  #:export (mumi-issue-tags))

(define (mumi-issue-tags number)
  (with-exception-handler
      (lambda (exn)
        (simple-format
         (current-error-port)
         "exception when fetching issue tags: ~A\n"
         exn)
        #f)
    (lambda ()
      (let ((response
             (graphql-http-get "https://issues.guix.gnu.org/graphql"
                               `(document (query (#(issue #:number ,number) tags))))))
        (peek "RESPONSE" response)
        (vector->list
         (assoc-ref (cdr (first response))
                    "tags"))))
    #:unwind? #t))
