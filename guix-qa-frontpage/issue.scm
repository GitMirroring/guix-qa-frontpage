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

(define-module (guix-qa-frontpage issue)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:use-module (guix-qa-frontpage derivation-changes)
  #:export (issue-patches-overall-status))

(define (issue-patches-overall-status derivation-changes)
  (define good-status
    'important-checks-passing)

  (let* ((base-builds
          (builds-by-system-excluding-cross-builds
           derivation-changes "base"))
         (target-builds
          (builds-by-system-excluding-cross-builds
           derivation-changes "target"))

         (all-systems
          (delete-duplicates
           (append (map car base-builds)
                   (map car target-builds))))

         (categorised-base-builds-by-system
          (categorise-builds all-systems base-builds))
         (categorised-target-builds-by-system
          (categorise-builds all-systems target-builds)))

    (if (null? target-builds)
        good-status
        (every
         (match-lambda
           ((system . categorised-target-builds)
            (let ((categorised-base-builds
                   (assoc-ref categorised-base-builds-by-system
                              system)))
              (define (count side status)
                (length
                 (assoc-ref
                  (if (eq? side 'base)
                      categorised-base-builds
                      categorised-target-builds)
                  status)))

              (if (and (>= (count 'target 'succeeding)
                           (count 'base 'succeeding))
                       (> (count 'target 'succeeding)
                          0)
                       (<= (count 'target 'failing)
                           (count 'base 'failing))
                       (<= (count 'target 'unknown)
                           (count 'base 'unknown)))
                  good-status
                  #f))))
         categorised-target-builds-by-system))))
