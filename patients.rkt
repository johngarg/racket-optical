#lang racket

(provide patient visit
         patient-id patient-first-name patient-last-name patient-dob patient-gender patient-archived?
         visit-id visit-patient-id visit-d visit-image visit-notes visit-archived?
         sorted-by-lastname)

(struct patient (id first-name last-name dob gender archived?) #:transparent #:mutable)
(struct visit   (id patient-id d image notes archived?) #:transparent #:mutable)

(define (sorted-by-lastname lopind)
  (for/list ([pat (sort (map (lambda (s) (string-split s " ")) lopind) string<=? #:key (lambda (l) (string-append (second l) (third l))))])
    (string-trim (apply string-append
                        (map (lambda (s) (string-append s " "))
                             pat)))))
