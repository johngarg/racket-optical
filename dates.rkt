#lang racket

(require racket/date)
(provide day-list month-list year-list my-time-stamp extract-day-index extract-month-index extract-year-index)

(define day-list (map number->string (range 1 32)))
(define month-list (map number->string (range 1 13)))
(define year-list (map number->string (range 1900 (+ 1 (date-year (current-date))))))

(define (index-of lst ele)
  (let loop ((lst lst)
             (idx 0))
    (cond ((empty? lst) #f)
          ((equal? (first lst) ele) idx)
          (else (loop (rest lst) (add1 idx))))))

(define (extract-day-index dob-string)
  (index-of day-list (car (string-split dob-string "/"))))

(define (extract-month-index dob-string)
  (index-of month-list (second (string-split dob-string "/"))))

(define (extract-year-index dob-string)
  (index-of year-list (third (string-split dob-string "/"))))

(define (string-current-date)
  (define ct (current-date))
  (string-append (number->string (date-day ct)) "/"
                 (number->string (date-month ct)) "/"
                 (number->string (date-year ct))))

(define (string-current-time)
  (define ct (current-date))
  (string-append
   (number->string (date-hour ct)) "."
   (number->string (date-minute ct)) "."
   (number->string (date-second ct))))

(define (my-time-stamp-hash)
  (define ct (current-date))
  (hash 'time (string-current-time)
        'date (string-current-date)))

(define (my-time-stamp)
  (define ct (current-date))
  (string-append "t:"(string-current-time) "-"
                 "d:"(string-current-date)))

