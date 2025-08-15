#lang racket

(provide display-line
         list-of?)

(define (display-line . args)
  (for-each (lambda (x)
              (display x)
              (display " "))
            args)
  (newline))


(define (list-of? n exp)
  (and (list? exp)
       (= n (length exp))))