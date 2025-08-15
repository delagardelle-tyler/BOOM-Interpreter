#lang racket

;;===================================================
;; Author: Tyler Delagardelle
;; Date: 4/17/2025
;; File: Tests
;; Description: Testing my interpreter and syntax procs
;; updated 5/7, HW 11 tests
;;====================================================
(require "syntax-procs.rkt")
(require "interpreter.rkt")
(require "datatypes.rkt")
(require rackunit)
;;====================================================

;;HW11 tests

;;new datatype

(define v (cell 0))

(check-equal? (cell-value v) 0)
(check-equal? (cell-set! v 10) 10)

;;do-exp

(check-true (do-exp? '(do (2 @ 4))))
(check-false (do-exp? '(do (2 @ 4) (2 + 3))))
(check-false (do-exp? '(do (2 @ 4) (sq 2) (3 * 4))))
(check-true (do-exp? '(do (x := (x * 2)) (2 @ 4))))
(check-false (do-exp? '(do (x := (x * 2)))))
(check-true (do-exp? '(do (c := ((sq c) + c))
                        (c := (c << 1))
                        (c := ((sq c) + c))
                        (c := ((sq c) + c))
                        (c := ((sq c) + c))
                        (c - 1))))
(check-false (do-exp? '(do (c := ((sq c) + c))
                        (c := (c << 1))
                        (c := ((sq c) + c))
                        (c := ((sq c) + c))
                        ((sq c) + c)
                        (c - 1))))

;;preprocess do-exp

(check-equal? (preprocess
               '(let c = 10 in
                  (do (c := ((sq c) + c))
                    (c := (c << 1))
                    (c - 1))))
              '(let c = 10 in
                 (do (c := ((c * c) + c))
                   (c := (c * (10 ^ 1)))
                   (c - 1))))

(check-equal? (preprocess
               '(let c = 10 in
                  (do (c := ((sq c) + c))
                    (c - 1))))
              '(let c = 10 in
                 (do (c := ((c * c) + c))
                   (c - 1))))

(check-equal? (preprocess '(do (2 @ 4))) '(do ((2 + 4) / 2)))


;;eval-exp

(check-equal? (eval-exp '(do (2 @ 4))) 3)
(check-equal? (eval-exp '(let x = 26 in
               (do (x := (x * 2))
                   (x @ 30)))) 41)
(check-equal? (eval-exp '(let c = 10 in
               (do (c := ((sq c) + c))
                   (c := (c / 10))
                   (c - 1)))) 10)
(check-equal? (eval-exp '(let x = 8 in
               (let square = (x * x) in
                 (do (square := (square / 2))
                     (square := (square / 2))
                     (square := (square / 2))
                     ((x * 4) + square))))) 40)
;;====================================================

;;HW10 tests

;;new datatype
(define env
  (bind 'foo 2 (bind 'bar 3 (bind 'bif 4 (make-bindings)))))


(check-equal? (bind 'foo 2 (bind 'bar 3 (bind 'bif 4 (make-bindings)))) '((foo . 2) (bar . 3) (bif . 4)))
(check-equal? (look-up 'foo env) 2)
(check-true (var-exists? 'bar env))
(check-false (var-exists? 'bon env))

;;syntax

(check-true (var-ref? 'x))
(check-false (var-ref? 3))

(check-equal? (varref->var 'x) 'x)

(check-true (let-boom-exp? '(let z = (x * 10) in (z / 2))))
(check-equal? (let-boom->var '(let z = (x * 10) in (z / 2))) 'z)
(check-equal? (let-boom->exp1 '(let z = (x * 10) in (z / 2))) '(x * 10))
(check-equal? (let-boom->exp2 '(let z = (x * 10) in (z / 2))) '(z / 2))


;;interpreter

(check-equal? (preprocess 'two) 'two)
(check-equal? (preprocess '(let z = (x @ y) in (- z))) '(let z = ((x + y) / 2) in (- z))) 
(check-equal? (preprocess '(let square = (sq x) in
                             (let average = (square @ x) in
                               (average << 2))))
              '(let square = (x * x) in
                 (let average = ((square + x) / 2) in
                   (average * (10 ^ 2)))))


(check-equal? (eval-exp 'two) 2)
(check-equal? (eval-exp '(let z = (two * ten) in (- z))) -20)
(check-equal? (eval-exp '(let square = (sq ten) in
               (let half = (square / 2) in
                 (half + (4 * 12))))) 98)








;;=====================================================
;;HW 9 tests



(check-true (boom-exp? '(sq 2)))
(check-true (boom-exp? '(3 +  2)))
(check-true (boom-exp? '(3 @ 2)))
(check-true (boom-exp? '(- 2)))

(check-false (boom-exp? '(2 - 2 - 3)))
(check-false (boom-exp? '(2 sq 2 - 3)))
(check-false (boom-exp? '(2 sq 3)))
(check-false (boom-exp? '(2 * 2 - 3)))
(check-true (boom-exp? '(2 - (2 - 3))))


(check-equal? (unary->op '(- 2)) '-)
(check-equal? (unary->op '(sq 2)) 'sq)
(check-equal? (unary->op '(- (2 * 2))) '-)

(check-equal? (unary->exp '(- 2)) '2)
(check-equal? (unary->exp '(sq 2)) '2)
(check-equal? (unary->exp '(- (2 * 2))) '(2 * 2))

(check-equal? (make-unary '- 2) '(- 2))
(check-equal? (make-unary '- '(2 * 2)) '(- (2 * 2)))


(check-equal? (binary->op '((2 * 2) / (3 * 4))) '/)
(check-equal? (binary->op '((2 * 2) @ (3 * 4))) '@)

(check-equal? (binary->exp1 '((2 * 2) @ (3 * 4))) '(2 * 2))
(check-equal? (binary->exp2 '((2 * 2) @ (3 * 4))) '(3 * 4))

(check-equal? (make-binary '(2 * 2) '/ '(3 * 4)) '((2 * 2) / (3 * 4)))



(check-equal? (preprocess '((2 * 2) @ (3 * 4))) '(((2 * 2) + (3 * 4)) / 2))
(check-equal? (preprocess '(sq 2)) '(2 * 2))


(check-equal? (eval-exp '(- 3)) '-3)
(check-equal? (eval-exp '(sq (- 3))) '9)
(check-equal? (eval-exp '(9 + 3)) '12)
(check-equal? (eval-exp '((- 3) + (sq (4 * 2)))) '61)
(check-equal? (eval-exp '((2 * 14) + (13 @ 29))) '49)
(check-equal? (eval-exp '(((130 - 2) / 4) @ (15 / (17 % (sq 4))))) '23)





