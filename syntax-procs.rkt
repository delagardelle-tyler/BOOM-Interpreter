#lang racket
;;===================================================
;; Author: Tyler Delagardelle
;; Date: 4/17/2025
;; File: Syntax-procs
;; Description: Syntax procedures for BOOM language.
;; updated 5/7 made do-exp

;; EC added circumference
;;====================================================
(require "datatypes.rkt")
(require "utilities.rkt")
(provide boom-exp?      boom-number? number->value boom-number
         unary-exp?    unary->op    unary->exp               make-unary     unary-operator?
         binary-exp?   binary->exp1 binary->exp2 binary->op  make-binary    binary-operator?
         var-ref?      varref->var
         let-boom-exp? make-let-boom  let-boom->var let-boom->exp1 let-boom->exp2
         do-exp?       make-do        do->assignments do->exp  do-assignment->var  do-assignment->exp make-do-no-asnmt
         assignment->var assignment->exp
         )


;======================================================

(define (boom-exp? arg)
  (cond ((boom-number?  arg) #t)
        ((unary-exp? arg) #t)
        ((binary-exp? arg) #t)
        ((var-ref? arg) #t)
        ((let-boom-exp? arg) #t)
        ((do-exp? arg) #t)
        (else #f)))
;;================================================================================================
(define (boom-number? exp)
 (number? exp)) ;; I got rid of the 'exact' here, it was messing up my circumference function
       

(define number->value identity)  ;accessor

(define boom-number identity)    ;constructor

;;================================================================================================

(define (unary-exp? arg) 
  (and (list-of? 2 arg)
       (unary-operator? (unary->op arg))
       (boom-exp? (unary->exp arg))))    ;; follows bnf for unary-exp

(define (unary->op arg)  ;;returns operator
  (first arg))

(define (unary->exp arg) ;;returns exp
  (second arg))

(define (make-unary op exp) ;;makes a unary exp with an op and exp
  (list op exp))


(define *unary-operators '(- sq cir))

(define (unary-operator? exp)
  (member exp *unary-operators))


;;================================================================================================

(define (binary-exp? arg)
  (and (list-of? 3 arg)
       (binary-operator? (binary->op arg))
       (boom-exp? (binary->exp1 arg))
       (boom-exp? (binary->exp2 arg))))

(define (binary->exp1 arg)
  (first arg))

(define (binary->exp2 arg)
  (third arg))

(define (binary->op arg)
  (second arg))

(define (make-binary exp1 op exp2)
  (list exp1 op exp2))


(define *binary-operators* '(+ - * / % @ ^ <<))

(define (binary-operator? exp)
  (member exp *binary-operators*))

;;================================================================================================
;;================================================================================================


(define (var-ref? arg)          ;;new 4/30
  (if (symbol? arg) #t #f))

(define (varref->var arg)
  arg)

(define (let-boom-exp? arg)     ;;new 4/30
  (and (list-of? 6 arg)
       (eq? (first arg) 'let)
       (var-ref? (second arg))
       (eq? (third arg) '=)
       (boom-exp? (fourth arg))
       (eq? (fifth arg) 'in)
       (boom-exp? (sixth arg))))

(define (make-let-boom var exp1 exp2)
  (list 'let var '= exp1 'in exp2))

(define (let-boom->var exp)
  (second exp))

(define (let-boom->exp1 exp)
  (fourth exp))

(define (let-boom->exp2 exp)
  (sixth exp))


;;================================================================================================
;;================================================================================================

(define (do-exp? exp)
  (and (equal? 'do (first exp))
       (if (> (length exp) 2) ;; If longer than 2, it has to have assignments
           (and (let ((assignments (do->assignments exp)))
                  (if (> (length assignments) 0)
                      (do-assignment-helper assignments) ;; this helper function returns true or false based on if each assignment is valid
                      #t))
                ;; and check the expression for validity
                (boom-exp? (do->exp exp)))
           ;;if no assignments, still check expression for validity
           (boom-exp? (do->exp exp)))))

(define (do->assignments exp)
  (reverse (rest (reverse (rest exp)))))

(define (do-assignment->var exp)
  (first exp))
(define (do-assignment->exp exp)
  (third exp))

(define (do->exp exp)
  (last exp))

(define (make-do assignments exp)
  (list 'do assignments exp))

(define (make-do-no-asnmt exp)
  (list 'do exp))

(define (assignment->var exp)
  (first exp))

(define (assignment->exp exp)
  (third exp))


(define (do-assignment-helper assignments)
  ;;once there are no assignments, return true, passed all tests
  (if (empty? assignments)
      #t
      (and (boom-exp? (third (first assignments))) ;; make sure expression is boom
           (symbol? (first (first assignments))) ;; make sure we are assigning the value to a variable
           (equal? ':= (second (first assignments))) ;; make sure we have the assignment symbol
           (do-assignment-helper (rest assignments))))) ;; recursive call on all other assignments
                  


        





















