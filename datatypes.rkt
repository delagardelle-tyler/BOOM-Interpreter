#lang racket

;;===================================================
;; Author: Tyler Delagardelle
;; Date: 4/17/2025
;; File: datatypes.rkt
;; Description: A new data type for BOOM.
;; Updated 5/7: Added cells(c
;;====================================================

(provide make-bindings bind var-exists? look-up look-up-var
         cell cell-value cell-set!)

(define (make-bindings)
  '())  ;return an empty list

(define (bind var val env)
  (cons (cons var val) env)) ;construct a pair for var and val and attatch that to your list

(define (var-exists? var env)
  (cond ((null? env) #f)  ;;if env is empty, nothing is in it
        ((eq? var (car (car env))) #t)  ;; if var matches the first item in the first pair, true
        (else (var-exists? var (cdr env))))) ;; else, walk down the list
    

(define (look-up var env)
  (cond ((null? env) (error "environment: undefined variable -- " var)) ;; if there is no env then there is nothing to look for
        ((eq? var (car (car env))) (cdr (car env))) ;; if variable matches the first item in the first pair,  return its value
        (else (look-up var (cdr env))))) ;;else, walk down the list

(define (look-up-var var env)
  
  (cond ((null? env) (error "environment: undefined variable -- " var)) ;; if there is no env then there is nothing to look for
        ((eq? var (car (car env))) (car (car env))) ;; if variable matches the first item in the first pair,  return its var
        (else (look-up var (cdr env))))) ;;else, walk down the list






;;=========================================================================================

(define cell
  ;;return a function that we can use to call
     (lambda (init-value)             
       (let ( ;;two implemented functions
             (cell-value ;;returns the value of the cell            
               (lambda ()
                 init-value))
             (cell-set! ;;sets the value of the cell
              (lambda (val)
                (begin
                  (set! init-value val)
                  init-value))))
         ;;takes input and passes them to the function
         (lambda (function)   
           (case function     
             ('cell-value cell-value)
             ('cell-set!  cell-set!)
             (else      error))))))
   
   
   (define (cell-set! var val)
     ((var 'cell-set!) val))
   
   (define (cell-value var)
     ((var 'cell-value)))
  
       



 

  
  
 
    ;===========================================================



