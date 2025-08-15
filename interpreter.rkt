#lang racket
;;===================================================
;; Author: Tyler Delagardelle
;; Date: 4/17/2025
;; File: interpreter
;; Description: Helps derive the BOOM language
;; updated 5/7 Added do-exp to preprocessor and eval-exp
;;     Also, I am using cells to store variable information

;; EC added circumference
;; EC added go-boom!



;; A note: This was a really fun assignment. At times I was pulling my hair out
;; trying to get this thing to work, but it was fun. I have put MANY hours (20-30 hours?) into it at this
;; point and I am really happy with the outcome. This project GREATLY improved my programming
;; skills in racket and how I think about programming. Thanks for all your help this semester
;; and I look forward to compilers.

;; My only outstanding question is how to get my (exit) to be more graceful in my go-boom! repl?
;;====================================================
(require "syntax-procs.rkt")
(require "datatypes.rkt")
(require "utilities.rkt")
(provide preprocess
         eval-exp
         go-boom!
         go-boom
         )
;;==========================================================================================================================================================

(define (preprocess exp)
  ;; Takes an expression and pre-processes any syntactic abstraction out.
  (cond ((boom-number? exp) (number->value exp)) ;; if a number, just return it
        
        ((var-ref? exp) exp) ;;if a variable, return the variable
        
        ((let-boom-exp? exp)  ;;if a let-exp, make-let and preprocess the two expressions inside
         (make-let-boom (let-boom->var exp) (preprocess (let-boom->exp1 exp)) (preprocess (let-boom->exp2 exp))))
        
        ((unary-exp? exp)
         (cond ((equal? 'sq (unary->op exp)) ;; if it is a unary exp, there is only one thing that can be preprocessed so we check for that
                (make-binary (preprocess (unary->exp exp)) '* (preprocess (unary->exp exp)))) ;; if sq, then make-binary (exp * exp), preprocessing expression
               ;; cir is circumference of a circle, 2pi * r
               ((equal? 'cir (unary->op exp))
                (make-binary (* 2 pi) '* (preprocess (unary->exp exp))))
               (else (make-unary (unary->op exp) (preprocess (unary->exp exp))))))  
        
        ((binary-exp? exp)
         (cond ;; 3 cases for binary, 2 syntactic abstractions.
           ;; @ is average of 2 numbers, ((exp1 + exp2) / 2)
           ((equal? '@ (binary->op exp))   
            (make-binary (make-binary (preprocess (binary->exp1 exp)) '+ (preprocess (binary->exp2 exp))) '/ 2))
           ;; << binary shift left, (exp1 * (10 ^ exp2))
           ((equal? '<< (binary->op exp))
            (make-binary (preprocess (binary->exp1 exp)) '* (make-binary 10 '^ (preprocess (binary->exp2 exp)))))
           ;;otherwise just preprocess the two expressions and reform the binary
           (else
            (make-binary (preprocess (binary->exp1 exp)) (binary->op exp) (preprocess (binary->exp2 exp)))) ) )
        
        ((do-exp? exp)
         (if (equal? 0 (length (do->assignments exp)))
             ;;if no assignments, make a do-exp without assignment, preprocess the exp
             (make-do-no-asnmt (preprocess (do->exp exp)))
             ;;if it has assignments, then make-do with assignments, send assignments to helper function
             (make-do-asnmt (do->assignments exp) (do->exp exp))))
        ))

(define (make-do-asnmt assignments do-exp)
  (append '(do) (append (map (lambda (asnmt)
                               (list (first asnmt) ':= (preprocess (third asnmt))))
                             assignments)
                        (list (preprocess do-exp)))))


;;================================================================================================
;;================================================================================================

(define (eval-exp exp)
  (if (boom-exp? exp) ;; if boom exp, preprocess it and evaluate it, otherwise send error
      (eval-helper (preprocess exp) 0 (bind 'zero (cell 0)  ;;make initial environment
                                            (bind 'two (cell 2)
                                                  (bind 'ten (cell 10)
                                                        (make-bindings)))))
      (error 'boom "Illegal expression ~a" exp)))

(define (eval-helper exp acc env)
  
  (cond ;;checks what kind of expression is incoming and evaluates it.
    
    ((boom-number? exp) (+ (number->value exp) acc)) ;;if number, add it to my accumulator
    
    ((unary-exp? exp) ( - (eval-helper (unary->exp exp) acc env))) ;; if its a unary op, theres only one thing it can be still, so subtract it from the accumulator
    
    ((binary-exp? exp)
     ;;check for which binary op is incoming, evaluate it and each embedded exp and add to accumulator.
     (cond ((equal? '+ (binary->op exp)) (+ (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env) acc ))
           ((equal? '- (binary->op exp)) (+ (- (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env)) acc))
           ((equal? '* (binary->op exp)) (+ (* (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env)) acc))
           ((equal? '/ (binary->op exp)) (+ (quotient (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env)) acc))
           ((equal? '% (binary->op exp)) (+ (remainder (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env)) acc))
           ((equal? '^ (binary->op exp)) (+ (expt (eval-helper (binary->exp1 exp) acc env) (eval-helper (binary->exp2 exp) acc env)) acc))
           (else (error 'eval-hellper "illegal operator ~a" (binary->op exp)))))

    ((let-boom-exp? exp) ;; if it is a let exp, assign the variable to its value, then evaluate the expression it is used in.
     (define env1 (bind (let-boom->var exp) (cell (eval-helper (let-boom->exp1 exp) acc env)) env))
     (eval-helper (let-boom->exp2 exp) acc env1))
    
    ((var-ref? exp) ;; if variable, see if it exists, then retrieve its value, otherwise throw error for non existant var
     (if (var-exists? exp env)
         (cell-value (look-up exp env))
         (error 'eval-helper "no operator ~a" exp)))

    ((do-exp? exp)
     ;; 2 cases to handle here, a do-exp with or without assignments
     (if (equal? 0 (length (do->assignments exp)))
         (+ (eval-helper (do->exp exp) acc env) acc) ;; No assignments, just eval final exp
         (+ (eval-helper (do->exp exp) acc (do-env (do->assignments exp) acc env)) acc))) ;; with assignments, send assignments to update env, then eval
                                 
 
    ))

(define (do-env  assignments acc env)
    
  (if (empty? assignments) ;; if no assignments left, then return env
      env
      (begin
        (if (var-exists? (assignment->var (first assignments)) env) ;; see if variable exists
            ;; if yes, then set the variable to its new value
            (cell-set! (look-up  (assignment->var (first assignments)) env) (eval-helper (assignment->exp  (first assignments)) acc env))
            ;; otherwise throw error
            (error "no var ~a" (assignment->var  (first assignments)) ))
        ;;make a recursive call to do-env with the remaining assignments
        (do-env (rest assignments) acc env ))))
    

  
;;================================================================================================
;;================================================================================================

;;REPLS


(define (go-boom)  
  (display "Enter your boom exp here to evaluate: ")
  (define exp (read))
  (if (boom-exp? exp)
      (write (eval-exp exp))
      (displayln "Not a valid boom expression"))
  
  (newline)
  (go-boom))

(define initial-env
  (bind 'zero (cell 0)
        (bind 'two (cell 2)
              (bind 'ten (cell 10)
                    (make-bindings)))))

(define (go-boom!) ;; I used this kind of like an interface so i could display a
                   ;;welcome message once and how to exit (which doesnt work very gracefully), then launch the repl
  ((display "Welcome to my new boom REPL :-)")
   (newline)
   (display "You can exit with (exit)")
   (newline)
   (go-boom-real-repl initial-env)))

(define (go-boom-real-repl env)
  (newline)
   (display "BOOM!>")
   (let ((input (read))) ;; assign user input to variable input
     (if (symbol? input) ;; if input is a symbol, look it up
         (begin 
           (display (cell-value (look-up input env)))
           ((go-boom-real-repl env)))
          
  
         
         (cond ((equal? input '(exit))
                (display "goodbye :("))
               ;;define statement
               ((and (equal? 4 (length input))
                     (equal? 'define (first input))
                     (equal? ':= (third input))
                     (boom-exp? (fourth input))
                     (symbol? (second input)))
                  ;; if it is a define, relaunch the repl but add the new var to the env
                (go-boom-real-repl (bind (second input) (cell (eval-exp (fourth input))) env)))

               ;;assignment statement
               ((and (equal? 3 (length input))
                     (equal? ':= (second input))
                     (boom-exp? (third input))
                     (symbol? (first input)))
                (begin
                  ;; if assignment, look it up, change the value, and relaunch the repl
                  (if (var-exists? (first input) env)
                      (cell-set! (look-up (first input) env) (eval-exp (third input)))
                      (error "no var ~a" (first input)))
                  (go-boom-real-repl env)))

               ;;boom-exp
               ((boom-exp? input)
                ;; if boom exp, evaluate it and display its result, relaunch the repl
                (begin
                  (display (eval-exp input))
                  (go-boom-real-repl env)))
    
               ;;otherwise, invalid
               (else (error "invalid input ~a" input))))))
         
      
      
      
  



      
             
  