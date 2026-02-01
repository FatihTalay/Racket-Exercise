;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-reader.ss" "lang")((modname accumulators-quiz) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
#|
 PROBLEM 1:
 
 Assuming the use of at least one accumulator, design a function that consumes a list of strings,
 and produces the length of the longest string in the list.
|#

;; (Listof String) -> Number
;; finds longest string's length in the given list of strings

(check-expect (longest_string? empty) 0)
(check-expect (longest_string? (list "a")) 1)
(check-expect (longest_string? (list "a" "abc")) 3)
(check-expect (longest_string? (list "abc" "a")) 3)

;; (define (longest_string? los) 0)      ;stub

;; acc is Number, longest string length of the list
;; (longest_string? (list "a" "abc") 0)
;; (longest_string? (list     "abc") 1)
;; (longest_string? (list          ) 3)

;; (longest_string? (list "abc" "a") 0)
;; (longest_string? (list       "a") 3)
;; (longest_string? (list          ) 3)

;; Template
#;
(define (longest_string? los)
  (local [(define (longest_string? los acc)
            (cond [(empty? los) (... acc)]
                  [else
                   (... acc
                        (first los)
                        (longest_string? (rest los) (... acc)))]))]
    (longest_string? los ...)))


(define (longest_string? los)
  (local [(define (longest_string? los acc)
            (cond [(empty? los) acc]
                  [else
                   (if (>= acc (string-length (first los)))
                       (longest_string? (rest los) acc)
                       (longest_string? (rest los) (string-length (first los))))]))]
    (longest_string? los 0)))


#|
 PROBLEM 2:
 
 The Fibbonacci Sequence https://en.wikipedia.org/wiki/Fibonacci_number is 
 the sequence 0, 1, 1, 2, 3, 5, 8, 13,... where the nth element is equal to 
 n-2 + n-1. 
 
 Design a function that given a list of numbers at least two elements long, 
 determines if the list obeys the fibonacci rule, n-2 + n-1 = n, for every 
 element in the list. The sequence does not have to start at zero, so for 
 example, the sequence 4, 5, 9, 14, 23 would follow the rule. 
|#


;; (Listof Number) -> Boolen
;; Determines whether or not list obeys the fibonacci rule

(check-expect (fibonacci? (list 1 2)) true)
(check-expect (fibonacci? (list 0 1 1 2 3 5 8 13)) true)
(check-expect (fibonacci? (list 4 5 9 14 23)) true)
(check-expect (fibonacci? (list 1 2 3 4)) false)

;; (define (fibonacci? lon) false)    ;stub

;; Template
;; acc1 and acc2 are Number, 
;; (fibonacci? (list 4 5 9 14 23)    )
;; (fibonacci? (list     9 14 23) 4 5)
;; (fibonacci? (list       14 23) 5 9)
;; (fibonacci? (list          23) 9 14)
;; (fibonacci? (list            ) 14 23)
#;
(define (fibonacci? los)
  (local [(define (fibonacci? los acc1 acc2)
            (cond [(empty? los) (... acc1 acc2)]
                  [else
                   (... acc1
                        acc2
                        (first los)
                        (fibonacci? (rest los) (... acc1) (... acc2)))]))]
    (fibonacci? los ... ...)))

(define (fibonacci? los)
  (local [(define (fibonacci? los acc1 acc2)
            (cond [(empty? los) true]
                  [else
                   (and (= (+ acc1 acc2) (first los))
                        (fibonacci? (rest los) acc2 (first los)))]))]
    (fibonacci? (rest (rest los)) (first los) (first (rest los)))))



#|
 PROBLEM 3:
 
 Refactor the function below to make it tail recursive.
|#

;; Natural -> Natural
;; produces the factorial of the given number
(check-expect (fact 0) 1)
(check-expect (fact 3) 6)
(check-expect (fact 5) 120)


(define (fact n)
  (local [(define (fact n acc)
            (cond [(zero? n) acc]
                  [else
                   (fact (sub1 n) (* n acc))]))]
    (fact n 1)))



#|
 PROBLEM 4:
 
 Recall the data definition for Region from the Abstraction Quiz. Use a worklist 
 accumulator to design a tail recursive function that counts the number of regions 
 within and including a given region. 
 So (count-regions CANADA) should produce 7
|#


(define-struct region (name type subregions))
;; Region is (make-region String Type (listof Region))
;; interp. a geographical region

;; Type is one of:
;; - "Continent"
;; - "Country"
;; - "Province"
;; - "State"
;; - "City"
;; interp. categories of geographical regions

(define VANCOUVER (make-region "Vancouver" "City" empty))
(define VICTORIA (make-region "Victoria" "City" empty))
(define BC (make-region "British Columbia" "Province" (list VANCOUVER VICTORIA)))
(define CALGARY (make-region "Calgary" "City" empty))
(define EDMONTON (make-region "Edmonton" "City" empty))
(define ALBERTA (make-region "Alberta" "Province" (list CALGARY EDMONTON)))
(define CANADA (make-region "Canada" "Country" (list BC ALBERTA)))

#;
(define (fn-for-region r)
  (local [(define (fn-for-region r)
            (... (region-name r)
                 (fn-for-type (region-type r))
                 (fn-for-lor (region-subregions r))))
          
          (define (fn-for-type t)
            (cond [(string=? t "Continent") (...)]
                  [(string=? t "Country") (...)]
                  [(string=? t "Province") (...)]
                  [(string=? t "State") (...)]
                  [(string=? t "City") (...)]))
          
          (define (fn-for-lor lor)
            (cond [(empty? lor) (...)]
                  [else 
                   (... (fn-for-region (first lor))
                        (fn-for-lor (rest lor)))]))]
    (fn-for-region r)))


;; (Listof Region) -> Number
;; Counts the number of regions within and including a given region

(check-expect (count-regions empty)    0)
(check-expect (count-regions CANADA)   7)
(check-expect (count-regions ALBERTA)  3)
(check-expect (count-regions EDMONTON) 1)

;; acc is Number todo is worklist, acc is the sum of the regions
;; (fn-for-region CANADA)    0 empty)
;; (fn-for-region BC)        1 (list ALBERTA))
;; (fn-for-region VANCOUVER) 2 (list VICTORIA ALBERTA))
;; (fn-for-region VICTORIA)  3 (list ALBERTA))
;; (fn-for-region ALBERTA)   4 empty)
;; (fn-for-region CALGARY)   5 (list EDMONTON))
;; (fn-for-region EDMONTON)  6 empty)
;; (fn-for-region empty)     7 empty)
(define (count-regions r)
  (local [(define (fn-for-region r acc todo)
            (if (empty? r) 0
                (fn-for-lor (append (region-subregions r) todo) (add1 acc))))
          
          (define (fn-for-lor todo acc)
            (cond [(empty? todo) acc]
                  [else 
                        (fn-for-region (first todo) acc (rest todo))]))]
    (fn-for-region r 0 empty)))