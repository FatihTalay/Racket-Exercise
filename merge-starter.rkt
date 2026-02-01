;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-reader.ss" "lang")((modname merge-starter) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))

;; merge-starter.rkt

#|
Problem:

Design the function merge. It consumes two lists of numbers, which it assumes are 
each sorted in ascending order. It produces a single list of all the numbers, 
also sorted in ascending order. 

Your solution should explicitly show the cross product of type comments table, 
filled in with the values in each case. Your final function should have a cond 
with 3 cases. You can do this simplification using the cross product table by 
recognizing that there are subtly equal answers. 

Hint: Think carefully about the values of both lists. You might see a way to 
change a cell content so that 2 cells have the same value.
|#





;; ListofString, ListofString -> ListofString
;; It merges 2 ascending list into one ascending list

(check-expect (merge empty empty) empty)
(check-expect (merge empty (list 1)) (list 1))
(check-expect (merge (list 2) empty) (list 2))
(check-expect (merge (list 1) (list 2)) (list 1 2))
(check-expect (merge (list 1 3) (list 2)) (list 1 2 3))
(check-expect (merge (list 2) (list 1 3 5 6)) (list 1 2 3 5 6))
;; Templates:
#;
(define (fn-for-merge a b)
  (cond [(equal? b empty) a]
        [(equal? a empty) b]
        [else (fn-for-list a b)]))

#;
(define (fn-for-list a b)
  (... (first a)
       (first b)
       (fn-for-merge a b)))

;; Template rules used:
;; ListofString is:
;; - empty
;; - (cons Number ListofString)



(define (merge a b)
  (cond [(equal? b empty) a]
        [(equal? a empty) b]
        [else (fn-for-list a b)]))


(define (fn-for-list a b)
   (if (> (first a) (first b))
       (append (list (first b)) (merge a (rest b)))
       (append (list (first a)) (merge (rest a) b))))