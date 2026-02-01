
#lang racket

(provide (all-defined-out)) ;; so we can put tests in a second file


(define (sequence low high stride)
  (if (> low high)
      null
      (cons low (sequence (+ low stride) high stride))))


(define (string-append-map xs suffix)
  (map (lambda (x) (string-append x suffix)) xs))


(define (list-nth-mod xs n)
  (cond [(< n 0) (error "list-nth-mod: negative number")]
        [(null? xs) (error "list-nth-mod: empty list")]
        [#t (car (list-tail xs (remainder n (length xs))))]))


(define (stream-for-n-steps s n)
  (if (<= n 0)
      empty
      (cons (car (s)) (stream-for-n-steps (cdr (s)) (sub1 n)))))


(define funny-number-stream
  (letrec
      ([f (lambda (x) (if (= (remainder x 5) 0)
                          (cons (* x -1) (lambda () (f (add1 x))))
                          (cons x (lambda () (f (add1 x))))))])
    (lambda () (f 1))))


(define dan-then-dog
  (letrec ([dan (lambda () (cons "dan.jpg" dog))]
           [dog (lambda () (cons "dog.jpg" dan))])
    (lambda () (dan))))


(define (stream-add-zero s)
  (letrec ([f (lambda (stream)
                (cons (cons 0 (car (stream)))
                      (stream-add-zero (cdr (stream)))))])
    (lambda () (f s))))


(define (cycle-lists xs ys)
  (letrec ([f (lambda (n)
                (cons (cons (list-nth-mod xs n) (list-nth-mod ys n))
                      (lambda () (f (add1 n)))))])
    (lambda () (f 0))))


(define (vector-assoc val vector)
  (letrec ([length (vector-length vector)]
           [f (lambda (n)
                (let ([vector_val (vector-ref vector n)])
                  (cond [(>= n length) false]
                        [(equal? val (car vector_val)) vector_val]
                        [#t (f (add1 n))])))])
    (f 0)))


(define (cached-assoc xs n)
  (let ((cache (make-vector n #f)) 
        (next-pos 0))               
    (lambda (v)
      (let loop ((i 0))
        (cond
          [(< i n)
           (let ((cached (vector-ref cache i)))
             (if (and cached (equal? (car cached) v))
                 cached
                 (loop (+ i 1))))]
          [#t
           (let ((result (assoc v xs)))
             (when result
               (vector-set! cache next-pos result)
               (set! next-pos (modulo (+ next-pos 1) n)))
             result)])))))