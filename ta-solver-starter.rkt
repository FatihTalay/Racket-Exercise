;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-advanced-reader.ss" "lang")((modname ta-solver-starter) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #t #t none #f () #f)))
;; ta-solver-starter.rkt



#|
 PROBLEM 1:
 
 Consider a social network similar to Twitter called Chirper. Each user has a name, a note about
 whether or not they are a verified user, and follows some number of people. 
 
 Design a data definition for Chirper, including a template that is tail recursive and avoids 
 cycles. 
 
 Then design a function called most-followers which determines which user in a Chirper Network is 
 followed by the most people.
|#

(define-struct person (name verf follower))
;; Person is (make-person String Boolen (listof Person))
;; interp. name is person's name , verf is if it is verified person then true otherwise false,
;;         follower is wich one person's follows


(define N1
  (shared ((-A- (make-person "A" true  (list -B- -D-)))
           (-B- (make-person "B" true  (list -C- -E-)))
           (-C- (make-person "C" false (list -B-)))
           (-D- (make-person "D" true  (list -E- -B-)))
           (-E- (make-person "E" false (list -F- -A-)))
           (-F- (make-person "F" false (list))))
    -A-))

(define N2 (make-person "A" true (list (make-person "B" true empty))))

(define N3 
  (shared ((-0- (make-person "A" true (list (make-person "B" true (list -0-))))))
    -0-))

;; Template:
#;
(define (Chirper P)
  (local 
    [(define (fn-for-person p todo visited)
       (... (person-name p)
            (person-verf p)
            (if (member (person-name p) visited)
                (fn-for-lop todo visited)
                (fn-for-lop (append (person-follower p) todo) (cons (person-name p) visited)))))

     (define (fn-for-lop todo visited)
       (cond [(empty? todo) (...)]
             [else
              (... (fn-for-person (first todo)
                                  (rest todo)
                                  visited))]))]
    (fn-for-person P empty empty)))



;; Exit is (make-exit Person Natural)
;; interp. number of exits to given person
(define-struct P_exit (p n))


;; Person -> Person
;; determines which user in a Chirper Network is followed by the most people.
;; if there are more than one results, the first one seen will be showed


(check-expect (most-followers N1) (shared ((-A- (make-person "A" true  (list -B- -D-)))
                                           (-B- (make-person "B" true  (list -C- -E-)))
                                           (-C- (make-person "C" false (list -B-)))
                                           (-D- (make-person "D" true  (list -E- -B-)))
                                           (-E- (make-person "E" false (list -F- -A-)))
                                           (-F- (make-person "F" false (list))))
                                    -B-))
(check-expect (most-followers N2) (make-person "B" true empty))
(check-expect (most-followers N3) (shared ((-0- (make-person "A" true (list (make-person "B" true (list -0-))))))
                                    (make-person "B" true (list -0-))))  

;;(define (most-followers p) empty)   ;;stub

(define (most-followers P)
  (local
    ;; todo is (listof Person); a worklist accumulator
    ;; visited is (listof String); context preserving accumulator, names of persons already visited
    ;; acc is (listof P_exit); the number of exits leading to persons so far
    [(define (fn-for-person p todo visited acc)
       (if (member (person-name p) visited)
           (fn-for-lop todo visited acc)
           (fn-for-lop (append (person-follower p) todo)
                       (cons (person-name p) visited)
                       (merge-follower p acc))))

     (define (fn-for-lop todo visited acc)
       (cond [(empty? todo) acc]
             [else
              (fn-for-person (first todo)
                             (rest todo)
                             visited
                             acc)]))
     ;; add a new person to acc
     (define (merge-follower p acc)
       (foldr merge-exit acc (person-follower p)))
     ;; add a new exit to acc
     (define (merge-exit r lorne)
       (cond [(empty? lorne) (list (make-P_exit r 1))]
             [else
              (if (string=? (person-name r) (person-name (P_exit-p (first lorne))))
                  (cons (make-P_exit r
                                     (add1 (P_exit-n (first lorne))))
                        (rest lorne))
                  (cons (first lorne)
                        (merge-exit r (rest lorne))))]))
     ;; pick the room from rsf that has the most exits to it
     (define (pick-max rsf)
       (P_exit-p
        (foldr (λ (e1 e2)
                 (if (> (P_exit-n e1) (P_exit-n e2))
                     e1
                     e2))
               (first rsf)
               (rest rsf))))]
    (pick-max (fn-for-person P empty empty empty))))



#|
 PROBLEM 2:
 
 In UBC's version of How to Code, there are often more than 800 students taking 
 the course in any given semester, meaning there are often over 40 Teaching Assistants. 
 
 Designing a schedule for them by hand is hard work - luckily we've learned enough now to write 
 a program to do it for us! 
 
 Below are some data definitions for a simplified version of a TA schedule. There are some 
 number of slots that must be filled, each represented by a natural number. Each TA is 
 available for some of these slots, and has a maximum number of shifts they can work. 
 
 Design a search program that consumes a list of TAs and a list of Slots, and produces one
 valid schedule where each Slot is assigned to a TA, and no TA is working more than their 
 maximum shifts. If no such schedules exist, produce false. 

 You should supplement the given check-expects and remember to follow the recipe!
|#


;; Slot is Natural
;; interp. each TA slot has a number, is the same length, and none overlap

(define-struct ta (name max avail))
;; TA is (make-ta String Natural (listof Slot))
;; interp. the TA's name, number of slots they can work, and slots they're available for

(define SOBA (make-ta "Soba" 2 (list 1 3)))
(define UDON (make-ta "Udon" 1 (list 3 4)))
(define RAMEN (make-ta "Ramen" 1 (list 2)))

(define NOODLE-TAs (list SOBA UDON RAMEN))



(define-struct assignment (ta slot))
;; Assignment is (make-assignment TA Slot)
;; interp. the TA is assigned to work the slot

;; Schedule is (listof Assignment)


;; ============================= FUNCTIONS


;; (listof TA) (listof Slot) -> Schedule or false
;; produce valid schedule given TAs and Slots; false if impossible

(check-expect (schedule-tas empty empty) empty)
(check-expect (schedule-tas empty (list 1 2)) false)
(check-expect (schedule-tas (list SOBA) empty) empty)

(check-expect (schedule-tas (list SOBA) (list 1)) (list (make-assignment SOBA 1)))
(check-expect (schedule-tas (list SOBA) (list 2)) false)
(check-expect (schedule-tas (list SOBA) (list 1 3)) (list (make-assignment SOBA 3)
                                                          (make-assignment SOBA 1)))

(check-expect (schedule-tas NOODLE-TAs (list 1 2 3 4)) 
              (list
               (make-assignment UDON 4)
               (make-assignment SOBA 3)
               (make-assignment RAMEN 2)
               (make-assignment SOBA 1)))

(check-expect (schedule-tas NOODLE-TAs (list 1 2 3 4 5)) false)

(check-expect (schedule-tas (list SOBA) (list 2 3)) false)
(check-expect (schedule-tas (list UDON) (list 3 4)) false)


;; (define (schedule-tas tas slots) empty) ;stub

(define (schedule-tas lot lofav)
  (local  
    [(define-struct Assigned (p n))
     ;; Assigned is (make-Assigned (String Natural)
     ;; interp. information of assigned people how much time they have been assigned
     ;; rsf is accumulator , rsf is (Listof Assigned)
     (define (TA lot lofav rsf)
       (cond [(empty? lofav) empty]
             [(check_avail lot (first lofav)) (local [(define Assign_p (fn-for-assignment lot (first lofav) rsf))]
                                                (if (empty? Assign_p)
                                                    (list false empty empty)
                                                    (fn-for-Schedule Assign_p lot lofav rsf)))]
             [else   (list false empty empty)]))

     (define (fn-for-Schedule As lot lofav rsf)
       (cond [(empty? As) empty]
             [else (append (list (first As) (TA lot (rest lofav) (fn-for-rsf (ta-name (assignment-ta (first As))) rsf))) (list (fn-for-Schedule (rest As) lot lofav rsf)))])) 

     (define (check_avail lot av)
       (cond [(empty? lot)   false]
             [(member av (ta-avail (first lot)))   true]
             [else    (check_avail (rest lot) av)]))

     (define (fn-for-assignment lot av rsf)
       (cond [(empty? lot) empty]
             [(and (member av (ta-avail (first lot))) (fn-for-max (first lot) rsf)) (cons (make-assignment (first lot) av) (fn-for-assignment (rest lot) av rsf))]  
             [else   (fn-for-assignment (rest lot) av rsf)]))

     (define (fn-for-max t rsf)
       (cond [(empty? rsf) true]
             [(string=? (ta-name t) (Assigned-p (first rsf))) (< (Assigned-n (first rsf)) (ta-max t))]
             [else (fn-for-max t (rest rsf))]))

     (define (fn-for-rsf Name rsf)
       (cond [(empty? rsf) (cons (make-Assigned Name 1) empty)]
             [(string=? Name (Assigned-p (first rsf))) (cons (make-Assigned (Assigned-p (first rsf)) (add1 (Assigned-n (first rsf)))) (rest rsf))]
             [else (cons (first rsf) (fn-for-rsf Name (rest rsf)))]))

     (define Schedule (TA lot lofav empty))

     (define (Search lofasg todo Answ)
       (cond [(and (false? (first lofasg)) (empty? todo)) false]
             [(false? (first lofasg)) (Search (first todo) (rest todo) Answ)]
             [(empty? (first (rest lofasg))) (fn-for-answer (first lofasg) Answ)]
             [else   (Search (first (rest lofasg)) (if (empty? (first (rest (rest lofasg)))) todo (append (rest (rest lofasg)) todo)) (fn-for-answer (first lofasg) Answ))]))

     (define (fn-for-answer ta Answ)
       (cond [(empty? Answ) (cons ta empty)]
             [(<= (assignment-slot ta) (assignment-slot (first Answ))) (fn-for-answer ta (rest Answ))]
             [else   (cons ta Answ)]))]

   (if (empty? Schedule)
       empty
       (Search Schedule empty empty))))


(define F (list (make-ta "Erika"   1 (list 1 3 7 9))
                (make-ta "Ryan"    1 (list 1 8 10))
                (make-ta "Reece"   1 (list 5 6))
                (make-ta "Gordon"  2 (list 2 3 9))
                (make-ta "David"   2 (list 2 8 9))
                (make-ta "Katie"   1 (list 4 6))
                (make-ta "Aashish" 2 (list 1 10))
                (make-ta "Grant"   2 (list 1 11))
                (make-ta "Raeanne" 2 (list 1 11 12))
                (make-ta "Erin" 1 (list 4))))