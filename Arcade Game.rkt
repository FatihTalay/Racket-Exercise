;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |Arcade Game|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/image)
(require 2htdp/universe)

;; Space Invader Arcade Game

;; Constants:


(define HIGHT 400)
(define WIDTH 100)
(define MTS (empty-scene (+ WIDTH 20) HIGHT "black"))
(define Tank-IMG (above (rectangle 6 10 "solid" "white") (rectangle 20 10 "solid" "white")))
(define Tank-Y 390)
(define Missle-IMG (ellipse 6 14 "solid" "white"))
(define Invaider-IMG (overlay (ellipse 20 10 "solid" "white") (ellipse 10 15 "solid" "white")))
(define INV-CONSTANT 10)
(define STEP 5)
(define SPEED 0.5)


;; Data Definition:


(define-struct Inv_Posn (X Y))
;; Invaider Position is (make-Inv_Posn Natural Natural)
;; Interp X and Y position of Invaider

(define Inv1Start (make-Inv_Posn (/ WIDTH 2) 7.5))
(define Inv1Mid (make-Inv_Posn (/ WIDTH 2) (/ HIGHT 2)))
(define Inv1End (make-Inv_Posn (/ WIDTH 2) (- HIGHT 20)))
(define Inv2 (make-Inv_Posn 10 15))

; Template
#;
(define (fn-for-Inv_Posn T)
        (... (Inv_Posn-X T)   ;Natural
             (Inv_Posn-Y T))) ;Natural

;; Template rules used:
;; -compound: 2 fields


;; ListofInv is one of:
;; -empty
;; -(cons Inv_Posn ListofInv)
;; interp a list of Invaider

(define ListofInv1 empty)
(define ListofInv2 (cons Inv1Start ListofInv1))
(define ListofInv3 (cons Inv2 ListofInv2))
(define ListofInv_End (cons Inv1End ListofInv2))

;Template
#;
(define (fn-for-ListofInv L)
        (cond [(empty? L) (...)]                             ;BASE CASE
              [else (... (fn-for-Inv_Posn (first L))         ;Inv_Posn
                         (fn-for-ListofInv (rest L)))]))     ;NATURAL RECURSION

;; Template rules used:
;; - atomic-distinct: empty
;; - compound: (cons Inv_Posn ListofInv)
;; - reference: (first L) is Inv_Posn
;; - self-reference: (rest L) is ListofInv



(define-struct Missle_Posn (X Y))
;; Missle Position is (make-Missle_Posn Natural Natural)
;; Interp X and Y position of Missle

(define MissleStart (make-Missle_Posn (/ WIDTH 2) (- HIGHT 20)))
(define MissleMid (make-Missle_Posn (/ WIDTH 2) (/ HIGHT 2)))
(define MissleEnd (make-Missle_Posn (/ WIDTH 2) 7))
(define Missle2 (make-Missle_Posn 10 (- HIGHT 20)))

; Template
#;
(define (fn-for-Missle_Posn T)
        (... (Missle_Posn-X T)   ;Natural
             (Missle_Posn-Y T))) ;Natural

;; Template rules used:
;; -compound: 2 fields


;; ListofMissle is one of:
;; -empty
;; -(cons Missle_Posn ListofMissle)
;; interp a list of Invaider

(define ListofMissle1 empty)
(define ListofMissle2 (cons MissleStart ListofMissle1))
(define ListofMissle3 (cons Missle2 ListofMissle2))
(define ListofMissle_End (cons MissleEnd ListofMissle2))

;Template
#;
(define (fn-for-ListofMissle L)
        (cond [(empty? L) (...)]                               ;BASE CASE
              [else (... (fn-for-Missle_Posn  (first L))       ;Missle_Posn
                         (fn-for-ListofMissle (rest L)))]))    ;NATURAL RECURSION

;; Template rules used
;; - atomic-distinct: empty
;; - compound: (cons Missle_Posn ListofMissle)
;; - reference: (first L) is Missle_Posn
;; - self-refence: (rest L) is ListofMissle



(define-struct Keybrd_inf (Posn Shoot))
;; Keyboard_information is (make-Keybrd_inf Natural Boolen)
;; interp. X position of tank and it shoots or not missle information
(define M_shoot (make-Keybrd_inf (+ (/ WIDTH 2) 10) true))
(define M_not_shoot (make-Keybrd_inf (+ (/ WIDTH 2) 10) false))
(define L_not_shoot (make-Keybrd_inf 10 false))
(define R_not_shoot (make-Keybrd_inf (- WIDTH 10) false))
;; Template:
#;
(define (fn-for-Keybrd_inf I)
        (... (Keybrd_inf-Posn I))
        (... (Keybrd_inf-Shoot I)))
;; Template rules used:
;; - atomic non-distinct: Natural
;; - atomic non-distinct: Boolen



;; Counter is Natural
;; interp it counts how many times big bang statement run

; Template
#;
(define (fn-for-Counter C)
        (... C))

;; Template rules used:
;; - atomic non-distinc: Natural



(define-struct Info (Inv Missle Keybrd_inf Counter))
;; Info is (make Info ListofInv ListofMissle Keyboard_information Counter)
;; Interp. İnformation about list of invaider and missle, X position of Tank and it shoots or not missle information, How many times big bang statement run
(define Info_Start (make-Info ListofInv2 ListofMissle1 M_not_shoot 0))
(define Info_1 (make-Info ListofInv3 ListofMissle3 M_not_shoot 15))
(define Info_End (make-Info ListofInv_End ListofMissle_End M_not_shoot 100))
(define Info_2 (make-Info ListofInv2 ListofMissle2 M_not_shoot 0))
; Template:
#;
(define (fn-for-Info I)
        (... (fn-for-ListofInv I)      
             (fn-for-ListofMissle I)    
             (fn-for-Keybrd_inf I)        
             (Info-Counter I)))   ;Counter

;; Template rules used:
;; -compound: 3 fields
;; -reference: Inv is ListofInv
;; -reference: Missle is ListofMissle
;; -reference: Keybrd_inf is Keyboard_information




;; Function
;; Info -> Info
;; Start the woeld with "Info_Start"

(define (Arcade I)
        (big-bang I                          ; Info
                  (to-draw Arcade-image)     ; Info -> Image
                  (on-tick Next-info SPEED)  ; Info -> Info
                  (on-key Input-holder)      ; Info, Keyboard -> Info
                  (stop-when Checker)))      ; Info -> Boolen







;;Info->Info
;;Produce next information of arcade game
(check-expect (Next-info Info_Start) (make-Info (next-inv Info_Start) (next-missle Info_Start) (Info-Keybrd_inf Info_Start) (add1 (Info-Counter Info_Start))))
(check-expect (Next-info Info_1)     (make-Info (next-inv Info_1) (next-missle Info_1) (Info-Keybrd_inf Info_1) (add1 (Info-Counter Info_1))))
;;Templates used from data definiton


;;(define (Next-info I) (make-Info empty empty 0)) ;stub


(define (Next-info I)
        (make-Info (next-inv I)      
                   (next-missle I)
                   (Info-Keybrd_inf I)
                   (add1 (Info-Counter I))))



;;Inv_Posn ,ListofMissle -> Boolen 
;;It checks whether the first variable crash with the list in the second's variable ,if so, produce False
(check-expect (Crash-control-Inv Inv1Start ListofMissle1) true)
(check-expect (Crash-control-Inv Inv1Start (cons (make-Missle_Posn (Inv_Posn-X Inv1Start) (Inv_Posn-Y Inv1Start)) empty)) false)
(check-expect (Crash-control-Inv Inv1Start (cons MissleMid (cons (make-Missle_Posn (Inv_Posn-X Inv1Start) (Inv_Posn-Y Inv1Start)) empty))) false)
#;
(define (Crash-control-Inv Ctr L)
        (cond [(empty? L)  ...]
              [else (... Ctr)
                    (... (first L))
                    (Crash-control-Inv Ctr (rest L))]))
;; Templates rules:
;; - atomic-distinc: empty
;; - Compound: 1 fields
;; - reference: Ctr is Inv_posn 
;; - reference: (first L) is Missle_posn
;; - self-reference: (rest L) is ListofMissle
;;(define (Crash-control Ctr L) true) ;stub


(define (Crash-control-Inv Ctr L)
        (cond [(empty? L) true]
              [(and (>= 14.5 (- (Missle_Posn-Y (first L)) (Inv_Posn-Y Ctr)))
                    (<= 0 (- (Missle_Posn-Y (first L)) (Inv_Posn-Y Ctr)))
                    (< -13 (- (Missle_Posn-X (first L)) (Inv_Posn-X Ctr)))
                    (> 13 (- (Missle_Posn-X (first L)) (Inv_Posn-X Ctr))))
                          false]
              [else (Crash-control-Inv Ctr (rest L))]))

;;Info->ListofInvaider
;;Produce next Invaider positon of the list
(check-expect (next-inv Info_1)    (cons (make-Inv_Posn (Inv_Posn-X Inv2) (+ (Inv_Posn-Y Inv2) STEP)) (cons (make-Inv_Posn (Inv_Posn-X Inv1Start) (+ (Inv_Posn-Y Inv1Start) STEP)) empty)))
;;Templates used from data definiton
;;(define (next-inv L) (make-Inv_Posn 0 0))  ;stub
  

(define (next-inv I)
        (cond [(= 0 (remainder (Info-Counter I) INV-CONSTANT))
                         (cons (make-Inv_Posn (remainder WIDTH (add1 (random (add1 (Info-Counter I))))) 7.5) (next-inv (make-Info (Info-Inv I) (Info-Missle I) (Info-Keybrd_inf I) (add1 (Info-Counter I)))))]
              [(empty? (Info-Inv I)) empty]                             
              [(Crash-control-Inv (first (Info-Inv I)) (Info-Missle I))
                         (cons (make-Inv_Posn (Inv_Posn-X (first (Info-Inv I))) (+ (Inv_Posn-Y (first (Info-Inv I))) STEP)) (next-inv (make-Info (rest (Info-Inv I)) (Info-Missle I) (Info-Keybrd_inf I) (Info-Counter I))))]
              [else (next-inv (make-Info (rest (Info-Inv I)) (Info-Missle I) (Info-Keybrd_inf I) (Info-Counter I)))]))



;;ListofMissle->ListofMissle
;;Produce next Missle position of the list
(check-expect (next-missle Info_1) (cons (make-Missle_Posn (Missle_Posn-X Missle2) (- (Missle_Posn-Y Missle2) STEP)) (cons (make-Missle_Posn (Missle_Posn-X MissleStart) (- (Missle_Posn-Y MissleStart) STEP)) empty)))
;;Templates used from data definiton


;;(define (next-missle I) (make-Missle_Posn 0 0))  ;stub


(define (next-missle I)
        (cond [(equal? true (Keybrd_inf-Shoot (Info-Keybrd_inf I)))
                       (cons (make-Missle_Posn (Keybrd_inf-Posn (Info-Keybrd_inf I)) (- HIGHT 20)) (next-missle (make-Info (Info-Inv I) (Info-Missle I) (make-Keybrd_inf (Keybrd_inf-Posn (Info-Keybrd_inf I)) false) (Info-Counter I))))]
              [(empty? (Info-Missle I)) empty]
              [(and (Crash-control-missle (first (Info-Missle I)) (Info-Inv I)) (> (- HIGHT 7) (Missle_Posn-Y (first (Info-Missle I)))))
                       (cons (make-Missle_Posn (Missle_Posn-X (first (Info-Missle I))) (- (Missle_Posn-Y (first (Info-Missle I))) STEP)) (next-missle (make-Info (Info-Inv I) (rest (Info-Missle I)) (Info-Keybrd_inf I) (Info-Counter I))))]
              [else
                       (next-missle (make-Info (Info-Inv I) (rest (Info-Missle I)) (Info-Keybrd_inf I) (Info-Counter I)))]))




;; Missle_Posn, ListofInv -> Boolen
;; It checks whether the first variable crash with the list in the second's variable ,if so, produce False

#;
(define (Crash-control-missle Ctr L)
        (cond [(empty? L)  ...]
              [else (... Ctr)
                    (... (first L))
                    (Crash-control-missle Ctr (rest L))]))
;; Templates rules:
;; - atomic-distinc: empty
;; - Compound: 1 fields
;; - reference: Ctr is Missle_posn 
;; - reference: (first L) is Inv_posn
;; - self-reference: (rest L) is ListofInv
;;(define (Crash-control-missle Ctr L) false) ;stub


(define (Crash-control-missle Ctr L)
        (cond [(empty? L) true]
              [(and (>= 14.5 (- (Missle_Posn-Y Ctr) (Inv_Posn-Y (first L))))
                    (<= 0 (- (Missle_Posn-Y Ctr) (Inv_Posn-Y (first L))))
                    (< -13 (- (Missle_Posn-X Ctr) (Inv_Posn-X (first L))))
                    (> 13 (- (Missle_Posn-X Ctr) (Inv_Posn-X (first L)))))
                          false]
              [else (Crash-control-missle Ctr (rest L))]))

;;Info->Image
;;Generates the image of arcade game


;;(define (Arcade-image I) MTS)  ;stub


(define (Arcade-image I)
        (place-image Tank-IMG (+ 10(Keybrd_inf-Posn (Info-Keybrd_inf I))) Tank-Y (Missle-Img I)))


;; Info -> Image
;; Generates the image of Missle List

;;(define (Missle-Img I) MTS) ;stub

(define (Missle-Img I)
        (cond [(empty? (Info-Missle I)) (Inv-Img I)]
              [else (place-image Missle-IMG (+ 10(Missle_Posn-X (first (Info-Missle I)))) (Missle_Posn-Y (first (Info-Missle I))) (Missle-Img (make-Info (Info-Inv I) (rest (Info-Missle I)) (Info-Keybrd_inf I) (Info-Counter I))))]))


;; Info -> Image
;; Generates the image of Invaider List

;;(define (Inv-Img I) MTS)  ;stub


(define (Inv-Img I)
        (cond [(empty? (Info-Inv I)) MTS]
              [else    (place-image Invaider-IMG (+ 10(Inv_Posn-X (first (Info-Inv I)))) (Inv_Posn-Y (first (Info-Inv I))) (Inv-Img (make-Info (rest (Info-Inv I)) (Info-Missle I) (Info-Keybrd_inf I) (Info-Counter I))))]))



;;Keybrd_inf, KeyBoard -> Info
;;It takes input from keyboard and generates new position of tank or checks whether or not it shoots missle
;; Template
#;
(define (handle-key ws ke)
  (cond [(key=? ke " ") (... ws)]
        [else 
         (... ws)]))

;;(define (Input-holder I a-key) 0)  ;stub

(define (Input-holder ws ke)
        (cond [(and (key=? ke "left")  (< 0 (Keybrd_inf-Posn (Info-Keybrd_inf ws)))) (make-Info (Info-Inv ws) (Info-Missle ws) (make-Keybrd_inf (- (Keybrd_inf-Posn (Info-Keybrd_inf ws)) STEP) false) (Info-Counter ws))]
              [(and (key=? ke "right") (> WIDTH (Keybrd_inf-Posn (Info-Keybrd_inf ws))))(make-Info (Info-Inv ws) (Info-Missle ws) (make-Keybrd_inf (+ (Keybrd_inf-Posn (Info-Keybrd_inf ws)) STEP) false) (Info-Counter ws))]
              [(key=? ke " ")(make-Info (Info-Inv ws) (Info-Missle ws) (make-Keybrd_inf (Keybrd_inf-Posn (Info-Keybrd_inf ws)) true) (Info-Counter ws))]
              [ else             ws]))



;;ListofInv->Boolen
;;It produce true if invaider reaches the end of the screen
;;Template
#;
(define (Checker L)
        (cond [(empty? L) ...]
              [else ((first L) ...)
                    (Checker (rest L))]))
;; Templates rules:
;; - atomic-distinct: empty
;; - Compound: 1 field
;; - Reference: (first L) is Inv_Posn
;; - Self-reference: (rest L) is ListofInv
;;(define (Checker I) false)  ;stub

(define (Checker L)
        (cond [(empty? (Info-Inv L)) false]
              [(<= (- HIGHT 25) (Inv_Posn-Y (first (Info-Inv L)))) true]
              [else (Checker (make-Info (rest (Info-Inv L)) (Info-Missle L) (Info-Keybrd_inf L) (Info-Counter L)))]))