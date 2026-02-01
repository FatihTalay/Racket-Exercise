;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname raindrop) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/image)
(require 2htdp/universe)

;; The raindrop that starts to fall the point from position at x and y coordinates received from the mouse

;;Constant:
(define RAIN-DROP (circle 5 "solid" "blue"))
(define HIGHT 400)
(define WIDTH 100)
(define MTS (empty-scene WIDTH HIGHT))

;; Data definition:

(define-struct Posn (X Y))
;Position is (make-Position Integer Integer)
;interp. x and y coordinates of raindrop

(define P1 (make-Posn 50 50))

;Template:
#;
(define (fn-for-Position T)
          (... (Posn-X T) (Posn-Y T)))

;;Function:
;;Posn -> Posn
;;start the world with initial state P1
(define (Rain T)
        (big-bang  T                       ; Posn
                  (on-tick Next-Posn)      ; Posn -> Posn
                  (to-draw Raindrop)       ; Posn -> Image
                  (stop-when Checker)      ; Posn -> Boolean
                  (on-mouse Coordinate)))  ; Posn Integer Integer MouseEvent -> Posn
          


;; Posn -> Posn
;; Produce next position of raindrop
;; Templates used from Data definiton

(check-expect (Next-Posn P1) (make-Posn (Posn-X P1) (add1 (Posn-Y P1))))

;;(define (Next-Posn T) (make-Posn 1 1)) ;stub

(define (Next-Posn T)
          (make-Posn (Posn-X T) (add1 (Posn-Y T))))



;; Posn -> Image
;; Render the Raindrop
;; Templates used from Data definiton

(check-expect (Raindrop P1) (place-image RAIN-DROP (Posn-X P1) (Posn-Y P1) MTS))

;;(define (Raindrop T) MTS) ;stub

(define (Raindrop T)
          (place-image RAIN-DROP (Posn-X T) (Posn-Y T) MTS))


;; Posn Integer Integer MouseEvent -> Posn
;; Gets the x and y coordinates information from mouse
;; !!!

;; Template:
#;
(define (Coordinate ws x y me)
  (cond [(mouse=? me "button-down") (... ws x y)]
        [else
         (... ws x y)]))

;;(define (Coordinate T) (make-Posn 1 1))   ;stub


(define (Coordinate ws x y me)
  (cond [(mouse=? me "button-down") (make-Posn x y)]
        [else ws]))




;; Posn -> Boolen
;; produce true if raindrop reachs ground
;; Templates used from Data definiton

(check-expect (Checker P1) false)
(check-expect (Checker (make-Posn 0 HIGHT)) true)
              
;;(define (Checker T) false)   ;stub

(define (Checker T)
        (>= (Posn-Y T) HIGHT))