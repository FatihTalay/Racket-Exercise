;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname traffic-light-starter) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/image)
(require 2htdp/universe)

;; traffic-light-starter.rkt

#|
PROBLEM:

Design an animation of a traffic light. 

Your program should show a traffic light that is red, then green, 
then yellow, then red etc. For this program, your changing world 
state data definition should be an enumeration.
|#

(require 2htdp/image)
(require 2htdp/universe)

;; Traffic light program

;; =================
;; Constants:

(define WIDTH 100)
(define HEIGHT 400)
(define RADIUS 40)
(define MTS (place-image (circle RADIUS "solid" "white") (/ WIDTH 2) (- HEIGHT (+ RADIUS 10)) (place-image (circle RADIUS "solid" "white") (/ WIDTH 2) (/ HEIGHT 2) (place-image (circle RADIUS "solid" "white") (/ WIDTH 2) (+ RADIUS 10) (rectangle WIDTH HEIGHT "solid" "black")))))

;; =================
;; Data definitions:

;; Traffic-light is one of:
;; "red"
;; "yellow"
;; "green"
;; interp. the current color of a traffic light
#;
(define (fn-for-light-state ls)
  (cond [(string=? "red" ls) (...)]
        [(string=? "yellow" ls) (...)]
        [(string=? "green" ls) (...)]))

;; Template rules used:
;;  - one of: 3 cases
;;  - atomic distinct: "red"
;;  - atomic distinct: "yellow"
;;  - atomic distinct: "green"



;; =================
;; Functions:

;; Traffic-light -> Traffic-light
;; start the world with "red"
;; 
(define (main Traffic-light)
  (big-bang Traffic-light          ; Traffic-light
            (on-tick   Next-color 1)       ; Traffic-light -> Traffic-light
            (to-draw   Color-image)))     ; Traffic-light -> Image
            

;; Traffic-light -> Traffic-light
;; produce the next color of traffic light

(check-expect (Next-color "red") "yellow")
(check-expect (Next-color "yellow") "green")
(check-expect (Next-color "green") "red")

;;(define (Next-color Traffic-light) 0) ;stub
;; <template use from data definition>

(define ( Next-color ls)
  (cond [(string=? "red" ls) "yellow"]
        [(string=? "yellow" ls) "green"]
        [(string=? "green" ls) "red"]))



;; Traffic-light -> Image
;; produce the current state of image 

(check-expect (Color-image "green") (place-image (circle RADIUS "solid" "red") (/ WIDTH 2) (+ RADIUS 10) MTS))
(check-expect (Color-image "yellow") (place-image (circle RADIUS "solid" "green") (/ WIDTH 2) (/ HEIGHT 2) MTS))
(check-expect (Color-image "red") (place-image (circle RADIUS "solid" "yellow") (/ WIDTH 2) (- HEIGHT (+ RADIUS 10)) MTS))
;(define (Color-image ls) MTS) ;stub
;; <template use from data definition>

(define (Color-image ls)
  (cond [(string=? "red" ls)    (place-image (circle RADIUS "solid" "yellow") (/ WIDTH 2) (- HEIGHT (+ RADIUS 10)) MTS)]
        [(string=? "yellow" ls) (place-image (circle RADIUS "solid" "green") (/ WIDTH 2) (/ HEIGHT 2) MTS)]
        [(string=? "green" ls)  (place-image (circle RADIUS "solid" "red") (/ WIDTH 2) (+ RADIUS 10) MTS)]))