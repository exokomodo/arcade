;; Loads the real cartridge, with fake keys to drive it.
(import (scheme base) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju world) (kaiju attack) (kaiju army) (kaiju space) (kaiju rival) (kaiju build) (kaiju save) (rename (kaiju solar) (body-radius solar-body-radius)) (kaiju encounter) (kaiju progression) (kaiju map) (kaiju comfort) (kaiju monument))
(load "kaiju/main.scm")

(define held '())
(set! km/key-down? (lambda (k) (and (memv k held) #t)))
(set! km/key-pressed? (lambda (k) #f))
(define (run! seconds keys)
  (set! held keys)
  (do ((i 0 (+ i 1))) ((>= i (* 60 seconds))) (km-update (/ 1.0 60.0))))
(define (find ok?)
  (let loop ((ns things)) (cond ((null? ns) #f) ((ok? (car ns)) (car ns)) (else (loop (cdr ns))))))
(define (go-to! up) (set! frame (make-frame up (frame-ahead frame))) (look-around!))
(define (grow-to! h) (set! height h) (set! body-h h) (set! camera-h h) (set! feet (ground-here))
  (set! split-budget 100000) (look-around!))
(define (building? n) (eq? 'building (thing-kind (node-thing n))))

(km-init)
(define town (frame-up (frame-walk frame 0.0 1.0 (/ 400.0 (planet-radius)))))
