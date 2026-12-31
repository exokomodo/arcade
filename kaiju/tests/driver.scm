;; Loads the real cartridge, with fake keys to drive it.
(import (scheme base) (scheme inexact) (scheme load) (check) (kaiju sphere) (kaiju world) (kaiju attack) (kaiju army) (kaiju space) (kaiju rival) (kaiju build) (kaiju save) (rename (kaiju solar) (body-radius solar-body-radius)) (kaiju encounter) (kaiju progression) (kaiju map) (kaiju comfort) (kaiju monument) (kaiju campaign) (kaiju powers))
(load "kaiju/main.scm")

(define held '())
(set! km/key-down? (lambda (k) (and (memv k held) #t)))
(set! km/key-pressed? (lambda (k) #f))
(define (run! seconds keys)
  (set! held keys)
  (do ((i 0 (+ i 1))) ((>= i (* 60 seconds))) (km-update (/ 1.0 60.0))))
;; One frame with these keys newly pressed.
(define (tap! . keys)
  (let ((was km/key-pressed?))
    (set! km/key-pressed? (lambda (k) (and (memv k keys) #t)))
    (km-update (/ 1.0 60.0))
    (set! km/key-pressed? was)))
;; The message of the error that `thunk` raises, or #f.
(define (complaint thunk) (guard (e ((error-object? e) (error-object-message e))) (thunk) #f))
(define (has? text part)
  (let loop ((i 0)) (and (<= (+ i (string-length part)) (string-length text))
                         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))
(define (find ok?)
  (let loop ((ns things)) (cond ((null? ns) #f) ((ok? (car ns)) (car ns)) (else (loop (cdr ns))))))
(define (go-to! up) (set! frame (make-frame up (frame-ahead frame))) (look-around!) (rest-camera!))
(define (grow-to! h) (set! height h) (set! body-h h) (set! camera-h h) (set! feet (ground-here))
  (set! split-budget 100000) (look-around!) (rest-camera!))
(define (building? n) (eq? 'building (thing-kind (node-thing n))))

(km-init)
;; The moves that most tests use. learning_test is about not having them yet, and about the rest.
(define (teach!)
  (for-each (lambda (id) (set! campaign (campaign-mark campaign 'moves id))) '(air-dash glide crusher ride breath scythe wall-dash whip four-arms)))
(teach!)
(define town (frame-up (town-middle world 0)))
